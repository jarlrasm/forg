using System.Collections;
using System.Collections.Concurrent;
using System.Linq.Expressions;
using System.Numerics;
using System.Reflection;

namespace Forg.Runtime;

/// <summary>
/// Calls to imported .NET members (`import dotnet ...`). The compiler describes each member with a spec
/// string, and this class turns it into a forg value: a curried function, or a constant.
///
/// Spec: kind;type;member;parameter types (separated by |);flags
///   kind  M method, C constructor, F field, P property
///   flags p pure, i instance member, m the result may be null (becomes Maybe), r wrap the result of a pure call
///         in a Result (exceptions become Err), s run effects on the same object one at a time
/// </summary>
public static class Interop
{
    private static readonly ConcurrentDictionary<string, object> Cache = new();

    public static object Get(string spec) => Cache.GetOrAdd(spec, Build);

    private static object F(object o) => Thunk.Force(o);

    private static object Build(string spec)
    {
        var parts = spec.Split(';');
        var (kind, type, name, flags) = (parts[0], Type.GetType(parts[1], throwOnError: true)!, parts[2], parts[4]);
        var paramTypes = parts[3].Length == 0
            ? Type.EmptyTypes
            : parts[3].Split('|').Select(t => Type.GetType(t, throwOnError: true)!).ToArray();
        bool pure = flags.Contains('p'), instance = flags.Contains('i'), maybe = flags.Contains('m'),
            wrap = flags.Contains('r'), serialize = flags.Contains('s');
        var label = type.Name + "." + name;

        // Everything that can be decided once is decided here: a compiled delegate calls the member
        // directly (no MethodInfo.Invoke), and each argument and the result get their own converter.
        MemberInfo member = kind switch
        {
            "M" => type.GetMethod(name, paramTypes)
                   ?? throw new ForgRuntimeException($"Internal error: cannot find {label}"),
            "C" => type.GetConstructor(paramTypes)
                   ?? throw new ForgRuntimeException($"Internal error: cannot find a constructor for {type.Name}"),
            "F" => type.GetField(name)!,
            _ => type.GetProperty(name)!
        };
        var returnType = member switch
        {
            MethodInfo m => m.ReturnType,
            ConstructorInfo => type,
            FieldInfo f => f.FieldType,
            PropertyInfo p => p.PropertyType,
            _ => typeof(void)
        };
        var invoke = CompileInvoker(member, type, paramTypes, instance);
        var toNet = paramTypes.Select(ToNetConverter).ToArray();
        var offset = instance ? 1 : 0;

        var taskResult = returnType.IsGenericType && returnType.GetGenericTypeDefinition() == typeof(Task<>)
            ? CompileTaskResult(returnType)
            : null;
        var resultType = taskResult is not null ? returnType.GetGenericArguments()[0] : returnType;
        var noResult = resultType == typeof(void) || resultType == typeof(Task);
        var fromNet = noResult ? null : FromNetConverter(resultType, maybe, label);

        // Calls the member with forg arguments, waits for tasks, and converts the result.
        object Call(object[] forgArgs)
        {
            var self = instance ? F(forgArgs[0]) : null;
            var args = new object?[toNet.Length];
            object? raw;
            try
            {
                for (var i = 0; i < args.Length; i++) args[i] = toNet[i](F(forgArgs[i + offset]));
                raw = invoke(self, args);
                if (raw is Task task)
                {
                    task.GetAwaiter().GetResult();
                    raw = taskResult?.Invoke(task);
                }
            }
            catch (ForgRuntimeException)
            {
                throw;
            }
            catch (Exception e)
            {
                throw new ForgRuntimeException($"{label} failed: {e.Message}");
            }

            return fromNet is null ? Unit : fromNet(raw);
        }

        static object Attempt(Func<object> f)
        {
            try
            {
                return Data.Ok(f());
            }
            catch (ForgRuntimeException e)
            {
                return Data.Err(e.Message);
            }
        }

        var arity = paramTypes.Length + (instance ? 1 : 0);
        var returnsNothing = noResult;

        if (pure)
        {
            Func<object[], object> pureCall = wrap ? args => Attempt(() => Call(args)) : Call;
            return arity == 0 ? new Thunk(_ => pureCall([]), null) : Curry(arity, pureCall);
        }

        object Effect(object[] args)
        {
            var target = serialize && instance ? F(args[0]) : null;
            if (returnsNothing)
                return Fn.Of(w => Effects.Do(w, label, () => Call(args), _ => Simulation.DotNet(label), target));
            return Fn.Of((k, w) => Effects.WithResult(w, label, () => Attempt(() => Call(args)),
                _ => (Simulation.DotNet(label), Data.Err($"{label} is not available in a simulation.")), k, target));
        }

        return arity == 0 ? Effect([]) : Curry(arity, Effect);
    }

    private static readonly object Unit = Data.Nil;

    private static object Curry(int n, Func<object[], object> f)
    {
        switch (n)
        {
            case 1: return Fn.Of(a => f([a]));
            case 2: return Fn.Of((a, b) => f([a, b]));
            case 3: return Fn.Of((a, b, c) => f([a, b, c]));
        }

        Fn Collect(object[] sofar) => Fn.Of(arg =>
        {
            var next = sofar.Append(arg).ToArray();
            return next.Length == n ? f(next) : Collect(next);
        });
        return Collect([]);
    }

    /// <summary>A delegate that calls the member directly: (this, arguments) => result.</summary>
    private static Func<object?, object?[], object?> CompileInvoker(MemberInfo member, Type type, Type[] paramTypes,
        bool instance)
    {
        var self = Expression.Parameter(typeof(object), "self");
        var args = Expression.Parameter(typeof(object[]), "args");
        var argExprs = paramTypes
            .Select((p, i) => (Expression)Expression.Convert(Expression.ArrayIndex(args, Expression.Constant(i)), p))
            .ToArray();
        var target = instance ? Expression.Convert(self, type) : null;

        Expression call = member switch
        {
            ConstructorInfo c => Expression.New(c, argExprs),
            MethodInfo m => Expression.Call(target, m, argExprs),
            FieldInfo f => Expression.Field(target, f),
            PropertyInfo p => Expression.Property(target, p),
            _ => throw new ForgRuntimeException("Internal error: unsupported member")
        };

        var body = call.Type == typeof(void)
            ? Expression.Block(call, Expression.Constant(null, typeof(object)))
            : (Expression)Expression.Convert(call, typeof(object));
        return Expression.Lambda<Func<object?, object?[], object?>>(body, self, args).Compile();
    }

    /// <summary>A delegate that reads the result of a finished Task&lt;T&gt;.</summary>
    private static Func<Task, object?> CompileTaskResult(Type taskType)
    {
        var task = Expression.Parameter(typeof(Task), "task");
        var result = Expression.Property(Expression.Convert(task, taskType), "Result");
        return Expression.Lambda<Func<Task, object?>>(Expression.Convert(result, typeof(object)), task).Compile();
    }

    /// <summary>The conversion from a forg value (already forced) to a .NET parameter type, chosen once.</summary>
    private static Func<object, object?> ToNetConverter(Type t)
    {
        var u = Nullable.GetUnderlyingType(t) ?? t;
        if (u == typeof(string) || u == typeof(bool) || u == typeof(BigInteger) || u == typeof(double))
            return v => v;
        if (u == typeof(char)) return v => ((string)v)[0];
        if (u == typeof(long)) return v => (long)(BigInteger)v;
        if (u == typeof(int)) return v => (int)(BigInteger)v;
        if (u == typeof(short)) return v => (short)(BigInteger)v;
        if (u == typeof(byte)) return v => (byte)(BigInteger)v;
        if (u == typeof(uint)) return v => (uint)(BigInteger)v;
        if (u == typeof(ulong)) return v => (ulong)(BigInteger)v;
        if (u == typeof(float)) return v => (float)(double)v;
        if (u == typeof(decimal)) return v => (decimal)(double)v;
        return v => ToNet(v, t);
    }

    /// <summary>The conversion from a .NET result to a forg value, chosen once.</summary>
    private static Func<object?, object> FromNetConverter(Type t, bool maybe, string label)
    {
        var u = Nullable.GetUnderlyingType(t) ?? t;
        Func<object, object> plain;
        if (u == typeof(string) || u == typeof(bool) || u == typeof(BigInteger) || u == typeof(double))
            plain = v => v;
        else if (u == typeof(long)) plain = v => new BigInteger((long)v);
        else if (u == typeof(int)) plain = v => new BigInteger((int)v);
        else if (u == typeof(char)) plain = v => ((char)v).ToString();
        else plain = v => FromNet(v, t, false, label);

        if (maybe) return v => v is null ? Data.Nothing : Data.Just(plain(v));
        return v => v is null ? throw new ForgRuntimeException($"{label} returned null.") : plain(v);
    }

    /// <summary>Convert a forg value (already forced) to the .NET type a member expects.</summary>
    public static object? ToNet(object v, Type t)
    {
        t = Nullable.GetUnderlyingType(t) ?? t;
        if (t == typeof(string)) return (string)v;
        if (t == typeof(bool)) return (bool)v;
        if (t == typeof(char)) return ((string)v)[0];
        if (t == typeof(BigInteger)) return (BigInteger)v;
        if (t == typeof(int)) return (int)(BigInteger)v;
        if (t == typeof(long)) return (long)(BigInteger)v;
        if (t == typeof(short)) return (short)(BigInteger)v;
        if (t == typeof(byte)) return (byte)(BigInteger)v;
        if (t == typeof(uint)) return (uint)(BigInteger)v;
        if (t == typeof(ulong)) return (ulong)(BigInteger)v;
        if (t == typeof(double)) return (double)v;
        if (t == typeof(float)) return (float)(double)v;
        if (t == typeof(decimal)) return (decimal)(double)v;
        if (t.IsArray)
        {
            var element = t.GetElementType()!;
            var items = Data.Enumerate(v).Select(x => ToNet(F(x), element)).ToArray();
            var array = Array.CreateInstance(element, items.Length);
            for (var i = 0; i < items.Length; i++) array.SetValue(items[i], i);
            return array;
        }

        if (v is Data { Name: "Nil" or "Cons" } && t.IsGenericType)
        {
            var element = t.GetGenericArguments()[0];
            var list = (IList)Activator.CreateInstance(typeof(List<>).MakeGenericType(element))!;
            foreach (var x in Data.Enumerate(v)) list.Add(ToNet(F(x), element));
            return list;
        }

        return v;
    }

    /// <summary>Convert a .NET result to a forg value.</summary>
    public static object FromNet(object? v, Type t, bool maybe, string label)
    {
        if (maybe) return v is null ? Data.Nothing : Data.Just(FromNet(v, t, false, label));
        if (v is null) throw new ForgRuntimeException($"{label} returned null.");
        t = Nullable.GetUnderlyingType(t) ?? t;
        switch (v)
        {
            case string s: return s;
            case bool b: return b;
            case char c: return c.ToString();
            case BigInteger i: return i;
            case int or long or short or byte or sbyte or uint or ushort:
                return new BigInteger(Convert.ToInt64(v));
            case ulong u: return new BigInteger(u);
            case double or float or decimal: return Convert.ToDouble(v);
        }

        if (v is IEnumerable items && t != typeof(string) && ElementType(t) is { } element)
            return Data.FromEnumerable(items.Cast<object?>().Select(x => FromNet(x, element, false, label)).ToList());

        return v;
    }

    private static Type? ElementType(Type t)
    {
        if (t.IsArray) return t.GetElementType();
        if (t.IsGenericType && t.GetGenericArguments().Length == 1 &&
            typeof(IEnumerable).IsAssignableFrom(t)) return t.GetGenericArguments()[0];
        return null;
    }
}
