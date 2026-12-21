using System.Collections;
using System.Collections.Concurrent;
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

        Func<object?, object?[], object?> invoke;
        Type returnType;
        switch (kind)
        {
            case "M":
                var method = type.GetMethod(name, paramTypes)
                             ?? throw new ForgRuntimeException($"Internal error: cannot find {label}");
                invoke = (self, args) => method.Invoke(self, args);
                returnType = method.ReturnType;
                break;
            case "C":
                var ctor = type.GetConstructor(paramTypes)
                           ?? throw new ForgRuntimeException($"Internal error: cannot find a constructor for {type.Name}");
                invoke = (_, args) => ctor.Invoke(args);
                returnType = type;
                break;
            case "F":
                var field = type.GetField(name)!;
                invoke = (self, _) => field.GetValue(self);
                returnType = field.FieldType;
                break;
            default:
                var property = type.GetProperty(name)!;
                invoke = (self, _) => property.GetValue(self);
                returnType = property.PropertyType;
                break;
        }

        // Calls the member with forg arguments, waits for tasks, and converts the result.
        object Call(object[] forgArgs)
        {
            var self = instance ? F(forgArgs[0]) : null;
            var args = forgArgs.Skip(instance ? 1 : 0).Select((a, i) => ToNet(F(a), paramTypes[i])).ToArray();
            object? raw;
            try
            {
                raw = invoke(self, args);
            }
            catch (TargetInvocationException e) when (e.InnerException is not null)
            {
                throw new ForgRuntimeException($"{label} failed: {e.InnerException.Message}");
            }

            var resultType = returnType;
            if (raw is Task task)
            {
                try
                {
                    task.GetAwaiter().GetResult();
                }
                catch (Exception e)
                {
                    throw new ForgRuntimeException($"{label} failed: {e.Message}");
                }

                if (returnType.IsGenericType)
                {
                    resultType = returnType.GetGenericArguments()[0];
                    raw = returnType.GetProperty("Result")!.GetValue(task);
                }
                else
                {
                    return Unit;
                }
            }

            if (resultType == typeof(void)) return Unit;
            return FromNet(raw, resultType, maybe, label);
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
        var returnsNothing = returnType == typeof(void) || returnType == typeof(Task);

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
        Fn Collect(object[] sofar) => Fn.Of(arg =>
        {
            var next = sofar.Append(arg).ToArray();
            return next.Length == n ? f(next) : Collect(next);
        });
        return Collect([]);
    }

    private static readonly NullabilityInfoContext Nullability = new();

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
