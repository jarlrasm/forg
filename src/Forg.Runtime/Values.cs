using System.Numerics;
using System.Text;

namespace Forg.Runtime;

/// <summary>A lazy value. Thread-safe and memoised.</summary>
public sealed class Thunk
{
    private Func<object[]?, object>? _code;
    public object[]? Env;
    private object? _value;
    private volatile bool _done;
    private bool _evaluating;

    public Thunk(Func<object[]?, object> code, object[]? env)
    {
        _code = code;
        Env = env;
    }

    private Thunk(object value)
    {
        _value = value;
        _done = true;
    }

    public static Thunk Evaluated(object value) => new(value);

    public static Thunk FromTask(Task<object> task) => new(_ => Effects.Await(task), null);

    /// <summary>Evaluate to weak head normal form.</summary>
    public static object Force(object o)
    {
        while (o is Thunk t) o = t.Eval();
        return o;
    }

    private object Eval()
    {
        if (_done) return _value!;
        Budget.Tick?.Invoke();
        lock (this)
        {
            if (_done) return _value!;
            if (_evaluating)
                throw new ForgRuntimeException("This value depends on itself (an infinite loop).");
            _evaluating = true;
            try
            {
                var result = Force(_code!(Env));
                _value = result;
                _done = true;
                _code = null;
                Env = null;
                return result;
            }
            finally
            {
                _evaluating = false;
            }
        }
    }
}

public sealed class ForgRuntimeException(string message) : Exception(message);

/// <summary>
/// Lets the compiler's partial evaluator count work done inside the runtime (thunks, list loops), so it can
/// give up on computations that take too long. Unused at run time.
/// </summary>
public static class Budget
{
    [ThreadStatic] public static Action? Tick;
}

/// <summary>A function value. Arguments are passed lazily (possibly as thunks).</summary>
public abstract class Fn
{
    public abstract object Apply(object arg);

    public static object Call(object f, object arg) => ((Fn)Thunk.Force(f)).Apply(arg);

    public static Fn Of(Func<object, object> f) => new Native(f);

    public static Fn Of(Func<object, object, object> f) => new Native(a => new Native(b => f(a, b)));

    public static Fn Of(Func<object, object, object, object> f) =>
        new Native(a => new Native(b => new Native(c => f(a, b, c))));

    public static Fn Of(Func<object, object, object, object, object> f) =>
        new Native(a => new Native(b => new Native(c => new Native(d => f(a, b, c, d)))));
}

public sealed class Native(Func<object, object> f) : Fn
{
    public override object Apply(object arg) => f(arg);
}

/// <summary>A compiled lambda: a static method plus its captured environment.</summary>
public sealed class Closure(object[] env, Func<object[], object, object> code) : Fn
{
    // Public so compiled code can call Code(Env, arg) directly, as a tail call.
    public readonly object[] Env = env;
    public readonly Func<object[], object, object> Code = code;

    public override object Apply(object arg) => Code(Env, arg);
}

/// <summary>A value built by a data constructor (records, sum types, lists, Maybe, Result).</summary>
public sealed class Data(int tag, string name, object[] fields, string[]? fieldNames = null)
{
    public readonly int Tag = tag;
    public readonly string Name = name;
    public readonly object[] Fields = fields;
    public readonly string[]? FieldNames = fieldNames;

    public Data WithField(int index, object value)
    {
        var copy = (object[])Fields.Clone();
        copy[index] = value;
        return new Data(Tag, Name, copy, FieldNames);
    }

    public static readonly Data Nil = new(0, "Nil", []);
    public static Data Cons(object head, object tail) => new(1, "Cons", [head, tail]);
    public static Data Nothing = new(1, "Nothing", []);
    public static Data Just(object v) => new(0, "Just", [v]);
    public static Data Ok(object v) => new(0, "Ok", [v]);
    public static Data Err(object v) => new(1, "Err", [v]);

    public static object FromEnumerable(IEnumerable<object> items)
    {
        object list = Nil;
        foreach (var item in items.Reverse()) list = Cons(item, list);
        return list;
    }

    public static IEnumerable<object> Enumerate(object list)
    {
        var d = (Data)Thunk.Force(list);
        while (d.Tag == 1)
        {
            Budget.Tick?.Invoke();
            yield return d.Fields[0];
            d = (Data)Thunk.Force(d.Fields[1]);
        }
    }
}

/// <summary>Primitive operations used by compiled code. All arguments may be thunks.</summary>
public static class Prims
{
    private static object F(object o) => Thunk.Force(o);

    public static object Add(object a, object b) => (F(a), F(b)) switch
    {
        (BigInteger x, BigInteger y) => x + y,
        (double x, double y) => x + y,
        var (x, y) => throw Bad("+", x, y)
    };

    public static object Sub(object a, object b) => (F(a), F(b)) switch
    {
        (BigInteger x, BigInteger y) => x - y,
        (double x, double y) => x - y,
        var (x, y) => throw Bad("-", x, y)
    };

    public static object Mul(object a, object b) => (F(a), F(b)) switch
    {
        (BigInteger x, BigInteger y) => x * y,
        (double x, double y) => x * y,
        var (x, y) => throw Bad("*", x, y)
    };

    public static object Div(object a, object b) => (F(a), F(b)) switch
    {
        (BigInteger _, BigInteger y) when y.IsZero => Data.Err("division by zero"),
        (BigInteger x, BigInteger y) => Data.Ok(BigInteger.Divide(x, y)),
        (double _, double y) when y == 0.0 => Data.Err("division by zero"),
        (double x, double y) => Data.Ok(x / y),
        var (x, y) => throw Bad("/", x, y)
    };

    public static object Mod(object a, object b) => (F(a), F(b)) switch
    {
        (BigInteger _, BigInteger y) when y.IsZero => Data.Err("division by zero"),
        (BigInteger x, BigInteger y) => Data.Ok(BigInteger.Remainder(x, y)),
        (double _, double y) when y == 0.0 => Data.Err("division by zero"),
        (double x, double y) => Data.Ok(x % y),
        var (x, y) => throw Bad("%", x, y)
    };

    public static object Append(object a, object b)
    {
        var x = F(a);
        if (x is string s) return s + (string)F(b);
        return AppendList((Data)x, b);
    }

    private static object AppendList(Data xs, object ys)
    {
        if (xs.Tag == 0) return F(ys);
        var tail = xs.Fields[1];
        return Data.Cons(xs.Fields[0], new Thunk(_ => AppendList((Data)F(tail), ys), null));
    }

    // The prelude's collections are trees; values with the same contents are equal and are shown alike,
    // whatever the shape of their trees. (Their constructors keep their module name at run time.)
    private enum Tree { None, Map, Set, Vector }

    private static Tree TreeKind(object x) => x is Data d
        ? d.Name switch
        {
            "Map.MapEmpty" or "Map.MapNode" => Tree.Map,
            "Set.SetOf" => Tree.Set,
            "Vector.VecEmpty" or "Vector.VecNode" => Tree.Vector,
            _ => Tree.None
        }
        : Tree.None;

    /// <summary>The contents of a collection, in order, as a list: entries { key, value } for a map.</summary>
    private static object TreeItems(object x)
    {
        var items = new List<object>();

        void Walk(object node, bool keysOnly)
        {
            var d = (Data)F(node);
            switch (d.Name)
            {
                case "Map.MapNode":
                    Walk(d.Fields[0], keysOnly);
                    items.Add(keysOnly ? d.Fields[1] : new Data(0, "Entry", [d.Fields[1], d.Fields[2]], ["key", "value"]));
                    Walk(d.Fields[3], keysOnly);
                    break;
                case "Vector.VecNode":
                    Walk(d.Fields[0], keysOnly);
                    items.Add(d.Fields[1]);
                    Walk(d.Fields[2], keysOnly);
                    break;
            }
        }

        var data = (Data)F(x);
        if (data.Name == "Set.SetOf") Walk(data.Fields[0], true);
        else Walk(data, false);
        return Data.FromEnumerable(items);
    }

    public static object Eq(object a, object b) => Equal(a, b);
    public static object Neq(object a, object b) => !Equal(a, b);

    public static bool Equal(object a, object b)
    {
        var x = F(a);
        var y = F(b);
        if (TreeKind(x) != Tree.None) return Equal(TreeItems(x), TreeItems(y));
        switch (x)
        {
            case Data dx when y is Data dy:
                if (dx.Tag != dy.Tag || dx.Name != dy.Name || dx.Fields.Length != dy.Fields.Length) return false;
                for (var i = 0; i < dx.Fields.Length; i++)
                    if (!Equal(dx.Fields[i], dy.Fields[i])) return false;
                return true;
            case Fn:
                throw new ForgRuntimeException("Functions cannot be compared.");
            default:
                return x.Equals(y);
        }
    }

    /// <summary>
    /// A total order on values: numbers, strings by code point, False before True, and data by constructor
    /// and then field by field (so lists compare lexicographically). The same order as on wasm. -1, 0 or 1.
    /// </summary>
    public static int Compare(object a, object b)
    {
        var x = F(a);
        var y = F(b);
        switch (x, y)
        {
            case (BigInteger i, BigInteger j): return i.CompareTo(j);
            case (double d, double e): return Math.Sign(d.CompareTo(e));
            case (string s, string t): return CompareCodePoints(s, t);
            case (bool p, bool q): return p.CompareTo(q);
            case (Data, Data) when TreeKind(x) != Tree.None:
                return Compare(TreeItems(x), TreeItems(y));
            case (Data dx, Data dy):
                if (dx.Tag != dy.Tag) return dx.Tag < dy.Tag ? -1 : 1;
                for (var i = 0; i < Math.Min(dx.Fields.Length, dy.Fields.Length); i++)
                {
                    var c = Compare(dx.Fields[i], dy.Fields[i]);
                    if (c != 0) return c;
                }
                return 0;
            case (Fn, _):
                throw new ForgRuntimeException("Functions cannot be compared.");
            default:
                throw Bad("compare", x, y);
        }
    }

    /// <summary>Strings in code point order (UTF-16 code unit order differs for characters above U+FFFF).</summary>
    public static int CompareCodePoints(string s, string t)
    {
        int i = 0, j = 0;
        while (i < s.Length && j < t.Length)
        {
            System.Text.Rune.DecodeFromUtf16(s.AsSpan(i), out var r, out var n);
            System.Text.Rune.DecodeFromUtf16(t.AsSpan(j), out var q, out var m);
            if (r.Value != q.Value) return r.Value < q.Value ? -1 : 1;
            i += n;
            j += m;
        }
        return i < s.Length ? 1 : j < t.Length ? -1 : 0;
    }

    public static object Lt(object a, object b) => Compare(a, b) < 0;
    public static object Le(object a, object b) => Compare(a, b) <= 0;
    public static object Gt(object a, object b) => Compare(a, b) > 0;
    public static object Ge(object a, object b) => Compare(a, b) >= 0;

    public static bool IsTrue(object b) => (bool)F(b);

    public static object Field(object record, int index) => ((Data)F(record)).Fields[index];

    public static object Update(object record, int index, object value) =>
        ((Data)F(record)).WithField(index, value);

    public static object Concat(object[] parts)
    {
        var sb = new StringBuilder();
        foreach (var p in parts) sb.Append((string)F(p));
        return sb.ToString();
    }

    /// <summary>Show for interpolation: strings are inserted as-is.</summary>
    public static object ShowInterpolated(object v) => F(v) is string s ? s : Show(v);

    public static string Show(object v)
    {
        var x = F(v);
        switch (x)
        {
            case string s:
                return "\"" + s.Replace("\\", "\\\\").Replace("\"", "\\\"") + "\"";
            case BigInteger i:
                return i.ToString(System.Globalization.CultureInfo.InvariantCulture);
            case double d:
                var r = d.ToString("R", System.Globalization.CultureInfo.InvariantCulture);
                return r.Contains('.') || r.Contains('E') || r.Contains("Infinity") || r.Contains("NaN") ? r : r + ".0";
            case bool b:
                return b ? "True" : "False";
            case Data { Name: "Nil" or "Cons" }:
                return "[" + string.Join(", ", Data.Enumerate(x).Select(Show)) + "]";
            case Data when TreeKind(x) != Tree.None:
                return TreeKind(x) + ".fromList " + Show(TreeItems(x));
            case Data { FieldNames: not null } rec:
                return "{ " + string.Join(", ", rec.FieldNames.Select((n, i) => $"{n} = {Show(rec.Fields[i])}")) + " }";
            case Data d:
                if (d.Fields.Length == 0) return d.Name;
                return d.Name + " " + string.Join(" ", d.Fields.Select(f =>
                {
                    var s = Show(f);
                    var fx = F(f);
                    var needsParens = TreeKind(fx) != Tree.None
                                      || fx is Data { Fields.Length: > 0, FieldNames: null } fd && fd.Name is not ("Nil" or "Cons")
                                      || (fx is BigInteger bi && bi.Sign < 0) || (fx is double dd && dd < 0);
                    return needsParens ? "(" + s + ")" : s;
                }));
            case Fn:
                return "<function>";
            case World:
                return "<world>";
            default:
                return x.ToString() ?? "?";
        }
    }

    private static ForgRuntimeException Bad(string op, object x, object y) =>
        new($"Internal error: `{op}` got values of unexpected types ({x.GetType().Name}, {y.GetType().Name}).");
}
