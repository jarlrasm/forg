using System.Numerics;
using System.Runtime.CompilerServices;
using System.Text;

namespace Forg.Runtime;

public class Thunk
{
    private const int Pending = 0;
    private const int Done = -1;

    private object? _codeOrValue;
    private int _state;

    public Thunk(Func<Thunk, object> code)
    {
        _codeOrValue = code;
    }

    private Thunk(object value)
    {
        _codeOrValue = value;
        _state = Done;
    }

    public static Thunk Evaluated(object value) => new(value);

    public bool IsDone => Volatile.Read(ref _state) == Done;

    public object Value => _codeOrValue!;

    public static Thunk FromTask(Task<object> task) => new(_ => Effects.Await(task));

    protected virtual void ReleaseEnv()
    {
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static object Force(object o) => o is Data2 or long ? o : ForceAny(o);

    private static object ForceAny(object o)
    {
        while (AsThunk(o) is { } t) o = t.Eval();
        return o;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static Thunk? AsThunk(object? o) => HasThunkType(o) ? Unsafe.As<Thunk>(o) : null;

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    private static bool HasThunkType(object? o) =>
        o is Thunk1 or Thunk2 or Thunk3 or ThunkN || o is not null && o.GetType() == typeof(Thunk);

    private const int DeepLimit = 10_000;
    private const int CatchDepth = DeepLimit - DeepLimit / 10;
    private const int MostWaiting = 100_000;
    private const int MostStops = 4;
    private const int WalkDepth = 100;

    private sealed class Forcing
    {
        public readonly int Thread = Environment.CurrentManagedThreadId;
        public int Depth;
        public long Effects;
        public long EffectsAtAttempt;
        public bool RestartsOff;
    }

    [ThreadStatic] private static Forcing? _forcing;

    private static Forcing OnThisThread => _forcing ??= new Forcing();

    public static void NoteEffect() => OnThisThread.Effects++;

    private object Eval()
    {
        if (Volatile.Read(ref _state) == Done) return _codeOrValue!;
        var forcing = OnThisThread;
        return forcing.Depth == 0 || forcing.Depth == CatchDepth ? Catching(forcing) : Run(forcing);
    }

    private object Catching(Forcing forcing)
    {
        var outer = forcing.EffectsAtAttempt;
        try
        {
            return Restarting(forcing);
        }
        finally
        {
            forcing.EffectsAtAttempt = outer;
        }
    }

    private object Restarting(Forcing forcing)
    {
        Stack<(Thunk Thunk, int Stops)>? waiting = null;
        var target = this;
        var stops = 0;
        while (true)
        {
            forcing.EffectsAtAttempt = forcing.Effects;
            Thunk deeper;
            object value;
            try
            {
                value = target.Run(forcing);
            }
            catch (DeepForce deep)
            {
                deeper = deep.Thunk;
                goto stopped;
            }

            if (waiting is null || waiting.Count == 0) return value;
            (target, stops) = waiting.Pop();
            continue;

            stopped:
            if (ReferenceEquals(deeper, target) && forcing.Depth > 0) throw new DeepForce(deeper);
            if (ReferenceEquals(deeper, target) || ++stops > MostStops)
            {
                value = target.RunWithoutRestarts(forcing);
                if (waiting is null || waiting.Count == 0) return value;
                (target, stops) = waiting.Pop();
                continue;
            }

            waiting ??= new Stack<(Thunk, int)>();
            if (waiting.Count >= MostWaiting)
                throw new ForgRuntimeException("This value is nested too deeply to compute (probably an infinite loop).");
            waiting.Push((target, stops));
            target = deeper;
            stops = 0;
        }
    }

    private object RunWithoutRestarts(Forcing forcing)
    {
        var before = forcing.RestartsOff;
        forcing.RestartsOff = true;
        try
        {
            return Run(forcing);
        }
        finally
        {
            forcing.RestartsOff = before;
        }
    }

    private static bool TooDeep(Forcing forcing) =>
        !forcing.RestartsOff
        && (forcing.Depth >= DeepLimit || !System.Runtime.CompilerServices.RuntimeHelpers.TryEnsureSufficientExecutionStack())
        && forcing.Effects == forcing.EffectsAtAttempt;

    private object Run(Forcing forcing)
    {
        if (Volatile.Read(ref _state) == Done) return _codeOrValue!;
        Budget.Tick?.Invoke();
        if (TooDeep(forcing)) throw new DeepForce(this);
        return forcing.Depth >= WalkDepth && NextNeeded() is { } needed
            ? RunAfter(needed, forcing)
            : RunNow(forcing);
    }

    private object RunAfter(Thunk needed, Forcing forcing)
    {
        var waiting = new Stack<Thunk>();
        waiting.Push(this);
        waiting.Push(needed);
        while (waiting.Count > 1)
        {
            var next = waiting.Peek();
            if (waiting.Count < MostWaiting && next.NextNeeded() is { } deeper)
            {
                waiting.Push(deeper);
                continue;
            }

            next.RunNow(forcing);
            waiting.Pop();
            if (waiting.Count == 1 && NextNeeded() is { } another) waiting.Push(another);
        }

        return RunNow(forcing);
    }

    protected virtual object? Slot(int index) => null;

    private bool IsPending => Volatile.Read(ref _state) == Pending;

    private Thunk? NextNeeded()
    {
        if (!IsPending || Volatile.Read(ref _codeOrValue) is not Func<Thunk, object> code) return null;
        if (ReferenceEquals(code, Prims.FieldCode)) return PendingAt(Slot(0), Slot(1) is int index ? [(char)index] : []);
        if (code.Target is not string needs) return null;
        for (var at = 0; at < needs.Length; at += needs[at] + 2)
            if (PendingAt(Slot(needs[at + 1]), needs.AsSpan(at + 2, needs[at])) is { } pending)
                return pending;
        return null;
    }

    private static Thunk? PendingAt(object? value, ReadOnlySpan<char> fields)
    {
        for (var i = 0;; i++)
        {
            while (AsThunk(value) is { } thunk)
            {
                if (thunk.IsPending) return thunk;
                if (!thunk.IsDone) return null;
                value = thunk.Value;
            }

            if (i == fields.Length || value is not Data data) return null;
            value = data[fields[i]];
        }
    }

    private object RunNow(Forcing forcing)
    {
        var me = forcing.Thread;
        while (true)
        {
            var seen = Interlocked.CompareExchange(ref _state, me, Pending);
            if (seen == Pending) break;
            if (seen == Done) return _codeOrValue!;
            if (seen == me)
                throw new ForgRuntimeException("This value depends on itself (an infinite loop).");
            var spin = new SpinWait();
            while (Volatile.Read(ref _state) == seen) spin.SpinOnce();
        }

        var code = (Func<Thunk, object>)_codeOrValue!;
        forcing.Depth++;
        var finished = false;
        try
        {
            var result = Force(code(this));
            _codeOrValue = result;
            ReleaseEnv();
            Volatile.Write(ref _state, Done);
            finished = true;
            return result;
        }
        finally
        {
            forcing.Depth--;
            if (!finished) Volatile.Write(ref _state, Pending);
        }
    }
}

internal sealed class DeepForce(Thunk thunk) : Exception
{
    public readonly Thunk Thunk = thunk;
}

public sealed class Thunk1(Func<Thunk, object> code, object e0) : Thunk(code)
{
    public object? E0 = e0;

    protected override void ReleaseEnv() => E0 = null;

    protected override object? Slot(int index) => E0;
}

public sealed class Thunk2(Func<Thunk, object> code, object e0, object e1) : Thunk(code)
{
    public object? E0 = e0;
    public object? E1 = e1;

    protected override void ReleaseEnv() => (E0, E1) = (null, null);

    protected override object? Slot(int index) => index == 0 ? E0 : E1;
}

public sealed class Thunk3(Func<Thunk, object> code, object e0, object e1, object e2) : Thunk(code)
{
    public object? E0 = e0;
    public object? E1 = e1;
    public object? E2 = e2;

    protected override void ReleaseEnv() => (E0, E1, E2) = (null, null, null);

    protected override object? Slot(int index) => index == 0 ? E0 : index == 1 ? E1 : E2;
}

public sealed class ThunkN(Func<Thunk, object> code, object[]? env) : Thunk(code)
{
    public object[]? Env = env;

    protected override void ReleaseEnv() => Env = null;

    protected override object? Slot(int index) => Env?[index];
}

public class ForgRuntimeException(string message) : Exception(message);

public sealed class CallCancelledException() : ForgRuntimeException("The call was cancelled.");

public sealed class Bytes(byte[] data)
{
    public readonly byte[] Data = data;

    public override bool Equals(object? other) => other is Bytes b && Data.AsSpan().SequenceEqual(b.Data);

    public override int GetHashCode()
    {
        var hash = new HashCode();
        hash.AddBytes(Data);
        return hash.ToHashCode();
    }

    public int CompareTo(Bytes other) => Math.Sign(Data.AsSpan().SequenceCompareTo(other.Data));
}

public sealed class StepLimitException : Exception;

public static class Budget
{
    [ThreadStatic] private static Action? _tick;
    private static bool _everSet;

    [ThreadStatic] private static long _stepsUsed;
    [ThreadStatic] private static long _stepLimit;

    public static long StepsLeft
    {
        set
        {
            _stepsUsed = 0;
            _stepLimit = value;
        }
    }

    public static void Step()
    {
        if (++_stepsUsed > _stepLimit) throw new StepLimitException();
        System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack();
    }

    public static Action? Tick
    {
        get => _everSet ? _tick : null;
        set
        {
            if (value is not null) _everSet = true;
            _tick = value;
        }
    }
}

public abstract class Fn(Func<Fn, object, object> code)
{
    private static readonly Func<Fn, object, object> ApplyCode = (f, arg) => f.Apply(arg);

    public readonly Func<Fn, object, object> Code = code;

    protected Fn() : this(ApplyCode)
    {
    }

    public virtual object Apply(object arg) => Code(this, arg);

    public virtual object Apply2(object a, object b) => Call(Apply(a), b);

    public virtual object Apply3(object a, object b, object c) => Call(Apply2(a, b), c);

    public static object Call(object f, object arg) => ((Fn)Thunk.Force(f)).Apply(arg);

    public static object Call2(object f, object a, object b) => ((Fn)Thunk.Force(f)).Apply2(a, b);

    public static object Call3(object f, object a, object b, object c) => ((Fn)Thunk.Force(f)).Apply3(a, b, c);

    public static Fn Of(Func<object, object> f) => new Native(f);

    public static Fn Of(Func<object, object, object> f) => new Native2(f);

    public static Fn Of(Func<object, object, object, object> f) => new Native3(f);

    public static Fn Of(Func<object, object, object, object, object> f) =>
        new Native3((a, b, c) => new Native(d => f(a, b, c, d)));
}

public sealed class Native(Func<object, object> f) : Fn
{
    public override object Apply(object arg) => f(arg);
}

public sealed class Native2(Func<object, object, object> f) : Fn
{
    public override object Apply(object a) => new Native(b => f(a, b));

    public override object Apply2(object a, object b) => f(a, b);
}

public sealed class Native3(Func<object, object, object, object> f) : Fn
{
    public override object Apply(object a) => new Native2((b, c) => f(a, b, c));

    public override object Apply2(object a, object b) => new Native(c => f(a, b, c));

    public override object Apply3(object a, object b, object c) => f(a, b, c);
}

public class Closure(Func<Fn, object, object> code) : Fn(code);

public sealed class Closure1(Func<Fn, object, object> code, object e0) : Closure(code)
{
    public readonly object E0 = e0;
}

public sealed class Closure2(Func<Fn, object, object> code, object e0, object e1) : Closure(code)
{
    public readonly object E0 = e0;
    public readonly object E1 = e1;
}

public sealed class Closure3(Func<Fn, object, object> code, object e0, object e1, object e2) : Closure(code)
{
    public readonly object E0 = e0;
    public readonly object E1 = e1;
    public readonly object E2 = e2;
}

public sealed class ClosureN(Func<Fn, object, object> code, object[] env) : Closure(code)
{
    public readonly object[] Env = env;
}

public sealed class PairClosure(object[] env, Func<object[], object, object, object> code) : Fn
{
    public override object Apply(object a) => new Native(b => code(env, a, b));

    public override object Apply2(object a, object b) => code(env, a, b);
}

public sealed class Shape(int tag, string name, string[]? fieldNames)
{
    public readonly int Tag = tag;
    public readonly string Name = name;
    public readonly string[]? FieldNames = fieldNames;
}

public abstract class Data(Shape shape)
{
    public readonly Shape Shape = shape;

    public int Tag => Shape.Tag;

    public string Name => Shape.Name;

    public string[]? FieldNames => Shape.FieldNames;

    public abstract int Count { get; }

    public abstract object this[int index] { get; set; }

    public IEnumerable<object> Items
    {
        get
        {
            for (var i = 0; i < Count; i++) yield return this[i];
        }
    }

    public static Data Of(int tag, string name, object[] fields, string[]? fieldNames = null) =>
        Of(new Shape(tag, name, fieldNames), fields);

    public static Data Of(Shape shape, object[] fields) => fields.Length switch
    {
        0 => new Data0(shape),
        1 => new Data1(shape, fields[0]),
        2 => new Data2(shape, fields[0], fields[1]),
        3 => new Data3(shape, fields[0], fields[1], fields[2]),
        4 => new Data4(shape, fields[0], fields[1], fields[2], fields[3]),
        5 => new Data5(shape, fields[0], fields[1], fields[2], fields[3], fields[4]),
        _ => new DataN(shape, fields)
    };

    public Data WithField(int index, object value)
    {
        var copy = Copy();
        copy[index] = value;
        return copy;
    }

    public abstract Data Copy();

    private static readonly Shape ConsShape = new(1, "Cons", null);
    private static readonly Shape JustShape = new(0, "Just", null);
    private static readonly Shape OkShape = new(0, "Ok", null);
    private static readonly Shape ErrShape = new(1, "Err", null);
    public static readonly Shape EntryShape = new(0, "Entry", ["key", "value"]);

    public static readonly Data Nil = new Data0(new Shape(0, "Nil", null));
    public static Data Cons(object head, object tail) => new Data2(ConsShape, head, tail);
    public static Data Nothing = new Data0(new Shape(1, "Nothing", null));
    public static Data Just(object v) => new Data1(JustShape, v);
    public static Data Ok(object v) => new Data1(OkShape, v);
    public static Data Err(object v) => new Data1(ErrShape, v);

    public static object FromEnumerable(IEnumerable<object> items)
    {
        object list = Nil;
        foreach (var item in items.Reverse()) list = Cons(item, list);
        return list;
    }

    public static object Reversed(object list)
    {
        object reversed = Nil;
        var d = (Data)Thunk.Force(list);
        while (d.Tag == 1)
        {
            Budget.Tick?.Invoke();
            reversed = Cons(d[0], reversed);
            d = (Data)Thunk.Force(d[1]);
        }

        return reversed;
    }

    public static IEnumerable<object> Enumerate(object list)
    {
        var d = (Data)Thunk.Force(list);
        while (d.Tag == 1)
        {
            Budget.Tick?.Invoke();
            yield return d[0];
            d = (Data)Thunk.Force(d[1]);
        }
    }
}

public sealed class Data0(Shape shape) : Data(shape)
{
    public override int Count => 0;

    public override object this[int index]
    {
        get => throw new IndexOutOfRangeException();
        set => throw new IndexOutOfRangeException();
    }

    public override Data Copy() => new Data0(Shape);
}

public sealed class Data1(Shape shape, object f0) : Data(shape)
{
    public object F0 = f0;

    public override int Count => 1;

    public override Data Copy() => new Data1(Shape, F0);

    public override object this[int index]
    {
        get => index == 0 ? F0 : throw new IndexOutOfRangeException();
        set
        {
            if (index != 0) throw new IndexOutOfRangeException();
            F0 = value;
        }
    }
}

public sealed class Data2(Shape shape, object f0, object f1) : Data(shape)
{
    public object F0 = f0;
    public object F1 = f1;

    public override int Count => 2;

    public override Data Copy() => new Data2(Shape, F0, F1);

    public override object this[int index]
    {
        get => index switch { 0 => F0, 1 => F1, _ => throw new IndexOutOfRangeException() };
        set
        {
            switch (index)
            {
                case 0: F0 = value; break;
                case 1: F1 = value; break;
                default: throw new IndexOutOfRangeException();
            }
        }
    }
}

public sealed class Data3(Shape shape, object f0, object f1, object f2) : Data(shape)
{
    public object F0 = f0;
    public object F1 = f1;
    public object F2 = f2;

    public override int Count => 3;

    public override Data Copy() => new Data3(Shape, F0, F1, F2);

    public override object this[int index]
    {
        get => index switch { 0 => F0, 1 => F1, 2 => F2, _ => throw new IndexOutOfRangeException() };
        set
        {
            switch (index)
            {
                case 0: F0 = value; break;
                case 1: F1 = value; break;
                case 2: F2 = value; break;
                default: throw new IndexOutOfRangeException();
            }
        }
    }
}

public sealed class Data4(Shape shape, object f0, object f1, object f2, object f3) : Data(shape)
{
    public object F0 = f0;
    public object F1 = f1;
    public object F2 = f2;
    public object F3 = f3;

    public override int Count => 4;

    public override Data Copy() => new Data4(Shape, F0, F1, F2, F3);

    public override object this[int index]
    {
        get => index switch { 0 => F0, 1 => F1, 2 => F2, 3 => F3, _ => throw new IndexOutOfRangeException() };
        set
        {
            switch (index)
            {
                case 0: F0 = value; break;
                case 1: F1 = value; break;
                case 2: F2 = value; break;
                case 3: F3 = value; break;
                default: throw new IndexOutOfRangeException();
            }
        }
    }
}

public sealed class Data5(Shape shape, object f0, object f1, object f2, object f3, object f4) : Data(shape)
{
    public object F0 = f0;
    public object F1 = f1;
    public object F2 = f2;
    public object F3 = f3;
    public object F4 = f4;

    public override int Count => 5;

    public override Data Copy() => new Data5(Shape, F0, F1, F2, F3, F4);

    public override object this[int index]
    {
        get => index switch { 0 => F0, 1 => F1, 2 => F2, 3 => F3, 4 => F4, _ => throw new IndexOutOfRangeException() };
        set
        {
            switch (index)
            {
                case 0: F0 = value; break;
                case 1: F1 = value; break;
                case 2: F2 = value; break;
                case 3: F3 = value; break;
                case 4: F4 = value; break;
                default: throw new IndexOutOfRangeException();
            }
        }
    }
}

public sealed class DataN(Shape shape, object[] fields) : Data(shape)
{
    public object[] Fields = fields;

    public override int Count => Fields.Length;

    public override object this[int index]
    {
        get => Fields[index];
        set => Fields[index] = value;
    }

    public override Data Copy() => new DataN(Shape, (object[])Fields.Clone());
}

public static class Prims
{
    private static object F(object o) => Thunk.Force(o);

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static object Add(object a, object b)
    {
        if (a is long x && b is long y)
        {
            var r = x + y;
            if (((r ^ x) & (r ^ y)) >= 0) return IntOf(r);
        }

        return AddAny(a, b);
    }

    private static object AddAny(object a, object b) => (F(a), F(b)) switch
    {
        (long x, long y) => long.IsNegative((x + y ^ x) & (x + y ^ y)) ? Int((BigInteger)x + y) : IntOf(x + y),
        (BigInteger or long, BigInteger or long) => Int(Big(a) + Big(b)),
        (double x, double y) => x + y,
        var (x, y) => throw Bad("+", x, y)
    };

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static object Sub(object a, object b)
    {
        if (a is long x && b is long y)
        {
            var r = x - y;
            if (((x ^ y) & (x ^ r)) >= 0) return IntOf(r);
        }

        return SubAny(a, b);
    }

    private static object SubAny(object a, object b) => (F(a), F(b)) switch
    {
        (long x, long y) => long.IsNegative((x ^ y) & (x - y ^ x)) ? Int((BigInteger)x - y) : IntOf(x - y),
        (BigInteger or long, BigInteger or long) => Int(Big(a) - Big(b)),
        (double x, double y) => x - y,
        var (x, y) => throw Bad("-", x, y)
    };

    public static object Mul(object a, object b) => (F(a), F(b)) switch
    {
        (long x, long y) => MulLong(x, y),
        (BigInteger or long, BigInteger or long) => Int(Big(a) * Big(b)),
        (double x, double y) => x * y,
        var (x, y) => throw Bad("*", x, y)
    };

    public static object Div(object a, object b) => (F(a), F(b)) switch
    {
        (long _, 0L) => Data.Err("division by zero"),
        (long x, long y) when y != -1 => Data.Ok(IntOf(x / y)),
        (BigInteger or long, BigInteger or long) when Big(b).IsZero => Data.Err("division by zero"),
        (BigInteger or long, BigInteger or long) => Data.Ok(Int(BigInteger.Divide(Big(a), Big(b)))),
        (double _, double y) when y == 0.0 => Data.Err("division by zero"),
        (double x, double y) => Data.Ok(x / y),
        var (x, y) => throw Bad("/", x, y)
    };

    public static object Mod(object a, object b) => (F(a), F(b)) switch
    {
        (long _, 0L) => Data.Err("division by zero"),
        (long x, long y) when y != -1 => Data.Ok(IntOf(x % y)),
        (BigInteger or long, BigInteger or long) when Big(b).IsZero => Data.Err("division by zero"),
        (BigInteger or long, BigInteger or long) => Data.Ok(Int(BigInteger.Remainder(Big(a), Big(b)))),
        (double _, double y) when y == 0.0 => Data.Err("division by zero"),
        (double x, double y) => Data.Ok(x % y),
        var (x, y) => throw Bad("%", x, y)
    };

    public static object Append(object a, object b)
    {
        var x = F(a);
        if (x is string s) return s + (string)F(b);
        return AppendList((Data)x, b, FewestCopied);
    }

    private static object AppendList(Data xs, object ys, int atOnce)
    {
        if (xs.Tag == 0) return F(ys);
        var first = Data.Cons(xs[0], ys);
        var last = first;
        for (var copied = 1; copied < atOnce && Evaluated(xs[1]) is Data rest; copied++)
        {
            if (rest.Tag == 0) return first;
            var next = Data.Cons(rest[0], ys);
            last[1] = next;
            last = next;
            xs = rest;
        }

        last[1] = AppendLater(xs[1], ys, Math.Min(2 * atOnce, MostCopied));
        return first;
    }

    private const int FewestCopied = 4;
    private const int MostCopied = 32;

    private static Thunk AppendLater(object xs, object ys, int atOnce) =>
        new Thunk3(AppendCode, xs, ys, IntOf(atOnce));

    private static readonly Func<Thunk, object> AppendCode = t =>
        t is Thunk3 { E0: { } xs, E1: { } ys, E2: long atOnce } ? AppendList((Data)F(xs), ys, (int)atOnce) : throw Lost();

    public static ForgRuntimeException Lost() => new("Internal error: a pending value has lost its inputs.");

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

    private static object TreeItems(object x)
    {
        var items = new List<object>();

        void Walk(object node, bool keysOnly)
        {
            var d = (Data)F(node);
            switch (d.Name)
            {
                case "Map.MapNode":
                    Walk(d[0], keysOnly);
                    items.Add(keysOnly ? d[1] : new Data2(Data.EntryShape, d[1], d[2]));
                    Walk(d[3], keysOnly);
                    break;
                case "Vector.VecNode":
                    Walk(d[0], keysOnly);
                    items.Add(d[1]);
                    Walk(d[2], keysOnly);
                    break;
            }
        }

        var data = (Data)F(x);
        if (data.Name == "Set.SetOf") Walk(data[0], true);
        else Walk(data, false);
        return Data.FromEnumerable(items);
    }

    private const int SmallMin = -1024;
    private const int SmallMax = 16383;
    private static readonly object?[] SmallInts = new object?[SmallMax - SmallMin + 1];

    public static object Int(BigInteger v) => v >= long.MinValue && v <= long.MaxValue ? IntOf((long)v) : v;

    public static bool AddFits(long x, long y) => ((x ^ (x + y)) & (y ^ (x + y))) >= 0;

    public static bool SubFits(long x, long y) => ((x ^ y) & (x ^ (x - y))) >= 0;

    public static bool MulFits(long x, long y) => Math.BigMul(x, y, out var low) == low >> 63;

    public static bool DivFits(long x, long y) => y is not (0 or -1);

    public static object Boxed(long small, object? big) => big ?? IntOf(small);

    public static long Unboxed(object value, ref object? big)
    {
        if (value is long small) return small;
        big = value;
        return 0;
    }

    public static object IntOf(long v)
    {
        var i = int.CreateSaturating(v);
        if (i < SmallMin || i > SmallMax) return v;
        return SmallInts[i - SmallMin] ??= v;
    }

    public static BigInteger Big(object o) => Thunk.Force(o) switch
    {
        long l => l,
        var x => (BigInteger)x
    };

    private static object MulLong(long x, long y)
    {
        var high = Math.BigMul(x, y, out long low);
        return high == low >> 63 ? IntOf(low) : Int((BigInteger)x * y);
    }

    public static bool IntEquals(object value, object constant) =>
        ReferenceEquals(value, constant) || (value is long x && constant is long y ? x == y : value is BigInteger b && constant is BigInteger c && b.Equals(c));

    public static readonly object True = true;
    public static readonly object False = false;

    public static object Bool(bool b) => b ? True : False;

    public static object Eq(object a, object b) => Bool(Equal(a, b));
    public static object Neq(object a, object b) => Bool(!Equal(a, b));

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static bool Equal(object a, object b) => a is long x && b is long y ? x == y : EqualAny(a, b);

    private static bool EqualAny(object a, object b)
    {
        var x = F(a);
        var y = F(b);
        if (x is long p && y is long q) return p == q;
        if (x is string s && y is string t) return string.Equals(s, t);
        if (TreeKind(x) != Tree.None) return Equal(TreeItems(x), TreeItems(y));
        switch (x)
        {
            case Data dx when y is Data dy:
                if (dx.Shape != dy.Shape && (dx.Tag != dy.Tag || dx.Name != dy.Name || dx.Count != dy.Count)) return false;
                for (var i = 0; i < dx.Count; i++)
                    if (!Equal(dx[i], dy[i])) return false;
                return true;
            case Fn:
                throw new ForgRuntimeException("Functions cannot be compared.");
            default:
                return x.Equals(y);
        }
    }

    public static int Compare(object a, object b)
    {
        var x = F(a);
        var y = F(b);
        switch (x, y)
        {
            case (long i, long j): return i.CompareTo(j);
            case (BigInteger or long, BigInteger or long): return Big(x).CompareTo(Big(y));
            case (double d, double e): return Math.Sign(d.CompareTo(e));
            case (string s, string t): return CompareCodePoints(s, t);
            case (bool p, bool q): return p.CompareTo(q);
            case (Bytes p, Bytes q): return p.CompareTo(q);
            case (Data, Data) when TreeKind(x) != Tree.None:
                return Compare(TreeItems(x), TreeItems(y));
            case (Data dx, Data dy):
                if (dx.Tag != dy.Tag) return dx.Tag < dy.Tag ? -1 : 1;
                for (var i = 0; i < Math.Min(dx.Count, dy.Count); i++)
                {
                    var c = Compare(dx[i], dy[i]);
                    if (c != 0) return c;
                }
                return 0;
            case (Fn, _):
                throw new ForgRuntimeException("Functions cannot be compared.");
            default:
                throw Bad("compare", x, y);
        }
    }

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

    public static object Lt(object a, object b) => Bool(Less(a, b));
    public static object Le(object a, object b) => Bool(LessOrEqual(a, b));
    public static object Gt(object a, object b) => Bool(Greater(a, b));
    public static object Ge(object a, object b) => Bool(GreaterOrEqual(a, b));

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static bool Less(object a, object b) => a is long x && b is long y ? x < y : Compare(a, b) < 0;

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static bool LessOrEqual(object a, object b) => a is long x && b is long y ? x <= y : Compare(a, b) <= 0;

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static bool Greater(object a, object b) => a is long x && b is long y ? x > y : Compare(a, b) > 0;

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static bool GreaterOrEqual(object a, object b) => a is long x && b is long y ? x >= y : Compare(a, b) >= 0;

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static bool NotEqual(object a, object b) => !Equal(a, b);

    public static bool IsTrue(object b) => ReferenceEquals(b, True) || (!ReferenceEquals(b, False) && (bool)F(b));

    public static object Field(object record, int index) => ((Data)F(record))[index];

    internal static readonly Func<Thunk, object> FieldCode = t => Field(((Thunk2)t).E0!, (int)((Thunk2)t).E1!);

    public static object LazyField(object record, int index)
    {
        var r = Thunk.AsThunk(record) is { IsDone: true } t ? t.Value : record;
        return r is Data d ? d[index] : new Thunk2(FieldCode, record, index);
    }

    public static object? FieldIfReady(object record, int index)
    {
        var r = Thunk.AsThunk(record) is { IsDone: true } t ? t.Value : record;
        return r is Data d ? d[index] : null;
    }

    public static object? Evaluated(object? o) => Thunk.AsThunk(o) is { } t ? t.IsDone ? t.Value : null : o;

    public static object? Settled(object? o)
    {
        var v = Evaluated(o);
        return v is long or double or BigInteger or string or bool ? v : null;
    }

    public static object Copy(object record)
    {
        return ((Data)F(record)).Copy();
    }

    public static object Update(object record, int index, object value) =>
        ((Data)F(record)).WithField(index, value);

    public static object Concat(object[] parts)
    {
        var sb = new StringBuilder();
        foreach (var p in parts) sb.Append((string)F(p));
        return sb.ToString();
    }

    public static object ShowInterpolated(object v) => F(v) is string s ? s : Show(v);

    public static string Show(object v)
    {
        var x = F(v);
        switch (x)
        {
            case string s:
                return "\"" + s.Replace("\\", "\\\\").Replace("\"", "\\\"") + "\"";
            case long l:
                return l.ToString(System.Globalization.CultureInfo.InvariantCulture);
            case BigInteger i:
                return i.ToString(System.Globalization.CultureInfo.InvariantCulture);
            case double d:
                var r = d.ToString("R", System.Globalization.CultureInfo.InvariantCulture);
                return r.Contains('.') || r.Contains('E') || r.Contains("Infinity") || r.Contains("NaN") ? r : r + ".0";
            case bool b:
                return b ? "True" : "False";
            case Bytes bytes:
                return "Bytes.fromList [" + string.Join(", ", bytes.Data) + "]";
            case Data { Name: "Nil" or "Cons" }:
                return "[" + string.Join(", ", Data.Enumerate(x).Select(Show)) + "]";
            case Data when TreeKind(x) != Tree.None:
                return TreeKind(x) + ".fromList " + Show(TreeItems(x));
            case Data { FieldNames: not null } rec:
                return "{ " + string.Join(", ", rec.FieldNames.Select((n, i) => $"{n} = {Show(rec[i])}")) + " }";
            case Data d:
                if (d.Count == 0) return d.Name;
                return d.Name + " " + string.Join(" ", d.Items.Select(f =>
                {
                    var s = Show(f);
                    var fx = F(f);
                    var needsParens = TreeKind(fx) != Tree.None || fx is Bytes
                                      || fx is Data { Count: > 0, FieldNames: null } fd && fd.Name is not ("Nil" or "Cons")
                                      || (fx is long fl && fl < 0) || (fx is BigInteger bi && bi.Sign < 0) || (fx is double dd && dd < 0);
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
