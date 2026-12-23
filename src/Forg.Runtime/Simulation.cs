namespace Forg.Runtime;

public sealed class SimulationState(IEnumerable<string> input)
{
    public readonly Queue<string> Input = new(input);
    public readonly Dictionary<string, string> Files = new();
    public readonly List<object> Events = [];
    public long Clock;
    private bool _sinceBarrier;

    public void Record(object? ev)
    {
        if (ev is null) return;
        Thunk.NoteEffect();
        Events.Add(ev);
        _sinceBarrier = true;
    }

    public void Barrier()
    {
        if (!_sinceBarrier) return;
        Events.Add(Simulation.BarrierEvent);
        _sinceBarrier = false;
    }
}

public static class Simulation
{
    public static object Print(string s) => Data.Of(0, "Print", [s]);
    public static readonly object ReadLine = Data.Of(1, "ReadLine", []);
    public static object ReadFile(string path) => Data.Of(2, "ReadFile", [path]);
    public static object WriteFile(string path, string text) => Data.Of(3, "WriteFile", [path, text]);
    public static object Sleep(System.Numerics.BigInteger ms) => Data.Of(4, "Sleep", [Prims.Int(ms)]);
    public static readonly object BarrierEvent = Data.Of(5, "Barrier", []);
    public static object DotNet(string member) => Data.Of(6, "DotNet", [member]);
    public static object PrintError(string s) => Data.Of(7, "PrintError", [s]);
    public static object WriteBytes(string path, int count) => Data.Of(8, "WriteBytes", [path, Prims.IntOf(count)]);
    public static object Exit(System.Numerics.BigInteger code) => Data.Of(9, "Exit", [Prims.Int(code)]);
    public static object ListFiles(string path) => Data.Of(10, "ListFiles", [path]);
    public static object CreateFolder(string path) => Data.Of(11, "CreateFolder", [path]);
    public static object Render(string html) => Data.Of(12, "Render", [html]);
    public static object Dom(string what) => Data.Of(13, "Dom", [what]);
    public static readonly object Cancel = Data.Of(14, "Cancel", []);
    public static object RunProcess(string program, IEnumerable<string> args) =>
        Data.Of(15, "RunProcess", [program, Data.FromEnumerable(args.Select(a => (object)a))]);

    public static object Run(object input, object effect)
    {
        var state = new SimulationState(Data.Enumerate(input).Select(x => (string)Thunk.Force(x)));
        Thunk.Force(Fn.Call(effect, World.Simulated(state)));
        return Data.FromEnumerable(state.Events);
    }

    public static object RunValue(object input, object effect)
    {
        var state = new SimulationState(Data.Enumerate(input).Select(x => (string)Thunk.Force(x)));
        object? value = null;
        var given = false;
        var continuation = Fn.Of((v, w) =>
        {
            if (!given)
            {
                given = true;
                value = v;
            }

            return w;
        });
        Thunk.Force(Fn.Call(Fn.Call(effect, continuation), World.Simulated(state)));
        return given ? Data.Just(value!) : Data.Nothing;
    }
}
