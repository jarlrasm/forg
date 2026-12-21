namespace Forg.Runtime;

/// <summary>The state of a simulated world: input still to be read, files, and the effects so far.</summary>
public sealed class SimulationState(IEnumerable<string> input)
{
    public readonly Queue<string> Input = new(input);
    public readonly Dictionary<string, string> Files = new();
    public readonly List<object> Events = [];
    private bool _sinceBarrier;

    public void Record(object? ev)
    {
        if (ev is null) return;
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

/// <summary>
/// `simulate input effect` runs an effect against a fake world and returns the effects as a list of
/// `Event` values. Effects run one at a time, in the order they are added to the world, so the result is
/// deterministic and can be checked by compile-time tests. Must agree with the `Event` type in the prelude.
/// </summary>
public static class Simulation
{
    public static object Print(string s) => new Data(0, "Print", [s]);
    public static readonly object ReadLine = new Data(1, "ReadLine", []);
    public static object ReadFile(string path) => new Data(2, "ReadFile", [path]);
    public static object WriteFile(string path, string text) => new Data(3, "WriteFile", [path, text]);
    public static object Sleep(System.Numerics.BigInteger ms) => new Data(4, "Sleep", [ms]);
    public static readonly object BarrierEvent = new Data(5, "Barrier", []);
    public static object DotNet(string member) => new Data(6, "DotNet", [member]);

    public static object Run(object input, object effect)
    {
        var state = new SimulationState(Data.Enumerate(input).Select(x => (string)Thunk.Force(x)));
        Thunk.Force(Fn.Call(effect, World.Simulated(state)));
        return Data.FromEnumerable(state.Events);
    }
}
