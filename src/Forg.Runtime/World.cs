using System.Collections.Concurrent;
using System.Collections.Immutable;

namespace Forg.Runtime;

/// <summary>A node in the effect graph: something that runs (or a barrier waiting for other nodes).</summary>
public sealed class Node
{
    private static int _nextId;

    public readonly int Id;
    public readonly string Label;
    public readonly Task Task;

    public Node(string label, Task task)
    {
        Id = Interlocked.Increment(ref _nextId);
        Label = label;
        Task = task;
    }

    public static readonly Node Start = new("start", Task.CompletedTask);
}

/// <summary>
/// An immutable description of effects. <see cref="Barrier"/> is what every new effect has to wait for;
/// <see cref="Pending"/> are the effects added since that barrier, which may run in parallel.
/// </summary>
public sealed class World
{
    public readonly Node Barrier;
    public readonly ImmutableList<Node> Pending;

    /// <summary>Set for a simulated world (see <see cref="Simulation"/>): effects are recorded, not run.</summary>
    public readonly SimulationState? Sim;

    public World(Node barrier, ImmutableList<Node> pending, SimulationState? sim = null)
    {
        Barrier = barrier;
        Pending = pending;
        Sim = sim;
    }

    public static World Initial() => new(Node.Start, ImmutableList<Node>.Empty);

    public static World Simulated(SimulationState sim) => new(Node.Start, ImmutableList<Node>.Empty, sim);

    public World Add(Node node) => new(Barrier, Pending.Add(node));

    /// <summary>`!`: everything so far must finish before anything added later starts.</summary>
    public World WithBarrier()
    {
        if (Sim is { } sim)
        {
            sim.Barrier();
            return this;
        }

        if (Pending.IsEmpty) return this;
        var all = Pending.Add(Barrier);
        var node = new Node("barrier", Task.WhenAll(all.Select(n => n.Task)).ContinueWith(_ => { },
            TaskContinuationOptions.ExecuteSynchronously));
        Graph.Record(node, all);
        return new World(node, ImmutableList<Node>.Empty);
    }

    /// <summary>`&`: join two branches of the graph.</summary>
    public static World Merge(World a, World b)
    {
        if (a.Sim is not null) return a;
        var pending = a.Pending.AddRange(b.Pending.Where(n => !a.Pending.Contains(n)));
        if (ReferenceEquals(a.Barrier, b.Barrier)) return new World(a.Barrier, pending);
        var both = ImmutableList.Create(a.Barrier, b.Barrier);
        var node = new Node("join", Task.WhenAll(a.Barrier.Task, b.Barrier.Task).ContinueWith(_ => { },
            TaskContinuationOptions.ExecuteSynchronously));
        Graph.Record(node, both);
        return new World(node, pending);
    }

    /// <summary>Completes when everything described by this world has run.</summary>
    public Task Completion => Task.WhenAll(Pending.Add(Barrier).Select(n => n.Task));
}

/// <summary>Records the effect graph so it can be printed with --dump-graph.</summary>
public static class Graph
{
    public static bool Enabled;
    private static readonly ConcurrentQueue<string> Lines = new();

    public static void Record(Node node, IEnumerable<Node> dependsOn)
    {
        if (!Enabled) return;
        var deps = string.Join(", ", dependsOn.Where(d => d != Node.Start).Select(d => "#" + d.Id));
        Lines.Enqueue(deps.Length == 0 ? $"#{node.Id} {node.Label}" : $"#{node.Id} {node.Label} <- {deps}");
    }

    public static IEnumerable<string> Dump() => Lines.OrderBy(l => int.Parse(l[1..l.IndexOf(' ')]));
}
