using System.Collections.Concurrent;
using System.Collections.Immutable;

namespace Forg.Runtime;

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

public sealed class World
{
    public readonly Node Barrier;
    public readonly ImmutableList<Node> Pending;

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

    public Task Completion => Task.WhenAll(Pending.Add(Barrier).Select(n => n.Task));
}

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
