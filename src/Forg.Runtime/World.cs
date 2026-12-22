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

public sealed class Call
{
    private static int _nextId;

    private readonly object _gate = new();
    private readonly List<object> _cleanups = [];
    private readonly List<Task> _cleanupRuns = [];
    private readonly SimulationState? _sim;
    private readonly CancellationTokenSource _token = new();
    private bool _cancelled;
    private bool _ended;

    public readonly int Id;
    public string Label;

    public Call(string label, SimulationState? sim = null)
    {
        Id = Interlocked.Increment(ref _nextId);
        Label = label;
        _sim = sim;
    }

    public bool Cancelled
    {
        get
        {
            lock (_gate) return _cancelled;
        }
    }

    public CancellationToken Token => _token.Token;

    public bool Ended
    {
        get
        {
            lock (_gate) return _ended;
        }
    }

    public void Cancel()
    {
        lock (_gate)
        {
            if (_ended || _cancelled) return;
            _cancelled = true;
            _token.Cancel();
            foreach (var cleanup in _cleanups) StartCleanup(cleanup);
        }
    }

    public void CancelAfter(int ms)
    {
        if (ms <= 0) return;
        Task.Delay(ms).ContinueWith(_ => Cancel(), TaskScheduler.Default);
    }

    public void OnCancel(object cleanup)
    {
        lock (_gate)
        {
            if (_ended) return;
            if (_cancelled) StartCleanup(cleanup);
            else _cleanups.Add(cleanup);
        }
    }

    private void StartCleanup(object cleanup)
    {
        var call = new Call(Label + " (cancelled)", _sim);
        if (_sim is { } sim)
        {
            Thunk.Force(Fn.Call(cleanup, World.ForCall(call, sim)));
            return;
        }

        var run = BigStack.Run(() => (World)Thunk.Force(Fn.Call(cleanup, World.ForCall(call))))
            .ContinueWith(t => t.Result.Completion, CancellationToken.None, TaskContinuationOptions.DenyChildAttach,
                TaskScheduler.Default)
            .Unwrap();
        _cleanupRuns.Add(call.Finish(run));
    }

    public Task Finish(Task graph) =>
        graph.ContinueWith(_ => { }, CancellationToken.None, TaskContinuationOptions.ExecuteSynchronously,
                TaskScheduler.Default)
            .ContinueWith(_ =>
            {
                Task[] cleanups;
                lock (_gate)
                {
                    _ended = true;
                    cleanups = [.. _cleanupRuns];
                }

                _token.Dispose();

                return Task.WhenAll(cleanups).ContinueWith(_ =>
                {
                    var errors = Failures(graph).Concat(cleanups.SelectMany(Failures)).ToList();
                    if (errors.Count == 1) System.Runtime.ExceptionServices.ExceptionDispatchInfo.Throw(errors[0]);
                    if (errors.Count > 1) throw new AggregateException(errors);
                }, CancellationToken.None, TaskContinuationOptions.ExecuteSynchronously, TaskScheduler.Default);
            }, CancellationToken.None, TaskContinuationOptions.ExecuteSynchronously, TaskScheduler.Default)
            .Unwrap();

    public static Task Start(string label, Func<Call, World> build)
    {
        var call = new Call(label);
        var graph = BigStack.Run(() => build(call))
            .ContinueWith(t => t.Result.Completion, CancellationToken.None, TaskContinuationOptions.DenyChildAttach,
                TaskScheduler.Default)
            .Unwrap();
        return call.Finish(graph);
    }

    private static IEnumerable<Exception> Failures(Task task) =>
        task.Exception is { } e ? e.Flatten().InnerExceptions.Where(x => x is not CallCancelledException) : [];
}

public sealed class World
{
    public readonly Node Barrier;
    public readonly ImmutableList<Node> Pending;
    public readonly Call Call;

    public readonly SimulationState? Sim;

    public World(Node barrier, ImmutableList<Node> pending, Call call, SimulationState? sim = null)
    {
        Barrier = barrier;
        Pending = pending;
        Call = call;
        Sim = sim;
    }

    public static World ForCall(Call call) => new(Node.Start, ImmutableList<Node>.Empty, call);

    public static World ForCall(Call call, SimulationState sim) => new(Node.Start, ImmutableList<Node>.Empty, call, sim);

    public static World Simulated(SimulationState sim) => ForCall(new Call("simulate", sim), sim);

    public World Add(Node node) => new(Barrier, Pending.Add(node), Call, Sim);

    public World WithBarrier()
    {
        if (Sim is { } sim)
        {
            sim.Barrier();
            return this;
        }

        if (Pending.IsEmpty) return this;
        var all = Pending.Add(Barrier);
        var node = new Node("barrier", Task.WhenAll(all.Select(n => n.Task)));
        Graph.Record(node, all, Call);
        return new World(node, ImmutableList<Node>.Empty, Call);
    }

    public static World Merge(World a, World b)
    {
        if (!ReferenceEquals(a.Call, b.Call))
            throw new ForgRuntimeException(
                "These two Worlds belong to different calls, so they cannot be merged. A World cannot be kept and used by another call.");
        if (a.Sim is not null) return a;
        var pending = a.Pending.AddRange(b.Pending.Where(n => !a.Pending.Contains(n)));
        if (ReferenceEquals(a.Barrier, b.Barrier)) return new World(a.Barrier, pending, a.Call);
        var both = ImmutableList.Create(a.Barrier, b.Barrier);
        var node = new Node("join", Task.WhenAll(a.Barrier.Task, b.Barrier.Task));
        Graph.Record(node, both, a.Call);
        return new World(node, pending, a.Call);
    }

    public Task Completion => Task.WhenAll(Pending.Add(Barrier).Select(n => n.Task));
}

public static class Graph
{
    public static bool Enabled;
    private static readonly ConcurrentQueue<(Call Call, Node Node, string Line)> Lines = new();

    public static void Record(Node node, IEnumerable<Node> dependsOn, Call call)
    {
        if (!Enabled) return;
        var deps = string.Join(", ", dependsOn.Where(d => d != Node.Start).Select(d => "#" + d.Id));
        Lines.Enqueue((call, node, deps.Length == 0 ? $"#{node.Id} {node.Label}" : $"#{node.Id} {node.Label} <- {deps}"));
    }

    public static IEnumerable<string> Dump() =>
        Lines.GroupBy(l => l.Call)
            .OrderBy(g => g.Key.Id)
            .SelectMany(g => g.OrderBy(l => l.Node.Id).Select(l => l.Line).Prepend($"-- call #{g.Key.Id} {g.Key.Label} --"));
}
