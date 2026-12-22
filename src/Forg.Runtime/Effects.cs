using System.Collections.Immutable;

namespace Forg.Runtime;

public static class Effects
{
    private static World W(object o) => (World)Thunk.Force(o);

    public static object Await(Task<object> task)
    {
        try
        {
            return task.GetAwaiter().GetResult();
        }
        catch (ForgRuntimeException)
        {
            throw;
        }
        catch (Exception e)
        {
            throw new ForgRuntimeException(e.Message);
        }
    }

    private static Task<object> After(Node barrier, Func<object> action) =>
        barrier.Task.ContinueWith(_ => action(), CancellationToken.None,
            TaskContinuationOptions.DenyChildAttach, BigStack.Scheduler);

    private static Func<object> Unless(Call call, Func<object> action) =>
        () => call.Cancelled ? throw new CallCancelledException() : action();

    private static World Open(object world)
    {
        var w = W(world);
        if (w.Sim is null && w.Call.Ended)
            throw new ForgRuntimeException(
                "This World belongs to a call that has ended. A World cannot be kept and used by another call.");
        return w;
    }

    private sealed class Chain
    {
        public readonly SemaphoreSlim Running = new(1, 1);
        public readonly List<Entry> Waiting = [];
        public long Next;
    }

    private sealed class Entry(long order, Task barrier)
    {
        public readonly long Order = order;
        public readonly Task Barrier = barrier;
        public readonly TaskCompletionSource Done = new(TaskCreationOptions.RunContinuationsAsynchronously);
    }

    private static readonly System.Runtime.CompilerServices.ConditionalWeakTable<object, Chain> Chains = new();

    private static Task<object> After(Node barrier, Func<object> action, object? serializeOn)
    {
        if (serializeOn is null) return After(barrier, action);
        var chain = Chains.GetValue(serializeOn, _ => new Chain());
        Entry entry;
        lock (chain)
        {
            entry = new Entry(chain.Next++, barrier.Task);
            chain.Waiting.Add(entry);
        }

        return barrier.Task.ContinueWith(_ =>
            {
                Task[] earlier;
                lock (chain)
                    earlier = chain.Waiting.Where(e => e.Order < entry.Order && e.Barrier.IsCompleted)
                        .Select(e => (Task)e.Done.Task).ToArray();
                return Task.WhenAll(earlier);
            }, CancellationToken.None, TaskContinuationOptions.DenyChildAttach, TaskScheduler.Default)
            .Unwrap()
            .ContinueWith(_ => chain.Running.WaitAsync(), CancellationToken.None,
                TaskContinuationOptions.DenyChildAttach, TaskScheduler.Default)
            .Unwrap()
            .ContinueWith(_ =>
            {
                try
                {
                    return action();
                }
                finally
                {
                    chain.Running.Release();
                    lock (chain) chain.Waiting.Remove(entry);
                    entry.Done.SetResult();
                }
            }, CancellationToken.None, TaskContinuationOptions.DenyChildAttach, BigStack.Scheduler);
    }

    public static World Do(object world, string label, Action action, Func<SimulationState, object?> simulate,
        object? serializeOn = null)
    {
        var w = Open(world);
        if (w.Sim is { } sim)
        {
            if (!w.Call.Cancelled) sim.Record(simulate(sim));
            return w;
        }

        var node = new Node(label, After(w.Barrier, Unless(w.Call, () =>
        {
            action();
            return null!;
        }), serializeOn));
        Graph.Record(node, [w.Barrier], w.Call);
        return w.Add(node);
    }

    public static World WithResult(object world, string label, Func<object> produce,
        Func<SimulationState, (object? Event, object Result)> simulate, object continuation, object? serializeOn = null)
    {
        var w = Open(world);
        if (w.Sim is { } sim)
        {
            if (w.Call.Cancelled) return w;
            var (ev, result) = simulate(sim);
            sim.Record(ev);
            return W(Fn.Call(Fn.Call(continuation, result), w));
        }

        var task = After(w.Barrier, Unless(w.Call, produce), serializeOn);
        var node = new Node(label, task);
        Graph.Record(node, [w.Barrier], w.Call);
        var w1 = w.Add(node);
        var promise = Thunk.FromTask(task);

        var build = BigStack.Run(() => W(Fn.Call(Fn.Call(continuation, promise), w1)));
        var barrier = new Node("continuation", build.ContinueWith(t => t.Result.Barrier.Task).Unwrap());
        var rest = new Node("continuation", build.ContinueWith(t => t.Result.Completion).Unwrap());
        return new World(barrier, w1.Pending.Add(rest), w.Call);
    }

    public static object Merge(object a, object b)
    {
        var x = Thunk.Force(a);
        if (x is World wa) return World.Merge(wa, W(b));
        return Fn.Of(w => World.Merge(W(Fn.Call(x, w)), W(Fn.Call(b, w))));
    }

    public static object Barrier(object a)
    {
        var x = Thunk.Force(a);
        if (x is World w) return w.WithBarrier();
        return Fn.Of(world => W(Fn.Call(x, world)).WithBarrier());
    }

    public static object Then(object a, object b)
    {
        var x = Thunk.Force(a);
        if (x is World w) return Fn.Call(b, w.WithBarrier());
        return Fn.Of(world => Fn.Call(b, W(Fn.Call(x, world)).WithBarrier()));
    }

    public static int RunMain(object main, string[] args)
    {
        ThreadPool.SetMinThreads(Math.Max(64, Environment.ProcessorCount * 4), 64);
        Graph.Configure(Environment.GetEnvironmentVariable("FORG_DUMP_GRAPH"));
        var exit = 0;
        var thread = new Thread(() =>
        {
            try
            {
                Call.Start("main", call => W(Fn.Call(main, World.ForCall(call)))).GetAwaiter().GetResult();
            }
            catch (Exception e)
            {
                Console.Out.Flush();
                foreach (var message in Messages(e)) Console.Error.WriteLine($"forg: {message}");
                exit = 1;
            }
        }, BigStack.StackSize);
        thread.Start();
        thread.Join();
        Console.Out.Flush();
        if (Graph.JsonFile is not null) Graph.WriteJson();
        else if (Graph.Enabled)
        {
            Console.Error.WriteLine("-- effect graph --");
            foreach (var line in Graph.Dump()) Console.Error.WriteLine(line);
        }
        return exit;
    }

    private static IEnumerable<string> Messages(Exception e) => e switch
    {
        AggregateException ae => ae.Flatten().InnerExceptions.SelectMany(Messages).Distinct(),
        ForgRuntimeException fe => [fe.Message],
        _ when e.InnerException is not null => Messages(e.InnerException),
        _ => [e.Message]
    };
}
