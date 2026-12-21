using System.Collections.Immutable;

namespace Forg.Runtime;

/// <summary>Building blocks for effects, and the World operators `&` and `!`.</summary>
public static class Effects
{
    private static World W(object o) => (World)Thunk.Force(o);

    /// <summary>Unwraps a finished task, rethrowing the original exception.</summary>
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
            TaskContinuationOptions.DenyChildAttach, TaskScheduler.Default);

    private sealed class Chain
    {
        public Task Last = Task.CompletedTask;
    }

    private static readonly System.Runtime.CompilerServices.ConditionalWeakTable<object, Chain> Chains = new();

    /// <summary>
    /// Like <see cref="After(Node, Func{object})"/>, but effects on the same mutable object (a `Ref`, a .NET
    /// object) also wait for each other, in the order they were added, so they never run at the same time.
    /// </summary>
    private static Task<object> After(Node barrier, Func<object> action, object? serializeOn)
    {
        if (serializeOn is null) return After(barrier, action);
        var chain = Chains.GetValue(serializeOn, _ => new Chain());
        lock (chain)
        {
            var task = Task.WhenAll(barrier.Task, chain.Last).ContinueWith(_ => action(), CancellationToken.None,
                TaskContinuationOptions.DenyChildAttach, TaskScheduler.Default);
            chain.Last = task;
            return task;
        }
    }

    /// <summary>An effect without a result: runs after the world's barrier.</summary>
    public static World Do(object world, string label, Action action, Func<SimulationState, object?> simulate,
        object? serializeOn = null)
    {
        var w = W(world);
        if (w.Sim is { } sim)
        {
            sim.Record(simulate(sim));
            return w;
        }

        var node = new Node(label, After(w.Barrier, () =>
        {
            action();
            return null!;
        }, serializeOn));
        Graph.Record(node, [w.Barrier]);
        return w.Add(node);
    }

    /// <summary>
    /// An effect with a result. The continuation is called right away with a lazy promise of the result,
    /// on its own task, so that building the rest of the graph never waits for the effect unless the
    /// continuation forces the result.
    /// </summary>
    public static World WithResult(object world, string label, Func<object> produce,
        Func<SimulationState, (object? Event, object Result)> simulate, object continuation, object? serializeOn = null)
    {
        var w = W(world);
        if (w.Sim is { } sim)
        {
            // Simulated effects run immediately and in order, so the result is known right away.
            var (ev, result) = simulate(sim);
            sim.Record(ev);
            return W(Fn.Call(Fn.Call(continuation, result), w));
        }

        var task = After(w.Barrier, produce, serializeOn);
        var node = new Node(label, task);
        Graph.Record(node, [w.Barrier]);
        var w1 = w.Add(node);
        var promise = Thunk.FromTask(task);

        var build = Task.Run(() => W(Fn.Call(Fn.Call(continuation, promise), w1)));
        var barrier = new Node("continuation", build.ContinueWith(t => t.Result.Barrier.Task).Unwrap());
        var rest = new Node("continuation", build.ContinueWith(t => t.Result.Completion).Unwrap());
        return new World(barrier, w1.Pending.Add(rest));
    }

    /// <summary>`a & b` for worlds or effects.</summary>
    public static object Merge(object a, object b)
    {
        var x = Thunk.Force(a);
        if (x is World wa) return World.Merge(wa, W(b));
        return Fn.Of(w => World.Merge(W(Fn.Call(x, w)), W(Fn.Call(b, w))));
    }

    /// <summary>Postfix `x!` for a world or an effect.</summary>
    public static object Barrier(object a)
    {
        var x = Thunk.Force(a);
        if (x is World w) return w.WithBarrier();
        return Fn.Of(world => W(Fn.Call(x, world)).WithBarrier());
    }

    /// <summary>Infix `a ! b`: a (a world or an effect) finishes, then the effect b.</summary>
    public static object Then(object a, object b)
    {
        var x = Thunk.Force(a);
        if (x is World w) return Fn.Call(b, w.WithBarrier());
        return Fn.Of(world => Fn.Call(b, W(Fn.Call(x, world)).WithBarrier()));
    }

    /// <summary>Runs `main` and waits for every effect to finish. Returns the process exit code.</summary>
    public static int RunMain(object main, string[] args)
    {
        ThreadPool.SetMinThreads(Math.Max(64, Environment.ProcessorCount * 4), 64);
        Graph.Enabled = Environment.GetEnvironmentVariable("FORG_DUMP_GRAPH") == "1";
        var exit = 0;
        var thread = new Thread(() =>
        {
            try
            {
                var world = W(Fn.Call(main, World.Initial()));
                world.Completion.GetAwaiter().GetResult();
            }
            catch (Exception e)
            {
                Console.Out.Flush();
                foreach (var message in Messages(e)) Console.Error.WriteLine($"forg: {message}");
                exit = 1;
            }
        }, 256 * 1024 * 1024);
        thread.Start();
        thread.Join();
        Console.Out.Flush();
        if (Graph.Enabled)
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
