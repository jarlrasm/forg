namespace Forg.Runtime;

public sealed class BigStack : TaskScheduler
{
    public const int StackSize = 256 * 1024 * 1024;

    public static readonly BigStack Scheduler = new();

    private static readonly TimeSpan IdleTime = TimeSpan.FromSeconds(1);

    private readonly object _gate = new();
    private readonly List<Worker> _idle = [];

    public static Task<T> Run<T>(Func<T> work) =>
        Task.Factory.StartNew(work, CancellationToken.None, TaskCreationOptions.DenyChildAttach, Scheduler);

    protected override void QueueTask(Task task)
    {
        Worker? resting = null;
        lock (_gate)
        {
            if (_idle.Count > 0)
            {
                resting = _idle[^1];
                _idle.RemoveAt(_idle.Count - 1);
                resting.Next = task;
            }
        }

        if (resting is not null) resting.Wake.Release();
        else new Thread(() => Work(new Worker(), task), StackSize) { IsBackground = true }.Start();
    }

    private void Work(Worker worker, Task first)
    {
        Task? task = first;
        while (task is not null)
        {
            TryExecuteTask(task);
            task = NextFor(worker);
        }
    }

    private Task? NextFor(Worker worker)
    {
        lock (_gate)
        {
            worker.Next = null;
            _idle.Add(worker);
        }

        if (worker.Wake.Wait(IdleTime)) return worker.Next;

        lock (_gate)
        {
            if (_idle.Remove(worker)) return null;
        }

        worker.Wake.Wait();
        return worker.Next;
    }

    protected override bool TryExecuteTaskInline(Task task, bool taskWasPreviouslyQueued) => false;

    protected override IEnumerable<Task>? GetScheduledTasks() => null;

    private sealed class Worker
    {
        public readonly SemaphoreSlim Wake = new(0, 1);
        public Task? Next;
    }
}
