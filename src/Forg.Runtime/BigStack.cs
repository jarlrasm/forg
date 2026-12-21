namespace Forg.Runtime;

public sealed class BigStack : TaskScheduler
{
    public const int StackSize = 256 * 1024 * 1024;

    public static readonly BigStack Scheduler = new();

    public static Task<T> Run<T>(Func<T> work) =>
        Task.Factory.StartNew(work, CancellationToken.None, TaskCreationOptions.DenyChildAttach, Scheduler);

    protected override void QueueTask(Task task) =>
        new Thread(() => TryExecuteTask(task), StackSize) { IsBackground = true }.Start();

    protected override bool TryExecuteTaskInline(Task task, bool taskWasPreviouslyQueued) => false;

    protected override IEnumerable<Task>? GetScheduledTasks() => null;
}
