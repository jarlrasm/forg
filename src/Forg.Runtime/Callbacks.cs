using System.Linq.Expressions;
using System.Reflection;

namespace Forg.Runtime;

public static class Callbacks
{
    public static bool IsCallback(Type t) =>
        typeof(Delegate).IsAssignableFrom(t) && t != typeof(Delegate) && t != typeof(MulticastDelegate);

    public static Delegate Create(Type delegateType, object function)
    {
        var invoke = delegateType.GetMethod("Invoke")!;
        var parameters = invoke.GetParameters().Select(p => Expression.Parameter(p.ParameterType, p.Name)).ToArray();
        var fromNet = invoke.GetParameters()
            .Select(p =>
            {
                var maybe = IsNullable(p);
                var label = $"The argument {p.Name} of {delegateType.Name}";
                return (Func<object?, object>)(v => maybe || v is not null
                    ? Interop.FromNet(v, p.ParameterType, maybe, label)
                    : throw new ForgRuntimeException($"{label} was null."));
            })
            .ToArray();
        var args = Expression.NewArrayInit(typeof(object),
            parameters.Select(p => (Expression)Expression.Convert(p, typeof(object))));

        var name = Expression.Constant(delegateType.Name);
        Expression body;
        if (invoke.ReturnType == typeof(Task))
        {
            body = Expression.Call(typeof(Callbacks).GetMethod(nameof(RunBranch), BindingFlags.NonPublic | BindingFlags.Static)!,
                name, Expression.Constant(function), Expression.Constant(fromNet), args);
        }
        else if (invoke.ReturnType == typeof(void))
        {
            body = Expression.Call(typeof(Callbacks).GetMethod(nameof(RunDetached), BindingFlags.NonPublic | BindingFlags.Static)!,
                name, Expression.Constant(function), Expression.Constant(fromNet), args);
        }
        else if (invoke.ReturnType.IsGenericType && invoke.ReturnType.GetGenericTypeDefinition() == typeof(Task<>))
        {
            var result = invoke.ReturnType.GetGenericArguments()[0];
            var method = typeof(Callbacks).GetMethod(nameof(RunBranchWithResult), BindingFlags.NonPublic | BindingFlags.Static)!
                .MakeGenericMethod(result);
            body = Expression.Call(method, name, Expression.Constant(function), Expression.Constant(fromNet), args);
        }
        else
        {
            throw new ForgRuntimeException($"Internal error: {delegateType.Name} does not return a Task or nothing.");
        }

        return Expression.Lambda(delegateType, body, parameters).Compile();
    }

    private static readonly NullabilityInfoContext Nullability = new();

    private static bool IsNullable(ParameterInfo p)
    {
        if (Nullable.GetUnderlyingType(p.ParameterType) is not null) return true;
        if (p.ParameterType.IsValueType) return false;
        if (p.Member is MethodInfo m && m.DeclaringType is { IsConstructedGenericType: true } owner &&
            owner.GetGenericTypeDefinition().GetMethod(m.Name)?.GetParameters()[p.Position].ParameterType.IsGenericParameter == true)
            return false;
        try
        {
            lock (Nullability) return Nullability.Create(p).ReadState == NullabilityState.Nullable;
        }
        catch
        {
            return false;
        }
    }

    private static object Apply(object function, Func<object?, object>[] fromNet, object?[] args)
    {
        var f = function;
        for (var i = 0; i < args.Length; i++) f = Fn.Call(f, fromNet[i](args[i]));
        return f;
    }

    private static Task RunBranch(string name, object function, Func<object?, object>[] fromNet, object?[] args) =>
        Call.Start(name, call => (World)Thunk.Force(Fn.Call(Apply(function, fromNet, args), World.ForCall(call))));

    private static void RunDetached(string name, object function, Func<object?, object>[] fromNet, object?[] args) =>
        RunBranch(name, function, fromNet, args).ContinueWith(t =>
        {
            foreach (var e in t.Exception!.Flatten().InnerExceptions) Console.Error.WriteLine($"forg: {e.Message}");
        }, CancellationToken.None, TaskContinuationOptions.OnlyOnFaulted, TaskScheduler.Default);

    private static Task<T> RunBranchWithResult<T>(string name, object function, Func<object?, object>[] fromNet, object?[] args)
    {
        var answer = new TaskCompletionSource<T>(TaskCreationOptions.RunContinuationsAsynchronously);
        var continuation = Fn.Of((value, world) =>
        {
            answer.TrySetResult((T)Interop.ToNet(Thunk.Force(value), typeof(T))!);
            return world;
        });

        Call.Start(name, call => (World)Thunk.Force(Fn.Call(Fn.Call(Apply(function, fromNet, args), continuation), World.ForCall(call))))
            .ContinueWith(t =>
            {
                if (t.Exception is { } e) answer.TrySetException(e.InnerExceptions);
                else answer.TrySetException(new ForgRuntimeException("The callback finished without giving a result."));
            }, TaskScheduler.Default);

        return answer.Task;
    }
}
