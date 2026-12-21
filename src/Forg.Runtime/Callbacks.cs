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
            .Select(p => (Func<object?, object>)(v => Interop.FromNet(v, p.ParameterType, false, delegateType.Name)))
            .ToArray();
        var args = Expression.NewArrayInit(typeof(object),
            parameters.Select(p => (Expression)Expression.Convert(p, typeof(object))));

        Expression body;
        if (invoke.ReturnType == typeof(Task))
        {
            body = Expression.Call(typeof(Callbacks).GetMethod(nameof(RunBranch), BindingFlags.NonPublic | BindingFlags.Static)!,
                Expression.Constant(function), Expression.Constant(fromNet), args);
        }
        else if (invoke.ReturnType.IsGenericType && invoke.ReturnType.GetGenericTypeDefinition() == typeof(Task<>))
        {
            var result = invoke.ReturnType.GetGenericArguments()[0];
            var method = typeof(Callbacks).GetMethod(nameof(RunBranchWithResult), BindingFlags.NonPublic | BindingFlags.Static)!
                .MakeGenericMethod(result);
            body = Expression.Call(method, Expression.Constant(function), Expression.Constant(fromNet), args);
        }
        else
        {
            throw new ForgRuntimeException($"Internal error: {delegateType.Name} does not return a Task.");
        }

        return Expression.Lambda(delegateType, body, parameters).Compile();
    }

    private static object Apply(object function, Func<object?, object>[] fromNet, object?[] args)
    {
        var f = function;
        for (var i = 0; i < args.Length; i++) f = Fn.Call(f, fromNet[i](args[i]));
        return f;
    }

    private static Task RunBranch(object function, Func<object?, object>[] fromNet, object?[] args)
    {
        try
        {
            var world = (World)Thunk.Force(Fn.Call(Apply(function, fromNet, args), World.Initial()));
            return world.Completion;
        }
        catch (Exception e)
        {
            return Task.FromException(e);
        }
    }

    private static Task<T> RunBranchWithResult<T>(object function, Func<object?, object>[] fromNet, object?[] args)
    {
        var answer = new TaskCompletionSource<T>(TaskCreationOptions.RunContinuationsAsynchronously);
        var continuation = Fn.Of((value, world) =>
        {
            answer.TrySetResult((T)Interop.ToNet(Thunk.Force(value), typeof(T))!);
            return world;
        });

        try
        {
            var world = (World)Thunk.Force(Fn.Call(Fn.Call(Apply(function, fromNet, args), continuation), World.Initial()));
            world.Completion.ContinueWith(t =>
            {
                if (t.Exception is { } e) answer.TrySetException(e.InnerExceptions);
                else answer.TrySetException(new ForgRuntimeException("The callback finished without giving a result."));
            }, TaskScheduler.Default);
        }
        catch (Exception e)
        {
            answer.TrySetException(e);
        }

        return answer.Task;
    }
}
