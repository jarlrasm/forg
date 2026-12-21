using System.Numerics;

namespace Forg.Runtime;

public static class Exports
{
    public static object Int(BigInteger value) => Prims.Int(value);

    public static BigInteger Big(object value) => Prims.Big(value);

    public static object Value(object value) => Thunk.Force(value);

    public static void Run(object effect) =>
        BigStack.Run(() =>
        {
            var world = (World)Thunk.Force(Fn.Call(effect, World.Initial()));
            world.Completion.GetAwaiter().GetResult();
            return 0;
        }).GetAwaiter().GetResult();

    public static object RunFor(object effectWithResult)
    {
        object? result = null;
        var keep = Fn.Of((r, w) =>
        {
            result = r;
            return w;
        });
        Run(Fn.Call(effectWithResult, keep));
        return Thunk.Force(result!);
    }
}
