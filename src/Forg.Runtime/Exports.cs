using System.Numerics;

namespace Forg.Runtime;

public static class Exports
{
    public static object Int(BigInteger value) => Prims.Int(value);

    public static BigInteger Big(object value) => Prims.Big(value);

    public static object Value(object value) => Thunk.Force(value);

    public static void Run(object effect) =>
        Call.Start("export", call => (World)Thunk.Force(Fn.Call(effect, World.ForCall(call)))).GetAwaiter().GetResult();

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
