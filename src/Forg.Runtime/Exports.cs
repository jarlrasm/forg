using System.Numerics;

namespace Forg.Runtime;

public static class Exports
{
    public static object Int(BigInteger value) => Prims.Int(value);

    public static BigInteger Big(object value) => Prims.Big(value);

    public static object Value(object value) => Thunk.Force(value);

    public static void Run(object effect) => RunNamed(effect, "export");

    public static void RunNamed(object effect, string label)
    {
        try
        {
            Call.Start(label, call => (World)Thunk.Force(Fn.Call(effect, World.ForCall(call)))).GetAwaiter().GetResult();
        }
        finally
        {
            Graph.Write();
        }
    }

    public static object RunFor(object effectWithResult) => RunNamedFor(effectWithResult, "export");

    public static object RunNamedFor(object effectWithResult, string label)
    {
        object? result = null;
        var keep = Fn.Of((r, w) =>
        {
            result = r;
            return w;
        });
        RunNamed(Fn.Call(effectWithResult, keep), label);
        return Thunk.Force(result!);
    }
}
