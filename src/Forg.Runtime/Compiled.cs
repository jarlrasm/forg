using System.Globalization;
using System.Numerics;
using System.Reflection;
using System.Text;

namespace Forg.Runtime;

public static class Compiled
{
    private const string GaveUp = "gave up: ";

    public static object Call(byte[] assembly, string global, string input, long limit)
    {
        object result = Data.Err(GaveUp + "it did not run");
        var thread = new Thread(() => result = Limited(assembly, global, input, limit), BigStack.StackSize);
        thread.Start();
        thread.Join();
        return result;
    }

    private static object Limited(byte[] assembly, string global, string input, long limit)
    {
        Budget.StepsLeft = limit;
        try
        {
            var function = Assembly.Load(assembly).GetTypes()
                .Where(t => t.Name.StartsWith("ForgProgram", StringComparison.Ordinal))
                .Select(t => t.GetField("G_" + global, BindingFlags.Public | BindingFlags.Static | BindingFlags.NonPublic))
                .First(f => f is not null)!.GetValue(null)!;
            var text = new StringBuilder();
            Encode(Fn.Call(function, input), text);
            return Data.Ok(text.ToString());
        }
        catch (Exception e)
        {
            return Data.Err(Reason(e, limit));
        }
        finally
        {
            Budget.StepsLeft = long.MaxValue;
        }
    }

    private static string Reason(Exception e, long limit)
    {
        var cause = e;
        while (cause is TypeInitializationException or TargetInvocationException && cause.InnerException is { } inner) cause = inner;
        return cause switch
        {
            StepLimitException => GaveUp + $"after {limit.ToString("N0", CultureInfo.InvariantCulture)} steps",
            InsufficientExecutionStackException => GaveUp + "because the recursion went too deep",
            _ => cause.Message
        };
    }

    private static void Encode(object value, StringBuilder text)
    {
        var pending = new Stack<object>();
        pending.Push(value);
        while (pending.Count > 0)
        {
            Budget.Step();
            switch (Thunk.Force(pending.Pop()))
            {
                case string s:
                    text.Append('s').Append(s.EnumerateRunes().Count()).Append(':').Append(s);
                    break;
                case bool b:
                    text.Append(b ? "t" : "f");
                    break;
                case Data d:
                    text.Append('d').Append(d.Tag).Append(',').Append(d.Count).Append(';');
                    for (var i = d.Count - 1; i >= 0; i--) pending.Push(d[i]);
                    break;
                case Fn or World or Ref or double or Bytes:
                    throw new ForgRuntimeException("The result has a value that cannot be written as text.");
                case var number:
                    text.Append('i').Append(((BigInteger)Prims.Big(number)).ToString(CultureInfo.InvariantCulture)).Append(';');
                    break;
            }
        }
    }
}
