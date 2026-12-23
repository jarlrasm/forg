namespace Forg.Runtime;

public static class StandardInput
{
    private static readonly Lazy<Stream> Input = new(Console.OpenStandardInput);
    private static readonly byte[] Buffer = new byte[65536];
    private static int position;
    private static int length;
    private static readonly object Gate = new();

    private static bool Fill()
    {
        if (position < length) return true;
        length = Input.Value.Read(Buffer, 0, Buffer.Length);
        position = 0;
        return length > 0;
    }

    public static byte[] Read(int count)
    {
        lock (Gate)
        {
            var taken = new List<byte>();
            while (taken.Count < count && Fill())
            {
                var n = Math.Min(count - taken.Count, length - position);
                taken.AddRange(Buffer.AsSpan(position, n).ToArray());
                position += n;
            }
            return taken.ToArray();
        }
    }

    public static string? ReadLine()
    {
        lock (Gate)
        {
            var line = new List<byte>();
            var any = false;
            while (Fill())
            {
                any = true;
                var b = Buffer[position++];
                if (b == 10)
                {
                    if (line.Count > 0 && line[^1] == 13) line.RemoveAt(line.Count - 1);
                    return System.Text.Encoding.UTF8.GetString(line.ToArray());
                }
                line.Add(b);
            }
            return any ? System.Text.Encoding.UTF8.GetString(line.ToArray()) : null;
        }
    }

    public static object Lines()
    {
        var line = ReadLine();
        return line is null ? Data.Nil : Data.Cons(line, new Thunk(_ => Lines()));
    }
}
