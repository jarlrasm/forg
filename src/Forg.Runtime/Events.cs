namespace Forg.Runtime;

public sealed class Ref(object value)
{
    public object Value = value;
}

public static class Events
{
    public static object Lines(TextReader reader) => Next(reader);

    private static object Next(TextReader reader)
    {
        var line = reader.ReadLine();
        return line is null ? Data.Nil : Data.Cons(line, new Thunk(_ => Next(reader), null));
    }
}
