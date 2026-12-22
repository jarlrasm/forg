using System.Text;

namespace Forg.Runtime;

public static class Dom
{
    private static object F(object o) => Thunk.Force(o);

    public static object Element(object tag, object attrs, object children) => Data.Of(0, "Element", [tag, attrs, children]);
    public static object Text(object s) => Data.Of(1, "Text", [s]);
    public static object Attr(object name, object value) => Data.Of(0, "Attr", [name, value]);
    public static object On(string ev, object msg) => Data.Of(1, "On", [ev, msg]);
    public static object OnValue(string ev, object f) => Data.Of(2, "OnValue", [ev, f]);
    public static object OnChecked(object f) => Data.Of(3, "OnChecked", ["check", f]);
    public static object Key(object k) => Data.Of(4, "Key", [k]);
    public static object App(object views) => Data.Of(0, "App", [views]);

    public static void Simulate(SimulationState sim, object selector, object app)
    {
        Data? current = null;
        object Messages() => NextMessage(sim, () => current);
        var view = F(Fn.Call(app, new Thunk(_ => Messages())));
        var views = ((Data)view)[0];

        foreach (var v in Data.Enumerate(views))
        {
            var html = (Data)F(v);
            current = html;
            sim.Record(Simulation.Render(ToHtml(html)));
        }
    }

    private static object NextMessage(SimulationState sim, Func<Data?> current)
    {
        if (sim.Input.Count == 0) return Data.Nil;
        var line = sim.Input.Dequeue();
        var parts = line.Split(' ', 3);
        if (parts.Length < 2 || (parts[0] != "click" && parts[0] != "input"))
            throw new ForgRuntimeException(
                $"simulate: I do not understand the page event \"{line}\". Use \"click <selector>\" or \"input <selector> <text>\".");
        var page = current() ?? throw new ForgRuntimeException("simulate: the page has not been rendered yet.");
        var ev = parts[0];
        var attr = Find(page, parts[1], ev)
            ?? throw new ForgRuntimeException($"simulate: nothing on the page matches `{parts[1]}` and listens for {ev}.");
        var msg = attr.Tag == 1 ? attr[1] : Fn.Call(attr[1], parts.Length > 2 ? parts[2] : "");
        return Data.Cons(msg, new Thunk(_ => NextMessage(sim, current)));
    }

    private static Data? Find(Data html, string selector, string ev)
    {
        if (html.Tag != 0) return null;
        var attrs = Data.Enumerate(html[1]).Select(a => (Data)F(a)).ToList();
        if (Matches((string)F(html[0]), attrs, selector))
        {
            var handler = attrs.FirstOrDefault(a => a.Tag != 0 && (string)F(a[0]) == ev);
            if (handler is not null) return handler;
        }
        foreach (var child in Data.Enumerate(html[2]))
            if (Find((Data)F(child), selector, ev) is { } found) return found;
        return null;
    }

    private static bool Matches(string tag, List<Data> attrs, string selector)
    {
        string? Attr(string name) =>
            attrs.Where(a => a.Tag == 0 && (string)F(a[0]) == name).Select(a => (string)F(a[1])).LastOrDefault();

        return selector switch
        {
            ['#', .. var id] => Attr("id") == id,
            ['.', .. var cls] => (Attr("class") ?? "").Split(' ', StringSplitOptions.RemoveEmptyEntries).Contains(cls),
            _ => tag == selector
        };
    }

    public static string ToHtml(object html)
    {
        var sb = new StringBuilder();
        Write(sb, (Data)F(html));
        return sb.ToString();
    }

    private static void Write(StringBuilder sb, Data html)
    {
        if (html.Tag == 1)
        {
            sb.Append(Escape((string)F(html[0]), false));
            return;
        }

        var tag = (string)F(html[0]);
        sb.Append('<').Append(tag);
        foreach (var a in Data.Enumerate(html[1]).Select(a => (Data)F(a)).Where(a => a.Tag == 0))
            sb.Append(' ').Append((string)F(a[0])).Append("=\"").Append(Escape((string)F(a[1]), true)).Append('"');
        sb.Append('>');
        foreach (var child in Data.Enumerate(html[2])) Write(sb, (Data)F(child));
        sb.Append("</").Append(tag).Append('>');
    }

    private static string Escape(string s, bool attribute)
    {
        var e = s.Replace("&", "&amp;").Replace("<", "&lt;").Replace(">", "&gt;");
        return attribute ? e.Replace("\"", "&quot;") : e;
    }
}
