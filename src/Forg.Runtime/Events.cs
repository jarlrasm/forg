using System.Net;
using System.Text;

namespace Forg.Runtime;

/// <summary>A mutable reference (`Ref<a>`). Effects on one reference are run one at a time.</summary>
public sealed class Ref(object value)
{
    public object Value = value;
}

/// <summary>Sources of events, presented as lazy lists: forcing the tail waits for the next event.</summary>
public static class Events
{
    /// <summary>The lines of a reader as a lazy list. Each line is read only when the list is forced that far.</summary>
    public static object Lines(TextReader reader) => Next(reader);

    private static object Next(TextReader reader)
    {
        var line = reader.ReadLine();
        return line is null ? Data.Nil : Data.Cons(line, new Thunk(_ => Next(reader), null));
    }
}

/// <summary>An HTTP request; `Http.respond` answers it.</summary>
public sealed class Request(HttpListenerContext context, string body)
{
    public string Method => context.Request.HttpMethod;
    public string Path => context.Request.Url?.AbsolutePath ?? "/";
    public string Body => body;

    public void Respond(int status, string text)
    {
        var bytes = Encoding.UTF8.GetBytes(text);
        context.Response.StatusCode = status;
        context.Response.ContentType = "text/plain; charset=utf-8";
        context.Response.ContentLength64 = bytes.Length;
        context.Response.OutputStream.Write(bytes);
        context.Response.Close();
    }
}

public static class Http
{
    /// <summary>Start listening on localhost:port. Returns the requests as a lazy, never-ending list.</summary>
    public static object Serve(int port)
    {
        var listener = new HttpListener();
        listener.Prefixes.Add($"http://localhost:{port}/");
        listener.Start();
        return Next(listener);
    }

    private static object Next(HttpListener listener)
    {
        var context = listener.GetContext();
        using var reader = new StreamReader(context.Request.InputStream, context.Request.ContentEncoding);
        var request = new Request(context, reader.ReadToEnd());
        return Data.Cons(request, new Thunk(_ => Next(listener), null));
    }
}
