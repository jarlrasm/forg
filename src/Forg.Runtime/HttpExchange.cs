using System.Net.Http;

namespace Forg.Runtime;

public sealed class ClientResponse
{
    public int Status { get; init; }
    public string[] HeaderNames { get; init; } = [];
    public string[] HeaderValues { get; init; } = [];
    public byte[] Body { get; init; } = [];
    public string Error { get; init; } = "";
    public bool TooLarge { get; init; }
}

public sealed class ClientHandle(HttpClient client)
{
    public HttpClient Client { get; } = client;
}

public static class HttpExchange
{
    public static ClientHandle Create(bool followRedirects) =>
        new(new HttpClient(new SocketsHttpHandler { AllowAutoRedirect = followRedirects }));

    public static async Task<ClientResponse> SendAsync(ClientHandle handle, string method, string url, string[] names,
        string[] values, byte[] body, long maxBytes)
    {
        try
        {
            using var request = new HttpRequestMessage(new HttpMethod(method), url);
            if (body.Length > 0 || method is "POST" or "PUT" or "PATCH") request.Content = new ByteArrayContent(body);
            for (var i = 0; i < names.Length && i < values.Length; i++)
            {
                if (!request.Headers.TryAddWithoutValidation(names[i], values[i]))
                {
                    request.Content ??= new ByteArrayContent([]);
                    request.Content.Headers.TryAddWithoutValidation(names[i], values[i]);
                }
            }

            using var response = await handle.Client.SendAsync(request, HttpCompletionOption.ResponseHeadersRead);
            var headers = response.Headers.Concat(response.Content.Headers)
                .SelectMany(h => h.Value.Select(v => (h.Key, v)))
                .ToArray();
            var length = response.Content.Headers.ContentLength;
            if (maxBytes > 0 && length > maxBytes) return new ClientResponse { TooLarge = true };
            await using var stream = await response.Content.ReadAsStreamAsync();
            using var buffer = new MemoryStream();
            var chunk = new byte[81920];
            int read;
            while ((read = await stream.ReadAsync(chunk)) > 0)
            {
                buffer.Write(chunk, 0, read);
                if (maxBytes > 0 && buffer.Length > maxBytes) return new ClientResponse { TooLarge = true };
            }

            return new ClientResponse
            {
                Status = (int)response.StatusCode,
                HeaderNames = headers.Select(h => h.Key).ToArray(),
                HeaderValues = headers.Select(h => h.v).ToArray(),
                Body = buffer.ToArray()
            };
        }
        catch (Exception e) when (e is HttpRequestException or TaskCanceledException or InvalidOperationException
                                      or UriFormatException)
        {
            return new ClientResponse { Error = e.Message };
        }
    }
}
