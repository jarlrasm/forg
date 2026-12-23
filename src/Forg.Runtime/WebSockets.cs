using System.Net.WebSockets;
using System.Text;

namespace Forg.Runtime;

public sealed class WebSocketMessage(bool isClose, bool isText, string text, byte[] data)
{
    public bool IsClose { get; } = isClose;
    public bool IsText { get; } = isText;
    public string Text { get; } = text;
    public byte[] Data { get; } = data;

    public static readonly WebSocketMessage Closed = new(true, false, "", []);
}

public sealed class WebSocketReceiver(WebSocket socket, int maxBytes)
{
    private readonly byte[] buffer = new byte[16 * 1024];

    public async Task<WebSocketMessage> ReceiveAsync()
    {
        using var message = new MemoryStream();
        while (true)
        {
            WebSocketReceiveResult result;
            try
            {
                result = await socket.ReceiveAsync(new ArraySegment<byte>(buffer), CancellationToken.None);
            }
            catch (Exception e) when (e is WebSocketException or OperationCanceledException or ObjectDisposedException)
            {
                return WebSocketMessage.Closed;
            }

            if (result.MessageType == WebSocketMessageType.Close)
            {
                await CloseOutput(WebSocketCloseStatus.NormalClosure);
                return WebSocketMessage.Closed;
            }

            message.Write(buffer, 0, result.Count);
            if (maxBytes > 0 && message.Length > maxBytes)
            {
                await CloseOutput(WebSocketCloseStatus.MessageTooBig);
                return WebSocketMessage.Closed;
            }

            if (result.EndOfMessage)
            {
                var bytes = message.ToArray();
                return result.MessageType == WebSocketMessageType.Text
                    ? new WebSocketMessage(false, true, Encoding.UTF8.GetString(bytes), [])
                    : new WebSocketMessage(false, false, "", bytes);
            }
        }
    }

    private async Task CloseOutput(WebSocketCloseStatus status)
    {
        if (socket.State is WebSocketState.Open or WebSocketState.CloseReceived)
        {
            try
            {
                await socket.CloseOutputAsync(status, null, CancellationToken.None);
            }
            catch (Exception e) when (e is WebSocketException or OperationCanceledException or ObjectDisposedException)
            {
            }
        }
    }
}

public sealed class WebSocketSender(WebSocket socket)
{
    public Task SendTextAsync(string text) => Send(Encoding.UTF8.GetBytes(text), WebSocketMessageType.Text);

    public Task SendBinaryAsync(byte[] data) => Send(data, WebSocketMessageType.Binary);

    public async Task CloseAsync()
    {
        if (socket.State is WebSocketState.Open or WebSocketState.CloseReceived)
        {
            try
            {
                await socket.CloseOutputAsync(WebSocketCloseStatus.NormalClosure, null, CancellationToken.None);
            }
            catch (Exception e) when (e is WebSocketException or OperationCanceledException or ObjectDisposedException)
            {
            }
        }
    }

    private async Task Send(byte[] data, WebSocketMessageType type)
    {
        if (socket.State is not (WebSocketState.Open or WebSocketState.CloseReceived)) return;
        try
        {
            await socket.SendAsync(new ArraySegment<byte>(data), type, true, CancellationToken.None);
        }
        catch (Exception e) when (e is WebSocketException or OperationCanceledException or ObjectDisposedException)
        {
        }
    }
}
