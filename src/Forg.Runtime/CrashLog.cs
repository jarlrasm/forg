using Microsoft.Extensions.Logging;

namespace Forg.Runtime;

public static class CrashLog
{
    public static ILoggingBuilder Add(ILoggingBuilder logging)
    {
        logging.ClearProviders();
        logging.AddProvider(new Provider());
        return logging;
    }

    private sealed class Provider : ILoggerProvider
    {
        public ILogger CreateLogger(string categoryName) => new Logger();

        public void Dispose()
        {
        }
    }

    private sealed class Logger : ILogger
    {
        public IDisposable? BeginScope<TState>(TState state) where TState : notnull => null;

        public bool IsEnabled(LogLevel logLevel) => logLevel >= LogLevel.Error;

        public void Log<TState>(LogLevel logLevel, EventId eventId, TState state, Exception? exception,
            Func<TState, Exception?, string> formatter)
        {
            if (!IsEnabled(logLevel) || exception is null) return;
            foreach (var message in Messages(exception)) Console.Error.WriteLine($"forg: {message}");
        }

        private static IEnumerable<string> Messages(Exception exception) =>
            (exception is AggregateException many ? many.Flatten().InnerExceptions : [exception])
            .Select(e => e.Message)
            .Distinct();
    }
}
