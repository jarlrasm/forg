using Microsoft.AspNetCore.Builder;
using Microsoft.Extensions.DependencyInjection;

namespace Forg.Runtime;

public static class ResponseCompressionSetup
{
    public static IServiceCollection Add(IServiceCollection services, bool enableForHttps) =>
        services.AddResponseCompression(options => options.EnableForHttps = enableForHttps);
}
