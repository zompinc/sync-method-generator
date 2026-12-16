namespace Generator.Tests;

public class ExtensionMethodTests
{
    [Fact]
    public Task UnwrapGenericExtensionMethod() => """
using System.Drawing;
using System.Threading;
using System.Threading.Tasks;

namespace Zomp.SyncMethodGenerator.IntegrationTests
{
    using Extensi.ons123;
    partial class Extensions
    {
        [CreateSyncVersion]
        public static async Task HasGenericExtensionAsync(object o, CancellationToken ct)
        {
            var z = o.TryGetValue<Point>(out var item);
        }

        [CreateSyncVersion]
        public static async Task HasGeneric2ExtensionAsync(object o, CancellationToken ct)
        {
            var z = o.TryGetValue<Point, PointF>(out var _, out var _1);
        }
    }
}

namespace Extensi.ons123
{
    internal static class MyExtensionClass
    {
        public static bool TryGetValue<T>(this object _, out T? item)
        {
            item = default;
            return false;
        }

        public static bool TryGetValue<T1, T2>(this object _, out T1? item1, out T2? item2)
        {
            item1 = default;
            item2 = default;
            return false;
        }
    }
}
""".Verify(sourceType: SourceType.Full);

    [Fact]
    public Task LeftOfTheDotTest() => """
namespace Tests;

internal class Bar
{
    public static Bar Create() => new Bar();
}

partial class Class
{
    [Zomp.SyncMethodGenerator.CreateSyncVersion]
    public async Task MethodAsync()
    {
        _ = Bar.Create()?.DoSomething();
    }
}

internal static class BarExtension
{
    public static Bar DoSomething(this Bar bar) => bar;
}
""".Verify(sourceType: SourceType.Full);

#if NET8_0_OR_GREATER
    [Fact]
    public Task CSharp_14_Extensions() => """
namespace Tests;

static partial class Class
{
    [Zomp.SyncMethodGenerator.CreateSyncVersion]
    public static async IAsyncEnumerable<T> WhereGreaterThan<T>(this IAsyncEnumerable<T> source, T threshold, int dummy)
        where T : INumber<T>
    {
        await foreach (var item in source)
        {
            if (item > threshold)
            {
                yield return item;
            }
        }
    }

    extension<T>(IAsyncEnumerable<T> source)
        where T : INumber<T>
    {
        [Zomp.SyncMethodGenerator.CreateSyncVersion]
        public async IAsyncEnumerable<T> WhereGreaterThan(T threshold)
        {
            await foreach (var item in source)
            {
                if (item > threshold)
                {
                    yield return item;
                }
            }
        }
        [Zomp.SyncMethodGenerator.CreateSyncVersion]
        public async IAsyncEnumerable<T> WhereLessThan(T threshold)
        {
            await foreach (var item in source)
            {
                if (item < threshold)
                {
                    yield return item;
                }
            }
        }
    }
}
""".Verify(sourceType: SourceType.Full);

    [Fact]
    public Task EntityFrameworkQueryableExtensions() => """
using System.Threading;
using System.Threading.Tasks;

namespace Zomp.SyncMethodGenerator.IntegrationTests
{
    using Microsoft.EntityFrameworkCore;

    public partial class EntityFrameworkQueryableExtensions
    {
        [Zomp.SyncMethodGenerator.CreateSyncVersion]
        public async Task<int> QueryableExtensionAsync(DbContext dbContext, CancellationToken cancellationToken)
        {
            var dbSet = dbContext.Set<object>();
            if (await dbSet.AnyAsync(cancellationToken))
            {
                return await dbSet.ExecuteDeleteAsync(cancellationToken);
            }
            
            return 0;
        }
    }
}
""".Verify(sourceType: SourceType.Full);

    [Fact]
    public Task EntityFrameworkQueryableToListAsync() => """
using System.Threading;
using System.Threading.Tasks;

namespace Zomp.SyncMethodGenerator.IntegrationTests
{
    using Microsoft.EntityFrameworkCore;

    public partial class EntityFrameworkQueryableExtensions
    {
        [Zomp.SyncMethodGenerator.CreateSyncVersion]
        public async Task<int> QueryableToListAsync(DbContext dbContext, CancellationToken cancellationToken)
        {
            var dbSet = dbContext.Set<object>();
            var result = await dbSet.ToListAsync(cancellationToken);
            return result.Count;
        }
    }
}
""".Verify(sourceType: SourceType.Full);

    [Fact]
    public Task EntityFrameworkQueryableExtensionsInStaticForm() => """
using System.Threading;
using System.Threading.Tasks;

namespace Zomp.SyncMethodGenerator.IntegrationTests
{
    using Microsoft.EntityFrameworkCore;

    public partial class Caller
    {
        [Zomp.SyncMethodGenerator.CreateSyncVersion]
        public async Task<int> CallAsync(DbContext dbContext, CancellationToken ct)
        {
            var dbSet = dbContext.Set<object>();
            var any = await EntityFrameworkQueryableExtensions.AnyAsync(dbSet, ct);
            var list = await EntityFrameworkQueryableExtensions.ToListAsync(dbSet, ct);
            return any ? list.Count : await EntityFrameworkQueryableExtensions.ExecuteDeleteAsync(dbSet, ct);
        }
    }
}
""".Verify(sourceType: SourceType.Full);

#endif

    [Fact]
    public Task QueryableExtensionsKeepTheirOwnSyncMethod() => """
using System.Linq;
using System.Threading;
using System.Threading.Tasks;

namespace Zomp.SyncMethodGenerator.IntegrationTests
{
    using Custom;

    partial class Caller
    {
        [Zomp.SyncMethodGenerator.CreateSyncVersion]
        public async Task<int> CallAsync(IQueryable<object> source, CancellationToken ct)
        {
            return await source.CountAsync(ct);
        }
    }
}

namespace Custom
{
    using System.Linq;
    using System.Threading;
    using System.Threading.Tasks;

    public static class DocumentQueryableExtensions
    {
        public static Task<int> CountAsync<T>(this IQueryable<T> source, CancellationToken ct) => Task.FromResult(0);

        public static int Count<T>(this IQueryable<T> source) => 0;
    }
}
""".Verify(sourceType: SourceType.Full);

    // A polyfill supplies the asynchronous method as an extension, as one does
    // Stream.DisposeAsync on .NET Framework, while the synchronous method is the type's own.
    [Fact]
    public Task ExtensionPolyfillOfInstanceMethod() => """
namespace Test;

public sealed class Resource : IDisposable
{
    public void Dispose() { }

    public void Write(byte[] bytes) { }
}

public static class ResourcePolyfills
{
    public static ValueTask DisposeAsync(this Resource resource) => default;

    public static Task WriteAsync(this Resource resource, byte[] bytes, CancellationToken ct) => Task.CompletedTask;
}

partial class Class
{
    [Zomp.SyncMethodGenerator.CreateSyncVersion]
    public async Task CloseAsync(Resource resource, byte[] bytes, CancellationToken ct)
    {
        await resource.WriteAsync(bytes, ct);
        await resource.DisposeAsync();
    }
}
""".Verify(sourceType: SourceType.Full);

#if NET8_0_OR_GREATER
    [Fact]
    public Task CSharp_14_ExtensionCallingAnotherExtension() => """
namespace Helpers
{
    internal static partial class StreamExtensions
    {
        extension(Stream stream)
        {
            internal async Task DrainAsync(CancellationToken cancellationToken = default)
                => await stream.FlushAsync(cancellationToken);

            internal void Drain()
            {
            }
        }
    }
}

namespace Callers
{
    using Helpers;

    public static partial class StreamCallers
    {
        extension(Stream stream)
        {
            [Zomp.SyncMethodGenerator.CreateSyncVersion]
            public async Task CopyAndDrainAsync(Stream destination, CancellationToken cancellationToken = default)
            {
                await stream.CopyToAsync(destination, cancellationToken);
                await stream.DrainAsync(cancellationToken);
            }
        }
    }
}
""".Verify(sourceType: SourceType.Full);
#endif

#if NET8_0_OR_GREATER
    [Fact]
    public Task CSharp_14_ExtensionKeepsParameterListFormatting() => """
namespace Tests;

public static partial class StreamExtensions
{
    /// <param name="stream">The stream to copy from.</param>
    extension(Stream stream)
    {
        /// <summary>
        /// Copies the stream.
        /// </summary>
        /// <param name="destination">Where to copy to.</param>
        /// <param name="cancellationToken">Cancellation token.</param>
        /// <param name="progress">Progress reporter.</param>
        [Zomp.SyncMethodGenerator.CreateSyncVersion(PreserveProgress = true)]
        public async Task CopyAsync(
            Stream destination,
            IProgress<int>? progress = null,
            CancellationToken cancellationToken = default
        ) => await stream.CopyToAsync(destination, cancellationToken);
    }
}
""".Verify(sourceType: SourceType.Full);
#endif

#if NET8_0_OR_GREATER
    [Fact]
    public Task CSharp_14_ExtensionDropsTheChainBreakAfterTheReceiver() => """
namespace Helpers
{
    internal static partial class StreamExtensions
    {
        extension(Stream stream)
        {
            internal async Task DrainAsync(int size, CancellationToken cancellationToken = default)
                => await stream.FlushAsync(cancellationToken);

            internal void Drain(int size)
            {
            }
        }
    }
}

namespace Callers
{
    using Helpers;

    public static partial class StreamCallers
    {
        extension(Stream stream)
        {
            [Zomp.SyncMethodGenerator.CreateSyncVersion]
            public async Task DrainTwiceAsync(CancellationToken cancellationToken = default) =>
                await stream
                    .DrainAsync(
                        1024,
                        cancellationToken
                    )
                    .ConfigureAwait(false);
        }
    }
}
""".Verify(sourceType: SourceType.Full);
#endif

#if NET8_0_OR_GREATER
    [Fact]
    public Task CSharp_14_ExtensionKeepsRemainingArgumentsOnTheirLines() => """
namespace Helpers
{
    internal static partial class StreamExtensions
    {
        extension(Stream stream)
        {
            internal async Task WriteToAsync(Stream destination, int size, IProgress<int>? progress = null, CancellationToken cancellationToken = default)
                => await stream.FlushAsync(cancellationToken);

            internal void WriteTo(Stream destination, int size, IProgress<int>? progress = null)
            {
            }
        }
    }
}

namespace Callers
{
    using Helpers;

    public static partial class StreamCallers
    {
        extension(Stream stream)
        {
            [Zomp.SyncMethodGenerator.CreateSyncVersion(PreserveProgress = true)]
            public async Task CopyAsync(
                Stream destination,
                IProgress<int>? progress = null,
                CancellationToken cancellationToken = default
            ) =>
                await stream
                    .WriteToAsync(
                        destination,
                        4096,
                        progress: progress,
                        cancellationToken: cancellationToken
                    )
                    .ConfigureAwait(false);
        }
    }
}
""".Verify(sourceType: SourceType.Full);
#endif
}
