namespace Generator.Tests;

public class MemoryTests
{
#if NETCOREAPP1_0_OR_GREATER
    [Fact]
    public Task AsyncIteratorWithMemory()
        => """
    [CreateSyncVersion]
    public static async IAsyncEnumerable<int> Foo(
        IAsyncEnumerable<ReadOnlyMemory<bool>> input,
        [EnumeratorCancellation] CancellationToken ct = default)
    {
        ReadOnlyMemory<bool> prev = default;
        var hasPrev = false;

        await foreach (var col in input.WithCancellation(ct))
        {
            if (hasPrev)
            {
                Helper(prev, col);
            }

            prev = col;
            hasPrev = true;

            yield return 1;
        }
    }

    private static void Helper(ReadOnlyMemory<bool> a, ReadOnlyMemory<bool> b) { }
    """.Verify();

    [Fact]
    public Task MemoryToSpan() => """
[CreateSyncVersion]
private async Task ReadAsMemoryAsync(Stream stream, byte[] sampleBytes, CancellationToken ct = default)
    => await stream.ReadAsync(sampleBytes.AsMemory(0, 123), ct).ConfigureAwait(false);
""".Verify();

    // An array overload is only one taking the array, offset and count in that order: a params
    // overload would bind the same arguments to something else entirely.
    [Fact]
    public Task MemoryToSpanBesideParams() => """
namespace Test;

public class Sink
{
    public void Write(ReadOnlySpan<byte> buffer) { }

    public void Write(params object[] items) { }

    public ValueTask WriteAsync(ReadOnlyMemory<byte> buffer, CancellationToken ct = default) => default;
}

public partial class Class
{
    [CreateSyncVersion]
    public async Task CopyAsync(Sink sink, byte[] bytes, int count, CancellationToken ct)
        => await sink.WriteAsync(bytes.AsMemory(0, count), ct).ConfigureAwait(false);
}
""".Verify(sourceType: SourceType.Full);

    // A receiver with only the array overloads, as Stream on .NET Framework, its Memory
    // overloads supplied by extensions: the span the argument becomes has nothing to bind to.
    [Fact]
    public Task MemoryToArrayOverload() => """
namespace Test;

public class Sink
{
    public int Read(byte[] buffer, int offset, int count) => 0;

    public void Write(byte[] buffer, int offset, int count) { }
}

public static class SinkExtensions
{
    public static ValueTask<int> ReadAsync(this Sink sink, Memory<byte> buffer, CancellationToken ct = default) => default;

    public static ValueTask WriteAsync(this Sink sink, ReadOnlyMemory<byte> buffer, CancellationToken ct = default) => default;
}

public partial class Class
{
    [CreateSyncVersion]
    public async Task<int> CopyAsync(Sink sink, byte[] bytes, int count, CancellationToken ct)
    {
        var read = await sink.ReadAsync(bytes.AsMemory(0, count), ct).ConfigureAwait(false);
        await sink.WriteAsync(bytes.AsMemory(0, read), ct).ConfigureAwait(false);
        return read;
    }
}
""".Verify(sourceType: SourceType.Full);

    [InlineData(false)]
    [InlineData(true)]
    [Theory]
    public Task MemorySpanProperty(bool explicitType)
    {
        var typeName = explicitType ? "Memory<byte>" : "var";

        return $$"""
[CreateSyncVersion]
private async Task MakeArray(byte[] sampleBytes, CancellationToken ct = default)
{
    {{typeName}} mem = sampleBytes.AsMemory(0, 123);
    var arr = mem.Span.ToArray();
}
""".Verify(false, false, parameters: explicitType);
    }

    [Fact]
    public Task ReadOnlyMemoryToReadOnlySpan() => """
[CreateSyncVersion]
static async Task WriteAsync(ReadOnlyMemory<byte> buffer, Stream stream, CancellationToken ct)
    => await stream.WriteAsync(buffer, ct).ConfigureAwait(true);
""".Verify();

    [Fact]
    public Task LocalMemoryVariableConvertsToSpanAndDoesNotAppendSpan() => """
[CreateSyncVersion]
static async Task WriteAsync(Stream stream, CancellationToken cancellationToken = default)
{
    Memory<byte> buffer = new byte[1];
    await stream.WriteAsync(buffer, cancellationToken);
}       
""".Verify();

    [Fact]
    public Task AppendSpanForMemoryField() => """
private readonly ReadOnlyMemory<byte> memory = null!;

[Zomp.SyncMethodGenerator.CreateSyncVersion]
public async Task MethodAsync(Stream stream)
{
    await stream.WriteAsync(memory);
}
""".Verify();

    [Fact]
    public Task AppendSpanForMemoryProperty() => """
private readonly ReadOnlyMemory<byte> memory = null!;
ReadOnlyMemory<byte> Mem => memory;

[Zomp.SyncMethodGenerator.CreateSyncVersion]
public async Task MethodAsync(Stream stream)
{
    await stream.WriteAsync(Mem);
}
""".Verify();

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public Task CallStaticMemoryMethod(bool useClassName) => $$"""
static ReadOnlyMemory<byte> GiveStaticMem() => null!;

[Zomp.SyncMethodGenerator.CreateSyncVersion]
public async Task MethodAsync(Stream stream)
{
    var buffer = {{(useClassName ? "Class." : string.Empty)}}GiveStaticMem();
    await stream.WriteAsync(buffer);
}
""".Verify(disableUnique: true);
#endif

    [Fact]
    public Task DropSpanAfterAsMemory() => """
[CreateSyncVersion]
public async Task MakeArrayAsync(byte[] sampleBytes, CancellationToken ct = default)
{
    var arr = sampleBytes.AsMemory(0, 123).Span.ToArray();
}
""".Verify();

    [Fact]
    public Task DropSpanAfterAsMemoryWithWhitespace() => """
[CreateSyncVersion]
public async Task MakeArrayAsync(byte[] sampleBytes, CancellationToken ct = default)
{
    var arr =
        sampleBytes.AsMemory(0, 123).Span.ToArray();
}
""".Verify();

    [Fact]
    public Task PreserveUnrelatedSpan() => """
[CreateSyncVersion]
public async Task HasMemoryAsync(Memory<byte> mem)
{
    void Inner()
    {
        Unrelated mem = new();
        int shouldBeInt = mem.Span;
    }
}

class Unrelated
{
    public int Span { get; set; }
}
""".Verify();

    [Fact]
    public Task NonPredefinedTypes() => """
using N2;
using static N2.C1;

namespace N1
{
    partial class Class
    {
        [CreateSyncVersion]
        async Task FillAsync(Memory<C2.Accelerometer> accelerometers)
        {
            C2.Accelerometer a = new(1, 2, 3);
            accelerometers.Span[0] = a;
        }
    }
}

namespace N2
{
    internal class C1
    {
        public class C2
        {
            public record struct Accelerometer(short X, short Y, short Z);
        }
    }
}
""".Verify(sourceType: SourceType.Full);

    [Fact]
    public Task ConvertMemoryToSpan() => """
Memory<byte> GetMemory() => MemoryPool<byte>.Shared.Rent().Memory;

[CreateSyncVersion]
async Task MethodAsync()
{
    var m = GetMemory();
}
""".Verify();

    [Fact]
    public Task ConvertMemoryToSpanAfterPropertyAccess() => """
var m = MemoryPool<byte>.Shared.Rent().Memory;
""".Verify(sourceType: SourceType.MethodBody);

#if NET8_0_OR_GREATER
    [Fact]
    public Task ListOfMemories() => """
[CreateSyncVersion]
public static async Task WriteAsync(IAsyncEnumerable<ReadOnlyMemory<byte>> buffers, Stream stream, CancellationToken ct)
{
    await foreach (var buffer in buffers)
    {
        var length = buffer.Span.Length;
        await stream.WriteAsync(buffer, ct).ConfigureAwait(true);
    }
}
""".Verify();
#endif

    [Fact]
    public Task ChangeType() => """

public static IEnumerable<System.Drawing.Point> GetPointsFromMemory(IEnumerable<ReadOnlyMemory<bool>> input)
{
    yield return default;
}

public static async IAsyncEnumerable<System.Drawing.Point> GetPointsFromMemoryAsync(IAsyncEnumerable<ReadOnlyMemory<bool>> input, [EnumeratorCancellation] CancellationToken cancellationToken = default)
{
    yield return default;
}

[CreateSyncVersion]
public static async IAsyncEnumerable<Point> GetPoints<T>(IAsyncEnumerable<T[]> input, int start, int end, Func<T, bool> convertToBool, [EnumeratorCancellation] CancellationToken cancellationToken = default)
{
    static async IAsyncEnumerable<ReadOnlyMemory<bool>> Convert(IAsyncEnumerable<T[]> input, int start, int end, Func<T, bool> convertToBool, [EnumeratorCancellation] CancellationToken cancellationToken = default)
    {
        await foreach (var element in input.WithCancellation(cancellationToken).ConfigureAwait(false))
        {
            yield return new ReadOnlyMemory<bool>([.. element.AsMemory(start, end).ToArray().Select(convertToBool)]);
        }
    }

    await foreach (var contour in GetPointsFromMemoryAsync(Convert(input, start, end, convertToBool, cancellationToken), cancellationToken).ConfigureAwait(false))
    {
        yield return contour;
    }
}
""".Verify();

    [Fact]
    public Task AccessIndexer() => """
[CreateSyncVersion]
public static async IAsyncEnumerable<Memory<bool>> MethodAsync<T>(IAsyncEnumerable<Memory<bool>> input, [EnumeratorCancellation] CancellationToken cancellationToken = default)
{
    await foreach (var elem in input.ConfigureAwait(false))
    {
        _ = elem.Span[0];
        yield return elem;
    }
}
""".Verify();

    [Fact]
    public Task ReturnCollectionOfMemoriesInATuple() => """
[CreateSyncVersion]
public static async IAsyncEnumerable<(Memory<bool> Mem, int Num)> MethodAsync<T>(IAsyncEnumerable<Memory<bool>> input, [EnumeratorCancellation] CancellationToken cancellationToken = default)
{
    await foreach (var elem in input.ConfigureAwait(false))
    {
        yield return (elem, 1);
    }
}
""".Verify();

    [Fact]
    public Task ReturnCollectionOfNullableMemoriesInATuple() => """
[CreateSyncVersion]
public static async IAsyncEnumerable<(Memory<bool> Mem, int Num)> MethodAsync<T>(IAsyncEnumerable<Memory<bool>> input, [EnumeratorCancellation] CancellationToken cancellationToken = default)
{
    await foreach (Memory<bool>? elem in input.ConfigureAwait(false))
    {
        yield return (elem.Value, 1);
    }
}
""".Verify();

    [Fact]
    public Task NullableMemoryVariable() => """
[CreateSyncVersion]
public static async Task MethodAsync<T>()
{
    IAsyncEnumerator<ReadOnlyMemory<bool>> z = null!;
    ReadOnlyMemory<bool>? value = null;
    value = z.Current;
}
""".Verify();

    [Fact]
    public Task MemoryAssignedNullRemainsMemory() => """
[CreateSyncVersion]
public static async Task MethodAsync<T>()
{
    ReadOnlyMemory<bool>? value = null;
}
""".Verify();

    [Fact]
    public Task PreserveClassMemory() => """
private readonly ReadOnlyMemory<byte> memory = null!;

[CreateSyncVersion]
public async Task MethodAsync(Memory<byte> buffer, CancellationToken cancellationToken = default)
{
    memory.Span.Slice(1, 2).CopyTo(buffer.Span);
}
""".Verify();

    [Fact]
    public Task PreserveSpanWithExtensionMethods() => """
namespace Tests;

internal static class MemoryExtensions
{
    public static ReadOnlyMemory<byte> GetStuff(this int z) => new byte[1];
}

internal partial class Class
{
    [Zomp.SyncMethodGenerator.CreateSyncVersion]
    public async Task MethodAsync(CancellationToken cancellationToken = default)
    {
        UseSpan(6.GetStuff().Span);
    }

    public void UseSpan(ReadOnlySpan<byte> span)
    {
    }
}
""".Verify(sourceType: SourceType.Full);

    [Fact]
    public Task AppendSpanToExtensionMethodReturningMemory() => """
namespace Tests;

internal static class MemoryExtensions
{
    public static ReadOnlyMemory<byte> GetStuff(this int z) => new byte[1];
}

internal partial class Class
{
    [CreateSyncVersion]
    public async Task MethodAsync(Stream stream, CancellationToken cancellationToken = default)
    {
        await DoAsync(6.GetStuff());
    }

    public void UseSpan(ReadOnlySpan<byte> span)
    {
    }

    public async Task DoAsync(ReadOnlyMemory<byte> memory)
    {
    }

    public void Do(ReadOnlySpan<byte> memory)
    {
    }
}
""".Verify(sourceType: SourceType.Full);
}
