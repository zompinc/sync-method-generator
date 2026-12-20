namespace Generator.Tests;

public class TaskTests
{
#if NET6_0_OR_GREATER
    [Fact]
    public Task DropWaitAsync() => """
[CreateSyncVersion]
public async Task MethodAsync(XmlReader reader, CancellationToken ct)
{
    _ = await reader.ReadAsync().WaitAsync(ct);
}
""".Verify();

    [Fact]
    public Task DropWaitAsyncFullSource() => """
private XmlReader reader;

[CreateSyncVersion]
public async Task MethodAsync(CancellationToken ct = default)
{
    _ = await reader.ReadAsync().WaitAsync(ct);
}
""".Verify();

    [Fact]
    public Task DropWaitAsyncStatement() => """
[CreateSyncVersion]
public async Task MethodAsync(Task task, CancellationToken ct)
{
    await task.WaitAsync(ct);
}
""".Verify();
#endif

    [Fact]
    public Task DropConfigureAwaitStatement() => """
[CreateSyncVersion]
public async Task MethodAsync(Task task, CancellationToken ct)
{
    await task.ConfigureAwait(false);
}
""".Verify();

    [Fact]
    public Task ReportWhenAll() => """
[CreateSyncVersion]
public async Task MethodAsync()
{
    await Task.WhenAll(FooAsync(), FooAsync());
}

private async Task FooAsync() => await Task.CompletedTask;
private void Foo() { }
""".Verify();

    [Fact]
    public Task ReportAwaitedTaskProperty() => """
[CreateSyncVersion]
public async Task WaitAsync(TaskCompletionSource<int> tcs)
{
    await tcs.Task;
    Console.WriteLine("after");
}
""".Verify();

    [Fact]
    public Task ReportEveryAwaitedStoredTask() => """
TaskCompletionSource<int> tcs = new();
Task task = Task.CompletedTask;
Task[] tasks = [];

[CreateSyncVersion]
public async Task MethodAsync()
{
    await task.ConfigureAwait(false);
    await tasks[0];
    Console.WriteLine(await tcs.Task);
    await Task.CompletedTask;
}
""".Verify();

    [Fact]
    public Task ReportWhenAny() => """
[CreateSyncVersion]
public async Task MethodAsync()
{
    _ = await Task.WhenAny(FooAsync(), FooAsync());
}

private async Task FooAsync() => await Task.CompletedTask;
private void Foo() { }
""".Verify();

    [Fact]
    public Task ConfigureAwaitOnAnUnboundCall() => """
[CreateSyncVersion]
static async Task ReadAsync(dynamic d)
{
    await d.ReadPayloadAsync().ConfigureAwait(false);
}
""".Verify();

    [Fact]
    public Task ConfigureAwaitOnAnUnboundCallInADeclaration() => """
[CreateSyncVersion]
static async Task<dynamic> ReadAsync(dynamic d)
{
    dynamic payload = await d.ReadPayloadAsync().ConfigureAwait(false);
    return payload;
}
""".Verify();

    [Fact]
    public Task ConfigureAwaitInConditional() => """
var room = 1;
var buffer = new byte[1];
var single = room > 0 ? await Stream.Null.ReadAsync(buffer, 0, room, ct).ConfigureAwait(false) : 0;
var broken = room > 0
    ? await Stream.Null.ReadAsync(buffer, 0, room, ct).ConfigureAwait(false)
    : 0;
""".Verify(sourceType: SourceType.MethodBody);
}
