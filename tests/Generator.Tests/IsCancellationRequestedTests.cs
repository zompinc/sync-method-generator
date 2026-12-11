namespace Generator.Tests;

public class IsCancellationRequestedTests
{
    [Fact]
    public Task WhileNotCancelled() => $$"""
while (((!((ct.IsCancellationRequested)))))
{
    await Task.Delay(120000, ct);
}
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task IfCancelled() => $$"""
if (((((ct.IsCancellationRequested)))))
{
    await Task.Delay(120000, ct);
}
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task IfNotCancelled() => $$"""
if (((!((ct.IsCancellationRequested)))))
{
    await Task.Delay(120000, ct);
}
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task WhileNotCancelledThenThrow() => """
while (!ct.IsCancellationRequested)
{
    await Task.Delay(120000, ct);
}

throw new OperationCanceledException();
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task WhileNotCancelledChecksInside() => """
while (!ct.IsCancellationRequested)
{
    await Task.Delay(120000, ct);
    if (ct.IsCancellationRequested)
    {
        break;
    }
}

Console.WriteLine("Stopped");
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task WhileNotCancelledReturns() => """
while (!ct.IsCancellationRequested)
{
    await Task.Delay(120000, ct);
    if (Environment.TickCount > 0)
    {
        return;
    }
}

Console.WriteLine("Stopped");
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task WhileNotCancelledBreaks() => """
while (!ct.IsCancellationRequested)
{
    await Task.Delay(120000, ct);
    if (Environment.TickCount > 0)
    {
        break;
    }
}

Console.WriteLine("Stopped");
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task CSharp_15_ContinueOuterLeavesLoop() => """
outer: foreach (var item in new[] { 1, -1 })
{
    while (!ct.IsCancellationRequested)
    {
        await Task.Delay(120000, ct);
        if (item < 0)
        {
            continue outer;
        }
    }

    Console.WriteLine(item);
}
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task CSharp_15_BreakOuterFromNestedLoopLeavesLoop() => """
outer: for (var i = 0; i < 2; i++)
{
    while (!ct.IsCancellationRequested)
    {
        await Task.Delay(120000, ct);
        foreach (var item in new[] { i })
        {
            break outer;
        }
    }

    Console.WriteLine(i);
}
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task CSharp_15_BreakToInnerLabelStaysInLoop() => """
while (!ct.IsCancellationRequested)
{
    await Task.Delay(120000, ct);
    inner: foreach (var item in new[] { 1 })
    {
        break inner;
    }
}
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task BreakInsideSwitchStaysInLoop() => """
while (!ct.IsCancellationRequested)
{
    await Task.Delay(120000, ct);
    switch (Environment.TickCount)
    {
        case 0:
            break;
    }
}
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task WhileNotCancelledNeverReturns() => """
[CreateSyncVersion]
async Task MethodAsync(CancellationToken ct)
{
    while (!ct.IsCancellationRequested)
    {
        await Task.Delay(120000, ct);
        if (Environment.TickCount > 0)
        {
            Fail();
        }
    }
}

[System.Diagnostics.CodeAnalysis.DoesNotReturn]
static void Fail() => throw new InvalidOperationException();
""".Verify();

    [Fact]
    public Task WhileTrueWrittenByHand() => """
while (true)
{
    await Task.Delay(120000, ct);
}
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task WhileNotCancelledReplacedBySyncOnly() => """
#if SYNC_ONLY
System.Threading.Thread.Sleep(120000);
#else
while (!ct.IsCancellationRequested)
{
    await Task.Delay(120000, ct);
}
#endif
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task CatchFilterChecksCancellation() => """
try
{
    await Task.Delay(1, ct);
}
catch (OperationCanceledException) when (ct.IsCancellationRequested)
{
    throw;
}
catch (Exception)
{
}
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task CatchFilterChecksCancellationAndMore() => """
try
{
    await Task.Delay(1, ct);
}
catch (OperationCanceledException) when (ct.IsCancellationRequested || Environment.TickCount > 0)
{
    throw;
}
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task CatchFilterKeepsPreservedToken() => """
[CreateSyncVersion(PreserveCancellationToken = true)]
public async Task MethodAsync(CancellationToken ct)
{
    try
    {
        await Task.Delay(1, ct);
    }
    catch (OperationCanceledException) when (ct.IsCancellationRequested)
    {
        throw;
    }
}
""".Verify();
}
