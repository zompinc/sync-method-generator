namespace Generator.Tests;

public class SyncOnlyTests
{
    [Theory]
    [InlineData(true, "")]
    [InlineData(true, "if (!await component.AsyncDump(ct)) { }\n")]
    [InlineData(false, "\nif (!await component.AsyncDump(ct)) { }")]
    [InlineData(false, "\nif (!await component.AsyncDump(ct)) throw new InvalidOperationException(\"async exception\");")]
    public Task SimpleMacro(bool before, string additionalIgnorableCommands) => $$"""
Component component = new();

[CreateSyncVersion]
public async Task ExecAsync(CancellationToken ct)
{
{{(before ? additionalIgnorableCommands : string.Empty)}}#if SYNC_ONLY
    throw new InvalidOperationException("Some exception");
#endif{{(before ? string.Empty : additionalIgnorableCommands)}}
}

class Component
{
    internal async Task<bool> AsyncDump(CancellationToken token) {
        return await Task.FromResult(false);
    }
}
""".Verify(false, true);

    [Fact]
    public Task InsideEmptyIf() => $$"""
if (true)
{
#if SYNC_ONLY
    throw new InvalidOperationException("Some exception");
#endif
}
""".Verify(false, true, sourceType: SourceType.MethodBody);

    [Fact]
    public Task StatementAtTheEnd() => $$"""

#if SYNC_ONLY
#endif
Console.Write("Done");
""".Verify(false, true, sourceType: SourceType.MethodBody);

#if NET8_0_OR_GREATER
    [Fact]
    public Task DoNotRemove() => """
[CreateSyncVersion]
public async Task MethodAsync(string source, CancellationToken ct)
{
#if SYMBOL1
    ArgumentNullException.ThrowIfNull(source);
#elif SYMBOL2
    ArgumentNullException.ThrowIfNull(source);
#else
    ArgumentNullException.ThrowIfNull(source);
#endif
}
""".Verify();
#endif

    [Fact]
    public Task DoNotRemoveInsideSyncOnly() => """
#if SYNC_ONLY
#if SYMBOL
throw new global::System.InvalidOperationException("Some exception");
#endif
#endif
await Task.CompletedTask;
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task NotSyncOnly() => """
#if !SYNC_ONLY
Console.Write("Async");
#endif
await Task.CompletedTask;
""".Verify(sourceType: SourceType.MethodBody);

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public Task NotSyncOnlyInsideSyncOnly(bool atLastToken)
    {
        var lastStatement = string.Empty;
        if (!atLastToken)
        {
            lastStatement = "await Task.CompletedTask;";
        }

        return $$"""
if (true) { }
#if SYNC_ONLY
#if !SYNC_ONLY
Console.Write("Async");
#endif
#endif
{{lastStatement}}
""".Verify(disableUnique: true, sourceType: SourceType.MethodBody);
    }

    [Fact]
    public Task NestedSyncOnly() => """
#if SYNC_ONLY
#if SYNC_ONLY
System.Console.Write("Sync");
#endif
#endif
await Task.CompletedTask;
""".Verify(sourceType: SourceType.MethodBody);

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public Task SyncOnlyBeforeMethodBody(bool beforeDeclaration) => $$"""
{{(beforeDeclaration ? "[CreateSyncVersion]\n" : string.Empty)}}#if SYNC_ONLY
[global::System.Obsolete]
[global::System.Diagnostics.CodeAnalysis.ExcludeFromCodeCoverage]
#endif{{(beforeDeclaration ? string.Empty : "\n[CreateSyncVersion]")}}
public async Task MethodWithObsoleteSyncAsync()
{
    await Task.Delay(1000);
}
""".Verify(disableUnique: true);

    [Fact]
    public Task InsideParameter() => $$"""
[CreateSyncVersion]
public async Task<bool> IsNullAsync(
#if SYNC_ONLY
global::System.Data.IDataReader reader,
#else
DbDataReader reader,
#endif
int i)
{
    return await reader.IsDBNullAsync(i);
}
""".Verify(disableUnique: true);

    [Fact]
    public Task LastParameter() => $$"""
[CreateSyncVersion]
public async Task<bool> IsNullAsync(
#if SYNC_ONLY
global::System.Data.IDataReader reader
#else
DbDataReader reader
#endif
)
{
    return await reader.IsDBNullAsync(0);
}
""".Verify(disableUnique: true);

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public Task NotSyncOnlyFollowedBySyncOnly(bool syncFirst, bool useElse)
    {
        var conditions = syncFirst switch
        {
            true when useElse => """
#if SYNC_ONLY
System.Console.Write("Sync");
#else
Console.Write("Async");
#endif
""",
            true when !useElse => """
#if SYNC_ONLY
System.Console.Write("Sync");
#endif
#if !SYNC_ONLY
Console.Write("Async");
#endif
""",
            false when useElse => """
#if !SYNC_ONLY
Console.Write("Async");
#else
System.Console.Write("Sync");
#endif
""",
            _ => """
#if SYNC_ONLY
System.Console.Write("Sync");
#endif
#if !SYNC_ONLY
Console.Write("Async");
#endif
""",
        };

        return $$"""
{{conditions}}
await Task.CompletedTask;
""".Verify(disableUnique: true, sourceType: SourceType.MethodBody);
    }

    [Fact]
    public Task ProhibitElif() => """
#if SYNC_ONLY
Console.Write("Async");
#elif Symbol
Console.Write("Whatevs");
#endif
await Task.CompletedTask;
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task DoNotMixSymbols() => """
#if SYMBOL1 && !(SYNC_ONLY || SYMBOL2)
System.Console.Write("Sync");
#endif
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task SwitchStatementProcessesDirectives() => """
var i = 0;
switch (i)
{
    case 0:
#if !SYNC_ONLY
        Console.Write("Async");
#endif
        break;
    case 2:
#if SYNC_ONLY
        System.Console.Write("Sync");
#endif
        break;
    case 3:
#if SYMBOL
        System.Console.Write("Symbol");
#endif
        break;
}

await Task.CompletedTask;
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task MultipleBlocksArentInterfering() => """
        string a = await Task.FromResult("");
        int b = 0;

        if (a != null)
        {
            b = 50;
        }

#if SYNC_ONLY
        _ = a + b;
#else
        _ = a + b + await Task.FromResult(30);
#endif
""".Verify(sourceType: SourceType.MethodBody);

    [Fact(Skip = "Need to fix")]
    public Task SyncOnlyAroundConstructor() => """
        _ = new
#if SYNC_ONLY
            global::System.Text.UTF8Encoding
#else
            UTF32Encoding
#endif
            ();
""".Verify(sourceType: SourceType.MethodBody);

    [Fact(Skip = "Need to fix")]
    public Task SyncOnlyInitializer() => """
        _ = new XmlReaderSettings
        {
            Async =
#if SYNC_ONLY
            false
#else
            true
#endif
            ,
        };
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task SwitchExpressionArm() => """
        var kind = 0;
        _ = kind switch
        {
#if SYNC_ONLY
            0 => "sync",
#else
            0 => await Task.FromResult("async"),
#endif
            _ => "other",
        };
        _ = kind switch
        {
#if SYNC_ONLY
            1 => "sync only",
#endif
            _ => "other",
        };
        _ = kind switch
        {
            0 => "first",
#if !SYNC_ONLY
            1 => await Task.FromResult("async only"),
#endif
            _ => "other",
        };
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task SwitchExpressionArmNestedDirective() => """
        var kind = 0;
        _ = kind switch
        {
            // Before the sync arm
#if SYNC_ONLY
#if EXTRA
            1 => "sync extra",
#endif
#endif
            _ => "other",
        };
        _ = kind switch
        {
#if !EXTRA
#if !SYNC_ONLY
            1 => await Task.FromResult("async extra"),
#endif
#endif
            _ => "other",
        };
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task SwitchExpressionArmSplitDirective() => """
        var kind = 0;
        _ = kind switch
        {
            0 =>
#if !EXTRA
                "a",
#else
                "b",
#endif
            _ => "c",
        };
        _ = kind switch
        {
            0 =>
#if !EXTRA
                "a",
#elif OTHER
                "b",
#else
                "c",
#endif
            _ => "d",
        };
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task SyncOnlyArgument() => """
        _ = new UTF8Encoding(
#if SYNC_ONLY
            false
#else
            true
#endif
            );
""".Verify(sourceType: SourceType.MethodBody);
}
