namespace Generator.Tests;

public class DelegateTests
{
    [Theory]
    [InlineData("await Task.CompletedTask;")]
    [InlineData("{ await Task.CompletedTask; };")]
    public Task DropCompletedTaskFromLambda(string statements)
        => $"var delAsync = async () => {statements}"
        .Verify(disableUnique: true, sourceType: SourceType.MethodBody);

    [Fact]
    public Task AsyncDelegate() => """
var delAsync = async () => await Task.CompletedTask;
await delAsync();
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task AsyncSimpleLambda() => """
Func<int, Task<int>> delAsync = async x => await Task.FromResult(x);
var result = await delAsync(1);
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task DropCompletedTaskFromSimpleLambda()
        => "Func<int, Task> delAsync = async x => await Task.CompletedTask;"
        .Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task FuncToActionInParameter() => """
[CreateSyncVersion]
async Task MethodAsync(Func<int, Task> bar)
{
    await bar(5);
}
""".Verify();

    [Fact]
    public Task FuncToActionInParameterExplicitInvoke() => """
[CreateSyncVersion]
async Task MethodAsync(Func<Task> bar)
{
    await bar.Invoke();
}
""".Verify();

    [Fact]
    public Task FuncToActionInParameterTwice() => """
[CreateSyncVersion]
async Task MethodAsync(Func<Func<Task>> bar)
{
    await bar()();
}
""".Verify();

    [Fact]
    public Task FuncToActionInParameterTwiceExplicitInvoke() => """
[CreateSyncVersion]
async Task MethodAsync(Func<Func<Task>> bar)
{
    await bar().Invoke();
}
""".Verify();

    [Fact]
    public Task FuncToActionInParameterTwiceWithArgument() => """
[CreateSyncVersion]
async Task MethodAsync(Func<int, Func<Task>> bar)
{
    await bar(9)();
}
""".Verify();

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public Task AsyncDelegateWithCancellationToken(bool explicitParameter)
    {
        var @explicit = explicitParameter ? "CancellationToken " : string.Empty;
        return $"""
Func<CancellationToken, Task<int>> delAsync = async ({@explicit}ct) => await Task.FromResult(2);
var result = await delAsync(CancellationToken.None);
""".Verify(disableUnique: true, sourceType: SourceType.MethodBody);
    }

    [Fact]
    public Task AsyncDelegateWithParameter()
        => "Func<Point, Size, Task> delAsync = async (p, s) => await Task.CompletedTask;"
        .Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task AsyncVarDelegateWithParameter()
        => "var delAsync = async (Point p, Size s) => await Task.CompletedTask;"
        .Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task AsyncVarDelegateWithParameterAndReturnType()
        => "var delAsync = async (Point p, Size s) => await Task.FromResult(p);"
        .Verify(sourceType: SourceType.MethodBody);

    [Theory]
    [InlineData("null!")]
    [InlineData("new Progress<int>()")]
    public Task AsyncDelegateWithIProgress(string iProgressArg) => $"""
Func<IProgress<int>, CancellationToken, Task<int>> delAsync = async (p, ct) => await Task.FromResult(2);
var result = await delAsync({iProgressArg}, CancellationToken.None);
""".Verify(disableUnique: true, sourceType: SourceType.MethodBody);

    [Theory]

    [InlineData("null")]
    [InlineData("new Progress<int>()")]
    public Task AsyncDelegateWithNullableIProgress(string iProgressArg) => $"""
Func<IProgress<int>?, CancellationToken, Task<int>> delAsync = async (p, ct) => await Task.FromResult(2);
var result = await delAsync({iProgressArg}, CancellationToken.None);
""".Verify(disableUnique: true, sourceType: SourceType.MethodBody);

    [Fact]
    public Task AsyncDelegateExplicit() => """
Func<System.Threading.Tasks.Task> delAsync = async () => await Task.CompletedTask;
await delAsync();
""".Verify(sourceType: SourceType.MethodBody);
}
