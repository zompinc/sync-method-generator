namespace Generator.Tests;

public class NamingTests
{
    [Fact]
    public Task AsyncInMiddleOfName() => """
static Task<int> LoadAsync(int i) => Task.FromResult(i);
static int Load(int i) => i;

[CreateSyncVersion]
async Task<int> XAsyncYAsync() => await LoadAsync(1);

[CreateSyncVersion]
async Task<int> CallerAsync() => await XAsyncYAsync() + await this.XAsyncYAsync();
""".Verify();

    [Fact]
    public Task AsyncInMiddleOfNameOnType() => """
namespace Test;

[CreateSyncVersion]
partial class C
{
    static Task<int> LoadAsync(int i) => Task.FromResult(i);

    async Task<int> XAsyncYAsync() => await LoadAsync(1);

    async Task<int> CallerAsync() => await XAsyncYAsync();
}
""".Verify(sourceType: SourceType.Full);

    [Fact]
    public Task AsyncInMiddleOfExtensionName() => """
[CreateSyncVersion]
static async Task<int> XAsyncYAsync(this int i) => await Task.FromResult(i);

[CreateSyncVersion]
static async Task<int> CallerAsync() => await 1.XAsyncYAsync();
""".Verify(sourceType: SourceType.StaticClassBody);
}
