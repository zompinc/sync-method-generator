namespace Generator.Tests;

public class UnitTests
{
    // Uses SourceType.Full because the defect is that a file scoped using does not
    // reach the generated file. A global using would apply to it and hide the problem.
    [Fact]
    public Task GenericTypeInDeclarationPattern() => """
namespace N
{
    public class A { }
}

namespace M
{
    using N;

    public partial class B
    {
        [CreateSyncVersion]
        public async Task DoSomethingAsync(object arg)
        {
            if (arg is List<A> lst)
            {
                await Task.Delay(1);
            }
        }
    }
}
""".Verify(sourceType: SourceType.Full);

    [Fact]
    public Task GenericTypeInTypeOfExpression() => """
namespace N
{
    public class A { }
}

namespace M
{
    using N;

    public partial class B
    {
        [CreateSyncVersion]
        public async Task DoSomethingAsync()
        {
            _ = typeof(List<A>);
            await Task.Delay(1);
        }
    }
}
""".Verify(sourceType: SourceType.Full);

    [Fact]
    public Task GenericMethodInferringTaskTypeArgument() => """
[CreateSyncVersion]
public async Task<bool> FooAsync()
{
    return await Bar(() => Task.FromResult(true));
}

public T Bar<T>(Func<T> innerLogic) => innerLogic();
""".Verify();

    [Fact]
    public Task GenericMethodWithExplicitTaskTypeArgument() => """
[CreateSyncVersion]
public async Task<bool> FooAsync()
{
    return await Bar<Task<bool>>(() => Task.FromResult(true));
}

public T Bar<T>(Func<T> innerLogic) => innerLogic();
""".Verify();

    [Fact]
    public Task GenericClass() => """
namespace Test;
partial class GenericClass<T1, T2> where T1 : struct where T2 : class
{
    [CreateSyncVersion]
    async void EmptyAsync()
    {
    }
}
""".Verify(sourceType: SourceType.Full);

    [Fact]
    public Task GenericClassMemberAccess() => """
namespace Test;
partial class GenericClass<T>
{
    private const string Bar = "Bar";

    [CreateSyncVersion]
    public async Task MethodAsync()
    {
        _ = Bar;
    }
}

""".Verify(sourceType: SourceType.Full);

    [Fact]
    public Task GenericAsyncCall() => """
namespace Test;
partial class GenericClass<T>
{
    [CreateSyncVersion]
    public async Task<T> FooAsync<T>(CancellationToken ct = default)
        => await this.InnerFooAsync<T>(ct);

    private async Task<T> InnerFooAsync<T>(CancellationToken ct = default) => default;
    private T InnerFoo<T>() => default;
}
""".Verify(sourceType: SourceType.Full);

    [Fact]
    public Task DropCompletedTask() => """
[CreateSyncVersion]
public async Task ExecAsync(CancellationToken ct)
{
    await Task.CompletedTask;
}
""".Verify();

    [Theory]
    [InlineData("{ return Task.CompletedTask; }")]
    [InlineData("{ return Task.CompletedTask; Console.WriteLine(\"123\"); }")]
    [InlineData("=> Task.CompletedTask;")]
    public Task DropUnawaitedCompletedTask(string statement) => $"""
[Zomp.SyncMethodGenerator.CreateSyncVersion]
public static Task DoSomethingAsync() {statement}
""".Verify(disableUnique: true);

    [Theory]
    [InlineData("{ return default; }")]
    [InlineData("{ return new(); }")]
    [InlineData("{ return new ValueTask(); }")]
#if NETCOREAPP1_0_OR_GREATER
    [InlineData("{ return ValueTask.CompletedTask; }")]
    [InlineData("{ return ValueTask.CompletedTask; Console.WriteLine(\"123\"); }")]
    [InlineData("=> ValueTask.CompletedTask;")]
#endif
    public Task DropUnawaitedCompletedValueTask(string statement) => $"""
[Zomp.SyncMethodGenerator.CreateSyncVersion]
public static ValueTask DoSomethingAsync() {statement}
""".Verify(disableUnique: true);

    [Fact]
    public Task KeepDefaultValueTaskWithResult() => $"""
[Zomp.SyncMethodGenerator.CreateSyncVersion]
public static ValueTask<int> ReturnDefaultAsync() => default;
""".Verify();

    [Theory]
    [InlineData("{ return new(1); }")]
    [InlineData("{ return new ValueTask<int>(1); }")]
#if NETCOREAPP1_0_OR_GREATER
    [InlineData("{ return ValueTask.FromResult(1); }")]
#endif
    public Task ReturnValueTaskInstance(string statement) => $"""
[Zomp.SyncMethodGenerator.CreateSyncVersion]
public static ValueTask<int> ReturnAsync() {statement}
""".Verify(disableUnique: true);

    // The argument must be rewritten like any other expression: here the token it passes
    // is a parameter the synchronized method no longer has.
    [Theory]
    [InlineData("new(Tally(ct))")]
    [InlineData("new ValueTask<int>(Tally(ct))")]
    public Task ReturnValueTaskInstanceRewritesArgument(string creation) => $"""
[CreateSyncVersion]
public static ValueTask<int> CountAsync(CancellationToken ct) => {creation};

private static int Tally(CancellationToken ct) => 1;

private static int Tally() => 1;
""".Verify(disableUnique: true);

    [Fact]
    public Task ReturnValueTask() => """
[CreateSyncVersion]
private ValueTask ReturnAsync(bool input)
{
    if (input)
    {
        return ReturnAsync();
    }
    return ReturnAsync();
}

private ValueTask ReturnAsync() => default;
private void Return() { }
""".Verify();

    [Fact]
    public Task ReturnValueTaskNoBody() => """
[CreateSyncVersion]
private ValueTask ReturnAsync(bool input)
{
    if (input) return ReturnAsync();
    return ReturnAsync();
}

private ValueTask ReturnAsync() => default;
private void Return() { }
""".Verify();

    [Fact]
    public Task ReturnValueTaskConditional() => """
[CreateSyncVersion]
private ValueTask ReturnAsync(bool input)
{
    return input ? ReturnAsync() : ReturnAsync();
}

private ValueTask ReturnAsync() => ReturnAsync();
private void Return() { }
""".Verify();

    [Fact]
    public Task ReturnValueTaskConditionalTrue() => """
[CreateSyncVersion]
private ValueTask ReturnTrueAsync(bool input)
{
    return input ? ReturnAsync() : default;
}

private ValueTask ReturnAsync() => default;
private void Return() { }
""".Verify();

    [Fact]
    public Task ReturnValueTaskConditionalFalse() => """
[CreateSyncVersion]
private ValueTask ReturnFalseAsync(bool input)
{
    return input ? default : ReturnAsync();
}

private ValueTask ReturnAsync() => default;
private void Return() { }
""".Verify();

    [Fact]
    public Task ReturnTask() => """
[CreateSyncVersion]
private Task ReturnAsync(bool input)
{
    if (input)
    {
        return ReturnAsync();
    }
    return ReturnAsync();
}

private Task ReturnAsync() => Task.CompletedTask;
private void Return() { }
""".Verify();

    [Fact]
    public Task ReturnTaskNoBody() => """
[CreateSyncVersion]
private Task ReturnAsync(bool input)
{
    if (input) return ReturnAsync();
    return ReturnAsync();
}

private Task ReturnAsync() => Task.CompletedTask;
private void Return() { }
""".Verify();

    [Fact]
    public Task ReturnDefaultValueTask() => """
[CreateSyncVersion]
private ValueTask ReturnAsync(bool input)
{
    if (input)
    {
        return default;
    }
    Console.WriteLine("123");
    return default;
}
""".Verify();

    [Fact]
    public Task MultipleClasses() => """
namespace NsOne
{
    public partial class C1
    {
        partial class C2
        {
            private protected partial class C3
            {
                private partial class C4
                {
                    [CreateSyncVersion]
                    async void EmptyAsync()
                    {
                    }
                }
            }
        }
    }
}

""".Verify(sourceType: SourceType.Full);

    [Fact]
    public Task HandleAttribute() => """
using System.Diagnostics.CodeAnalysis;

namespace Test;

public partial class Class
{
    [CreateSyncVersion]
    public async Task<int> ReadSomeBytesAsync(Stream stream)
    {
        var buffer = new byte[100];
        return await stream.ReadAsync(buffer, 0, 100);
    }
}
""".Verify(sourceType: SourceType.Full);

    [Fact]
    public Task HandleAttributeOnLocalFunction() => """
[Zomp.SyncMethodGenerator.CreateSyncVersion]
void Local()
{
}

Local();
await Task.CompletedTask;
""".Verify(sourceType: SourceType.MethodBody);

#if NETCOREAPP1_0_OR_GREATER
    [Fact]
    public Task DoNotDropInvocationChainThatHasAsyncAnywhere() => """
[CreateSyncVersion]
public static async Task WriteAllTextAsync(string file, string contents,
CancellationToken ct)
{
    await File.WriteAllTextAsync(file, contents, ct).ConfigureAwait(true);
}
""".Verify();
#endif

    [Fact]
    public Task PassIAsyncDisposable() => """

class ImplementsBothDisposables : IDisposable, IAsyncDisposable
{
    public void Dispose() => throw new NotImplementedException();

    public ValueTask DisposeAsync() => throw new NotImplementedException();
}

[CreateSyncVersion]
async Task MethodAsync(ImplementsBothDisposables a)
{
    await using (a.ConfigureAwait(false))
    {
    }
}
""".Verify();

    [Fact]
    public Task CallWithTypeParameters() => """
[CreateSyncVersion]
public async Task MyFuncAsync<T>()
{
    await MyFuncAsync<T>();
}
""".Verify();

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public Task TaskOfT(bool explicitType) => $$"""
[CreateSyncVersion]
public static async Task<Point> GetPointAsync()
{
    return await Task.FromResult{{(explicitType ? "<Point>" : string.Empty)}}(new Point(1, 2));
}
""".Verify(disableUnique: true);

    [Fact]
    public Task TaskOfTArray() => """
[CreateSyncVersion]
public static async Task<Point[]> GetPointAsync()
{
    return await Task.FromResult(new[] { new Point(1, 2) });
}
""".Verify();

    [Fact]
    public Task DropBrackets() => """
[CreateSyncVersion]
public static async Task<int> GetIntAsync()
{
    return (await Task.FromResult(new[] { 1, 2 }))[0];
}
""".Verify();

    [Fact]
    public Task TaskOfTIList() => """
[CreateSyncVersion]
public static async Task<IList<Point>> GetPointAsync()
{
    return await Task.FromResult(new[] { new Point(1, 2) });
}
""".Verify();

    [Fact]
    public Task TaskOfT2IList() => """
[CreateSyncVersion]
public static async Task<IList<T>> GetArrayOfTAsync<T>() where T: new()
{
    return await Task.FromResult(new T[] { new T() });
}
""".Verify();

    [Fact]
    public Task DefaultParameter() => """
[CreateSyncVersion]
public async Task GetColorAsync(FileAccess access = FileAccess.Read) { }
""".Verify();

    [Fact]
    public Task TaskOfArrayOfGeneric() => """
[CreateSyncVersion]
public static async Task<LinkedListNode<Point>[]> GetArrayOfTAsync<T>() where T : new()
{
    return await Task.FromResult(new LinkedListNode<Point>[] { });
}
""".Verify();

    [Fact]
    public Task ConvertAsyncDelegateToSync() => """
[CreateSyncVersion]
public async Task<int> MethodAsync(Func<Task<int>> task)
{
    var r = await task();
    return r;
}
""".Verify();

    [Fact]
    public Task ConvertAsyncDelegateToDelegate() => """
Action a = async delegate () { await Task.Delay(100); };
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task HandleAsTaskOnParameter() => """
[CreateSyncVersion]
public async Task<int> MethodAsync(ValueTask<int> vt)
{
    var r = await vt.AsTask();
    return r;
}
""".Verify();

    [Fact]
    public Task HandleAsTask() => """
public void OtherMethod() { }

public async ValueTask OtherMethodAsync() { }

[CreateSyncVersion]
public async Task MethodAsync() => await OtherMethodAsync().AsTask();
""".Verify();

    [Theory]
    [InlineData("await w.Delay(ct);")]
    [InlineData("await w.AsyncCondition(ct);")]
    [InlineData("if (await w.AsyncCondition(ct)){}")]
    [InlineData("if (!await w.AsyncCondition(ct)){}")]
    public Task DoNotCallPropertiesReturningGenericTasks(string invocation) => $$"""
private readonly ClassWithAsyncFunc w = new();

[CreateSyncVersion]
public async Task MyMethodAsync(CancellationToken ct)
{
    {{invocation}}
}

private class ClassWithAsyncFunc
{
    internal Func<CancellationToken, Task<bool>> AsyncCondition
        => (ct) => Task.FromResult(false);
    internal Func<CancellationToken, Task<bool>> Delay
        => (ct) => Task.FromResult(false);
}
""".Verify(false, true);

    [Fact]
    public Task DoNotCallPropertiesReturningGenericTasksExpression() => $$"""
private readonly ClassWithAsyncFunc w = new();

[CreateSyncVersion]
public async Task MyMethodAsync(CancellationToken ct)
    => await w.AsyncCondition(ct);

private class ClassWithAsyncFunc
{
    internal Func<CancellationToken, Task<bool>> AsyncCondition
        => (ct) => Task.FromResult(false);
}
""".Verify(false, true);

    [Theory]
    [InlineData("AsyncAction")]
    [InlineData("Delay")]
    public Task DoNotCallPropertiesReturningTasks(string methodName) => $$"""
private readonly ClassWithAsyncFunc w = new();

[CreateSyncVersion]
public async Task MyMethodAsync()
{
    await w.{{methodName}}(CancellationToken.None);
}

private class ClassWithAsyncFunc
{
    internal Func<CancellationToken, Task> {{methodName}}
        => (ct) => Task.CompletedTask;
}
""".Verify(disableUnique: true);

    [Fact]
    public Task CallPropertiesReturningTasksWithAsync() => """
private readonly ClassWithAsyncFunc w = new();

[CreateSyncVersion]
public async Task MyMethodAsync()
{
    await w.ActionAsync(CancellationToken.None);
}

private class ClassWithAsyncFunc
{
    internal Func<CancellationToken, Task> ActionAsync
        => (ct) => Task.CompletedTask;

    internal void Action()
    {
    }
}
""".Verify();

    [Fact]
    public Task WithAction() => """
[CreateSyncVersion]
public static async Task WithActionAsync(Action<Point, IEnumerable<Point>>? action) { }
""".Verify();

    [Fact]
    public Task MultipleInitializers() => """
[CreateSyncVersion]
public static async Task MethodAsync(CancellationToken ct)
{
    int a = await PrivateClass.FromResult(2, 6), b = await Task.FromResult(2),  c = await pc.IntProperty(ct);
}

static PrivateClass pc = new PrivateClass();

private class PrivateClass
{
    internal Func<CancellationToken, Task<int>> IntProperty => (ct) => Task.FromResult(2);

    public static Task<TResult> FromResult<TResult>(TResult delay, int unrelated) => Task.FromResult(delay);
}
""".Verify();

    [Fact]
    public Task LocalFunction() => """
[CreateSyncVersion]
public static async Task<int> InternalExampleAsync(Stream stream, CancellationToken ct)
{
    static async Task<int> Internal(Stream stream, CancellationToken ct)
    {
        var buf = new byte[1];
        return await stream.ReadAsync(buf, 0, 1, ct);
    }
    return await Internal(stream, ct);
}
""".Verify();

#if NETCOREAPP1_0_OR_GREATER
    [Fact]
    public Task BasicInterface() => """
namespace Test;

public partial interface IMyInterface
{
    [CreateSyncVersion]
    async Task MethodAsync()
    {
    }
}
""".Verify(sourceType: SourceType.Full);
#endif

    [Fact]
    public Task LocalFunctionNonGeneric() => """
[CreateSyncVersion]
public static async Task<int> InternalExampleAsync(Stream stream, CancellationToken ct)
{
    static async Task LocalFuncAsync()
    {
        await Task.CompletedTask;
    }

    await LocalFuncAsync();
    return await Task.FromResult(0);
}
""".Verify();

    [Fact]
    public Task LocalFunctionDelegateWithEndingAsync() => """
static async Task<int> SomeMethodAsync(Func<CancellationToken, Task<int>> _)
    => await Task.FromResult(0);

static int SomeMethod(Func<int> _) => 0;

[CreateSyncVersion]
public static async Task DoItAsync()
{
    static async Task<int> LocalAsync(CancellationToken ct)
    {
        return await Task.FromResult(0);
    }

    _ = await SomeMethodAsync(LocalAsync);
}
""".Verify();

    [Fact]
    public Task UnwrapExtensionMethod() => """
using System.Threading;
using System.Threading.Tasks;

namespace Zomp.SyncMethodGenerator.IntegrationTests
{
    using Extensi.ons123;
    partial class ExtensionMethods
    {
        [CreateSyncVersion]
        public static async Task ZeroParamsAsync(object o, CancellationToken ct) => await o.SomeMethodAsync(ct);
        [CreateSyncVersion]
        public static async Task OneParamsAsync(object o, string s, CancellationToken ct) => await o.SomeMethodAsync(s, ct);
        [CreateSyncVersion]
        public static async Task TwoParamsAsync(object o, string s, int i, CancellationToken ct) => await o.SomeMethodAsync(s, i, ct);
    }
}

namespace Extensi.ons123
{
    internal static class MyExtensionClass
    {
        public static async Task SomeMethodAsync(this object _, CancellationToken _1) => await Task.CompletedTask;
        public static void SomeMethod(this object _) { }
        public static async Task SomeMethodAsync(this object _, string _2, CancellationToken _1) => await Task.CompletedTask;
        public static void SomeMethod(this object _, string _2) { }
        public static async Task SomeMethodAsync(this object _, string _2, int _3, CancellationToken _1) => await Task.CompletedTask;
        public static void SomeMethod(this object _, string _2, int _3) { }
    }
}
""".Verify(sourceType: SourceType.Full);

    [Fact]
    public Task Preprocessor() => """
using System.Threading;
using System.Threading.Tasks;

namespace Test;

public partial class Class
{
#if false
These comments shouldn't show
#endif
#if true
#else
#endif
#region R1
#if true
    /// <summary>
    /// A summary
    /// </summary>
    [CreateSyncVersion]
    public async Task WrappedAsync() => await Task.CompletedTask;
#endif
#endregion
}

""".Verify(sourceType: SourceType.Full);

#if NETCOREAPP1_0_OR_GREATER
    [Fact]
    public Task Overloads() => """
[CreateSyncVersion]
async Task ReadAsMemoryAsync(Stream stream, byte[] sampleBytes, CancellationToken ct)
    => await stream.ReadAsync(sampleBytes.AsMemory(0, 123), ct).ConfigureAwait(false);

[CreateSyncVersion]
async Task ReadAsMemoryAsync(Stream stream, byte[] sampleBytes, int z)
    => await stream.ReadAsync(sampleBytes.AsMemory(0, 123)).ConfigureAwait(false);
""".Verify();

    [Fact]
    public Task ReportOverloadsWhichCollideWhenSynchronized() => """
[CreateSyncVersion]
async Task WriteAsync(int i, CancellationToken ct)
    => await Task.CompletedTask;

[CreateSyncVersion]
async Task WriteAsync(int i)
    => await Task.CompletedTask;
""".Verify();

    [Fact]
    public Task FindsASpan() => """
class ClassThatReturnsMemoryAndSpan
{
    public Memory<byte> GetMemory(int sizeHint = 0) => throw new NotImplementedException();
    public Span<byte> GetSpan(int sizeHint = 0) => throw new NotImplementedException();
}

[CreateSyncVersion]
private async Task GetMemoryOrSpanAsync()
{
    var instance = new ClassThatReturnsMemoryAndSpan();
    Memory<byte> mem = instance.GetMemory();
    var arr = mem.Span.ToArray();
}
""".Verify();
#endif

    [Fact]
    public Task WhenDroppingStatementLeaveTrivia() => $$"""
#if !MY_SPECIAL_SYMBOL
if (true)
{
}
#endif
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task BrokenIfStatement() => $$"""
#if MY_SPECIAL_SYMBOL
if (true)
#else
if (true)
#endif
{
}
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task BrokenUsingStatement() => $$"""
#if MY_SPECIAL_SYMBOL
using (var stream = new global::System.IO.MemoryStream())
#else
using (var stream2 = new global::System.IO.MemoryStream())
#endif
{
}
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task DirectiveInsideStatement() => $$"""
var bar =
#if MY_SPECIAL_SYMBOL
    true;
#else
    false;
#endif
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task DeleteIfBetweenPreprocessorDirectives() => """
#if MY_SPECIAL_SYMBOL
if (true)
{
}
#else
if (true)
{
}
#endif
""".Verify(sourceType: SourceType.MethodBody);

    /// <summary>
    /// A project which produces no XML documentation file compiles with
    /// <see cref="DocumentationMode.None"/>, which leaves documentation comments unstructured.
    /// The documentation of a removed parameter must still be dropped.
    /// </summary>
    /// <returns>A task.</returns>
    [Fact]
    public Task DropDocsOfRemovedParametersWithoutDocumentationFile() => """
namespace Test;

public partial class Class
{
    /// <summary>
    /// Reads a value.
    /// </summary>
    /// <param name="input">Where to read from.</param>
    /// <param name="cancellationToken">Cancellation token.</param>
    /// <returns>A task.</returns>
    [Zomp.SyncMethodGenerator.CreateSyncVersion]
    public async Task ReadAsync(Stream input, CancellationToken cancellationToken = default)
        => await input.FlushAsync(cancellationToken);
}
""".Verify(sourceType: SourceType.Full, documentationMode: DocumentationMode.None);

    /// <summary>
    /// A cref is resolved against the file it lands in, so the generated file needs the using
    /// directives which were in scope where the documentation was written. Without them a
    /// project building with warnings as errors fails on CS1574.
    /// </summary>
    /// <returns>A task.</returns>
    [Fact]
    public Task KeepUsingsSoDocumentationCrefsResolve() => """
using System.Text;

namespace Test
{
    using System.Net.Sockets;

    public partial class Class
    {
        /// <summary>
        /// Sends a <see cref="StringBuilder"/> over a <see cref="Socket"/>.
        /// </summary>
        /// <param name="input">Where to read from.</param>
        /// <param name="cancellationToken">Cancellation token.</param>
        [Zomp.SyncMethodGenerator.CreateSyncVersion]
        public async Task SendAsync(Stream input, CancellationToken cancellationToken = default)
            => await input.FlushAsync(cancellationToken);
    }
}
""".Verify(sourceType: SourceType.Full);

    /// <summary>
    /// The task a method returned is not returned by its synchronized version, so documentation
    /// describing that task describes nothing. Documentation of a value which survives stays.
    /// </summary>
    /// <returns>A task.</returns>
    [Fact]
    public Task DropReturnsDocumentationWhenNothingIsReturned() => """
/// <summary>
/// Reads a value.
/// </summary>
/// <param name="input">Where to read from.</param>
/// <returns>A <see cref="Task"/> that represents the asynchronous read.</returns>
[Zomp.SyncMethodGenerator.CreateSyncVersion]
public async Task ReadAsync(Stream input)
    => await input.FlushAsync();

/// <summary>
/// Counts the values.
/// </summary>
/// <param name="input">Where to read from.</param>
/// <returns>A <see cref="Task"/> whose result is the number of values.</returns>
[Zomp.SyncMethodGenerator.CreateSyncVersion]
public async Task<int> CountAsync(Stream input)
{
    await input.FlushAsync();
    return 0;
}
""".Verify();

    /// <summary>Documentation of a synchronized method names the types that method uses.</summary>
    /// <returns>A task.</returns>
    [Fact]
    public Task ConvertTypesInDocumentationCrefs() => """
/// <summary>
/// Filters an <see cref="IAsyncEnumerable{T}"/> with an <see cref="IAsyncEnumerator{T}"/>.
/// </summary>
/// <typeparam name="T">The type of the elements.</typeparam>
/// <param name="enumerable">An <see cref="System.Collections.Generic.IAsyncEnumerable{T}"/> to filter.</param>
/// <param name="ct">A <see cref="CancellationToken"/> to observe.</param>
/// <returns>An <see cref="IAsyncEnumerable{T}"/> of the values which were kept.</returns>
[Zomp.SyncMethodGenerator.CreateSyncVersion]
public static async IAsyncEnumerable<T> WhereAsync<T>(IAsyncEnumerable<T> enumerable, [EnumeratorCancellation] CancellationToken ct = default)
{
    await foreach (var item in enumerable)
    {
        yield return item;
    }
}
""".Verify();

    /// <summary>Converts crefs in a project which produces no documentation file.</summary>
    /// <returns>A task.</returns>
    [Fact]
    public Task ConvertTypesInDocumentationCrefsWithoutDocumentationFile() => """
/// <summary>
/// Filters an <see cref="IAsyncEnumerable{T}"/>.
/// </summary>
/// <param name="enumerable">An <see cref="IAsyncEnumerable{T}"/> to filter.</param>
[Zomp.SyncMethodGenerator.CreateSyncVersion]
public static async IAsyncEnumerable<T> WhereAsync<T>(IAsyncEnumerable<T> enumerable)
{
    await foreach (var item in enumerable)
    {
        yield return item;
    }
}
""".Verify(documentationMode: DocumentationMode.None);

    /// <summary>Leaves an ordinary comment alone in a project which produces no documentation file.</summary>
    /// <returns>A task.</returns>
    [Fact]
    public Task KeepCrefTextInOrdinaryCommentWithoutDocumentationFile() => """
// Not documentation: <see cref="IAsyncEnumerable{T}"/>.
/// <summary>
/// Reads an <see cref="IAsyncEnumerable{T}"/>.
/// </summary>
[Zomp.SyncMethodGenerator.CreateSyncVersion]
public static async Task ReadAsync<T>(IAsyncEnumerable<T> enumerable)
{
    await foreach (var item in enumerable)
    {
    }
}
""".Verify(documentationMode: DocumentationMode.None);

    /// <summary>Keeps a cref to a type of the project's own which shares the name.</summary>
    /// <returns>A task.</returns>
    [Fact]
    public Task KeepCrefToOwnIAsyncEnumerableWithoutDocumentationFile() => """
/// <summary>A type which only shares its name with the asynchronous enumerable.</summary>
/// <typeparam name="T">The type of the value.</typeparam>
public interface IAsyncEnumerable<T>
{
}

/// <summary>
/// Takes an <see cref="IAsyncEnumerable{T}"/>.
/// </summary>
[Zomp.SyncMethodGenerator.CreateSyncVersion]
public static async Task TakeAsync<T>(IAsyncEnumerable<T> value)
{
    await Task.CompletedTask;
}
""".Verify(documentationMode: DocumentationMode.None);

    [Fact]
    public Task VerifyParamHandling() => $$"""
static byte[] HelperMethod(params int[] myParams) => null;
_ = HelperMethod(1, 2);
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task VerifyAsyncParamHandling() => $$"""
static async Task<byte[]> HelperMethod(params int[] myParams) => null;
_ = await HelperMethod(1, 2);
""".Verify(sourceType: SourceType.MethodBody);

    [Fact]
    public Task BasicEvent() => """
public event EventHandler? MyEvent;

[CreateSyncVersion]
private async Task MethodAsync()
{
    MyEvent?.Invoke(this, EventArgs.Empty);
}
""".Verify();

    [Fact]
    public Task FullyQualifiedAndNullable() => """
[CreateSyncVersion]
async Task<string> MethodAsync(System.Net.HttpStatusCode? bar)
{
    return string.Empty;
}
""".Verify();

    [Fact]
    public Task PreserveNullabilityInReturnType() => """
[CreateSyncVersion]
public Task<string?> MethodAsync() => Task.FromResult<string?>(null);
""".Verify();

    [Fact]
    public Task PreserveNullabilityInReturnTypeGenerics() => """
[CreateSyncVersion]
public async Task<Tuple<Tuple<string, StringBuilder?>?, object?>?> MethodAsync()
=> new(new(null, null), null);
""".Verify();

    [Fact]
    public Task PreserveNullabilityInReturnTypeTuple() => """
[CreateSyncVersion]
public Task<(bool, string?)> MethodAsync() => Task.FromResult<(bool, string?)>((true, null));
""".Verify();

    [Fact]
    public Task DropStandaloneConfigureAwait() => """
[CreateSyncVersion]
public static async Task MethodAsync(IAsyncEnumerator<byte> bufferIterator)
{
    bufferIterator.ConfigureAwait(false);
}
""".Verify();

    [Fact]
    public Task AwaitNullCoalescingWithCompletedTask() => """
[CreateSyncVersion]
public async Task FooFooAsync(Bark? bar)
{
    await (bar?.BarBarAsync() ?? Task.CompletedTask);
}

public partial class Bark
{
    [CreateSyncVersion]
    public async Task BarBarAsync()
    {
    }
}
""".Verify();

    [Fact]
    public Task AwaitNullCoalescingWithPendingTask() => """
private Task? pending;

[CreateSyncVersion]
public async Task FooFooAsync(Bark bar)
{
    await (pending ?? bar.BarBarAsync());
}

public partial class Bark
{
    [CreateSyncVersion]
    public async Task BarBarAsync()
    {
    }
}
""".Verify();

    [Fact]
    public Task DropReturnStatementWhenNonGenericTaskIsReturned() => """
[CreateSyncVersion]
public Task MethodAsync()
{
    return OtherAsync();
}

private Task<int> OtherAsync() => Task.FromResult(1);

private int Other() => 1;
""".Verify();
}
