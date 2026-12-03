//HintName: Test.Class.WhereAsync.g.cs
/// <summary>
/// Filters an <see cref="IEnumerable{T}"/>.
/// </summary>
/// <param name="enumerable">An <see cref="IEnumerable{T}"/> to filter.</param>
public static global::System.Collections.Generic.IEnumerable<T> Where<T>(global::System.Collections.Generic.IEnumerable<T> enumerable)
{
    foreach (var item in enumerable)
    {
        yield return item;
    }
}
