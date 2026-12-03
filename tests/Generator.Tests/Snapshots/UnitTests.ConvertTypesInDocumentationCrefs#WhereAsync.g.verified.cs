//HintName: Test.Class.WhereAsync.g.cs
/// <summary>
/// Filters an <see cref="IEnumerable{T}"/> with an <see cref="IEnumerator{T}"/>.
/// </summary>
/// <typeparam name="T">The type of the elements.</typeparam>
/// <param name="enumerable">An <see cref="System.Collections.Generic.IEnumerable{T}"/> to filter.</param>
/// <returns>An <see cref="IEnumerable{T}"/> of the values which were kept.</returns>
public static global::System.Collections.Generic.IEnumerable<T> Where<T>(global::System.Collections.Generic.IEnumerable<T> enumerable)
{
    foreach (var item in enumerable)
    {
        yield return item;
    }
}
