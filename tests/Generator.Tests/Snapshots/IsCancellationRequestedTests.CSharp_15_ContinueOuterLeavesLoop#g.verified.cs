//HintName: Test.Class.MethodAsync.g.cs
outer: foreach (var item in new[] { 1, -1 })
{
    while (true)
    {
        global::System.Threading.Thread.Sleep(120000);
        if (item < 0)
        {
            continue outer;
        }
    }
}
