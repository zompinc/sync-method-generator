//HintName: Test.Class.MethodAsync.g.cs
outer: for (var i = 0; i < 2; i++)
{
    while (true)
    {
        global::System.Threading.Thread.Sleep(120000);
        foreach (var item in new[] { i })
        {
            break outer;
        }
    }
}
