//HintName: Test.Class.CloseAsync.g.cs
public void Close(global::Test.Resource resource, byte[] bytes)
{
    resource.Write(bytes);
    resource.Dispose();
}
