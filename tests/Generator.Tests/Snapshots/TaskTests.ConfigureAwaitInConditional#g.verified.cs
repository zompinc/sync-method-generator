//HintName: Test.Class.MethodAsync.g.cs
var room = 1;
var buffer = new byte[1];
var single = room > 0 ? global::System.IO.Stream.Null.Read(buffer, 0, room) : 0;
var broken = room > 0
    ? global::System.IO.Stream.Null.Read(buffer, 0, room)
    : 0;
