//HintName: Test.Class.MethodAsync.g.cs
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
