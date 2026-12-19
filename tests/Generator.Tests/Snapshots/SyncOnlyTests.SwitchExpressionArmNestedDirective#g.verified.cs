//HintName: Test.Class.MethodAsync.g.cs
        var kind = 0;
        _ = kind switch
        {
            // Before the sync arm
#if EXTRA
            1 => "sync extra",
#endif
            _ => "other",
        };
        _ = kind switch
        {
#if !EXTRA
#endif
            _ => "other",
        };
