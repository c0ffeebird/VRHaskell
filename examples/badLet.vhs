badLetType :: SInt 8 -> SInt 8
badLetType x = let flag = x == 0 in flag + x
