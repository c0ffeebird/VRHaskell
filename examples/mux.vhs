mux :: Bool -> SInt 8 -> SInt 8 -> SInt 8
mux cond x y = let z = x == 0 in if z then x + 10 else y
