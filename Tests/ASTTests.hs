module Main where

import AST
import System.Exit (exitFailure)

assert :: String -> Bool -> IO ()
assert = \name condition ->
    if condition
        then putStrLn ("PASS: " ++ name)
        else do
            putStrLn ("FAIL: " ++ name)
            exitFailure

main :: IO ()
main = do
    let a = Var "a"
        b = Var "b"
        c = Var "c"
        u8 = UIntType 8
        s8 = SIntType 8
        signature = FunctionType u8 (FunctionType u8 u8)
        addition = Program (Function "add"
            [Parameter "a", Parameter "b"] signature (Add a b))
        operations =
            [ Add a b, Sub a b, Mul a b, Div a b, Mod a b
            , Inc a, Dec a, Neg a, Adc a b c, Sbc a b c
            , And a b, Or a b, Xor a b, Not a
            , Nand a b, Nor a b, Xnor a b
            , Equal a b, NotEqual a b, Less a b, Greater a b
            , LessEqual a b, GreaterEqual a b
            , ShiftLeft a b, ShiftRight a b, ShiftRightArithmetic a b
            , RotateLeft a b, RotateRight a b
            , BoolAnd a b, BoolOr a b, BoolNot a, If c a b
            ]
        distinct = \xs -> case xs of
            [] -> True
            x:rest -> x `notElem` rest && distinct rest
    assert "addition program structure" (case addition of
        Program (Function name params ty body) ->
            name == "add" && params == [Parameter "a", Parameter "b"]
            && ty == signature && body == Add a b)
    assert "right-associated signature" (case signature of
        FunctionType x (FunctionType y z) -> x == u8 && y == u8 && z == u8
        _ -> False)
    assert "signed and unsigned types differ" (s8 /= u8)
    assert "32 distinct operation nodes" (length operations == 32 && distinct operations)
    assert "nested expressions" (Sub (Add a b) (IntLiteral 5) /= Add a (Sub b (IntLiteral 5)))
    assert "conditional structure" (case If (Greater a b) a b of
        If condition yes no -> condition == Greater a b && yes == a && no == b
        _ -> False)
    assert "local binding structure" (case Let "x" (Mul a b) (Inc (Var "x")) of
        Let name bound body -> name == "x" && bound == Mul a b && body == Inc (Var "x")
        _ -> False)
    assert "signed literal representation" (IntLiteral (-128) /= IntLiteral 128)
    assert "Boolean literals" (BoolLiteral True /= BoolLiteral False)
    assert "AST represents invalid widths for later checking" (UIntType 0 /= UIntType 8)
    putStrLn "All 10 AST tests passed."
