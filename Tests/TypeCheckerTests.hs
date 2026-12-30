module Main where

import AST
import TypeChecker
import qualified Parser as P
import System.Exit (exitFailure)

assert :: String -> Bool -> IO ()
assert = \name ok -> if ok
    then putStrLn ("PASS: " ++ name)
    else do
        putStrLn ("FAIL: " ++ name)
        exitFailure

checkSource :: String -> Either TypeError () -> IO ()
checkSource = \source expected -> case P.parseProgram source of
    Left err -> do
        putStrLn (P.formatFrontendError err)
        exitFailure
    Right (Program function) -> assert source (checkFunction function == expected)

main :: IO ()
main = do
    let u = UIntType 8
        s = SIntType 8
        env = [("a",u),("b",u),("x",s),("y",s),("c",BoolType),("d",BoolType),("k",UIntType 4)]
        a = Var "a"
        b = Var "b"
        x = Var "x"
        y = Var "y"
        c = Var "c"
        d = Var "d"
        k = Var "k"
        infer = inferExpression env
    mapM_ (\(name,expr,ty) -> assert name (infer (Just ty) expr == Right ty))
        [ ("ADD",Add a b,u),("SUB",Sub a b,u),("MUL",Mul a b,u)
        , ("DIV",Div a b,u),("MOD",Mod a b,u),("INC",Inc a,u)
        , ("DEC",Dec a,u),("NEG",Neg a,u),("ADC",Adc a b c,u),("SBC",Sbc a b c,u)
        , ("AND",And a b,u),("OR",Or a b,u),("XOR",Xor a b,u),("NOT",Not a,u)
        , ("NAND",Nand a b,u),("NOR",Nor a b,u),("XNOR",Xnor a b,u)
        , ("EQ",Equal a b,BoolType),("NEQ",NotEqual a b,BoolType)
        , ("LT",Less a b,BoolType),("GT",Greater a b,BoolType)
        , ("LE",LessEqual a b,BoolType),("GE",GreaterEqual a b,BoolType)
        , ("SHL",ShiftLeft a k,u),("SHR",ShiftRight a k,u)
        , ("SAR",ShiftRightArithmetic x k,s),("ROL",RotateLeft a k,u),("ROR",RotateRight a k,u)
        , ("BAND",BoolAnd c d,BoolType),("BOR",BoolOr c d,BoolType)
        , ("BNOT",BoolNot c,BoolType),("MUX",If c a b,u)
        ]
    mapM_ (\(name,expr,expected,result) -> assert name (infer expected expr == result))
        [ ("signed addition",Add x y,Nothing,Right s)
        , ("signed comparison",Less x y,Nothing,Right BoolType)
        , ("literal on left",Add (IntLiteral 1) a,Nothing,Right u)
        , ("literal on right",Add a (IntLiteral 255),Nothing,Right u)
        , ("constant arithmetic",Add (IntLiteral 1) (IntLiteral 2),Just u,Right u)
        , ("ambiguous comparison",Less (IntLiteral 1) (IntLiteral 2),Nothing,Left AmbiguousWidth)
        , ("signed minimum",IntLiteral (-128),Just s,Right s)
        , ("signed maximum",IntLiteral 127,Just s,Right s)
        , ("signed underflow literal",IntLiteral (-129),Just s,Left (LiteralOutOfRange (-129) s))
        , ("signed overflow literal",IntLiteral 128,Just s,Left (LiteralOutOfRange 128 s))
        , ("unsigned negative",IntLiteral (-1),Just u,Left (LiteralOutOfRange (-1) u))
        , ("unsigned overflow literal",IntLiteral 256,Just u,Left (LiteralOutOfRange 256 u))
        , ("width mismatch",Add a k,Nothing,Left (TypeMismatch u (UIntType 4)))
        , ("signedness mismatch",Add a x,Nothing,Left (TypeMismatch u s))
        , ("Boolean arithmetic",Add c d,Nothing,Left (ExpectedInteger BoolType))
        , ("Boolean comparison rejected",Equal c d,Nothing,Left (ExpectedInteger BoolType))
        , ("wrong carry type",Adc a b a,Nothing,Left (TypeMismatch BoolType u))
        , ("integer carry literal",Sbc a b (IntLiteral 1),Nothing,Left (ExpectedInteger BoolType))
        , ("signed shift literal defaults unsigned",ShiftRightArithmetic x (IntLiteral 200),Nothing,Right s)
        , ("negative shift",ShiftLeft a (IntLiteral (-1)),Nothing,Left (LiteralOutOfRange (-1) u))
        , ("signed shift amount",ShiftLeft a x,Nothing,Left (ExpectedUnsigned s))
        , ("Boolean shift amount",RotateLeft a c,Nothing,Left (ExpectedUnsigned BoolType))
        , ("SAR unsigned rejected",ShiftRightArithmetic a k,Nothing,Left (ExpectedSigned u))
        , ("Boolean operand mismatch",BoolAnd c a,Nothing,Left (TypeMismatch BoolType u))
        , ("Boolean MUX",If c d (BoolLiteral False),Nothing,Right BoolType)
        , ("MUX branch inference",If c (IntLiteral 5) a,Nothing,Right u)
        , ("MUX branch mismatch",If c a x,Nothing,Left (TypeMismatch u s))
        , ("MUX condition mismatch",If a a b,Nothing,Left (TypeMismatch BoolType u))
        , ("let reuse",Let "z" (Mul a b) (Add (Var "z") a),Nothing,Right u)
        , ("let shadowing",Let "a" x (Add a y),Nothing,Right s)
        , ("let initializer sees outer binding",Let "a" (Add a b) (Inc a),Nothing,Right u)
        , ("let self reference",Let "z" (Inc (Var "z")) (Var "z"),Nothing,Left (UndefinedVariable "z"))
        , ("let ambiguous initializer",Let "z" (IntLiteral 1) (Add (Var "z") a),Just u,Left AmbiguousWidth)
        , ("undefined variable",Var "z",Nothing,Left (UndefinedVariable "z"))
        , ("division zero remains runtime concern",Div a (IntLiteral 0),Nothing,Right u)
        , ("return type mismatch",Less a b,Just u,Left (TypeMismatch u BoolType))
        ]
    mapM_ (\(source,result) -> checkSource source result)
        [ ("f :: UInt 8 -> UInt 8 -> UInt 8\nf a b = a+b",Right ())
        , ("f :: SInt 8 -> SInt 8\nf a = a + (-128)",Right ())
        , ("f :: Bool -> Bool\nf a = not a",Right ())
        , ("f :: UInt 8\nf = 1+2",Right ())
        , ("f :: UInt 8 -> UInt 8\nf a = let x = inc a in x",Right ())
        , ("f :: UInt 8 -> UInt 8\nf a = let x = inc a in let y = x in y",Right ())
        , ("f :: UInt 8 -> UInt 8\nf a = let x = inc a in a",Left ResultNotFinalOperation)
        , ("f :: UInt 8 -> UInt 8\nf a = let x = inc a in let y = dec a in x",Left ResultNotFinalOperation)
        , ("f :: UInt 8 -> UInt 8\nf a = a",Left NoALUOperation)
        , ("f :: UInt 0 -> UInt 8\nf a = inc a",Left (InvalidWidth 0))
        , ("f :: UInt 8 -> SInt 0\nf a = inc a",Left (InvalidWidth 0))
        , ("f :: UInt 8 -> UInt 8\nf a b = a+b",Left (ParameterCountMismatch 1 2))
        , ("f :: UInt 8 -> UInt 8 -> UInt 8\nf a a = a+a",Left (DuplicateParameter "a"))
        ]
    assert "higher-order argument rejected"
        (checkFunction (Function "f" [Parameter "g"] (FunctionType (FunctionType u u) u) (Inc (IntLiteral 1)))
            == Left (InvalidParameterType (FunctionType u u)))
    assert "signed 1-bit boundaries" (fitsLiteral (SIntType 1) (-1) && fitsLiteral (SIntType 1) 0 && not (fitsLiteral (SIntType 1) 1))
    assert "unsigned 1-bit boundaries" (fitsLiteral (UIntType 1) 0 && fitsLiteral (UIntType 1) 1 && not (fitsLiteral (UIntType 1) 2))
    assert "large widths do not require exponentiation" (fitsLiteral (UIntType maxBound) 1 && fitsLiteral (SIntType maxBound) (-1))
    let program = Program (Function "f" [Parameter "a"] (FunctionType u u) (Inc a))
    assert "validated AST preserved" (typeCheckProgram program == Right program)
    putStrLn "All 86 TypeChecker tests passed."
