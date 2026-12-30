module Main where

import qualified AST as A
import qualified Lexer as L
import Parser
import ParserCore (ParseError(..), parseAll)
import System.Exit (exitFailure)

assert :: String -> Bool -> IO ()
assert = \name ok -> if ok
    then putStrLn ("PASS: " ++ name)
    else do
        putStrLn ("FAIL: " ++ name)
        exitFailure

checkExpr :: (String, A.Expr) -> IO ()
checkExpr = \(source, expected) ->
    assert source (parseExpression source == Right expected)

rejectExpr :: String -> IO ()
rejectExpr = \source -> assert ("reject " ++ source) $
    case parseExpression source of
        Left (SyntaxError _) -> True
        _ -> False

rejectProgram :: String -> IO ()
rejectProgram = \source -> assert ("reject program: " ++ source) $
    case parseProgram source of
        Left (SyntaxError _) -> True
        _ -> False

main :: IO ()
main = do
    let a = A.Var "a"
        b = A.Var "b"
        c = A.Var "c"
        n = A.IntLiteral
        t = A.BoolLiteral True
        u = A.UIntType 8
        s = A.SIntType 8
        signature = A.FunctionType u (A.FunctionType u u)

    mapM_ checkExpr
        [ ("a+b", A.Add a b), ("a-b", A.Sub a b)
        , ("a*b", A.Mul a b), ("a/b", A.Div a b)
        , ("mod a b", A.Mod a b), ("inc a", A.Inc a)
        , ("dec a", A.Dec a), ("negate a", A.Neg a)
        , ("adc a b True", A.Adc a b t), ("sbc a b c", A.Sbc a b c)
        , ("a .&. b", A.And a b), ("a .|. b", A.Or a b)
        , ("xor a b", A.Xor a b), ("complement a", A.Not a)
        , ("nand a b", A.Nand a b), ("nor a b", A.Nor a b)
        , ("xnor a b", A.Xnor a b)
        , ("a==b", A.Equal a b), ("a/=b", A.NotEqual a b)
        , ("a<b", A.Less a b), ("a>b", A.Greater a b)
        , ("a<=b", A.LessEqual a b), ("a>=b", A.GreaterEqual a b)
        , ("shiftL a b", A.ShiftLeft a b), ("shiftR a b", A.ShiftRight a b)
        , ("shiftRA a b", A.ShiftRightArithmetic a b)
        , ("rotateL a b", A.RotateLeft a b), ("rotateR a b", A.RotateRight a b)
        , ("a && b", A.BoolAnd a b), ("a || b", A.BoolOr a b)
        , ("not a", A.BoolNot a), ("if c then a else b", A.If c a b)
        ]

    mapM_ checkExpr
        [ ("a+b*c", A.Add a (A.Mul b c))
        , ("(a+b)*c", A.Mul (A.Add a b) c)
        , ("a-b-c", A.Sub (A.Sub a b) c)
        , ("a/b*c", A.Mul (A.Div a b) c)
        , ("a+b .&. c", A.And (A.Add a b) c)
        , ("a .|. b .&. c", A.Or a (A.And b c))
        , ("a+b>c", A.Greater (A.Add a b) c)
        , ("a>b && b>c || False", A.BoolOr (A.BoolAnd (A.Greater a b) (A.Greater b c)) (A.BoolLiteral False))
        , ("-128", n (-128)), ("a-128", A.Sub a (n 128))
        , ("a - (-1)", A.Sub a (n (-1)))
        , ("True", t), ("False", A.BoolLiteral False)
        , ("rotateL (a+b) 2", A.RotateLeft (A.Add a b) (n 2))
        , ("adc (a+b) c (a>b)", A.Adc (A.Add a b) c (A.Greater a b))
        , ("let x = a*b in x+1", A.Let "x" (A.Mul a b) (A.Add (A.Var "x") (n 1)))
        , ("let x = a in let y = b in x+y", A.Let "x" a (A.Let "y" b (A.Add (A.Var "x") (A.Var "y"))))
        , ("if c then if a>b then a else b else 0", A.If c (A.If (A.Greater a b) a b) (n 0))
        , ("a + (if c then a else b)", A.Add a (A.If c a b))
        , ("a + b -- comment\n", A.Add a b)
        ]
    assert "unsigned program" (parseProgram "f :: UInt 8 -> UInt 8 -> UInt 8\nf a b = a+b" == Right (A.Program (A.Function "f" [A.Parameter "a", A.Parameter "b"] signature (A.Add a b))))
    assert "signed program" (parseProgram "f :: SInt 8 -> SInt 8\nf a = a + (-128)" == Right (A.Program (A.Function "f" [A.Parameter "a"] (A.FunctionType s s) (A.Add a (n (-128))))))
    assert "Boolean signature" (parseProgram "f :: Bool -> Bool\nf a = not a" == Right (A.Program (A.Function "f" [A.Parameter "a"] (A.FunctionType A.BoolType A.BoolType) (A.BoolNot a))))
    assert "constant-only program" (parseProgram "f :: UInt 8\nf = 1+2" == Right (A.Program (A.Function "f" [] u (A.Add (n 1) (n 2)))))
    assert "zero width deferred" (parseProgram "f :: UInt 0\nf = 1+2" == Right (A.Program (A.Function "f" [] (A.UIntType 0) (A.Add (n 1) (n 2)))))
    assert "token program interface" (case L.tokenize "f :: UInt 8\nf = 1+2" of Right ts -> parseTokens ts == Right (A.Program (A.Function "f" [] u (A.Add (n 1) (n 2)))); Left _ -> False)
    assert "token expression interface" (case L.tokenize "a+b" of Right ts -> parseExpressionTokens ts == Right (A.Add a b); Left _ -> False)
    assert "type parser interface" (case L.tokenize "UInt 8 -> SInt 8 -> Bool" of Right ts -> parseAll typeParser ts == Right (A.FunctionType u (A.FunctionType s A.BoolType)); Left _ -> False)
    mapM_ rejectExpr ["", "a+", "a*b/", "a>b>c", "(a+b", "a+b)", "adc a b", "xor a", "inc", "if a then b", "let x = a x", "a b", "-a", "rotateL a 1 2", "if a then b else", "let x = a in"]
    mapM_ rejectProgram ["f :: UInt 8\ng = 1+2", "f :: UInt 8 ->\nf = 1+2", "f :: UInt -1\nf = 1+2", "f :: UInt " ++ show (toInteger (maxBound :: Int) + 1) ++ "\nf = 1+2", "f :: UInt 8\nf ="]
    assert "lexical error preserved" (parseExpression "a @ b" == Left (LexicalError (L.LexError (L.SourcePos 1 3) "invalid character '@'")))
    assert "missing operand at EOF" (case parseExpression "a+" of Left (SyntaxError (ParseError (L.SourcePos 0 0) _)) -> True; _ -> False)
    assert "syntax does not check types" (parseExpression "True+10" == Right (A.Add t (n 10)))
    putStrLn "All 84 parser tests passed."
