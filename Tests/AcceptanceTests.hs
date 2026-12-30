module Main (main) where

import Compiler
import qualified ALUIR as R
import qualified Interpreter as I
import qualified TypeChecker as T
import System.Exit (exitFailure)

type Test = (String, Bool)

source :: String -> String -> String -> String
source = \sig args body -> "f :: " ++ sig ++ "\nf" ++ args ++ " = " ++ body

u, s :: Integer -> R.Value
u = R.UIntValue 8
s = R.SIntValue 8

ok :: R.Value -> Bool -> Bool -> Bool -> Bool -> Either CompilerError R.ALUResult
ok = \v z c n o -> Right (R.ALUResult v (R.Flags z c n o))


opcodeTests :: [Test]
opcodeTests =
    let unsigned = source "UInt 8 -> UInt 8 -> UInt 8" " a b"
        cmp = source "UInt 8 -> UInt 8 -> Bool" " a b"
        signed = source "SInt 8 -> SInt 8 -> SInt 8" " a b"
        boolean = source "Bool -> Bool -> Bool" " a b"
        inputs = [("a",u 200),("b",u 100)]
        si = [("a",s (-7)),("b",s 3)]
        bi = [("a",R.BoolValue True),("b",R.BoolValue False)]
        val = \n c o -> ok (u n) (n == 0) c (n >= 128) o
        boo = \b -> ok (R.BoolValue b) (not b) False False False
        fixtures =
            [ (R.ADD,unsigned "a+b",inputs,val 44 True False)
            , (R.SUB,unsigned "a-b",inputs,val 100 True True)
            , (R.AND,unsigned "a .&. b",inputs,val 64 False False)
            , (R.OR,unsigned "a .|. b",inputs,val 236 False False)
            , (R.XOR,unsigned "xor a b",inputs,val 172 False False)
            , (R.NOT,unsigned "complement a",inputs,val 55 False False)
            , (R.EQ,cmp "a==b",inputs,boo False)
            , (R.NEQ,cmp "a/=b",inputs,boo True)
            , (R.LT,cmp "a<b",inputs,boo False)
            , (R.GT,cmp "a>b",inputs,boo True)
            , (R.LE,cmp "a<=b",inputs,boo False)
            , (R.GE,cmp "a>=b",inputs,boo True)
            , (R.SHL,unsigned "shiftL a 1",inputs,val 144 True False)
            , (R.SHR,unsigned "shiftR a 1",inputs,val 100 False False)
            , (R.MUL,unsigned "a*b",inputs,val 32 True True)
            , (R.DIV,signed "a/b",si,ok (s (-2)) False False True False)
            , (R.MOD,signed "mod a b",si,ok (s (-1)) False False True False)
            , (R.INC,unsigned "inc a",inputs,val 201 False False)
            , (R.DEC,unsigned "dec a",inputs,val 199 True False)
            , (R.NEG,unsigned "negate a",inputs,val 56 False False)
            , (R.ADC,unsigned "adc a b True",inputs,val 45 True False)
            , (R.SBC,unsigned "sbc a b False",inputs,val 99 True True)
            , (R.NAND,unsigned "nand a b",inputs,val 191 False False)
            , (R.NOR,unsigned "nor a b",inputs,val 19 False False)
            , (R.XNOR,unsigned "xnor a b",inputs,val 83 False False)
            , (R.SAR,signed "shiftRA a 2",si,ok (s (-2)) False False True False)
            , (R.ROL,unsigned "rotateL a 1",inputs,val 145 True False)
            , (R.ROR,unsigned "rotateR a 1",inputs,val 100 False False)
            , (R.BAND,boolean "a&&b",bi,boo False)
            , (R.BOR,boolean "a||b",bi,boo True)
            , (R.BNOT,boolean "not a",bi,boo False)
            , (R.MUX,unsigned "if False then a else b",inputs,val 100 False False)
            ]
    in concatMap (\(code,(op,src,env,expected)) ->
        [(show op ++ " result",runSource src env == expected),
         (show op ++ " encoding and IR",R.encodeOpcode op == code && R.decodeOpcode code == Right op &&
            case compileSource src of
                Right p -> map R.instructionOpcode (R.instructions p) == [op] && R.validateProgram p == Right p
                Left _ -> False)]) (zip [0..31] fixtures)

propertyTests :: [Test]
propertyTests =
    let check = \signed kind w x y ->
            let m = 2^w
                h = m `div` 2
                view = \n -> if n >= h then n-m else n
                ty = (if signed then "SInt " else "UInt ") ++ show w
                make = if signed then R.SIntValue w . view else R.UIntValue w
                raw = if kind == "+" then x+y else x-y
                exact = if kind == "+" then view x+view y else view x-view y
                r = raw `mod` m
                c = if kind == "+" then raw >= m else raw >= 0
                v = exact < negate h || exact >= h
                src = source (ty ++ " -> " ++ ty ++ " -> " ++ ty) " a b" ("a" ++ kind ++ "b")
            in runSource src [("a",make x),("b",make y)] == ok (make r) (r==0) c (r>=h) v
    in [(show signed ++ " exhaustive " ++ kind ++ " width " ++ show w,
         all (\(x,y) -> check signed kind w x y) [(x,y) | x <- [0..2^w-1],y <- [0..2^w-1]])
        | signed <- [False,True],kind <- ["+","-"],w <- [1..4 :: Int]]

scenarioTests :: [Test]
scenarioTests =
    let unary = source "UInt 8 -> UInt 8" " a"
        env = [("a",u 255)]
        stage = \expected result -> case result of Left e -> errorStage e == expected; Right _ -> False
        shared = unary "let x = inc a in x+x"
    in [ ("reuse exact dependencies", case compileSource shared of
              Right p -> R.instructions p == [R.UnaryInstruction 0 R.INC (R.Input "a"),R.BinaryInstruction 1 R.ADD (R.Temporary 0) (R.Temporary 0)] && R.resultOperand p == R.Temporary 1
              Left _ -> False)
       , ("reuse result and fresh flags",runSource shared env == ok (u 0) True False False False)
       , ("shadowing and scope restoration",runSource (unary "(let a = inc a in a)+a") env == ok (u 255) False False True False)
       , ("legacy chained subtraction",runSource (source "UInt 8 -> UInt 8 -> UInt 8" " a b" "(a+b)-5") [("a",u 200),("b",u 100)] == ok (u 39) False True False False)
       , ("signed division overflow",runSource (source "SInt 8 -> SInt 8" " a" "a/(-1)") [("a",s (-128))] == ok (s (-128)) False False True True)
       , ("signed minimum literal",runSource (source "SInt 8 -> SInt 8" " a" "a+(-128)") [("a",s 0)] == ok (s (-128)) False False True False)
       , ("oversized shift",runSource (unary "shiftL a 9") env == ok (u 0) True False False False)
       , ("full-width shift carry",runSource (unary "shiftL a 8") env == ok (u 0) True True False False)
       , ("full rotation clears carry",runSource (unary "rotateL a 8") env == ok (u 255) False False True False)
       , ("comment handling",runSource (unary "inc a -- comment") env == ok (u 0) True True False False)
       , ("lexical failure",stage LexicalAnalysis (compileSource (unary "a@1")))
       , ("syntax failure",stage SyntaxAnalysis (compileSource (unary "a+")))
       , ("undefined variable",compileSource (unary "a+x") == Left (SemanticError (T.UndefinedVariable "x")))
       , ("invalid width",stage SemanticAnalysis (compileSource (source "UInt 0 -> UInt 0" " a" "inc a")))
       , ("literal range",stage SemanticAnalysis (compileSource (unary "a+256")))
       , ("mixed widths",stage SemanticAnalysis (compileSource (source "UInt 8 -> UInt 4 -> UInt 8" " a b" "a+b")))
       , ("no operation",compileSource (unary "a") == Left (SemanticError T.NoALUOperation))
       , ("nonfinal result",compileSource (unary "let x = inc a in a") == Left (SemanticError T.ResultNotFinalOperation))
       , ("eager MUX",runSource (unary "if True then a else a/0") env == Left (ExecutionError I.DivisionByZero))
       , ("eager unused let",runSource (unary "let x = a/0 in inc a") env == Left (ExecutionError I.DivisionByZero))
       , ("zero remainder",runSource (unary "mod a 0") env == Left (ExecutionError I.DivisionByZero))
       , ("missing input",runSource (unary "inc a") [] == Left (ExecutionError (I.MissingInput "a")))
       , ("duplicate input",runSource (unary "inc a") (env++env) == Left (ExecutionError (I.DuplicateInputBinding "a")))
       , ("unexpected input",runSource (unary "inc a") (("b",u 1):env) == Left (ExecutionError (I.UnexpectedInput "b")))
       , ("invalid input value",stage ALUExecution (runSource (unary "inc a") [("a",u 256)]))
       , ("wrong input type",stage ALUExecution (runSource (unary "inc a") [("a",s 1)]))
       ]

main :: IO ()
main = do
    adder <- readFile "examples/adder.hsynth"
    comparator <- readFile "examples/comparator.hsynth"
    let inputs = [("a", R.UIntValue 8 200), ("b", R.UIntValue 8 100)]
        fileTests =
            [ ("adder example file", runSource adder inputs ==
                  Right (R.ALUResult (R.UIntValue 8 44) (R.Flags False True False False)))
            , ("comparator example file", runSource comparator inputs ==
                  Right (R.ALUResult (R.BoolValue False) (R.Flags True False False False)))
            ]
        tests = opcodeTests ++ propertyTests ++ scenarioTests ++ fileTests
    outcomes <- mapM (\(name,passed) -> do
        putStrLn ((if passed then "PASS: " else "FAIL: ") ++ name)
        return passed) tests
    let passed = length (filter id outcomes)
    putStrLn (show passed ++ "/" ++ show (length tests) ++ " acceptance assertions passed.")
    if and outcomes then return () else exitFailure
