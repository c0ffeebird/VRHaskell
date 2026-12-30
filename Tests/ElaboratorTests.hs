module Main (main) where

import Prelude hiding (EQ, LT, GT)
import qualified AST as A
import qualified TypeChecker as TC
import qualified Parser as P
import ALUIR
import Elaborator
import System.Exit (exitFailure)

assert :: (String, Bool) -> IO ()
assert = \(name, ok) -> if ok then putStrLn ("PASS: " ++ name) else do
    putStrLn ("FAIL: " ++ name)
    exitFailure

sourceMatches :: String -> ALUProgram -> Bool
sourceMatches = \source expected -> case P.parseProgram source of
    Left _ -> False
    Right ast -> elaborateProgram ast == Right expected
        && validateProgram expected == Right expected

sourceRejects :: String -> TC.TypeError -> Bool
sourceRejects = \source expected -> case P.parseProgram source of
    Left _ -> False
    Right ast -> elaborateProgram ast == Left (SemanticError expected)

main :: IO ()
main = do
    let u = IRUInt 8
        s = IRSInt 8
        b = IRBool
        a = Input "a"
        x = Input "b"
        c = Input "c"
        t = Temporary
        k = Constant 8
        sk = SignedConstant 8
        bool = BooleanConstant
        ports = [InputPort "a" u, InputPort "b" u]
        signedPorts = [InputPort "a" s, InputPort "b" s]
        boolPorts = [InputPort "a" b, InputPort "b" b]
        make = \ps out ins dest -> ALUProgram "f" ps out ins dest
        src = \sig args body -> "f :: " ++ sig ++ "\nf " ++ args ++ "= " ++ body
        unsigned = \body -> src "UInt 8 -> UInt 8 -> UInt 8" "a b " body
        signed = \body -> src "SInt 8 -> SInt 8 -> SInt 8" "a b " body
        cmp = \body -> src "UInt 8 -> UInt 8 -> Bool" "a b " body
        booleans = \body -> src "Bool -> Bool -> Bool" "a b " body
        check = \source ps out ins dest -> sourceMatches source (make ps out ins dest)
        cases =
            [ ("ADD", unsigned "a+b", ports,u,BinaryInstruction 0 ADD a x)
            , ("SUB", unsigned "a-b", ports,u,BinaryInstruction 0 SUB a x)
            , ("MUL", signed "a*b", signedPorts,s,BinaryInstruction 0 MUL a x)
            , ("DIV", signed "a/b", signedPorts,s,BinaryInstruction 0 DIV a x)
            , ("MOD", signed "mod a b", signedPorts,s,BinaryInstruction 0 MOD a x)
            , ("INC", signed "inc a", signedPorts,s,UnaryInstruction 0 INC a)
            , ("DEC", unsigned "dec a", ports,u,UnaryInstruction 0 DEC a)
            , ("NEG", signed "negate a", signedPorts,s,UnaryInstruction 0 NEG a)
            , ("ADC", src "UInt 8 -> UInt 8 -> Bool -> UInt 8" "a b c " "adc a b c", ports++[InputPort "c" b],u,TernaryInstruction 0 ADC a x c)
            , ("SBC", signed "sbc a b False", signedPorts,s,TernaryInstruction 0 SBC a x (bool False))
            , ("AND", unsigned "a .&. b", ports,u,BinaryInstruction 0 AND a x)
            , ("OR", unsigned "a .|. b", ports,u,BinaryInstruction 0 OR a x)
            , ("XOR", unsigned "xor a b", ports,u,BinaryInstruction 0 XOR a x)
            , ("NOT", signed "complement a", signedPorts,s,UnaryInstruction 0 NOT a)
            , ("NAND", unsigned "nand a b", ports,u,BinaryInstruction 0 NAND a x)
            , ("NOR", signed "nor a b", signedPorts,s,BinaryInstruction 0 NOR a x)
            , ("XNOR", unsigned "xnor a b", ports,u,BinaryInstruction 0 XNOR a x)
            , ("EQ", cmp "a==b", ports,b,BinaryInstruction 0 EQ a x)
            , ("NEQ", cmp "a/=b", ports,b,BinaryInstruction 0 NEQ a x)
            , ("LT", cmp "a<b", ports,b,BinaryInstruction 0 LT a x)
            , ("GT", cmp "a>b", ports,b,BinaryInstruction 0 GT a x)
            , ("LE", cmp "a<=b", ports,b,BinaryInstruction 0 LE a x)
            , ("GE", cmp "a>=b", ports,b,BinaryInstruction 0 GE a x)
            , ("SHL", unsigned "shiftL a b", ports,u,BinaryInstruction 0 SHL a x)
            , ("SHR", unsigned "shiftR a b", ports,u,BinaryInstruction 0 SHR a x)
            , ("SAR", signed "shiftRA a 2", signedPorts,s,BinaryInstruction 0 SAR a (k 2))
            , ("ROL", unsigned "rotateL a b", ports,u,BinaryInstruction 0 ROL a x)
            , ("ROR", unsigned "rotateR a b", ports,u,BinaryInstruction 0 ROR a x)
            , ("BAND", booleans "a&&b", boolPorts,b,BinaryInstruction 0 BAND a x)
            , ("BOR", booleans "a||b", boolPorts,b,BinaryInstruction 0 BOR a x)
            , ("BNOT", booleans "not a", boolPorts,b,UnaryInstruction 0 BNOT a)
            , ("MUX", unsigned "if True then a else b", ports,u,TernaryInstruction 0 MUX (bool True) a x)
            ]
        operationTests = map (\(name,source,ps,out,ins) ->
            (name, check source ps out [ins] (t 0))) cases
        extras =
            [ ("nested arithmetic", check (unsigned "(a*b)+5") ports u
                [BinaryInstruction 0 MUL a x, BinaryInstruction 1 ADD (t 0) (k 5)] (t 1))
            , ("left to right children", check (unsigned "(inc a)+(dec b)") ports u
                [UnaryInstruction 0 INC a, UnaryInstruction 1 DEC x, BinaryInstruction 2 ADD (t 0) (t 1)] (t 2))
            , ("signed constant minimum", check (signed "a+(-128)") signedPorts s [BinaryInstruction 0 ADD a (sk (-128))] (t 0))
            , ("literal left of signed comparison", check (src "SInt 8 -> Bool" "a " "-1<a") [InputPort "a" s] b [BinaryInstruction 0 LT (sk (-1)) a] (t 0))
            , ("constant-only arithmetic", check (src "UInt 8" "" "2+3") [] u [BinaryInstruction 0 ADD (k 2) (k 3)] (t 0))
            , ("constant-only Boolean", check (src "Bool" "" "not False") [] b [UnaryInstruction 0 BNOT (bool False)] (t 0))
            , ("different shift widths", check (src "UInt 8 -> UInt 4 -> UInt 8" "a b " "shiftL a b") [InputPort "a" u,InputPort "b" (IRUInt 4)] u [BinaryInstruction 0 SHL a x] (t 0))
            , ("contextual signed shift amount", check (signed "rotateR a (1+2)") signedPorts s [BinaryInstruction 0 ADD (k 1) (k 2), BinaryInstruction 1 ROR a (t 0)] (t 1))
            , ("comparison composition", check (cmp "a>b && b<a") ports b [BinaryInstruction 0 GT a x, BinaryInstruction 1 LT x a, BinaryInstruction 2 BAND (t 0) (t 1)] (t 2))
            , ("eager conditional order", check (unsigned "if a>b then inc a else dec b") ports u [BinaryInstruction 0 GT a x, UnaryInstruction 1 INC a, UnaryInstruction 2 DEC x, TernaryInstruction 3 MUX (t 0) (t 1) (t 2)] (t 3))
            , ("Boolean MUX", check (booleans "if a then b else False") boolPorts b [TernaryInstruction 0 MUX a x (bool False)] (t 0))
            , ("ternary child order", check (unsigned "adc (inc a) (dec b) (a>b)") ports u [UnaryInstruction 0 INC a, UnaryInstruction 1 DEC x, BinaryInstruction 2 GT a x, TernaryInstruction 3 ADC (t 0) (t 1) (t 2)] (t 3))
            , ("local temporary reuse", check (unsigned "let x = a*b in x+x") ports u [BinaryInstruction 0 MUL a x, BinaryInstruction 1 ADD (t 0) (t 0)] (t 1))
            , ("local input alias", check (unsigned "let x = a in x+b") ports u [BinaryInstruction 0 ADD a x] (t 0))
            , ("local final alias", check (unsigned "let x = inc a in x") ports u [UnaryInstruction 0 INC a] (t 0))
            , ("shadowing", check (unsigned "let a = inc a in a+b") ports u [UnaryInstruction 0 INC a, BinaryInstruction 1 ADD (t 0) x] (t 1))
            , ("scope restored between siblings", check (unsigned "(let a = inc a in a)+a") ports u [UnaryInstruction 0 INC a, BinaryInstruction 1 ADD (t 0) a] (t 1))
            , ("unused eager binding", check (unsigned "let x = inc a in dec b") ports u [UnaryInstruction 0 INC a, UnaryInstruction 1 DEC x] (t 1))
            , ("nested let and MUX", check (unsigned "let x = a*b in if x>100 then x else inc x") ports u [BinaryInstruction 0 MUL a x, BinaryInstruction 1 GT (t 0) (k 100), UnaryInstruction 2 INC (t 0), TernaryInstruction 3 MUX (t 1) (t 0) (t 2)] (t 3))
            , ("undefined variable", sourceRejects (unsigned "a+y") (TC.UndefinedVariable "y"))
            , ("literal overflow", sourceRejects (unsigned "a+256") (TC.LiteralOutOfRange 256 (A.UIntType 8)))
            , ("ambiguous local initializer", sourceRejects (unsigned "let x = 5 in x+a") TC.AmbiguousWidth)
            , ("no operation", sourceRejects (unsigned "a") TC.NoALUOperation)
            , ("nonfinal result", sourceRejects (unsigned "let x = inc a in a") TC.ResultNotFinalOperation)
            , ("earlier temporary result", sourceRejects (unsigned "let x = inc a in let y = dec b in x") TC.ResultNotFinalOperation)
            , ("type conversion signed", convertType (A.SIntType 8) == Right s)
            , ("type conversion Boolean", convertType A.BoolType == Right b)
            , ("type conversion invalid width", convertType (A.UIntType 0) == Left (IRValidationError (InvalidWidth 0)))
            , ("type conversion function", convertType (A.FunctionType A.BoolType A.BoolType) == Left (UnsupportedType (A.FunctionType A.BoolType A.BoolType)))
            , ("direct missing operand binding", elaborateExpression [("a",A.UIntType 8)] [] Nothing (A.Var "a") initialState == Left (UnknownVariableOperand "a"))
            , ("direct literal", elaborateExpression [] [] (Just (A.SIntType 8)) (A.IntLiteral (-1)) initialState == Right (sk (-1),initialState))
            , ("reverse accumulator", elaborateExpression [("a",A.UIntType 8)] [("a",a)] Nothing (A.Inc (A.Dec (A.Var "a"))) initialState == Right (t 1,ElaborationState 2 [UnaryInstruction 1 INC (t 0),UnaryInstruction 0 DEC a]))
            ]
        tests = operationTests ++ extras
    mapM_ assert tests
    putStrLn ("All " ++ show (length tests) ++ " Elaborator tests passed.")
