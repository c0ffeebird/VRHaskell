module Main (main) where

import Prelude hiding (EQ, LT, GT)
import ALUIR
import Interpreter
import ALU (executeWithFlags)
import qualified Parser as P
import qualified Elaborator as E
import System.Exit (exitFailure)

assert :: (String, Bool) -> IO ()
assert = \(name, ok) -> if ok then putStrLn ("PASS: " ++ name) else do
    putStrLn ("FAIL: " ++ name)
    exitFailure

sourceMatches :: String -> InputEnvironment -> Either RuntimeError ALUResult -> Bool
sourceMatches = \source env expected -> case P.parseProgram source of
    Left _ -> False
    Right ast -> case E.elaborateProgram ast of
        Left _ -> False
        Right program -> executeProgram program env == expected

main :: IO ()
main = do
    let u = UIntValue 8
        s = SIntValue 8
        b = BoolValue
        f = Flags
        a = Input "a"
        x = Input "b"
        ports = [InputPort "a" (IRUInt 8), InputPort "b" (IRUInt 8)]
        p = ALUProgram "f" ports (IRUInt 8) [BinaryInstruction 0 ADD a x] (Temporary 0)
        env = [("a",u 200),("b",u 100)]
        ok = \v flags -> Right (ALUResult v flags)
        run = executeProgram p
        seqP = p {instructions = [BinaryInstruction 5 MUL a x, BinaryInstruction 2 ADD (Temporary 5) (Constant 8 5)], resultOperand = Temporary 2}
        cases =
            [ ("addition", run env == ok (u 44) (f False True False False))
            , ("input order", run (reverse env) == run env)
            , ("nonconsecutive destinations and final flags", executeProgram seqP [("a",u 10),("b",u 20)] == ok (u 205) (f False False True False))
            , ("reuse temporary", executeProgram (p {instructions = [UnaryInstruction 0 INC a, BinaryInstruction 1 ADD (Temporary 0) (Temporary 0)],resultOperand=Temporary 1}) env == ok (u 146) (f False True True False))
            , ("missing input", run [("a",u 1)] == Left (MissingInput "b"))
            , ("unexpected input", run (("x",u 1):env) == Left (UnexpectedInput "x"))
            , ("duplicate input", run (("a",u 1):env) == Left (DuplicateInputBinding "a"))
            , ("wrong width", run [("a",UIntValue 4 1),("b",u 1)] == Left (InputTypeMismatch "a" (IRUInt 8) (UIntValue 4 1)))
            , ("wrong signedness", run [("a",s 1),("b",u 1)] == Left (InputTypeMismatch "a" (IRUInt 8) (s 1)))
            , ("wrong Boolean type", run [("a",b True),("b",u 1)] == Left (InputTypeMismatch "a" (IRUInt 8) (b True)))
            , ("invalid value", run [("a",u 256),("b",u 1)] == Left (InvalidOperand (ValueOutOfRange (u 256))))
            , ("empty IR", executeProgram (p {instructions=[]}) env == Left (InvalidProgram EmptyInstructionSequence))
            , ("forward reference", executeProgram (p {instructions=[BinaryInstruction 0 ADD (Temporary 1) a]}) env == Left (InvalidProgram (UnknownTemporary 1)))
            , ("duplicate destination", executeProgram (p {instructions=[UnaryInstruction 0 INC a,UnaryInstruction 0 DEC a]}) env == Left (InvalidProgram (DuplicateTemporary 0)))
            , ("invalid result", executeProgram (p {resultOperand=a}) env == Left (InvalidProgram (InvalidResultOperand a)))
            , ("wrong output", executeProgram (p {programOutput=IRBool}) env == Left (InvalidProgram (OutputTypeMismatch IRBool (IRUInt 8))))
            , ("wrong arity", executeProgram (p {instructions=[UnaryInstruction 0 ADD a]}) env == Left (InvalidProgram (InvalidArity ADD 1)))
            , ("invalid constant", executeProgram (p {instructions=[BinaryInstruction 0 ADD a (Constant 8 256)]}) env == Left (InvalidProgram (ConstantOutOfRange (IRUInt 8) 256)))
            , ("division by zero", executeProgram (p {instructions=[BinaryInstruction 0 DIV a x]}) [("a",u 1),("b",u 0)] == Left DivisionByZero)
            , ("constant-only", sourceMatches "f :: UInt 8\nf = 255+1" [] (ok (u 0) (f True True False False)))
            , ("signed constant", sourceMatches "f :: SInt 8 -> SInt 8\nf a = a + (-1)" [("a",s 1)] (ok (s 0) (f True True False False)))
            , ("Boolean input and ADC", sourceMatches "f :: UInt 8 -> Bool -> UInt 8\nf a c = adc a 0 c" [("a",u 255),("c",b True)] (ok (u 0) (f True True False False)))
            , ("Boolean MUX", sourceMatches "f :: Bool -> Bool\nf c = if c then False else True" [("c",b True)] (ok (b False) (f True False False False)))
            , ("eager unselected division", sourceMatches "f :: UInt 8 -> UInt 8\nf a = if True then a else a/0" [("a",u 1)] (Left DivisionByZero))
            , ("local reuse", sourceMatches "f :: UInt 8 -> UInt 8\nf a = let x = inc a in x+x" [("a",u 4)] (ok (u 10) (f False False False False)))
            , ("Boolean composition", sourceMatches "f :: UInt 8 -> Bool\nf a = (a > 5) && (a < 10)" [("a",u 7)] (ok (b True) (f False False False False)))
            ]
        fixture = \op -> case op of
            BNOT -> [b True]
            BAND -> [b True,b False]
            BOR -> [b True,b False]
            MUX -> [b True,u 200,u 100]
            ADC -> [u 200,u 100,b True]
            SBC -> [u 200,u 100,b False]
            SAR -> [s (-79),u 2]
            _ | isShift op -> [u 177,u 2]
              | opcodeArity op == 1 -> [u 200]
              | otherwise -> [u 200,u 100]
        constant = \v -> case v of
            UIntValue w n -> Constant w n
            SIntValue w n -> SignedConstant w n
            BoolValue z -> BooleanConstant z
        opcodeTest = \op ->
            let args = fixture op
                result = executeWithFlags op args
                actual = case (inferInstructionType op (map valueType args),map constant args) of
                    (Right ty,[v]) -> executeProgram (ALUProgram "op" [] ty [UnaryInstruction 7 op v] (Temporary 7)) []
                    (Right ty,[v,w]) -> executeProgram (ALUProgram "op" [] ty [BinaryInstruction 7 op v w] (Temporary 7)) []
                    (Right ty,[v,w,z]) -> executeProgram (ALUProgram "op" [] ty [TernaryInstruction 7 op v w z] (Temporary 7)) []
                    _ -> Left (UnexpectedOperands op args)
            in ("dispatch " ++ show op, case result of
                    Right _ -> actual == result
                    Left _ -> False)
        tests = cases ++ map opcodeTest [minBound .. maxBound]
    mapM_ assert tests
    putStrLn ("All " ++ show (length tests) ++ " Interpreter tests passed.")
