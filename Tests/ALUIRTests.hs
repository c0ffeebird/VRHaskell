module Main (main) where

import Prelude hiding (EQ, LT, GT)
import ALUIR
import System.Exit (exitFailure)

assert :: (String, Bool) -> IO ()
assert = \(name, ok) -> if ok then putStrLn ("PASS: " ++ name) else do
    putStrLn ("FAIL: " ++ name)
    exitFailure

main :: IO ()
main = do
    let u = IRUInt 8
        s = IRSInt 8
        b = IRBool
        a = Input "a"
        z = Constant 8 0
        ports = [InputPort "a" u]
        make = \body output result -> ALUProgram "f" ports output body result
        good = make [BinaryInstruction 0 ADD a z] u (Temporary 0)
        cases =
            [ (ADD,[u,u],u), (SUB,[u,u],u), (AND,[u,u],u)
            , (OR,[u,u],u), (XOR,[u,u],u), (NOT,[u],u)
            , (EQ,[u,u],b), (NEQ,[u,u],b), (LT,[u,u],b)
            , (GT,[u,u],b), (LE,[u,u],b), (GE,[u,u],b)
            , (SHL,[u,IRUInt 4],u), (SHR,[s,IRUInt 4],s)
            , (MUL,[s,s],s), (DIV,[s,s],s), (MOD,[s,s],s)
            , (INC,[s],s), (DEC,[u],u), (NEG,[s],s)
            , (ADC,[u,u,b],u), (SBC,[s,s,b],s)
            , (NAND,[u,u],u), (NOR,[s,s],s), (XNOR,[u,u],u)
            , (SAR,[s,u],s), (ROL,[u,u],u), (ROR,[s,u],s)
            , (BAND,[b,b],b), (BOR,[b,b],b), (BNOT,[b],b)
            , (MUX,[b,s,s],s)
            ]
        expectedCodes = [ADD,SUB,AND,OR,XOR,NOT,EQ,NEQ,LT,GT,LE,GE,SHL,SHR,MUL,DIV,MOD,INC,DEC,NEG,ADC,SBC,NAND,NOR,XNOR,SAR,ROL,ROR,BAND,BOR,BNOT,MUX]
        encodingTests = map (\(code,op) -> ("encoding " ++ show op, encodeOpcode op == code && decodeOpcode code == Right op)) (zip [0..31] expectedCodes)
        typingTests = map (\(op,ts,out) -> ("typing " ++ show op, inferInstructionType op ts == Right out)) cases
        mux = make [BinaryInstruction 0 GT a z, TernaryInstruction 1 MUX (Temporary 0) a z] u (Temporary 1)
        signed = ALUProgram "signed" [] s [BinaryInstruction 0 ADD (SignedConstant 8 (-128)) (SignedConstant 8 127)] (Temporary 0)
        boolProgram = ALUProgram "boolean" [InputPort "c" b] b [UnaryInstruction 0 BNOT (Input "c")] (Temporary 0)
        extras =
            [ ("negative opcode", decodeOpcode (-1) == Left (InvalidOpcode (-1)))
            , ("opcode 32", decodeOpcode 32 == Left (InvalidOpcode 32))
            , ("enum inventory", [minBound .. maxBound] == expectedCodes)
            , ("wrong arity", inferInstructionType ADC [u,u] == Left (InvalidArity ADC 2))
            , ("width mismatch", inferInstructionType ADD [u,IRUInt 4] == Left (OperandTypeMismatch u (IRUInt 4)))
            , ("signedness mismatch", inferInstructionType ADD [u,s] == Left (OperandTypeMismatch u s))
            , ("Boolean arithmetic", inferInstructionType ADD [b,b] == Left (ExpectedInteger b))
            , ("Boolean comparison excluded", inferInstructionType EQ [b,b] == Left (ExpectedInteger b))
            , ("signed shift amount", inferInstructionType SHL [u,s] == Left (ExpectedUnsigned s))
            , ("unsigned SAR", inferInstructionType SAR [u,u] == Left (ExpectedSigned u))
            , ("integer carry", inferInstructionType ADC [u,u,u] == Left (ExpectedBool u))
            , ("MUX condition", inferInstructionType MUX [u,u,u] == Left (ExpectedBool u))
            , ("MUX branch mismatch", inferInstructionType MUX [b,u,s] == Left (OperandTypeMismatch u s))
            , ("Boolean MUX", inferInstructionType MUX [b,b,b] == Right b)
            , ("Boolean NOT", inferInstructionType BNOT [u] == Left (ExpectedBool u))
            , ("invalid operand width", inferInstructionType INC [IRUInt 0] == Left (InvalidWidth 0))
            , ("valid unsigned value", validateValue (UIntValue 8 255) == Right (UIntValue 8 255))
            , ("unsigned overflow", validateValue (UIntValue 8 256) == Left (ValueOutOfRange (UIntValue 8 256)))
            , ("unsigned negative", validateValue (UIntValue 8 (-1)) == Left (ValueOutOfRange (UIntValue 8 (-1))))
            , ("signed minimum", validateValue (SIntValue 8 (-128)) == Right (SIntValue 8 (-128)))
            , ("signed maximum", validateValue (SIntValue 8 127) == Right (SIntValue 8 127))
            , ("signed overflow", validateValue (SIntValue 8 128) == Left (ValueOutOfRange (SIntValue 8 128)))
            , ("signed underflow", validateValue (SIntValue 8 (-129)) == Left (ValueOutOfRange (SIntValue 8 (-129))))
            , ("one-bit signed minimum", validateValue (SIntValue 1 (-1)) == Right (SIntValue 1 (-1)))
            , ("Boolean value", validateValue (BoolValue True) == Right (BoolValue True))
            , ("invalid value width", validateValue (UIntValue 0 0) == Left (InvalidWidth 0))
            , ("valid program", validateProgram good == Right good)
            , ("MUX dependency", validateProgram mux == Right mux)
            , ("signed constants", validateProgram signed == Right signed)
            , ("Boolean input", validateProgram boolProgram == Right boolProgram)
            , ("duplicate input", validateProgram (good {programInputs = ports ++ ports}) == Left (DuplicateInput "a"))
            , ("invalid input width", validateProgram (good {programInputs = [InputPort "a" (IRUInt 0)]}) == Left (InvalidWidth 0))
            , ("invalid output width", validateProgram (good {programOutput = IRSInt 0}) == Left (InvalidWidth 0))
            , ("empty instructions", validateProgram (good {instructions = []}) == Left EmptyInstructionSequence)
            , ("unknown input", validateProgram (good {instructions = [UnaryInstruction 0 INC (Input "x")]}) == Left (UnknownInput "x"))
            , ("forward reference", validateProgram (good {instructions = [UnaryInstruction 0 INC (Temporary 1), UnaryInstruction 1 INC a]}) == Left (UnknownTemporary 1))
            , ("self reference", validateProgram (good {instructions = [UnaryInstruction 0 INC (Temporary 0)]}) == Left (UnknownTemporary 0))
            , ("duplicate destination", validateProgram (good {instructions = [UnaryInstruction 0 INC a, UnaryInstruction 0 INC a]}) == Left (DuplicateTemporary 0))
            , ("negative destination", validateProgram (good {instructions = [UnaryInstruction (-1) INC a]}) == Left (InvalidTemporary (-1)))
            , ("negative temporary reference", validateProgram (good {instructions = [UnaryInstruction 0 INC (Temporary (-1))]}) == Left (InvalidTemporary (-1)))
            , ("unsigned constant range", validateProgram (good {instructions = [UnaryInstruction 0 INC (Constant 8 256)]}) == Left (ConstantOutOfRange u 256))
            , ("signed constant range", validateProgram (good {instructions = [UnaryInstruction 0 INC (SignedConstant 8 128)]}) == Left (ConstantOutOfRange s 128))
            , ("constant width", validateProgram (good {instructions = [UnaryInstruction 0 INC (Constant 0 0)]}) == Left (InvalidWidth 0))
            , ("instruction arity", validateProgram (good {instructions = [UnaryInstruction 0 ADD a]}) == Left (InvalidArity ADD 1))
            , ("result is input", validateProgram (good {resultOperand = a}) == Left (InvalidResultOperand a))
            , ("result is earlier temporary", validateProgram (mux {resultOperand = Temporary 0}) == Left (InvalidResultOperand (Temporary 0)))
            , ("output mismatch", validateProgram (good {programOutput = b}) == Left (OutputTypeMismatch b u))
            , ("destination accessor", instructionDestination (TernaryInstruction 7 MUX (BooleanConstant True) a z) == 7)
            , ("opcode accessor", instructionOpcode (UnaryInstruction 0 INC a) == INC)
            , ("operand accessor", instructionOperands (BinaryInstruction 0 ADD a z) == [a,z])
            , ("empty flags", emptyFlags == Flags False False False False)
            ]
        tests = encodingTests ++ typingTests ++ extras
    mapM_ assert tests
    putStrLn ("All " ++ show (length tests) ++ " ALUIR tests passed.")
