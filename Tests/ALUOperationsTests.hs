module Main where

import Prelude hiding (EQ, LT, GT)
import ALUIR
import ALU
import System.Exit (exitFailure)

type Test = (String, Bool)

check :: Test -> IO ()
check = \(name, ok) -> if ok then putStrLn ("PASS: " ++ name)
    else do
        putStrLn ("FAIL: " ++ name)
        exitFailure

operationTests :: [Test]
operationTests =
    let u = UIntValue 8
        s = SIntValue 8
        b = BoolValue
        test = \(op, args, expected) -> (show op, executeOperation op args == Right expected)
    in map test
        [ (ADD, [u 200,u 100], u 44)
        , (SUB, [u 0,u 1], u 255)
        , (MUL, [u 20,u 20], u 144)
        , (DIV, [u 17,u 5], u 3)
        , (MOD, [u 17,u 5], u 2)
        , (INC, [u 255], u 0)
        , (DEC, [u 0], u 255)
        , (NEG, [u 1], u 255)
        , (ADC, [u 255,u 0,b True], u 0)
        , (SBC, [u 0,u 0,b False], u 255)
        , (AND, [u 200,u 100], u 64)
        , (OR, [u 200,u 100], u 236)
        , (XOR, [u 200,u 100], u 172)
        , (NOT, [u 200], u 55)
        , (NAND, [u 200,u 100], u 191)
        , (NOR, [u 200,u 100], u 19)
        , (XNOR, [u 200,u 100], u 83)
        , (EQ, [u 200,u 100], b False)
        , (NEQ, [u 200,u 100], b True)
        , (LT, [u 200,u 100], b False)
        , (GT, [u 200,u 100], b True)
        , (LE, [u 100,u 100], b True)
        , (GE, [u 100,u 100], b True)
        , (SHL, [u 177,u 2], u 196)
        , (SHR, [u 177,u 2], u 44)
        , (SAR, [s (-79),u 2], s (-20))
        , (ROL, [u 177,u 2], u 198)
        , (ROR, [u 177,u 2], u 108)
        , (BAND, [b True,b False], b False)
        , (BOR, [b True,b False], b True)
        , (BNOT, [b False], b True)
        , (MUX, [b True,u 42,u 17], u 42)
        ]

boundaryTests :: [Test]
boundaryTests =
    let u = UIntValue 8
        s = SIntValue 8
        b = BoolValue
        run = executeOperation
    in [ ("signed addition overflow", run ADD [s 127,s 1] == Right (s (-128)))
       , ("signed subtraction overflow", run SUB [s (-128),s 1] == Right (s 127))
       , ("signed multiplication", run MUL [s (-20),s 10] == Right (s 56))
       , ("signed quotient truncates toward zero", run DIV [s (-7),s 3] == Right (s (-2)))
       , ("signed remainder follows dividend", run MOD [s (-7),s 3] == Right (s (-1)))
       , ("negative divisor", run DIV [s 7,s (-3)] == Right (s (-2)))
       , ("minimum divided by minus one", run DIV [s (-128),s (-1)] == Right (s (-128)))
       , ("minimum remainder minus one", run MOD [s (-128),s (-1)] == Right (s 0))
       , ("signed minimum negation", run NEG [s (-128)] == Right (s (-128)))
       , ("signed comparison", run LT [s (-56),s 100] == Right (b True))
       , ("signed complement", run NOT [s 0] == Right (s (-1)))
       , ("signed logical right", run SHR [s (-79),u 2] == Right (s 44))
       , ("signed left rotation", run ROL [s (-79),u 2] == Right (s (-58)))
       , ("shift zero", run SHL [u 177,u 0] == Right (u 177))
       , ("shift exactly width", run SHR [u 177,u 8] == Right (u 0))
       , ("shift beyond width", run SHL [u 177,u 9] == Right (u 0))
       , ("huge shift amount", run SHL [u 177,UIntValue 128 (2^100 :: Integer)] == Right (u 0))
       , ("negative SAR overshift", run SAR [s (-79),u 9] == Right (s (-1)))
       , ("positive SAR overshift", run SAR [s 79,u 8] == Right (s 0))
       , ("rotate full width", run ROL [u 177,u 8] == Right (u 177))
       , ("rotate beyond width", run ROR [u 177,u 10] == Right (u 108))
       , ("rotate huge amount", run ROL [u 177,UIntValue 128 (2^100 :: Integer)] == Right (u 177))
       , ("different shift width", run SHL [u 1,UIntValue 4 3] == Right (u 8))
       , ("one-bit unsigned increment", run INC [UIntValue 1 1] == Right (UIntValue 1 0))
       , ("one-bit signed decrement", run DEC [SIntValue 1 (-1)] == Right (SIntValue 1 0))
       , ("one-bit rotate", run ROR [UIntValue 1 1,u 7] == Right (UIntValue 1 1))
       , ("ADC false", run ADC [u 10,u 20,b False] == Right (u 30))
       , ("SBC true means no borrow", run SBC [u 10,u 3,b True] == Right (u 7))
       , ("signed ADC", run ADC [s 127,s 0,b True] == Right (s (-128)))
       , ("signed SBC", run SBC [s (-128),s 0,b False] == Right (s 127))
       , ("MUX false", run MUX [b False,u 42,u 17] == Right (u 17))
       , ("Boolean MUX", run MUX [b False,b True,b False] == Right (b False))
       , ("signed MUX", run MUX [b True,s (-5),s 7] == Right (s (-5)))
       , ("wide addition", run ADD [UIntValue 128 (2^128-1),UIntValue 128 1] == Right (UIntValue 128 0))
       , ("toBits negative", toBits 8 (-56) == Right 200)
       , ("fromSignedBits", fromSignedBits 8 200 == Right (-56))
       , ("normalize signed", normalize (IRSInt 8) 150 == Right (s (-106)))
       , ("normalize unsigned", normalize (IRUInt 8) (-1) == Right (u 255))
       ]

errorTests :: [Test]
errorTests =
    let u = UIntValue 8
        s = SIntValue 8
        b = BoolValue
        run = executeOperation
    in [ ("division by zero", run DIV [u 1,u 0] == Left DivisionByZero)
       , ("signed division by zero", run DIV [s (-1),s 0] == Left DivisionByZero)
       , ("remainder by zero", run MOD [u 1,u 0] == Left DivisionByZero)
       , ("signed remainder by zero", run MOD [s 1,s 0] == Left DivisionByZero)
       , ("wrong arity", run ADD [u 1] == Left (InvalidOperation (InvalidArity ADD 1)))
       , ("width mismatch", run ADD [u 1,UIntValue 4 1] == Left (InvalidOperation (OperandTypeMismatch (IRUInt 8) (IRUInt 4))))
       , ("signedness mismatch", run ADD [u 1,s 1] == Left (InvalidOperation (OperandTypeMismatch (IRUInt 8) (IRSInt 8))))
       , ("Boolean arithmetic", run ADD [b True,b False] == Left (InvalidOperation (ExpectedInteger IRBool)))
       , ("invalid operand range", run INC [u 256] == Left (InvalidOperand (ValueOutOfRange (u 256))))
       , ("negative unsigned operand", run INC [u (-1)] == Left (InvalidOperand (ValueOutOfRange (u (-1)))))
       , ("invalid signed range", run NEG [s 128] == Left (InvalidOperand (ValueOutOfRange (s 128))))
       , ("invalid width", run INC [UIntValue 0 0] == Left (InvalidOperation (InvalidWidth 0)))
       , ("signed shift amount", run SHL [u 1,s 1] == Left (InvalidOperation (ExpectedUnsigned (IRSInt 8))))
       , ("unsigned SAR", run SAR [u 1,u 1] == Left (InvalidOperation (ExpectedSigned (IRUInt 8))))
       , ("integer carry", run ADC [u 1,u 1,u 1] == Left (InvalidOperation (ExpectedBool (IRUInt 8))))
       , ("integer MUX condition", run MUX [u 1,u 2,u 3] == Left (InvalidOperation (ExpectedBool (IRUInt 8))))
       , ("MUX branch mismatch", run MUX [b True,u 1,s 1] == Left (InvalidOperation (OperandTypeMismatch (IRUInt 8) (IRSInt 8))))
       , ("MUX validates unselected branch", run MUX [b True,u 1,u 256] == Left (InvalidOperand (ValueOutOfRange (u 256))))
       , ("invalid conversion width", toBits 0 1 == Left (InvalidOperand (InvalidWidth 0)))
       , ("invalid signed conversion width", fromSignedBits (-1) 0 == Left (InvalidOperand (InvalidWidth (-1))))
       , ("Boolean normalization", normalize IRBool 1 == Left (InvalidOperation (ExpectedInteger IRBool)))
       ]


propertyTests :: [Test]
propertyTests =
    let pairs = [(w,x,y) | w <- [1..5], x <- [0..2^w-1], y <- [0..2^w-1]]
        run = executeOperation
        u = UIntValue
    in [ ("exhaustive unsigned addition", all (\(w,x,y) -> run ADD [u w x,u w y] == Right (u w ((x+y) `mod` 2^w))) pairs)
       , ("exhaustive unsigned subtraction", all (\(w,x,y) -> run SUB [u w x,u w y] == Right (u w ((x-y) `mod` 2^w))) pairs)
       , ("exhaustive unsigned multiplication", all (\(w,x,y) -> run MUL [u w x,u w y] == Right (u w ((x*y) `mod` 2^w))) pairs)
       , ("exhaustive rotation inverse", all (\(w,x,y) -> (run ROL [u w x,u w y] >>= \v -> run ROR [v,u w y]) == Right (u w x)) pairs)
       ]

main :: IO ()
main = do
    let tests = operationTests ++ boundaryTests ++ errorTests ++ propertyTests
    mapM_ check tests
    putStrLn ("All " ++ show (length tests) ++ " ALUOperations tests passed.")
