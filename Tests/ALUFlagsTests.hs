module Main where

import Prelude hiding (EQ, LT, GT)
import Data.Bits (testBit)
import ALUIR
import ALU
import System.Exit (exitFailure)

type Test = (String, Bool)

check :: Test -> IO ()
check = \(name, ok) -> if ok then putStrLn ("PASS: " ++ name)
    else do
        putStrLn ("FAIL: " ++ name)
        exitFailure

fixtures :: [Test]
fixtures =
    let u = UIntValue 8
        s = SIntValue 8
        b = BoolValue
        f = Flags
        test = \(name, op, args, value, flags) ->
            (name, executeWithFlags op args == Right (ALUResult value flags))
    in map test
        [ ("ADD",ADD,[u 200,u 100],u 44,f False True False False)
        , ("SUB",SUB,[u 200,u 100],u 100,f False True False True)
        , ("MUL",MUL,[u 20,u 20],u 144,f False True True True)
        , ("DIV",DIV,[u 17,u 5],u 3,f False False False False)
        , ("MOD",MOD,[u 17,u 5],u 2,f False False False False)
        , ("INC",INC,[u 255],u 0,f True True False False)
        , ("DEC",DEC,[u 0],u 255,f False False True False)
        , ("NEG",NEG,[u 1],u 255,f False False True False)
        , ("ADC",ADC,[u 255,u 0,b True],u 0,f True True False False)
        , ("SBC",SBC,[u 0,u 0,b False],u 255,f False False True False)
        , ("AND",AND,[u 200,u 100],u 64,f False False False False)
        , ("OR",OR,[u 200,u 100],u 236,f False False True False)
        , ("XOR",XOR,[u 200,u 100],u 172,f False False True False)
        , ("NOT",NOT,[u 200],u 55,f False False False False)
        , ("NAND",NAND,[u 200,u 100],u 191,f False False True False)
        , ("NOR",NOR,[u 200,u 100],u 19,f False False False False)
        , ("XNOR",XNOR,[u 200,u 100],u 83,f False False False False)
        , ("EQ",EQ,[u 200,u 100],b False,f True False False False)
        , ("NEQ",NEQ,[u 200,u 100],b True,f False False False False)
        , ("LT",LT,[u 200,u 100],b False,f True False False False)
        , ("GT",GT,[u 200,u 100],b True,f False False False False)
        , ("LE",LE,[u 100,u 100],b True,f False False False False)
        , ("GE",GE,[u 100,u 100],b True,f False False False False)
        , ("SHL",SHL,[u 177,u 2],u 196,f False False True False)
        , ("SHR",SHR,[u 177,u 2],u 44,f False False False False)
        , ("SAR",SAR,[s (-79),u 2],s (-20),f False False True False)
        , ("ROL",ROL,[u 177,u 2],u 198,f False False True False)
        , ("ROR",ROR,[u 177,u 2],u 108,f False False False False)
        , ("BAND",BAND,[b True,b False],b False,f True False False False)
        , ("BOR",BOR,[b True,b False],b True,f False False False False)
        , ("BNOT",BNOT,[b True],b False,f True False False False)
        , ("MUX",MUX,[b True,u 200,u 0],u 200,f False False True False)
        , ("ADD signed overflow",ADD,[s 127,s 1],s (-128),f False False True True)
        , ("ADD unsigned signed-overflow bit",ADD,[u 127,u 1],u 128,f False False True True)
        , ("ADD carry and overflow",ADD,[s (-128),s (-128)],s 0,f True True False True)
        , ("SUB equality",SUB,[u 7,u 7],u 0,f True True False False)
        , ("SUB underflow",SUB,[u 0,u 1],u 255,f False False True False)
        , ("INC signed overflow",INC,[s 127],s (-128),f False False True True)
        , ("DEC signed overflow",DEC,[s (-128)],s 127,f False True False True)
        , ("NEG minimum",NEG,[s (-128)],s (-128),f False False True True)
        , ("NEG zero",NEG,[u 0],u 0,f True True False False)
        , ("DIV signed overflow",DIV,[s (-128),s (-1)],s (-128),f False False True True)
        , ("MOD signed minimum",MOD,[s (-128),s (-1)],s 0,f True False False False)
        , ("ADC signed overflow",ADC,[s 127,s 0,b True],s (-128),f False False True True)
        , ("SBC signed overflow",SBC,[s (-128),s 0,b False],s 127,f False True False True)
        , ("SHL carry",SHL,[u 128,u 1],u 0,f True True False False)
        , ("SHR carry",SHR,[u 1,u 1],u 0,f True True False False)
        , ("SAR carry",SAR,[s (-1),u 1],s (-1),f False True True False)
        , ("SHL zero amount",SHL,[u 128,u 0],u 128,f False False True False)
        , ("SHL width amount",SHL,[u 1,u 8],u 0,f True True False False)
        , ("SHR width amount",SHR,[u 128,u 8],u 0,f True True False False)
        , ("SAR beyond width",SAR,[s (-1),u 9],s (-1),f False False True False)
        , ("SHL huge amount",SHL,[u 255,UIntValue 128 (2^100 :: Integer)],u 0,f True False False False)
        , ("ROL carry",ROL,[u 128,u 1],u 1,f False True False False)
        , ("ROR carry",ROR,[u 1,u 1],u 128,f False True True False)
        , ("ROL full rotation",ROL,[u 128,u 8],u 128,f False False True False)
        , ("ROR effective amount",ROR,[u 1,u 9],u 128,f False True True False)
        , ("MUX Boolean false",MUX,[b False,b True,b False],b False,f True False False False)
        , ("one-bit signed INC",INC,[SIntValue 1 0],SIntValue 1 (-1),f False False True True)
        ]

errorTests :: [Test]
errorTests =
    let u = UIntValue 8
        cases = [(DIV,[u 1,u 0]),(MOD,[u 1,u 0]),(ADD,[u 1]),
                 (ADD,[u 1,UIntValue 4 1]),(INC,[u 256]),
                 (SAR,[u 1,u 1]),(ADC,[u 1,u 1,u 1]),
                 (MUX,[BoolValue True,u 1,u 256]),(INC,[UIntValue 0 0])]
    in map (\(op,args) -> ("error propagation " ++ show (op,args),
        case executeOperation op args of
            Left err -> executeWithFlags op args == Left err
            Right _ -> False)) cases

propertyTests :: [Test]
propertyTests =
    let pairs = [(w,x,y) | w <- [1..5], x <- [0..2^w-1], y <- [0..2^w-1]]
        signed = \m x -> if x >= m `div` 2 then x - m else x
        checkArithmetic = \op exact carry (w,x,y,k) ->
            let m = 2^w
                r = exact x y k `mod` m
                sr = exact (signed m x) (signed m y) k
                flags = Flags (r == 0) (carry m x y k) (r >= m `div` 2)
                            (sr < negate (m `div` 2) || sr >= m `div` 2)
                args = [UIntValue w x,UIntValue w y] ++
                    (if op `elem` [ADC,SBC] then [BoolValue (k == 1)] else [])
            in executeWithFlags op args == Right (ALUResult (UIntValue w r) flags)
        ordinary = [(w,x,y,0) | (w,x,y) <- pairs]
        carries = [(w,x,y,k) | (w,x,y) <- pairs, k <- [0,1]]
        checkShift = \op left rotating (w,x,k) ->
            let effective = if rotating then k `mod` toInteger w else k
                expected = effective > 0 && effective <= toInteger w &&
                    testBit x (if left then w - fromInteger effective else fromInteger effective - 1)
                args = [UIntValue w x,UIntValue w k]
            in case executeWithFlags op args of
                Right (ALUResult value flags) ->
                    executeOperation op args == Right value && carryFlag flags == expected && not (overflowFlag flags)
                Left _ -> False
    in [ ("exhaustive ADD",all (checkArithmetic ADD (\x y _ -> x+y) (\m x y _ -> x+y>=m)) ordinary)
       , ("exhaustive SUB",all (checkArithmetic SUB (\x y _ -> x-y) (\_ x y _ -> x>=y)) ordinary)
       , ("exhaustive MUL",all (checkArithmetic MUL (\x y _ -> x*y) (\m x y _ -> x*y>=m)) ordinary)
       , ("exhaustive ADC",all (checkArithmetic ADC (\x y k -> x+y+k) (\m x y k -> x+y+k>=m)) carries)
       , ("exhaustive SBC",all (checkArithmetic SBC (\x y k -> x-y-(1-k)) (\_ x y k -> x>=y+1-k)) carries)
       , ("exhaustive SHL carry",all (checkShift SHL True False) pairs)
       , ("exhaustive SHR carry",all (checkShift SHR False False) pairs)
       , ("exhaustive ROL carry",all (checkShift ROL True True) pairs)
       , ("exhaustive ROR carry",all (checkShift ROR False True) pairs)
       ]

main :: IO ()
main = do
    let tests = fixtures ++ errorTests ++ propertyTests
    mapM_ check tests
    putStrLn ("All " ++ show (length tests) ++ " ALUFlags tests passed.")
