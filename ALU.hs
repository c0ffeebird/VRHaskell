module ALU
    ( RuntimeError(..)
    , toBits, fromSignedBits, normalize
    , executeOperation, executeWithFlags
    ) where

import Prelude hiding (EQ, LT, GT)
import Data.Bits ((.&.), (.|.), xor, complement, shiftL, shiftR, testBit)
import ALUIR

data RuntimeError
    = InvalidOperand IRError
    | InvalidOperation IRError
    | DivisionByZero
    | UnexpectedOperands Opcode [Value]
    | InvalidProgram IRError
    | MissingInput String
    | UnexpectedInput String
    | DuplicateInputBinding String
    | InputTypeMismatch String IRType Value
    | UnknownInputOperand String
    | UnknownTemporaryOperand Int
    | DuplicateTemporaryValue Int
    | NoInstructionExecuted
    deriving (Show, Eq)

toBits :: Int -> Integer -> Either RuntimeError Integer
toBits = \w n -> do
    liftOperand (validateType (IRUInt w))
    Right (n `mod` (2 ^ w))

fromSignedBits :: Int -> Integer -> Either RuntimeError Integer
fromSignedBits = \w n -> do
    bits <- toBits w n
    let modulus = 2 ^ w
        signLimit = modulus `div` 2
    Right (if bits >= signLimit then bits - modulus else bits)

normalize :: IRType -> Integer -> Either RuntimeError Value
normalize = \ty n -> case ty of
    IRUInt w -> fmap (UIntValue w) (toBits w n)
    IRSInt w -> fmap (SIntValue w) (fromSignedBits w n)
    IRBool -> Left (InvalidOperation (ExpectedInteger IRBool))

liftOperand :: Either IRError a -> Either RuntimeError a
liftOperand = \result -> either (Left . InvalidOperand) Right result

liftOperation :: Either IRError a -> Either RuntimeError a
liftOperation = \result -> either (Left . InvalidOperation) Right result

integerValue :: Value -> Either RuntimeError Integer
integerValue = \v -> case v of
    UIntValue _ n -> Right n
    SIntValue _ n -> Right n
    BoolValue _ -> Left (InvalidOperation (ExpectedInteger IRBool))

integerWidth :: IRType -> Either RuntimeError Int
integerWidth = \ty -> case ty of
    IRUInt w -> Right w
    IRSInt w -> Right w
    IRBool -> Left (InvalidOperation (ExpectedInteger IRBool))

booleanValue :: Value -> Either RuntimeError Bool
booleanValue = \v -> case v of
    BoolValue b -> Right b
    _ -> Left (InvalidOperation (ExpectedBool (valueType v)))

integerUnary :: (Integer -> Integer) -> Value -> Either RuntimeError Value
integerUnary = \f a -> do
    x <- integerValue a
    normalize (valueType a) (f x)

integerBinary :: (Integer -> Integer -> Integer) -> Value -> Value -> Either RuntimeError Value
integerBinary = \f a b -> do
    x <- integerValue a
    y <- integerValue b
    normalize (valueType a) (f x y)

checkedBinary :: (Integer -> Integer -> Either RuntimeError Integer) -> Value -> Value -> Either RuntimeError Value
checkedBinary = \f a b -> do
    x <- integerValue a
    y <- integerValue b
    result <- f x y
    normalize (valueType a) result

safeDivision :: (Integer -> Integer -> Integer) -> Integer -> Integer -> Either RuntimeError Integer
safeDivision = \f x y -> if y == 0 then Left DivisionByZero else Right (f x y)

comparison :: (Integer -> Integer -> Bool) -> Value -> Value -> Either RuntimeError Value
comparison = \f a b -> do
    x <- integerValue a
    y <- integerValue b
    Right (BoolValue (f x y))

carryArithmetic :: (Integer -> Integer -> Integer -> Integer) -> Value -> Value -> Value -> Either RuntimeError Value
carryArithmetic = \f a b c -> do
    x <- integerValue a
    y <- integerValue b
    carry <- booleanValue c
    normalize (valueType a) (f x y (if carry then 1 else 0))

booleanBinary :: (Bool -> Bool -> Bool) -> Value -> Value -> Either RuntimeError Value
booleanBinary = \f a b -> do
    x <- booleanValue a
    y <- booleanValue b
    Right (BoolValue (f x y))

shiftOperation :: (Int -> Integer -> Integer -> Integer -> Integer) -> Value -> Value -> Either RuntimeError Value
shiftOperation = \f a b -> do
    let ty = valueType a
    w <- integerWidth ty
    x <- integerValue a
    amount <- integerValue b
    bits <- toBits w x
    normalize ty (f w bits x amount)

logicalLeft :: Int -> Integer -> Integer -> Integer -> Integer
logicalLeft = \w bits _ amount ->
    if amount >= toInteger w then 0 else shiftL bits (fromInteger amount)

logicalRight :: Int -> Integer -> Integer -> Integer -> Integer
logicalRight = \w bits _ amount ->
    if amount >= toInteger w then 0 else shiftR bits (fromInteger amount)

arithmeticRight :: Int -> Integer -> Integer -> Integer -> Integer
arithmeticRight = \w _ x amount ->
    if amount >= toInteger w
        then if x < 0 then -1 else 0
        else shiftR x (fromInteger amount)

rotateLeftBits :: Int -> Integer -> Integer -> Integer -> Integer
rotateLeftBits = \w bits _ amount ->
    let k = fromInteger (amount `mod` toInteger w)
    in if k == 0 then bits else shiftL bits k .|. shiftR bits (w - k)

rotateRightBits :: Int -> Integer -> Integer -> Integer -> Integer
rotateRightBits = \w bits _ amount ->
    let k = fromInteger (amount `mod` toInteger w)
    in if k == 0 then bits else shiftR bits k .|. shiftL bits (w - k)

executeOperation :: Opcode -> [Value] -> Either RuntimeError Value
executeOperation = \op operands -> do
    _ <- liftOperation (inferInstructionType op (map valueType operands))
    _ <- mapM (liftOperand . validateValue) operands
    result <- dispatch op operands
    liftOperand (validateValue result)
-- Função que executa o cálculo real da ALU
dispatch :: Opcode -> [Value] -> Either RuntimeError Value
dispatch = \op operands -> case (op, operands) of
    (ADD, [a,b]) -> integerBinary (\x y -> x + y) a b
    (SUB, [a,b]) -> integerBinary (\x y -> x - y) a b
    (MUL, [a,b]) -> integerBinary (\x y -> x * y) a b
    (DIV, [a,b]) -> checkedBinary (safeDivision quot) a b
    (MOD, [a,b]) -> checkedBinary (safeDivision rem) a b
    (INC, [a]) -> integerUnary (\x -> x + 1) a
    (DEC, [a]) -> integerUnary (\x -> x - 1) a
    (NEG, [a]) -> integerUnary (\x -> -x) a
    (ADC, [a,b,c]) -> carryArithmetic (\x y k -> x + y + k) a b c
    (SBC, [a,b,c]) -> carryArithmetic (\x y k -> x - y - (1 - k)) a b c
    (AND, [a,b]) -> integerBinary (\x y -> x .&. y) a b
    (OR, [a,b]) -> integerBinary (\x y -> x .|. y) a b
    (XOR, [a,b]) -> integerBinary xor a b
    (NOT, [a]) -> integerUnary complement a
    (NAND, [a,b]) -> integerBinary (\x y -> complement (x .&. y)) a b
    (NOR, [a,b]) -> integerBinary (\x y -> complement (x .|. y)) a b
    (XNOR, [a,b]) -> integerBinary (\x y -> complement (xor x y)) a b
    (EQ, [a,b]) -> comparison (==) a b
    (NEQ, [a,b]) -> comparison (/=) a b
    (LT, [a,b]) -> comparison (<) a b
    (GT, [a,b]) -> comparison (>) a b
    (LE, [a,b]) -> comparison (<=) a b
    (GE, [a,b]) -> comparison (>=) a b
    (SHL, [a,b]) -> shiftOperation logicalLeft a b
    (SHR, [a,b]) -> shiftOperation logicalRight a b
    (SAR, [a,b]) -> shiftOperation arithmeticRight a b
    (ROL, [a,b]) -> shiftOperation rotateLeftBits a b
    (ROR, [a,b]) -> shiftOperation rotateRightBits a b
    (BAND, [a,b]) -> booleanBinary (&&) a b
    (BOR, [a,b]) -> booleanBinary (||) a b
    (BNOT, [a]) -> fmap (BoolValue . not) (booleanValue a)
    (MUX, [c,a,b]) -> do
        condition <- booleanValue c
        Right (if condition then a else b)
    _ -> Left (UnexpectedOperands op operands)

baseFlags :: Value -> Flags
baseFlags = \v -> case v of
    UIntValue w n -> Flags (n == 0) False (testBit n (w - 1)) False
    SIntValue w n -> Flags (n == 0) False (testBit n (w - 1)) False
    BoolValue b -> Flags (not b) False False False

integerViews :: Value -> Either RuntimeError (Int, Integer, Integer)
integerViews = \v -> case v of
    UIntValue w n -> views w n
    SIntValue w n -> views w n
    BoolValue _ -> Left (InvalidOperation (ExpectedInteger IRBool))

views :: Int -> Integer -> Either RuntimeError (Int, Integer, Integer)
views = \w n -> do
    u <- toBits w n
    s <- fromSignedBits w n
    Right (w, u, s)

signedOverflow :: Int -> Integer -> Bool
signedOverflow = \w n ->
    let limit = 2 ^ (w - 1)
    in n < negate limit || n >= limit

binaryArithmeticFlags :: (Integer -> Integer -> Integer)
                      -> (Integer -> Integer -> Integer -> Bool)
                      -> Value -> Value -> Either RuntimeError (Bool, Bool)
binaryArithmeticFlags = \operation carryRule a b -> do
    (w, ua, sa) <- integerViews a
    (_, ub, sb) <- integerViews b
    Right (carryRule (2 ^ w) ua ub, signedOverflow w (operation sa sb))

unaryArithmeticFlags :: (Integer -> Integer)
                     -> (Integer -> Integer -> Bool)
                     -> Value -> Either RuntimeError (Bool, Bool)
unaryArithmeticFlags = \operation carryRule a -> do
    (w, u, s) <- integerViews a
    Right (carryRule (2 ^ w) u, signedOverflow w (operation s))

carryArithmeticFlags :: (Integer -> Integer -> Integer -> Integer)
                     -> (Integer -> Integer -> Integer -> Integer -> Bool)
                     -> Value -> Value -> Bool -> Either RuntimeError (Bool, Bool)
carryArithmeticFlags = \operation carryRule a b carry -> do
    (w, ua, sa) <- integerViews a
    (_, ub, sb) <- integerViews b
    let k = if carry then 1 else 0
    Right (carryRule (2 ^ w) ua ub k, signedOverflow w (operation sa sb k))

shiftCarry :: Bool -> Bool -> Value -> Integer -> Either RuntimeError (Bool, Bool)
shiftCarry = \left rotating a amount -> do
    (w, bits, _) <- integerViews a
    let k = if rotating then amount `mod` toInteger w else amount
        carry = if k == 0 || k > toInteger w
            then False
            else testBit bits (if left then w - fromInteger k else fromInteger k - 1)
    Right (carry, False)

extraFlags :: Opcode -> [Value] -> Either RuntimeError (Bool, Bool)
extraFlags = \op args -> case (op, args) of
    (ADD, [a,b]) -> binaryArithmeticFlags (+) (\m x y -> x + y >= m) a b
    (SUB, [a,b]) -> binaryArithmeticFlags (-) (\_ x y -> x >= y) a b
    (MUL, [a,b]) -> binaryArithmeticFlags (*) (\m x y -> x * y >= m) a b
    (INC, [a]) -> unaryArithmeticFlags (\x -> x + 1) (\m x -> x + 1 >= m) a
    (DEC, [a]) -> unaryArithmeticFlags (\x -> x - 1) (\_ x -> x >= 1) a
    (NEG, [a]) -> unaryArithmeticFlags negate (\_ x -> x == 0) a
    (ADC, [a,b,BoolValue c]) -> carryArithmeticFlags
        (\x y k -> x + y + k) (\m x y k -> x + y + k >= m) a b c
    (SBC, [a,b,BoolValue c]) -> carryArithmeticFlags
        (\x y k -> x - y - (1 - k)) (\_ x y k -> x >= y + (1 - k)) a b c
    (DIV, [SIntValue w x, SIntValue _ y]) ->
        Right (False, x == negate (2 ^ (w - 1)) && y == -1)
    (SHL, [a,UIntValue _ k]) -> shiftCarry True False a k
    (SHR, [a,UIntValue _ k]) -> shiftCarry False False a k
    (SAR, [a,UIntValue _ k]) -> shiftCarry False False a k
    (ROL, [a,UIntValue _ k]) -> shiftCarry True True a k
    (ROR, [a,UIntValue _ k]) -> shiftCarry False True a k
    _ -> Right (False, False)

executeWithFlags :: Opcode -> [Value] -> Either RuntimeError ALUResult
executeWithFlags = \op operands -> do
    value <- executeOperation op operands
    (c, v) <- extraFlags op operands
    let flags = (baseFlags value) {carryFlag = c, overflowFlag = v}
    Right (ALUResult value flags)
