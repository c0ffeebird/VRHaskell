module ALUIR
    ( Opcode(..), IRType(..), InputPort(..), Operand(..), Instruction(..)
    , ALUProgram(..), Value(..), Flags(..), ALUResult(..), IRError(..)
    , encodeOpcode, decodeOpcode, opcodeArity, isComparison, isShift
    , emptyFlags, instructionDestination, instructionOpcode, instructionOperands
    , validateType, valueType, validateValue, inferInstructionType, validateProgram
    ) where

import Prelude hiding (EQ, LT, GT)

data Opcode
    = ADD | SUB | AND | OR | XOR | NOT
    | EQ | NEQ | LT | GT | LE | GE | SHL | SHR
    | MUL | DIV | MOD | INC | DEC | NEG | ADC | SBC
    | NAND | NOR | XNOR | SAR | ROL | ROR
    | BAND | BOR | BNOT | MUX
    deriving (Show, Eq, Enum, Bounded)

data IRType = IRUInt Int | IRSInt Int | IRBool
    deriving (Show, Eq)

data InputPort = InputPort
    { inputName :: String
    , inputType :: IRType
    } deriving (Show, Eq)

data Operand
    = Input String
    | Constant Int Integer
    | SignedConstant Int Integer
    | BooleanConstant Bool
    | Temporary Int
    deriving (Show, Eq)

data Instruction
    = UnaryInstruction Int Opcode Operand
    | BinaryInstruction Int Opcode Operand Operand
    | TernaryInstruction Int Opcode Operand Operand Operand
    deriving (Show, Eq)

data ALUProgram = ALUProgram
    { programName :: String
    , programInputs :: [InputPort]
    , programOutput :: IRType
    , instructions :: [Instruction]
    , resultOperand :: Operand
    } deriving (Show, Eq)


data Value = UIntValue Int Integer | SIntValue Int Integer | BoolValue Bool
    deriving (Show, Eq)

data Flags = Flags
    { zeroFlag :: Bool
    , carryFlag :: Bool
    , negativeFlag :: Bool
    , overflowFlag :: Bool
    } deriving (Show, Eq)

data ALUResult = ALUResult
    { resultValue :: Value
    , resultFlags :: Flags
    } deriving (Show, Eq)

data IRError
    = InvalidOpcode Int
    | InvalidArity Opcode Int
    | InvalidWidth Int
    | DuplicateInput String
    | UnknownInput String
    | UnknownTemporary Int
    | DuplicateTemporary Int
    | InvalidTemporary Int
    | ConstantOutOfRange IRType Integer
    | ValueOutOfRange Value
    | ExpectedInteger IRType
    | ExpectedUnsigned IRType
    | ExpectedSigned IRType
    | ExpectedBool IRType
    | OperandTypeMismatch IRType IRType
    | OutputTypeMismatch IRType IRType
    | InvalidResultOperand Operand
    | EmptyInstructionSequence
    deriving (Show, Eq)

encodeOpcode :: Opcode -> Int
encodeOpcode = \opcode -> case opcode of
    ADD -> 0
    SUB -> 1
    AND -> 2
    OR -> 3
    XOR -> 4
    NOT -> 5
    EQ -> 6
    NEQ -> 7
    LT -> 8
    GT -> 9
    LE -> 10
    GE -> 11
    SHL -> 12
    SHR -> 13
    MUL -> 14
    DIV -> 15
    MOD -> 16
    INC -> 17
    DEC -> 18
    NEG -> 19
    ADC -> 20
    SBC -> 21
    NAND -> 22
    NOR -> 23
    XNOR -> 24
    SAR -> 25
    ROL -> 26
    ROR -> 27
    BAND -> 28
    BOR -> 29
    BNOT -> 30
    MUX -> 31

decodeOpcode :: Int -> Either IRError Opcode
decodeOpcode = \code ->
    case filter (\op -> encodeOpcode op == code) [minBound .. maxBound] of
        op:_ -> Right op
        [] -> Left (InvalidOpcode code)
-- Helper para determinar quantos operandos cada operação espera
opcodeArity :: Opcode -> Int
opcodeArity = \opcode -> case opcode of
    NOT -> 1
    INC -> 1
    DEC -> 1
    NEG -> 1
    BNOT -> 1
    ADC -> 3
    SBC -> 3
    MUX -> 3
    _ -> 2

isComparison :: Opcode -> Bool
isComparison = \op -> op `elem` [EQ, NEQ, LT, GT, LE, GE]

isShift :: Opcode -> Bool
isShift = \op -> op `elem` [SHL, SHR, SAR, ROL, ROR]
-- Função para inicializar a ALU com flags zeradaa
emptyFlags :: Flags
emptyFlags = Flags False False False False

instructionDestination :: Instruction -> Int
instructionDestination = \instruction -> case instruction of
    UnaryInstruction d _ _ -> d
    BinaryInstruction d _ _ _ -> d
    TernaryInstruction d _ _ _ _ -> d

instructionOpcode :: Instruction -> Opcode
instructionOpcode = \instruction -> case instruction of
    UnaryInstruction _ op _ -> op
    BinaryInstruction _ op _ _ -> op
    TernaryInstruction _ op _ _ _ -> op

instructionOperands :: Instruction -> [Operand]
instructionOperands = \instruction -> case instruction of
    UnaryInstruction _ _ a -> [a]
    BinaryInstruction _ _ a b -> [a,b]
    TernaryInstruction _ _ a b c -> [a,b,c]

validateType :: IRType -> Either IRError ()
validateType = \ty -> case ty of
    IRUInt w -> validateWidth w
    IRSInt w -> validateWidth w
    IRBool -> Right ()

validateWidth :: Int -> Either IRError ()
validateWidth = \w -> if w > 0 then Right () else Left (InvalidWidth w)

bitLength :: Integer -> Int
bitLength = \n -> if n <= 0 then 0 else 1 + bitLength (n `div` 2)

fitsInteger :: IRType -> Integer -> Bool
fitsInteger = \ty n -> case ty of
    IRUInt w -> w > 0 && n >= 0 && bitLength n <= w
    IRSInt w -> w > 0 && bitLength (if n < 0 then -n-1 else n) < w
    IRBool -> False

valueType :: Value -> IRType
valueType = \value -> case value of
    UIntValue w _ -> IRUInt w
    SIntValue w _ -> IRSInt w
    BoolValue _ -> IRBool

validateValue :: Value -> Either IRError Value
validateValue = \value -> do
    let ty = valueType value
    validateType ty
    let valid = case value of
            UIntValue _ n -> fitsInteger ty n
            SIntValue _ n -> fitsInteger ty n
            BoolValue _ -> True
    if valid then Right value else Left (ValueOutOfRange value)
-- Hellper para validar que um tipo é inteiro sem duplicar a lógica de validação de tipo
requireInteger :: IRType -> Either IRError ()
requireInteger = \ty -> case ty of
    IRBool -> Left (ExpectedInteger ty)
    _ -> validateType ty

requireUnsigned :: IRType -> Either IRError ()
requireUnsigned = \ty -> case ty of
    IRUInt _ -> validateType ty
    _ -> Left (ExpectedUnsigned ty)

requireSigned :: IRType -> Either IRError ()
requireSigned = \ty -> case ty of
    IRSInt _ -> validateType ty
    _ -> Left (ExpectedSigned ty)

requireBool :: IRType -> Either IRError ()
requireBool = \ty -> if ty == IRBool then Right () else Left (ExpectedBool ty)

requireSame :: IRType -> IRType -> Either IRError ()
requireSame = \a b -> if a == b then Right () else Left (OperandTypeMismatch a b)

inferInstructionType :: Opcode -> [IRType] -> Either IRError IRType
inferInstructionType = \op types -> do
    if length types == opcodeArity op then Right () -- checa se o número de operandos é correto
        else Left (InvalidArity op (length types))
    mapM_ validateType types
    case types of
        [a] -> if op == BNOT
            then requireBool a >> Right IRBool
            else requireInteger a >> Right a
        [a,b]
            | op `elem` [BAND, BOR] -> do
                requireBool a
                requireBool b
                Right IRBool
            | isShift op -> do
                requireInteger a
                if op == SAR then requireSigned a else Right ()
                requireUnsigned b
                Right a
            | otherwise -> do
                requireInteger a
                requireSame a b
                Right (if isComparison op then IRBool else a)
        [a,b,c]
            | op == MUX -> do
                requireBool a
                requireSame b c
                Right b
            | otherwise -> do
                requireInteger a
                requireSame a b
                requireBool c
                Right a
        _ -> Left (InvalidArity op (length types))

type InputTypes = [(String, IRType)]
type TemporaryTypes = [(Int, IRType)]
-- Hlelper que recursivamente valida as declarações de input e connstrói um ambiente de tipos de input
validateInputs :: [InputPort] -> Either IRError InputTypes
validateInputs = \ports -> case ports of
    [] -> Right []
    InputPort name ty : rest -> do
        validateType ty
        if name `elem` map inputName rest then Left (DuplicateInput name) else Right ()
        remaining <- validateInputs rest
        Right ((name,ty):remaining)

constantType :: IRType -> Integer -> Either IRError IRType
constantType = \ty n -> do
    validateType ty
    if fitsInteger ty n then Right ty else Left (ConstantOutOfRange ty n)

operandType :: InputTypes -> TemporaryTypes -> Operand -> Either IRError IRType
operandType = \inputs temps operand -> case operand of
    Input name -> case lookup name inputs of -- Procura o nome nas entradas de input declaradas
        Nothing -> Left (UnknownInput name)
        Just ty -> Right ty
    Constant w n -> constantType (IRUInt w) n
    SignedConstant w n -> constantType (IRSInt w) n
    BooleanConstant _ -> Right IRBool
    Temporary d -> if d < 0 then Left (InvalidTemporary d) else case lookup d temps of
        Nothing -> Left (UnknownTemporary d)
        Just ty -> Right ty
-- Função garante que cada instrução é válida e que pode usar os valores disponíveis
validateInstructions :: InputTypes -> TemporaryTypes -> [Instruction] -> Either IRError TemporaryTypes
validateInstructions = \inputs temps sequenceIR -> case sequenceIR of
    [] -> Right temps
    instruction:rest -> do
        let d = instructionDestination instruction
            op = instructionOpcode instruction
            operands = instructionOperands instruction
        if d < 0 then Left (InvalidTemporary d) else Right ()
        if d `elem` map fst temps then Left (DuplicateTemporary d) else Right ()
        if length operands /= opcodeArity op
            then Left (InvalidArity op (length operands)) else Right ()
        types <- mapM (operandType inputs temps) operands
        ty <- inferInstructionType op types
        validateInstructions inputs ((d,ty):temps) rest
-- Ponto de entrada para validar um programa completo da ALU
validateProgram :: ALUProgram -> Either IRError ALUProgram
validateProgram = \program -> do
    inputs <- validateInputs (programInputs program)
    validateType (programOutput program)
    temps <- validateInstructions inputs [] (instructions program)
    case temps of
        [] -> Left EmptyInstructionSequence
        (d,ty):_ -> do
            if resultOperand program == Temporary d then Right ()
                else Left (InvalidResultOperand (resultOperand program))
            if programOutput program == ty then Right program
                else Left (OutputTypeMismatch (programOutput program) ty)
