module Elaborator
    ( ElaborationError(..)
    , OperandEnvironment
    , ElaborationState(..)
    , initialState
    , convertType
    , elaborateExpression
    , elaborateProgram
    ) where

import Prelude hiding (EQ, LT, GT)
import qualified AST as A
import qualified TypeChecker as TC
import ALUIR

-- Errors preservam suas camadas de origem
data ElaborationError
    = SemanticError TC.TypeError
    | IRValidationError IRError
    | UnsupportedType A.Type
    | UnknownVariableOperand String
    deriving (Show, Eq)

type OperandEnvironment = [(String, Operand)]

data ElaborationState = ElaborationState
    { nextTemporary :: Int
    , generatedInstructions :: [Instruction]
    } deriving (Show, Eq)

initialState :: ElaborationState
initialState = ElaborationState 0 []

liftTypeError :: Either TC.TypeError a -> Either ElaborationError a
liftTypeError = \result -> either (Left . SemanticError) Right result

liftIRError :: Either IRError a -> Either ElaborationError a
liftIRError = \result -> either (Left . IRValidationError) Right result

-- Converte e valida um tipo da AST para o tipo da IR
convertType :: A.Type -> Either ElaborationError IRType
convertType = \ty -> do
    irType <- case ty of
        A.UIntType w -> Right (IRUInt w)
        A.SIntType w -> Right (IRSInt w)
        A.BoolType -> Right IRBool
        _ -> Left (UnsupportedType ty)
    liftIRError (validateType irType)
    Right irType

literalOperand :: A.Type -> Integer -> Either ElaborationError Operand
literalOperand = \ty n -> case ty of
    A.UIntType w -> Right (Constant w n)
    A.SIntType w -> Right (SignedConstant w n)
    _ -> Left (UnsupportedType ty)

--  Helper para emitir uma instrução e atualizar o estado da elaboração
emit :: ElaborationState
     -> (Int -> Instruction)
     -> Either ElaborationError (Operand, ElaborationState)
emit = \state build ->
    let d = nextTemporary state
        updated = ElaborationState (d + 1)
            (build d : generatedInstructions state)
    in Right (Temporary d, updated)

--  
elaborateExpression
    :: TC.TypeEnvironment
    -> OperandEnvironment
    -> Maybe A.Type
    -> A.Expr
    -> ElaborationState
    -> Either ElaborationError (Operand, ElaborationState)
elaborateExpression = \types operands expected expr state -> do
    actual <- liftTypeError (TC.inferExpression types expected expr) -- Chama o TyprChecker para inferir o tupo antes da tradução

    let child :: A.Type -> A.Expr -> ElaborationState -> Either ElaborationError (Operand, ElaborationState)
        child = \ty e s -> -- Chama recursivamente a função de elaboração para traduzir a expressão filha
            elaborateExpression types operands (Just ty) e s

        unary :: Opcode -> A.Expr -> Either ElaborationError (Operand, ElaborationState)
        unary = \op a -> do
            (x, s1) <- child actual a state
            emit s1 (\d -> UnaryInstruction d op x)

        binary :: Opcode -> A.Type -> A.Type -> A.Expr -> A.Expr -> Either ElaborationError (Operand, ElaborationState)
        binary = \op ta tb a b -> do
            (x, s1) <- child ta a state
            (y, s2) <- child tb b s1 -- garante que identificadores temporários sejam alocados de forma sequencial e que as instruções de a sejam preservadas ao elaborar b
            emit s2 (\d -> BinaryInstruction d op x y)
        -- Especialização de binary para operações que requerem operandos do mesmo -- 
        same :: Opcode -> A.Expr -> A.Expr -> Either ElaborationError (Operand, ElaborationState)
        same = \op a b -> binary op actual actual a b

        comparison :: Opcode -> A.Expr -> A.Expr -> Either ElaborationError (Operand, ElaborationState)
        comparison = \op a b -> do
            ty <- liftTypeError (TC.chooseIntegerType types Nothing a b) -- faz um "querry" ao TypeChecler para determinar o tipo inteiro mais adequado para a comparação
            binary op ty ty a b

        shift :: Opcode -> A.Expr -> A.Expr -> Either ElaborationError (Operand, ElaborationState)
        shift = \op a b -> do
            amountType <- liftTypeError (TC.inferShiftAmount types actual b)
            binary op actual amountType a b
    -- Helper para operações ternárias, como MUX, ADC e SBC
        ternary :: Opcode -> A.Type -> A.Type -> A.Type -> A.Expr -> A.Expr -> A.Expr -> Either ElaborationError (Operand, ElaborationState)
        ternary = \op ta tb tc a b c -> do
            (x, s1) <- child ta a state
            (y, s2) <- child tb b s1
            (z, s3) <- child tc c s2
            emit s3 (\d -> TernaryInstruction d op x y z)

        carry :: Opcode -> A.Expr -> A.Expr -> A.Expr -> Either ElaborationError (Operand, ElaborationState)
        carry = \op a b c -> ternary op actual actual A.BoolType a b c
    -- Para cada tipo possível da AST, decide como essa expressão se traduz na ALU
    case expr of
        A.Var name -> case lookup name operands of
            Nothing -> Left (UnknownVariableOperand name)
            Just operand -> Right (operand, state)
        A.IntLiteral n -> do
            operand <- literalOperand actual n
            Right (operand, state)
        A.BoolLiteral b -> Right (BooleanConstant b, state)

        A.Add a b -> same ADD a b
        A.Sub a b -> same SUB a b
        A.Mul a b -> same MUL a b
        A.Div a b -> same DIV a b
        A.Mod a b -> same MOD a b
        A.Inc a -> unary INC a
        A.Dec a -> unary DEC a
        A.Neg a -> unary NEG a
        A.Adc a b c -> carry ADC a b c
        A.Sbc a b c -> carry SBC a b c

        A.And a b -> same AND a b
        A.Or a b -> same OR a b
        A.Xor a b -> same XOR a b
        A.Not a -> unary NOT a
        A.Nand a b -> same NAND a b
        A.Nor a b -> same NOR a b
        A.Xnor a b -> same XNOR a b

        A.Equal a b -> comparison EQ a b
        A.NotEqual a b -> comparison NEQ a b
        A.Less a b -> comparison LT a b
        A.Greater a b -> comparison GT a b
        A.LessEqual a b -> comparison LE a b
        A.GreaterEqual a b -> comparison GE a b

        A.ShiftLeft a b -> shift SHL a b
        A.ShiftRight a b -> shift SHR a b
        A.ShiftRightArithmetic a b -> shift SAR a b
        A.RotateLeft a b -> shift ROL a b
        A.RotateRight a b -> shift ROR a b

        A.BoolAnd a b -> same BAND a b
        A.BoolOr a b -> same BOR a b
        A.BoolNot a -> unary BNOT a
        A.If condition yes no ->
            ternary MUX A.BoolType actual actual condition yes no

        A.Let name bound body -> do
            boundType <- liftTypeError (TC.inferExpression types Nothing bound)
            (boundOperand, s1) <- child boundType bound state
            elaborateExpression
                ((name, boundType) : types)
                ((name, boundOperand) : operands)
                (Just actual) body s1
-- Responsável para coordenaar a tradução de um programa da AST para a IR
elaborateProgram :: A.Program -> Either ElaborationError ALUProgram
elaborateProgram = \program@(A.Program (A.Function name parameters signature body)) -> do
    _ <- liftTypeError (TC.typeCheckProgram program) -- chama o TypeCHecker para validar o programa.Somente depois de aprovado que o Elaborador faz a tradução
    let (arguments, output) = TC.splitType signature
        names = map (\(A.Parameter n) -> n) parameters
        types = zip names arguments
        operands = map (\n -> (n, Input n)) names
    ports <- mapM (\(n, ty) -> do -- Converte Inputs em Portas de Entrada da ALU
        irType <- convertType ty
        Right (InputPort n irType)) types
    outputType <- convertType output
    (result, state) <- elaborateExpression types operands
        (Just output) body initialState
    liftIRError (validateProgram (ALUProgram name ports outputType
        (reverse (generatedInstructions state)) result)) -- Faz o reverse das instruções geradas por emit para que elas fiquem na ordem correta
