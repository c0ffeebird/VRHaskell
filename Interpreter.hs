module Interpreter
    ( InputEnvironment, TemporaryEnvironment, ExecutionState(..)
    , RuntimeError(..), executeProgram
    ) where

import ALUIR
import ALU (RuntimeError(..), executeWithFlags)

type InputEnvironment = [(String, Value)]
type TemporaryEnvironment = [(Int, Value)]

data ExecutionState = ExecutionState
    { inputEnvironment :: InputEnvironment
    , temporaryEnvironment :: TemporaryEnvironment
    , latestFlags :: Maybe Flags
    } deriving (Show, Eq)

-- Verifica se todas as entradas fornecidas são únicas, evitando duplicatas
validateUniqueBindings :: InputEnvironment -> Either RuntimeError ()
validateUniqueBindings = \env -> case env of
    [] -> Right ()
    (name, _):rest ->
        if name `elem` map fst rest
            then Left (DuplicateInputBinding name)
            else validateUniqueBindings rest

-- Verifica se todas as entradas fornecidas estão declaradas no programa ALU
validateKnownBindings :: [InputPort] -> InputEnvironment -> Either RuntimeError ()
validateKnownBindings = \ports env ->
    mapM_ (\(name, _) ->
        if name `elem` map inputName ports -- extrai os nomes das portas declaradas
            then Right ()
            else Left (UnexpectedInput name)) env

-- Verifica se o valor é válido
checkedValue :: Value -> Either RuntimeError Value
checkedValue = \v -> case validateValue v of
    Left err -> Left (InvalidOperand err)
    Right value -> Right value

-- Verifica que a porta de entrada está presente no ambiente de execução e que o valor associado a ela é do tipo esperado
validateInputPort :: InputEnvironment -> InputPort -> Either RuntimeError ()
validateInputPort = \env port ->
    case lookup (inputName port) env of
        Nothing -> Left (MissingInput (inputName port))
        Just v ->
            if valueType v /= inputType port -- Compara o tipo atual com o tipo esperado declarado pela porta de entrada
                then Left (InputTypeMismatch (inputName port) (inputType port) v)
                else do
                    _ <- checkedValue v
                    Right ()

-- Prepara o interpretador antes da execução de uma instrução ALU
initializeExecution :: ALUProgram -> InputEnvironment -> Either RuntimeError ExecutionState
initializeExecution = \program env -> do
    _ <- either (Left . InvalidProgram) Right (validateProgram program)
    validateUniqueBindings env
    validateKnownBindings (programInputs program) env
    mapM_ (validateInputPort env) (programInputs program)
    Right (ExecutionState env [] Nothing)

-- Resolve um operando para um valor, verificando se ele é válido e se está presente no ambiente de execução
resolveOperand :: ExecutionState -> Operand -> Either RuntimeError Value
resolveOperand = \state operand -> case operand of
    Input name -> case lookup name (inputEnvironment state) of -- Procura o valor do INput no ambiente de execução
        Nothing -> Left (UnknownInputOperand name)
        Just value -> Right value
    Constant w n -> checkedValue (UIntValue w n) -- Constrói um valor inteiro sem sinal com largura w e valor n, então o valida
    SignedConstant w n -> checkedValue (SIntValue w n) -- Constrói um valor com sinal
    BooleanConstant b -> Right (BoolValue b)
    Temporary d -> case lookup d (temporaryEnvironment state) of -- Um operando temporário se refere à um resultado intermediário anterior
        Nothing -> Left (UnknownTemporaryOperand d)
        Just value -> Right value

-- Armazena o resultado de uma instrução no estado de execução,
-- d -> destino do identificador temporário, result -> resultado da instrução, state -> estado de execução atual
storeResult :: Int -> ALUResult -> ExecutionState -> Either RuntimeError ExecutionState
storeResult = \d result state ->
    if d `elem` map fst (temporaryEnvironment state)
        then Left (DuplicateTemporaryValue d)
        else Right (state
            { temporaryEnvironment = (d, resultValue result) : temporaryEnvironment state
            , latestFlags = Just (resultFlags result)
            })

-- Executa uma instrução ALU da representação intermediária, atualizando o estado de execução
executeInstruction :: ExecutionState -> Instruction -> Either RuntimeError ExecutionState
executeInstruction = \state instruction -> do
    values <- mapM (resolveOperand state) (instructionOperands instruction) -- Resolve os operandos da instrução para valores
    result <- executeWithFlags (instructionOpcode instruction) values -- Executa a operação ALU com os valores resolvidos
    storeResult (instructionDestination instruction) result state -- Armazena o resultado da instrução no estado de execução

-- Reaplicação do helper anterior para executar uma sequência de instruções, atualizando o estado de execução a cada passo
executeInstructions :: ExecutionState -> [Instruction] -> Either RuntimeError ExecutionState
executeInstructions = \state sequenceIR -> case sequenceIR of
    [] -> Right state
    instruction:rest -> do
        updated <- executeInstruction state instruction
        executeInstructions updated rest

-- Executa um programa ALU combinando os helpers acima.
executeProgram :: ALUProgram -> InputEnvironment -> Either RuntimeError ALUResult
executeProgram = \program env -> do
    state <- initializeExecution program env -- Inicializa o estado de execução
    final <- executeInstructions state (instructions program) -- Executa todas as instruções do programa ALU
    value <- resolveOperand final (resultOperand program) -- Resolve o operando de resultado do programa ALU
    case latestFlags final of
        Nothing -> Left NoInstructionExecuted
        Just flags -> Right (ALUResult value flags)
