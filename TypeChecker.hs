module TypeChecker
    ( TypeError(..), TypeEnvironment
    , typeCheckProgram, checkFunction, inferExpression
    , splitType, validateScalar, fitsLiteral, chooseIntegerType
    , inferShiftAmount, inferBranchType
    ) where

import AST

data TypeError
    = InvalidWidth Int
    | InvalidParameterType Type
    | InvalidReturnType Type
    | ParameterCountMismatch Int Int
    | DuplicateParameter String
    | UndefinedVariable String
    | TypeMismatch Type Type
    | ExpectedInteger Type
    | ExpectedUnsigned Type
    | ExpectedSigned Type
    | LiteralOutOfRange Integer Type
    | AmbiguousWidth
    | NoALUOperation
    | ResultNotFinalOperation
    deriving (Show, Eq)

type TypeEnvironment = [(String, Type)]
-- Decompõe a assinatura de uma função em seus tipos correspondentes
splitType :: Type -> ([Type], Type)
splitType = \signature -> case signature of
    FunctionType argument result ->
        let (arguments, output) = splitType result
        in (argument : arguments, output)
    _ -> ([], signature)
-- Determina se um tipo é suportado como um valor escalar
validateScalar :: Type -> Either TypeError ()
validateScalar = \ty -> case ty of
    UIntType width -> validateWidth width
    SIntType width -> validateWidth width
    BoolType -> Right ()
    _ -> Left (ExpectedInteger ty)

validateWidth :: Int -> Either TypeError ()
validateWidth = \width ->
    if width > 0 then Right () else Left (InvalidWidth width)

integerWidth :: Type -> Either TypeError Int
integerWidth = \ty -> case ty of
    UIntType width -> validateWidth width >> Right width
    SIntType width -> validateWidth width >> Right width
    _ -> Left (ExpectedInteger ty)
-- Helper para calcular o numero binário de digitos necessários para representar um inteiro positvo
bitLength :: Integer -> Int
bitLength = \n -> if n <= 0 then 0 else 1 + bitLength (n `div` 2)
-- Helper para determinar se um literal inteiro cabe dentro do tipo especificado
fitsLiteral :: Type -> Integer -> Bool
fitsLiteral = \ty n -> case ty of
    UIntType w -> w > 0 && n >= 0 && bitLength n <= w
    SIntType w -> w > 0 && bitLength (if n < 0 then -n - 1 else n) < w
    _ -> False

checkExpected :: Maybe Type -> Type -> Either TypeError Type
checkExpected = \expected actual -> case expected of
    Nothing -> Right actual
    Just ty -> if ty == actual then Right actual else Left (TypeMismatch ty actual)

-- Helper tenta determinar o tipo comum entre duas expressões, caso uma delas seja ambígua, a outra é escolhida como tipo comum
inferCommon :: TypeEnvironment -> Expr -> Expr -> Either TypeError Type
inferCommon = \env left right -> case inferExpression env Nothing left of
    Left AmbiguousWidth -> inferExpression env Nothing right
    result -> result
-- Determina o tipo de uma expressão, possivelmente usando um tipo esperado como guia.Se falhar, infere um tipo comum dos operandos
chooseIntegerType :: TypeEnvironment -> Maybe Type -> Expr -> Expr -> Either TypeError Type
chooseIntegerType = \env expected left right -> do
    ty <- case expected of
        Just t -> Right t
        Nothing -> inferCommon env left right
    _ <- integerWidth ty
    Right ty
 -- Determina o tipo de uma expressão condicional, ambos os tipos precisam ser do mesmo tipo.Comportamento de um MUX
inferBranchType :: TypeEnvironment -> Maybe Type -> Expr -> Expr -> Either TypeError Type
inferBranchType = \env expected yes no -> do
    ty <- case expected of
        Just t -> Right t
        Nothing -> inferCommon env yes no
    validateScalar ty
    _ <- inferExpression env (Just ty) yes
    _ <- inferExpression env (Just ty) no
    Right ty

inferShiftAmount :: TypeEnvironment -> Type -> Expr -> Either TypeError Type
inferShiftAmount = \env valueType amount -> do
    width <- integerWidth valueType
    ty <- case inferExpression env Nothing amount of
        Left AmbiguousWidth -> inferExpression env (Just (UIntType width)) amount
        result -> result
    case ty of
        UIntType w -> validateWidth w >> Right ty
        _ -> Left (ExpectedUnsigned ty)
-- Determina o tipo de uma expressão binária de inteiros.Checka o da esquerda, depois o da direita e no final retorna o tipo comum
inferIntegerBinary :: TypeEnvironment -> Maybe Type -> Expr -> Expr -> Either TypeError Type
inferIntegerBinary = \env expected left right -> do
    ty <- chooseIntegerType env expected left right
    _ <- inferExpression env (Just ty) left
    _ <- inferExpression env (Just ty) right
    Right ty

inferIntegerUnary :: TypeEnvironment -> Maybe Type -> Expr -> Either TypeError Type
inferIntegerUnary = \env expected operand -> do
    ty <- inferExpression env expected operand
    _ <- integerWidth ty
    Right ty

inferComparison :: TypeEnvironment -> Expr -> Expr -> Either TypeError Type
inferComparison = \env left right -> do
    _ <- inferIntegerBinary env Nothing left right
    Right BoolType

inferCarry :: TypeEnvironment -> Maybe Type -> Expr -> Expr -> Expr -> Either TypeError Type
inferCarry = \env expected left right carry -> do
    ty <- inferIntegerBinary env expected left right
    _ <- inferExpression env (Just BoolType) carry
    Right ty

inferShift :: Bool -> TypeEnvironment -> Maybe Type -> Expr -> Expr -> Either TypeError Type
inferShift = \signedOnly env expected value amount -> do
    ty <- inferIntegerUnary env expected value
    if signedOnly then case ty of
        SIntType _ -> Right ()
        _ -> Left (ExpectedSigned ty)
    else Right ()
    _ <- inferShiftAmount env ty amount
    Right ty

inferBooleanBinary :: TypeEnvironment -> Expr -> Expr -> Either TypeError Type
inferBooleanBinary = \env left right -> do
    _ <- inferExpression env (Just BoolType) left
    _ <- inferExpression env (Just BoolType) right
    Right BoolType
-- Responsável por determinar o tipo de qualquer expressão da AST usando o tipo esperado como guia
inferExpression :: TypeEnvironment -> Maybe Type -> Expr -> Either TypeError Type
inferExpression = \env expected expr -> do
    let binary :: Expr -> Expr -> Either TypeError Type
        binary = \a b -> inferIntegerBinary env expected a b
        unary :: Expr -> Either TypeError Type
        unary = \a -> inferIntegerUnary env expected a
        carry :: Expr -> Expr -> Expr -> Either TypeError Type
        carry = \a b c -> inferCarry env expected a b c
        comparison :: Expr -> Expr -> Either TypeError Type
        comparison = \a b -> inferComparison env a b
        shift :: Bool -> Expr -> Expr -> Either TypeError Type
        shift = \signedOnly a b -> inferShift signedOnly env expected a b
        boolBinary :: Expr -> Expr -> Either TypeError Type
        boolBinary = \a b -> inferBooleanBinary env a b
    actual <- case expr of -- Examina o construtor de expressão e determina seu tipo atual
        Var name -> case lookup name env of
            Nothing -> Left (UndefinedVariable name)
            Just ty -> validateScalar ty >> Right ty
        IntLiteral n -> case expected of
            Nothing -> Left AmbiguousWidth
            Just ty -> do
                _ <- integerWidth ty
                if fitsLiteral ty n then Right ty else Left (LiteralOutOfRange n ty)
        BoolLiteral _ -> Right BoolType
        -- Delegação para funções auxiliares que determinam os tipos de expressões correspondentes
        Add a b -> binary a b
        Sub a b -> binary a b
        Mul a b -> binary a b
        Div a b -> binary a b
        Mod a b -> binary a b
        Inc a -> unary a
        Dec a -> unary a
        Neg a -> unary a
        Adc a b c -> carry a b c
        Sbc a b c -> carry a b c

        And a b -> binary a b
        Or a b -> binary a b
        Xor a b -> binary a b
        Not a -> unary a
        Nand a b -> binary a b
        Nor a b -> binary a b
        Xnor a b -> binary a b

        Equal a b -> comparison a b
        NotEqual a b -> comparison a b
        Less a b -> comparison a b
        Greater a b -> comparison a b
        LessEqual a b -> comparison a b
        GreaterEqual a b -> comparison a b

        ShiftLeft a b -> shift False a b
        ShiftRight a b -> shift False a b
        ShiftRightArithmetic a b -> shift True a b
        RotateLeft a b -> shift False a b
        RotateRight a b -> shift False a b

        BoolAnd a b -> boolBinary a b
        BoolOr a b -> boolBinary a b
        BoolNot a -> inferExpression env (Just BoolType) a
        If condition yes no -> do
            _ <- inferExpression env (Just BoolType) condition
            inferBranchType env expected yes no
        Let name bound body -> do
            ty <- inferExpression env Nothing bound
            inferExpression ((name, ty) : env) expected body
    checkExpected expected actual
-- Helper para determinar a origem do resultado de uma expressão, validar se o resultado final é de fato a última operação da ALU
resultOrigin :: [(String, Maybe Int)] -> Int -> Expr -> (Maybe Int, Int)
resultOrigin = \env next expr -> case expr of
    Var name -> (maybe Nothing id (lookup name env), next)
    IntLiteral _ -> (Nothing, next)
    BoolLiteral _ -> (Nothing, next)
    Let name bound body ->
        let (origin, afterBound) = resultOrigin env next bound
        in resultOrigin ((name, origin) : env) afterBound body
    _ ->
        let afterChildren = foldl
                (\counter child -> snd (resultOrigin env counter child))
                next (operationChildren expr)
        in (Just afterChildren, afterChildren + 1)
-- Helper para extrair os filhos de uma expressão da AST
operationChildren :: Expr -> [Expr]
operationChildren = \expr -> case expr of
    Add a b -> [a,b]
    Sub a b -> [a,b]
    Mul a b -> [a,b]
    Div a b -> [a,b]
    Mod a b -> [a,b]
    Inc a -> [a]
    Dec a -> [a]
    Neg a -> [a]
    Adc a b c -> [a,b,c]
    Sbc a b c -> [a,b,c]
    And a b -> [a,b]
    Or a b -> [a,b]
    Xor a b -> [a,b]
    Not a -> [a]
    Nand a b -> [a,b]
    Nor a b -> [a,b]
    Xnor a b -> [a,b]
    Equal a b -> [a,b]
    NotEqual a b -> [a,b]
    Less a b -> [a,b]
    Greater a b -> [a,b]
    LessEqual a b -> [a,b]
    GreaterEqual a b -> [a,b]
    ShiftLeft a b -> [a,b]
    ShiftRight a b -> [a,b]
    ShiftRightArithmetic a b -> [a,b]
    RotateLeft a b -> [a,b]
    RotateRight a b -> [a,b]
    BoolAnd a b -> [a,b]
    BoolOr a b -> [a,b]
    BoolNot a -> [a]
    If c a b -> [c,a,b]
    Var _ -> []
    IntLiteral _ -> []
    BoolLiteral _ -> []
    Let _ a b -> [a,b]
-- Helper para verificar se uma lista de nomes é única
checkUnique :: [String] -> Either TypeError ()
checkUnique = \names -> case names of
    [] -> Right ()
    name:rest -> if name `elem` rest
        then Left (DuplicateParameter name)
        else checkUnique rest
-- Função que recebe uma AST completa e checa se ela é semanticamente válida, retornando o mesmo programa
checkFunction :: Function -> Either TypeError ()
checkFunction = \(Function _ parameters signature body) -> do
    let (arguments, output) = splitType signature
        names = map (\(Parameter name) -> name) parameters
    mapM_ (\ty -> case ty of
        FunctionType _ _ -> Left (InvalidParameterType ty)
        _ -> validateScalar ty) arguments
    case output of
        FunctionType _ _ -> Left (InvalidReturnType output)
        _ -> validateScalar output
    if length names /= length arguments
        then Left (ParameterCountMismatch (length arguments) (length names))
        else Right ()
    checkUnique names
    _ <- inferExpression (zip names arguments) (Just output) body
    let (origin, count) = resultOrigin [] 0 body
    if count == 0 then Left NoALUOperation
    else if origin /= Just (count - 1) then Left ResultNotFinalOperation
    else Right ()

typeCheckProgram :: Program -> Either TypeError Program
typeCheckProgram = \program@(Program function) -> do
    checkFunction function
    Right program
