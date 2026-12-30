module Parser
    ( FrontendError(..)
    , formatFrontendError
    , parseProgram, parseExpression
    , parseTokens, parseExpressionTokens
    , programParser, expressionParser, typeParser
    ) where

import qualified AST as A
import qualified Lexer as L
import ParserCore


data FrontendError
    = LexicalError L.LexError
    | SyntaxError ParseError
    deriving (Show, Eq)

formatFrontendError :: FrontendError -> String
formatFrontendError = \err -> case err of
    LexicalError original -> L.formatLexError original
    SyntaxError original -> formatParseError original

parseSource :: Parser a -> String -> Either FrontendError a
parseSource = \parser source -> case L.tokenize source of
    Left err -> Left (LexicalError err)
    Right tokens -> case parseAll parser tokens of
        Left err -> Left (SyntaxError err)
        Right value -> Right value

parseProgram :: String -> Either FrontendError A.Program
parseProgram = \source -> parseSource programParser source

parseExpression :: String -> Either FrontendError A.Expr
parseExpression = \source -> parseSource expressionParser source

parseTokens :: [L.Token] -> Either ParseError A.Program
parseTokens = \tokens -> parseAll programParser tokens

parseExpressionTokens :: [L.Token] -> Either ParseError A.Expr
parseExpressionTokens = \tokens -> parseAll expressionParser tokens

thenP :: Parser a -> Parser b -> Parser b
thenP = \first second -> bindParser first (\_ -> second)

choice :: [Parser a] -> Parser a
choice = \parsers -> case parsers of
    [] -> failParser "no parser alternatives"
    [parser] -> parser
    parser:rest -> orElse parser (choice rest)

operator :: L.TokenType -> a -> Parser a
operator = \kind constructor -> mapParser (\_ -> constructor) (token kind)


chainLeft :: Parser a -> Parser (a -> a -> a) -> Parser a
chainLeft = \operand op ->
    bindParser operand (\left -> continueChain operand op left)

continueChain :: Parser a -> Parser (a -> a -> a) -> a -> Parser a
continueChain = \operand op left ->
    bindParser (optionalP op) (\next -> case next of
        Nothing -> pureParser left
        Just combine -> bindParser operand (\right ->
            continueChain operand op (combine left right)))


programParser :: Parser A.Program
programParser =
    bindParser identifier (\name ->
        thenP (token L.DoubleColon)
            (bindParser typeParser (\signature ->
                definitionParser name signature)))

definitionParser :: String -> A.Type -> Parser A.Program
definitionParser = \name signature ->
    bindParser identifier (\definitionName ->
        if name /= definitionName
            then failParser "signature and definition names do not match"
            else bindParser (manyP identifier) (\parameters ->
                thenP (token L.Equal)
                    (mapParser (\body -> A.Program
                        (A.Function name (map A.Parameter parameters)
                            signature body)) expressionParser)))

typeParser :: Parser A.Type
typeParser = bindParser scalarTypeParser (\left ->
    bindParser (optionalP (token L.Arrow)) (\arrow -> case arrow of
        Nothing -> pureParser left
        Just _ -> mapParser (A.FunctionType left) typeParser))

scalarTypeParser :: Parser A.Type
scalarTypeParser = choice
    [ thenP (token L.UIntType) (mapParser A.UIntType widthParser)
    , thenP (token L.SIntType) (mapParser A.SIntType widthParser)
    , operator L.BoolType A.BoolType
    ]

widthParser :: Parser Int
widthParser = bindParser integer (\width ->
    if width < 0 || width > toInteger (maxBound :: Int)
        then failParser "width cannot be represented as Int"
        else pureParser (fromInteger width))


expressionParser :: Parser A.Expr
expressionParser = choice [letParser, ifParser, boolOrParser]

letParser :: Parser A.Expr
letParser = thenP (token L.Let)
    (bindParser identifier (\name ->
        thenP (token L.Equal)
            (bindParser expressionParser (\bound ->
                thenP (token L.In)
                    (mapParser (A.Let name bound) expressionParser)))))

ifParser :: Parser A.Expr
ifParser = thenP (token L.If)
    (bindParser expressionParser (\condition ->
        thenP (token L.Then)
            (bindParser expressionParser (\yes ->
                thenP (token L.Else)
                    (mapParser (A.If condition yes) expressionParser)))))


boolOrParser :: Parser A.Expr
boolOrParser = chainLeft boolAndParser (operator L.BoolOr A.BoolOr)

boolAndParser :: Parser A.Expr
boolAndParser = chainLeft comparisonParser (operator L.BoolAnd A.BoolAnd)

comparisonParser :: Parser A.Expr
comparisonParser = bindParser bitOrParser (\left ->
    bindParser (optionalP comparisonOperator) (\next -> case next of
        Nothing -> pureParser left
        Just combine -> bindParser bitOrParser (\right ->
            bindParser (optionalP comparisonOperator) (\extra -> case extra of
                Nothing -> pureParser (combine left right)
                Just _ -> failParser "chained comparisons are not supported"))))

comparisonOperator :: Parser (A.Expr -> A.Expr -> A.Expr)
comparisonOperator = choice
    [ operator L.EqualEqual A.Equal, operator L.NotEqual A.NotEqual
    , operator L.Less A.Less, operator L.Greater A.Greater
    , operator L.LessEqual A.LessEqual, operator L.GreaterEqual A.GreaterEqual
    ]

bitOrParser :: Parser A.Expr
bitOrParser = chainLeft bitAndParser (operator L.Or A.Or)

bitAndParser :: Parser A.Expr
bitAndParser = chainLeft additiveParser (operator L.And A.And)

additiveParser :: Parser A.Expr
additiveParser = chainLeft multiplicativeParser (choice
    [operator L.Plus A.Add, operator L.Minus A.Sub])

multiplicativeParser :: Parser A.Expr
multiplicativeParser = chainLeft primaryParser (choice
    [operator L.Multiply A.Mul, operator L.Divide A.Div])


primaryParser :: Parser A.Expr
primaryParser = choice
    [ unaryPrefix L.Inc A.Inc, unaryPrefix L.Dec A.Dec
    , unaryPrefix L.Neg A.Neg, unaryPrefix L.Not A.Not
    , unaryPrefix L.BoolNot A.BoolNot
    , binaryPrefix L.Mod A.Mod, binaryPrefix L.Xor A.Xor
    , binaryPrefix L.Nand A.Nand, binaryPrefix L.Nor A.Nor
    , binaryPrefix L.Xnor A.Xnor
    , binaryPrefix L.ShiftLeft A.ShiftLeft
    , binaryPrefix L.ShiftRight A.ShiftRight
    , binaryPrefix L.ShiftRightArithmetic A.ShiftRightArithmetic
    , binaryPrefix L.RotateLeft A.RotateLeft
    , binaryPrefix L.RotateRight A.RotateRight
    , ternaryPrefix L.Adc A.Adc, ternaryPrefix L.Sbc A.Sbc
    , atomParser
    ]

unaryPrefix :: L.TokenType -> (A.Expr -> A.Expr) -> Parser A.Expr
unaryPrefix = \kind constructor ->
    thenP (token kind) (mapParser constructor atomParser)

binaryPrefix :: L.TokenType -> (A.Expr -> A.Expr -> A.Expr) -> Parser A.Expr
binaryPrefix = \kind constructor ->
    thenP (token kind) (mapParser (\(a,b) -> constructor a b)
        (andThen atomParser atomParser))

ternaryPrefix :: L.TokenType -> (A.Expr -> A.Expr -> A.Expr -> A.Expr) -> Parser A.Expr
ternaryPrefix = \kind constructor ->
    thenP (token kind) (mapParser (\(a,(b,c)) -> constructor a b c)
        (andThen atomParser (andThen atomParser atomParser)))

atomParser :: Parser A.Expr
atomParser = choice
    [ mapParser A.Var identifier
    , mapParser A.IntLiteral integer
    , thenP (token L.Minus) (mapParser (\n -> A.IntLiteral (-n)) integer)
    , mapParser A.BoolLiteral boolean
    , between (token L.LeftParen) expressionParser (token L.RightParen)
    ]
