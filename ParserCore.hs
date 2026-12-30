module ParserCore
    ( Parser, ParseError(..), runParser, parseAll, formatParseError
    , pureParser, failParser, mapParser, bindParser, andThen, orElse
    , manyP, someP, optionalP, satisfyToken, token
    , identifier, integer, boolean, between
    ) where

import Lexer (Token(..), TokenType(..), SourcePos(..))

newtype Parser a = Parser
    { runParser :: [Token] -> Either ParseError (a, [Token]) }

data ParseError = ParseError SourcePos String
    deriving (Show, Eq)

currentPosition :: [Token] -> SourcePos
currentPosition = \tokens -> case tokens of
    [] -> SourcePos 0 0
    t:_ -> tokenPos t

formatParseError :: ParseError -> String
formatParseError = \(ParseError (SourcePos line column) message) ->
    if line == 0 && column == 0
        then "Syntax error at end of input: " ++ message
        else "Syntax error at line " ++ show line
            ++ ", column " ++ show column ++ ": " ++ message

parseAll :: Parser a -> [Token] -> Either ParseError a
parseAll = \parser tokens -> do
    (value, remaining) <- runParser parser tokens
    case remaining of
        [] -> Right value
        _ -> Left (ParseError (currentPosition remaining)
                    "unexpected remaining tokens")

pureParser :: a -> Parser a
pureParser = \value -> Parser (\tokens -> Right (value, tokens))

failParser :: String -> Parser a
failParser = \message -> Parser (\tokens ->
    Left (ParseError (currentPosition tokens) message))

mapParser :: (a -> b) -> Parser a -> Parser b
mapParser = \transform parser -> Parser (\tokens -> do
    (value, remaining) <- runParser parser tokens
    Right (transform value, remaining))

bindParser :: Parser a -> (a -> Parser b) -> Parser b
bindParser = \parser next -> Parser (\tokens -> do
    (value, remaining) <- runParser parser tokens
    runParser (next value) remaining)

andThen :: Parser a -> Parser b -> Parser (a, b)
andThen = \first second ->
    bindParser first (\a -> mapParser (\b -> (a, b)) second)

preferError :: ParseError -> ParseError -> ParseError
preferError = \first@(ParseError p _) second@(ParseError q _) ->
    let rank = \(SourcePos line column) -> (line == 0 && column == 0, line, column)
    in if rank p > rank q then first else second

orElse :: Parser a -> Parser a -> Parser a
orElse = \first second -> Parser (\tokens ->
    case runParser first tokens of
        Right result -> Right result
        Left firstError -> case runParser second tokens of
            Right result -> Right result
            Left secondError -> Left (preferError firstError secondError))

manyP :: Parser a -> Parser [a]
manyP = \parser -> Parser (\tokens ->
    case runParser parser tokens of
        Left _ -> Right ([], tokens)
        Right (value, remaining) ->
            if remaining == tokens
                then Left (ParseError (currentPosition tokens)
                            "parser made no progress")
                else do
                    (values, rest) <- runParser (manyP parser) remaining
                    Right (value : values, rest))

someP :: Parser a -> Parser [a]
someP = \parser -> mapParser (\(value, values) -> value : values)
    (andThen parser (manyP parser))

optionalP :: Parser a -> Parser (Maybe a)
optionalP = \parser -> orElse (mapParser Just parser) (pureParser Nothing)

satisfyToken :: (TokenType -> Bool) -> String -> Parser Token
satisfyToken = \predicate message -> Parser (\tokens ->
    case tokens of
        t:rest | predicate (tokenType t) -> Right (t, rest)
        _ -> Left (ParseError (currentPosition tokens) message))

token :: TokenType -> Parser Token
token = \expected -> satisfyToken (\actual -> actual == expected)
    ("expected " ++ show expected)

identifier :: Parser String
identifier = Parser (\tokens -> case tokens of
    Token (Ident name) _ : rest -> Right (name, rest)
    _ -> Left (ParseError (currentPosition tokens) "expected identifier"))

integer :: Parser Integer
integer = Parser (\tokens -> case tokens of
    Token (IntLit value) _ : rest -> Right (value, rest)
    _ -> Left (ParseError (currentPosition tokens) "expected integer"))

boolean :: Parser Bool
boolean = Parser (\tokens -> case tokens of
    Token (BoolLit value) _ : rest -> Right (value, rest)
    _ -> Left (ParseError (currentPosition tokens) "expected Boolean literal"))

between :: Parser open -> Parser a -> Parser close -> Parser a
between = \opening content closing ->
    bindParser opening (\_ ->
        bindParser content (\value ->
            mapParser (\_ -> value) closing))
