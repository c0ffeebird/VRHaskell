module Lexer
    ( TokenType(..), SourcePos(..), Token(..), LexError(..)
    , tokenize, formatLexError
    ) where

import Data.Char (isAlpha, isAlphaNum, isDigit)
import Data.List (isPrefixOf, find)

data TokenType
    = UIntType | SIntType | BoolType
    | Ident String | IntLit Integer | BoolLit Bool
    | Plus | Minus | Multiply | Divide | Mod | Inc | Dec | Neg | Adc | Sbc
    | And | Or | Xor | Not | Nand | Nor | Xnor
    | EqualEqual | NotEqual | Less | Greater | LessEqual | GreaterEqual
    | ShiftLeft | ShiftRight | ShiftRightArithmetic | RotateLeft | RotateRight
    | BoolAnd | BoolOr | BoolNot
    | If | Then | Else | Let | In
    | DoubleColon | Arrow | Equal | LeftParen | RightParen
    deriving (Show, Eq)

data SourcePos = SourcePos
    { sourceLine :: Int
    , sourceColumn :: Int
    } deriving (Show, Eq)

data Token = Token
    { tokenType :: TokenType
    , tokenPos :: SourcePos
    } deriving (Show, Eq)

data LexError = LexError
    { lexErrorPosition :: SourcePos
    , lexErrorMessage :: String
    } deriving (Show, Eq)

keywords :: [(String, TokenType)]
keywords =
    [ ("UInt", UIntType), ("SInt", SIntType), ("Bool", BoolType)
    , ("True", BoolLit True), ("False", BoolLit False)
    , ("mod", Mod), ("inc", Inc), ("dec", Dec), ("negate", Neg)
    , ("adc", Adc), ("sbc", Sbc)
    , ("xor", Xor), ("complement", Not), ("nand", Nand)
    , ("nor", Nor), ("xnor", Xnor)
    , ("shiftL", ShiftLeft), ("shiftR", ShiftRight)
    , ("shiftRA", ShiftRightArithmetic)
    , ("rotateL", RotateLeft), ("rotateR", RotateRight)
    , ("not", BoolNot)
    , ("if", If), ("then", Then), ("else", Else)
    , ("let", Let), ("in", In)
    ]


operators :: [(String, TokenType)]
operators =
    [ (".&.", And), (".|.", Or)
    , ("::", DoubleColon), ("->", Arrow)
    , ("==", EqualEqual), ("/=", NotEqual)
    , ("<=", LessEqual), (">=", GreaterEqual)
    , ("&&", BoolAnd), ("||", BoolOr)
    , ("+", Plus), ("-", Minus), ("*", Multiply), ("/", Divide)
    , ("<", Less), (">", Greater), ("=", Equal)
    , ("(", LeftParen), (")", RightParen)
    ]

keywordOrIdentifier :: String -> TokenType
keywordOrIdentifier = \word ->
    case lookup word keywords of
        Just kind -> kind
        Nothing -> Ident word

advance :: SourcePos -> Char -> SourcePos
advance = \(SourcePos line column) character ->
    if character == '\n'
        then SourcePos (line + 1) 1
        else SourcePos line (column + 1)

advanceText :: SourcePos -> String -> SourcePos
advanceText = \position text -> foldl advance position text

tokenize :: String -> Either LexError [Token]
tokenize = \source -> lexTokens (SourcePos 1 1) source

lexTokens :: SourcePos -> String -> Either LexError [Token]
lexTokens = \position source ->
    case source of
        [] -> Right []
        '-':'-':_ ->
            let (comment, remaining) = break (== '\n') source
            in lexTokens (advanceText position comment) remaining
        character:remaining
            | character `elem` " \t\r\n" ->
                lexTokens (advance position character) remaining
            | isDigit character ->
                let (digits, rest) = span isDigit source
                in emit position (IntLit (read digits)) digits rest
            | isAlpha character ->
                let (word, rest) = span
                        (\c -> isAlphaNum c || c == '_') source
                in emit position (keywordOrIdentifier word) word rest
            | otherwise ->
                case find (\(symbol, _) -> symbol `isPrefixOf` source) operators of
                    Just (symbol, kind) ->
                        emit position kind symbol (drop (length symbol) source)
                    Nothing -> Left (LexError position
                        ("invalid character " ++ show character))

emit :: SourcePos -> TokenType -> String -> String -> Either LexError [Token]
emit = \position kind consumed remaining -> do
    rest <- lexTokens (advanceText position consumed) remaining
    Right (Token kind position : rest)

formatLexError :: LexError -> String
formatLexError = \(LexError (SourcePos line column) message) ->
    "Lexical error at line " ++ show line ++ ", column " ++ show column
        ++ ": " ++ message
