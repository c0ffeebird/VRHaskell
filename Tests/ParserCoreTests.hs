module Main (main) where

import Lexer
import ParserCore
import System.Exit (exitFailure)

assert :: String -> Bool -> IO ()
assert = \name condition ->
    if condition then putStrLn ("PASS: " ++ name)
    else do
        putStrLn ("FAIL: " ++ name)
        exitFailure

fixture :: String -> IO [Token]
fixture = \source -> case tokenize source of
    Right tokens -> return tokens
    Left err -> do
        putStrLn (formatLexError err)
        exitFailure

main :: IO ()
main = do
    ab <- fixture "a b"
    aplus <- fixture "a +"
    apb <- fixture "a + b"
    num <- fixture "128"
    truth <- fixture "True"
    falsity <- fixture "False"
    parens <- fixture "(a)"
    incomplete <- fixture "(a"
    minus <- fixture "-128"
    multiline <- fixture "a\n+"
    plus <- fixture "+"
    neg <- fixture "negate"
    let eof = SourcePos 0 0
        pair = andThen identifier identifier
        firstThenPlus = bindParser identifier (\_ -> token Plus)
        firstThenMinus = bindParser identifier (\_ -> token Minus)
        positive = mapParser (\_ -> (1 :: Integer)) (token Plus)
        negative = mapParser (\_ -> (-1 :: Integer)) (token Minus)
        signed = bindParser (orElse negative positive)
            (\sign -> mapParser (\n -> sign * n) integer)
    assert "pureParser preserves input" (runParser (pureParser (7 :: Int)) ab == Right (7, ab))
    assert "failParser reports position" (runParser (failParser "bad" :: Parser ()) ab == Left (ParseError (SourcePos 1 1) "bad"))
    assert "identifier consumes one token" (runParser identifier ab == Right ("a", drop 1 ab))
    assert "integer extracts payload" (parseAll integer num == Right 128)
    assert "boolean true" (parseAll boolean truth == Right True)
    assert "boolean false" (parseAll boolean falsity == Right False)
    assert "identifier rejects keyword" (parseAll identifier neg == Left (ParseError (SourcePos 1 1) "expected identifier"))
    assert "EOF diagnostic" (parseAll integer [] == Left (ParseError eof "expected integer"))
    assert "token matches exact type" (parseAll (token Plus) plus == Right (Token Plus (SourcePos 1 1)))
    assert "satisfyToken predicate" (parseAll (satisfyToken (\t -> t == Plus || t == Minus) "expected sign") plus == Right (Token Plus (SourcePos 1 1)))
    assert "mapParser transforms result" (parseAll (mapParser (\n -> n * 2) integer) num == Right 256)
    assert "mapParser propagates error" (parseAll (mapParser (\n -> n * 2) integer) ab == Left (ParseError (SourcePos 1 1) "expected integer"))
    assert "andThen sequences parsers" (parseAll pair ab == Right ("a", "b"))
    assert "andThen reports second failure" (parseAll pair aplus == Left (ParseError (SourcePos 1 3) "expected identifier"))
    assert "bindParser dependent signed value" (parseAll signed minus == Right (-128))
    assert "orElse first success" (runParser (orElse identifier (pureParser "fallback")) ab == Right ("a", drop 1 ab))
    assert "orElse restores original input" (runParser (orElse firstThenMinus firstThenPlus) apb == Right (Token Plus (SourcePos 1 3), drop 2 apb))
    assert "orElse prefers furthest error" (runParser (orElse firstThenMinus (token Minus)) multiline == Left (ParseError (SourcePos 2 1) "expected Minus"))
    assert "orElse prefers EOF over earlier error" (parseAll (orElse (mapParser (\_ -> ()) pair) (mapParser (\_ -> ()) (token Plus))) (take 1 ab) == Left (ParseError eof "expected identifier"))
    assert "manyP zero repetitions" (runParser (manyP identifier) num == Right ([], num))
    assert "manyP stops at nonmatching token" (runParser (manyP identifier) aplus == Right (["a"], drop 1 aplus))
    assert "manyP multiple repetitions" (parseAll (manyP identifier) ab == Right ["a", "b"])
    assert "someP requires one match" (parseAll (someP identifier) [] == Left (ParseError eof "expected identifier"))
    assert "someP multiple matches" (parseAll (someP identifier) ab == Right ["a", "b"])
    assert "manyP rejects non-consuming success" (runParser (manyP (pureParser (1 :: Int))) ab == Left (ParseError (SourcePos 1 1) "parser made no progress"))
    assert "someP rejects non-consuming success" (runParser (someP (pureParser (1 :: Int))) [] == Left (ParseError eof "parser made no progress"))
    assert "optionalP present" (parseAll (optionalP integer) num == Right (Just 128))
    assert "optionalP absent restores input" (runParser (optionalP integer) ab == Right (Nothing, ab))
    assert "between returns inner value" (parseAll (between (token LeftParen) identifier (token RightParen)) parens == Right "a")
    assert "between requires closing delimiter" (parseAll (between (token LeftParen) identifier (token RightParen)) incomplete == Left (ParseError eof "expected RightParen"))
    assert "parseAll rejects trailing tokens" (parseAll identifier ab == Left (ParseError (SourcePos 1 3) "unexpected remaining tokens"))
    assert "formatParseError source position" (formatParseError (ParseError (SourcePos 2 3) "bad") == "Syntax error at line 2, column 3: bad")
    assert "formatParseError EOF" (formatParseError (ParseError eof "bad") == "Syntax error at end of input: bad")
    putStrLn "All 33 ParserCore tests passed."
