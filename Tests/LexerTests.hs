module Main where

import Lexer
import System.Exit (exitFailure)

assert :: String -> Bool -> IO ()
assert = \name condition ->
    if condition then putStrLn ("PASS: " ++ name)
    else do
        putStrLn ("FAIL: " ++ name)
        exitFailure

kinds :: String -> Either LexError [TokenType]
kinds = \source -> fmap (map tokenType) (tokenize source)

main :: IO ()
main = do
    assert "empty input" (tokenize "" == Right [])
    assert "whitespace" (tokenize " \t\r\n" == Right [])
    assert "types" (kinds "UInt 8 SInt 16 Bool" == Right [UIntType, IntLit 8, SIntType, IntLit 16, BoolType])
    assert "identifiers and keyword boundaries" (kinds "input_1 iffy shiftRA2" == Right [Ident "input_1", Ident "iffy", Ident "shiftRA2"])
    assert "integer literals" (kinds "0 255 123456789012345678901234567890" == Right [IntLit 0, IntLit 255, IntLit 123456789012345678901234567890])
    assert "signed literal tokens" (kinds "-128 a-1" == Right [Minus, IntLit 128, Ident "a", Minus, IntLit 1])
    assert "Boolean literals" (kinds "True False" == Right [BoolLit True, BoolLit False])
    assert "arithmetic operations" (kinds "+ - * / mod inc dec negate adc sbc" == Right [Plus, Minus, Multiply, Divide, Mod, Inc, Dec, Neg, Adc, Sbc])
    assert "bitwise operations" (kinds ".&. .|. xor complement nand nor xnor" == Right [And, Or, Xor, Not, Nand, Nor, Xnor])
    assert "comparison operations" (kinds "== /= < > <= >=" == Right [EqualEqual, NotEqual, Less, Greater, LessEqual, GreaterEqual])
    assert "shifts and rotations" (kinds "shiftL shiftR shiftRA rotateL rotateR" == Right [ShiftLeft, ShiftRight, ShiftRightArithmetic, RotateLeft, RotateRight])
    assert "Boolean operations" (kinds "&& || not" == Right [BoolAnd, BoolOr, BoolNot])
    assert "selection and binding" (kinds "if then else let in" == Right [If, Then, Else, Let, In])
    assert "structural symbols" (kinds ":: -> = ( )" == Right [DoubleColon, Arrow, Equal, LeftParen, RightParen])
    assert "overlapping operators" (kinds "a>=b/=c==d->e" == Right [Ident "a", GreaterEqual, Ident "b", NotEqual, Ident "c", EqualEqual, Ident "d", Arrow, Ident "e"])
    assert "comment at EOF" (kinds "a -- ignored @" == Right [Ident "a"])
    assert "comment followed by newline" (tokenize "-- comment\na" == Right [Token (Ident "a") (SourcePos 2 1)])
    assert "token positions" (tokenize "a + b\n  42" == Right [Token (Ident "a") (SourcePos 1 1), Token Plus (SourcePos 1 3), Token (Ident "b") (SourcePos 1 5), Token (IntLit 42) (SourcePos 2 3)])
    assert "CRLF positions" (tokenize "a\r\nb" == Right [Token (Ident "a") (SourcePos 1 1), Token (Ident "b") (SourcePos 2 1)])
    assert "invalid character" (tokenize "a\n  @" == Left (LexError (SourcePos 2 3) "invalid character '@'"))
    assert "error after valid prefix" (tokenize "a + b $" == Left (LexError (SourcePos 1 7) "invalid character '$'"))
    assert "error formatting" (formatLexError (LexError (SourcePos 2 3) "invalid character '@'") == "Lexical error at line 2, column 3: invalid character '@'")
    assert "safe alias" (tokenizeSafe "a + b" == tokenize "a + b")
    assert "complete signature" (kinds "f :: SInt 8 -> Bool\nf a = a < -1" == Right [Ident "f", DoubleColon, SIntType, IntLit 8, Arrow, BoolType, Ident "f", Ident "a", Equal, Ident "a", Less, Minus, IntLit 1])
    putStrLn "All 24 lexer tests passed."
