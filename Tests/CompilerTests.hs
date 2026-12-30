module Main where

import Compiler
import qualified ALUIR as IR
import qualified AST as A
import qualified Lexer as L
import qualified ParserCore as PC
import qualified TypeChecker as TC
import qualified Elaborator as EL
import qualified Interpreter as I
import Data.List (isPrefixOf)
import System.Exit (exitFailure)

assert :: (String, Bool) -> IO ()
assert = \(name, passed) -> if passed
    then putStrLn ("PASS: " ++ name)
    else putStrLn ("FAIL: " ++ name) >> exitFailure

hasStage :: CompilerStage -> Either CompilerError a -> Bool
hasStage = \stage result -> case result of
    Left err -> errorStage err == stage
    Right _ -> False

main :: IO ()
main = do
    let u = IR.UIntValue 8
        s = IR.SIntValue 8
        b = IR.BoolValue
        ok = \v z c n o -> Right (IR.ALUResult v (IR.Flags z c n o))
        binary = \expr -> "f :: UInt 8 -> UInt 8 -> UInt 8\nf a b = " ++ expr
        unary = \expr -> "f :: UInt 8 -> UInt 8\nf a = " ++ expr
        add = binary "a+b"
        inputs = [("a",u 200),("b",u 100)]
        expected = IR.ALUProgram "f" [IR.InputPort "a" (IR.IRUInt 8),IR.InputPort "b" (IR.IRUInt 8)]
            (IR.IRUInt 8) [IR.BinaryInstruction 0 IR.ADD (IR.Input "a") (IR.Input "b")] (IR.Temporary 0)
        cases =
            [ ("exact addition IR", compileSource add == Right expected)
            , ("compiled IR validates", (compileSource add >>= (mapError IRValidationError . IR.validateProgram)) == Right expected)
            , ("addition", runSource add inputs == ok (u 44) False True False False)
            , ("input order", runSource add (reverse inputs) == runSource add inputs)
            , ("multiplication", runSource (binary "a*b") [("a",u 20),("b",u 20)] == ok (u 144) False True True True)
            , ("signed division", runSource "f :: SInt 8 -> SInt 8\nf a = a/3" [("a",s (-7))] == ok (s (-2)) False False True False)
            , ("signed overflow", runSource "f :: SInt 8 -> SInt 8\nf a = inc a" [("a",s 127)] == ok (s (-128)) False False True True)
            , ("constant program", runSource "f :: UInt 8\nf = 2+3" [] == ok (u 5) False False False False)
            , ("carry input", runSource "f :: UInt 8 -> Bool -> UInt 8\nf a c = adc a 0 c" [("a",u 255),("c",b True)] == ok (u 0) True True False False)
            , ("local reuse", runSource (unary "let x = inc a in x+x") [("a",u 4)] == ok (u 10) False False False False)
            , ("MUX", runSource (binary "if a > b then a else b") inputs == ok (u 200) False False True False)
            , ("Boolean result", runSource "f :: UInt 8 -> Bool\nf a = (a > 5) && (a < 10)" [("a",u 7)] == ok (b True) False False False False)
            , ("last flags only", runSource (binary "(a*b)+5") [("a",u 10),("b",u 20)] == ok (u 205) False False True False)
            , ("lexical error", hasStage LexicalAnalysis (compileSource (unary "a @ 1")))
            , ("syntax error", hasStage SyntaxAnalysis (compileSource (unary "a+")))
            , ("undefined variable", compileSource (unary "a+x") == Left (SemanticError (TC.UndefinedVariable "x")))
            , ("literal range", compileSource (unary "a+256") == Left (SemanticError (TC.LiteralOutOfRange 256 (A.UIntType 8))))
            , ("no operation", compileSource (unary "a") == Left (SemanticError TC.NoALUOperation))
            , ("nonfinal result", compileSource (unary "let x = inc a in a") == Left (SemanticError TC.ResultNotFinalOperation))
            , ("missing input", runSource add [("a",u 1)] == Left (ExecutionError (I.MissingInput "b")))
            , ("duplicate input", runSource add (("a",u 1):inputs) == Left (ExecutionError (I.DuplicateInputBinding "a")))
            , ("unexpected input", runSource add (("x",u 1):inputs) == Left (ExecutionError (I.UnexpectedInput "x")))
            , ("wrong type", runSource add [("a",s 1),("b",u 1)] == Left (ExecutionError (I.InputTypeMismatch "a" (IR.IRUInt 8) (s 1))))
            , ("invalid value", runSource add [("a",u 256),("b",u 1)] == Left (ExecutionError (I.InvalidOperand (IR.ValueOutOfRange (u 256)))))
            , ("division zero", runSource (unary "a/0") [("a",u 1)] == Left (ExecutionError I.DivisionByZero))
            , ("eager MUX failure", runSource (unary "if True then a else a/0") [("a",u 1)] == Left (ExecutionError I.DivisionByZero))
            , ("compile does not execute", case compileSource (unary "a/0") of Right _ -> True; Left _ -> False)
            , ("compile failure precedes input validation", hasStage SemanticAnalysis (runSource (unary "a+x") []))
            , ("mapError failure", mapError length (Left "abc" :: Either String Int) == Left 3)
            , ("mapError success", mapError length (Right 7 :: Either String Int) == Right 7)
            ]
        errors =
            [ (LexicalError (L.LexError (L.SourcePos 2 3) "bad"), LexicalAnalysis, "Lexical analysis")
            , (ParsingError (PC.ParseError (L.SourcePos 0 0) "bad"), SyntaxAnalysis, "Syntax analysis")
            , (SemanticError TC.AmbiguousWidth, SemanticAnalysis, "Semantic analysis")
            , (ElaborationFailure (EL.UnknownVariableOperand "x"), Elaboration, "Elaboration")
            , (IRValidationError IR.EmptyInstructionSequence, IRValidation, "IR validation")
            , (ExecutionError I.DivisionByZero, ALUExecution, "ALU execution")
            ]
        diagnosticTests = concatMap (\(err,stage,label) ->
            [("stage " ++ label, errorStage err == stage),
             ("format " ++ label, ("[" ++ label ++ "] ") `isPrefixOf` formatCompilerError err && stageName stage == label)]) errors
        tests = cases ++ diagnosticTests
    mapM_ assert tests
    putStrLn ("All " ++ show (length tests) ++ " Compiler tests passed.")
