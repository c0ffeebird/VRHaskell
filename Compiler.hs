module Compiler
    ( CompilerError(..), CompilerStage(..)
    , mapError, errorStage, stageName, formatCompilerError
    , compileSource, runSource, runTrace
    ) where

import qualified Lexer as L
import qualified Parser as P
import qualified ParserCore as PC
import qualified TypeChecker as TC
import qualified Elaborator as EL
import qualified ALUIR as IR
import qualified Interpreter as I

data CompilerStage
    = LexicalAnalysis | SyntaxAnalysis | SemanticAnalysis
    | Elaboration | IRValidation | ALUExecution
    deriving (Show, Eq)

data CompilerError
    = LexicalError L.LexError
    | ParsingError PC.ParseError
    | SemanticError TC.TypeError
    | ElaborationFailure EL.ElaborationError
    | IRValidationError IR.IRError
    | ExecutionError I.RuntimeError
    deriving (Show, Eq)

mapError :: (a -> b) -> Either a c -> Either b c
mapError = \f result -> either (Left . f) Right result

describeError :: CompilerError -> (CompilerStage, String)
describeError = \err -> case err of
    LexicalError original -> (LexicalAnalysis, L.formatLexError original)
    ParsingError original -> (SyntaxAnalysis, PC.formatParseError original)
    SemanticError original -> (SemanticAnalysis, show original)
    ElaborationFailure original -> (Elaboration, show original)
    IRValidationError original -> (IRValidation, show original)
    ExecutionError original -> (ALUExecution, show original)

errorStage :: CompilerError -> CompilerStage
errorStage = \err -> fst (describeError err)

stageName :: CompilerStage -> String
stageName = \stage -> case stage of
    LexicalAnalysis -> "Lexical analysis"
    SyntaxAnalysis -> "Syntax analysis"
    SemanticAnalysis -> "Semantic analysis"
    Elaboration -> "Elaboration"
    IRValidation -> "IR validation"
    ALUExecution -> "ALU execution"

formatCompilerError :: CompilerError -> String
formatCompilerError = \err ->
    let (stage, message) = describeError err
    in "[" ++ stageName stage ++ "] " ++ message

translateElaborationError :: EL.ElaborationError -> CompilerError
translateElaborationError = \err -> case err of
    EL.SemanticError original -> SemanticError original
    EL.IRValidationError original -> IRValidationError original
    _ -> ElaborationFailure err

compileSource :: String -> Either CompilerError IR.ALUProgram
compileSource = \source -> do
    tokens <- mapError LexicalError (L.tokenize source)
    ast <- mapError ParsingError (P.parseTokens tokens)
    mapError translateElaborationError (EL.elaborateProgram ast)

runSource :: String -> I.InputEnvironment -> Either CompilerError IR.ALUResult
runSource = \source inputs -> do
    program <- compileSource source
    mapError ExecutionError (I.executeProgram program inputs)

runTrace :: String -> [(String, IR.Value)] -> ([String], Either CompilerError IR.ALUResult)
runTrace = \source inputs ->
    case L.tokenize source of
        Left lexErr -> (["[LEXER] ERROR: " ++ L.formatLexError lexErr], Left (LexicalError lexErr))
        Right tokens ->
            let l1 = ["[LEXER] " ++ show tokens]
            in case P.parseTokens tokens of
                Left parseErr -> (l1 ++ ["[PARSER] ERROR: " ++ PC.formatParseError parseErr], Left (ParsingError parseErr))
                Right ast ->
                    let l2 = l1 ++ ["[PARSER] " ++ show ast]
                    in case EL.elaborateProgram ast of
                        Left elabErr -> let compErr = translateElaborationError elabErr
                                        in (l2 ++ ["[ELABORATOR/TYPECHECkER] ERROR: " ++ formatCompilerError compErr], Left compErr)
                        Right program ->
                            let l3 = l2 ++ ["[TYPECHECKER] OK", "[ELABORATOR/IR] " ++ show program]
                            in case I.executeProgram program inputs of
                                Left execErr -> 
                                    let compErr = ExecutionError execErr
                                    in (l3 ++ ["[INTERPRETER/ALU] ERROR: " ++ formatCompilerError compErr], Left compErr)
                                Right result -> (l3 ++ ["[INTERPRETER/ALU] " ++ show result], Right result)
