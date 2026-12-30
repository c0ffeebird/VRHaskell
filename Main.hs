module Main (main) where

import ALUIR (Value(..))
import Compiler (runSource, runTrace, formatCompilerError)
import Interpreter (InputEnvironment)
import System.Exit (die)
import System.Environment (getArgs)

sourceFile :: FilePath
sourceFile = "examples/badLet.vhs"

inputs :: InputEnvironment
--inputs = [("a", UIntValue 8 200), ("b", UIntValue 8 100)] --adder
--inputs = [("cond", BoolValue True), ("x", SIntValue 8 12), ("y", SIntValue 8 (-25))] --mux
--inputs = [("a", UIntValue 8 200), ("b", UIntValue 8 0)] --zerodivide
inputs = [("a", UIntValue 8 200), ("b", UIntValue 8 100)] --badLet

runWithTrace :: String -> [(String, Value)] -> IO ()
runWithTrace source inputs = do
    let (logs, outcome) = runTrace source inputs
    mapM_ putStrLn logs
    case outcome of
        Left err -> die (formatCompilerError err)
        Right _ -> pure ()

runNoTrace :: String -> [(String, Value)] -> IO ()
runNoTrace source inputs = 
    case runSource source inputs of
        Left err -> die (formatCompilerError err)
        Right result -> print result

main :: IO ()
main = do
    args <- getArgs
    source <- readFile sourceFile
    if "--trace" `elem` args
        then runWithTrace source inputs
        else runNoTrace source inputs
