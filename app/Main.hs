{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.IO (hFlush, stdout)
import Control.Monad (forever)
import Scheme.Parser
import Scheme.Eval
import Scheme.Types

main :: IO ()
main = do
    putStrLn "Schema-Has (Type 'quit' to exit)"
    repl

repl :: IO ()
repl = forever $ do
    putStr "schema-has> "
    hFlush stdout
    input <- TIO.getLine
    if input == "quit"
        then putStrLn "Bye!"
        else process input

process :: T.Text -> IO ()
process input = do
    let result = readExpr input >>= eval
    case result of
        Left err -> putStrLn $ "Error: " ++ show err
        Right val -> print val
