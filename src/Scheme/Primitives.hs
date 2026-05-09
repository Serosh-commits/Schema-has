{-# LANGUAGE OverloadedStrings #-}
module Scheme.Primitives where

import qualified Data.Text as T
import Scheme.Types

primitives :: [(T.Text, [LispVal] -> ThrowsError LispVal)]
primitives = [ ("+", numPlus)
             , ("-", numMinus)
             , ("*", numMul)
             , ("/", numDiv)
             , ("=", numEq)
             , ("<", numLt)
             , (">", numGt)
             ]

numericBinop :: (Integer -> Integer -> Integer) -> [LispVal] -> ThrowsError LispVal
numericBinop op [] = Left $ NumArgs 2 []
numericBinop op single@[_] = Left $ NumArgs 2 single
numericBinop op params = mapM unpackNum params >>= return . Number . foldl1 op

unpackNum :: LispVal -> ThrowsError Integer
unpackNum (Number n) = return n
unpackNum (String s) = case reads (T.unpack s) of
                        [(n, "")] -> return n
                        _ -> Left $ TypeMismatch "number" (String s)
unpackNum (List [n]) = unpackNum n
unpackNum notNum = Left $ TypeMismatch "number" notNum

numPlus, numMinus, numMul, numDiv :: [LispVal] -> ThrowsError LispVal
numPlus = numericBinop (+)
numMinus = numericBinop (-)
numMul = numericBinop (*)

numDiv = numericBinop div

numEq = boolBinop (==)
numLt = boolBinop (<)
numGt = boolBinop (>)

boolBinop :: (Integer -> Integer -> Bool) -> [LispVal] -> ThrowsError LispVal
boolBinop op [a, b] = do
    a' <- unpackNum a
    b' <- unpackNum b
    return $ Bool (op a' b')
boolBinop _ args = Left $ NumArgs 2 args
