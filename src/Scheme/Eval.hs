{-# LANGUAGE OverloadedStrings #-}
module Scheme.Eval where

import qualified Data.Text as T
import Scheme.Types
import Scheme.Primitives

eval :: LispVal -> ThrowsError LispVal
eval val@(String _) = return val
eval val@(Number _) = return val
eval val@(Bool _) = return val
eval (List [Atom "quote", val]) = return val
eval (List [Atom "if", pred, con, alt]) = do
    result <- eval pred
    case result of
        Bool False -> eval alt
        _          -> eval con
eval (List (Atom func : args)) = do
    argValues <- mapM eval args
    apply func argValues
eval badForm = Left $ BadSpecialForm "Unrecognized special form" badForm

apply :: T.Text -> [LispVal] -> ThrowsError LispVal
apply func args = case lookup func primitives of
    Nothing -> Left $ NotFunction "Unknown function" func
    Just p -> p args
