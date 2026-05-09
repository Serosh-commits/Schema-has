{-# LANGUAGE OverloadedStrings #-}
module Scheme.Types where

import qualified Data.Text as T
import Data.Complex
import Control.Monad.Except

data LispVal
    = Atom T.Text
    | List [LispVal]
    | DottedList [LispVal] LispVal
    | Number Integer
    | String T.Text
    | Bool Bool
    | Character Char
    | Float Double
    | Complex (Complex Double)
    | PrimitiveFunc ([LispVal] -> ThrowsError LispVal)
    | Func { params :: [T.Text], vararg :: Maybe T.Text, body :: [LispVal], closure :: Env }

instance Show LispVal where
    show = T.unpack . showVal

showVal :: LispVal -> T.Text
showVal (String contents) = T.concat ["\"", contents, "\""]
showVal (Atom name) = name
showVal (Number contents) = T.pack $ show contents
showVal (Bool True) = "#t"
showVal (Bool False) = "#f"
showVal (List contents) = T.concat ["(", T.unwords $ map showVal contents, ")"]
showVal (DottedList head tail) = T.concat ["(", T.unwords $ map showVal head, " . ", showVal tail, ")"]
showVal (PrimitiveFunc _) = "<primitive>"
showVal (Func {params = args, vararg = varargs, body = _, closure = _}) =
   T.concat ["(lambda (", T.unwords args,
            case varargs of
               Nothing -> ""
               Just arg -> T.concat [" . ", arg],
            ") ... )"]
showVal _ = "<unimplemented show>"

data LispError
    = NumArgs Integer [LispVal]
    | TypeMismatch T.Text LispVal
    | Parser LispErrorText
    | BadSpecialForm T.Text LispVal
    | NotFunction T.Text T.Text
    | UnboundVar T.Text T.Text
    | Default T.Text

type LispErrorText = T.Text

instance Show LispError where
    show = T.unpack . showError

showError :: LispError -> T.Text
showError (UnboundVar message varname) = T.concat [message, ": ", varname]
showError (BadSpecialForm message form) = T.concat [message, ": ", showVal form]
showError (NotFunction message func) = T.concat [message, ": ", func]
showError (NumArgs expected found) = T.concat ["Expected ", T.pack $ show expected, " args; found values ", T.unwords $ map showVal found]
showError (TypeMismatch expected found) = T.concat ["Invalid type: expected ", expected, ", found ", showVal found]
showError (Parser parseErr) = T.concat ["Parse error at ", parseErr]
showError (Default err) = err

type ThrowsError = Either LispError

type Env = [(T.Text, LispVal)]
