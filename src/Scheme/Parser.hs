{-# LANGUAGE OverloadedStrings #-}
module Scheme.Parser where

import qualified Data.Text as T
import Data.Void
import Text.Megaparsec
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as L
import Scheme.Types

type Parser = Parsec Void T.Text

sc :: Parser ()
sc = L.space space1 (L.skipLineComment ";") empty

lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc

symbol :: T.Text -> Parser T.Text
symbol = L.symbol sc

parseAtom :: Parser LispVal
parseAtom = do
    first <- letterChar <|> oneOf ("!#$%&|*+-/:<=>?@^_~" :: [Char])
    rest <- many (alphaNumChar <|> oneOf ("!#$%&|*+-/:<=>?@^_~" :: [Char]))
    let atom = T.pack (first : rest)
    return $ case atom of
        "#t" -> Bool True
        "#f" -> Bool False
        _    -> Atom atom

parseString :: Parser LispVal
parseString = do
    _ <- char '"'
    x <- many (anySingleBut '"')
    _ <- char '"'
    return $ String (T.pack x)

parseNumber :: Parser LispVal
parseNumber = Number <$> L.decimal

parseList :: Parser LispVal
parseList = List <$> sepBy parseExpr sc

parseDottedList :: Parser LispVal
parseDottedList = do
    head <- endBy parseExpr sc
    tail <- char '.' >> sc >> parseExpr
    return $ DottedList head tail

parseQuoted :: Parser LispVal
parseQuoted = do
    _ <- char '\''
    x <- parseExpr
    return $ List [Atom "quote", x]

parseExpr :: Parser LispVal
parseExpr = lexeme $
    parseAtom
    <|> parseString
    <|> parseNumber
    <|> parseQuoted
    <|> do 
        _ <- char '('
        x <- try parseList <|> parseDottedList
        _ <- char ')'
        return x

readExpr :: T.Text -> ThrowsError LispVal
readExpr input = case parse (sc >> parseExpr <* eof) "lisp" input of
    Left err -> Left $ Parser (T.pack $ errorBundlePretty err)
    Right val -> Right val
