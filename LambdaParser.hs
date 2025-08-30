module LambdaParser (
  Expr (..),
  parser,
  Var
)where

import Text.Parsec ((<|>))
import Text.Parsec qualified as P
import Text.Parsec.Language (haskellDef)
import Text.Parsec.String (Parser)
import Text.Parsec.Token qualified as P.Tokens


-- 解析lambda表达式
type Var = String

data Expr
  = Lambda [Var] Expr -- lambda表达式
  | Variable Var -- 单个变量
  | Apply Expr Expr -- 函数调用
  deriving (Eq, Show)

tokenParser = P.Tokens.makeTokenParser haskellDef

symbol = P.Tokens.symbol tokenParser

-- 匹配标识符
varParser :: Parser Var
varParser = P.Tokens.identifier tokenParser

-- 解析变量列表（用空格分隔）
varListParser :: Parser [Var]
varListParser = varParser `P.sepBy1` P.spaces

-- 解析 Lambda 表达式
lambdaParser :: Parser Expr
lambdaParser = do
  symbol "\\"
  vars <- varListParser
  symbol "->"
  Lambda vars <$> applyParser



bodyVarParser :: Parser Expr
bodyVarParser = Variable <$> varParser

atomParser :: Parser Expr
atomParser = bodyVarParser <|> parnsParser

parnsParser :: Parser Expr
parnsParser = P.Tokens.parens tokenParser applyParser

applyParser :: Parser Expr
applyParser = P.chainl1 atomParser applyOp 
  where 
    applyOp :: Parser (Expr->Expr->Expr)
    applyOp = return Apply

parser :: P.SourceName -> String -> Either P.ParseError Expr
parser = P.parse lambdaParser


