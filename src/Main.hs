module Main where
import Data.Char (isDigit, isSpace)

data Expr
  = Number Int
  | Add Expr Expr
  deriving (Show)

data Token
  = TParenLeft
  | TParenRight
  | TSymbol String
  | TNumber Int
  deriving (Show, Eq)

eval :: Expr -> Int
eval (Number n) = n
eval (Add e1 e2)  = eval e1 + eval e2

parseExpr :: [Token] -> (Expr, [Token])
parseExpr (TNumber n : rest) = (Number n, rest)

parseExpr (TParenLeft : TSymbol "add" : tokens) =
    let (expr1, tokens1) = parseExpr tokens
        (expr2, tokens2) = parseExpr tokens1
    in case tokens2 of
        (TParenRight : rest) -> (Add expr1 expr2, rest)
        _ -> error "Missing closing paranthesis"

lexer :: String -> [Token]
lexer [] = []
lexer ('(' : cs) = TParenLeft : lexer cs
lexer (')' : cs) = TParenRight : lexer cs
lexer (c:cs)
  | isSpace c = lexer cs
  | otherwise =
      let (token, rest) = span (\x -> not (isSpace x) && x /= '(' && x /= ')') (c:cs)
      in case reads token :: [(Int, String)] of
           [(n, "")] -> TNumber n : lexer rest       
           _         -> TSymbol token : lexer rest


main :: IO ()
main = do
  let code = "(add 2 (add 3 4))"
  let tokens = lexer code
  print tokens
  let (ast, _) = parseExpr tokens
  print ast
  print (eval ast)
