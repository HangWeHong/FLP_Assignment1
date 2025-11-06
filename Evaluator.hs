{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use any" #-}
module Evaluator where
import System.Environment (getArgs, getEnv)
import Data.Char (isDigit, isSpace)
import Control.Exception (catch, SomeException)
import Text.Read (readMaybe)
import Data.Maybe (fromMaybe)

-- Tokenize the input string into tokens
tokenize :: String -> [String]
tokenize [] = []
tokenize s@(c:cs)
  | isSpace c = tokenize cs
  | c `elem` "+-*/()" = [c] : tokenize cs
  | c == '.' || isDigit c =
      let (num, rest) = span (\x -> isDigit x || x == '.') s
      in num : tokenize rest
  | otherwise = error $ "Invalid character: " ++ [c]

-- Expression data type
data Expr = Num Double
          | Add Expr Expr
          | Sub Expr Expr
          | Mul Expr Expr
          | Div Expr Expr
  deriving (Show, Eq)

-- Parse tokens into an expression tree
-- Returns (Maybe Expr, remaining tokens)
parseExpr :: [String] -> (Maybe Expr, [String])
parseExpr  = parseAddSub

-- Parse addition and subtraction (lowest precedence)
parseAddSub :: [String] -> (Maybe Expr, [String])
parseAddSub ts =
  case parseMulDiv ts of
    (Nothing, rest) -> (Nothing, rest)
    (Just left, rest) -> parseAddSub' left rest
  where
    parseAddSub' :: Expr -> [String] -> (Maybe Expr, [String])
    parseAddSub' left [] = (Just left, [])
    parseAddSub' left (op:rest)
      | op == "+" = case parseMulDiv rest of
                      (Nothing, rest') -> (Just left, op:rest)
                      (Just right, rest') -> parseAddSub' (Add left right) rest'
      | op == "-" = case parseMulDiv rest of
                      (Nothing, rest') -> (Just left, op:rest)
                      (Just right, rest') -> parseAddSub' (Sub left right) rest'
      | otherwise = (Just left, op:rest)

-- Parse multiplication and division (higher precedence)
parseMulDiv :: [String] -> (Maybe Expr, [String])
parseMulDiv ts =
  case parseFactor ts of
    (Nothing, rest) -> (Nothing, rest)
    (Just left, rest) -> parseMulDiv' left rest
  where
    parseMulDiv' :: Expr -> [String] -> (Maybe Expr, [String])
    parseMulDiv' left [] = (Just left, [])
    parseMulDiv' left (op:rest)
      | op == "*" = case parseFactor rest of
                      (Nothing, rest') -> (Just left, op:rest)
                      (Just right, rest') -> parseMulDiv' (Mul left right) rest'
      | op == "/" = case parseFactor rest of
                      (Nothing, rest') -> (Just left, op:rest)
                      (Just right, rest') -> parseMulDiv' (Div left right) rest'
      | otherwise = (Just left, op:rest)

-- Parse factors (numbers and parenthesized expressions)
parseFactor :: [String] -> (Maybe Expr, [String])
parseFactor [] = (Nothing, [])
parseFactor ("(":ts) =
  case parseExpr ts of
    (Nothing, rest) -> (Nothing, rest)
    (Just expr, ")":rest) -> (Just expr, rest)
    (Just expr, rest) -> (Nothing, rest) -- Missing closing parenthesis
parseFactor ("-":ts) =  -- Handle unary minus
  case parseFactor ts of
    (Nothing, rest) -> (Nothing, rest)
    (Just expr, rest) -> (Just (Mul (Num (-1)) expr), rest)
parseFactor ("+":ts) =  -- Handle unary plus
  parseFactor ts
parseFactor (t:ts) =
  case readMaybe t :: Maybe Double of
    Just n -> (Just (Num n), ts)
    Nothing -> (Nothing, t:ts)

-- Evaluate the expression with error handling
eval :: Expr -> Either String Double
eval (Num n) = Right n
eval (Add a b) = do
  va <- eval a
  vb <- eval b
  return (va + vb)
eval (Sub a b) = do
  va <- eval a
  vb <- eval b
  return (va - vb)
eval (Mul a b) = do
  va <- eval a
  vb <- eval b
  return (va * vb)
eval (Div a b) = do
  va <- eval a
  vb <- eval b
  if vb == 0
    then Left "Error: Division by zero"
    else Right (va / vb)

-- Main CLI loop
evaluatorMain :: IO ()
evaluatorMain = do
  -- Get SECRET_MODIFIER with validation
  secretStr <- catch (getEnv "SECRET_MODIFIER")
                    (\(_ :: SomeException) -> return "1.0")

  let secretMaybe = readMaybe secretStr :: Maybe Double
  let secret = Data.Maybe.fromMaybe 1.0 secretMaybe  -- Default to 1.0 if invalid

  args <- getArgs

  if null args
    then putStrLn "Usage: evaluator \"expression\""
    else do
      let input = head args

      -- Handle empty input
      if null (filter (not . isSpace) input)
        then putStrLn "Error: Empty expression"
        else do
          -- Tokenize with error handling
          result <- catch (do
              let tokens = tokenize input

              -- Parse the expression
              case parseExpr tokens of
                (Nothing, _) -> do
                  putStrLn "Error: Parse error"
                  return ()
                (Just expr, remaining) ->
                  if not (null remaining)
                    then putStrLn $ "Error: Unexpected tokens: " ++ show remaining
                    else
                      -- Evaluate with error handling
                      case eval expr of
                        Left err -> putStrLn err
                        Right val -> print (val * secret)
            ) (\(e :: SomeException) -> putStrLn $ "Error: " ++ show e)

          return ()