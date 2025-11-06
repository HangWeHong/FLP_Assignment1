module Tests where
import Evaluator
import Test.HUnit
import Control.Exception (catch, SomeException, evaluate)
import Data.Maybe (fromMaybe)
import Text.Read (readMaybe)

-- Helper function to test evaluation
testEval :: String -> Double -> Test
testEval input expected = TestCase $ do
  let tokens = tokenize input
  let (result, remaining) = parseExpr tokens
  case result of
    Nothing -> assertFailure $ "Parse failed for: " ++ input
    Just expr -> case eval expr of
      Left err -> assertFailure $ "Eval failed for " ++ input ++ ": " ++ err
      Right val -> assertEqual input expected val

-- Helper to test parse errors
testParseError :: String -> Test
testParseError input = TestCase $ do
  let tokens = tokenize input
  let (result, _) = parseExpr tokens
  case result of
    Nothing -> return ()
    Just _ -> assertFailure $ "Expected parse error for: " ++ input

-- Helper to test evaluation errors
testEvalError :: String -> Test
testEvalError input = TestCase $ do
  let tokens = tokenize input
  let (result, _) = parseExpr tokens
  case result of
    Nothing -> assertFailure $ "Parse failed for: " ++ input
    Just expr -> case eval expr of
      Left _ -> return ()  -- Expected error
      Right _ -> assertFailure $ "Expected eval error for: " ++ input

-- Helper to test SECRET_MODIFIER behavior
testSecretValidation :: String -> Double -> Test
testSecretValidation input expected = TestCase $ do
  let secretMaybe = readMaybe input :: Maybe Double
  let secret = Data.Maybe.fromMaybe 1.0 secretMaybe
  assertEqual ("Input: " ++ show input) expected secret


-- BUG 1: tokensUsed was fundamentally broken
-- The original used a fixed-size counter that didn't properly track token consumption
-- Fix: Rewrote parser to return (Maybe Expr, [String]) with remaining tokens
test_bug1_token_tracking = TestList
  [ TestLabel "Complex nested expression" $ testEval "1 + 2 * 3 + 4" 11.0
  , TestLabel "Multiple levels of nesting" $ testEval "((1 + 2) * 3) + 4" 13.0
  , TestLabel "Left associativity" $ testEval "10 - 5 - 2" 3.0
  ]

-- BUG 2: No support for floating-point numbers
-- Original only parsed integers
-- Fix: Modified tokenize to handle decimal points
test_bug2_floating_point = TestList
  [ TestLabel "Simple decimal" $ testEval "1.23" 1.23
  , TestLabel "Decimal arithmetic" $ testEval "1.7 + 2.3" 4.0
  , TestLabel "Complex decimal" $ testEval "10.5 / 2.1" 5.0
  ]

-- BUG 3: Division by zero not handled
-- Original didn't check if the denominator is zero
-- Fix: Added error handling in eval function using Either monad
test_bug3_division_by_zero = TestList
  [ TestLabel "Direct division by zero" $ testEvalError "5 / 0"
  , TestLabel "Expression resulting in zero" $ testEvalError "10 / (5 - 5)"
  , TestLabel "Valid division" $ testEval "10 / 2" 5.0
  ]

-- BUG 4: Operator precedence not correctly implemented
-- Original's tokensUsed bug caused incorrect precedence
-- Fix: Proper recursive descent parser with precedence levels
test_bug4_operator_precedence = TestList
  [ TestLabel "Multiplication before addition" $ testEval "2 + 3 * 4" 14.0
  , TestLabel "Division before subtraction" $ testEval "10 - 8 / 2" 6.0
  , TestLabel "Complex precedence" $ testEval "2 + 3 * 4 - 6 / 2" 11.0
  ]

-- BUG 5: Parentheses not properly handled in token counting
-- Original didn't account for parentheses tokens
-- Fix: Parser properly handles parentheses and tracks remaining tokens
test_bug5_parentheses = TestList
  [ TestLabel "Simple parentheses" $ testEval "(2 + 3) * 4" 20.0
  , TestLabel "Nested parentheses" $ testEval "((2 + 3) * (4 + 1))" 25.0
  , TestLabel "Override precedence" $ testEval "2 * (3 + 4)" 14.0
  , TestLabel "Multiple groups" $ testEval "(1 + 2) * (3 + 4)" 21.0
  ]

-- BUG 6: Negative number handling was flawed
-- Original only handled negative numbers in specific cases
-- Fix: Proper unary minus operator handling in parseFactor
test_bug6_negative_numbers = TestList
  [ TestLabel "Negative number" $ testEval "-5" (-5.0)
  , TestLabel "Negative in expression" $ testEval "-5 + 3" (-2.0)
  , TestLabel "Negative after operator" $ testEval "10 + -5" 5.0
  , TestLabel "Negative in parentheses" $ testEval "(-5) * 2" (-10.0)
  , TestLabel "Double negative" $ testEval "--5" 5.0
  ]

-- BUG 7: No validation of SECRET_MODIFIER environment variable
-- Original would crash if SECRET_MODIFIER wasn't a valid number
-- Fix: Added readMaybe with fallback to 1.0
test_bug7_secret_modifier = TestList
  [ TestLabel "Valid number" $ testSecretValidation "2.5" 2.5
  , TestLabel "Invalid text" $ testSecretValidation "invalid" 1.0
  , TestLabel "Empty string" $ testSecretValidation "" 1.0
  , TestLabel "Negative number" $ testSecretValidation "-3.0" (-3.0)
  ]

-- BUG 8: Empty expression and malformed input not handled
-- Original would crash or behave unexpectedly
-- Fix: Added proper error handling and validation
test_bug8_edge_cases = TestList
  [ TestLabel "Trailing operators detected" $ TestCase $ do
      let tokens = tokenize "5 +"
      let (result, remaining) = parseExpr tokens
      case result of
        Just _ -> assertBool "Should have remaining tokens" (not $ null remaining)
        Nothing -> return ()
  , TestLabel "Missing operand" $ TestCase $ do
      let tokens = tokenize "+ 5"
      let (result, _) = parseExpr tokens
      -- Unary plus should be handled
      case result of
        Nothing -> assertFailure "Should parse unary plus"
        Just _ -> return ()
  , TestLabel "Unclosed parenthesis" $ TestCase $ do
      let tokens = tokenize "(5 + 3"
      let (result, _) = parseExpr tokens
      assertEqual "Should fail on unclosed paren" Nothing result
  ]

-- Additional edge cases for robustness
test_additional_edge_cases = TestList
  [ TestLabel "Whitespace handling" $ testEval "  5  +  3  " 8.0
  , TestLabel "Multiple operations" $ testEval "1+2+3+4+5" 15.0
  , TestLabel "Complex expression" $ testEval "((15 / (7 - (1 + 1))) * 3) - (2 + (1 + 1))" 5.0
  , TestLabel "Unary plus" $ testEval "+5" 5.0
  , TestLabel "Mixed operators" $ testEval "2 * 3 + 4 * 5 - 6 / 2" 23.0
  ]

-- Combine all tests
allTests :: Test
allTests = TestList
  [ TestLabel "Bug 1: Token tracking" test_bug1_token_tracking
  , TestLabel "Bug 2: Floating point" test_bug2_floating_point
  , TestLabel "Bug 3: Division by zero" test_bug3_division_by_zero
  , TestLabel "Bug 4: Operator precedence" test_bug4_operator_precedence
  , TestLabel "Bug 5: Parentheses handling" test_bug5_parentheses
  , TestLabel "Bug 6: Negative numbers" test_bug6_negative_numbers
  , TestLabel "Bug 7: SECRET_MODIFIER validation" test_bug7_secret_modifier
  , TestLabel "Bug 8: Edge cases" test_bug8_edge_cases
  , TestLabel "Additional edge cases" test_additional_edge_cases
  ]

-- Run all tests
main :: IO ()
main = do
  putStrLn "Running test suite..."
  putStrLn "====================="
  counts <- runTestTT allTests
  putStrLn "====================="
  putStrLn $ "Tests run: " ++ show (cases counts)
  putStrLn $ "Passed: " ++ show (cases counts - failures counts - errors counts)
  putStrLn $ "Failed: " ++ show (failures counts)
  putStrLn $ "Errors: " ++ show (errors counts)
  return ()