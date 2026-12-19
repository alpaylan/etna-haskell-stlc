-- | The `test` capability runner: replays cases through the properties.
--
-- Usage: stlc-serialized <inputs> <property>
--
-- `<inputs>` is the path of a file holding the inputs as one s-expression
-- list, `(s1 s2 ...)`, each element one case in the workload's own format
-- (the same form as etna.toml's `witnesses` and the strategies'
-- counterexamples). If the path does not exist, the argument itself is
-- taken as the s-expression text.
--
-- Runs the property over the cases in order, stopping at the first
-- failure, and prints one JSON result line on stdout:
--   {"status": "found_bug", "tests": N, "discarded": D, "time": "<n>ns",
--    "counterexample": "<the failing case>"}
--   {"status": "passed", "tests": N, "discarded": D, "time": "<n>ns"}
--
-- A case whose precondition doesn't hold counts as discarded.
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Case (Sexp (..), parseOne, render)
import Data.Aeson (encode, object, (.=))
import Data.Aeson.Types (Pair)
import qualified Data.ByteString.Lazy.Char8 as BLC
import Data.Char (isSpace)
import Data.List (isPrefixOf)
import Impl (Expr (..), Typ (..))
import Spec
import System.Clock (Clock (..), TimeSpec, diffTimeSpec, getTime, timeSpecAsNanoSecs)
import System.Directory (doesFileExist)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [inputs, property] -> do
      isFile <- doesFileExist inputs
      content <- if isFile then readFile inputs else pure inputs
      start <- getTime Monotonic
      case (parseOne content, lookup (stripProp property) mmap) of
        (_, Nothing) -> abort start ("unknown property: " ++ property)
        -- The inputs are one s-expression list, `(s1 s2 ...)`, whose
        -- elements are the cases.
        (Just (List cases), Just task) -> go start task 0 0 cases
        (Nothing, _) -> abort start ("could not parse the inputs as an s-expression list: " ++ content)
        (Just _, _) -> abort start ("the inputs are not an s-expression list: " ++ content)
    _ -> do
      hPutStrLn stderr "Usage: stlc-serialized <inputs> <property>"
      hPutStrLn stderr "Tests should be an s-expression that is a list of test cases."
      exitWith (ExitFailure 2)

-- Walk the cases in order, stopping at the first failing postcondition.
go :: TimeSpec -> (Sexp -> Either String (Bool, Bool)) -> Int -> Int -> [Sexp] -> IO ()
go start task !passed !discarded (sx : rest) =
  case task sx of
    Left err -> abort start err
    Right (pre, post)
      | not pre -> go start task passed (discarded + 1) rest
      | post -> go start task (passed + 1) discarded rest
      | otherwise -> do
          emit
            start
            [ "status" .= ("found_bug" :: String),
              "tests" .= (passed + discarded + 1),
              "discarded" .= discarded,
              "counterexample" .= render sx
            ]
          exitWith (ExitFailure 1)
go start _ !passed !discarded [] =
  emit
    start
    [ "status" .= ("passed" :: String),
      "tests" .= (passed + discarded),
      "discarded" .= discarded
    ]

abort :: TimeSpec -> String -> IO a
abort start err = do
  emit
    start
    [ "status" .= ("aborted" :: String),
      "error" .= err,
      "tests" .= (0 :: Int),
      "discarded" .= (0 :: Int)
    ]
  exitWith (ExitFailure 1)

emit :: TimeSpec -> [Pair] -> IO ()
emit start fields = do
  now <- getTime Monotonic
  let ns = timeSpecAsNanoSecs (diffTimeSpec now start)
  BLC.putStrLn (encode (object (fields ++ ["time" .= (show ns ++ "ns")])))

-- The task's property name, with the solve runner's `prop_` prefix if present.
stripProp :: String -> String
stripProp p
  | "prop_" `isPrefixOf` p = drop 5 p
  | otherwise = p

----------

-- | The input of a property, read from one case s-expression.
class CaseInput a where
  fromCase :: Sexp -> Either String a

instance CaseInput Typ where
  fromCase (Atom "TBool") = pure TBool
  -- `show` renders the type as (TBool).
  fromCase (List [Atom "TBool"]) = pure TBool
  fromCase (List [Atom "TFun", t1, t2]) = TFun <$> fromCase t1 <*> fromCase t2
  fromCase sx = Left ("not a type: " ++ render sx)

instance CaseInput Expr where
  fromCase (List [Atom "Var", n]) = Var <$> readInt n
  fromCase (List [Atom "Bool", Atom "#t"]) = pure (Bool True)
  fromCase (List [Atom "Bool", Atom "#f"]) = pure (Bool False)
  fromCase (List [Atom "Abs", t, e]) = Abs <$> fromCase t <*> fromCase e
  fromCase (List [Atom "App", e1, e2]) = App <$> fromCase e1 <*> fromCase e2
  -- A counterexample may come wrapped as the one-element argument tuple
  -- (e); a case is otherwise a bare expression.
  fromCase (List [x]) = fromCase x
  fromCase sx = Left ("not an expression: " ++ render sx)

readInt :: Sexp -> Either String Int
readInt (Atom s)
  | [(n, rest)] <- reads s,
    all isSpace rest = pure n
readInt sx = Left ("not an integer: " ++ render sx)

----------

-- | Each property's task, run over one case: (precondition, postcondition).
mmap :: [(String, Sexp -> Either String (Bool, Bool))]
mmap =
  [ entry "SinglePreserve" prop_SinglePreserve,
    entry "MultiPreserve" prop_MultiPreserve
  ]
  where
    entry :: CaseInput a => String -> (a -> (Bool, Bool)) -> (String, Sexp -> Either String (Bool, Bool))
    entry name prop = (name, \sx -> prop <$> fromCase sx)
