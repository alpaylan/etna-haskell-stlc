{-# LANGUAGE TemplateHaskell #-}

module Main where

import Etna.Lib hiding (run)
import qualified Etna.Lib
import Case (showToCase)
import Data.List (lookup)
import Data.Maybe (fromJust)
import Strategy.Correct as Correct
import Strategy.Falsify as Falsify
import Strategy.Hedgehog as Hedgehog
import Strategy.Lean as Lean
import Strategy.LeanRev as LeanRev
import Strategy.Quick as Quick
import Strategy.Small as Small
import Strategy.SmallRev as SmallRev
import System.Environment (getArgs)

-- Shadows Etna.Lib.run (which mkMain's generated main resolves to here):
-- every counterexample is normalized into one replayable case, in the same
-- s-expression form as etna.toml's witnesses and stlc-serialized's inputs.
-- `show` renders the type TBool as (TBool), and a framework may report the
-- single expression argument as the one-element tuple (e); Case.showToCase
-- canonicalizes both, so `etna experiment check`/`--crosscheck` can read the
-- case back through the workload's `test` capability.
run :: (String, String, String) -> Maybe Double -> IO Result -> IO ()
run info timeout test =
  Etna.Lib.run info timeout (formatResult <$> test)
  where
    formatResult r@Result {counterexample = cex, pre_counterexample = pre}
      | null cex = r {pre_counterexample = fmt pre}
      | otherwise = r {counterexample = fmt cex, pre_counterexample = fmt pre}
      where
        fmt s
          | null s = s
          | otherwise = showToCase s

$( mkMain
     ( return
         [ "Correct",
           "Falsify",
           "Hedgehog",
           "Lean",
           "LeanRev",
           "Quick",
           "Small",
           "SmallRev"
         ]
     )
     (allProps "src/Spec.hs")
 )
