{-# LANGUAGE TemplateHaskell #-}

module Main where

import Etna.Lib hiding (run)
import qualified Etna.Lib
import Case (Sexp (..), parseOne, render, showToCase)
import Data.List (isPrefixOf, lookup)
import Data.Maybe
import Strategy.Falsify as Falsify
import Strategy.FalsifyCBC as FalsifyCBC
import Strategy.FalsifyCBC2 as FalsifyCBC2
import Strategy.FalsifyCBC3 as FalsifyCBC3
import Strategy.FalsifyCBC4 as FalsifyCBC4
import Strategy.FalsifyGbE as FalsifyGbE
import Strategy.Hedgehog as Hedgehog
import Strategy.HedgehogCBC as HedgehogCBC
import Strategy.HedgehogCBC2 as HedgehogCBC2
import Strategy.HedgehogGbE as HedgehogGbE
import Strategy.Lean as Lean
import Strategy.LeanRev as LeanRev
import Strategy.Quick as Quick
import Strategy.QuickCBC as QuickCBC
import Strategy.QuickGbE as QuickGbE
import Strategy.Size as Size
import Strategy.Small as Small
import Strategy.SmallRev as SmallRev
import System.Environment (getArgs)

-- Naming convention for the BST strategies:
--   Quick / QuickCBC / QuickGbE         = QuickCheck + (Naive | CBC | GbE)
--   Hedgehog / HedgehogCBC / HedgehogGbE = Hedgehog   + (Naive | CBC | GbE)
--   Falsify / FalsifyCBC / FalsifyGbE    = Falsify    + (Naive | CBC | GbE)
--   Lean / LeanRev                       = LeanCheck enumeration (no shrink)
--   Small / SmallRev                     = SmallCheck enumeration (no shrink)
--   Size                                 = parameterised input-size sweep

-- Shadows Etna.Lib.run (which mkMain's generated main resolves to here):
-- every counterexample is normalized into one replayable case, in the same
-- s-expression form as etna.toml's witnesses and bst-serialized's inputs.
-- `show` renders tuples with commas and the empty tree as (E); Case.showToCase
-- converts both, so `etna experiment check`/`--crosscheck` can read the case
-- back through the workload's `test` capability. The *Rev strategies take
-- their input in Strategy.SpecRev's reversed component order, so their cases
-- are permuted back into the property's canonical order first.
run :: (String, String, String) -> Maybe Double -> IO Result -> IO ()
run info@(_, strategy, prop) timeout test =
  Etna.Lib.run info timeout (formatResult <$> test)
  where
    revOrder = strategy == "LeanRev" || strategy == "SmallRev"
    formatResult r@Result {counterexample = cex, pre_counterexample = pre}
      | null cex = r {pre_counterexample = fmt pre}
      | otherwise = r {counterexample = fmt cex, pre_counterexample = fmt pre}
      where
        fmt s
          | null s = s
          | revOrder, Just perm <- lookup (stripPropPrefix prop) revPerms = case parseOne (showToCase s) of
            Just (List xs) | length xs == length perm -> render (List [xs !! i | i <- perm])
            _ -> showToCase s
          | otherwise = showToCase s

    stripPropPrefix p
      | "prop_" `isPrefixOf` p = drop 5 p
      | otherwise = p

    -- Strategy.SpecRev runs each property over the reversed input order
    -- shown here; canonical order is the S.prop_* call's argument tuple,
    -- given as indices into the reversed case.
    revPerms :: [(String, [Int])]
    revPerms =
      [ ("InsertValid", [2, 0, 1]),
        ("DeleteValid", [1, 0]),
        ("UnionValid", [0, 1]),
        ("InsertPost", [3, 0, 1, 2]),
        ("DeletePost", [2, 0, 1]),
        ("UnionPost", [2, 1, 0]),
        ("InsertModel", [2, 0, 1]),
        ("DeleteModel", [1, 0]),
        ("UnionModel", [0, 1]),
        ("InsertInsert", [4, 0, 1, 2, 3]),
        ("InsertDelete", [3, 0, 1, 2]),
        ("InsertUnion", [2, 3, 0, 1]),
        ("DeleteInsert", [3, 0, 1, 2]),
        ("DeleteDelete", [2, 0, 1]),
        ("DeleteUnion", [1, 2, 0]),
        ("UnionDeleteInsert", [2, 3, 0, 1]),
        ("UnionUnionIdem", [0]),
        ("UnionUnionAssoc", [0, 1, 2])
      ]

$( mkMain
     ( return
         [ "Falsify",
           "FalsifyCBC",
           "FalsifyCBC2",
           "FalsifyCBC3",
           "FalsifyCBC4",
           "FalsifyGbE",
           "Hedgehog",
           "HedgehogCBC",
           "HedgehogCBC2",
           "HedgehogGbE",
           "Lean",
           "LeanRev",
           "Quick",
           "QuickCBC",
           "QuickGbE",
           "Size",
           "Small",
           "SmallRev"
         ]
     )
     (allProps "src/Spec.hs")
 )
