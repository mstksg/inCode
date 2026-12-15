module Fibs
  ( FibStep
  , fibsClauses
  , traceFibs
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Knot (Clause)

-- | Evaluation of `fibs !! index`. For non-seed steps, `left` and `right` are
-- | `fibs !! (index - 2)` and `fibs !! (index - 1)` (read from `fibs` and
-- | `tail fibs` respectively).
type FibStep =
  { index :: Int
  , value :: Int
  , left :: Int
  , right :: Int
  , isSeed :: Boolean
  , rule :: String
  , equation :: String
  , status :: String
  }

fibsClauses :: Array Clause
fibsClauses =
  [ { rule: "seed1", line: "fibs = 1" }
  , { rule: "seed2", line: "     : 1" }
  , { rule: "zip", line: "     : zipWith (+) fibs (tail fibs)" }
  ]

traceFibs :: Int -> Array FibStep
traceFibs count = go (Array.take count [ seed 0 "seed1" "First", seed 1 "seed2" "Second" ])
  where
  seed :: Int -> String -> String -> FibStep
  seed index rule ordinal =
    { index
    , value: 1
    , left: 0
    , right: 0
    , isSeed: true
    , rule
    , equation: "fibs[" <> show index <> "] = 1"
    , status: "Index " <> show index <> ". " <> ordinal <> " seed value."
    }

  go :: Array FibStep -> Array FibStep
  go history =
    let
      index = Array.length history
    in
      case Array.index history (index - 2), Array.index history (index - 1) of
        Just l, Just r | index < count ->
          let
            value = l.value + r.value
          in
            go $ Array.snoc history
              { index
              , value
              , left: l.value
              , right: r.value
              , isSeed: false
              , rule: "zip"
              , equation: show l.value <> " + " <> show r.value <> " = " <> show value
              , status: "Index " <> show index <> ". Adds fibs[" <> show (index - 2) <> "] and fibs[" <> show (index - 1) <> "]."
              }
        _, _ -> history
