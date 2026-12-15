module Tiler
  ( TileCell
  , CandidateCheck
  , alphabet
  , firstMatch
  , checkCandidate
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as String
import Data.Traversable (traverse)

type TileCell =
  { target :: String
  , tile :: String
  , matched :: Boolean
  }

type CandidateCheck =
  { checks :: Array TileCell
  , matched :: Boolean
  }

-- | The letters `allCandidates` enumerates, in order.
alphabet :: String
alphabet = "roygbv"

-- | The candidate `findTilerWild` stops at, without enumerating: the shortest
-- | compatible tile length, with every slot the target leaves unconstrained
-- | filled by the alphabet's first letter. Nothing if no candidate matches.
firstMatch :: String -> Maybe String
firstMatch targetStr =
  if n == 0 then Nothing
  else Array.findMap tileOfLength (Array.range 1 n)
  where
  target = String.toCharArray targetStr
  n = Array.length target
  letters = String.toCharArray alphabet

  tileOfLength len = String.fromCharArray <$> traverse (slot len) (Array.range 0 (len - 1))

  slot len r = case Array.nub (Array.filter (_ /= '?') (residue len r)) of
    [] -> Array.head letters
    [ c ] -> if Array.elem c letters then Just c else Nothing
    _ -> Nothing

  residue len r =
    Array.mapMaybe (\k -> Array.index target (r + k * len))
      (Array.range 0 ((n - 1 - r) / len))

-- | Compare a candidate's cycle against the target, stopping at the first
-- | mismatch like `and $ zipWith match (cycle tile) str`.
checkCandidate :: String -> String -> CandidateCheck
checkCandidate targetStr cand = { checks, matched }
  where
  target = map String.singleton (String.toCharArray targetStr)
  targetLen = Array.length target
  candChars = map String.singleton (String.toCharArray cand)
  tileLen = Array.length candChars

  checks = checkAt 0 []

  matched = Array.length checks == targetLen && Array.all _.matched checks

  checkAt idx out = case Array.index target idx of
    Nothing -> out
    Just t -> case Array.index candChars (idx `mod` tileLen) of
      Nothing -> out
      Just c ->
        let
          ok = t == "?" || t == c
          next = Array.snoc out { target: t, tile: c, matched: ok }
        in
          if ok then checkAt (idx + 1) next else next
