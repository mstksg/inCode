module Tiler
  ( TileCell
  , CandidateStep
  , TilerResult
  , traceTiler
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as String

type TileCell =
  { target :: String
  , tile :: String
  , matched :: Boolean
  }

type CandidateStep =
  { number :: Int
  , candidate :: String
  , tileLength :: Int
  , checks :: Array TileCell
  , matched :: Boolean
  }

type TilerResult =
  { steps :: Array CandidateStep
  , found :: Boolean
  , truncated :: Boolean
  }

alphabet :: Array String
alphabet = [ "r", "o", "y", "g", "b", "v" ]

maxCandidates :: Int
maxCandidates = 300

traceTiler :: String -> TilerResult
traceTiler targetStr =
  go 1 1 [ "" ] []
  where
  target = map String.singleton (String.toCharArray targetStr)
  targetLen = Array.length target

  go :: Int -> Int -> Array String -> Array CandidateStep -> TilerResult
  go tileLen count prevLayer acc
    | targetLen == 0 = { steps: acc, found: false, truncated: false }
    | tileLen > targetLen = { steps: acc, found: false, truncated: false }
    | otherwise =
        let
          layer = do
            prefix <- prevLayer
            ch <- alphabet
            pure (prefix <> ch)
        in
          runLayer tileLen count layer layer acc

  runLayer :: Int -> Int -> Array String -> Array String -> Array CandidateStep -> TilerResult
  runLayer tileLen count fullLayer remaining acc = case Array.uncons remaining of
    Nothing -> go (tileLen + 1) count fullLayer acc
    Just { head: cand, tail }
      | count > maxCandidates -> { steps: acc, found: false, truncated: true }
      | otherwise ->
          let
            step = checkCandidate count tileLen cand
            nextAcc = Array.snoc acc step
          in
            if step.matched then
              { steps: nextAcc, found: true, truncated: false }
            else
              runLayer tileLen (count + 1) fullLayer tail nextAcc

  checkCandidate :: Int -> Int -> String -> CandidateStep
  checkCandidate number tileLen cand =
    { number
    , candidate: cand
    , tileLength: tileLen
    , checks
    , matched
    }
    where
    candChars = map String.singleton (String.toCharArray cand)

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
