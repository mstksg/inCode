#!/usr/bin/env stack
-- stack --install-ghc runghc --resolver lts-22

import Control.Monad (replicateM)
import Data.List (inits, isPrefixOf, tails)
import Data.Maybe (fromMaybe, listToMaybe)

allCandidates :: Int -> [String]
allCandidates n = do
    i <- [1..n]
    replicateM i "roygbv"

findTiler :: String -> String
findTiler str =
      fromMaybe str
    . listToMaybe
    . filter (isPrefixOf str . cycle)
    $ allCandidates (length str)

findTilerWild :: String -> String
findTilerWild str =
      fromMaybe str
    . listToMaybe
    . filter compatible
    $ allCandidates (length str)
  where
    compatible tile = and $ zipWith match (cycle tile) str
    match t '?' = True    -- the reference is a wildcard
    match t r   = t == r  -- reference is fixed, must match

findPrefix :: String -> String
findPrefix str =
      maybe str fst
    . listToMaybe
    . filter (uncurry goodPrefix)
    . drop 1
    $ zip (inits str) (tails str)

goodPrefix :: String -> String -> Bool
goodPrefix prefix suffix = and $ zipWith (==) suffix res
  where
    res = prefix ++ suffix  -- the original string

findPrefixWild :: String -> String
findPrefixWild str =
      maybe str fst
    . listToMaybe
    . filter (uncurry goodPrefixWild)
    . drop 1
    $ zip (inits str) (tails str)

goodPrefixWild :: String -> String -> Bool
goodPrefixWild prefix suffix = and $ zipWith match suffix res
  where
    res = prefix ++ suffix
    match '?' _ = True    -- either side is a wildcard
    match _ '?' = True
    match a b   = a == b  -- both fixed, must match

goodPrefixKnot :: String -> String -> Bool
goodPrefixKnot prefix suffix = and $ zipWith match suffix res
  where
    -- zip the pick with the lagged self
    res = prefix ++ zipWith pick suffix res
    pick '?' p = p  -- use the lagged picked version
    pick r   _ = r  -- otherwise keep as-is

match :: Char -> Char -> Bool
match '?' _ = True    -- either side is a wildcard
match _ '?' = True
match a b   = a == b  -- both fixed, must match

goodPrefixFinal :: String -> String -> Bool
goodPrefixFinal prefix suffix = '!' `notElem` res
  where
    -- zip the pick with the lagged self
    res = prefix ++ zipWith pick suffix res
    pick '?' p = p -- use the lagged pick version
    pick r p
      | r == p = r -- consistent
      | p == '?' = r -- nothing to conflict with
      | otherwise = '!' -- conflict

-- | Search every split with a given prefix check
findPrefixWith :: (String -> String -> Bool) -> String -> String
findPrefixWith good str =
      maybe str fst
    . listToMaybe
    . filter (uncurry good)
    . drop 1
    $ zip (inits str) (tails str)

main :: IO ()
main = do
    print $ findTiler "rgbrgbr"                           -- "rgb"
    print $ findTilerWild "rgb?g?"                        -- "rgb"
    print $ findPrefix "rgbrgbr"                          -- "rgb"
    print $ findPrefixWild "b?bgb?br"                     -- "b?" (wrong!)
    print $ findPrefixWith goodPrefixKnot "b?bgb?br"      -- "b?bgb?"
    print $ findPrefixWith goodPrefixFinal "b?bgb?br"     -- "b?bgb?"
    print $ findPrefixWith goodPrefixFinal "?g?rgy?g?rgb" -- "?g?rgy?g?"
    print $ findPrefixWith goodPrefixFinal "?g?rgy?g?rgy" -- "?g?"
