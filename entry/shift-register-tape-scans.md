Shift-Register Tape Scans: Tying the Knot on Advent of Code (Interactive)
=========================================================================

> Originally posted by [Justin Le](https://blog.jle.im/) on December 15, 2026.
> [Read online!](https://blog.jle.im/entry/shift-register-tape-scans.html)

*[Advent of Code](https://adventofcode.com/2026)* 2026 just wrapped up! Did you
all have fun this year?

For those unfamiliar, Advent of Code is an annual holiday-themed coding
challenge with short whimsical coding puzzles that are often well-suited to
Haskell, and are usually simple enough that people like to discuss and share and
explore different and interesting ways to solve the same puzzle to see what we
can learn together.

I have have turned many of my solutions [into many blog
posts](https://blog.jle.im/entries/tagged/advent-of-code.html) in the past, and
I also publish my raw solutions in an [Advent of Code
Megarepo](https://github.com/mstksg/advent-of-code) and write short bite-sized
[reflections](https://github.com/mstksg/advent-of-code/wiki) every day, if you'd
like to follow along.

This year, [Day
4](https://github.com/mstksg/advent-of-code/blob/main/reflections/2026/day04.md)'s
(shortest repeating partial prefix) solution admitted a neat solution via
knot-tying to zip a list with its own *future* self to build a chain that
references itself. Knot-tying is maybe one of the more "mystical" (or
"wat"-inducing) techniques you encounter when learning Haskell, but it is a
actually a pretty common technique used to implement So, I'll explain a solution
here, and also present some interactive visualizations and animations to try to
help explain it all in an intuitive way.

## The Puzzle

Given a string like `rgbrgbr`, we want to find the minimal string we need that,
when repeated, covers the original string. In this case, if we repeat `rgb`, we
recover the original string. For an extra complication, there are wildcard
characters that can be filled by anything: ie `rgb?g?`, can be tiled with `rgb`,
because if we repeat it we get:

    target: rgb?g?
    cycled: rgbrgb
            ^^^^^^

For the puzzle, the characters come from one of `roygbv`. So, a natural idea is
to just enumerate all of the possible strings of those characters and see which
one of those tiles the original string.

``` haskell
-- source: https://github.com/mstksg/inCode/tree/master/code-samples/misc/advent-knot.hs#L8-L18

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
```

This is short-circuiting and lazy: each candidate can be ruled out as soon as
its first mismatch hits, and we move on immediately.

To account for wildcards, we just need to modify our equality predicate a bit:

``` haskell
-- source: https://github.com/mstksg/inCode/tree/master/code-samples/misc/advent-knot.hs#L20-L29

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
```

Yeah, this is....not that great when we have larger strings. Try to play around
with the performance on strings of different lengths, like
[`rgb?g?`](?input=rgb?g?&period=3#knot-tiler){.loadknot} for the easy case, or
[`?g?rgy?g?rgb`](?input=?g?rgy?g?rgb&period=3#knot-tiler){.loadknot} for a hard
one (see how long it has to search for?).

::: {#knot-tiler .knot-figure .knot-tiler}
:::

Note that ie if we are trying to hit `royg`, it is still going to try *all* 36
of the `rrXX` candidates, even though none of them start with `ro`; our
comparison process short-circuits within each trial, but the candidate tree
search does not prune.

This solution incidentally *does* work for Part 1 of the challenge with only
short strings, but this isn't going to work for the longer input in Part 2,
sooooo let's rethink.

## Another Way

From observing the demo, we can see that there is a catastrophic failure mode:
we don't not prune the entire tree of possible candidates even if we know they
will all be duds. Even if we knew all of `rrXX` will fail (because ie, the
string starts with `ro`), our previous solution doesn't prune that tree and
tries them all.

But, this sort of points to an idea for an optimization: there is on reason to
try out anything that doesn't already match a prefix of the *target*. So, why
not use the prefix as the starting point of our comparison?

The entire puzzle is *really* checking for *periodicity*, so we only need to
compare the string against its lagged self. If lagging the string by `3` gives
you the same string, then the string repeats with period `3`.

For example, for `rgbrgbr`, we can try lags of 1, 2, 3...

    try suffix after dropping 1
    r|gbrgbr    <- original string
     |rgbrgbr   <- lagged string, lag 1
     |xxxxxx    <- fail

    try suffix after dropping 2
    rg|brgbr    <- original string
      |rgbrgbr  <- lagged string, lag 2
      |xxxxx    <- fail

    try suffix after dropping 3
    rgb|rgbr    <- original string
       |rgbrgbr <- lagged string, lag 3
       |^^^^    <- success!

So we can just iterate over every *suffix* and see if it equals the target
string up until its end. We can use `inits xs` and `tails xs` to check each
prefix and suffix in order:

``` haskell
ghci> splits xs = zip (inits xs) (tails xs)
ghci> splits "rgbrg"
[("","rgbrg"),("r","gbrg"),("rg","brg"),("rgb","rg"),("rgbr","g"),("rgbrg","")]
```

So, we'll just search over each split until the first time lagged `tails xs`
equals the original string up until its end.

``` haskell
-- source: https://github.com/mstksg/inCode/tree/master/code-samples/misc/advent-knot.hs#L31-L42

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
```

We can expand this account for wildcards...

``` haskell
-- source: https://github.com/mstksg/inCode/tree/master/code-samples/misc/advent-knot.hs#L44-L58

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
```

::: {#knot-shift .knot-figure .knot-compare}
In [the default example](?input=?g?rgy?g?rgb&period=3#knot-shift){.loadknot} at
period 3, the last pair compared is the `b` at index 11 and the `?` at index 8.
:::

You can step through [lag 1](?input=rgbrgbr&period=1#knot-shift){.loadknot},
[lag 2](?input=rgbrgbr&period=2#knot-shift){.loadknot}, and [lag
3](?input=rgbrgbr&period=3#knot-shift){.loadknot} to see the solver in action.

We need to have wildcards work on either side work too: [`rgb?g?` at period
3](?input=rgb?g?&period=3#knot-shift){.loadknot} finds the answer, and so does
[`rg?rgy` at period 3](?input=rg?rgy&period=3#knot-shift){.loadknot}, where the
`?` at index 2 lines up with the `y` at index 5.

Wow! This is clean. But...it's incorrect. Do you see why? Try loading
[`b?bgb?br` at period 2](?input=b?bgb?br&period=2#knot-shift){.loadknot} there
and see:

    b?|bgb?br
       b?bgb?br
       ^^^^^?       <- false positive

The new method is too lenient: the `?` at index 5 is constrained to be a `g` (to
match index 3), so the `r` at index 7 should trigger a failure. But the check
can only ever compare `r` vs `?`, not the `g` we know it to be.

Some other counter-examples where this gives a false positive are [`r?g` at
period 1](?input=r?g&period=1#knot-shift){.loadknot}, where the `?` gets
compared against the `r` on one side and the `g` on the other, so the `r` and
`g` themselves are never compared together. Also check out [`rgb?g?g` at period
3](?input=rgb?g?g&period=3#knot-shift){.loadknot}, where adding an extra `g` to
a true positive turns things into a false positive. Yikes.

## Tying the Knot

What we really want to do is to "fill in" the future `?`s with what they were
filled in the last time they were encountered. Here, `G` will represent the
filled in versions.

    b?|bgbGbr
       b?bgbGbr
       ^^^^^x

After seeing `g`/`?`, the next time we hit a `?`, we can fill it in with the
letter from two characters back (lag 2)

This interplay is a little interesting...as we unfold, we fill in, and as we see
future `?`s, we fill in based on the values we filled in recently.

This might sound familiar -- it's how the classic
`fibs = 1 : 1 : zipWith (+) fibs (tail fibs)` trick works:

``` haskell
ghci> let fibs = 1 : 1 : zipWith (+) fibs (tail fibs)
ghci> take 10 fibs
[1,1,2,3,5,8,13,21,34,55]
```

We can visualize this by imagining the zip of fibs against two aliases of
itself:

::: {#knot-fibs .knot-figure .knot-fibs}
:::

This is a clear pattern for us to follow: we can refer to the previously
generated elements as we generate new ones and use our previously computed
values by using `zip` against self-lagged versions.

### Circling the Solution

In the same way, our case here is a good candidate knot-tying while unfolding
the list, generating new items by zipping with yourself:

``` haskell
-- source: https://github.com/mstksg/inCode/tree/master/code-samples/misc/advent-knot.hs#L60-L71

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
```

::: {#knot-backfill .knot-figure .knot-backfill}
In [this example](?input=?g?rgy?g?rgb&period=3#knot-backfill){.loadknot}, follow
the `y` from index 5 to index 8. `zipWith match` will pit it against the `b` at
index 11.
:::

Try the [`b?bgb?br` example](?input=b?bgb?br&period=2#knot-backfill){.loadknot}
from above, or [`r?g????????b` at period
3](?input=r?g????????b&period=3#knot-backfill){.loadknot} to watch a single `g`
jump forward twice before it finally collides with the `b`!

We can actually simplify this a little more...if you play around with the runner
above, you can see that `pick` has enough information to declare the mismatch
immediately. We can substitute a sentinel value like `!` and our final check is
if any conflict markers `!` exist:

``` haskell
-- source: https://github.com/mstksg/inCode/tree/master/code-samples/misc/advent-knot.hs#L73-L82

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
```

Because of short-circuiting, this still quits as soon as we find the first
conflict.

::: {#knot-fused .knot-figure}
In [the default example](?input=?g?rgy?g?rgb&period=3#knot-fused){.loadknot}, at
index 11, the `b` and the `y` together produce a `!` in `res`.

    input       ?g?|rgy?g?rgb
    res         ?g?|rgyrgyrg!
    res shifted    |?g?rgyrgyrg!
:::

Try something like [`ab??????`](?input=ab??????&period=1#knot-fused){.loadknot},
or [`?g?rgy?g?rgy`](?input=?g?rgy?g?rgy&period=3#knot-fused){.loadknot} (which
passes), and other interesting examples...try to break it!

Is there a take-away? If you want to generate something that refers to earlier
versions of itself, reach for `zipWith` and some `drop`/`tails` delay!

Anyway, as always, have a great holiday season and merry Christmas. If you do
try to work through Advent of Code this year, let me know on
[twitter](https://twitter.com/mstk "Twitter") (I'm *@mstk*) and join us at the
libera chat `#adventofcode` channel. I will be posting my 12-day summary and
reflections soon to this blog too once I clean them all up. You can also check
out my [solutions repo for all years I've participated
in](https://github.com/mstksg/advent-of-code).

If you like these interactive explorers, you might also enjoy my [Game of Life
Advent of
Code](https://blog.jle.im/entry/degenerate-hyper-dimensional-game-of-life.html)
post!

Until next time, happy Haskelling!

--------------------------------------------------------------------------------

Hi, thanks for reading! You can reach me via email at <justin@jle.im>, or at
twitter at [\@mstk](https://twitter.com/mstk)! This post and all others are
published under the [CC-BY-NC-ND
3.0](https://creativecommons.org/licenses/by-nc-nd/3.0/) license. Corrections
and edits via pull request are welcome and encouraged at [the source
repository](https://github.com/mstksg/inCode).

If you feel inclined, or this post was particularly helpful for you, why not
consider [supporting me on Patreon](https://www.patreon.com/justinle/overview),
or a [BTC donation](bitcoin:3D7rmAYgbDnp4gp4rf22THsGt74fNucPDU)? :)

