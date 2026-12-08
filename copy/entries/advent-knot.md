---
title: "Shift-Register Tape Scans: Tying the Knot on Advent of Code (Interactive)"
categories: Haskell
tags: advent of code, laziness
create-time: 2026/12/05 12:00:00
series: Advent of Code
identifier: advent-knot
slug: shift-register-tape-scans
css: /css/page/entry/knot.css
script: /purescript/knot.js
---

<!--
Writing tools (all figures share a synced Example/Input/Period store):

  Figures (Pandoc fenced divs):
    ::::: {#some-id .knot-figure}                  Fused mode (5-line pick, '!' conflict)
    ::::: {#some-id .knot-figure .knot-compare}    Shifted-input comparison mode
    ::::: {#some-id .knot-figure .knot-backfill}   Backfill-only mode (2-line pick)
    ::::: {#some-id .knot-figure .knot-tiler}      Brute-force findTilerWild enumerator

  Prose links that load an input/period into all figures:
    [`ab??????` at period 1](?input=ab??????&period=1){.loadknot}
    (Add #some-id if you also want a hash; URL ?input=...&period=... works on page load too.)

  Anchor links to figures:
    [the fused diagram](#knot-fused)

  Notes:
    - Valid input: 1-128 chars of [a-zA-Z0-9?], period 1..length(input).
    - Color tones in CSS: ?, !, r, g, y, b (other letters/digits render neutral).
-->

It is once again *[Advent of Code][aoc2026]* season, and the 2026 year is in
full swing!

[aoc2026]: https://adventofcode.com/2026

For those unfamiliar, Advent of Code is an annual holiday-themed coding
challenge with short whimsical coding puzzles that are often well-suited to
Haskell, and are usually simple enough that people like to discuss and share
and explore different and interesting ways to solve the same puzzle to see what
we can learn together.

I have have turned many of my solutions [into many blog posts][history] in the
past, and I also publish my raw solutions in an [Advent of Code
Megarepo][megarepo] and write short bite-sized [reflections][] every day, if
you'd like to follow along.

[history]: https://blog.jle.im/entries/tagged/advent-of-code.html
[megarepo]: https://github.com/mstksg/advent-of-code
[reflections]: https://github.com/mstksg/advent-of-code/wiki

This year, [Day 4][day4]'s (shortest repeating partial prefix) solution
admitted a neat solution via knot-tying to zip a list with its own _future_
self to build a chain that references itself. Knot-tying is maybe one of the
more "mystical" (or "wat"-inducing) techniques you encounter when learning
Haskell, but it is a actually a pretty common technique used to implement
dynamic programming and other self-referential algorithms. On first glance
usually reads quite bonkers and unhinged until you realize what is going on.
So, I'll explain the solution here, and also present some interactive
visualizations and animations to try to help explain it all in an intuitive
way.

[day4]: https://github.com/mstksg/advent-of-code/blob/main/reflections/2026/day04.md

If you like these interactive explorers, you might also enjoy my [Game of Life
Advent of Code][gol] post!

[gol]: https://blog.jle.im/entry/degenerate-hyper-dimensional-game-of-life.html

The Puzzle
----------

Given a string like `rgbrgbr`, we want to find the minimal string we need
that, when repeated, covers the original string. In this case, if we repeat
`rgb`, we recover the original string.

For the puzzle, the characters come from one of `roygbv`. So, a natural idea is
to just enumerate all of the possible strings of those characters and see which
one of those tiles the original string.

```haskell
allCandidates :: Int -> [String]
allCandidates n = [1..n] >>= \i -> replicateM i "roygbv"

findTiler :: String -> String
findTiler str =
      fromMaybe str
    . listToMaybe
    . filter (isPrefixOf str . cycle)
    $ allCandidates (length str)
```

This is short-circuiting and lazy: each candidate can be ruled out as soon as
its first mismatch hits, and we move on immediately.

All in all, this works if our strings are short, but for longer strings and
longer tiles, it is going to take a while.

For an extra complication, in the problem, there are wildcard tiles that can be
filled by anything: ie `rgb?g?`, can be tiled with `rgb`, because if we repeat
it:

```
target: rgb?g?
cycled: rgbrgb
        ^^^^^^
```

So we have to modify our equality predicate a bit:

```haskell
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

This is still not great when get get to longer strings.

::::: {#knot-tiler .knot-figure .knot-tiler}
Try [`rgb?g?`](?input=rgb?g?&period=3){.loadknot} to see `findTilerWild` hit `"rgb"` on candidate #64, or watch it stall on `?g?rgy?g?rgb`.
:::::

Note that ie if we are trying to hit `royg`, it is still going to try _all_ of
the `rrXX`, `ryXX`, `rgXX`, etc.; our comparison process short-circuits but the
candidate tree search does not prune.

Anyway it is clear this isn't going to work for the longer input in Part 2,
sooooo let's rethink.

Another Way
-----------

Well, one bad path from before gives us a hint: why try out anything that
doesn't already match a prefix of the target? In fact, why not just only try
out things that we know are prefixes? Then it is just a "shortest prefix that
tiles the string" thing.

For example, for `rgbrgbr`, we can try prefixes of 1, 2, 3...

```haskell
rgbrgbr
rrrrrrr
^

rgbrgbr
rgrgrgr
^^xxxxx

rgbrgbr
rgbrgbr
^^^....
```

So we can just iterate over every prefix and see if its cycling equals the
target string. We can use `inits xs` and `tails xs` to check each prefix and
suffix in order:

```haskell
ghci> splits xs = zip (inits xs) (tails xs)
ghci> splits "rgbrg"
[("","rgbrg"),("r","gbrg"),("rg","brg"),("rgb","br"),("rgbr","r"),("rgbrg","")]
```

So, we'll just search over each split until the first time the prefix can tile
the suffix.

```haskell
findPrefix :: String -> String
findPrefix str =
    maybe str fst
  . listToMaybe
  . filter (uncurry isPrefixOf)
  $ zip (inits xs) (tails xs)
```

We can expand this to our wildcard version...

```haskell
findPrefixWild :: String -> String
findPrefixWild str =
      maybe str fst
    . listToMaybe
    . filter (uncurry compatible)
    . drop 1
    $ zip (inits str) (tails str)
  where
    compatible _ suffix = and $ zipWith match suffix str
    match '?' _ = True    -- either side is a wildcard
    match _ '?' = True
    match a b   = a == b  -- both fixed, must match
```

However...this cannot work. Do you see why?

::::: {#knot-shift .knot-figure .knot-compare}
At period 3, every pair passes the wildcard check. The last pair is the
`b` at index 11 and the `?` at index 8.
:::::

In our new method, we assumed that any `?` in a prefix can be interpreted as a
wildcard whenever it repeats. However! The problem requires _concrete_
answers. And so each `?` in a prefix must be concretized in a consistent way.
For `?rg` in prefix 1, we cannot instantiate `?` as both `r` and `g`, so the
shortest prefix size is 3, the entire string itself. Every time a `?` in a
prefix repeats, it has to always be instantiated as the same color.

Tying the Knot
--------------

One thing wecan do is 

What if, when we get to index 11, we compare against the `y` we *already
filled in* at index 8? For any `?` in the suffix, we want to take the
character three places back in the *backfilled* string. Of course, that's
the very string we're trying to build. In Haskell we can go ahead and write
that down.

~~~haskell
match r p = r == '?' || p == '?' || r == p

goodPrefix prefix suffix = and (zipWith match suffix res)
  where
    res = prefix ++ zipWith pick suffix res
    pick '?' p = p
    pick r   _ = r
~~~

For period 3, we get `prefix` and `suffix` from `splitAt 3`. The first
`pick` reads `res[0]` and writes `res[3]`, because its result comes
*after* the prefix. The other `zipWith` lines up the same arguments to
check that they're compatible.

::::: {#knot-backfill .knot-figure .knot-backfill}
Follow the `y` from index 5 to index 8. The second `zipWith` checks it
against the `b` at index 11.
:::::

The two rows labeled `res` are two appearances of the same list. Start
with the `y` in the middle row at index 5 and follow the purple line down
to its other appearance. It's now directly below the `?` at index 8,
ready for `pick` to bring it back up. At index 11 we make the same trip
from index 8, and there's our `y` again. We didn't have to go back and
change the `?` in the prefix. Each position only needs to pass along what
we've learned so far.

This is where drawing it surprised me. Look at the last column. I had
drawn the `b` at the top and the `y` at the bottom to show what goes
into `pick`. Those are *also* the two things I need for the compatibility
check! So what if `pick 'b' 'y'` gave us a `!` right there in the list?

~~~haskell
goodPrefix :: String -> String -> Bool
goodPrefix prefix suffix = '!' `notElem` res
  where
    res = prefix ++ zipWith pick suffix res   -- recursively refer it itself
    pick '?' p = p -- backfill please
    pick r p
      | r == p = r -- consistent
      | p == '?' = r -- nothing to conflic with
      | otherwise = '!' -- conflict
~~~

::::: {#knot-fused .knot-figure}
At index 11, the `b` and the `y` together produce a `!` in `res`.

~~~
input       ?g?rgy?g?rgb
res         ?g?rgyrgyrg!
res shifted    ?g?rgyrgyrg!
~~~
:::::

And that's the whole check. The `!` has taken the place of the separate
comparison, and `notElem` only demands characters up through the first
`!` it finds. You can see that more clearly with `ab??????` and period 1
below. The figures show what the scan produces one character at a time.
They don't trace GHC's thunks.

The Prefix as a Delay
---------------------

So why does any of this work? If you follow the arrows starting at a cell
in `res` and trace where its value came from, every trip through the
feedback takes you *three indices to the left*. Eventually you get to the
prefix, where the values are already given. There's a circle in the
definition, but there isn't one in the dependency chain for any element.

We can pull that little pattern out of the puzzle. For a seed of length
*k*, the definition

~~~haskell
res = seed ++ zipWith f input res
~~~

gives us `res[i] = f input[i-k] res[i-k]` after the seed. The seed is a
delay of *k* positions in a feedback loop. With `seed = [0]` and
`f = (+)`, you get a running sum. With a longer seed, you get a separate
recurrence for each residue class modulo *k*. Take the seed away, and a
function that needs its feedback would ask for the very element it's
trying to produce.

::::: {#knot-playground .knot-figure .knot-playground}
Try `ab??????` at period 1 to see the early stop, or `???r???r???b` at
period 4 to follow a longer chain.
:::::

With the diagram focused, use Left/Right to step, Home/End to jump, or
Space to play and pause.

Anyway, I started drawing this because I wanted to see where the
backfilled characters came from. It was fun to get a smaller Haskell
program out of the picture, too.
