---
title: "Tying the Knot, Visually"
categories: Haskell
tags: advent of code, laziness
create-time: 2026/12/05 12:00:00
series: Advent of Code
identifier: tying-the-knot-visually
slug: tying-the-knot-visually
css: /css/page/entry/knot.css
script: /purescript/knot.js
---

<!--
Writing tools (all figures share a synced Example/Input/Period store):

  Figures (Pandoc fenced divs):
    ::::: {#some-id .knot-figure}                  Fused mode (5-line pick, '!' conflict)
    ::::: {#some-id .knot-figure .knot-compare}    Shifted-input comparison mode
    ::::: {#some-id .knot-figure .knot-backfill}   Backfill-only mode (2-line pick)

  Prose links that load an input/period into all figures:
    [`ab??????` at period 1](?input=ab??????&period=1){.loadknot}
    (Add #some-id if you also want a hash; URL ?input=...&period=... works on page load too.)

  Anchor links to figures:
    [the fused diagram](#knot-fused)

  Notes:
    - Valid input: 1-128 chars of [a-zA-Z0-9?], period 1..length(input).
    - Color tones in CSS: ?, !, r, g, y, b (other letters/digits render neutral).
-->


Another little Advent of Code post! Every so often one of the puzzles from
my [daily reflections][day4] gives me something I'd like to play with for a
bit longer. Day 4 gave me an excuse to tie a knot in Haskell, and I thought
it would be fun to draw it. The drawing ended up changing the solution.

[day4]: https://github.com/mstksg/advent-of-code/blob/main/reflections/2026/day04.md

A String That Repeats
---------------------

The question from the puzzle that we'll need is this. Given a string with
some missing characters, can we fill them in so it repeats with a given
period? For example, can we fill in `?g?rgy?g?rgb` with period 3?

Well, a string with period 3 has to agree with itself three characters
back. We can line up the string with a shifted copy and check each pair.
If either character is a `?`, the other character can fill it in. Seems
reasonable enough!

::::: {#knot-shift .knot-figure .knot-compare}
At period 3, every pair passes the wildcard check. The last pair is the
`b` at index 11 and the `?` at index 8.
:::::

Try stepping through the last few comparisons. At index 8, we can fill in
the `?` with the `y` from index 5. At index 11, we can fill in that same
`?` with a `b`. Oh! Each comparison has a perfectly good answer on its
own, and the two answers disagree on what goes at index 8.

Tying the Knot
--------------

What if, when we get to index 11, we compare against the `y` we *already
filled in* at index 8? For any `?` in the suffix, we want to take the
character three places back in the *backfilled* string. Of course, that's
the very string we're trying to build. In Haskell we can go ahead and write
that down.

~~~haskell
compatible r p = r == '?' || p == '?' || r == p

goodPrefix prefix suffix = and (zipWith compatible suffix res)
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
