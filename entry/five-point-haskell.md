Five Point Haskell
==================

> Originally posted by [Justin Le](https://blog.jle.im/).
> [Read online!](https://blog.jle.im/entry/five-point-haskell.html)

Uhh I'm going to use this for planning. To make sure we don't accidentally use
the same example for all of them and we have enough to go around.

## Total Depravity

Idea: Any mistake/bug that could be made will eventually be made, don't trust
your mental modeling abilities

Theme: "Postmortems" of real world accidents, programming gore.

-   ID mixups (2022 Atlassian Outage)
-   Phantoms for environments (2017 Digital Ocean Outage)
-   Units (Mars Orbiter Failure)
-   Billion dollar problem --- sigil values
-   Use-after-free --- continuations, Acquire, ResourceT
-   Shotgun validation/parser inside database, accidentally save unvalidated
    data
-   Boolean blindness

## Unconditional Election

Idea: Parametrically polymorphic code will pre-destine what functions are
possible. Take advantage of it to enforce invariants and what you can write,
instead of using ie refinement types or postconditions.

Theme: Guessing game, what functions are allowed?

Be careful to not frame the programmer as the person who is electing the terms.
Frame it as the type system electing the valid terms

Give away your free will -- just be elective! constraint is liberation.

Oh that's the key: "Constraint is liberation"! it is not by works or foreseen
faith! the more you surrender....the safer you are! principle of least strength!
also can maybe combine with purity in multi-threaded. restrictions are better.

Principle of Least Strength

-   Parametric polymorphism --- guess the implementation
    -   `[Int] -> [Int]` vs `[a] -> [a]`
    -   Compare with refinement types
-   higher-kinded data, parametric over functors
-   Subtyping via parametric polymorphism
-   Phantoms + parametric polymoirphism, restrictions, ST trick
-   Princple of least strength, Monad vs Applicative
    -   typeclass-based limitation of functions

## Limited Atonement

Idea: Know precisely what each type proves, and do not mistake a limited proof
for universal safety. Type safety comes in successively stronger levels, each
establishing a particular proposition rather than making a value safe in every
possible sense.

Theme: "Seven Levels of Type Safety". Begin with a weak representation and
progress through semantic newtypes, smart constructors, validated types,
successive states, witnesses, and proofs. At every level, name both what has
become impossible and what remains outside the guarantee.

-   A guarantee need not prove everything in order to be real.
-   Each type-level guarantee is limited by the proposition it expresses.
-   `Text` -\> semantic `newtype` -\> smart-constructed value -\> validated
    value.
-   Lists -\> `NonEmpty`; unchecked indices -\> finite indices.
-   A record full of `Maybe` fields -\> explicit successive states.
-   Runtime state machine -\> state-indexed transitions and witnesses.
-   Structural validity vs semantic validity vs environmental or temporal facts.
-   Passing one boundary does not make a value universally "validated" or safe.

Joy: A limited guarantee can still be trusted completely. We can rest in the
specific claim a type establishes without requiring it to settle every other
question about the value.

Nuance: "Limited" does not mean defective or partially enforced. `NonEmpty a`
proves nonemptiness because that is the proposition it expresses; it says
nothing about sorting, uniqueness, authorization, freshness, or facts about the
outside world.

Analogy boundary: This is not an analogy between the programmer's judgment and
God's choice of whom to redeem. The Haskeller is not deciding what deserves
"atonement," and a type provides nothing analogous to salvation. The parallel is
only that limitation does not imply ineffectiveness: a formal proposition may be
narrow while remaining completely trustworthy within its actual scope.

Opposed programming heresy: all-or-nothing type safety --- either demanding that
a type prove everything before it counts as useful, or pretending that one
"validated" type has abolished every relevant way its value can be wrong.

## Irresistible Grace

Idea: Purity is not merely offered as a discipline. In ordinary safe Haskell, a
function that declares no effects cannot secretly perform IO. When an effectful
dependency enters, that truth irresistibly propagates through every caller that
depends on it.

Theme: The declaration is effectual. What the type declares pure, the language
keeps pure; callers may positively rely upon it.

-   Pure and effectful versions of the same apparent function signature.
-   Substitution, common-subexpression elimination, memoization, and sharing.
-   Laziness and freedom to choose evaluation order.
-   Deterministic testing without constructing a simulated world.
-   Parallel evaluation without hidden races caused by the pure code.
-   When a deep dependency gains `IO`, the truth propagates to its callers.
-   Haskell does not condemn effects; `IO` gives them an honest form.
-   Contrast with languages where purity is invisible in ordinary function types
    and survives only through programmer cooperation.

Joy: We do not have to trust the implementation author's discipline. We can rest
in the absence of hidden effects, reason locally, and refactor with confidence.
Compiler errors carry a newly introduced effect even to forgotten edges of the
call graph.

Nuance: Haskell does not force the whole program to be pure. It forces the
boundary to be truthful. This claim is about ordinary safe Haskell, not escape
hatches such as `unsafePerformIO`.

Analogy boundary: The language mechanically enforces a human-designed formal
distinction. It does not play the role of God, renew a human will, bestow
spiritual grace, or exercise divine judgment. The parallel is only between a
grace that accomplishes what it intends and a declaration of purity on which
callers can actually rely.

Opposed programming heresy: Optional Grace --- purity is merely a programmer's
intention and may be silently revoked without changing the declared interface.

## Perseverance of the Saints

Idea: Persistent data structures. Producing a new version does not destroy or
rewrite the old one. The old value perseveres, while the new value shares as
much of its structure as possible.

Theme: Start with lists and shared tails, then generalize to persistent maps,
sets, sequences, and tries.

``` haskell
xs = [2, 3, 4]
ys = 1 : xs
```

`xs` remains the same value, and `ys` reuses it rather than copying it.

-   New roots and shared immutable nodes instead of destructive update.
-   Old versions, snapshots, undo, speculative computation, and history.
-   Safe concurrent reading without defensive copies or locks around the data.
-   Structural sharing makes immutability practical rather than copy-heavy.
-   Laziness can share computations as well as already-constructed data.
-   Garbage collection removes unreachable versions; persistence does not mean
    retaining every historical value forever.

Joy: Nothing already entrusted to a caller can be changed behind its back. We
can move forward without destroying the past, experiment without losing the last
good state, and share without fear that a distant consumer will rewrite the
ground beneath us.

Nuance: Persistence does not mean that no bad successor can be created, nor that
every version remains reachable forever. It means that producing a successor
does not mutate its predecessor. Preservation still operates through concrete
means: immutable nodes, roots, sharing, and garbage collection.

Analogy boundary: Persistent data structures model only nondestructive
preservation of values. They do not model persons, salvation, sanctification, or
God's covenant faithfulness, and the runtime is not cast in God's preserving
role. The analogy chiefly concerns the joy of moving forward without losing what
was already securely possessed.

Opposed programming heresy: destructive succession --- the belief that creating
the next state requires overwriting the state that came before, so every
observer must preserve itself through copying, locking, or coordination.

## Three-Factor Lens for Every Point

Each post should do more than state a technical doctrine and argue that it is
correct. It should explicitly develop three aspects of its theological source:

1.  **Joy:** What peace, freedom, hope, gratitude, or confidence does the
    doctrine give the Christian, and what analogous joy does the programming
    principle give the programmer?
2.  **Nuance:** What common caricature does the doctrine reject? State the
    programming principle precisely enough that the analogy does not depend on
    that caricature.
3.  **Opposed error:** What historical theological error was the doctrine
    answering, and what corresponding *programming heresy* does the post reject?

"Programming heresy" is intentionally playful. Do not imply that the analogous
programming belief, or a present-day Christian tradition used for comparison, is
literally a damnable theological heresy.

## Series-Wide Theological Boundary

These posts compare limited structural and pastoral features of Reformed
doctrines with lessons from typed functional programming. Haskell is not God;
the compiler does not enact divine judgment; typechecking is not election,
righteousness, atonement, grace, or salvation; and encoding a human decision in
a type system does not elevate it to God's wisdom or authority.

The programming systems in these analogies are human-designed, fallible in
scope, and capable of proving only the formal claims they express. The "joys"
are analogous forms of relief, confidence, and freedom from carrying every
concern mentally, not equivalents of Christian assurance or hope. Whenever an
analogy suggests that a compiler occupies God's role, that human formal judgment
rivals God's judgment, or that technical correctness has moral or salvific
worth, the analogy has exceeded its purpose and must be rejected.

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

