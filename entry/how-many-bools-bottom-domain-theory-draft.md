How Many Bools Are There? Bottom, Domain Theory, and the Topology of Pattern
Matching
=====================================================================================

> Originally posted by [Justin Le](https://blog.jle.im/).
> [Read online!](https://blog.jle.im/entry/how-many-bools-bottom-domain-theory-draft.html)

Every once in a while I run into a situation where someone is trying to reason
about Haskell values by counting constructors, and then `undefined` shows up and
ruins everyone's day.

This happens in a few different disguises. Sometimes it's a question about
whether `(undefined, undefined)` is the same thing as `undefined`. Sometimes
it's a question about why a `case` statement evaluates something that "only has
one possible constructor". Sometimes it's a question about why `newtype` and
`data` behave differently around bottoms. Sometimes it's just the old Haskeller
party trick of putting `undefined` somewhere and seeing whether GHC steps on it.

I think there is a good mental model that ties these all together:

> Haskell evaluation is the process of revealing constructors.

This is not the whole story of Haskell evaluation, of course. It is not a formal
operational semantics, and it will not tell you everything GHC's optimizer is
allowed to do. But it is the model that I reach for when I want to understand
strictness, lazy patterns, `seq`, bottoms, and why domain theory is actually
saying something concrete about the code we write.

And, in the end, it leads to one of my favorite little facts about Haskell: the
things we can observe by pattern matching are exactly the open sets of the Scott
topology. This is not an exotic extra fact stapled onto Haskell. It is what you
get if you keep asking, very stubbornly, what a pattern match can actually know.

## Haskell Evaluation as Constructor Evidence

### Bottom as a Probe

Let's use `undefined` as our main tool for investigation.

This is a common trick when talking about evaluation in Haskell. Because:

``` haskell
undefined :: a
```

can be used at any type, and because trying to evaluate it immediately fails, we
can place it somewhere in a data structure and ask whether a given function ever
evaluates that part.

For example:

``` haskell
ghci> take 3 (1 : 2 : 3 : repeat undefined)
[1,2,3]

ghci> length [undefined, undefined]
2
```

`take 3` only needs enough of the list to produce three elements. `length` only
needs the list spine. Neither one needs to evaluate the bottom elements in these
examples.

But:

``` haskell
ghci> sum [1,2,undefined,100]
*** Exception: Prelude.undefined
```

because `sum` does need the actual numbers.

You can think of `undefined` as a little trap we place into our program. If the
trap goes off, we learned that the expression demanded that part of the value.
If it does not go off, we learned that the expression got its answer without
demanding that part.

This framing is already enough to explain a lot of things that otherwise feel
like special cases.

For example, compare:

``` haskell
let (x, y) = undefined
in  True
```

with:

``` haskell
case undefined of
  (x, y) -> True
```

The first returns `True`. The second explodes.

In my mind, the difference is:

1.  `let` is aliasing.
2.  `case` is control flow.

The `let` version does not need to decide anything. It says that if the body
ever asks for `x` or `y`, here is where those names come from. But the body does
not ask, so nothing happens.

The `case` version does need to decide something. It has to answer the question:
was this value made with the pair constructor? And if the scrutinee is
`undefined`, the answer never arrives.

This is the first place where I think the "revealing constructors" model earns
its keep. Pattern matching is not just binding names. Pattern matching is asking
for evidence that a constructor was produced.

### One Constructor is Still a Constructor

The tuple example can feel a little silly at first, because pairs only have one
constructor.

For `Either`, everyone accepts this:

``` haskell
case undefined of
  Left  x -> False
  Right y -> True
```

Of course that has to evaluate the scrutinee. It has to decide whether it is
`Left` or `Right`.

But:

``` haskell
case undefined of
  (x, y) -> True
```

also evaluates the scrutinee, even though there is only one pair constructor.

Why? Because the question is not "which of the many pair constructors is this?"
The question is "was this value made with the pair constructor at all?"

There are multiple ways to have a Haskell computation of type `(Int, Bool)` that
do not reveal the pair constructor:

``` haskell
undefined :: (Int, Bool)

error "oh no" :: (Int, Bool)

let x = x in x :: (Int, Bool)
```

And there are computations that do reveal the pair constructor while leaving the
fields unrevealed:

``` haskell
(undefined, undefined) :: (Int, Bool)
```

These are not the same thing.

``` haskell
undefined              :: (Int, Bool)
(undefined, undefined) :: (Int, Bool)
```

The first one has not revealed a pair. The second one has revealed a pair, but
both fields are still traps.

So:

``` haskell
case undefined of
  (x, y) -> True
```

fails, while:

``` haskell
case (undefined, undefined) of
  (x, y) -> True
```

returns `True`.

This is the reason I don't like saying that laziness means "things are evaluated
later" and stopping there. That is not wrong, but it misses the structure.
Laziness lets us have partial information about a value. We might know that a
value is a pair without knowing either field. We might know that a list has a
cons cell without knowing its head. We might know that a value is `Left` without
knowing the value inside the `Left`.

### The Constructors and the Fields

Let's make the counting problem explicit.

If we write:

``` haskell
data Unit = Unit
```

then, in ordinary algebraic data type counting, there is one value:

``` haskell
Unit
```

But in Haskell, we also have computations that do not produce that value:

``` haskell
undefined :: Unit
```

Denotationally, we call this bottom:

``` haskell
_|_
```

So, if we are counting semantic points in the Haskell domain, `Unit` looks like:

``` haskell
Unit
_|_
```

For:

``` haskell
data Bool = False | True
```

ordinary constructor-counting gives us:

``` haskell
False
True
```

but the Haskell domain gives us:

``` haskell
False
True
_|_
```

This is the part where it is important not to get sloppy with language. `Bool`
does not have three constructors. It has two constructors. But computations of
type `Bool` have three possible denotations in this model: they can produce
`False`, produce `True`, or fail to produce either.

Now consider:

``` haskell
(Bool, Unit)
```

If `Bool` has three domain points and `Unit` has two, then there are six
pair-shaped points:

``` haskell
(False, Unit)
(False, _|_)
(True,  Unit)
(True,  _|_)
(_|_,   Unit)
(_|_,   _|_)
```

But there is also:

``` haskell
_|_ :: (Bool, Unit)
```

So the domain has seven points. Six of them have revealed the pair constructor.
One of them has not.

This is the first place where ordinary type algebra and domain theory visibly
diverge. In ordinary algebra, products multiply and sums add. In domain theory,
we also track the ways a computation can reveal only part of the constructor
structure.

### The Usual Evaluation Knobs

Once you have this mental model, a lot of Haskell's evaluation tools are just
different ways to move constructor demands around.

`seq` demands the outer constructor of its first argument:

``` haskell
seq :: a -> b -> b
```

Semantically, you can think:

``` haskell
seq _|_ x = _|_
seq _   x = x
```

But the `_` in the second line is doing a lot of work. It means that `seq` only
evaluates to weak head normal form. It reveals the outer constructor, not
necessarily the fields.

If `seq` were specialized to a few types, it would look something like:

``` haskell
seq False x = x
seq True  x = x

seq () x = x

seq (Left _)  x = x
seq (Right _) x = x

seq []    x = x
seq (_:_) x = x
```

Bang patterns are a way to put the same demand on a function argument:

``` haskell
f !x = 3
```

means:

``` haskell
f x = seq x 3
```

`evaluate` puts that demand in `IO`:

``` haskell
evaluate :: a -> IO a
```

So:

``` haskell
pure (undefined :: Int)
```

is an `IO Int` action that returns a bottom `Int`.

But:

``` haskell
evaluate (undefined :: Int)
```

is an `IO Int` action that throws while the action is being sequenced.

Strict fields attach the demand to a constructor:

``` haskell
data MyType = Foo !Int Bool | Bar String
```

To reveal `Foo`, we must reveal the `Int` field. So `Foo _|_ True` does not
exist as a separate semantic point in the way that `Foo 3 _|_` does.

Lazy patterns move in the other direction:

``` haskell
foo ~(x, y) = ...
```

This does not immediately ask whether the argument was made with the pair
constructor. It takes the branch now, and the actual pair demand is delayed
until `x` or `y` is demanded.

I find this much easier to keep straight than memorizing a list of special
features. The question is always: where are we demanding evidence of a
constructor?

## Counting Domains

### Bottom is not Null

Another trap is to compare bottom to `null`.

I don't think this is a very useful comparison. `null` is an in-band value. You
can check for it. It carries information: "there is no object here".

Bottom is not information. Bottom is the failure to obtain information.

This is why ordinary pure Haskell does not have:

``` haskell
isBottom :: a -> Bool
```

If `isBottom undefined` returned `True`, then it would have returned a real
constructor without obtaining a constructor from its argument. But if a function
can return a real answer without asking anything about its argument, then it is
ignoring its argument. And if it is ignoring its argument, it has to return the
same answer for everything.

There are operational tricks involving exceptions and unsafe things, and they
can be useful for debugging. But those are not pure observations of Haskell
values.

This is also why these are different:

``` haskell
error "hello" :: a
fail "hello"  :: IO a
```

`error "hello"` is bottom. It is a computation that does not produce an `a`.

`fail "hello"` is an `IO` action. It is a value describing an effectful
computation, and that action can be sequenced, handled, or passed around.

And this is why asking which error message "really" happens here is not a
denotational question:

``` haskell
error "FIRST" + error "SECOND"
```

Both sides are bottom. GHC might choose different evaluation orders depending on
the surrounding code and optimizations, and the pure meaning has not changed.

### When Isomorphic Types Stop Being the Same

There is a classic type algebra fact:

``` haskell
Bool
```

and:

``` haskell
Either () ()
```

are isomorphic. Both are a choice between two cases.

Ignoring bottoms, the conversion is completely straightforward:

``` haskell
toEither :: Bool -> Either () ()
toEither False = Left ()
toEither True  = Right ()

toBool :: Either () () -> Bool
toBool (Left  ()) = False
toBool (Right ()) = True
```

But as Haskell domains, they do not have the same shape.

For `Bool`, we have:

``` haskell
False
True
_|_
```

For `Either () ()`, we have:

``` haskell
Left ()
Left _|_
Right ()
Right _|_
_|_
```

`Left _|_` is different from `_|_`, because `Left _|_` has revealed the `Left`
constructor. It just has not revealed the field.

The same issue shows up with wrappers:

``` haskell
data IdentityData a = IdentityData a
```

For `IdentityData Bool`, there are these points:

``` haskell
IdentityData False
IdentityData True
IdentityData _|_
_|_
```

The lazy `data` constructor adds an observable layer. We can reveal the wrapper
without revealing the wrapped value.

But:

``` haskell
newtype Identity a = Identity a
```

does not add a new observable layer in the same way. The `newtype` constructor
is erased, and `Identity _|_` is not distinguishable from `_|_`.

Strict fields change the shape again:

``` haskell
data StrictIdentity a = StrictIdentity !a
```

Here, to reveal `StrictIdentity`, we must reveal the field. So the "wrapper
around bottom" point disappears.

This is where the issue stops being a fun counting exercise and starts affecting
laws.

Consider:

``` haskell
data SBox a = SBox !a

instance Functor SBox where
  fmap f (SBox a) = SBox (f a)
```

This looks like the only possible `Functor` instance.

But take:

``` haskell
g :: Int -> Int
g = undefined

f :: Int -> Int
f = const 1
```

Then:

``` haskell
fmap f (fmap g (SBox 3))
```

is bottom, because the inner `fmap` tries to build:

``` haskell
SBox (g 3)
```

and the strict field forces `g 3`.

But:

``` haskell
fmap (f . g) (SBox 3)
```

can produce:

``` haskell
SBox 1
```

because `f = const 1`, so `g 3` is never needed.

So the ordinary type shape suggests that the instance should work, but the
domain shape shows that it violates functor composition.

## The Domain-Theoretic View

### Definedness

Domain theory does not just add bottom to every type and then count again. It
also orders values by how much information they contain.

For `Unit`, we have:

``` text
Unit
 |
_|_
```

For `Bool`, we have:

``` text
False   True
   \   /
    _|_
```

`False` and `True` are not ordered relative to each other. Neither one is a more
defined version of the other. They are different complete answers.

For `(Bool, Unit)`, the ordering is:

``` text
     (False,Unit)       (True,Unit)
         |    \          /    |
         |     \        /     |
   (False,_|_)  \      /  (True,_|_)
          \      \    /      /
           \   (_|_,Unit)   /
            \      |       /
              (_|_,_|_)
                  |
                 _|_
```

Moving upward means revealing more information.

This ordering rules out some tempting imaginary functions. For example, this
function exists:

``` haskell
f :: Bool -> Unit
f _ = Unit
```

It maps:

``` haskell
_|_   -> Unit
False -> Unit
True  -> Unit
```

But this function does not exist in ordinary Haskell:

``` haskell
f _|_   = Unit
f False = _|_
f True  = _|_
```

Why not?

Because:

``` haskell
_|_ <= False
```

and real Haskell functions preserve definedness. If:

``` haskell
x <= y
```

then:

``` haskell
f x <= f y
```

But the fake function would require:

``` haskell
Unit <= _|_
```

which is backwards.

This property is called monotonicity. It is another way of saying that a
function cannot punish you for giving it more information. If it can produce a
constructor from less information, then giving it more information cannot make
it produce less.

### Least Fixed Points

This ordering also gives a way to understand recursion.

Haskell has:

``` haskell
fix :: (a -> a) -> a
```

with:

``` haskell
fix f = f (fix f)
```

So what is:

``` haskell
fix (\x -> x * x)
```

In ordinary arithmetic, both `0` and `1` are fixed points of `\x -> x * x`. But
Haskell chooses the least fixed point in the domain ordering.

And bottom is already a fixed point:

``` haskell
_|_ * _|_ = _|_
```

So:

``` haskell
fix (\x -> x * x) = _|_
```

But the least fixed point is not always bottom.

For:

``` haskell
fix ('a':)
```

we are looking for a value `xs` such that:

``` haskell
xs = 'a' : xs
```

Starting from bottom and repeatedly applying the function gives:

``` haskell
_|_
'a' : _|_
'a' : 'a' : _|_
'a' : 'a' : 'a' : _|_
...
```

The limit of this chain is:

``` haskell
repeat 'a'
```

So recursive definitions are interpreted as least fixed points: start with no
information, repeatedly apply the equation, and take the least value that
satisfies it.

## Pattern Matching as Observation

### Constructors as Eliminators

So far we have been talking about constructors as things that are revealed by
evaluation. But there is another way to look at the same structure: a value is
also known by how it is eliminated.

For `Bool`, the eliminator is:

``` haskell
bool :: a -> a -> Bool -> a
```

Give it one result for `False`, one result for `True`, and a `Bool`, and it
chooses the appropriate branch.

Scott encoding represents a value directly by this branching behavior:

``` haskell
newtype SBool =
  SBool { runSBool :: forall r. r -> r -> r }
```

with:

``` haskell
sFalse :: SBool
sFalse = SBool \f _t -> f

sTrue :: SBool
sTrue = SBool \_f t -> t
```

For `Maybe a`, the Scott-encoded shape is:

``` haskell
forall r. r -> (a -> r) -> r
```

Give it the result for `Nothing`, give it the branch for `Just`, and it chooses.

This is a useful perspective because it puts pattern matching at the center.
Constructors are not just ways to build values; they are also the information
that determines which eliminator branch runs.

But Haskell adds the same prior question as before:

``` haskell
case x of
  False -> ...
  True  -> ...
```

Does `x` ever reveal enough constructor information to choose a branch?

If `x` is bottom, then no. The eliminator does not pick `False` and it does not
pick `True`. It never gets to pick anything.

### The Topology of Pattern Matching

Now we can ask a slightly different question.

Instead of asking how many values are in the `Bool` domain, ask which subsets of
that domain can be recognized by pattern matching.

The domain has three points:

``` haskell
_|_
False
True
```

We can recognize `{False}`:

``` haskell
\case
  False -> ()
```

We can recognize `{True}`:

``` haskell
\case
  True -> ()
```

We can recognize `{False, True}`:

``` haskell
\case
  False -> ()
  True  -> ()
```

We can recognize the whole domain:

``` haskell
\case
  _ -> ()
```

And we can recognize nothing:

``` haskell
\case {}
```

So these are recognizable:

``` haskell
{}
{False}
{True}
{False, True}
{_|_, False, True}
```

But we cannot recognize:

``` haskell
{_|_}
```

There is no pattern for bottom. Recognizing bottom would mean knowing that a
computation will never reveal a constructor. But that is not something you can
learn from finite observation. Waiting longer is not evidence.

We also cannot recognize:

``` haskell
{_|_, False}
```

If a pattern accepts bottom, then it returned without demanding any constructor
evidence. But if it returned without demanding any constructor evidence, then it
must also accept `False` and `True`.

These recognizable sets are exactly the Scott-open sets.

For `Bool`, the Scott topology is:

``` haskell
{}
{False}
{True}
{False, True}
{_|_, False, True}
```

For `Unit`, it is:

``` haskell
{}
{Unit}
{_|_, Unit}
```

This is the Sierpinski space. From the Haskell side, this just says that for a
one-constructor type, you can observe the constructor, observe nothing by
accepting everything, or match nothing.

The topology laws line up with pattern matching too:

-   The empty set is open: empty case.
-   Unions of open sets are open: multiple branches combine observations.
-   Finite intersections of open sets are open: doing one finite observation and
    then another is still finite.

This is the part I find genuinely satisfying. The Scott topology is not just
some abstract structure that happens to be compatible with Haskell. It is the
structure of finite pattern-matching observations.

### Continuity

Topology also gives us the right word for Haskell functions.

A function is continuous if the preimage of every open set is open.

In this setting, that means that if an output observation can be made from
finite information, then the input information needed to justify that output
observation must also be finite.

This function exists:

``` haskell
f :: Bool -> Unit
f True = Unit
f _    = undefined
```

The output observation `{Unit}` has preimage:

``` haskell
{True}
```

which is open.

But the fake function from before:

``` haskell
f _|_   = Unit
f False = _|_
f True  = _|_
```

would have preimage:

``` haskell
{_|_}
```

which is not open.

This is the topological version of the definedness problem. Ordinary Haskell
functions are continuous in this sense. They cannot make a finite decision by
detecting that a computation will never return.

## How Many Bools?

So, how many `Bool`s are there?

There are two constructors:

``` haskell
False
True
```

There are three domain points:

``` haskell
False
True
_|_
```

And there are five finite observations:

``` haskell
{}
{False}
{True}
{False, True}
{_|_, False, True}
```

All three answers are useful, but they are answers to different questions.

The ordinary algebra of ADTs tells us about constructors. Domain theory tells us
about partially revealed computations. The Scott topology tells us what can be
observed in finite time by pattern matching.

And the practical mental model that connects them is still the same one from the
beginning: Haskell evaluation reveals constructors. When we understand which
constructors have to be revealed, we understand why bottoms are or are not
forced, why `data` and `newtype` differ, why strict fields matter, why recursion
picks least fixed points, and why pattern matching secretly had a topology
hiding inside it the whole time.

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

