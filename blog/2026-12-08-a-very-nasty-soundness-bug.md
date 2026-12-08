---
title: A very nasty unsound optimisation bug
description: We realised a very nasty issue with a seemingly clever Futhark compiler optimisation.
---

Today I found a very nasty bug in the Futhark compiler that comes down to an
optimisation we added a long time ago, but which interacts with other
optimisations in ways that were not obvious at the time. It is a good cautionary
tale about the dangers of trying to be clever. The issue is related to how
Futhark tracks safety checks, which was previously covered
[here](2020-07-13-bounds-checking.html),
[here](2023-03-17-on-nontermination.html), and
[here](2026-11-14-fixing-failure-handling.html), but I will try to make this
post self-contained.

To demonstrate the issue, consider this program:

```Futhark
entry main (arr: []i32) (n: i64) =
  let xs : [n]i64 = iota n
  let y : i32 = arr[n]
  in (y, length xs)
```

It is a minimal example and does nothing useful. However, it contains two things
that can fail:

* `iota n`, which produces the array `[0, 1, ... n-1]`, requires that `n` is
  non-negative.

* `arr[n]` requires `n` to be non-negative and less than the length of `arr`.

In Futhark, these safety checks are made explicit in our intermediate
representation, such that we can manipulate them just like any other program
fragments. They take the form of special `assert` expressions that fail if the
given boolean expression is false, and otherwise return an informationless unit
value called a "certificate". We then annotate the statements that induce those
safety checks with an artificial dependency on the certificate. Since the
Futhark compiler must respect data dependencies, this forces `assert`s to be
evaluated before the statements they guard, and further requires the compiler to
keep them in the program. The precise syntax does not matter, but we can suppose
it looks like this:

```Futhark
entry main (arr: []i32) (n: i64) =
  let n_nonneg : unit = assert (n >= 0)
  let xs<n_nonneg> : [n]i64 = iota n
  let in_bounds : unit = assert (n >= 0 && n < length arr)
  let y<in_bounds> : i32 = arr[n]
  in (y, length xs)
```

The notation `xs<n_nonneg>` means that the binding of `xs` now also depends on
`n_nonneg`, and similarly for `y<in_bounds>`.

Now the compiler starts rewriting the program using various rewrite rules. The
compiler will notice that we are binding a variable (`xs`) of type `[n]i64`.
Since array sizes must necessarily be non-negative, the compiler concludes
(correctly) that `n` is non-negative whenever `xs` is in scope. Based on this
fact, it concludes that the `n >= 0` expression in `in_bounds` must always be
true, and rewrites the statement to only check the upper bound:

```Futhark
  let in_bounds : unit = assert (n < length arr)
```

**This is the central problem.** This assertion is equivalent to the original
*only* when something else has ensured that `n` is non-negative, but nothing
records this. There is no dependency on the `n_nonneg` assertion that ultimately
checks that `n` is non-negative. Indeed, the optimiser now takes another look at
the program, and realises that since `xs` has type `[n]i64`, `length xs` can
simply be replaced with `n`. That leaves this program:

```Futhark
entry main (arr: []i32) (n: i64) =
  let n_nonneg : unit = assert (n >= 0)
  let xs<n_nonneg> : [n]i64 = iota n
  let in_bounds : unit = assert (n < length arr)
  let y<in_bounds> : i32 = arr[n]
  in (y, n)
```

Now nothing actually uses `xs`, so `iota n` is removed as dead code, along with
the `assert (n >= 0)` that *only* exists due to its dependency from `xs`. This
leaves us with this program:

```Futhark
entry main (arr: []i32) (n: i64) =
  let in_bounds : unit = assert (n < length arr)
  let y<in_bounds> : i32 = arr[n]
  in (y, n)
```

Oops, now a negative `n` is allowed, resulting in an uncontrolled out-of-bounds
access. Explosive results may follow.

In retrospect, this optimisation is obviously fragile. Even without dead code
elimination, there is nothing that forces `arr[n]` to occur *after* the `assert
(n >= 0)` statement.

This faulty optimisation was likely motivated by programs containing checks that
some variable is nonzero, even though that variable is *clearly* the size of
some array in scope. Since far more Futhark development effort goes into making
*correct* programs go fast than to make *incorrect* programs fail reliably, it
is not surprising that we have a blind spot there.

So how do we fix this? In the short term, I am just going to tear out the entire
notion of classifying variables as sizes and making optimisation decisions based
on that. Perhaps Futhark's general handling of safety checks has become robust
enough that this is no longer as useful as it (possibly?) was once. On a
case-by-case basis, programmers can also use `#[unsafe]` to disable bounds
checking entirely as an optimisation, when they trust the program input
sufficiently.

If it turns out that this is actually an important optimisation, then perhaps it
can be brought back in a more sound manner. First, some sizes *are* trustworthy.
If `n` is the size of an *entry point parameter*, we know that `n` is a
valid array size as soon as that entry point starts executing. This is not the
case for non-entry-point functions, as they may be inlined and reproduce the
situation in the example above.

Another option is to use the certificate mechanism to more carefully track the
provenance of *which* statement gives us confidence that some size `n` is
non-negative, and hence keep that statement, or perhaps just its associated
certificates. This is a bit easier said than done, as certificates suffer from
[boolean
blindness](https://existentialtype.wordpress.com/2011/03/15/boolean-blindness/).
While *we* know that the certificate from `iota n` must certify that `n >= 0`,
there is no actual provenance in the program, except for the boolean expression
itself, which may be arbitrarily complicated.

Perhaps we can add an artificial dependency on `iota n` itself, but then that
statement can never be removed. And what if there are multiple statements that
each witness the fact that `n` is an array size? Which do we pick? In some sense
we just need at least one of them, but that is not expressible in our
intermediate representation (nor am I particularly interested in being able to
express "set dependencies", or whatever you want to call them).

I think the *real* fix, if this is indeed an important problem, is to have a
dedicated pass for optimising such safety checks. This whole business arose
because we thought we could easily hack an optimisation into our simplification
engine by adding a single bit of information to our symbol table saying "this is
a size", which we then used to optimise expressions of the form `n >= 0`. We did
it because it was easy, but also because we thought it was right, but it turned
out to be wrong.
