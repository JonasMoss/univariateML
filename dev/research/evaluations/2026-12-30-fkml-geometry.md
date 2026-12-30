# FKML with any choice of free coefficients

[Issue #114](https://github.com/JonasMoss/univariateML/issues/114) ·
[Existence supplement](../existence-atlas/supplement.csv) ·
[Declaration map](../fkml/subsets.md#held-coordinates-in-lean)

Use a nonempty finite sample, positive multiplicative scale, both
shapes in $[-1,1]$ and the [one-sided density](../fkml/theory.md)
at finite endpoints. The results concern the ideal likelihood.

## Attainment and failure

| Free coordinates | Cases | Positive maximum |
| --- | ---: | --- |
| Any nonempty subset of location and the two shapes | 7 | Exactly when the extreme observations fit the positive-density region |
| Scale and any subset of the two shapes | 4 | Apply the collapse test at the held location |
| Location, scale and any subset of the two shapes | 4 | Apply the collapse test at every observed level |

At held scale, free shapes can be set to $-1$ for the feasibility
test. A held positive shape requires a strict support inequality unless
it equals one. Failure means that every likelihood is zero. In particular,
holding scale and freeing both shapes always allows a positive fit.
With free location even one free shape suffices. Move the sole remaining
finite endpoint strictly past the relevant extreme. Thus four of the
seven held-scale cases admit a positive fit for every sample and every
valid choice of holds.

With free scale, write $k$ for the count at the proposed collapse center.
Start the exponent at $-k$. Each observation strictly on one side adds
one if that shape is free, and $1/|t|$ for a held negative shape $t$.
An occupied side with held nonnegative shape rules out that collapse.
A negative exponent gives an unbounded likelihood. Otherwise a positive
maximum exists exactly when a finite trial meets every
[zero-exponent ceiling](../fkml/subsets.md#held-coordinates-in-lean).
If there are no such ceilings, attainment follows. In the all-free
case the exponent is $n-2k$, with an explicit
[half-tie comparison](../fkml/subsets.md#exact-half-ties).

## Two uniqueness statements

With $d$ free coordinates, fix the multiplicities at $m>2d$ distinct
levels. For almost every ordered level vector an attained positive
maximum is unique, except for a feasible uniform interval. This exception
requires free location, held scale and every held shape equal to one.
The winning locations then form $[x_{\max}-\sigma,x_{\min}+\sigma]$,
possibly a singleton. See the [finite-sample proof and thresholds](../fkml/subsets.md#all-15-subsets).

For iid sampling with holds at truth, all 15 fits admit positive
maximizers almost surely from $n=3$. Every exact choice is
[strongly consistent](../fkml/theory.md#strong-consistency-of-global-fits).
Almost surely the maximizer is [eventually unique](../fkml/selection.md#uniqueness-for-every-mask)
unless the true law is uniform with free location and held scale.
The sample statement concerns exact equality of parameters. Convergence
of rescaled estimates alone would not prove it.

## Model closure

For each mask the weak closure adds only point masses, and only if
scale is free. Their locations range over the allowed locations.
To see this, take a weakly convergent sequence and choose a compact
interval carrying more than three quarters of the mass eventually.
Both quartiles must lie in this interval. The standardized interquartile
range has a strictly positive minimum over the compact shape square by
[quantile continuity and strict increase](../fkml/theory.md#identification-on-the-fitted-square).
Hence scale is bounded above. The standardized median is bounded too,
so location stays bounded. Extract a subsequence along which all four
coefficients converge, admitting zero scale. Applying the quantiles
to the same uniform variable gives almost sure convergence to the
limiting member at positive scale and to its location at zero scale.
Every indicated atom is approached by shrinking scale with the other
coefficients fixed. Held coefficients persist in the limit.

Hellinger convergence implies weak convergence and preserves absolute
continuity with respect to Lebesgue measure. Indeed the square roots
of the densities converge in $L^2$, so the densities converge in $L^1$.
This excludes the extra atoms. Each mask is therefore Hellinger closed.
A finite likelihood ceiling from scale collapse need not be the
likelihood of the weak limit.

## Which local coordinates matter?

In the [fixed-truth charts](../fkml/asymptotics.md#extension-to-arbitrary-fkml-holds)
keep held increments zero. Away from contact the smooth coordinates
have Gaussian scores with a one-sided constraint for a free shape at
$-1$. A movable endpoint at shape $1/2$ uses the critical logarithmic
normalization. For shapes strictly between $1/2$ and one the endpoint
experiment uses extremes. The rank of the allowed endpoint displacements
matters when two fast endpoints share one free coefficient.
See the [physical-coordinate cases](../fkml/physical_limits.md) for
both orientations, including [one contact](../fkml/contact.md#one-contact-side),
and the [uniform corner](../fkml/contact.md#uniform-truth-with-holds)
for the location interval. These are pointwise results. They do not
provide uniform coverage along sequences of changing shapes.
