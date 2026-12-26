# A shape-only bound for competing FKML modes

[Issue #114](https://github.com/JonasMoss/univariateML/issues/114) ·
[Envelope](mode_profile.hpp) · [Reproduction](mode_sweep.R)

For a rectangle of shapes in $[-1,1]^2$, bound the log likelihood over
**every** location and positive scale, optionally restricted to an affine
strip. All branching is over shapes. This separate research routine is
useful when [conditional concavity](conditional.md) fails.

Run from the repository root.

```r
source("dev/research/fkml/fkml.R")
x <- c(-1.01,-1,1,1.01)
shape <- c(-1,-15/16)
w <- cbind(shift=c(-15,15), rate=30.805)
fit <- fkml_profile_bound(x, shape, shape, shift=c(-.75,.75),
                          witnesses=w, bins=256, leaves=32)
fit$separated
```

Let $S$ be the sample span, $M$ the midrange, $y_i=(x_i-M)/S$,
$t=(M-\mu)/\sigma$ and $r=S/\sigma$. The shift is $t$, the rate is
$r$ and $z_i=t+r y_i$. Use the raw FKML location and scale. For a
singleton shape supply one number. The default strip is unrestricted.
Finite strip endpoints must lie in $[-2^{36},2^{36}]$. The worker takes
3 to 10000 finite observations with every multiplicity strictly below
half the sample size. Extreme spacings or arithmetic overflow can leave
the calculation inconclusive.

Each row of `cells` bounds a closed shape rectangle. Its `upper` covers
the strip at all rates and each `lower` bounds one supplied witness from
below throughout that rectangle, even outside the strip. For each
observation invert $Q$ at opposite corners using its increase in $a$
and decrease in $b$, reflecting positive targets to preserve precision.
Evaluate the density over the resulting probability enclosure. Failure
to verify an interior inverse gives $-\infty$ for that witness. The
[residual enclosure](local_derivatives.hpp) uses $Q'\ge2$, so a trial
point whose correction interval lies strictly inside $(0,1)$ brackets
an actual inverse even for bounded support.

Split the longest shape side of the cell with largest upper bound, or
largest upper minus worst witness lower bound. Children inherit all
parent bounds. Stop at the leaf budget, an unsplittable selected cell
or strict separation in every cell. Without witnesses `separated` is
`NA`. False means inconclusive. The largest cell upper bound remains
valid on interruption at any leaf budget.

## Two applications

* The example above verifies both witnesses above the entire strip
  on 31 rectangles. The minimum certified log likelihood gap exceeds
  0.0096. For each fixed pair of shapes in this square the likelihood
  is positive and continuous. The escape bounds below imply attainment
  on both closed half spaces $t\le-.75$ and $t\ge.75$. Neither maximum
  can be on its dividing line. Thus **two distinct conditional local
  maxima exist throughout the square**. On the diagonal reflection
  gives equal global maxima. Away from it the comparison leaves the
  ordering open. This quantifies the [corner example](conditional.md#multiple-conditional-maximizers).
* With `set.seed(114)` and `x <- rnorm(30)`, use the same shape square,
  unrestricted shift, no witnesses and 128 bins. Going from one leaf
  to five lowers the upper bound from approximately −43.182 to −44.662.
  The [certified fitter](certified.md) supplies a feasible lower bound
  above −44.524. This excludes that whole square from the free fit.

## Why finitely many rays suffice

Write $D=Q'$. The log likelihood is
$n\log r-n\log S-\sum_i\log D(p_i)$. Set $H=2^{36}$. By the
[density bound](peaks.md#summing-before-taking-ranges), each normalized
factor is at most $r/\max(2,1+z_i^2)$. If $g$ is the minimum normalized
spacing of observations $k$ ranks apart, at most $k$ lie strictly
within $g/2$ of any center for $g>0$. Thus for $r\ge H$ the product
is bounded by $(r/2)^k(4/(rg^2))^{n-k}$, decreasing for $2k<n$.
For $r\le H$ and $|t|>H$ each factor is at most $4/H$. The same
estimates give decay along escapes by first bounding rate above and
away from zero, then sending absolute shift to infinity.

Inside the remaining box use the [probability table](boundary.hpp)
with a lower bound on $\log D$ in each bin. Its monotone minorants
decrease to a minimum then increase. Start each observation at this
minimum. Moving left from the minimum, charge the increase to bin
$j-1$ only if $z$ lies strictly below the lower enclosure of $Q$ at
the start of bin $j$. This forces the true bin to be at most $j-1$.
Use the reflected rule to the right. The charges telescope separately
and opposite charges cannot overlap. Outside a finite support enclosure
any finite penalty is safe. Beyond the last interior knot on an
unbounded side continue at powers of two using $\log(1+z^2)$.

At fixed rate, decrease shift until hitting the strip's lower edge or
the first left step of any observation. No left penalty has yet been
added and right penalties can only disappear. So it suffices to visit
$t=L$ and $t=c-r y_i$ for every left knot $c$ and pivot $i$. On each
ray, all strict tests have form $A+B r>0$. Replace both coefficients
by lower endpoints since $r>0$. A finite extra penalty for a detected
strip violation only affects infeasible points. Undetected violations
can loosen the upper bound.

Round expiration rates down and activation rates up. Sweep in increasing
rate, subtracting expired charges before adding new ones at ties.
Between events the objective increases with $n\log r$. Expirations
only raise it, so evaluate immediately before activations and at each
rate interval’s upper endpoint.
Round accumulated penalties down, including on subtraction, using the
[interval arithmetic assumptions](exclusion.md). Finally restore the
span term and include the escape bounds.

For $B$ bins the sweep costs $O((nB)^2\log(nB))$ time and $O(nB)$
working memory per rectangle. Choose 32, 64, 128 or 256 bins. Coarse
steps leave slack even at singleton shapes. The sweep alone gives
neither a uniqueness certificate nor arbitrary precision. The main
fitter keeps its faster bounds and nuisance subdivision fallback.

## Skipping events and using the bound in the fitter

Partition the rate range into closed intervals, doubling the upper
endpoint from 2 in the unrestricted case. Each interval has its own
ray sweep. The spacing bound can terminate the entire remaining tail.
For a given ray and interval, enclose each signed position ($z$ on
the right and $-z$ on the left). A sorted prefix of charges holds
throughout. Compute its sum rounded down. If the log rate gain at
the upper endpoint less the guaranteed charges cannot improve the
running upper bound, skip the ray on this interval. All other charges
are nonnegative. Only knots between the position bounds can change
state, so only they require events. Events before the interval update
the initial penalty without contributing candidate maxima. A trial
at zero shift when available can raise the running bound early.

For an opt-in trial within the global search, run

```r
set.seed(114)
x <- rnorm(30)
fit <- mlfkml_certified(x, nodes=150000L, sweep_limit=12L)
fit$peaks$sweep
```

At depth four, after the cheaper bounds, try a 64-bin sweep if a
shape lower endpoint is negative, the lower endpoints differ by at
least one and at least 20 nuisance boxes remain in the inherited
cover. These are cost heuristics. Enclose the union by taking the
interval hulls of $(.5-m)/s$ and $1/s$ over those boxes, where $m,s$
are location and scale in unit-span coordinates. The hull may include
extra pairs, which can only weaken exclusion. Use the same positive
normalized threshold as the [peak search](peaks.md). Initialize the
running upper bound one floating-point step below that threshold.
This clamps low results upwards and permits skipping uncompetitive
rays. A single ray reaching the threshold can terminate the trial as
inconclusive. Only a strict exclusion discards the cell. On failure
the caller retains the full inherited cover for ordinary subdivision.
Each attempt consumes one node. A budget interruption leaves the
parent bound in force.

On the normal sample above, 12 trials eliminated two shape cells.
Peak nodes dropped from 81,312 to 81,249 with identical certificate
intervals. In the seeded half-shape contact example all 12 trials
were inconclusive. This is why the default is zero. Counts alone
do not establish an end-to-end speedup.

For a standalone timing comparison, use the normal sample above and
the square from the first example. Write the worker input with
`writeBin(c(30,128,shape,shape,-2^36,2^36,x), "input")`. Compile
`mode_profile.cpp` with C++17, `-O3 -ffp-contract=off`, then time five
invocations with arguments `input output` excluding compilation. On
this machine the median fell from 0.597 s at `df920a7a5` to 0.166 s
with the interval filters. Both upper bounds round to −43.181979129.
