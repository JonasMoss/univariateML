# Certifying a free FKML fit

Run from the repository root with Rcpp, Python 3.9+ and a C++17 compiler
on the path. This is a research interface for the fitted square
$[-1,1]^2$. It accepts unsorted binary64 observations.
For a separate upper bound over a shape rectangle covering all conditional
modes, see [fkml_profile_bound](mode_profile.md).

```r
source("dev/research/fkml/fkml.R")
u <- (1:18000)/18001
x <- 3 - 2*(1 + u - 2*sqrt(1-u))
fit <- mlfkml_certified(x, tol=1e-10, nodes=100000L, iterlim=5000L)
fit$exclusion
print(fit$bounds, digits=14)
fit$logLik_supremum
```

The default `shape_only=NULL` chooses a search before spending any
nodes. Both routes compute the global likelihood enclosure, including
when no local maximum can be verified.

* If one shape is −1 and the other is 1, automatic mode uses hybrid
  directly. With a single [shape of −1](lower_face.md) the local proof reports
  `lower_shape` as `"a"` or `"b"`. The winning face stays in the search,
  so `boundary$excluded` is false even on global success. Check
  `certified` for the result. Both shapes at −1 are unsupported.
* Otherwise below 1,000 observations the default [tries shape-only first](affine_profile.md).
  This includes smooth maxima on a lower shape face. The search keeps
  the sample extremes separate when grouping observations.
  The [paired stress test](shape_stress.md) compares this rule with hybrid.
* From 1,000 observations the rank proof becomes available, so the
  default retains the hybrid route. Requesting a positive `sweep_limit`
  also selects hybrid. Set `shape_only=FALSE` to force it at any size.
* Set `shape_only=TRUE` to go directly to the local worker. This skips
  Python, including the preliminary global likelihood enclosure. It
  requires `sweep_limit=0L`. The ordinary worker's size and spacing
  conditions apply. An incomplete proof can leave `logLik_supremum` empty.

If the first proof stops early with nodes left, automatic mode can
retry from the original candidate using hybrid. Both attempts share
the same `nodes` budget. The fitter keeps the tighter verified upper
bound. The retry appears in `exclusion$shape_attempt`, which records
the first search's nodes and depth. The total is `exclusion$nodes`.
The `boundary` and `peaks` diagnostics describe the final search.
Explicit `shape_only=TRUE` never retries with nuisance splits.

When the final search is shape-only, `peaks$shape_only` is true and `peaks$sweep` counts the
continuous polygon checks and their exclusions. The global search
includes the boundary, so `boundary$nodes` is zero. For an interior
maximum `boundary$excluded` becomes true only upon global certification.
A contact maximum leaves it false. The descriptions of the separate
rank and edge checks and the optional stepped sweep below apply to
hybrid mode.

Read `status` and `certified` as for [mlfkml](README.md#interpreting-results).
The following fields distinguish what has been proved.

* `exclusion$stage == "unique"` means a unique global maximizer and
  `bounds` enclosing its four coefficients. These are numerical enclosures,
  unrelated to statistical confidence intervals. At contact the exact
  location is the sample minimum plus scale or the maximum minus scale.
  The returned floating-point representative rounds toward support.
  `logLik` evaluates that representative numerically.
* On ordinary samples, [the interior checks](local_fit.md) can verify
  a strict local maximum in `local$bounds` and rule out all four shape
  edges in `boundary$excluded`. The [interior search](peaks.md) then
  tries to exclude every competing maximizer. Only a complete search
  sets `peaks$excluded` to true and promotes this local fit to global.
  For the seeded normal and logistic examples at sizes 30, 50 and 100
  use `nodes=150000L`.
* `peaks$profile` counts attempts at the [conditional bound](conditional.md).
  `pruned` counts shape cells settled without nuisance splitting.
  `contracted` counts cells passed to the next shape split with one
  enclosure for all competitive location and scale pairs. Other attempts
  can keep the inherited cover or resume box subdivision.
  `peaks$concave_fallbacks` counts nonnegative shape cells that needed
  the box search after an inconclusive profile check. Zero says nothing
  about the separate boundary check or cells with a negative shape.
* Set `sweep_limit=12L` to try up to twelve [finite sweeps](mode_profile.md)
  over competing conditional modes. Each consumes one node. The default
  is zero because each sweep can cost more than the subdivisions it saves.
  `peaks$sweep` counts attempts and strict exclusions separately from
  `peaks$profile`. Inconclusive attempts leave the inherited cover intact.
* `peaks$power` reports the subset of profile checks with a verified
  [joint quadratic](conditional.md#a-joint-bound-for-negative-shapes)
  using the tail inequality. `bounds` counts successful bounds, `pruned`
  counts cells settled directly and `contracted` counts cells passed to
  a shape split with one enclosure. These counts overlap the profile totals.
* `peaks$tails` counts successful joint bounds and contractions on
  cells with a shape lower bound below −0.5 (`deep_bounds` and
  `deep_contracted`). The `splits` field counts inherited location-scale
  boxes sent to subdivision after a whole-box check on any cell with
  a negative lower shape. It excludes initialization and edge checks.
* For an ordinary [contact fit](contact_fit.md), `contact` identifies
  the sample minimum or maximum and `boundary$excluded` is false.
  A single contact permits an opposite shape in $(-1,1)$.
  At [double contact](contact_fit.md#both-endpoints-in-contact),
  `contact="both"` identifies the uniform spanning the sample. The
  numerical radius rounds outward to cover both extremes. The
  likelihood enclosure includes the exact optimum and the rounded
  representative on success.
  The local certificate includes approaches from the open square.
  The search checks all edges and the interior together. Only
  `peaks$excluded == TRUE` promotes this fit to global.
* `logLik_supremum` encloses the global supremum even if the coefficient
  search fails or attainment is unresolved. It compares the span uniform
  with logistic and affine benchmark witnesses. It tightens the [chord bounds](global_uniform.md) using
  [adaptive blocks](block_bound.md) on distinct data. The interval can be wide.
  When the [shape search](peaks.md#profile-bounds-and-interruption)
  has a finite upper bound, the fitter intersects it with the earlier
  enclosure even on budget exhaustion. In hybrid mode on the seeded size-30 logistic
  example, 46,196 nodes leave a log likelihood interval less than
  $10^{-5}$ wide. The coefficients remain uncertified until
  all rivals are excluded at 46,197 nodes. A likelihood bound alone
  gives no accuracy guarantee for a coefficient vector.
* `nodes` limits the combined rank, boundary and interior trees. On failure, `exclusion` records the
  stage and nodes consumed. The existing fitter runs with its own
  `iterlim`, retaining its uniform and corner proofs, numerical warnings,
  and sample decisions. An exhausted tree does not disqualify a separate
  certificate. Compiler or subprocess errors stop the call.

The likelihood enclosure covers finite samples of 2 through 10 million
observations without a strict majority tie. The rank-based tree requires
at least 1,000 distinct observations with no ties and a successful
spacing test. The grouped rank test handles irregular spacings,
but the resulting shape region can still be too wide for exclusion.
Increasing the tree budget cannot fix a rank failure.
Inputs outside the size limits for the likelihood enclosure or with
nonfinite values go directly to the existing fitter.

## Global prerequisites

[The driver](certify.py) receives exact binary64 values from R.
[The likelihood calculation](global_bound.py) uses integer ticks with
common denominator $d$. In tick units form a product $P$ of $n$ factors.
For distinct values use the span and each of the $n-1$ adjacent differences
multiplied by $n-1$. For ties use all absolute cyclic differences at lag
$\lfloor n/2\rfloor$. Then $L\le d^n/P$. Truncating each partial product
down to its leading 128 bits preserves the upper bound. Enclose each
correctly rounded decimal logarithm by its two neighbors before directed
arithmetic and widen the final binary64 endpoints.

[The rank calculation](rank_box.py) maps the exact range affinely onto a
rational subinterval of the support of one of the two
[benchmark laws](shape_cover.md). Reflection and benchmark selection
only choose a feasible likelihood witness. Keep spacings exact and round
density arguments away from zero for the symmetric law or upward for
the decreasing law. Both directions lower the witness density. Round
the spacing product down and the reciprocal rank threshold up. Use
the resulting rank bands for all shapes, refining positive cells in
[endpoint coordinates](interior.md). If adjacent spacings give no usable
radius, retry with
[one verified partition per rank](block_bound.md). The bounding rectangle includes
every surviving cell. If too many cells remain or the bounds are too
wide, stop without excluding any additional parameters.

## Uniform estimates for the tree

Use the notation of [stationary exclusion](exclusion.md). Each ordinary
side has reciprocal shape in $[1.85,2.2]$ and gap at most $.05$.
A possible contact side, oriented left, has $1\le A\le1.1$ and
$l\le.00073$. Throughout, $C>2.7$ and $A+B\le4.4$.

At an ordinary side with gap at most $.16/n$, orient that side left.
At the minimum $X\le .16/(1.85n)<.000087$, so
$u^{a-1}=X^{1-A}>1000$, $v^{b-1}<2$, $f>.99$ and $Y>.99$.
Thus $-F_*>.45(.99)^2(1.85)n/.16-2>5n-2$.
Other observations lose at most $(A+B)/C<2$ each and the common
loss is $1/C<1$. The average gap score is positive. This justifies
the lower cutoff on ordinary gaps.

At possible contact use [the omitted minimum argument](edge.md).
Here $a\ge1/1.1$, $b\le1/1.85$, $f>.49$, $-\log u>7$.
The same sign proof gives $m_A<0$ using $T<.55$ and
$l m_l\le4(A-1)$. With $w=-b\log v\le.542u$ and
$|T|\le.092/u+.55$, we obtain
$|m_B|\le(.092/u+.55)(.542u)^2/2+.294u<.001$.
This covers arbitrarily small positive left gaps. On the face $a=1$
the density decreases strictly, requiring left contact at a maximum.

## From exclusion to coefficients

[The worker](certify.cpp) takes the verified rectangle and the same
oriented observations. Its output alone has no global interpretation.
It uses [the shared interval arithmetic](stationary.hpp) under the
[arithmetic assumptions](exclusion.md) with round-to-nearest binary64,
round-trip decimal conversion and no fast math or contraction.

Newton iterations only propose a neighborhood. Interval Schur
complements prove its Hessian strictly negative definite in the active
coordinates. Repeated interval score contraction there encloses every
possible stationary point. The tree must then exclude all winners outside
the neighborhood, including the entire open square for a contact result.
It never assumes data symmetry. Strict sub-half attainment supplies
existence, so strict concavity now gives uniqueness. Convert the contracted
box to scale $W/C$, location $x_{\min}+(A-l)W/C$ and reciprocal shapes.
Check support and the [coefficient tolerance](../../design/accuracy-contract.md)
with exact rational comparisons, using the scale lower bound for location
and scale, and one for shapes. Reverse any reflection.

[Regression checks](certify_test.py) cover both prior examples, a shuffled
18,000-point affine sample with independent perturbations, insufficient
precision and an exhausted tree. [R checks](test.R) cover the reflected
example above, an iid rank failure, ties and the analytic fallback.
