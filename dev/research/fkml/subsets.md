# Held FKML parameters and generic uniqueness

Written results for [#114](https://github.com/JonasMoss/univariateML/issues/114).
Use the [FKML coordinates and one-sided endpoint density](theory.md).
Every shape, held or free, belongs to the fitted square. Samples are finite
and nonempty. Holding a median or IQR gives different constraints.

For iid samples, the [prefix argument](selection.md#uniqueness-for-every-mask)
combines generic uniqueness with consistency to characterize exactly
when the maximizer is almost surely eventually unique.

## Almost-everywhere uniqueness conditional on attainment

Fix the holds and positive integer counts at $m$ ordered distinct levels.
Let $d$ be the number of free parameters. For $m>2d$, outside a Lebesgue
null set of level vectors, there is at most one positive global maximizer,
with the following exception. When scale is held and a uniform member
is feasible, exactly the feasible uniforms maximize. With location
free, their locations form $[x_m-\sigma,x_1+\sigma]$. With location held
there is only one. This includes all boundary shapes and support contacts.

**Proof.** Consider two parameters whose spatial log-density
derivatives agree on an open interval interior to both supports.
The densities are proportional there, so their CDFs satisfy $F_2=cF_1+e$
there, $c>0$. Differentiating the corresponding quantile identity gives

$$
\sigma_1[u^{a_1-1}+(1-u)^{b_1-1}]
=c\sigma_2[(cu+e)^{a_2-1}+(1-cu-e)^{b_2-1}].
$$

Extend this analytic identity on the intersection of the maximal
open intervals obtained by requiring each **nonconstant** power's base
positive. A missing constraint gives an infinite end. Every finite end
has divergence, so the intervals coincide. With two finite ends
this forces $c=1,e=0$, giving identical quantiles by analyticity and
hence identical parameters by [identification](theory.md). With only
the left end finite, $e=0$ and the powers at zero must agree. Comparing
constant terms gives $\sigma_1=c\sigma_2$, then $c^{a_1-1}=1$, hence
$c=1$. Reflect for just a right end. With neither end finite both are
uniform. Thus for distinct parameters except two uniforms the spatial
scores coincide only at isolated interior points.

The dimension argument uses standard o-minimal results (Wilkie's theorem
for the real exponential field, differentiable cell decomposition and the
fiber dimension theorem). Quantiles, inverse graphs, endpoint conventions,
positive likelihood and the relation of global optimality are definable
there, including at zero shape. On the definable set of level vectors
admitting two distinct positive maximizers other than a pair of uniforms,
the optimized log likelihood is a finite definable function. Partition
into cells on which it is differentiable. Lower dimensional cells are
null. On each open cell, vary a single level interior to both fitted
supports, holding the two parameter vectors fixed at their original values.
Both resulting log likelihoods touch the differentiable optimized value
from below. Their derivatives agree, so the spatial scores agree after
cancelling the positive count. Every other level is an endpoint of at
least one fit.

For each fixed distinct parameter pair under consideration, the possible
levels satisfying these necessary conditions form a finite set by
definability and isolation, including the at most four endpoints.
Restrict the incidence set of maximizing pairs and level vectors to
the open differentiability cells above. It has dimension at most $2d$
by finite fibers over parameter pairs. Its sample projection covers
those cells and cannot have larger dimension.
This rules out an open cell when $m>2d$ and proves the null-set claim.

At fixed scale every nonuniform density is strictly below $1/(2\sigma)$
in its interior. An endpoint can equal this only at shape one on that
side, hence at most one level can have equality. For $m\ge2$ a feasible
uniform therefore strictly beats all nonuniform members. With scale free
the narrowest feasible uniform is unique for distinct levels (use the
midrange or the held center), so two uniform winners are impossible.

## Generic uniqueness in Lean

[FKMLUnique.lean](../../lean/Asymptotics/Families/FKMLUnique.lean) proves
the result above for all 15 FKML masks and gives the classical Tukey
lambda version in the same coordinates. In `Asymptotics.FKMLUnique`,
`none` means free and `some v` fixes the coordinate at $v$. Theorems
`fkml_wins_iff` and `tukey_wins_iff` identify a winner with a positive
global maximum of the product of densities raised to the level counts.

| Theorem | Fitted shapes | Required distinct levels with all coordinates free |
|---|---|---:|
| `ae_fkml` | Both shapes in $[-1,1]$ | 9 |
| `ae_tukey` | Equal shapes in $[-1,1]$ | 7 |

For any fixed holds the threshold is $2d+1$ levels. The Tukey shape can
range down to negative infinity when location is held. A held Tukey
shape can be any real number. With scale fixed, `fkml_fixed` and
`tukey_fixed` identify the entire winning set whenever a shape-one
uniform fits at least two distinct levels. At held Tukey shape two,
`tukey_fixed_two` gives the same support test with radius $\sigma/2$.
The earlier [free-shape](../../lean/UnivariateML/Family/AE17TukeyShape.lean)
and [held-shape](../../lean/UnivariateML/Family/AE17TukeyHeldShape.lean)
Tukey results use samples expanded by their counts.

The Lean proof replaces the definability argument with two steps.
First, [directional comparison](../../lean/UnivariateML/Generic/AEContact.lean)
shows that unequal interior scores permit a rational linear tilt making
the optimized value increase in both directions along one coordinate.
Steinhaus' theorem rules this out almost everywhere, using countably many
translations. Second, [pair incidence](../../lean/Asymptotics/Families/FKMLUniqueCore.lean)
uses a separate equation for each contact. Unless the scores agree on
an interval, each interior score difference has a zero of finite order.
The implicit function theorem then gives a null sample projection when
the number of levels exceeds the dimension of the parameter pair.

## All 15 subsets

Letters denote free coordinates. The last column is sufficient for the
theorem above, including its interval exception.

| Free coordinates (one fit per group in a row) | Existence rule | Distinct levels |
|---|---|---:|
| $\mu$ or $a$ or $b$ | fixed scale | 3 |
| $\sigma$ | fixed center | 3 |
| $(\mu,a)$ or $(\mu,b)$ or $(a,b)$ | fixed scale | 5 |
| $(\mu,\sigma)$ | movable center | 5 |
| $(\sigma,a)$ or $(\sigma,b)$ | fixed center | 5 |
| $(\mu,a,b)$ | fixed scale | 7 |
| $(\sigma,a,b)$ | fixed center | 7 |
| $(\mu,\sigma,a)$ or $(\mu,\sigma,b)$ | movable center | 7 |
| $(\mu,\sigma,a,b)$ | movable center | 9 |

## Uniqueness audit for [#114](https://github.com/JonasMoss/univariateML/issues/114)

All 15 nonempty free subsets meet the
[real-data stopping rule](../../roadmap/decisions.md#2026-12-21)
conditional on positive attainment. Fix the held values and multiplicities.
The [dimension count](../../lean/Asymptotics/Families/FKMLUniqueMask.lean)
gives one for each free coordinate. Thus the strict inequality in
`ae_fkml` gives exactly the sufficient level counts in the table.
Restricting injective level vectors to their ordered chamber preserves
the null-set conclusion. The product in `fkml_wins_iff` uses the given
multiplicities, so repeating a level never increases the level count.

Only four subsets permit multiple uniform winners on an open set. They
free location, hold scale and allow either, both or neither shape to
vary. Every held shape must equal one. In these fits `fkml_fixed`
reduces the winning locations to the intersection of the closed
intervals $[x_i-\sigma,x_i+\sigma]$. The interval has positive length
exactly when $x_m-x_1<2\sigma$, is a singleton at equality and is empty
above it. Outside this case, distinct positive winners at or above the
stated level count occur only on a null set. These are mathematical statements
about fixed multiplicities. A given numerical result still needs its
own certificate.

## Lean coverage of existence

[FKMLGlobalAttainment](../../lean/Asymptotics/Families/FKMLGlobalAttainment.lean)
uses the actual likelihood product with the inclusive endpoint convention.
Let $k$ be the largest sample multiplicity. For all four parameters free
and $n>0$, the following conclusions hold.

| Sample | Conclusion | Lean declaration |
|---|---|---|
| $2k<n$ | A positive global maximum exists | `subhalf_attainment` and `positive_product` |
| $2k=n$ | Attainment iff one trial reaches every half-tie ceiling | `attainment_iff` |
| $2k>n$ | The likelihood is unbounded | `majority_unbounded` |

[FKMLHalf](../../lean/Asymptotics/Families/FKMLHalf.lean) proves the full
criterion for the product (`attainment_iff`) and the extended log likelihood
(`log_attainment_iff`). The comparison uses the product in both statements.
See [exact half ties](#exact-half-ties) for its numerical scope.

For small scales group observations at the level nearest to the location.
At most $k$ factors are bounded by $1/\sigma$ and the remaining factors
are bounded by $C\sigma$ using the separation of distinct levels. This
bounds the product by $C^n\sigma^{n-2k}$ for $C\ge1$. For the reverse
direction put both shapes at $-1$ and center at the majority value.
The standardized quantile is $1/(1-u)-1/u$. Each tie contributes
$1/(8\sigma)$, and each other observation contributes at least a positive
sample-dependent constant times $\sigma$ for $0<\sigma\le1$.

## Held coordinates in Lean

The [15 free subsets](#all-15-subsets) use two theorem families in
`Asymptotics.FKMLGlobal`. The arguments of `holds` are location, scale,
left shape and right shape. Use `none` for a free coordinate and
`some y` for a held value. The assumptions are a nonempty finite sample,
valid held shapes in $[-1,1]$ and positive scale. Repeated observations
are allowed. The results use real arithmetic and the inclusive endpoint
density. The [generic uniqueness proof](#generic-uniqueness-in-lean) uses the same holds.

| Free coordinates | Attainment | Failure |
|---|---|---|
| Any nonempty subset of $\{\mu,a,b\}$ (7 fits) | `fixed_support` | `fixed_failure_iff` |
| $\sigma$ with any subset of $\{a,b\}$ (4 fits) | `Collapse.attainment_iff` at the held center | `Collapse.unbounded_of_neg` or `Collapse.finite_escape` |
| $\mu,\sigma$ with any subset of $\{a,b\}$ (4 fits) | `Collapse.attainment_iff` over observed levels | Same two failure theorems |

[FKMLSupport](../../lean/Asymptotics/Families/FKMLSupport.lean) proves
`density_pos_iff` from the quantile, including the two support contacts.
At fixed scale only the smallest and largest observations constrain the
location. Free shapes can be set to $-1$ to exhibit feasibility.
`free_location_overlap` eliminates free location explicitly. When the two
bounds coincide both shapes must be one. If the support test fails,
every admissible likelihood product is zero. With free scale a sufficiently
large scale always gives a positive trial.

[FKMLCollapse](../../lean/Asymptotics/Families/FKMLCollapse.lean) proves
`Collapse.bounded_iff` using the [exponents below](#existence-rules).
`Collapse.observed` reduces all nonpositive exponents to sample levels.
If an occupied side has held nonnegative shape, its contribution to the
exponent is represented by $n+1$. This forces positive total exponent.
A positive shape eventually excludes the remote observation, while at
zero the tail beats every power. For a fixed negative shape $-A$ the
remote density divided by $\sigma^{1/A}$ tends to
$(A|x_i-t|)^{-1-1/A}$. A free side uses the sharp rate-one bound from
the [all-free argument](#exact-half-ties).

At exponent zero the Lean criterion compares one finite trial with every
admissible `Collapse.Face`. Occupied sides take their heaviest allowed
shape. A held center forces offset zero, while a free center allows every
offset $r$ through $\mu=t+\sigma r$. The central height is the density
at zero for location $r$ and scale one. The statement ranges over all
allowed shapes on empty sides. This avoids needing a separate formula
for their optimum. `Collapse.sharp` approaches each height, and
`Collapse.finite_escape` identifies a height equal to the least upper bound
whenever the bounded likelihood fails to attain it. Equality at a finite
trial suffices. `Collapse.log_attainment_iff` gives the extended log version.
The critical comparison may still be numerically undecided.

As a check, the module uses $(0,0,1)$ with location fixed at zero and
left shape free. Holding the right shape at $-1,-1/2,-1/4$ gives exponents
$-1,0,2$ respectively. Lean checks unboundedness in the first case, the
critical exponent in the second and attainment in the third.

Rebuild from the repository root with the [Lean setup](../../lean/README.md).

~~~sh
python3 dev/tools/cloud-lean-check.py Asymptotics.Families.FKMLSupport Asymptotics.Families.FKMLCollapse
~~~

## Exact half ties

Take $n=2k>0$ and a value $t$ observed $k$ times. For all four parameters
free, the sharp ceiling at $t$ is

$$
F_t=c_t^k\prod_{x_j\ne t}(x_j-t)^{-2},\qquad
c_t=\begin{cases}
1/8 & \min x<t<\max x,\\
1/2 & \text{otherwise}.
\end{cases}
$$

* **Upper bound.** `ceiling_upper` shows that any positive likelihood level
  strictly above all ceilings forces scale away from zero. Along a
  competitive collapse with location tending to $t$, rescale each tied
  density by multiplying by scale, and each other density by dividing
  by scale. A positive limiting product forces exactly half the observations
  to equal $t$. Each other rescaled density has limit at most
  $(x_j-t)^{-2}$ and forces its side's shape to tend to $-1$.
  With both sides occupied, AM–GM and $u(1-u)\le1/4$ then give a limiting
  central height at most $1/8$. The universal bound is $1/2$.
* **Sharpness.** `ceiling_sharp` beats any lower target at arbitrarily
  small positive scale. For an interior tie use shapes $(-1,-1)$ with
  location $t$. At a minimum use $(1,-1)$ with location $t+\sigma$.
  At a maximum use $(-1,1)$ with location $t-\sigma$. These contacts use
  the inclusive endpoint convention. Each remote factor divided by scale
  tends to the inverse squared distance.
* **Equality.** A finite trial reaching all ceilings suffices. Either it
  maximizes already or a better trial has a compact competitive set.
  Conversely `ceiling_le_bound` forces any maximum to dominate every
  ceiling. If the bounded likelihood has no maximizer, `finite_escape`
  identifies a half-tied level whose ceiling is the least upper bound and
  strictly exceeds every finite trial.

For two levels at distance $d$ with equal counts, both ceilings equal
$2^{-k}d^{-2k}$. The uniform on the sample span gives $d^{-2k}$, so this
case attains. In general finding or excluding the required finite trial
can remain numerically unresolved. The theorem gives an exact mathematical
criterion without assuming a decision algorithm.

## Existence rules

**Fixed scale.** Set free shapes to zero. A held positive left shape requires
$\mu\le x_1+\sigma/a$, strictly if $a<1$. A held positive right shape
requires $\mu\ge x_m-\sigma/b$, strictly if $b<1$. Intersect with allowed
centers. Empty means no positive likelihood. Otherwise a maximum exists by
upper semicontinuity and decay at infinity from the
[compact-branch bounds](../evaluations/2026-11-25-gld-math-report.md).

**Free scale.** Large scales give feasibility. Only collapse onto an
observed level $t$ can compete at infinity by the same bounds. With fixed
center only $t=\mu$ is eligible. With movable center test every level.
Write $k$ for its multiplicity and $n_L,n_R$ for counts strictly to each
side. On each occupied side let $-A_j$ be the smallest allowed shape
(free gives $A_j=1$). If any occupied side has $A_j\le0$, that collapse
has zero limiting height. Otherwise compute, omitting empty sides,

$$
h_t=\sum_j n_j/A_j-k.
$$

Any negative exponent gives unboundedness. If all are positive or
excluded, a finite maximum exists. For zero exponents compare with the
largest such ceiling

$$
B_t=H_t^k\prod_{j=L,R}\prod_{x_i\text{ on side }j}
  (A_j |x_i-t|)^{-1-1/A_j}.
$$

Here $H_t$ is the maximum standardized density with occupied shapes at
their minima. With center held evaluate at standardized zero and set any
unoccupied free shape to one. With movable center
set unoccupied free shapes to one and maximize over the closed probability
interval, using one-sided limits. A finite maximum exists iff a finite
feasible point reaches or exceeds the largest ceiling. Equality counts as
attainment. This comparison can remain numerically undecided.

**Proof.** On an occupied left side let $z=(x-\mu)/\sigma$
tend to $-\infty$ and $u$ be its inverse. Necessarily $u\to0$ uniformly
over the square. The opposite primitive is $O(u)$. Along a subsequence
with negative limiting shape put $B=-a$. Then
$|z|\sim u^{-B}/B$ and $g(z)\sim u^{1+B}$. Thus
$|z|^{1+1/A}g(z)$ has limsup at most $A^{-1-1/A}$ since
$u^{1-B/A}\le1$, with equality for fixed $B=A$ and zero limit
if $\lim B<A$. At a zero limiting shape the decay beats any power
$p>0$. Eventually $a\ge-\epsilon$ and $a\le1/2$ give
$|z|=O(u^{-\epsilon})$ and $g\le u^{1/2}$, with $\epsilon p<1/2$.
A positive limiting shape precludes this tail. Reflect for the right side.

Thus only minimal occupied shapes can contribute to a positive critical
limit. For tied factors use compactness of inverse probabilities and upper
semicontinuity. At fixed probability increasing an unoccupied shape
decreases the derivative, giving the movable-center maximum. With center
held the inverse solves $q(u)=0$, an interior solution. If the left
side is occupied and the right free and empty, increasing $b$ to one
decreases $q$ pointwise and hence increases the root $u$. The first
term $u^{a-1}$ of $D$ then decreases and the second term becomes its
minimum one. Reflect for the opposite case. All maxima defining
$H_t$ exist by compactness. Realize the bound with these fixed shapes
and $\mu=t-\sigma q(u)$ at a maximizing probability (or $\mu=t$ when
held). A positive-density endpoint has finite quantile, so this
construction includes possible contact with the tied level. The same paths
prove divergence for negative exponents. The remaining claim follows by
compactness of maximizing sequences above the ceiling or by an explicit
equality witness.
