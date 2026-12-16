# The remaining written pointwise laws

16 December 2026 · [Full map](README.md) · [Row index](written.csv) · [Common proofs](pointwise-tools.md)

Of 842 global law rows, 750 point to Lean-labelled evidence under the
hypotheses of the cited theorems. The other 92 have written evidence.
A row describes a truth and a fitting mask. Several rows can share one
experiment, and one row can contain exceptional truths. The index assigns
each row one primary proof route so that the counts add up.

**Start with the 22 half-family rows.** One optimization covers 14 SGED
and eight two-piece Student rows apart from the exception below. We now
have a [Lean proof of existence and uniqueness](#confinement-and-the-poisson-winner)
for the limiting optimization, a [sample bound](#from-arrivals-to-iid-samples),
the [broad-side expansion at held shape](#broad-side-expansion)
and a [joint field limit](#joint-limit-on-compact-sets-of-positive-widths). The nine smoothing
rows also need exact selection between a hard support and a smooth fit,
but their penalties can involve infinitely many marks even on a bounded
window.

## Where to start

Each [index entry](written.csv) gives a written source relative to this
directory and one starting module under
[Asymptotics/Families](../../lean/Asymptotics/Families/). A starting
module can supply a chart, bounds, a related limit, or an argument to
adapt. Read the full evidence cell for companion proofs. The last column
below gives a target for assembly or further proof.

| Route | Rows | Shared argument and remaining decision |
|---|---:|---|
| `thin-side` | 22 | SGED and two-piece Student. Complete the free-shape expansion, transfer the Poisson winner and independent regular fit, then prove exact width and shape selection under each hold. |
| `smoothing` | 9 | Skew-normal (2), skew-t (4), Bhattacharjee (2) and EMG (1). Control the infinite tail of the smoothing penalty and transfer the hard decision for one or two edges. |
| `log-edge` | 8 | On log excesses, compare sharp and smooth endpoints. GB2 and Feller–Pareto (4) have two widths and competing axes. Transformed gamma and its reflection (2), Pareto IV (1) and generalized beta below its held endpoint (1) need their own profile and physical recovery. |
| `smooth-face` | 6 | At normal, lognormal or skew-normal truth, identify the first nonzero score after fitting nuisance parameters. Turn its sign into exact selection for EMG, Bhattacharjee, GB2, Feller–Pareto and skew-t. The GB2 pair also chooses between two orientations. |
| `uniform-shape` | 5 | GED and SGED at uniform truth. Transfer the joint edge profiles through the moment constraints. A vanishing scaled reciprocal shape alone cannot certify a uniform winner. |
| `fractional` | 5 | Tukey with shape strictly between one half and one. Couple the compensated edge processes and restrict the endpoint shifts to the directions allowed by the holds. |
| `gaussian-process` | 4 | GB2 and Feller–Pareto at double Pareto truth and Huber at Laplace truth have shrinking central regions. Huber at normal truth moves into the tails. Localize the process maximum in each scaling. |
| `knots` | 4 | Double Pareto at Pareto or power truth. Exclude distant sample ranks and transfer the spacing comparison jointly with the surviving rate. |
| `minimum` | 3 | Half-t with free location and shape. Show stability of the regular score at the sample minimum and joint independence in the limit, including exact boundary signs. |
| `critical` | 3 | Tukey at one half. Combine log-normalized endpoint scores with the regular block and prove global selection on the fitted branch. |
| `two-ends` | 3 | Nonstandard beta with both endpoints free. Combine contact, critical and fractional laws with the opposite edge, including mixed exponents. |
| `nig-normal` | 3 | Normal inverse Gaussian at normal truth. Transfer the constrained fit back to the correct escape, inverse Gaussian when all free and normal with location held. |
| `nig-side` | 3 | Skew-Cauchy sides. Combine the regular side fit with the heavy-tail statistic giving an inward gap of order n⁻². |
| `nig-cauchy` | 3 | Cauchy. Use one signed Poisson process for both shape and tilt, jointly with the Gaussian location and scale scores. |
| `nig-levy` | 2 | At a Lévy corner, combine the tempering estimate with the independent Gaussian decision between finite NIG and positive-rate inverse Gaussian. |
| `nig-ig` | 1 | Positive-rate inverse Gaussian. Close the global comparison and exact selection from the transverse score. The written proof also treats one additional mask outside this inventory. |
| `sharp` | 2 | Pareto IV with threshold and scale held. Two atlas entries describe the same experiment. Show strict dominance of the sharp limit and recover the exponential rate. |
| `gamma` | 2 | Generalized beta at the log-gamma limit. Use the squared power coordinate for upper shape different from one. With upper shape held at one only the product is identified. |
| `alias` | 2 | Tukey uniform representations with free shape and scale. Prove the exact shape-one decision and the smaller clearance on the other branch. |
| `ridge` | 1 | Generalized beta at upper shape one with all shapes free. Control the expanding scan in log power and both ends of the scan. |
| `contact` | 1 | Tukey with shape and scale held above the shape-one transition, excluding the uniform aliases. Compare the two contacts across the change at shape three halves. |

The [NIG guide](../evaluations/2026-12-13-nig-guide.md) explains why its
12 rows require several arguments. The [smoothing theorem](../evaluations/2026-12-13-smoothing.md)
and the [two-piece half proof](../evaluations/2026-12-13-twopiece-half.md)
are the most direct comparison for the first two routes.

## What the envelope proof gives

Take any real function on the line. At all but countably many points,
any two differentiable functions touching it locally from below have
the same slope. No derivative of the envelope is required. If the two
slopes differ, choose two rational slopes strictly between them. After
subtracting either rational linear function, the envelope has a minimum
at the contact on one common interval with rational endpoints. Those
four rationals can certify at most one point, by comparing the two
minimum inequalities at any proposed pair of points.

[Envelope.countable_exceptions](../../lean/Asymptotics/Basic/EnvelopeSlope.lean)
proves this statement. For a jointly lower semicontinuous envelope the
[minimum graphs](../../lean/Asymptotics/Basic/MinGraph.lean) give a measurable
cover of the exceptional set, so Fubini applies even without a measurable
choice of optimizers. [Envelope.ae_pair](../../lean/Asymptotics/Basic/EnvelopePair.lean)
gives both slopes simultaneously for two atomless coordinates under a
product reference measure.

### Application to the half-family limit

With ordered arrivals $E_0,E_1,\ldots$ indexed from zero in Lean, the
best hard trial has value $E_0$. A positive width $A$ and join $D$ give

$$
D-A-\sum_i L\left(\frac{(D-E_i)_+}{A}\right).
$$

Here $L(x)=(x/c)^\nu$ or
$L(x)=(\nu+1)\log(1+(x/c)^2/\nu)/2$, with positive $c,\nu$.
Fix $s=E_{k+1}>0$, restrict $D\le s$ and put $j=D/s$, $a=A/s$, $u=E_0/s$.
Later marks cost zero. Vary $s$ while holding all ratios fixed.
Its slope gives $q=j-a$ on a positive trial and $u$ on the hard trial.
A positive trial matching or beating the hard value must have $q\ge u$ since the
costs are nonnegative. Then $j=q+a>u$, so the first penalty is strictly
positive and $q>u$. The scale slopes therefore exclude a tie between
the hard trial and a positive winner almost surely.

At fixed $q>u$, varying $u$ gives slope $v L'(1+(q-u)v)$ for $v=1/a$.
It increases strictly with $v$ for both losses, even for powers below
one. Hence the slopes determine the width and then the join. A contact
at any other mark needs no derivative.

* [ThinEdge.window_winner](../../lean/Asymptotics/Families/EdgeWindow.lean)
  gives **existence and uniqueness** almost surely on a finite window
  with positive last mark and a joint density. The [attainment proof](../../lean/Asymptotics/Families/EdgeAttain.lean)
  confines any strict improvement to a compact rectangle. The [change to ratios](../../lean/Asymptotics/Families/EdgeRatio.lean)
  preserves null sets.
* [ThinEdge.power_path and student_path](../../lean/Asymptotics/Families/EdgeGlobal.lean)
  give **at most one** winner almost surely for monotone divergent
  arrivals with absolutely continuous finite windows. Any two winners
  fit in a common window. Existence follows if the joins of all trials
  matching or beating the hard trial are bounded above. The two path
  theorems leave that bound and the verification of the arrival
  hypotheses for a particular process to the caller.

### Confinement and the Poisson winner

For every fixed $\nu>0$, [power_winner and student_winner](../../lean/Asymptotics/Families/EdgeWinner.lean)
give **exactly one maximizer almost surely** for the full infinite
criterion under independent rate-one exponential spacings. This includes
the hard trial. The proof uses the [power](../../lean/Asymptotics/Families/EdgePowerMass.lean)
and [Student](../../lean/Asymptotics/Families/EdgeStudentMass.lean) half-density
heights at zero for $c$. These make $\int_0^\infty e^{-L(t)}\,dt=1$.
The shape and scale cannot both be chosen arbitrarily in this step.

The main deterministic result is a bound valid for every $D\in\mathbb R$
and $A>0$ on a single path. Write $F(D,A)$ for the criterion above.
For $E_i/(i+1)\to1$, there are $1<r<b$ and a finite $K$ with

$$
rF(D,A)+(b-r)D+(r-1)A\le K.
$$

Here is why both coefficients can be made strictly positive.

1. [Integral bound](../../lean/Asymptotics/Families/EdgeIntegral.lean).
   Choose $T>0$ beyond which $L\ge2$. Up to $T$, the inequality
   $L\ge1-e^{-L}$ saves at least the unused tail mass
   $\delta=\int_T^\infty e^{-L(t)}\,dt>0$ over the bound $x-1$
   on $\int_0^x L(t)\,dt$. Take $1<b<\min(2,1+\delta/T)$.
   Then $\int_0^x L(t)\,dt\ge bx-1$ for every $x\ge0$, extending
   beyond $T$ by $L\ge2$.
2. [Grid comparison](../../lean/Asymptotics/Families/EdgeGrid.lean).
   Choose $1<r<b$. Unit rate gives $E_i\le M+ri$ for a finite $M$.
   For $D\ge M$ put $n=\lfloor(D-M)/r\rfloor$. Since $L$ is
   nondecreasing, the first $n$ marks cost at least
   $\sum_{j=1}^n L(rj/A)\ge bn-A/r$ by the right rectangle sum.
   [prefix_bound](../../lean/Asymptotics/Families/EdgeBound.lean) also works
   for finite data whenever those $n$ marks satisfy the same upper bound.
3. [Uniform bound](../../lean/Asymptotics/Families/EdgeConfine.lean).
   Substitute $rn>D-M-r$ to get the display with $K=b(M+r)$.
   For $D<M$ it follows directly from nonnegative costs. Every trial
   matching the hard value also satisfies $D\ge E_0+A$, so the
   competitive joins and widths are bounded.

The [clock construction](../../lean/Asymptotics/Families/EdgeClock.lean)
uses the strong law and a [linear change of coordinates](../../lean/Asymptotics/Families/EdgePrefix.lean)
from independent spacings to ordered marks. This discharges the arrival
hypotheses. [eventual_winners](../../lean/Asymptotics/Families/EdgeGlobal.lean)
gives exact equality of the rescaled finite-window maximizer set and
the full set for all sufficiently large windows. The cutoff depends on
the path. These windows are restrictions of the limiting criterion.

### From arrivals to iid samples

Work in the [unit broad-scale coordinates](../evaluations/2026-12-13-twopiece-half.md#coordinates)
with true shape $v$ and density height $c$. Put $Y_i=ncX_i$, $D=ncd$,
$A=na$ and write $w$ for the occupied width. For fitted shape $u$ let
$L_u(x)=\phi_u(x/c)$, keeping $c$ fixed at truth. The two
[half-density instances](../../lean/Asymptotics/Families/EdgeDensity.lean)
are normalized for every positive true shape. Restrictions on fitted
parameters and the availability of held moments still apply.

[power_sample and student_sample](../../lean/Asymptotics/Families/EdgeSample.lean)
give positive constants $\delta,\epsilon,C$. For every $n\ge1$ and
$B>0$, outside a set of outer probability at most $C/B$, **one bound
holds for all local trials at once**. The domain is
$|u-v|<\delta$, $D<\delta n$, $0\le A\le\delta n$, $0<w\le1+\delta$.
A hard trial ($A=0$) requires $D\le\min_iY_i$. Write $H$ for the change
in the broad-side log likelihood. If $H\le D+\epsilon|D|+U$, then

$$
H-n\log(1+A/(nw))-\sum_i L_u((D-Y_i)_+/A)
+\epsilon(|D|+A)\le C(B+2)+U.
$$

The sum is zero at an admissible hard trial. In particular, if the bulk
allowance is $U-a t^2$ with $a>0$ and the trial's gain is at least $-V$,
[Margin.competitive](../../lean/Asymptotics/Families/EdgeSample.lean)
bounds $\epsilon(|D|+A)+a t^2$ by $C(B+2)+U+V$. Here $t$ can be the
root-$n$ regular displacement. The bulk inequality is a premise of this
general result. The next section supplies it for held shape.

* [moving_gain](../../lean/Asymptotics/Families/EdgeMoving.lean) retains
  one slope strictly above one for all nearby shapes. Uniform continuity
  suffices on a compact residual interval. Monotonicity controls its tail.
* The [count bound](../../lean/Asymptotics/Families/EdgeSampleCount.lean)
  gives at least $z/r-B$ observations of depth at most $z$ throughout
  the local window. Thus the zero-based order statistic of rank $i$
  is at most $r(B+1+i)$ when this threshold is inside the window.
  [Sorting with ties](../../lean/Asymptotics/Families/EdgeOrder.lean) and
  the [finite grid estimate](../../lean/Asymptotics/Families/EdgeEmpirical.lean)
  yield the same two positive coefficients as on the infinite path.
  The proof uses an empirical count event directly.
* The [log normalizer](../../lean/Asymptotics/Families/EdgeNormalizer.lean)
  costs at least $(1-\epsilon)A$ locally. The [remaining margin](../../lean/Asymptotics/Families/EdgeMargin.lean)
  absorbs this error and the error in the join term.

### Broad-side expansion

[Equation (7)](../evaluations/2026-12-13-twopiece-half.md#2-broad-side-expansion-and-ordered-depths)
splits the occupied side into a change at a fixed join and a translation.
Let $\mathcal B_n(d,b,u)$ sum the log densities of the half family at
scale $b$ and shape $u$, evaluated at $(X_i-d)_+$. For both families
and every $v>0$, the [translation theorems](../../lean/Asymptotics/Families/BroadFamilies.lean)
give

$$
\left|\mathcal B_n(d,b,u)-\mathcal B_n(0,b,u)-ncd\right|
\le \epsilon n|d|.
$$

Almost surely, for each $\epsilon>0$ there is a neighborhood of $(0,1,v)$
on which this holds for all sufficiently large $n$. This includes
data-dependent choices, either sign of $d$, and $d=0$. The analytic
result allows moving shapes even below the GED fitting bound.

* [Clipped secants](../../lean/Asymptotics/Families/BroadContinuous.lean)
  extend continuously at zero displacement for every positive observation.
  For [concave powers](../../lean/Asymptotics/Families/BroadPower.lean),
  $1-z^u\le 1-z$ on $[0,1]$ controls an entire segment reaching the join.
  Over $v/2\le u\le 2v$ the smallest exponent in the
  [GED envelope](../../lean/Asymptotics/Families/BroadPowerEnvelope.lean)
  is $v/2-1>-1$. [Student](../../lean/Asymptotics/Families/BroadStudent.lean)
  has a constant envelope.
* [Integrating the negative density derivative](../../lean/Asymptotics/Families/BroadMean.lean)
  gives the coefficient $c$. The [local uniform strong law](../../lean/Asymptotics/Local/UniformSum.lean)
  then gives the [shift expansion](../../lean/Asymptotics/Families/BroadShift.lean).
  Only integrability of the envelope is needed. For GED $v\le 1/2$
  the spatial derivative has infinite second moment.

**Held shape.** Put $r=\log b$, $H=\mathcal B_n(d,e^r,v)-\mathcal B_n(0,1,v)$
and $Z_n=n^{-1/2}\sum_i S(X_i)$. The [joint expansion](../../lean/Asymptotics/Families/BroadExpansion.lean)
has the same almost-sure local quantifiers and gives

$$
\left|H-D-\sqrt n\,r Z_n+\tfrac12 n I r^2\right|
\le \epsilon n(|d|+r^2).
$$

| Half law | Log-scale score $S(x)$ | $I=E[S^2]$ |
|---|---|---|
| [GED](../../lean/Asymptotics/Families/BroadPowerScale.lean) | $v x^v-1$ | $v$ |
| [Student](../../lean/Asymptotics/Families/BroadStudentScale.lean) | $(v+1)x^2/(v+x^2)-1$ | $2v/(v+3)$ |

Both scores are centered and their variances equal the expected negative
second derivatives. The [scalar embedding](../../lean/Asymptotics/Basic/ScalarScore.lean)
turns these identities into the score hypotheses of the joint limit below
via `power_moments` and `student_moments`.

On the sample margin event above, [BroadExpansion.competitive](../../lean/Asymptotics/Families/BroadCompetitive.lean)
gives, eventually for all sufficiently local held-shape trials with gain
at least $-V$ and $w=e^r$,

$$
\epsilon(|D|+A)+\tfrac14 n I r^2
\le C(B+2)+2 Z_n^2/I+V .
$$

This includes admissible hard trials. The expansion radius can depend on
the sample path. The $C/B$ probability bound concerns the margin event
alone. Global localization still needs a separate argument.

### Joint limit on compact sets of positive widths

Assume [ScoreMoments](../../lean/Asymptotics/Basic/Gaussian.lean) for a
finite-dimensional score with information $J$. Let $Z_n$ be its normalized
sum. On any compact metric trial space take continuous $D,A,u,\eta$ with
$A,u>0$ and $D\le cR$ for some $R>0$. The [joint law](../../lean/Asymptotics/Families/EdgeJoint.lean)
and [field_limit](../../lean/Asymptotics/Families/EdgeField.lean) give weak
convergence in the uniform topology of

$$
D-A-\sum_i L_u((D-Y_i)_+/A)+\eta^\top Z_n-\tfrac12\eta^\top J\eta .
$$

The limiting marks come from a Poisson count of mean $cR$ and independent
uniform positions on $(0,cR)$, with an independent $Z\sim N(0,J)$ in
place of $Z_n$. Lean uses positions on $(0,R)$ multiplied by $c$ inside
the crossing mark. This is an approximating field. The compact theorem
keeps widths away from zero even though the sample bound includes zero.

### Next proof

For held shape, transfer the approximating field to the sample likelihood
on compact sets, then treat widths tending to zero and exact branch
selection. For free shape, supply the two-coordinate quadratic expansion,
score moments and restrictions from the held moments. Both routes need
global localization and recovery of the reported coefficients.

**Exception within two rows.** At SGED shape one with mean and
standard deviation held, the constrained first-order fit has an interval
of maximizers. It requires the [separate second-order argument](../../lean/Asymptotics/Families/HalfFaceLaplaceHeld.lean).
The new results do not change any coverage label.

## Verification

Run `python3 dev/research/asymptotics-coverage/global_map.py --check`
to compare row keys, sources, starting modules and route counts. The
two targeted Lean builds below passed. The audits covered 214 theorem
declarations in the first 39 modules and 107 in the next 16. They found only
`propext`, `Classical.choice` and `Quot.sound`
among their transitive axioms.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Basic.EnvelopePair \
  Asymptotics.Basic.EnvelopeSlope \
  Asymptotics.Basic.MinGraph \
  Asymptotics.Basic.ScoreNorm \
  Asymptotics.Basic.TouchSlopes \
  Asymptotics.Families.EdgeAttain \
  Asymptotics.Families.EdgeBound \
  Asymptotics.Families.EdgeClock \
  Asymptotics.Families.EdgeConfine \
  Asymptotics.Families.EdgeContinuous \
  Asymptotics.Families.EdgeDensity \
  Asymptotics.Families.EdgeEmpirical \
  Asymptotics.Families.EdgeFamily \
  Asymptotics.Families.EdgeField \
  Asymptotics.Families.EdgeGlobal \
  Asymptotics.Families.EdgeGrid \
  Asymptotics.Families.EdgeIntegral \
  Asymptotics.Families.EdgeJoint \
  Asymptotics.Families.EdgeLoss \
  Asymptotics.Families.EdgeMargin \
  Asymptotics.Families.EdgeMark \
  Asymptotics.Families.EdgeMoving \
  Asymptotics.Families.EdgeNormalizer \
  Asymptotics.Families.EdgeOrder \
  Asymptotics.Families.EdgePath \
  Asymptotics.Families.EdgePowerLoss \
  Asymptotics.Families.EdgePowerMass \
  Asymptotics.Families.EdgePrefix \
  Asymptotics.Families.EdgeProfile \
  Asymptotics.Families.EdgeRatio \
  Asymptotics.Families.EdgeSample \
  Asymptotics.Families.EdgeSampleCount \
  Asymptotics.Families.EdgeSpacings \
  Asymptotics.Families.EdgeStudentLoss \
  Asymptotics.Families.EdgeStudentMass \
  Asymptotics.Families.EdgeTouch \
  Asymptotics.Families.EdgeUnique \
  Asymptotics.Families.EdgeWindow \
  Asymptotics.Families.EdgeWinner
```

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Basic.ScalarScore \
  Asymptotics.Families.BroadBasic \
  Asymptotics.Families.BroadCompetitive \
  Asymptotics.Families.BroadContinuous \
  Asymptotics.Families.BroadExpansion \
  Asymptotics.Families.BroadFamilies \
  Asymptotics.Families.BroadMean \
  Asymptotics.Families.BroadPower \
  Asymptotics.Families.BroadPowerEnvelope \
  Asymptotics.Families.BroadPowerScale \
  Asymptotics.Families.BroadScale \
  Asymptotics.Families.BroadScaleTaylor \
  Asymptotics.Families.BroadShift \
  Asymptotics.Families.BroadStudent \
  Asymptotics.Families.BroadStudentScale \
  Asymptotics.Local.UniformSum
```
