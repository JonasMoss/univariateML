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
for the limiting optimization. Sample confinement comes next. The nine smoothing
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
| `thin-side` | 22 | SGED and two-piece Student. Confine the sample join and width, transfer the Poisson winner and independent regular fit, then prove exact width and shape selection under each hold. |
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

### Next proof

Transfer the bound to [intermediate order statistics](../evaluations/2026-12-13-twopiece-half.md#3-confining-all-optimizers)
and control the moving loss and the broad-side likelihood uniformly.
Then combine the [marked path and bulk scores](../../lean/Asymptotics/Families/HalfFaceJointLaw.lean)
with sample confinement, exact zero-width selection and recovery of held
moments. **Exception within two rows.** At SGED shape one with mean and
standard deviation held, the constrained first-order fit has an interval
of maximizers. It requires the [separate second-order argument](../../lean/Asymptotics/Families/HalfFaceLaplaceHeld.lean).
The new results do not change any coverage label.

## Verification

Run `python3 dev/research/asymptotics-coverage/global_map.py --check`
to compare row keys, sources, starting modules and route counts. The
targeted Lean build below passed. An audit of the 128 theorem declarations
in these 26 modules found only `propext`, `Classical.choice` and `Quot.sound`
among their transitive axioms.

```sh
python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Basic.EnvelopePair \
  Asymptotics.Basic.EnvelopeSlope \
  Asymptotics.Basic.MinGraph \
  Asymptotics.Basic.TouchSlopes \
  Asymptotics.Families.EdgeAttain \
  Asymptotics.Families.EdgeBound \
  Asymptotics.Families.EdgeClock \
  Asymptotics.Families.EdgeConfine \
  Asymptotics.Families.EdgeContinuous \
  Asymptotics.Families.EdgeGlobal \
  Asymptotics.Families.EdgeGrid \
  Asymptotics.Families.EdgeIntegral \
  Asymptotics.Families.EdgeLoss \
  Asymptotics.Families.EdgePath \
  Asymptotics.Families.EdgePowerLoss \
  Asymptotics.Families.EdgePowerMass \
  Asymptotics.Families.EdgePrefix \
  Asymptotics.Families.EdgeProfile \
  Asymptotics.Families.EdgeRatio \
  Asymptotics.Families.EdgeSpacings \
  Asymptotics.Families.EdgeStudentLoss \
  Asymptotics.Families.EdgeStudentMass \
  Asymptotics.Families.EdgeTouch \
  Asymptotics.Families.EdgeUnique \
  Asymptotics.Families.EdgeWindow \
  Asymptotics.Families.EdgeWinner
```
