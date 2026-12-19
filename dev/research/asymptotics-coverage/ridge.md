# Generalized beta with all shapes free at the exponential ridge

[Coverage](README.md) · [Written likelihood proof](../evaluations/2026-12-13-genbeta-ridge.md) ·
[Scan](../evaluations/2026-12-13-genbeta-scan.md) · [Sparse end](../evaluations/2026-12-13-genbeta-sparse.md)

Both [remaining rows](written.csv) have the same truth. Hold the endpoint $b$
fixed, let $Y=\lambda_0\log(b/X)$ be standard exponential and write $a$ for
the power divided by $\lambda_0$. The other two parameters are the product
rate $\lambda=pa$ and the upper shape $q$. At $q=1$ the likelihood depends
only on $\lambda$. Freeing $q$ lets the fit search for the largest fluctuation
in a family of scores.

## Selection is proved

Start at [selection](../../lean/Asymptotics/Families/GenBetaRidgeSelection.lean)
in `Asymptotics.GenBetaRidge`. Its only sampling input is an iid
standard exponential sample. With probability tending to one, a finite
maximizer exists. **Every** ordinary maximizer is off the ridge and
beats every gamma and feasible shifted exponential competitor, including
a shift exactly at the sample minimum. These are the two faces in the
[fixed endpoint comparison](../evaluations/2026-12-13-genbeta-global.md#model-and-assertions).

Put $L=\log n$, $\ell=\log L$, $J=[10\ell,L-10\ell]$ and $I=2\zeta(3)$.
Write $D_*$ for the maximized total log likelihood minus the maximized
exponential log likelihood, and $\tilde\lambda=1/\bar Y$. Define
$$
 f(x)=\log(1-e^{-x}),\quad Z=\sum_i(1-Y_i)/\sqrt n,\qquad
 X(t)=\sqrt{e^t/(nI)}\sum_i\{f(e^tY_i)-E f(e^tY_i)\}.
$$
Lean's `scan x a` is $X(\log a)$. Let $M_n=\max_{t\in J}X(t)^2/2$.
For **every** winner write $t=\log\hat a$ and
$w=\sqrt{nI/\hat a}(\hat q-1)$. On events of probability tending to one,
$t\in J$ and $D_*>\ell/2$. For deterministic $\epsilon_n\to0$ the
[comparison](../../lean/Asymptotics/Families/GenBetaRidgeReduction.lean) gives
$$
\begin{aligned}
 M_n-X(t)^2/2 &\le 2\epsilon_n, &
 |D_*-M_n|&\le 4\epsilon_n,\\
 (\sqrt n(\hat\lambda-1)-Z)^2+(w-X(t))^2&\le4\epsilon_n, &
 (\hat q-1)X(t)&>0,\\
 |w^2/2-D_*|&\le 4\epsilon_n+\sqrt{\ell^2\epsilon_n}\to0 .
\end{aligned}
$$
The [rate equation](../../lean/Asymptotics/Families/GenBetaRidgeEquation.lean)
also yields, uniformly over all maximizing choices,
$$
 \frac{\hat a(\hat\lambda-\tilde\lambda)}{\hat q-1}
 \longrightarrow_P \frac{\pi^2}{6}.
$$

[Escape](../../lean/Asymptotics/Families/GenBetaRidgeEscape.lean) gives
$\hat a\to\infty$, $\hat p\to0$, $\hat q\to1$, $\hat\lambda\to1$ and
$D_*\to\infty$ in probability simultaneously for all winners. For any
a.e. measurable product rate that maximizes with probability tending to
one, [product_limit](../../lean/Asymptotics/Families/GenBetaRidgeProduct.lean)
gives $\sqrt n(\hat\lambda-1)\Rightarrow N(0,1)$. In original units
$\hat\lambda$ here is the fitted product divided by the true product.

The proof works in standardized log distances. It neither needs a
uniqueness assertion nor constructs a measurable maximizing selection.
Both rows retain written status pending the **joint** limit for the
centered height, location, sign and product rate.

## Why a central power wins

The earlier [conditional reduction](../../lean/Asymptotics/Families/GenBetaRidgeResult.lean)
asked for three estimates. All three now hold under iid sampling.

| Estimate | Checked argument |
| --- | --- |
| Outer likelihood improvement $\le\ell/2$ | [Compact curvature](../../lean/Asymptotics/Families/GenBetaRidgeCurvature.lean), [intermediate powers](../../lean/Asymptotics/Families/GenBetaRidgeIntermediate.lean) and [sparse powers](../../lean/Asymptotics/Families/GenBetaRidgeSparseLimit.lean) cover the ordinary fits outside $J$. [Gamma approximation](../../lean/Asymptotics/Families/GenBetaRidgeGamma.lean) and [shift control](../../lean/Asymptotics/Families/GenBetaRidgeShift.lean) cover the boundary fits. |
| Central $\lvert X\rvert\le\ell/2$ | [Two fixed shape trials](../../lean/Asymptotics/Families/GenBetaRidgeScanTail.lean) and the [likelihood-ratio bound](../../lean/Asymptotics/Families/GenBetaRidgeMarkov.lean) give a pointwise tail of $2e^{-3\ell}$ at $\ell/3$. A [deterministic mesh](../../lean/Asymptotics/Families/GenBetaRidgeMesh.lean) of at most $2L^{3/2}$ points approximates the full scan within $1/\ell$ with high probability. |
| Central $M_n\ge 3\ell/4$ | A [second-moment argument](../../lean/Asymptotics/Families/GenBetaRidgeLower.lean) finds a positive excursion on widely spaced powers. It requires no Gaussian coupling. |

### The lower bound

Use the [spaced grid](../../lean/Asymptotics/Families/GenBetaRidgeSpaced.lean)
$t_j=10j\ell$ for $1\le j\le m=\lfloor L/(10\ell)\rfloor-2$. At each
point give the score a [clipped exponential weight](../../lean/Asymptotics/Families/GenBetaRidgeTruncate.lean)
$$
 T_j=e^{dX(t_j)-d^2/2}
 1_{\{1.25\sqrt\ell\le X(t_j)\le1.35\sqrt\ell\}},
 \qquad d=1.30\sqrt\ell .
$$
Comparing [exponential moments](../../lean/Asymptotics/Families/GenBetaRidgeModerate.lean)
at the two edges of the band shows that the mean is at least
$e^{-\epsilon_n}-2e^{\epsilon_n-\ell/800}$. Clipping makes
$E T_j^2\le e^{0.95\ell+\epsilon_n}=o(m)$.

The scores share the same observations. For $a<b$ with $L^4a\le b$,
the [kernel bound](../../lean/Asymptotics/Families/GenBetaRidgeCross.lean)
gives $\sqrt{ab}\,E[f(aY)f(bY)]\le C/L$. The
[two-power tilt](../../lean/Asymptotics/Families/GenBetaRidgePair.lean)
then bounds $E T_i T_j$ by $\exp(2\epsilon_n+O(\ell/L))$ for $i\ne j$.
Thus $E[(m^{-1}\sum_jT_j-1)^2]\to0$. With high probability at least one
weight is positive. Its score already gives $X^2/2\ge 25\ell/32>3\ell/4$.
This argument establishes selection without identifying the winning sign.

### Why the outer powers lose

* On $0<a\le A$ use the centered log kernel after subtracting $\log a$.
  Its limit at zero uses $\log Y$. The [score directions](../../lean/Asymptotics/Families/GenBetaRidgeCoercive.lean)
  have uniformly positive absolute first moments on the unit sphere.
  The inequality $E e^S\ge1+(E|S|)^2/8$ for centered $S$ gives curvature.
  [Chaining](../../lean/Asymptotics/Families/GenBetaRidgeCompact.lean)
  bounds the score on the entire compact interval.
* From a suitable fixed $A$ to $n/\ell^{3/4}$ the two outer log intervals
  have combined length at most $20\ell$. The [fourth-moment bounds](../../lean/Asymptotics/Families/GenBetaRidgeOscillation.lean)
  give an envelope $\ell^{5/16}$ there. The quadratic approximation
  keeps the mixed term of order $R^2/\sqrt a$ separate from the cubic
  error on the box of radius $R=2\ell^{5/16}$. Concavity excludes more
  distant trials.
* Above $n/\ell^{3/4}$ the [sparse tail](../../lean/Asymptotics/Families/GenBetaRidgeSparseTail.lean)
  and [uniform rate exclusion](../../lean/Asymptotics/Families/GenBetaRidgeExclude.lean)
  suffice. Lean proves the bound for any diverging cutoff $b_n$ with
  $n/b_n=o(\ell)$. The wider range and sharper order in the written
  sparse argument remain separate.

## Next parallel tasks

The target is the [marked scan theorem](../evaluations/2026-12-13-genbeta-scan.md#statement).
It must cover points within $o_P(1)$ of the peak in **value**, since this
is what maximum likelihood supplies. The following finite-grid route is a
proposal. It avoids relying on a strong empirical-process coupling.

1. Construct smooth inner and outer tests for rectangles at width $\ell^{-2}$.
   The [general Lindeberg comparison](../../lean/Asymptotics/Basic/LindebergReplace.lean)
   already bounds the expectation error by
   $M d^2\sum_i\delta_i+C d^3\sum_i\rho_i$ for $d$ coordinates, matched
   means, entrywise second-moment errors $\delta_i$ and coordinate third
   moment bounds $\rho_i$. Target $M=O(\ell^4)$ and $C=O(\ell^6)$.
2. Construct independent Gaussian rows for the stationary grid and independent
   bulk. Show $\sum_i\delta_i,\sum_i\rho_i=O(L^{-5})$ using the central
   cutoffs and the kernel moments. The checked mesh has $d=O(L^{3/2})$,
   so both comparison costs should vanish. Verify interpolation for the
   Gaussian grid as well.
3. Use the [stationary kernel](../../lean/Asymptotics/Families/GenBetaRidgeStationary.lean)
   and its [derivative](../../lean/Asymptotics/Families/GenBetaRidgeDerivative.lean).
   The kernel has unit squared norm, correlation strictly below one in
   absolute value off zero and tending to zero at infinity, and derivative
   energy $\kappa^2=\zeta(2)/\zeta(3)-5/4>0$. Prove the local correlation
   expansion, decay rate and the [one-block excursion estimates](../evaluations/2026-12-13-genbeta-scan.md#3-high-excursions-on-one-block).
4. Combine sign-specific maxima on finitely many macroscopic intervals.
   The target centering in half-square units is $\log(L\kappa/\pi)$.
   Separate the winning cell and sign, refine the partition, and transfer
   the joint Gumbel, uniform, fair sign and Gaussian law through selection.
   Check the stronger shrinking diameter statement and almost sure
   uniqueness separately.

## Verification

The following 63 modules were checked with their imports. The axiom audit
of their 211 public theorems and lemmas reported only `propext`,
`Classical.choice` and `Quot.sound`. The aggregate import file was
updated separately.

```sh
LEAN_NUM_THREADS=1 nice -n 10 taskset -c 1-3 python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Basic.LindebergReplace \
  Asymptotics.Families.GenBetaRidgeBaseline \
  Asymptotics.Families.GenBetaRidgeBasic \
  Asymptotics.Families.GenBetaRidgeCenteredIncrement \
  Asymptotics.Families.GenBetaRidgeCentral \
  Asymptotics.Families.GenBetaRidgeCoercive \
  Asymptotics.Families.GenBetaRidgeCompact \
  Asymptotics.Families.GenBetaRidgeCounts \
  Asymptotics.Families.GenBetaRidgeCross \
  Asymptotics.Families.GenBetaRidgeCrossScale \
  Asymptotics.Families.GenBetaRidgeCurvature \
  Asymptotics.Families.GenBetaRidgeDerivative \
  Asymptotics.Families.GenBetaRidgeEquation \
  Asymptotics.Families.GenBetaRidgeEscape \
  Asymptotics.Families.GenBetaRidgeExclude \
  Asymptotics.Families.GenBetaRidgeExpansion \
  Asymptotics.Families.GenBetaRidgeFourth \
  Asymptotics.Families.GenBetaRidgeGamma \
  Asymptotics.Families.GenBetaRidgeIncrements \
  Asymptotics.Families.GenBetaRidgeInformation \
  Asymptotics.Families.GenBetaRidgeIntermediate \
  Asymptotics.Families.GenBetaRidgeJensen \
  Asymptotics.Families.GenBetaRidgeLift \
  Asymptotics.Families.GenBetaRidgeLikelihood \
  Asymptotics.Families.GenBetaRidgeLocalize \
  Asymptotics.Families.GenBetaRidgeLower \
  Asymptotics.Families.GenBetaRidgeMarkov \
  Asymptotics.Families.GenBetaRidgeMesh \
  Asymptotics.Families.GenBetaRidgeMeshUpper \
  Asymptotics.Families.GenBetaRidgeMixture \
  Asymptotics.Families.GenBetaRidgeModerate \
  Asymptotics.Families.GenBetaRidgeMoments \
  Asymptotics.Families.GenBetaRidgeOscillation \
  Asymptotics.Families.GenBetaRidgeOuter \
  Asymptotics.Families.GenBetaRidgePair \
  Asymptotics.Families.GenBetaRidgePairLift \
  Asymptotics.Families.GenBetaRidgePartition \
  Asymptotics.Families.GenBetaRidgeProduct \
  Asymptotics.Families.GenBetaRidgeProfile \
  Asymptotics.Families.GenBetaRidgeRank \
  Asymptotics.Families.GenBetaRidgeRecover \
  Asymptotics.Families.GenBetaRidgeReduction \
  Asymptotics.Families.GenBetaRidgeResult \
  Asymptotics.Families.GenBetaRidgeScale \
  Asymptotics.Families.GenBetaRidgeScanIncrement \
  Asymptotics.Families.GenBetaRidgeScanMoment \
  Asymptotics.Families.GenBetaRidgeScanTail \
  Asymptotics.Families.GenBetaRidgeScore \
  Asymptotics.Families.GenBetaRidgeSecond \
  Asymptotics.Families.GenBetaRidgeSelection \
  Asymptotics.Families.GenBetaRidgeShift \
  Asymptotics.Families.GenBetaRidgeSlice \
  Asymptotics.Families.GenBetaRidgeSpaced \
  Asymptotics.Families.GenBetaRidgeSparse \
  Asymptotics.Families.GenBetaRidgeSparseLimit \
  Asymptotics.Families.GenBetaRidgeSparseTail \
  Asymptotics.Families.GenBetaRidgeStationary \
  Asymptotics.Families.GenBetaRidgeStrips \
  Asymptotics.Families.GenBetaRidgeTilt \
  Asymptotics.Families.GenBetaRidgeTruncate \
  Asymptotics.Families.GenBetaRidgeUnit \
  Asymptotics.Families.GenBetaRidgeVariance \
  Asymptotics.Families.GenBetaRidgeWindow
```
