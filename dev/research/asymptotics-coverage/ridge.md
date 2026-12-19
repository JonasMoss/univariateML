# Generalized beta with all shapes free at the exponential ridge

[Coverage](README.md) · [Written likelihood proof](../evaluations/2026-12-13-genbeta-ridge.md) ·
[Scan](../evaluations/2026-12-13-genbeta-scan.md) · [Sparse end](../evaluations/2026-12-13-genbeta-sparse.md)

Both [remaining rows](written.csv) have the same truth. Hold the endpoint $b$
fixed, let $Y=\lambda_0\log(b/X)$ be standard exponential and write $a$ for
the power divided by $\lambda_0$. The other two parameters are the product
rate $\lambda=pa$ and the upper shape $q$. At $q=1$ the likelihood depends
only on $\lambda$. Freeing $q$ lets the fit search for the largest fluctuation
in a family of scores.

## Where the Lean proof stands

Start at [reduction_iid](../../lean/Asymptotics/Families/GenBetaRidgeResult.lean)
in `Asymptotics.GenBetaRidge`. Put $L=\log n$, $\ell=\log L$,
$J=[10\ell,L-10\ell]$, $b_n=n/\ell^{3/4}$ and $I=2\zeta(3)$. Write
$D(a,\lambda,q)$ for **total** log likelihood minus the fitted exponential
log likelihood. Use
$$
 f(x)=\log(1-e^{-x}),\quad Z=\sum_i(1-Y_i)/\sqrt n,\qquad
 X(t)=\sqrt{e^t/(nI)}\sum_i\{f(e^tY_i)-E f(e^tY_i)\}.
$$
Lean's `scan x a` is $X(\log a)$. The theorem gives a high-probability
event on which the following **implication** holds. The three hypotheses in
`Remaining` are

1. $|X(t)|\le\ell/2$ throughout $J$.
2. $X(t)^2/2\ge 3\ell/4$ somewhere in $J$.
3. $D(a,\lambda,q)\le\ell/2$ whenever $0<a<b_n$ and $\log a\notin J$,
   simultaneously for all positive $\lambda,q$.

Then the ordinary maximum exists. **Every** maximizing triple has
$t=\log\hat a\in J$. Put $D_*=D(\hat a,\hat\lambda,\hat q)$ and
$w=\sqrt{nI/\hat a}(\hat q-1)$. The [comparison](../../lean/Asymptotics/Families/GenBetaRidgeReduction.lean)
gives, for deterministic errors $\epsilon_n\to0$,
$$
\begin{aligned}
 \sup_J X^2/2-X(t)^2/2 &\le 2\epsilon_n, &
 |D_*-X(t)^2/2|&\le 2\epsilon_n,\\
 (\sqrt n(\hat\lambda-1)-Z)^2+(w-X(t))^2&\le4\epsilon_n, &
 (\hat q-1)X(t)&>0,\\
 |w^2/2-D_*|&\le 4\epsilon_n+\sqrt{\ell^2\epsilon_n}\to0 .
\end{aligned}
$$
Thus the remaining scan theorem must cover near-maximizers in **value**.
The implication alone gives neither the probability of the three hypotheses
nor comparison with the closure, uniqueness or the marked limit law.
Both rows retain written status.

### Independent pieces already checked

| Part | Lean entry points and scope |
| --- | --- |
| Likelihood | [Likelihood](../../lean/Asymptotics/Families/GenBetaRidgeLikelihood.lean) identifies the physical log density on positive data and proves strict concavity at each fixed power for $n>0$. |
| Score | [Score](../../lean/Asymptotics/Families/GenBetaRidgeScore.lean), [Information](../../lean/Asymptotics/Families/GenBetaRidgeInformation.lean) and [Variance](../../lean/Asymptotics/Families/GenBetaRidgeVariance.lean) give the tilt, exact mean, $I=2\sum_{k\ge1} k^{-3}$ and $\lvert a\operatorname{Var}f(aY)-I\rvert\le 3I/(2a)$. |
| Uniform expansion | [Partition](../../lean/Asymptotics/Families/GenBetaRidgePartition.lean) controls mixed log gamma increments. [Expansion](../../lean/Asymptotics/Families/GenBetaRidgeExpansion.lean) and [Window](../../lean/Asymptotics/Families/GenBetaRidgeWindow.lean) yield a deterministic error $O(\ell^3/L^4)$ on the entire scaled box of radius $\ell$ for every central power. |
| Attainment | [Profile](../../lean/Asymptotics/Families/GenBetaRidgeProfile.lean) uses concavity to control all trials from a local quadratic bound. [Central](../../lean/Asymptotics/Families/GenBetaRidgeCentral.lean) gives attainment over the continuum of powers. [Baseline](../../lean/Asymptotics/Families/GenBetaRidgeBaseline.lean) removes the common fitted gain. |
| Rate | [Recover](../../lean/Asymptotics/Families/GenBetaRidgeRecover.lean) recovers the product rate from almost everywhere convergence of log densities to an exponential log density. [Exclude](../../lean/Asymptotics/Families/GenBetaRidgeExclude.lean) proves a uniform loss of at least $\delta n$ relative to truth away from rate one with high probability. Powers may vary arbitrarily. |
| Sparse tail | [SparseTail](../../lean/Asymptotics/Families/GenBetaRidgeSparseTail.lean) bounds the gain over $q=1$ at the same rate. [SparseLimit](../../lean/Asymptotics/Families/GenBetaRidgeSparseLimit.lean) gives $D\le\eta\ell$ with high probability for each $\eta>0$, simultaneously for all positive rates and shapes and all $a\ge b_n$, whenever $b_n\to\infty$ and $n/b_n=o(\ell)$. This covers fewer powers than the written sparse proof. |

## Parallel tasks for the next round

These are proposed proof obligations. Each can start with its stated inputs
as explicit premises. The first milestone is to discharge `Remaining`
under iid sampling. The second is the joint law and global comparison.

1. **Moment bounds and interpolation.** For $1\le a=e^t\le n$ prove
   $E(|X(t)|^4+|X'(t)|^4)\le C(1+a/n)$. Integrate on unit intervals
   and use the fundamental theorem of calculus. Deliver a simultaneous
   score bound $\ell^{5/16}$ outside $J$ for $1\le a<b_n$ with high
   probability. The total log length is $O(\ell)$, giving failure
   probability $O(\ell^{-1/4})$. Also deliver the central mesh bound below.
2. **Intermediate powers.** Given task 1 and $|Z|\le\ell^{5/16}$, prove
   hypothesis 3 for $A\le a<b_n$ with a sufficiently large fixed $A$.
   Retain the mixed term $O(R^2/\sqrt a)$ in the partition estimate.
   At $R=K\ell^{5/16}$ the cubic term divided by $R^2$ is
   $O(R\sqrt{a/n})=o(1)$ and $R^2=o(\ell)$. Use concavity to exclude
   all larger trials. Bulk tightness follows from the exponential mean CLT.
3. **Compact powers.** Prove hypothesis 3 on $0<a\le A$ for arbitrary
   fixed $A$. Extend the centered statistic via
   $h_a(y)=\log((1-e^{-ay})/a)$ and $h_0(y)=\log y$. Show uniform
   tightness of the score and a positive lower curvature bound on the
   compact interval. Include the gamma competitor at zero.
4. **Gaussian comparison.** Prove a finite-dimensional replacement
   bound for joint rectangular probabilities of the scan grid and bulk.
   Task 1 controls interpolation. The proposed error calculation below
   gives a test before investing in strong approximation.
5. **Stationary Gaussian extremes.** Starting with the covariance in
   [section 2](../evaluations/2026-12-13-genbeta-scan.md#2-the-stationary-process-and-its-constants),
   establish the derivative variance $\kappa^2=\zeta(2)/\zeta(3)-5/4$
   and the one-block excursion estimates in section 3. Deliver the joint
   maxima for each sign on finitely many macroscopic intervals, centered
   in half-square units by $\log(L\kappa/\pi)$. With tasks 1 and 4 this
   should imply hypotheses 1 and 2 and the marked near-maximum law.
6. **Global transfer.** Bound every shifted exponential against the fitted
   baseline, combine with the gamma comparison from task 3 and check
   uniqueness separately. Transfer the marked law through the displayed
   bounds for any measurable maximizing choice. Derive the finer product
   correction in (2) of the written likelihood proof from the exact rate
   equation. Check both inventory rows before changing coverage.

### A possible finite-grid alternative for task 4

This is a proposed argument, outside the checked Lean results. Use mesh
$h=L^{-1/2}$ on $J$, giving $d=O(L^{3/2})$ coordinates. Hölder bounds
the maximum within-cell oscillation by $h^{3/4}(\int_J |X'|^4)^{1/4}$,
which is $O_p(L^{-1/8})=o_p(1/\sqrt\ell)$ given task 1. The stationary
Gaussian process needs the same estimate.

Smooth each rectangular constraint over width $\ell^{-2}$. Products of
these cutoffs have individual mixed third derivatives $O(\ell^6)$.
For each normalized scan coordinate, the sum over observations of the
absolute third moments is $O(\sqrt{a/n})=O(L^{-5})$ on $J$, by substitution
in the kernel integral. Include the bulk coordinate. Hölder and a
third-order Taylor remainder in Lindeberg replacement suggest a total
error $O(\ell^6 d^3 L^{-5})=o(1)$. For comparison with the stationary
covariance and an independent bulk, target a uniform entry error
$O(L^{-5})$ and a second derivative cost $O(\ell^4 d^2)$.

Use upper and lower smoothed rectangles at the excursion thresholds.
The threshold perturbation in half-square units is $O(\ell^{-3/2})$.
Squeeze using continuity of the limiting block laws. To recover location
and sign, partition $J/L$ into finitely many intervals and compare both
signs on each interval jointly with the bulk. A unique winning cell and
sign in the limit suffices after refining the partition. This route still
needs proof of the Gaussian block laws and does not by itself give the
stronger shrinking diameter statement in the scan note.

## Verification

The 21 modules below were checked with their imports. `#print axioms`
on all 78 public theorems and lemmas reported only `propext`, `Classical.choice` and `Quot.sound`.

```sh
LEAN_NUM_THREADS=1 nice -n 10 taskset -c 1-3 python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Families.GenBetaRidgeBaseline \
  Asymptotics.Families.GenBetaRidgeBasic \
  Asymptotics.Families.GenBetaRidgeCentral \
  Asymptotics.Families.GenBetaRidgeCounts \
  Asymptotics.Families.GenBetaRidgeExclude \
  Asymptotics.Families.GenBetaRidgeExpansion \
  Asymptotics.Families.GenBetaRidgeInformation \
  Asymptotics.Families.GenBetaRidgeLikelihood \
  Asymptotics.Families.GenBetaRidgePartition \
  Asymptotics.Families.GenBetaRidgeProfile \
  Asymptotics.Families.GenBetaRidgeRecover \
  Asymptotics.Families.GenBetaRidgeReduction \
  Asymptotics.Families.GenBetaRidgeResult \
  Asymptotics.Families.GenBetaRidgeScale \
  Asymptotics.Families.GenBetaRidgeScore \
  Asymptotics.Families.GenBetaRidgeSlice \
  Asymptotics.Families.GenBetaRidgeSparse \
  Asymptotics.Families.GenBetaRidgeSparseLimit \
  Asymptotics.Families.GenBetaRidgeSparseTail \
  Asymptotics.Families.GenBetaRidgeVariance \
  Asymptotics.Families.GenBetaRidgeWindow
```
