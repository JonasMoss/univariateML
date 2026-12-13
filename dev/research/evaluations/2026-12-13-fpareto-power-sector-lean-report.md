# Held-threshold Feller–Pareto in Lean, power and sector bounds

2026-12-13 · [Stationary component argument](2026-12-13-fpareto-stationary-ends-math-report.md)
· [Zero-power reduction](2026-12-13-fpareto-normal-end-lean-report.md)

## All stationary powers are bounded above

[The power bound](../../lean/UnivariateML/Family/FellerParetoHighPower.lean)
holds on every nonempty sample strictly above the threshold, with no cutoff
on likelihood. It gives a sample-dependent upper bound by contradiction.
It supplies no algorithm for computing the bound.

Write $y$ for the log excesses, $a$ for power, $c$ for log scale,
$N=p+q$, $m=p/N$, $t_i=\sigma(a(y_i-c))$, $C=E[t(y-Ey)]$ and $H$ for binary
entropy. At a stationary point $aNC=1$.

1. [Fraction endpoints](../../lean/UnivariateML/Family/FellerParetoFraction.lean).
   The empirical and model entropy bounds imply $e^{-3}\le n(m+p)$.
   Suppose $a\to\infty$ and $m\to0$. For a maximum level $y_j$ put
   $\Delta=y_j-Ey>0$. Eventually $nm\le1/2$ and $e^{a\Delta}\ge3$.
   Centering the covariance at $\sigma(a(Ey-c))$ makes every summand
   nonnegative. The maximum alone gives $n C\ge m\Delta/2$, hence
   $p\le 2n/(a\Delta)\to0$, a contradiction. Reflection excludes $m\to1$.
2. [Entropy comparison](../../lean/UnivariateML/Family/FellerParetoEntropy.lean).
   Along a subsequence let $t_i\to b_i$ and $m\to u\in(0,1)$.
   The limits cannot all equal $u$, since differences of log odds divided
   by $a$ recover every sample difference. The pairwise covariance identity
   gives $C\to B>0$, hence $aN\to1/B$. When $N\le1$ the real digamma
   difference bounds give
   $$m(1-m)N\le E H(t)\le 2N.$$
   In particular each $a H(t_i)$ is bounded. Thus $b_i\in\{0,1\}$,
   $a(t_i-b_i)\to0$ and $a(y_i-c)H(t_i)\to0$.
3. The location score and the recurrence at one now give
   $$a(y_i-c)=a\left(y_i-Ey+\frac{B}{1-u}-\frac{B}{u}\right)+o(1).$$
   If any parenthesis vanishes, its logistic value tends to $1/2$.
   Otherwise $a H(t_i)\to0$ for every observation, contradicting
   $\liminf a E H(t)\ge u(1-u)/B>0$.

The formal proof uses only elementary comparison of shifted increments,
so the Taylor expansion in the written proof is unnecessary.

## Digamma on a sector

The [separate build](../../lean/Vendor/stirling/README.md) proves the
scalar sector expansion for $U(s)=\log(1/s)-\psi(1/s)$. For
$|\arg s|\le\pi-\delta$ and $s\ne0$, the error after the linear term
and the even powers through $2n-2$ is at most
$$\frac4{\sin(\delta/2)}
    \sin(\delta/2)^{-2n}(2n)!\,|s|^{2n},\qquad n\ge1.$$
The proof differentiates the complex Stirling expansion and uses the
sector estimate on its derivative. The main library
[fills the missing orders](../../lean/UnivariateML/Generic/EvenExpansion.lean)
and [passes to the flatness theorem](../../lean/UnivariateML/Generic/DigammaExpansion.lean).
The even-order bound and holomorphy are explicit hypotheses in the main
library. The isolated build supplies both and proves
`DigammaSector.expansion` without assumptions. Six upstream files need
compatibility changes, so the recipe generates them outside the repository.

[The real slice](../../lean/UnivariateML/Family/FellerParetoSector.lean)
identifies the complex digamma gap with the one in the real scores.
After imposing the mean and power equations, stationarity is equivalent
to vanishing of the sum of the ordinary squares of the two shape residuals.
Only on real inputs does the proof infer both residuals vanish.

## Remaining proof

`finite_of_charts` reduces finiteness to local covers at positive powers
and the central zero-power point for samples with both matching moments.
The inputs to the scalar equation still need analytic charts. The variable
substitution $s=x^r W(x,y)$, the uniform estimates for contour moments and
determinants, and the passage from stable complex counts to local real
graphs and their lifts are still required. The atlas criterion stays partial.

## Checks

The following focused build passed on Lean 4.36.0.

```sh
python3 dev/tools/cloud-lean-check.py \
  UnivariateML.Family.FellerParetoEntropy \
  UnivariateML.Family.FellerParetoFraction \
  UnivariateML.Family.FellerParetoHighPower \
  UnivariateML.Generic.EvenExpansion \
  UnivariateML.Generic.DigammaExpansion \
  UnivariateML.Family.FellerParetoSector
```

The isolated target `UnivariateML.Generic.DigammaSector` passed with the
same toolchain and Mathlib. A regeneration check matched all 65 Lean
sources including the audit driver byte for byte. A combined import check
loaded the sector proof, the power and real-slice results, and the contour
counts together. Their audited theorems used only `propext`,
`Classical.choice` and `Quot.sound`. The whole project root was not rebuilt.
