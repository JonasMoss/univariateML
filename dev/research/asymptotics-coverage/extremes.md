# The Gumbel height on the generalized beta ridge

[Coverage](README.md) · [Selection and product rate](ridge.md) ·
[Written joint law](../evaluations/2026-12-13-genbeta-scan.md)

## What Lean proves

Hold the upper endpoint fixed, take upper shape one at truth and fit
all three shapes. Use the [standardized exponential data](ridge.md#selection-is-proved).
Write $L=\log n$, $\ell=\log L$ and
$$
 \kappa^2=\zeta(2)/\zeta(3)-5/4,\qquad b_L=\log(L\kappa/\pi).
$$
The two marginal limits proved in `Asymptotics.GenBetaRidge` are
$$
 P^*\{M_n-b_L\le x\}\longrightarrow \exp(-e^{-x}),\qquad
 P^*\{\text{a winner exists and every winner has }D_*-b_L\le x\}
 \longrightarrow \exp(-e^{-x}).
$$
Here $M_n$ is the supremum of the half squared scan over the **continuous**
log-power window $[10\ell,L-10\ell]$ and $D_*$ is the maximized total
log likelihood minus the fitted exponential log likelihood. For twice
the log gain, double the centering and divide the centered value by two.
$P^*$ denotes outer probability. The proof requires no measurable choice
of a winner.

* [peak_gumbel](../../lean/Asymptotics/Families/GenBetaRidgeHeight.lean)
  covers the full window, including the gaps and both endpoints.
* [gain_gumbel](../../lean/Asymptotics/Families/GenBetaRidgeGainLimit.lean)
  applies the uniform height comparison from
  [selection](../../lean/Asymptotics/Families/GenBetaRidgeSelection.lean).
  The probability of failing to attain the maximum tends to zero.

## Why this centering works

The basic unit is a high excursion on a log-power block. Put
$u=\sqrt{2(b_L+x)}$ and $B=\ell^2$. For one sign the block probability
is asymptotic to
$$
 B\frac{\kappa}{2\pi}e^{-u^2/2}=\frac{B}{2L}e^{-x}.
$$
Both signs together give twice this quantity. There are asymptotically
$L/B$ retained blocks. After comparison with independent copies, the
probability of **no** excursion therefore tends to $\exp(-e^{-x})$.
The smooth local correlation supplies the exact prefactor without
an extra power of $u$.

### A finite-grid proof

1. [grid_comparison](../../lean/Asymptotics/Families/GenBetaRidgeComparison.lean)
   compares the empirical scan and bulk score with a Gaussian vector.
   It allows arbitrary signed thresholds, repeated coordinates and up
   to $A L^{3/2}$ coordinates for fixed $A$. The
   [row estimates](../../lean/Asymptotics/Families/GenBetaRidgeRowBounds.lean)
   and [smooth replacement](../../lean/Asymptotics/Basic/IIDCompare.lean)
   give a uniform probability error of order
   $\ell^4/L^2+\ell^6/\sqrt L$ and a threshold shift $\ell^{-2}$.
   This proves the needed probability comparisons directly. The strong
   coupling in the written proof is a different route.
2. For $0<p<\kappa<q$, the [local correlation](../../lean/Asymptotics/Families/GenBetaRidgeLocalCorr.lean)
   lies between $\cos(qt)$ and $\cos(pt)$ near zero.
   [Slepian's inequality](../../lean/Asymptotics/Basic/Slepian.lean)
   bounds a short one-sided excursion by the corresponding probabilities
   for random waves $U\cos(pt)+V\sin(pt)$ and $U\cos(qt)+V\sin(qt)$
   with independent standard normals $U,V$. A wave peaks when its phase
   is in the swept arc and its radius is above $u$. The
   [angular and radial bounds](../../lean/Asymptotics/Families/GenBetaRidgeArc.lean)
   control the endpoints and the mesh error. No pathwise crossing count
   is needed.
3. [block_limit](../../lean/Asymptotics/Families/GenBetaRidgeBlock.lean)
   holds for $B,u\to\infty$, $B\le u^6$ eventually and any finite grid
   in $[0,B]$ covering it within $u^{-2}$. Cover by short intervals for
   the upper bound. For the lower bound keep separated subgrids and
   subtract pair probabilities. At fixed positive separation the
   correlation is bounded away from one. Opposite signs have nonpositive
   covariance even at zero separation. The
   [joint tail](../../lean/Asymptotics/Families/GenBetaRidgeJointTail.lean)
   makes the pair error negligible. Shrink the gaps and let both
   frequencies approach $\kappa$. At the ridge level
   [block_opposite](../../lean/Asymptotics/Families/GenBetaRidgeIntensity.lean)
   bounds the probability of both signs on a block by $o(B/L)$.
4. [split_comparison](../../lean/Asymptotics/Families/GenBetaRidgeDecouple.lean)
   replaces separated blocks from a single empirical sample by independent
   Gaussian copies. Gaps of $60\ell$ give cross-block covariance at most
   $K/L^5$ by [decay](../../lean/Asymptotics/Families/GenBetaRidgeDecay.lean).
   The [Gaussian comparison](../../lean/Asymptotics/Basic/GaussianCompare.lean)
   costs at most $(D/r)^2d^2\delta$ for $d$ coordinates, threshold padding
   $r$ and entrywise covariance error $\delta$. This transfers the
   [independent maximum](../../lean/Asymptotics/Families/GenBetaRidgeGumbel.lean)
   to the [retained empirical grid](../../lean/Asymptotics/Families/GenBetaRidgeRetained.lean).
5. The [short-interval upper bound](../../lean/Asymptotics/Families/GenBetaRidgeSmallBlock.lean)
   is $C_x(T+1)/L$ for a Gaussian grid in any interval of length $T$.
   Sum over gaps and a terminal interval of length $2B$, then compare
   [all omitted mesh points together](../../lean/Asymptotics/Families/GenBetaRidgeGapSample.lean).
   The cost tends to zero. The [window mesh](../../lean/Asymptotics/Families/GenBetaRidgeMesh.lean)
   and [retained lattice](../../lean/Asymptotics/Families/GenBetaRidgeInterpolation.lean)
   each cost at most $1/\ell$ in scan value with probability tending to
   one. A fixed change of $x$ absorbs both errors.

## Remaining work

The two ridge rows still require a joint limit. The next target is a
vector of maxima with separate thresholds for each sign and each of
finitely many macroscopic intervals, jointly with the bulk score.
The finite comparisons allow unequal thresholds. The independent-block
calculation needs the joint no-excursion probabilities with those
thresholds. Separate the winning cell and sign before refining the
partition so that the argument covers every near-winner allowed by
the likelihood reduction. The stronger shrinking diameter claim and
almost sure uniqueness need separate arguments.

## Verification

The 67 modules below were built with their imports. Importing them
together and running `#print axioms` on all 151 public theorems returned
only `propext`, `Classical.choice` and `Quot.sound`. The aggregate import
file was updated separately and was not built as a whole.

```sh
LEAN_NUM_THREADS=1 nice -n 10 taskset -c 0-3 python3 dev/tools/cloud-lean-check.py \
  Asymptotics.Basic.BlockAsymptotics \
  Asymptotics.Basic.BlockError \
  Asymptotics.Basic.BlockPacking \
  Asymptotics.Basic.BlockSqueeze \
  Asymptotics.Basic.Bonferroni \
  Asymptotics.Basic.CosineGaussian \
  Asymptotics.Basic.GaussianArc \
  Asymptotics.Basic.GaussianArcLimit \
  Asymptotics.Basic.GaussianCompare \
  Asymptotics.Basic.GaussianOrder \
  Asymptotics.Basic.GaussianPolar \
  Asymptotics.Basic.IIDCompare \
  Asymptotics.Basic.NormalizedGaussian \
  Asymptotics.Basic.NormalizedLe \
  Asymptotics.Basic.NormalizedReplace \
  Asymptotics.Basic.OrthantUpper \
  Asymptotics.Basic.PairedSample \
  Asymptotics.Basic.PositiveTest \
  Asymptotics.Basic.PositiveTranslated \
  Asymptotics.Basic.RarePower \
  Asymptotics.Basic.ReplaceLe \
  Asymptotics.Basic.Slepian \
  Asymptotics.Basic.SmoothCutoff \
  Asymptotics.Basic.SmoothOrthant \
  Asymptotics.Basic.SmoothProduct \
  Asymptotics.Basic.SmoothScalar \
  Asymptotics.Families.GenBetaRidgeArc \
  Asymptotics.Families.GenBetaRidgeBlock \
  Asymptotics.Families.GenBetaRidgeBlockCount \
  Asymptotics.Families.GenBetaRidgeBlockEvent \
  Asymptotics.Families.GenBetaRidgeBudget \
  Asymptotics.Families.GenBetaRidgeComparison \
  Asymptotics.Families.GenBetaRidgeCopies \
  Asymptotics.Families.GenBetaRidgeCovariance \
  Asymptotics.Families.GenBetaRidgeCover \
  Asymptotics.Families.GenBetaRidgeDecay \
  Asymptotics.Families.GenBetaRidgeDecouple \
  Asymptotics.Families.GenBetaRidgeGainLimit \
  Asymptotics.Families.GenBetaRidgeGap \
  Asymptotics.Families.GenBetaRidgeGapMesh \
  Asymptotics.Families.GenBetaRidgeGapSample \
  Asymptotics.Families.GenBetaRidgeGaussian \
  Asymptotics.Families.GenBetaRidgeGridLaw \
  Asymptotics.Families.GenBetaRidgeGridSum \
  Asymptotics.Families.GenBetaRidgeGumbel \
  Asymptotics.Families.GenBetaRidgeHeight \
  Asymptotics.Families.GenBetaRidgeHit \
  Asymptotics.Families.GenBetaRidgeHitPair \
  Asymptotics.Families.GenBetaRidgeIndependent \
  Asymptotics.Families.GenBetaRidgeIntensity \
  Asymptotics.Families.GenBetaRidgeInterpolation \
  Asymptotics.Families.GenBetaRidgeJointTail \
  Asymptotics.Families.GenBetaRidgeLattice \
  Asymptotics.Families.GenBetaRidgeLayout \
  Asymptotics.Families.GenBetaRidgeLevel \
  Asymptotics.Families.GenBetaRidgeLocalCorr \
  Asymptotics.Families.GenBetaRidgeOmitted \
  Asymptotics.Families.GenBetaRidgePacking \
  Asymptotics.Families.GenBetaRidgePadded \
  Asymptotics.Families.GenBetaRidgeRetained \
  Asymptotics.Families.GenBetaRidgeRow \
  Asymptotics.Families.GenBetaRidgeRowBounds \
  Asymptotics.Families.GenBetaRidgeRowMoment \
  Asymptotics.Families.GenBetaRidgeSandwich \
  Asymptotics.Families.GenBetaRidgeSeparation \
  Asymptotics.Families.GenBetaRidgeSmallBlock \
  Asymptotics.Families.GenBetaRidgeThreshold
```
