# Which MLE proofs can we reuse?

The [table](inclusions.csv) screens 28 selected routes from the [settings inventory](settings.csv).
A row is a possible proof route. Several rows can serve one family or cover multiple holds.
Twelve routes already share proofs, ten changed here,
four have short or independently useful proofs and two lack a suitable parent theorem.

## A test for a proposed reduction

Write the observations as $T X$ and the parameter as $g(u)$. Check that the transformed
sample has the claimed law and that on the fitted domain
$$
\ell_{child}(x,u)=\ell_{parent}(Tx,g(u))+c(x).
$$
For an almost sure identity use a common event for all candidates. The parent result
must allow maximization over the image of the fitted domain. If the identity holds
only locally, first justify localization for the original estimator and the comparisons
needed by the local theorem. Check the reported coordinates and information
$Dg^\top I Dg$ at the truth, including rank and any boundary constraints.

A full-model optimum need never lie on the slice. Even then, a theorem about the
local likelihood can still save most of the work.

## One fitted-set comparison

[DataTransform](../../../lean/Asymptotics/ExpFamily/DataTransform.lean)
proves `IIDSample.isMaxOn_pullback_iff` and `IIDSample.maximizes_pullback_iff`.
Let $X_i,Y_i$ be two IID samples on the same probability space, with
arbitrary dependence between samples. Let $f:\Theta\to\Phi$ cover the
target fit set $E\subseteq f(\Theta)$ and fit the source over $D=f^{-1}(E)$.
Suppose for every $i$, every outcome $\omega$ and all $z\in D$ that
$$
 K(Y_i(\omega), f(z))=L(X_i(\omega),z)+c_i(\omega).
$$
Summing cancels the shift in every comparison. Every target competitor has
a source representative. Hence for every sample size and outcome,
$$
 z\in\operatorname{argmax}_{D}\ell_X
 \iff f(z)\in\operatorname{argmax}_{E}\ell_Y .
$$
For measurable estimator sequences related by $r_n=f(m_n)$ the failure
events coincide, so maximizing with probability tending to one transfers
both ways. With common free coordinates use `maximizes_shift_iff`.

Two tests explain the scope.

* Without coverage, let the target set be $\{0,1\}$, with log criteria
  $0,1$ respectively, and let the source map only to zero. Its maximizer
  loses to the missing competitor. For a held fit take the slice as $E$.
* For $f(z)=z^2$ and target truth one, alternating between $-1$ and $1$
  always maps to the truth. Parameter consistency requires a separate
  argument. Keep the local inverse, information and delta-method proofs
  separate from the fit comparison.

Lean uses pointwise identities here. An almost sure equality for each fixed
candidate can fail at a data-dependent candidate. For example, with a
continuous observation $X$, the criterion $1_{X=z}$ vanishes almost surely
at every fixed $z$ and equals one at $z=X$. Use common versions on support
before applying the pointwise lemma.

## Compact confinement under restriction

[Pullback](../../../lean/Asymptotics/Confine/Pullback.lean) works with
arbitrary empirical gaps on a common probability space. For ordinary MLEs
use the mean log likelihood at truth minus the mean at the candidate.
Write $B_n$ for the parent gap on $E$ and $C_n$ for the child gap on $D$.

**Theorem** (`compact_confinement_pullback`). Let $f:D\to E$. Suppose

1. There are a compact $K\subseteq E$, a fixed $\delta>0$ and events $G_n$
   with $P(G_n^c)\to0$ on which $B_n(y)>\delta$ for every $y\in E\setminus K$.
2. For each compact $K\subseteq E$ there is a compact $A\subseteq D$
   containing $D\cap f^{-1}(K)$.
3. For every sample size $n$, outcome $\omega$ and candidate $q\in D$,
   $B_n(\omega,f(q))\le C_n(\omega,q)$.

Then the child is confined. For the witness $K$ take its cover $A$.
If $q\in D\setminus A$, then $f(q)\in E\setminus K$. On $G_n$,
$$
 C_n(q)\ge B_n(f(q))>\delta.
$$
The proof reuses the same events and margin. The conclusion in Lean is
existential. The underlying `Excludes.pullback` lemma preserves the given
margin and only needs comparison on the set being excluded. In particular,
only the witness compact needs a cover in this argument. A simultaneous
observation-wise likelihood shift gives equality of gaps when the truths
correspond. There is no surjectivity or attainment condition.

**Useful specialization** (`compact_confinement_of_leftInvOn`). If a
continuous $g:E\to D$ satisfies $g(f(q))=q$ on $D$, use $A=g(K)$.
Continuity of $f$ is unnecessary here. For a many-to-one example take
$f(q)=q^2$ from $\mathbb R$ to $[0,\infty)$. Compact preimages give
confinement directly even though no left inverse exists.

**Compact separation goes in the other direction.** For a compact set
$A\subseteq D$ avoiding truth $p$, suppose $f$ is continuous on $A$ and
$f(q)\ne f(p)$ throughout $A$. The compact image avoids the parent truth.
Apply parent separation there and pull the exclusion back. This is
`compact_separation_pullback`. To use the result with a continuous report
$r$, `excludes_away_of_compact` applies it to
$A=K_{child}\cap\{q:d(r(q),r(p))\ge\varepsilon\}$.
Combining the two margins rules out any feasible fit with gap bounded by
$o_P(1)$ outside each report neighborhood. The existing
`consistent_of_positive_excludes_chart` handles the probability argument.

**Why the cover matters.** Consider the bivariate Gaussian location family
with identity covariance and true mean zero. Its mean gap is
$B_n(y)=\|y\|^2/2-\bar X_n^\top y$. On $\|\bar X_n\|\le1/4$ this exceeds
$1/4$ outside the closed unit ball. Restrict to the smooth curve
$$
 f(t)=\frac{(t,t^2)}{1+t^4},\qquad t\in\mathbb R.
$$
It is injective because the ratio of the second to first coordinate
recovers $t$ off zero, and $f'(0)=(1,0)$. Every compact set avoiding zero
is separated. Yet $f(t)\to0$ as $t\to\infty$, so for every realized sample
$B_n(f(t))\to0$. No positive margin can exclude the complement of any
compact parameter set. This example concerns uniform confinement, without
claiming inconsistency of a particular exact maximizer.

## Changes against ea2a97166

| Lean module | Before | After | What remains specific |
|---|---:|---:|---|
| [GedUnitShape](../../../lean/Asymptotics/Families/GedUnitShape.lean) | 159 | 136 | Simplify the chart and information at shape one. Both reported fits use the fixed-shape result. The Laplace identities remain available. |
| [LomaxConfine](../../../lean/Asymptotics/Families/LomaxConfine.lean) | 621 | 276 | Transfer confinement and compact separation from Burr. Recover the four tail bounds by compactness. |
| [LomaxHeld](../../../lean/Asymptotics/Families/LomaxHeld.lean) | 275 | 82 | Restrict the joint local likelihood and retain confinement and separation on the line. Inverse Pareto reuses the reciprocal sample and checks the likelihood shift. |
| [GPDPositiveJoint](../../../lean/Asymptotics/Families/GPDPositiveJoint.lean) | 231 | 208 | Localize a product fit on any fitted subset containing the positive truth, then compare its positive candidates in Lomax coordinates. |
| [GPDHeldPositive](../../../lean/Asymptotics/Families/GPDHeldPositive.lean) | 395 | 344 | Verify the scalar derivatives, local envelope and the curved restriction. |
| [Held/Coordinates](../../../lean/Asymptotics/Held/Coordinates.lean) | 54 | 66 | Charge the general mean second derivative lemma to its first application. |
| [Held/CoordinateGeneral](../../../lean/Asymptotics/Held/CoordinateGeneral.lean) | 153 | 187 | Transfer near-fit consistency along an isometry and restrict exact fits to the open chart. |
| [GedRegularLimit](../../../lean/Asymptotics/Families/GedRegularLimit.lean) | 219 | 123 | Use the GED truth comparison, smooth chart and score moments. |
| [SgedRegularLimit](../../../lean/Asymptotics/Families/SgedRegularLimit.lean) | 194 | 114 | Use the SGED chart and the same held-coordinate argument. |
| [SgedLocalMoments](../../../lean/Asymptotics/Families/SgedLocalMoments.lean) | 300 | 120 | Verify the common dominated score hypotheses and the SGED rank calculation. |
| [GedUnitReportedLimit](../../../lean/Asymptotics/Families/GedUnitReportedLimit.lean) | 167 | 199 | Identify the symmetric score and information, and share the fit comparison across regimes. |
| [DataTransform](../../../lean/Asymptotics/ExpFamily/DataTransform.lean) | 55 | 82 | General comparison and the existing data-equivalence corollaries. |
| [Basic](../../../lean/Asymptotics/ExpFamily/Basic.lean) | 438 | 424 | Same sample, common free coordinates. |
| [InvPareto](../../../lean/Asymptotics/Families/InvPareto.lean) | 91 | 79 | Reciprocal data, common coefficients. |
| [BurrTransfer](../../../lean/Asymptotics/Families/BurrTransfer.lean) | 311 | 297 | Coordinate inversion covers the target by involutivity. |
| [Pullback](../../../lean/Asymptotics/Confine/Pullback.lean) | 0 | 52 | Confinement, compact separation and continuous reports, including umbrella import. |
| [BurrRegular](../../../lean/Asymptotics/Families/BurrRegular.lean) | 120 | 90 | Change log scale to physical scale and handle joint and held fits. |
| [BurrAffine](../../../lean/Asymptotics/Families/BurrAffine.lean) | 115 | 108 | Separate using a continuous left inverse of the affine chart. |
| [BurrMargins](../../../lean/Asymptotics/Families/BurrMargins.lean) | 122 | 98 | Tied coordinates, reflected observations and reciprocal scales. |
| [Ged](../../../lean/Asymptotics/Families/Ged.lean) | 1041 | 1035 | Convert kernel scale to reported standard deviation. |

The likelihood comparison extraction saved 31 library lines and eight
more in the independent Lomax check. The subsequent confinement extraction
reduced seven family modules from 1,870 to 1,768 code lines. Charging
52 lines for the general module and its umbrella import leaves 50 saved.

## Lomax inside Burr

For every shape $k>0$ and rate $r>0$, take Burr shape $k$, power one and
scale $1/r$. In the log-data chart the identity is
$$
\ell_B(y;k,1,-\log r)=\ell_L(e^y;k,r)+y.
$$
The Jacobian term cancels for every pair of candidates. Exponentiating the
Burr observation gives the Lomax law. Conversely we can log the observations
using the same positive version as the Lomax likelihood, even off support.

A compact Burr confinement set maps to a compact subset of the positive
quadrant under $(a,c,l)\mapsto(a,e^{-l})$. This map inverts the embedding
on the slice. Hence a Lomax fit outside the image escapes the parent set.
On the image both rate and shape times rate have positive lower and finite
upper bounds. This recovers all four tail exclusions. In the other direction,
injectivity sends a compact set away from truth to a compact set away from
the Burr truth, giving separation.

The base Lomax density already helps define the Burr face. Only the higher
Lomax consistency module imports that face. The rate score and local Hessian
remain useful for the curved GPD restriction below.

[CheckLomaxBurr](CheckLomaxBurr.lean) also derives the exact joint Lomax
limit from `Burr.mle_limit_held_log` and coordinate inversion. If $J$ is
the shape-scale principal block of Burr information at $(k,1,1/r)$ and
$A=\operatorname{diag}(1,-r^2)$, the projected score identity gives
$J=A^\top I_L A$. Thus the covariance in rate coordinates is
$A J^{-1} A^\top=I_L^{-1}$. This uses the information of the restricted
model before inversion. The held maximization event agrees on the entire
fitted quadrant. The check uses the existing Lomax score variance identity
and never calls `Lomax.mle_limit`.

The check adds 153 code lines outside the library. Charging even this second
derivation against the 345 saved in LomaxConfine leaves 192 lines saved locally. The library
keeps its short local proof because the GPD users still need its ingredients.

## Smooth GED inside SGED

At skewness one, write $g(\mu,\sigma,v)=(\mu,\sigma,v,1)$, where $\sigma$ is the
reported standard deviation. The existing density identity holds for every
feasible candidate, including $v=1$. At a truth with $v>2$, differentiating
on a neighborhood gives $s_G=Dg^\top s_S$. For any ordered embedding $e$ of
the free coordinates, let $e'$ select those same coordinates in SGED. Then
$$
I_G(p)[e,e]=I_S(g(p))[e',e'].
$$
This selects the information **before** inversion. It describes a fit with
skewness held fixed. The shape-one boundary theorem retains its cone law.

[CheckSmoothSymmetry.lean](CheckSmoothSymmetry.lean) derives the exact smooth
GED endpoint directly from SGED. The SGED chart already imports the GED
limit module, so the library uses two shared lemmas upstream of both proofs.
The audit checks the independent derivation against the GED theorem header.

* `Held.consistent_near_isometry` lifts an estimator from any isometric slice
  containing the truth. A near maximizer loses at most one unit of total log
  likelihood against the truth with probability tending to one. The ambient
  consistency hypothesis therefore needs only the mean gap bound $1/n$.
* `Held.coordinate_mle_limit_of_consistent` restricts a consistent exact fit
  to the open likelihood chart and applies the coordinate information formula.

The largest saving comes from `dominatedScore`. An exponential density bound
times polynomial growth controls both squared score and Hessian for SGED.
The same argument already handles GED. Across these five library files the
count goes from 1,033 to 757, saving 276 code lines including the symmetry
lemmas. Research checks are counted separately from library source.

## Fixed-scale GPD inside Lomax

For fixed threshold and scale $\sigma>0$, the original shape fit allows $\xi\ge -1$.
At a positive truth, `positive_lomax_slice` gives a comparison on $S\cap\{\xi>0\}$
with probability tending to one for any $S$ contained in the fitted domain and
containing the truth. The proof uses consistency on $S$ to place the estimate
there and positivity of all observations to take logs of the products.
The joint fit covers the whole positive Lomax domain. The fixed-scale fit follows
the curve
$$
g(\xi)=(1/\xi,\xi/\sigma),\quad v=g'(\xi)=(-1/\xi^2,1/\sigma),\quad
a=g''(\xi)=(2/\xi^3,0).
$$
For parent score $s$ and Hessian $H$ at the truth, the scalar second derivative is
$v^\top H v+s^\top a$. The lemma `Held.mean_curve_second` accepts this pointwise
identity, parent score moments, integrability of $H$ and $E H=-J$. It works in
any finite parent dimension. Centering gives
$$
-E[\ell''(\xi)]=v^\top Jv=\frac{2}{(1+\xi)(1+2\xi)}.
$$
This is the same quadratic form used for the score variance. The term
$s^\top a$ generally survives pointwise, so the GPD proof retains the local
Hessian envelope. At zero and for negative shapes the existing separate
arguments still supply the regular limit for $\xi>-1/2$.

Run `python3 -B lean_compression.py --check` from the parent directory for code
counts, public theorem headers and route references. The source check verifies that
the named declarations exist. The proposed reductions are mathematical assessments.
[Lean checks](CheckInclusions.lean) and [axioms](inclusion-axioms.txt) cover the changed endpoints.

## Next experiments and stopping rules

Stop a migration if it strengthens assumptions, changes the fitted set without
a localization argument, or saves no code after counting adapters and downstream
dependencies. In particular the current Student interior restriction excludes
Cauchy at one degree of freedom. The unrestricted GB2 theorem alone cannot handle
a Burr fit with one beta shape fixed.
