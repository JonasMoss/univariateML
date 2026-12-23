# Fractional FKML endpoints in Lean

[Issue #114](https://github.com/JonasMoss/univariateML/issues/114) ·
[Pointwise estimator laws](asymptotics.md) · [Contact edges](contact.md)

For shapes $(0.6,0.9)$ the two outward endpoint shifts have different
scales. Multiply the left shift by $0.6 n^{0.6}/\sigma_0$ and the right
by $0.9 n^{0.9}/\sigma_0$. Lean proves independent limiting roots for
the **centered power scores** on the same sample. The theorem also
applies to approximate fits under the residual test below. For the [four-parameter fit](#from-the-four-parameter-likelihood-to-independent-endpoint-limits),
Lean derives the residual test under explicit local analytic assumptions.

## What is optimized

Write $t\in(1/2,1)$ for the shape on this side and $r\in[-1,1]$
for the opposite shape. For a uniform $p$ use $p$ on the left and
$1-p$ on the right. With the resulting oriented probability $u$, the
distance from the true endpoint in units $\sigma_0/t$ is

$$
 X=u^t+t\frac{1-(1-u)^r}{r}.
$$

Use $-\log(1-u)$ for the quotient at $r=0$. Set $\alpha=1/t$,
$D_i=n^t X_i$ and $C_n=n^{1-t}E[X^{-1}]$. For an outward shift
$z$ on the scaled axis the compensated log criterion is

$$
 L_n(z)=(\alpha-1)\left[\sum_i\log(1+z/D_i)-zC_n\right],
 \qquad z>-\min_i D_i.
$$

The likelihood ratio is zero outside this interval. The population
centering and the gaps use truth, so this is an oracle statistic.
For every nonempty sample of positive distances, the unique maximizer
solves $\sum_i(D_i+z)^{-1}=C_n$. The minimum shifted distance lies
between $1/C_n$ and $n/C_n$, giving a finite bracket even with ties.

## Checked results

All source links refer to modules in
[Asymptotics/Families](../../lean/Asymptotics/Families/).

| Result | Lean entry point |
|---|---|
| The gap CDF and density are asymptotic to $x^\alpha$ and $\alpha x^{\alpha-1}$ at zero. | [gap_edge and gap_density](../../lean/Asymptotics/Families/FKMLFractionalEdge.lean) |
| The two window counts converge jointly to independent Poisson counts with means $x_j^{1/t_j}$ for fixed cutoffs. | [fractional_counts](../../lean/Asymptotics/Families/FKMLFractionalCounts.lean) |
| A single feasible FKML log-density increment with score compensation has the limiting log mark. | [compensated_mark](../../lean/Asymptotics/Families/FKMLFractionalDensity.lean) |
| The power likelihood ratios converge jointly at any finite set of shifts. At $t=1/2$ the centered pole score at $v$ instead tends to $N(-v,1)$ on the $\sqrt{n\log n}$ scale. | [power_likelihood and critical_pole](../../lean/Asymptotics/Families/FKMLFractionalLaw.lean) |
| The finite root exists and beats every other feasible shift. | [finite_root](../../lean/Asymptotics/Families/FKMLFractionalRoot.lean) and [score_strict](../../lean/Asymptotics/Families/FKMLFractionalOptimal.lean) |
| The root and its optimized log gain converge jointly to $(H,F(H))$ in the [Poisson experiment](asymptotics.md#coordinates-and-scope). | [poleFit_gain](../../lean/Asymptotics/Families/FKMLFractionalOracle.lean) |
| With both shapes fractional, the two roots from shared uniforms converge jointly to the product of their respective laws. | [poleFit_pair](../../lean/Asymptotics/Families/FKMLFractionalPair.lean) |

## Residual test for two free endpoints

[approximate_pair](../../lean/Asymptotics/Families/FKMLFractionalTransfer.lean)
takes any measurable pair of scaled shifts. For each fixed $\epsilon>0$
the probability of either infeasibility or a score residual
$|L'_{n,j}(z_j)|\ge\epsilon$ on either side must tend to zero.
On the good event the upper-tail test at any fixed shift lies between
the compensated crossings at $+\epsilon$ and $-\epsilon$. Joint crossing
convergence and continuity at zero give the same independent root laws.
The errors may depend on each other and on the whole sample.

## From the four-parameter likelihood to independent endpoint limits

[**mle_endpoints**](../../lean/Asymptotics/Families/FKMLFractionalMLE.lean)
treats both shapes in $(1/2,1)$. The fitted vector is
$q=((h_L,h_R),a,b)$, with outward shifts in the two fixed true units
$\sigma_0/t$ and $\sigma_0/r$. In left units the span and scale are
$L=1+t/r+h_L+(t/r)h_R$ and $L/(1/a+1/b)$. The observation is a true
quantile transformed to left units. The density is zero outside the
open trial support. The sample criterion uses extended log likelihoods.

Given a measurable selection maximizing on a fixed open neighborhood
$S$ with probability tending to one and the deterministic conditions
in `RegularChart`, Lean proves

$$
 (n^t\hat h_L,n^r\hat h_R)\Rightarrow(H_{1/t},H_{1/r}),
 \qquad H_{1/t}\perp H_{1/r}.
$$

The shapes can be fitted jointly. The conclusion covers the two endpoint
coordinates. A global maximizer in $S$ automatically qualifies. Neither a
prescribed convergence rate nor a lower bound on fitted clearance is an
input. The proof applies to every such selection.

### What Lean discharges

1. [cover_localize](../../lean/Asymptotics/Families/FKMLFractionalCover.lean)
   uses a polynomial net and a square-root likelihood bound. With high
   probability every candidate in $S$ within one log unit of truth or
   better satisfies $D=\|q-q_0\|\le K\sqrt{\log n/n}$.
2. `supported`, `both_scores` and `both_slices` derive strict sample support
   and both score equations from the same maximum. Differentiation uses
   [the inverse quantile](../../lean/Asymptotics/Families/FKMLFractionalDerivative.lean).
   The two slices share the fitted probabilities $u_i$ and $1-u_i$.
3. The [true endpoint score](../../lean/Asymptotics/Families/FKMLFractionalMean.lean)
   has mean zero. In true gap units subtract the centered pole
   $B=\beta(y^{-1}-E[1/y])$, where $\beta=1/t-1$. The remainder $F$ has
   [a moment of order above $1/t$](../../lean/Asymptotics/Families/FKMLFractionalIntegrable.lean),
   even when its variance is infinite. A [characteristic function bound](../../lean/Asymptotics/Families/FKMLFractionalMoment.lean)
   gives $\sum F_i=o_P(n^t)$ and $\sum B_i=o_P(n^{t+\delta})$ for every
   $\delta>0$.
4. Put $A=\beta((y+h)^{-1}-E[1/y])$ and let $e$ be the fitted score
   multiplied by a common factor. The [path comparison](../../lean/Asymptotics/Families/FKMLFractionalLocalization.lean)
   and [cutoff choice](../../lean/Asymptotics/Families/FKMLFractionalWindow.lean)
   yield $|e-A-F|\le n^{-\delta}|A-B|+n^{t-1-\delta}G$ on the window
   for some $\delta>0$ and integrable $G$. All $A_i-B_i$ have the same
   sign. Thus $\sum|A_i-B_i|=|\sum A_i-\sum B_i|$. Since $\sum e_i=0$,
   [absorb](../../lean/Asymptotics/Families/FKMLFractionalAbsorb.lean)
   moves the small multiple of $|\sum A_i|$ to the left. The resulting
   [residual](../../lean/Asymptotics/Families/FKMLFractionalResidual.lean)
   is $n^{-t}\sum A_i=o_P(1)$, as required on each side.

### Analytic hypotheses still justified on paper

Take a sufficiently small open box with closure in the positive-span,
fractional-shape region. [Strong consistency](theory.md#strong-consistency-of-global-fits)
gives membership for global fits. The [local bounds](asymptotics.md#local-bounds)
and [preliminary localization argument](asymptotics.md#preliminary-localization-and-concavity)
give the quadratic affinity deficit on the box. For the root-ratio
envelope, the density is uniformly Hölder on the bounded data range
after extension by zero. Taking square roots halves its exponent.
The resulting envelope is a constant times $1/\sqrt{f_0(X)}$, integrable
because $\int\sqrt{f_0(x)}\,dx$ is finite on bounded support. Measurability
follows from continuous inversion in the interior and zero extension.

Here is the remaining uniform `PathEstimate` argument. Work on one side
and use $y$ for its true gap, $x=y+h$ for its fitted gap and $z$ for
the true opposite gap in the same units. Normalize the fitted
`endpointScore` by $\beta/[L(1/a-1)]$. This fixes the coefficient of
$1/x$ at $\beta$ for every trial and preserves the zero score sum.
At truth the multiplier is $1/(1+t/r)$.

* For $y$ near zero choose the box small enough that the segment from
  $y$ to $x$ stays in the near-edge range whenever $x>0$. Let $R(v)$ be
  the normalized fitted score at gap $v$ minus $\beta/v$. The local
  expansion, differentiated once more in the gap, gives
  $|R'(v)|\le C v^{\eta-2}$ for $0<\eta<\inf(1/a-1)$.
  At fixed $y$ its nuisance derivatives are $O(1/y)$ by the same
  expansion with a smaller exponent to absorb logarithms. Hence its
  change from truth there is $O(D/y)$. Lean checks the
  [leading score and curvature estimates](../../lean/Asymptotics/Families/FKMLFractionalRemainder.lean)
  in gap coordinates. The uniform nuisance derivative calculation is
  still on paper.
* Away from this edge take $R=0$ in `ScorePath`. On compact interior
  intervals the normalized score and pole change by $O(D)$. At the
  opposite edge varying this endpoint holds the opposite endpoint fixed.
  The opposite log-gap singularity therefore contributes zero to this
  derivative. The remaining score is bounded and its first derivatives
  are $O(1+1/z)$ along segments where the opposite gap is at least $z/2$.
  Otherwise $D\ge c z$ and boundedness alone gives the same
  $O(D(1+1/z))$ comparison.

Thus a sufficiently large multiple of $1+1/y+1/z$ works for $G$ on
$(0,1)$, extended by zero elsewhere. Both inverse moments exist.
Enlarge $C$ to absorb the fixed factors $\beta(1-\eta)$ in `ScorePath`.
Reflection gives the other side. The
[change inequality](../../lean/Asymptotics/Families/FKMLFractionalChange.lean)
integrates the derivative estimate even for arbitrarily small positive
fitted gaps.

The joint Gaussian shape block, its independence from the endpoint
limits, the full optimized gain and constrained fits remain separate
formalization tasks. Contact and moving-shape regimes are outside this
theorem.
