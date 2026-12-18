# Two moving endpoints and a regular score

18 December 2026 · [Inventory](README.md) · [Written laws](written.md) · [Tukey coordinates](../evaluations/2026-12-13-tukey-joint.md)

**For a concave likelihood with an interior limit optimum, finite lists of
likelihood ratios suffice.** The feasible set may be random. A second
route uses score comparisons, which are especially convenient when
location moves the two endpoints in opposite directions.

## From trial values to the global fit

Let $t$ range over a finite-dimensional local chart. It may impose the
holds already, and the coordinates may use different rates. Write $D_n$
for the region of comparison and $f_n$ for the sample log likelihood
relative to truth. Set $Y_n(t)=\exp f_n(t)$ on $D_n$ and zero elsewhere.
Use $S,F,Y$ for the analogous limit objects.

[RandomDomain.law](../../lean/Asymptotics/Convex/RandomDomain.lean)
has three substantive hypotheses, together with the indicated
measurability of the random vectors.

1. With probability tending to one, $f_n$ is concave on the convex set
   $D_n$ and the chosen fit $a_n$ belongs to and maximizes on $D_n$.
   A global maximizer and consistency into a fixed neighborhood of
   concavity suffice after rescaling that neighborhood.
2. Every finite vector of trial ratios $Y_n(t_i)$ converges jointly to
   its counterpart $Y(t_i)$.
3. Almost surely $S$ is open, $F$ is continuous there and has a unique
   maximizer $b$ in $S$.

Then
$$
 (a_n,f_n(a_n))\ \Rightarrow\ (b,F(b)).
$$

The proof chooses countably many small simplices and interior probes
independently of the limit path. On an interior compact set, concavity
controls the value from below by the vertices. Reflecting each trial
about an interior probe gives the upper bound. This also proves eventual
feasibility on that compact set along the converging test sequences.
A small sphere around $b$ has a strict gap. A maximizer outside it would
force a point on the sphere to beat or tie the center by concavity.
Thus tightness at the claimed rate follows inside the proof. The
[finite-test transfer](../../lean/Asymptotics/Basic/FiniteTests.lean)
uses closed sets of finite prefixes to pass to laws. It permits different
choices among tied sample maxima.

## How to supply the finite lists

For outward endpoint shifts $z_L,z_R$ and a regular shape coordinate
$u$, the intended limit on its positive domain is
$$
 F_L(z_L)+F_R(z_R)+uW-Ju^2/2.
$$
The endpoints may be free or constrained. A missing regular term is zero.

* [TwoEndpoint.law](../../lean/Asymptotics/Edge/TwoEndpoint.lean)
  uses joint weak convergence of input statistics and continuous factors
  at fixed trials. The sample ratio may differ from their product by
  $o_P(1)$ at each trial. The helper `ratio_error` turns a small log
  error into this condition, allowing both ratios to vanish together.
* [TwoEndpoint.law_of_rows](../../lean/Asymptotics/Edge/TwoEndpointRows.lean)
  starts with **three marginal** weak limits of sums computed on the same
  iid observations. For each finite list one supplies its representation
  and identifies the limit under the product of the marginal laws. The
  [independence theorem](../../lean/Asymptotics/Edge/Joint.lean) requires
  each pair of scalar projections $A_n,B_n$ of single-observation
  summands to satisfy
  $$n(E|A_n B_n|+E|A_n|E|B_n|)\to0.$$
  The summands can take values in separable Banach spaces.
  For a representation clipped near contact, `limit_of_truncated_rows`
  supplies hypothesis 2 above if the original and clipped finite vectors
  differ with arbitrarily small probability in both sample and limit.
* [Limit peaks](../../lean/Asymptotics/Edge/TwoEndpointLimits.lean)
  verify hypothesis 3 for fractional endpoints, with possibly different
  exponents. [PoissonPair](../../lean/Asymptotics/Edge/PoissonContrast.lean)
  gives a measurable, atomless maximizing displacement on $(ct,t)$ for
  $c\ne0$ under independent Poisson laws. For quadratic edges the
  displacement is $(cG_L+G_R)/(c^2 I_L+I_R)$. An additional regular
  coordinate maximizes at $W/J$ when $J>0$.

## What is proved for actual fits

**Tukey location, fixed scale and shape.** Work on the true support
$(0,2)$. The [finite-sample rule](../../lean/Asymptotics/Families/TukeyLocationAttainment.lean)
is measurable and gives a unique global maximizer on every nonempty
in-support sample for $0<\lambda<1$. When $1/2<\lambda<1$ the
[location theorem](../../lean/Asymptotics/Families/TukeyFractionalLocationLimit.lean)
gives the limit of $n^\lambda$ times the translation error. It maximizes
$F_L(-t)+F_R(t)$ for independent compensated Poisson likelihoods with
exponent $1/\lambda$. This uses [joint score tests](../../lean/Asymptotics/Edge/FractionalPair.lean),
[comparison at rational levels](../../lean/Asymptotics/Edge/PoissonContrastCrossing.lean)
and [cancellation of the centered physical score remainders](../../lean/Asymptotics/Families/TukeyFractionalLocationError.lean).
The [written extension](../evaluations/2026-12-13-tukey-fractional.md)
includes joint extreme gaps, gain, curvature and moment convergence.

**Critical Tukey, shape fixed at one half.** The
[critical expansion](../../lean/Asymptotics/Edge/CriticalExpansion.lean)
controls the log-distance terms uniformly on bounded windows. For the
[actual Tukey likelihood](../../lean/Asymptotics/Families/TukeyCriticalExpansion.lean),
the pair of outward endpoint errors multiplied by $\sqrt{n\log n}$
and twice the log gain converge jointly to $(Z,Z_L^2+Z_R^2)$ with
independent standard normal components. This uses the existing fit
linearization. The joint score CLT includes shape at fixed endpoints.

**Nonstandard beta, both shapes held in $(1,2)$.** With true support
$(0,1)$, let $a,b$ be the two shapes. The rates for outward errors are
$(n/(a B(a,b)))^{1/a}$ and $(n/(b B(a,b)))^{1/b}$.
The [joint one-sided fits](../../lean/Asymptotics/Families/NSBetaJointFractionalLaw.lean)
converge to independent Poisson roots. A [local comparison](../../lean/Asymptotics/Edge/PairScore.lean)
and [global likelihood comparison](../../lean/Asymptotics/Families/NSBetaPairFractional.lean)
transfer this result to the [simultaneous global MLE](../../lean/Asymptotics/Families/NSBetaPairFractionalLaw.lean).
A measurable choice attains the strict global maximum with probability
tending to one. Mixed regimes remain in the same written inventory row.

## Next proofs for Tukey

The [mixed interaction](../../lean/Asymptotics/Families/TukeyMovingShape.lean)
is uniformly negligible almost surely when both fitted distances stay
above a positive fraction of their true values and
$n\max(|h_L|,|h_R|)|\Delta\lambda|\to0$ on the specified windows.
The [joint process theorem](../../lean/Asymptotics/Families/TukeyJointProcess.lean)
applies to clipped log factors given their marginal limits.

The next shared obligations are local concavity on a neighborhood
containing the consistent fits and a fixed-endpoint shape expansion.
For fractional free endpoints one also needs marginal likelihood-ratio
limits and control near contact when removing clipping. The score tests
alone do not supply these finite-dimensional likelihood laws. Holding
reported scale imposes the exact shape–radius relation and removes the
independent regular direction. The three critical and four fractional
joint rows remain written. The contact and alias problems have separate
limit geometry.
