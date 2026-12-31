# Rank, recovery and submodels

The local theorems return a fitted law. To speak about reported parameters one needs a nonsingular
information matrix, a neighborhood of laws covered by the chart, and a fit confined to it. These are
separate questions.

## 1. Nonsingular information

A null direction is a linear combination of scores that vanishes almost surely. For a positive smooth piece its directional log derivative must vanish throughout the piece by continuity. With an unnormalized kernel it must be a common constant. Once full rank holds, restriction to any smooth immersion preserves it. These checks concern the regular parts specified in [applications](applications.md). They do not give global consistency or rule out distant aliases.

An alternative test uses DQM. The density derivative is $p_0 s$ in $L^1$ by factoring the difference of squares. Thus a null direction annihilates derivatives of all probabilities and characteristic functions. Where a positive continuous density has a differentiable quantile with continuous density locally in the trial, differentiating the cdf identity makes the quantile variation vanish. For moment arguments below the corresponding complete densities have local integrable derivative bounds weighted by every required polynomial, by the same exponential tails as in M. Equivalently use the derivatives at zero of their analytic transforms.

### E and L

In E the statistics listed are linearly independent modulo constants on their supports for positive interior parameters, with the following design conditions. A binomial probability requires size at least one. For CMB the second discrete difference of the log binomial coefficient is strictly negative at an interior count for size at least two. At size one only probability is identified. For CMP, the log factorial has nonconstant first differences. The continuous two-statistic pairs are independent by differentiation on the observation interval. Natural coordinate maps have full column rank, for example $(m,a)\mapsto(-a/(2m^2),-a/2)$ for inverse Gaussian. The positive rate, scale, logit and variance conversions have nonzero derivatives.

For L, varying a location-scale quantile gives $dm+z\,ds$ for every standardized quantile $z$. Two distinct values force both variations to vanish. The half family with fixed threshold needs one nonzero quantile.

### P and B

In P, a free threshold above exponent two produces a unique nonzero simple pole at the edge. After eliminating it, put $t=\log y$, $F=e^{pt}/(1+e^{pt})$. Shape and scale log derivatives modulo constants are spanned, with invertible coefficient change, by
$$
t,\quad \log(1+e^{pt}),\quad tF,\quad F.
$$
Indeed the $a,b$ terms are $pt-\log(1+e^{pt})$ and $-\log(1+e^{pt})$, the $p$ term is $at-(a+b)tF$, and the log-scale term is $p(a+b)F$. In a constant combination take $t\to-\infty$ to eliminate $t$ and the constant. Divide by $e^{pt}$ there to eliminate $tF$. At plus infinity the log term diverges while $F$ stays bounded. All listed restrictions are immersions.

In B the beta poles identify each moving endpoint and the logarithms then identify the shapes. For genbeta a moving upper edge has $b>2$ and supplies the unique pole. With it fixed, the singular log at one identifies the $b$ direction. The remaining combination is
$$
(p\,da+a\,dp)\log y-(b-1)dp\,y^p\log y/(1-y^p).
$$
Use zero then one to eliminate both coefficients if $b\ne1$. At $b=1$ the null equation is $p\,da+a\,dp=0$. Either one held suffices, and if both are free use only the regular stratum away from that ridge.

### J and T

For exponential-power half-kernels the exponent derivative has unique $|z|^v\log|z|$ growth. Each width contributes $|z|^v$ on its own side, and knot motion contributes signed multiples of $|z|^{v-1}$. At $v=1$ those last constants have opposite signs. This proves rank including the symmetric restrictions and snorm. In two-piece Student, the tail logarithm identifies the degrees of freedom, the limits at the knot fix the common constant of the raw shape combination at zero, and at the knot each side has a first-order location term and a second-order width term. This also works for one half with location fixed. The conversions to reported mean, deviation and skew have smooth inverses because the width ratio determines skew and the scale conversion is positive.

Double Pareto rates give separate linear terms on the two sides and the location score takes two distinct values. In Huber's central interval the linear and quadratic terms identify location and scale, then outside it the join derivative varies with distance. Triangular mode has the positive information calculated in J.

For sn with nonzero slant, on the tail favoring that slant the normal cdf factor has exponentially small log derivatives. The quadratic and linear terms identify scale and location, then slant contributes a nonzero score. At symmetry the location and slant are proportional, and either alone is independent of scale. For st at finite degrees of freedom, the unique log tail growth identifies degrees of freedom. At opposite infinities the location score tends to zero, log-scale scores tend to the same positive $\nu$, and slant scores have opposite nonzero signs by the displayed cdf factor in T. Eliminate scale and slant, then location. Positivity and decay exclude a constant location profile.

### W and Q

In trgamma the successive orders $z^p\log z,z^p,\log z$ identify power, scale and gamma shape. The reciprocal transformation preserves this. For gengamma at $Q\ne0$ use the smooth conversion to transformed gamma or its reciprocal, with gamma shape $Q^{-2}$, power $|Q|/s$ and scale $\exp(m-(s/Q)\log(Q^{-2}))$. At zero the shape score has a nonzero cubic term from $H'(0)=1/6$ against linear and quadratic terms.

For expweibull the orders $z^p\log z,z^p$ at infinity identify power and scale, then the exponent multiplies a nonconstant log factor. For pgw look at $\log(-\log S) = \log((1+z^p)^b-1)$, where $S$ is survival. At zero the divergent log term identifies $p$. At infinity the divergent log term then identifies $b$, and the remaining scale change is nonzero. For Gompertz the cumulative hazard is $a(e^{bx}-1)/b$ whose first two Taylor coefficients determine the two differentials. In shifted Gompertz the rate score diverges linearly and the shape score tends to $1/(1+\eta)$.

For frechet the varying quantile is $m+s e^{-u/a}$ over all real $u$. The constant, exponential and exponential times $u$ are independent. For fatigue the standardized normal quantile is $(\sqrt{y/b}-\sqrt{b/y})/a$, $y=x-m$. At fixed observation the location derivative supplies the sole $y^{-3/2}$ term near zero. The coefficients of $\sqrt y$ and its reciprocal then separate shape and scale.

For GEV and GPD at nonzero shape the quantile variations are combinations of $1,e^{-\xi u},u e^{-\xi u}$, with the last identifying shape. At zero use $1,u,u^2$. Fixing the GPD threshold preserves independence. Tukey symmetry identifies location. At negative shape the ratio of the shape derivative of the standardized quantile to the quantile diverges logarithmically at zero probability, as it does at shape zero by Taylor expansion. At positive shape below one half, cancellation of endpoint displacement forces $ds=s\,d\lambda/\lambda$, leaving a unique $u^\lambda\log u$ term. Then scale is identified.

### M and D

* For bhatt the mean, variance and fourth cumulant are $m,s^2+a^2/3,-2a^4/15$. For emg the first three cumulants are $m+1/\lambda,s^2+1/\lambda^2,2/\lambda^3$. Both have invertible derivatives in the strict interior. For foldnorm use the second and fourth moments of the underlying normal. Their combination $E X^4-3(E X^2)^2=-2m^4$ identifies nonzero location magnitude. The location derivative vanishes at symmetry.
* For nig use independent coordinates $(m,\delta,\gamma,\beta)$ as in M and the log moment generating function $mt+\delta(\gamma-\sqrt{\gamma^2-2\beta t-t^2})$ near zero, obtained by the inverse Gaussian integral. Multiply a zero directional derivative by the square root. A linear polynomial times this root equals a quadratic polynomial. The radicand has two simple roots so is not a rational square. The linear polynomial and quadratic must both vanish. The quadratic coefficient gives $d\delta=0$, the constant then gives $d\gamma=0$, and the remaining terms $dm=d\beta=0$.
* For pig the first two factorial moments are $m,m^2+m^3/a$. For skellam the mean and variance are the difference and sum of the rates. For dnorm two distinct bin boundaries identify normal location and scale by differentiating their cdf values. For dweibull use survival at 1 and 2. For dgamma every bin integral of a zero directional density derivative vanishes. A nonconstant combination of $1,\log x,x$ has at most two zeros and cannot change sign in every bin.
* For bbinom at size at least two recover the mean and second moment of the mixing beta from factorial moments divided by those of the design, hence its positive shape pair by smooth inversion. At size one only the success probability remains, with nonzero derivative in either single free shape. For nbinom the consecutive ratio $(k+r)(1-p)/(k+1)$ separates both directions. For yulesimon use the probability at one. For bnbinom the ratio is $(k+r)(k+b)/[(k+1)(k+a+b+r)]$. In a null direction the logarithmic derivative is identically zero as a rational function of $k$. The distinct last pole forces $d(a+b+r)=0$. The other poles force $dr=db=0$ unless $r=b$, in which case $dr=-db$ is the sole remaining null direction. This exchange symmetry also needs label selection away from equality.

## 2. Recovery from finitely many probabilities

Write $P$ for the truth. Work within one family and one fitted mask, respecting holds, domain restrictions and the rank guards.

Let $U$ be any sufficiently small parameter neighborhood in the designated patch. Call a fitted law bad if it has **no** representative in $U$. The following are equivalent for real observations, including integer data.

1. Every sequence of fitted laws converging weakly to $P$ eventually has a representative in $U$.
2. There are finitely many continuity points $t_j$ of the true CDF and $\epsilon>0$ such that
   $\max_j |F_Q(t_j)-F_P(t_j)|<\epsilon$ implies $Q$ has a representative in $U$.

Indeed (2) implies (1). For the converse enumerate a countable dense set of continuity points. If (2) fails, choose a bad law matching the first $n$ cuts to within $1/n$. Monotonicity and approximation from both sides give convergence at every continuity point, hence weak convergence. This contradicts (1).

In particular (1) gives the Hellinger cover in [StrictChart](../../lean/Asymptotics/Intrinsic/Graph.lean#L150), because each CDF difference is at most total variation, which is at most $H$ in our convention. For direct coverage alone one can replace weak convergence in (1) by Hellinger convergence and use the sequential criterion in that metric. Weak convergence is convenient because the existing closure proofs classify just such sequences. For the Hellinger closure of the fitted model the same local conclusion holds if a smaller patch has compact image inside the designated chart, by approximating closure laws and taking limits. This last statement concerns laws only.

**How to check (1).** Start with any bad sequence. Read the closure chapter as a classification of paths, extracting subsequences in the extended coordinates. Rule out every escaping path whose limiting law could equal $P$. On a convergent finite path identify the limiting coordinates, allowing exact symmetries that preserve the fitted mask. A symmetry must carry the nearby laws back into the chosen patch, not just match at the truth. If the sequence itself converges in coordinates modulo that symmetry, the stronger reported-coordinate conclusion follows after relabeling. A list of distinct closure laws without the corresponding path analysis would not suffice.

### A quantitative consequence

At a full-rank regular truth the cuts can be chosen so that for some finite $C$ and **every** fitted law in this model
$$
 H(P,Q)\le C\max_j|F_Q(t_j)-F_P(t_j)|\le C H(P,Q).
$$
The constants and cuts may depend on the truth and mask. The claim is anchored at $P$, with no uniform bound over changing truths.

For a $d$-dimensional open ambient chart, let $A$ be the injective derivative of the doubled root. The density derivative in direction $u$ is $\sqrt p\,Au$ in $L^1$ by factoring the difference of squares. On $\{p=0\}$ the root derivative vanishes by two-sided differentiability and nonnegativity (use positive and negative difference quotients). Thus no nonzero $u$ annihilates the density derivative. Its integrals over half-lines at continuity points determine this signed measure. The cut derivatives therefore span the dual, so choose $d$ independent ones. Differentiability and the least singular value give a local lower bound $c\|h\|$ on the maximum cut difference, while $H\le C'\|h\|$. Restrict this estimate to feasible points. Add the finitely many separating cuts from (2) for this patch. Outside it use $H\le\sqrt2$ and the fixed cut gap. The number of extra cuts is unspecified. This argument gives an alternative to checking all remote likelihood ratios for **geometric separation**. A likelihood maximizer still needs a consistency argument.

The [intrinsic criterion](restricted-fits.md#1-finite-cdf-coordinates) states the exact assumptions. The [empirical CDF restriction](restricted-fits.md#2-an-empirical-cdf-band) is the statistical use.

## 3. Recovering the chart from the law

This is a written audit of paths that converge to an ordinary truth. No family claim here is in Lean.

| Closure proof | Ordinary recovery, viable | Exchange | Size one | Local fit only |
|---|---:|---:|---:|---:|
| [Elementary](../law-closure/elementary.md) | 78 | 0 | 0 | 0 |
| [Gamma and grouped](../law-closure/gamma.md) | 43 | 0 | 0 | 0 |
| [Shape](../law-closure/shapes.md) | 109 | 0 | 0 | 0 |
| [GB2](../law-closure/gb2.md) | 57 | 0 | 0 | 20 |
| [Mixtures](../law-closure/mixtures.md) | 38 | 0 | 0 | 1 |
| [Count laws](../law-closure/counts.md) | 22 | 2 | 3 | 0 |
| [Beta transforms](../law-closure/beta.md) | 38 | 0 | 0 | 11 |
| **Total** | **385** | **2** | **3** | **32** |

The last column also has ordinary local geometry. It is separated because ordinary global likelihood is unbounded. The 385 include 12 interior-and-bound and 9 bound-only screens. The 627 X rows are outside this audit. The counts are recomputed by `screens.py`.

### Ordinary paths

* **Elementary.** Fixed affine kernels recover location and positive scale by two quantiles, also after a fixed monotone transform at an ordinary truth. Double Pareto needs both log tails. Losing one gives a one-sided law. Direct or inverse exponential-excess limits at infinite shape have exponential or inverse-exponential kernels, distinguishable by the tail or behavior at zero. For GEV and GPD the ratio of the second to first quantile derivative in the base coordinate gives shape. Divergent shape gives only collapse under tightness. The Fréchet Gumbel limit has full support. A triangle is identified by its support and mode. The count laws use masses or the characteristic function argument of the chapter.
* **Gamma.** Escaping ordinary gamma and its fixed transforms give collapse or loss of tightness. For transformed gamma, powers and Pareto limits have a finite boundary away from zero, and lognormal has distinct log tails. For Prentice coordinates the lognormal limit as $Q\to0$ is the chart itself. The standardized log-gamma convergence forces the location and scale to their true values. Sign and tail orders distinguish nonzero shape. For grouped gamma and normal the escaping latent paths give at most two adjacent cells. Two bin CDFs identify the normal. Equal gamma bin integrals would force a zero of the density difference in every bin, impossible for a nonzero log ratio $a+b\log x+cx$. Discrete Weibull uses survivals at one and two. Discrete Laplace has fixed location.
* **Shapes.** The common radial compactification separates half laws by support, uniforms by boundedness, and Student limits at two and infinity by tail order. At a finite ordinary two-piece law the mode, side masses and side penalties recover the radial chart and hence the reported coordinates. This step uses the finite limiting chart, without assuming convergence of moments under weak convergence. For slant models infinite slant loses one side, finite slant is identified by the two tail coefficients or Gaussian decay rates. Huber escape gives normal or Laplace, distinguishable by the finite join. Tukey's uniform alias at one and two is outside the regular shape range below one half. Small-shape collapse arguments apply as in the chapter.
* **GB2.** At finite threshold, write $y=x-\mu$. The support fixes $\mu$. The leading contact power $p/t-1$, the first correction of order $y^{1/t}$ with nonzero coefficient, and the tail exponent $q/t$ determine $p,t,q$, then the correction coefficient determines scale. Gamma powers, inverse gamma powers and lognormal differ at a tail or at contact. A bounded power has a finite upper endpoint and a double Pareto has a kink. The subtle [shifted Pareto alias](../law-closure/gb2.md#finite-threshold-limits) requires a free threshold and contact exponent $p/t=1$, excluded by the moving-edge guard $p/t>2$. At threshold minus infinity the chapter gives affine log-ratio limits, with full support or a one-sided exponential, never an ordinary polynomial upper tail on a lower half-line. Tied shapes are covered by the separate tied-shape calculation.
* **Mixtures.** For fatigue, the escaping normal has full support and the half-atom mixture has an atom. At finite shape the endpoint and the coefficients of $\sqrt y,1/\sqrt y$ in the normal quantile identify the chart. The convolution multipliers are bounded on tight paths. Identify their finite limits by the third or fourth cumulant of the limiting law. Folded normal uses the nonnegative location convention. Inverse Gaussian and PIG escape gives atoms, Poisson or infinite-mean laws as applicable. NIG finite interior has two strictly positive exponential tail rates with the Bessel polynomial factor, excluding one-sided, Gaussian and zero-rate limits. The two rates give $\alpha,\beta$, and mean and variance then recover $\mu,\delta$. Gompertz limits at the exponential face and shifted Gompertz at zero shape are distinguished by the hazard and survival tail respectively.
* **Beta transforms.** A nonstandard beta has bounded support with no atoms. Extra gamma and normal limits are unbounded. Generalized beta has an important power ridge when the upper shape is one. The escaping power and exponential log-distance representations require both lower shape and power free. On precisely those masks the rank guard excludes upper shape one. With one factor held the product identifies the other. Other gamma log-distances have an extra polynomial tail factor in log distance. Kumaraswamy escapes give atoms or pairs. For exponentiated and power generalized Weibull the extra limits have a distinctive support endpoint or tail order, as detailed in the chapter.
* **Counts.** At fixed nondegenerate design use positive mass ratios for binomial and CMB, and the first two normalized factorial moments for beta-binomial of size at least two. At size one a fixed design and a single free shape or probability need only the success mass. Geometric, negative binomial and CMP have explicitly invertible first ratios at regular truths. Beta-negative-binomial is treated below.

### Two exchange rows

For beta-negative-binomial write $(r,a,b)$ for size, alpha and beta. From the first four masses one knows three values of
$$
 R_k=(k+1)P(k+1)/P(k)=\frac{k^2+sk+v}{k+d},
 \quad s=r+b,\quad v=rb,\quad d=s+a.
$$
The three equations are linear in $(s,v,d)$. A homogeneous perturbation would give a degree-at-most-two polynomial
$(\Delta s\,k+\Delta v)(k+d)-\Delta d(k^2+sk+v)$
vanishing at three indices. At $-d$ the numerator is nonzero since $a>0$, forcing $\Delta d=0$, then both other coefficients vanish. Thus the solution depends continuously on the masses. Recover $a$ and the unordered roots. With either label held the other is determined. With both free (all free or alpha held), use the permutation placing the pair near the chosen truth. This preserves every nearby law and the holds. The diagonal is already excluded on those masks. Alternating the two labels gives a constant law with nonconvergent reported parameters.

### Three size-one rows

At an interior Bernoulli truth write $p_j=Q\{j\}$. Along a converging sequence of count laws $p_0,p_1$ stay positive and $p_2\to0$. Hence $p_2p_0/p_1^2\to0$. Size zero is impossible. For design $N\ge2$ this ratio is

* CMB with held finite dispersion $\nu$ and free probability: $((N-1)/(2N))^\nu$, bounded away from zero for that fixed $\nu$.
* Beta-binomial with one shape held and the other free: $(N-1)(a+1)(b+N-1)/(2Na(b+N-2))\ge1/4$.

Thus size one is eventually forced even with unbounded designs. Recover the probability, or the free shape from $a/(a+b)$. For random consistent fits the consequence is recovery in probability, or eventually almost surely under almost sure convergence. Free CMB dispersion would invalidate the uniform lower bound.

### Why rank alone cannot replace this audit

Take a fair three-cell law $p$ and independent zero-sum directions $u,v$. Near zero let $p_t=p+tu$. On a distant parameter component $t>2$ let $p_t=p+v/t$, scaling directions to keep positivity. The family is identifiable and the local derivative has full rank, yet $p_n\to p$ in Hellinger distance along the remote component. The local chart misses an entire direction. Conversely the exchange example above has remote labels but covers every nearby law. These are different questions.

## 4. Submodels

A parent model is optional. Any subset of its checks can be borrowed.

For a representation $q_h=p_{f(h)}$, let $f(0)=\theta_0$. Equality of
actual log likelihood ratios on one common sampling event suffices after
a data transformation with verified law. All comparisons are on the
restricted fitted set.

* **Exterior.** A uniform parent exclusion for trials Hellinger distance
  at least $\rho$ from truth suffices if $\inf_{\|h\|>b}H(P,Q_h)\ge\rho>0$.
  Alternatively, confine competitive parent trials to a compact set and
  exclude compact subsets away from the parent truth. A recovery map on
  the child image continuous at that truth is then sufficient. Indeed
  every image trial near truth must have $\|h\|\le b$, and the compact
  remainder outside a suitable open neighborhood is separated. One can
  instead verify exterior exclusion on the child alone. If consistency
  is known, omit this check.
* **Complexity.** A VC bound on any class containing the local restricted
  roots suffices. Restriction, fixed data composition and multiplication
  by a fixed positive function preserve the bound. No complexity bound
  on distant competitors follows or is needed here.
* **Tangent.** A particularly convenient certificate uses ambient
  coordinates in $\mathbb R^d$, possibly constrained. Suppose
  $f(h)=\theta_0+Jh+o(\|h\|)$ and for almost every true observation the
  ambient doubled root ratio has first-order expansion $z^\top s_A+o_x(\|z\|)$
  along the image displacements $z=f(h)-\theta_0$, with bound
  $F_A(x)\|z\|$, $PF_A^2<\infty$. Then $s=J^\top s_A$ and $F=C F_A$
  on a smaller ball. Only $P(J^\top s_A)(J^\top s_A)^\top\succ0$ matters.
  If $s_A\in L^2(P)$ this reads
  $I=J^\top I_AJ$ with $I_A=P s_A s_A^\top$, possibly singular.
  Even ambient score coordinates are optional if the restricted expansion
  is easier. Check leakage along the actual paths $f(tv)$.
* **Limits of the conclusion.** The child need not cover the parent,
  maximize over it, or have a global inverse. The ambient truth may be on
  a boundary, the parent information singular, and the parent maximum
  nonexistent. The child needs two-sided local directions for the stated
  unconstrained limit. An arbitrary measurable selection of versions that
  agree only separately almost surely can change a sample maximum.

For instance take $N(a+b,1)$ with parent coordinates $(a,b)$ at zero.
The information matrix consists entirely of ones. The slice $(h,0)$ has
information one. The equally injective slice $(h,-h)$ has zero information.
For a genuinely nonsmooth parent take $N(a+|b|,1)$ with the same first
slice. No ambient derivative at zero is available.

### Transferring the comparison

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

#### An exact fitted-set identity

[DataTransform](../../lean/Asymptotics/ExpFamily/DataTransform.lean)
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

### Compact confinement under restriction

[Pullback](../../lean/Asymptotics/Confine/Pullback.lean) works with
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

## 5. Worked reductions

### Burr inside GB2

Use $Y=\log X$. In the [GB2 log law](../../lean/Asymptotics/Families/GB2LogLaw.lean)
the parameters are log scale $v$, power $a$ and shapes $p,q$. For
$z=a(y-v)$ and $b(z)=\log(1+e^z)$ the log density is
$\log a-\log B(p,q)+pz-(p+q)b(z)$. Set $p=1,q=k$.
Since $B(1,k)=1/k$, the result is exactly the
[Burr criterion](../../lean/Asymptotics/Families/BurrModel.lean)
$\log a+\log k+z-(1+k)b(z)$. The physical-data Jacobian cancels.

* **Global.** In reported positive coordinates the embedding is
  $(k,a,s)\mapsto(a,1,k,s)$ with $s=e^v$. Use
  [GB2.confines](../../lean/Asymptotics/Families/GB2Regular.lean)
  to get a compact containing truth. For each fixed distance from truth
  its closed exterior within that compact is separated by
  [GB2.compact_excludes](../../lean/Asymptotics/Families/GB2LocalDerivatives.lean).
  Combine the margins. The embedding preserves Euclidean distances,
  including on any further coordinate hold. A closed ball small enough
  to have positive coordinates supplies attainment.
* **Local.** On a small compact box of positive $k,a$ and bounded $v$,
  the density is bounded above by $Ce^{-c|y|}$ uniformly (use $b(z)\ge z$
  on the right and $b(z)\ge0$ on the left). Log derivatives grow at
  most linearly. The squared gradient of the square root has an integrable
  common bound $C'(1+y^2)e^{-c|y|}$. Divide by the true density for the
  squared ratio envelope. The class is definable in the real exponential
  field, hence VC-subgraph by the o-minimal VC theorem. Support is fixed.
* **Rank.** With $d=1-(1+k)/(1+e^{-z})$, the scores in $(k,a,v)$ are
  $1/k-b(z),\ 1/a+(y-v)d,\ -ad$. A vanishing linear combination vanishes
  everywhere by continuity. The left tail first forces the power
  coefficient to vanish, the right tail then eliminates the shape
  coefficient, and the remaining scale score is nonzero.
  The smooth scale conversion preserves rank. The information is the
  corresponding ordered principal block of GB2 information, taken
  **before** inversion.

This route uses the global GB2 inequalities even though the Burr optimum
can lose a nonvanishing amount against a four-parameter GB2 fit.

### Cauchy at one degree of freedom

The [restricted Student result](../../lean/Asymptotics/Families/StudentHeld.lean)
requires $\nu>1$ at truth. With $\nu=1$ held, the slice density is
$s/[\pi(s^2+(x-m)^2)]$, $s>0$. The parent boundary is irrelevant
to the two free directions.

* **Global.** Choose $d>0$ so every interval of length $2d$ has true
  probability less than $1/4$. Uniform empirical CDF convergence gives
  simultaneous empirical mass at most $1/3$ eventually. For $s<d$, bound
  the log density by $-\log\pi-\log s$ inside $[m-d,m+d]$ and
  $-\log\pi+\log s-2\log d$ outside. The mean is at most
  $C+\tfrac13\log s$. Large scale is excluded by $-\log(\pi s)$.
  With scale bounded above and below, take a fixed bounded interval of
  truth mass above $1/2$. On it the log density tends uniformly to
  $-\infty$ as $|m|\to\infty$, and elsewhere is bounded above.
  The true log density is integrable. These three bounds give compact
  confinement with a fixed mean margin. On a compact box, log ratios are
  uniformly bounded with bounded parameter derivatives. A finite-net LLN
  and strict KL separation by identification give exterior exclusion.
* **Local.** On this box the root ratios and both log derivatives are
  bounded, and the class is semialgebraic. With $z=(x-m)/s$ the scores
  are $2z/[s(1+z^2)]$ and $(z^2-1)/[s(1+z^2)]$. They are independent
  as functions by parity. Substituting $z=\tan U$ with $U$ uniform on
  $(-\pi/2,\pi/2)$ gives information $I_2/(2s^2)$, so the joint
  limit covariance is $2s^2 I_2$. Either coordinate hold works too.

The larger Student model allowing **all** $\nu>0$ illustrates why parent
attainment would be excessive. For distinct data with $n>1$, center at
one observation and send $s\downarrow0$ at fixed $0<\nu<1/(n-1)$.
The product is asymptotic to a positive constant times
$s^{-1+(n-1)\nu}$, which diverges. This example enlarges the package's
restricted Student domain. It says nothing adverse about the Cauchy slice.

### Lomax inside Burr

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

The research file [LomaxBurr](lean/LomaxBurr.lean) also derives the exact joint Lomax
limit from `Burr.mle_limit_held_log` and coordinate inversion. If $J$ is
the shape-scale principal block of Burr information at $(k,1,1/r)$ and
$A=\operatorname{diag}(1,-r^2)$, the projected score identity gives
$J=A^\top I_L A$. Thus the covariance in rate coordinates is
$A J^{-1} A^\top=I_L^{-1}$. This uses the information of the restricted
model before inversion. The held maximization event agrees on the entire
fitted quadrant. The check uses the existing Lomax score variance identity
and never calls `Lomax.mle_limit`.

### Smooth GED inside SGED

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

The research file [SmoothSymmetry.lean](lean/SmoothSymmetry.lean) derives the smooth GED endpoint from SGED.

### Fixed-scale GPD inside Lomax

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
