# Normal inverse Gaussian likelihood uniqueness

TASK-601.7 · 2026-11-30 · Base ed6291f4fd9025c0444290933fb472b1989e1348

**Proved.** The all-free NIG MLE can have multiple global maximizers on a sample with every observation distinct. The explicit symmetric sample below has 2,002 observations. A finite witness beats the fitted normal, both threshold inverse-Gaussian orientations, and every fit fixed by reflection. Attainment and reflection give at least two global maximizers. The interval lower bound on the gap over the IG faces exceeds 0.2898 in mean log likelihood.

**Proved.** Every hold mask that lacked a singleton proof admits nonuniqueness on some nonconstant data at valid held values. The three earlier singleton rows still hold.

**Proved almost everywhere.** Fix the held values and a positive count pattern on $k$ occupied levels. If $p$ coefficients are free and $k>2p$, an attained MLE is unique outside the explicit null set below. All-free, this applies to jointly absolutely continuous samples of size at least nine. At size two, four held-scale masks have nonuniqueness on open sets of distinct samples.

## Hold masks

The table concerns finite MLEs on nonconstant data. Attainment and the proved constant-data cases carry over. [NIG math report](2026-11-30-nig-math-report.md#holds-and-uniqueness)

| Held coefficients | Result | Witness or proof |
|---|---|---|
| None | Can be nonunique | Distinct symmetric sample |
| $\mu$ | Can be nonunique | Crossing with held location |
| $\delta$ | Can be nonunique | Two-point reflection |
| $\alpha$ | Can be nonunique | Distinct symmetric sample, $\alpha=10$ |
| $\beta$ | Can be nonunique at every held value | Crossing at nonzero tilt, centered crossing lifted at zero |
| $\alpha,\beta$ | Can be nonunique | Held-shape crossing lifted to free location |
| $\alpha,\delta$ | Can be nonunique | Two-point reflection |
| $\alpha,\mu$ | Can be nonunique | Held-shape crossing with tilt profiled out |
| $\beta,\delta$ | Can be nonunique | Two-point reflection at zero tilt |
| $\beta,\mu$ | Can be nonunique | Crossing with held location at zero tilt |
| $\delta,\mu$ | Unique | Explicit tilt and strictly decreasing shape score |
| $\alpha,\beta,\delta$ | Can be nonunique | Two-point reflection |
| $\alpha,\beta,\mu$ | Can be nonunique | Held-shape crossing |
| $\alpha,\delta,\mu$ | Unique | Explicit tilt |
| $\beta,\delta,\mu$ | Unique | Strictly decreasing shape score |
| All four | Specified model | Evaluate |

## Density bounds and reflection

Put $y=x-\mu$, $q=\sqrt{\delta^2+y^2}$, $\gamma=\sqrt{\alpha^2-\beta^2}$, and $E=\alpha q-\beta y-\delta\gamma$. Then $E\ge0$, $E''(x)=\alpha\delta^2/q^3$, and the density is $(\alpha\delta/\pi q)K_1^e(\alpha q)e^{-E}$, where $K_1^e(z)=e^zK_1(z)$. We use
$$
\max\!\left(\frac{\delta}{\pi q^2},\frac{\delta\sqrt{\alpha/(2\pi)}}{q^{3/2}}\right)e^{-E}
\le f(x)\le G_\alpha(q,\delta)e^{-E},\qquad
G_\alpha(q,\delta)=\frac{\sqrt{\alpha\delta^2/q^3+3\delta^2/(4q^4)}}{\sqrt{2\pi}} .
\tag{1}
$$
The second lower bound and upper bound follow from $K_1^e(z)=\sqrt{\pi/(2z)}\,\mathbb E\sqrt{1+U/(2z)}$, where $U\sim\mathrm{Gamma}(3/2,1)$, using the lower bound one and Jensen's inequality. For the first lower bound and a comparison with Cauchy used below, substitution in the Bessel integral gives
$$
zK_1(z)=\int_0^\infty e^{-\sqrt{z^2+u^2}}\,du\in[e^{-z},1].
$$
[Density bounds and escape classes](2026-11-30-nig-math-data/escape-proof.md#density-bounds)

On a symmetric sample, $(\alpha,\beta,\delta,\mu)\mapsto(\alpha,-\beta,\delta,-\mu)$ preserves the likelihood and the holds used in the reflection examples. If an attained global maximizer moves under this map, its image is another global maximizer. At a fixed point $\beta=\mu=0$. The centered Gaussian mixture then bounds the density at $x\ne0$ by the maximum over centered normals with any variance, $1/(|x|\sqrt{2\pi e})$.

### Distinct symmetric sample

Take $\pm4$ and the pairs $\pm r_j$, with $r_j=1+j/10^6$ for $0\le j<1000$. The mass inequalities are strict at every atom. They remain strict if all 1,000 inner radii equal one. The comparisons below allow the inner radii anywhere in $[1,T]$, $T=1.001$.

Write $L$ for total log likelihood and $N_0=-\tfrac12(1+\log(2\pi))$. At every reflection-fixed parameter, $L/n\le N_0$ by the mixture bound. The fitted normal also has $L/n\le N_0$ because its variance is at least one. Put $M=4$. A right IG threshold with positive sample likelihood has the form $-u$, $u>M$. Its profiled mean log likelihood is
$$
N_0-\frac12\log\left(\frac2n\sum_r\frac{r^2}{1-r^2/u^2}\right)
-\frac3{2n}\sum_r\log(1-r^2/u^2),
\tag{2}
$$
summing over the $n/2$ radii including $M$. Indeed, the IG residual mean is $u$ and each symmetric pair contributes $2r^2/[u(1-r^2/u^2)]$ to $\sum_i (y_i-u)^2/y_i$ in the profiled shape denominator. [Threshold profile](2026-11-30-nig-math-report.md#threshold-ig-and-skew-cauchy-as-models)

Put $b=1-M^2/u^2$, $\lambda=3/n$, and
$$
K=\left(\frac{1-2/n}{1-\lambda}\right)^{1-\lambda}
  \left(\frac{2}{n\lambda}\right)^\lambda.
$$
The argument of the first logarithm in (2) is at least $1-2/n+(2/n)M^2/b\ge K(M^2/b)^\lambda$, by weighted AM–GM. The terms in $\log b$ cancel, giving the uniform upper bound
$$
N_0-\frac12\log(KM^{2\lambda})-\frac{3(n-2)}{4n}\log(1-T^2/M^2).
\tag{3}
$$
Reflection gives the same bound for the left IG face.

Use the witness $(\alpha,\beta,\delta,\mu)=(10,9.99,0.01,-1)$. At $-r$ use the first lower bound in (1) with $q\le\sqrt{0.01^2+(T-1)^2}$ and $y\ge1-T$. At $r$ use the second lower bound with $q\le\sqrt{0.01^2+(T+1)^2}$ and $y\ge2$. Each prefactor decreases in $q$ and the tilt is positive. At the outer points evaluate (1) directly. The witness has $L/n>-1.082633$, the IG upper bound is below $-1.372506$, and $N_0<-1.418938$. The strict mass inequalities exclude critical and supercritical collapse. The attainment criterion gives a finite winner, and reflection gives a distinct winner. For $\alpha=10$ held, the same witness and fixed-point bound work, and the strict half-mass check excludes collapse on that slice. [Attainment criterion](2026-11-30-nig-math-report.md#attainment-and-exact-mass-checks) · [Lean criterion](../../lean/UnivariateML/Family/NIG2Criterion.lean) · [Interval results](2026-11-30-nig-uniq-data/results.json)

### Two-point reflection

For $x=(-1,1)$ with $\delta=0.01$ held, the preceding witness has $L/2>-1.032$, above $N_0$. This excludes the reflection-fixed locus and the normal. Positive held scale excludes collapse.

For $\beta=0,\delta=0.01$ held, the fixed locus has $\mu=0$, $q=\sqrt{1+\delta^2}$, and $E=\alpha(q-\delta)$. Using (1) and maximizing $\alpha e^{-2\alpha(q-\delta)}$ gives the uniform per-density bound
$$
\frac{\delta}{\sqrt{2\pi}\,q^2}\sqrt{\frac{q}{2e(q-\delta)}+\frac34}.
$$
It gives $L/2<-5.557$. The witness $(1,0,0.01,1)$ has $L/2>-2.547$ by (1). Attainment holds on this mask. The same fixed-locus upper bound and witness apply with $\alpha=1,\delta=0.01$ held and tilt free, or with $\alpha,\beta,\delta$ all held at the witness values.

All four strict comparisons persist for $(-r,r)$ in an open neighborhood of $r=1$. Translation gives arbitrary midpoints. Hence each of these masks at the stated holds has a nonuniqueness set containing an open set of two-observation samples. [Interval results](2026-11-30-nig-uniq-data/results.json)

## Crossings of scale maxima

For a closed one-parameter sample path and a separator $\tau>0$, let $M_-(t)$ and $M_+(t)$ be the maximized log likelihood with $\delta\le\tau$ and $\delta\ge\tau$, respectively. The examples establish continuous attained values, opposite strict signs of $M_--M_+$ at the endpoints, and a strict likelihood loss at $\tau$ compared with some feasible point for every $t$. Define
$$
t_*=\min\{t:M_-(t)=M_+(t)\}.
\tag{4}
$$
The first zero exists in the interior of the path. Both maximizing values there are global, with one scale strictly below and one strictly above $\tau$.

For the compactness used here, distinct levels stay separated and bounded on each closed sample path, with fixed counts and eligible atoms. The escape estimates apply along sample sequences converging to a member of the path: the remote distances and span retain positive lower bounds where used. Positive normal, Cauchy and skew-Cauchy traces converge at the moving observations to the limiting densities there. Strictly improving a reachable trace within its scale region excludes it as a maximizing-sequence limit. A fixed positive witness excludes zero traces. This gives compactness for maximizing sequences locally along the path once the indicated faces have been excluded. A convergent subsequence gives upper semicontinuity of each value, and evaluation at a fixed winner gives lower semicontinuity. [Escape proof](2026-11-30-nig-math-data/escape-proof.md)

### Held shape

Take $x(s)=(-D,-s,-s,-s,s,s,s,D)$, $D=1000$, $10^{-500}\le s\le s_h=0.01$, with $\alpha=1,\beta=\mu=0$ held. Let $\tau=0.1$ and write $G=G_1$ from (1).

At least one outlier is at distance at least $D$ from any location. On the separator the total log likelihood is at most
$$
7\log G(\tau,\tau)+\log G(D,\tau)+\tau-D.
$$
For $s=s_h$ and $\delta\le\tau$, at most three factors have $q<s_h$. Bound three by $C_0/\delta$, $C_0=\sqrt{\tau+3/4}/\sqrt{2\pi}$, four by $\delta G(s_h,1)$ and the distant outlier by $\delta G(D,1)e^{\tau-D}$. This bounds $L$ by
$$
3\log C_0+4\log G(s_h,1)+\log G(D,1)+2\log\tau+\tau-D.
$$
For $\delta\ge\tau$, $L\le8\log G(\tau,\tau)$.

The witness $\mu=0,\delta=D^2$ beats the separator uniformly by over 800 in total log likelihood and beats the narrow bound at $s_h$ by over 800. The uniform comparison uses that the witness density decreases in $|x|$, so $s_h$ gives its worst value. At $s=10^{-500}$, the witness $\mu=0,\delta=s$ beats the broad upper bound by over 200. At fixed location, likelihood vanishes at both scale ends, so both values are attained. Equation (4) gives the example with $\alpha,\beta,\mu$ held. With $\alpha,\mu$ held, the conditional tilt is zero on this centered sample and the same $s_*$ works. With $\alpha,\beta$ held and location free, attainment follows from the strict half-mass checks and the absence of a winning face. An off-center global winner gives a reflection pair. If every winner is centered, both centered scales are global. [Interval checks](2026-11-30-nig-uniq-data/bounds.py)

### Nonzero held tilt

Use the same $x(s),D,\tau,s_h$ with $\beta=1$ held and $10^{-1000}\le s\le s_h$. A coarse version of (1) is
$$
f(x)\le\delta(\sqrt{\alpha}\,q^{-3/2}+q^{-2})e^{-E}.
\tag{5}
$$
The following bounds apply throughout the separator and throughout the narrow region at $s_h$.

- For $1<\alpha\le2$ and $\mu<-D/2$, seven observations are at distance at least $D/3$. Equation (5) gives the product bound $3^8\tau^6(D/3)^{-21/2}$.
- For $1<\alpha\le2$ and $\mu\ge-D/2$, the left outlier has $E\ge D-2\tau$. At the separator bound all eight prefactors by $3/\tau$. At $s_h$ in the narrow region bound three by $3/\delta$ and five by $3\delta/s_h^2$, retaining the outlier exponent.
- For $\alpha>2$, an outlier has $E\ge\alpha(D/2-\tau)\ge\alpha D/3$. Use the same prefactor counts with $1+\sqrt{\alpha}$ in place of $3$. The bound is largest at $\alpha=2$, since $8\log(1+\sqrt{\alpha})-\alpha D/3$ decreases thereafter.

The normal is reachable within the broad region, with total log likelihood above $-61.069$ uniformly along the path. The separator bounds and the narrow bounds at $s_h$ are all below $-66.022$. For the other endpoint put $R_q=1+2D/\tau$ and $\kappa=\alpha\delta^2/q_{\max}^3$ on $[-D,D]$. In the broad region $q_{\max}/q_{\min}\le R_q$, and $E(-D)+E(D)\ge\kappa D^2$ by strong convexity. Equation (5) gives the product upper bound $(R_q^{3/2}\sqrt{\kappa}+1/\tau)^8e^{-\kappa D^2}$. Using $8\log(1+\sqrt{\kappa})-\kappa D^2\le16/D^2$ bounds $L$ by $118.843$. At $s=10^{-1000}$, the witness $(2,1,s,0)$ has $L>5177.44$.

Strict mass checks exclude positive collapse. A skew-Cauchy trace at positive scale improves by raising $\alpha$ at fixed scale and location. The normal trace can compete only in the broad region. The sample is symmetric with standardized fourth moment greater than three throughout the path. In the normal chart set $A=\beta\sigma B$ at the fitted normal and let $B\downarrow0$. This keeps tilt exactly held, sends $\delta$ to infinity, and the positive excess-kurtosis term strictly improves the normal. Both regions thus have attained continuous values. Equation (4) supplies a sample for $\beta=1$. Affine rescaling and reflection give examples for all nonzero held tilts. [Normal expansion](2026-11-30-nig-math-report.md#normal-seam) · [Interval results](2026-11-30-nig-uniq-data/results.json)

### Held location

Hold $\mu=0,\beta=0$. For each sign take 100 observations at magnitude $s=10^{-48}$, 99 at magnitude one, and one at magnitude $D$. Vary $D$ from $4$ to $10^{12}$. Put $\tau=10^{-12}$, $w=0.495$, and $\eta=0.005$. The respective weights are $1/2,w,\eta$. At each $\delta$ the unique shape maximizer solves
$$
\delta=\overline{q_iR(\alpha q_i)},\qquad R(z)=K_0(z)/K_1(z).
\tag{6}
$$
The ratio $R$ increases strictly from zero to one. Differentiating $K_1/K_0$, the expectation of $\cosh v$ under normalized weight $e^{-z\cosh v}$, gives minus its variance. Also $R(z)\ge zK_0(z)$ by $zK_1(z)\le1$. Integrate the $K_0$ integrand up to $\log(1/z)$ to get $K_0(z)\ge e^{-1}\log(1/z)$ for $0<z<1$. Integrating over $[0,1]$ gives $K_0(z)>0.1$ for $0<z\le1$.

Use the half-contact Cauchy reference $C(D)=-\log\pi-2\eta\log D$ obtained by replacing the central observations by zero. The centered Cauchy mean log likelihood on the actual sample is
$$
C(D)-\tfrac12\log(1+s^2/\delta^2)-w\log(1+\delta^2)-\eta\log(1+\delta^2/D^2).
\tag{7}
$$
The NIG mean log likelihood is at most this value plus $\alpha\delta$, by $zK_1(z)\le1$.

For $0<\delta\le\tau$, the levels of magnitude one alone make the right side of (6) larger than $\delta$ at the trial $\alpha=\delta/4$, since $w e^{-1}\log(4/\tau)/4>1$. Thus the profiled shape is below $\delta/4$. Equations (6)–(7) give a mean log upper bound $C(D)-0.24\delta^2$. The narrow witness $\delta=10^{-24},\alpha=10^{-70}$ has mean log likelihood above $C(D)-10^{-46}$ uniformly in $D$, by (7) and $zK_1(z)\ge e^{-z}$. Thus the separator loses throughout. At $D=4$ the fitted normal exceeds $C(4)$ by over $0.0163$ in mean log likelihood, so the broad region wins.

At $D=10^{12}$ split the broad region at $\varepsilon D$, with $\varepsilon=10^{-4}$. For $\delta\le\varepsilon D$, (6) implies $R(\alpha D)\le\varepsilon/\eta<0.1$. Hence $\alpha D<1$ and $\alpha\delta\le10\delta^2/(\eta D^2)$. On $\tau\le\delta\le1$ this gives the mean log upper bound $C(D)-0.2\delta^2$ by $\log(1+\delta^2)\ge\delta^2/2$. On $1\le\delta\le\varepsilon D$ the upper bound is $C(D)-0.3$, using $w\log 2-10\varepsilon^2/\eta>0.3$.

For $\delta\ge\varepsilon D$, use $q_{\max}/q_{\min}\le R_q=\sqrt{1+\varepsilon^{-2}}$. Set $\kappa=\alpha\delta^2/q_{\max}^3$ and $\rho=D\sqrt{\kappa}$. Equation (5) and the two outer exponents give the product bound
$$
D^{-n}(R_q^{3/2}+1/\varepsilon)^n (1+\rho)^n e^{-\rho^2}.
$$
The last factor is at most $(1+\sqrt n)^n$, by splitting at $\rho=\sqrt n$ and differentiating above that point. The mean log upper bound is below $C(D)-5$. The narrow witness therefore beats the whole broad region at $D=10^{12}$.

The standardized fourth moment $(s^4/2+w+\eta D^4)/(s^2/2+w+\eta D^2)^2$ exceeds five at $D=4$ and increases thereafter, by differentiation in $D^2$. Thus the symmetric perturbation $A=0$, small $B>0$, strictly improves the normal while preserving the holds and staying in the broad region. A Cauchy boundary point improves by raising $\alpha$ at its scale. All residuals are nonzero and the observations straddle $\mu$, excluding competitive collapse and IG, respectively. Therefore the region values are attained and continuous, and (4) defines a sample with two maximizing scales. Releasing tilt preserves that fit problem because the conditional optimum is zero at each $\alpha,\delta$. With only $\beta=0$ held, the same sample still attains a finite global MLE by the strict mass checks and the improving centered perturbation of the normal. An off-center global winner gives a reflection pair. If every winner is centered, both scales from (4) are global. [Interval checks](2026-11-30-nig-uniq-data/bounds.py) · [Normal expansion](2026-11-30-nig-math-report.md#normal-seam)

## Almost-everywhere uniqueness

Let $z=(z_1,\ldots,z_k)$ be distinct occupied levels of fixed positive counts $m_i$, and let $L_\theta(z)=\sum_i m_i\log f_\theta(z_i)$. The free parameter space of a fixed admissible hold slice is open in $\mathbb R^p$. Write $S_\theta(x)=\partial_x\log f_\theta(x)$. Define two sets by explicit likelihood and score equations.

- $E_0$ consists of $z$ admitting $\theta\ne\theta'$ with $S_\theta(z_i)=S_{\theta'}(z_i)$ at every level.
- $E_1$ consists of $z$ admitting $\theta\ne\theta'$ with $L_\theta=L_{\theta'}$, both free-parameter scores zero, and unequal sample scores at some level.

Every finite tie is in $E_0\cup E_1$. Two distinct parameter points have different analytic sample-score functions. The limits as $x\to\pm\infty$ are $\beta\mp\alpha$, identifying $\alpha,\beta$. The differentiated expansion of the scaled Bessel integral gives
$$
S_\theta(x)=\beta\mp\alpha-\frac{3}{2x}
+\frac{-3\mu/2\ \pm(\alpha\delta^2/2-3/(8\alpha))}{x^2}
+O(|x|^{-3}).
$$
The sum and difference of the two second-order coefficients identify $\mu$ and $\delta>0$. [Bessel integral and asymptotics](2026-11-30-nig-math-data/escape-proof.md#density-bounds)

For $E_0$, every zero of $S_\theta-S_{\theta'}$ has finite order. Fix the vector of orders at the $k$ levels. At a zero of order $d$, the $(d-1)$-st derivative vanishes with nonzero level derivative. The $k$ equations have diagonal nonsingular level Jacobian, so the implicit function theorem locally puts the levels on a smooth graph over $(\theta,\theta')\in\mathbb R^{2p}$. For each order vector, countably many charts cover the corresponding locus. The level images are null for $k>2p$, since smooth images of compact pieces of lower dimension are null.

For $E_1$ choose a chart where $\partial_{z_i}(L_\theta-L_{\theta'})\ne0$. The equal-value equation solves $z_i=H(z_{-i},\theta,\theta')$. Both parameter scores vanish at a tie in $E_1$, so $\nabla_{\theta,\theta'}H=0$ there. For each fixed $z_{-i}$, Sard's theorem makes these critical values null in $z_i$. The chart image of the critical locus is measurable by compact exhaustion of the relatively closed gradient-zero locus. Fubini and a countable chart cover give a null set of level vectors for every $k$. This completes the proof for $k>2p$. The repository's compact-envelope Rademacher argument also gives almost-everywhere agreement of sample derivatives at global winners, leaving the same $E_0$ calculation. [Lean generic uniqueness](../../lean/UnivariateML/Generic/UniqueAE.lean)

## Fitter consequences and Lean order

- Holds $\delta,\mu$, $\alpha,\delta,\mu$, or $\beta,\delta,\mu$ permit `unique = TRUE` after a checked solve. The tilt profile is $\beta=\alpha(\bar x-\mu)/\sqrt{\delta^2+(\bar x-\mu)^2}$. The profiled shape score is $n\sqrt{\delta^2+(\bar x-\mu)^2}-\sum_i q_iR(\alpha q_i)$. With tilt held its first term becomes $n\delta\alpha/\gamma$. The scores are strictly decreasing with the endpoint signs of the prior proof. An all-held evaluation has the specified singleton. [Conditional profiles](2026-11-30-nig-math-report.md#fitter-structure-and-certification)
- Every other mask needs `unique = NA` when a successful result has unresolved cardinality. The generic theorem concerns a law on the levels. A fixed input needs a sample-specific proof to claim a singleton. An unresolved certificate can keep a successful checked search result with `certified = FALSE`.
- Return a typed complete maximizing set with `unique = FALSE` when the tie and the whole set are certified. Reflection supplies a second point from a proved off-center global winner. For these examples with a scalar analytic profile and a compact maximizing set, the set is finite by the identity theorem and nonconstancy of the profile. Complete enumeration still requires isolating all winning roots or certifying the set in higher-dimensional profiles. The current NIG outcome maps `Ok` to undetermined cardinality. [Fitter outcome](../../../univariateML-cpp/include/cppunivariate/distributions/nig/mle.hpp) · [Singleton proof sites](../../validation/singleton-proof-sites.csv) · [Failure handling](../../validation/diagnostics.md#wrapper-failure-handling-rule-r6)

Lean priorities, smallest first.

1. Reflection and the fixed-point lemma. The explicit tilt and scalar singleton reductions can take monotonicity of $K_0/K_1$ as a hypothesis initially.
2. Two-region crossing by attainment, continuity, endpoint reversal, and the strict separator gap.
3. The elementary density bounds and the weighted AM–GM face bound, then the distinct-sample counterexample using the existing attainment criterion.
4. The scale-crossing examples with compactness along moving samples and the normal inward perturbations.
5. Sample-score identifiability and the countable smooth-graph proof of the generic theorem, reusing the compact-envelope Rademacher infrastructure.

**Open.** For $k\le2p$, the general almost-everywhere classification for the nonunique-capable masks remains open apart from the two-observation open sets above and the earlier existence results. Closing the gap requires a sharper bound on coincident sample scores or using equal-value and stationarity conditions inside $E_0$. The counterexamples are stated at specific held values except where a transfer is proved. Other values, such as arbitrary nonzero tilt with both shape and tilt held, require separate classification. Complete enumeration of the maximizing sets in the examples also remains open.

## Numerical evidence

The replay checks the elementary comparisons using 50-digit mpmath intervals and computes the finite witnesses directly with `mpmath.besselk` at 65 and 100 digits. The direct values agree within $10^{-59}\max(1,|v|)$ in the precision replay. The narrow witness with location held loses about $9.95\times10^{-49}$ relative to $C(D)$. The smallest decisive separator or broad-region bound is $2\times10^{-25}$ below $C(D)$ in mean log likelihood. The interval inequalities certify the comparison. The separate SciPy scan is exploratory. [Replay](2026-11-30-nig-uniq-data/check.py) · [Interval checks](2026-11-30-nig-uniq-data/bounds.py) · [Results](2026-11-30-nig-uniq-data/results.json) · [Exploratory scan](2026-11-30-nig-uniq-data/profiles.py) · [Scan output](2026-11-30-nig-uniq-data/profiles.json)

From the worktree root, using one workstation CPU slot per run.

~~~sh
export TMPDIR="$PWD/build/tmp"
mkdir -p "$TMPDIR"
D=dev/research/evaluations/2026-11-30-nig-uniq-data
PYTHONDONTWRITEBYTECODE=1 /tmp/umvl-cpu/run python3 "$D/check.py"
/tmp/umvl-cpu/run python3 "$D/profiles.py"
~~~

The evaluation concerns mathematics and numerical evidence. The library, binding, and Lean test suites are outside this scope.
