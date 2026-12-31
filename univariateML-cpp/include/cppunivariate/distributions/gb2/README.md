---
id: gb2
inference_numeric:
  - regime: primary interior
    available: true
    condition: "finite shape1 > 0, shape2 > 0, shape3 > 0 and scale > 0; any regular subset free"
    classification: "dev/research/evaluations/2026-10-31-inference-1-report.md#family-by-family-classification"
regularity: []
name: Transformed beta (GB2)
support: {type: real, lower: 0, upper: inf, closed: [false, false]}
params:
- name: shape1
  symbol: 'q'
  role: shape
  domain: (0, inf)
  simulate: 2
  kind: regular
- name: shape2
  symbol: 'a'
  role: shape
  domain: (0, inf)
  simulate: 1
  kind: regular
- name: shape3
  symbol: 'p'
  role: shape
  domain: (0, inf)
  simulate: 2
  kind: regular
- name: scale
  symbol: 'b'
  role: scale
  domain: (0, inf)
  simulate: 1.0
  kind: regular
r:
  density: dgb2
  sampler: rgb2
  control:
    tol: Requested relative accuracy of every free coefficient.
    iterlim: "Work limit per solve: 1 * min(iterlim, 100000) solver iterations; per certificate: 128 * min(iterlim, 100000) certificate evaluations."
log_density: log(shape2)-log(x)-loggamma(shape3)-loggamma(shape1)+loggamma(shape3+shape1)+shape3*shape2*log(x/scale)-(shape3+shape1)*log(1+(x/scale)**shape2)
limits:
  - {firmness: proved, model: weibull, when: 'With shape3 held at one, the Burr submodel tends to its Weibull face.', status: WeibullBoundary, fixed: [shape3], detect: 'The delegate closes the signed Lomax comparison at held power or the signed exterior and compact profile comparisons at free power.', detect_firmness: proved, detect_proof: ["univariateML-cpp/include/cppunivariate/distributions/burr/README.md#details"]}
  - {firmness: proved, model: invweibull, when: 'With shape1 held at one, the inverse Burr submodel tends to its inverse-Weibull face.', status: InvWeibullBoundary, fixed: [shape1], detect: 'The delegate closes the signed Lomax comparison at held power or the signed exterior and compact profile comparisons at free power.', detect_firmness: proved, detect_proof: ["univariateML-cpp/include/cppunivariate/distributions/invburr/README.md#details"]}
  - kind: nonexistence
    name: unbounded likelihood
    firmness: proved
    when: The log-scale dispersion tends to zero at the common observation while the remaining free coefficients allow concentration.
    detect: All observations are equal, and the held coefficients still permit concentration at that value.
    status: Unbounded
    message: unbounded
    detect_firmness: proved
    proof: ["univariateML-cpp/include/cppunivariate/distributions/gb2/README.md#details"]
    detect_proof: ["univariateML-cpp/include/cppunivariate/distributions/gb2/README.md#details"]
  - {firmness: proved, model: trgamma, when: 'The beta shape $q$ tends to infinity with $a,p$ and $b/q^{1/a}$ fixed.', status: TrGammaBoundary, detect: 'With only power held on the observation scale, the powered log span $D$ is at most $0.01$ and the normalized third central moment is negative with magnitude exceeding $69D$ by a floating-point margin. A held power and held beta shape may also use the signed beta-prime ordinary gamma comparison. The exploratory route selects by a numerical likelihood margin and reports an uncertified limit.', detect_firmness: proved, detect_proof: ["dev/research/evaluations/2026-11-25-fpareto-math-report.md#from-stationary-exclusion-to-a-global-face-bound", "UnivariateML.ShapeFacesFellerPareto.narrow_span_stationary_bound", "univariateML-cpp/include/cppunivariate/distributions/betapr/README.md#non-unit-held-shape-certificate"]}
  - {firmness: proved, model: invtrgamma, when: 'The beta shape $p$ tends to infinity with $a,q$ and $bp^{1/a}$ fixed.', status: InvTrGammaBoundary, detect: 'With only power held on the observation scale, the powered log span $D$ is at most $0.01$ and the normalized third central moment is positive with magnitude exceeding $69D$ by a floating-point margin. A held power and held beta shape may also use the signed beta-prime inverse gamma comparison. The exploratory route selects by a numerical likelihood margin and reports an uncertified limit.', detect_firmness: proved, detect_proof: ["dev/research/evaluations/2026-11-25-fpareto-math-report.md#from-stationary-exclusion-to-a-global-face-bound", "UnivariateML.ShapeFacesFellerPareto.narrow_span_stationary_bound", "univariateML-cpp/include/cppunivariate/distributions/betapr/README.md#non-unit-held-shape-certificate"]}
  - {firmness: proved, model: lnorm, when: 'The beta shapes satisfy $p=q=K\to\infty$, the power is $a=\sqrt{2\psi_1(K)}/\sigma$, and $b=e^\mu$, for fixed $\sigma>0$ and $\mu$. Here $\psi_1$ is the trigamma function.', status: LognormalBoundary, detect_firmness: numerical}
  - {firmness: proved, model: pareto, when: 'The power $a$ tends to infinity with $qa>0$, $p$ and $b$ fixed.', status: ParetoBoundary, detect: 'A subunit held beta shape and held scale can give a strict endpoint density bound. Unit-shape submodels can use a Burr signed global or held-scale comparison. The exploratory comparison reports an uncertified limit.', detect_firmness: proved, detect_proof: ["univariateML-cpp/include/cppunivariate/distributions/gb2/README.md#details", "univariateML-cpp/include/cppunivariate/distributions/burr/README.md#held-scale-certificate-task-1164"]}
  - {firmness: proved, model: power, when: 'The power $a$ tends to infinity with $pa>0$, $q$ and $b$ fixed.', status: PowerBoundary, detect: 'A subunit held beta shape and held scale can give a strict endpoint density bound. Unit-shape submodels can use a Burr signed global or held-scale comparison. The exploratory comparison reports an uncertified limit.', detect_firmness: proved, detect_proof: ["univariateML-cpp/include/cppunivariate/distributions/gb2/README.md#details", "univariateML-cpp/include/cppunivariate/distributions/burr/README.md#held-scale-certificate-task-1164"]}
  - {firmness: proved, model: dblpareto, name: double Pareto, when: 'The power $a$ tends to infinity with $qa>0$, $pa>0$ and $b$ fixed.', status: DoubleParetoBoundary, detect_firmness: numerical}
holds: []
examples: |
  set.seed(1)
  x <- rml(200, mlgb2())
  mlgb2(x)

summary: The generalized beta distribution of the second kind provides a flexible four-parameter model for positive data.
classification: specialist
classification_reason: Used to model income and loss sizes with independently adjustable tails and scale.
aliases:
- "generalized beta of the second kind"
- "GB2"
- "transformed beta"
- "generalized F"
key_references:
- 1
references:
  - "McDonald, J. B. (1984). Some Generalized Functions for the Size Distribution of Income. Econometrica, 52(3). doi:10.2307/1913469."

group: beta and generalised beta
construction:
- base
- generalisation
relations:
  special_case_of:
  - family: fpareto
    at:
      shape1: shape1
      shape2: shape2
      shape3: shape3
      scale: scale
      min: 0
  transform_of:
  - family: betapr
    at:
      shape1: shape3
      shape2: shape1
      scale: scale**shape2
    transform: power
    power: shape2
fit:
  method: multistart
  certified: partial
  note: 'One free beta shape with free power and held scale uses a global profile certificate in either orientation. Held beta shapes use a strict-concavity coefficient enclosure. Held unit shapes and held-power conditional shape/scale fits preserve the delegate certificate or its successful uncertified search. Five larger mixed subsets retain numerical searches; whole-family certification remains partial.'
areas:
- actuarial
- economics and income
existence:
  uniqueness: unknown
  statement: >-
    With all four coefficients free, constant positive samples have unbounded
    likelihood. For nonconstant samples, a supremum may occur on a limiting
    model rather than at finite coefficients. No general existence or
    uniqueness criterion is established. Holding coefficients can remove
    particular escapes. For nonconstant data, holding both beta shapes gives
    a unique finite maximum in power and scale. Holding power and scale
    instead gives a unique finite maximum in the beta shapes. With power,
    scale and either beta shape held, the remaining shape has a unique
    finite maximum even for constant data.
    With power held and both beta shapes and scale free, a sufficiently
    narrow and skewed powered log sample has no finite maximum.
    Positive skew selects the inverse transformed-gamma limit, and
    negative skew selects the transformed-gamma limit.
    A locally checked proposal from the general GB2 search is uncertified
    unless the conditional beta enclosure applies.
  reason: >-
    On the log-observation scale, put $c=-a\log b$. At fixed $p,q$ the
    objective is $n\log a+p\sum_i(a\log x_i+c)
    -(p+q)\sum_i\log(1+\exp(a\log x_i+c))$ plus a constant.
    Its Hessian is negative definite. For nonconstant data it tends to
    negative infinity as power tends to zero or infinity after profiling
    location, so the maximum is attained. With power and scale held, the
    logistic transform of log observations reduces the shape problem to
    beta fitting. These arguments do not establish uniqueness of the outer
    beta-shape profile. The limiting paths below are proved, but their
    numerical likelihood comparisons do not exhaust all possible maxima.
  equivariance:
    group: power-scale
    map: {shape2: "shape2/B", scale: "A*scale**B"}
    evidence: >-
      The density depends on $x$ only through
      $(x/\mathrm{scale})^{\mathrm{shape2}}$ and the factor $1/x$.
      dev/validation/equivariance.py checks the density identity at 24 seeded
      points on the dossier density (40 digits, largest relative difference
      below $10^{-39}$) and dpqr.hpp (binary64); SymPy did not simplify it
      within its guard.
---

The transformed beta distribution models positive observations with two power tails.

## Details

The final joint correction propagates log beta-shape and standardized power/location
errors into the public scale. Near a gamma face, centering the log location by
log(q) removes the leading gamma-limit score before differentiation. When both
beta shapes are large, centering the logit kernel at their mean removes the
normalizer/entropy cancellation before taking derivatives. With power
and scale held, a beta mean/precision solve preserves shape information in
concentrated samples. These accuracy refinements leave the separate held-subset
certificate routes intact. See the
[accuracy validation](../../../../../dev/research/evaluations/2026-11-10-acc-allfree-report.md).

The [family analysis](../../../../../dev/research/evaluations/2026-10-28-gb2.md) describes the limiting paths and the scope of the boundary comparisons.

In the GB2 convention $(a,b,p,q)$, $a$ is the power, $b$ is the scale, and $p,q$ control the lower and upper power tails. Their exponents are $ap$ near zero and $aq$ at infinity.
Each coefficient may be held at a positive finite value. The numerical search
compares proper limiting models and stops when a face wins; a search that
cannot resolve an interior maximum reports an error.

Outside the certificates below, the fit standardizes log observations and profiles the power and location
for each pair of beta shapes. The inner objective is strictly concave; the
outer search uses a grid and member-family starts, refines distinct basins
with Newton or BFGS, and expands the search box when needed. This reduces
the outer problem to at most two dimensions and improves conditioning.
Profile scores nominate candidates; the returned numerical interior fit
also passes the joint coefficient-error check or the beta reduction above. The multibasin search is numerical: neither global optimality
nor exhaustion of all possible limit faces is proved. An unresolved search
reports failure. Available transformed-gamma, inverse transformed-gamma,
lognormal, Pareto, power and double-Pareto faces are compared, as applicable
to the held subset.

## R notes

A detected limiting model stops with advice to fit that model. A small score
checks stationarity of a returned fit; it does not certify global optimality.

## Correct rounding research

The [binary64 pilot](../../../../../dev/validation/rounding/native/betatransfer64.md)
uses Lean to verify both beta shapes or either single free shape with the transform fixed.
It runs separately from the installed fitter.

## Decision history

For samples larger than 1000, the 2026-10-31 fit-speed revision forms the Burr,
inverse-Burr and beta-prime member seeds from 1000 deterministically selected
observations, one distinct index from each of 1000 contiguous index blocks.
This changes only candidate starts;
samples of size at most 1000 use the original member fits. Transformed-gamma and
reciprocal transformed-gamma boundary fits, all profile likelihoods, basin
refinement, boundary comparisons and score/failure gates still use the complete
sample. This is a numerical search change, not an exact-equivalence theorem for
arbitrary samples. A repeated-golden large-sample comparison and a regression
exercise the new branch; the prescribed small-sample comparison does not
exercise subsampling. See the [paired evidence and rejected
trials](../../../../../dev/research/evaluations/2026-10-31-fit-speed-report.md).

2026-10-30 (TASK-125): the shared beta log-coordinate bridge uses the continued fraction when the backend input is subnormal or its result is below 1e-290, avoiding relative precision loss before taking logs. The existing independent truth rows measure the selected cases; this is not a uniform error bound. The logit quantile search returns NaN if it cannot bracket or reach adjacent floating-point endpoints.

The quantile applies the [beta quantile refinement](../beta/README.md#quantile-refinement), then takes the root 1/shape2 of the two-word odds. A power within the normal range is formed directly; logs are used only outside it. The CDF forms (x/scale)^shape2 in two words. When 1/shape2 is large, the root still multiplies the relative error of the odds by 1/shape2.

On 2026-10-29 commit `470175d` introduced the profiled search and explicit
face comparisons. The implementation report
`dev/research/evaluations/2026-10-29-gb2-implementation-report.md` records the
derivation, independent numerical comparisons, and the failed guarantee
of global certification. On 2026-10-30 commit `fbe1d44` reduced repeated
work in profile evaluation; the report `dev/research/evaluations/2026-10-29-perf-report.md`
records the performance investigation. The search costs repeated passes
over the data per profile evaluation; the implementation report includes
measured workloads and the slower BFGS-only comparison.

Face comparisons retain the family tolerance but stop with the existing numerical-failure status when `core/face_compare.hpp` cannot resolve the decision after its floating-point rounding allowance. This allowance concerns computed likelihood comparisons, not optimizer convergence or global optimality; see the [comparison analysis](../../../../../dev/research/evaluations/2026-11-02-face-compare-report.md).


The held-scale two-shape reduction now inherits the
[Burr scalar concavity certificate](../burr/README.md#held-scale-certificate-task-1164),
including strict endpoint score comparisons, coefficient accuracy checks,
practical floating-point margins and explicit unresolved comparisons, budget exhaustion and numerical failures.
The unit-beta-shape reductions and the held-power certificate below do not cover every mixed subset, so the family-wide certification tag stays partial.

Profile and envelope backtracking stop if both proposed coordinates round to
the current coordinates. Such stagnation does not establish convergence:
the existing inner and outer score gates still decide whether that point
can be used. This prevents repeated evaluation of an identical point when
an increased work limit cannot produce a representable step.

An outward search-box edge also completes a proposal, using the same
outward-score condition as the existing completion flag. The final edge
guard still excludes it from an attained fit. This avoids spending an
increased iteration allowance repeatedly pursuing an already detected
search-domain escape.

Shape-box expansion uses the caller’s solver limit. Expansion stops early when a resolved face dominates an explored outward proposal, or when another box would exceed representable positive shapes; the final edge gate still rejects an unresolved edge as a finite fit.

## Held power and one held beta shape

Here the public order is `(q,a,p,b) = (shape1,shape2,shape3,scale)`.
For held power $a>0$, choose a fixed log center $m$ and set
$y_i=\exp\{a(\log x_i-m)\}$ and $s=\exp\{a(\log b-m)\}$.
Then $y$ has beta-prime parameters $(p,q,s)$ and

\[
 \ell_{GB2}(p,q,b)=\ell_{BP}(p,q,s)
 +\sum_i[\log a+(a-1)\log x_i-am].
\]

The code takes $e^m$ to be a representable anchor and forms $y_i$ from
$a\log(x_i/e^m)$. The parent reads $y$ as exact. Its allowance covers a
relative input error of 128 units of roundoff. A larger error leaves the
result uncertified (#177).

The Jacobian does not depend on the free shape or scale, and $b\mapsto s$
is a bijection. Thus the [beta-prime conditional certificate](../betapr/README.md)
settles free subsets $\{p,b\}$ and $\{q,b\}$ for every held power,
subject to representable transformations and coefficient accuracy checks.
A gamma face $(k,\theta)$ maps to transformed gamma $(k,a,
\exp(m)\theta^{1/a})$; the inverse-gamma face has the identical scale
map into inverse transformed gamma. The held power and held beta shape
must remain held when fitting the proposed limit.

The parent encloses every surviving shape/scale segment, proves negative
profile curvature on the final root enclosure, and bounds both exteriors.
Its emitted left endpoints and relative segment widths below $10^{-10}$
give a conservative log-scale enclosure here. The transported enclosure must
have relative width at most $10^{-6}$ in $b$; otherwise this route stops
numerically. This extra check is essential for small $a$. The parent shape
criterion is also $10^{-6}$; these are golden-accuracy certificates, not a
claim of arbitrary user-specified coefficient precision.

Certification is in exact arithmetic conditional on the computed comparisons.
The parent uses its stated practical floating-point margins; transport adds
$128\epsilon[1+\sum|J_i|+n(1+|am|)]$ to likelihood bounds and rejects
unrepresentable scales or scale reconstruction error estimates above
$10^{-7}$. Distinct observations that collapse under the transformation stop
numerically. These margins are not outward-rounded interval arithmetic or a
uniform perturbation theorem for arbitrarily ill-conditioned samples.
The parent's evaluation ledger remains $128\min(\mathrm{iterlim},100000)$;
transformation and witness transport add no search loop.

Conditional uniqueness fails: the two separated beta-prime maxima in the
[conditional nonuniqueness example](../../../../../dev/research/evaluations/2026-11-07-betapr-prof-report.md#nonuniqueness)
transport through $x_i=y_i^{1/a}$ for any held positive power. The continuity
bracket proving an exact global tie also transports, with a common Jacobian
added to every competing likelihood. A rounded crossing retains a numerical comparison of the transported
witnesses; it does not prove that those observations have an exact tie.

The remaining free subsets $\{p,q,a\}$, $\{p,q,b\}$, $\{p,a,b\}$,
$\{q,a,b\}$ and $\{p,q,a,b\}$ are open outside existing unit-shape
reductions. The held-scale $\{p,a\}$ and $\{q,a\}$ certificates are described below. In particular, the
three-free-parameter beta-prime fit cannot certify $\{p,q,b\}$.
The held-power reduction supplies neither uniform outer-shape bounds when
power varies nor effective neighborhoods of intersecting gamma, lognormal
and power-tail corners. Those subsets keep their numerical
searches; their small scores do not establish global maxima.

Holding scale outside the sample does not pin every limiting endpoint.
A simultaneous power/shape escape attains the freely fitted Pareto face
when scale is below the minimum, or the power face when it is above the
maximum. The [escape argument](../../../../../dev/research/evaluations/2026-11-14-core5b-c-data/mathematics.md)
justifies comparing these faces before accepting a numerical limit selection; the
remaining numerical face comparison is uncertified.

## Held beta shapes: power/scale certificate

For held positive $p,q$, write $z_i=(\log x_i-m)/s$, $A=as>0$ and
$c=a(\log b-m)$. Apart from the data Jacobian, the log likelihood is
$n\log A-n\log B(p,q)-\sum_i[p\,\operatorname{softplus}(-t_i)+q\,\operatorname{softplus}(t_i)]$,
where $t_i=Az_i-c$. Its negative Hessian is
$\operatorname{diag}(n/A^2,0)+(p+q)\sum_i w(t_i)(z_i,-1)(z_i,-1)^T$,
with $w(t)=e^{-|t|}/(1+e^{-|t|})^2$. It is positive definite.
Holding scale restricts this function to $c=A(\log b-m)/s$; holding
power restricts it to a vertical line. Thus any enclosed stationary point
is the unique global maximizer on its supported affine domain.

`concave_certificate.hpp` bounds each weight on a Euclidean ball of radius
$r$ around the Newton candidate using
$|t_i|+r(|z_i|+1)$ (the held-scale line instead uses $z_i+(m-\log b)/s$).
The resulting positive matrix bounds negative curvature throughout that ball;
its determinant divided by its trace bounds its least eigenvalue $M$.
If the score norm, including its arithmetic margin, is less than $Mr/2$,
the likelihood decreases in every outward direction on the ball boundary.
It therefore has an interior stationary point there; strict concavity proves
globality without any exterior search or assumption about other profiles.
The radius bounds relative power error and log-scale error under
$a=A/s$, $\log b=m+sc/A$ by $\min(\mathrm{tol},10^{-9})/2$.
With $A$ held, only $c$ varies and its log-scale sensitivity is exactly
$s/A=1/a$. The radius and score margin use that one free coordinate.
The likelihood upper bound follows from the supporting tangent at the center
and the enclosed maximum.

For a relative spread below $10^{-6}$ or a common extreme data
scale, the certificate uses relative logs $\log(x_i/x_1)$. Their
input-error allowance excludes the absolute log level. The fitter
re-evaluates the likelihood at the rounded coefficients, since rounding
the scale can measurably lower the likelihood for concentrated samples.

This is an exact-arithmetic certificate conditional on the computed
comparisons. Practical margins are $8\epsilon$ times an absolute score
scale, a $128\epsilon(1+n)$ curvature discount, a $128\epsilon$
likelihood allowance, and a separate coefficient-transport allowance. These are not directed
rounding bounds. Free-scale floating-point spacing must also be below one quarter of the target relative accuracy. Ill-conditioned arithmetic or stagnation stops numerically;
exhausting the solver allowance stops numerically with its finite witness.
Newton and line search each use at most $\min(\mathrm{iterlim},100000)$
iterations. Distinct observations collapsed by logarithms stop numerically instead of acquiring a constant-data classification. For constant data with exactly one free power/scale coefficient, the same certificate uses unit log scale. Jointly free power/scale retains its analytic unbounded stop. Exact unit-shape delegates precede this certificate.

## Subunit held shape: endpoint domination

If $0<q<1$ is held, $a,p$ are free, scale $b$ is held and every
observation lies at or below $b$, with at least one strictly below it, the global supremum is the power
law on $(0,b)$ with exponent $r=-n/\sum_i\log(x_i/b)$. Indeed
$B(p,q)>\int_0^1 t^{p-1}\,dt=1/p$, so for $r=ap$ the ratio of
each GB2 density to the power density is
$\{pB(p,q)\}^{-1}\{1+(x/b)^a\}^{-(p+q)}<1$.
For a tied observation the density ratio is bounded by $2^{-q}$. Taking
$a\to\infty$, $p=r/a$ attains these bounds in the limit. Maximizing the power likelihood over $r$ therefore proves
the face selection, without a finite search or uniqueness assumption about
the mixed profile. If $Z$ observations equal $b$, the reported supremum is
the power log likelihood minus $Zq\log2$, using the same pointwise endpoint
convention as [Burr](../burr/README.md). A refitted power density has the
unpenalized endpoint value. The endpoint remains held. Samples crossing $b$
are excluded.
Reciprocation gives the Pareto face with held endpoint $b$ when $0<p<1$
is held and $a,q$ are free and every observation is at least $b$, with one
strictly above it; its tie penalty is $Zp\log2$.

The face certificate uses compensated sums and checks that the relative
rate uncertainty from $128\epsilon\sum_i(1+|\log x_i|+|\log b|)$ is below
$\min(\mathrm{tol},10^{-9})$. Unresolved log differences stop numerically.
Power witnesses follow public order `(alpha = b, beta = r)`; Pareto
witnesses follow `(a = r, b = b)`. These pointwise bounds cover the one-sided data regimes; the global profile certificate below handles the other samples.

For constant observations below held scale and held $q>1$, with $p,a$
free, a finite maximum exists. Put $u=a|\log(x/b)|$. The inner $p$
maximum is unique. Its power profile tends to minus infinity as $u$ tends
to zero and approaches the power supremum from above as $u$ tends to
infinity: its first correction is $n\{\gamma+\psi(q)\}/u>0$,
where $\gamma$ is Euler’s constant and $\psi$ is the digamma function.
The beta expansion at $p=0$ and the inner score give $p=1/u+O(u^{-2})$.
Continuity and these exterior limits force a finite global maximum. Its coefficients are enclosed by the global profile certificate below,
instead of classifying these constant data as unbounded. Reciprocation
gives the corresponding result above held scale when $p>1$ is held.

The curvature ball includes log-coordinate uncertainty: each normalized
observation has allowance $8\epsilon(1+|m|+s|z_i|+|\log b|)/s$.
Multiplication by $A$ and a $16\epsilon$ arithmetic allowance give an
argument error $\delta t_i$. The score margin uses the logistic bound
$|\delta u_i|\le\min(1,\delta t_i/4)$; likelihood bounds add
$(p+q)\sum_i\delta t_i$ and the log-Jacobian error. Weight bounds include
these argument errors, and the least-curvature bound subtracts the
spectral perturbation from uncertainty in $(z_i,-1)$. Thus a large power
cannot turn unresolved input logarithms into a coefficient certificate.

## Held-scale mixed-power global certificate

`shape_power_certificate.hpp` covers free $(p,a)$ with $q,b$ held; swapping
the beta shapes and reversing log ratios covers free $(q,a)$ with $p,b$ held.
Put $w_i=\log(x_i/b)$ and $S_\pm(a)=\sum_i\operatorname{softplus}(\pm aw_i)$.
For each $a>0$, the strictly decreasing score
$n\{\psi(p+q)-\psi(p)\}-S_-(a)$ has exactly one positive root.
It is enclosed by signed scores, using
$p\{\psi_1(p)-\psi_1(p+q)\}\ge q/(p+q)$ and the first trigamma-series
term as lower derivative bounds in log shape. Inner enclosures remain
bounds when their refinement allowance ends; no unchecked inner estimate
is accepted.

Write $H(p)=\log\{pB(p,q)\}$. For $q\le1$, $H(p)\ge0$. For $q>1$,
$H$ is convex with $H(0)=0$, $H'(0)=-C$, where
$C=\psi(q)-\psi(1)>0$; consequently $H(p)\ge-Cp$. Let
$L=\sum_{w_i<0}|w_i|$, $R=\sum_{w_i>0}w_i$, and let $Z$ count endpoint ties.
On a one-sided lower sample ($R=0<L$), $nC-Z\log2\le0$ proves endpoint
domination even for a held shape above one. A signed practical margin is
required to select that face. If this coefficient is positive, the profile
approaches the penalized power supremum from above, so a finite point can
beat it. With $r=ap$, the uniform upper bound
$n\log r-r\{L-(nC-Z\log2)/a\}-\sum\log x_i-Zq\log2$
then closes the large-power exterior once a feasible lower witness beats
the face.

For crossing samples ($L,R>0$), the same inequality gives, for
$a\ge2n\max(C,0)/L$, the upper bound
$n\log(2n/L)-n-qaR-\sum\log x_i$, which tends to minus infinity.
For an upper one-sided sample,
$B(p,q)\ge\Gamma(q)/(p+q)^q$ follows by integrating
$\psi(t)<\log t$. Maximizing over $p+q$ and bounding
$\log(1+e^{-aw_{\min}})\ge e^{-aw_{\min}}/2$ gives
$n\log a-qaD+K$, where $D=\sum_i(w_i-w_{\min})>0$ for nonconstant data
and $K=nq\{\log(2nq)-1\}-n\log\Gamma(q)-\sum\log x_i$.
Constant upper-side data instead have unbounded likelihood: choose
$p=q e^{aw}$ and let $a$ grow. The endpoint case also concentrates.

At small power, $S_-(a)/n\ge\log2/2$ whenever
$a\sum|w_i|\le n\log2/2$. Maximizing the strictly concave shape
function $-\log B(p,q)-p\log2/2$ gives a finite constant $M$, hence the
upper bound $n\log a+nM-\sum\log x_i$. These exterior bounds produce
a compact power interval whose complement is strictly below a feasible
witness; they do not use profile unimodality.

Inside it, convexity bounds $S_-$ on each power segment and encloses every
inner shape root. Both diagonal entries of the joint $(a,p)$ Hessian are
negative. Its cross entry $\sum_i w_i/(1+e^{aw_i})$ decreases with $a$;
its endpoint bounds therefore give a supporting-plane likelihood upper
bound with remainder $K_{\rm cross}|\Delta a\Delta p|$. The power score
decreases in $a$ at fixed $p$ and is affine in $p$, so signed corner bounds
exclude root-free segments. Likelihood bounds discard dominated stationary
regions. Every remaining global maximum lies in the retained coefficient
envelope; success requires relative spans below $\min(\mathrm{tol},10^{-9})/8$
in both free coefficients. Separated maxima with overlapping bounds are reported as unresolved comparisons;
precision/range failures and exhausted work stop without an estimate.

This is an exact-arithmetic certificate conditional on the computed
comparisons. Practical allowances include $8\epsilon$ log-input errors,
$16\epsilon$ transform/reduction errors, $128\epsilon$ special-function,
normalizer and enclosure-transport margins, and subnormal floors. Input
uncertainty enters the likelihood and both score bounds. It is not
outward-rounded arithmetic. Every profile point/segment consumes the
shared $128\min(\mathrm{iterlim},100000)$ ledger; each scalar bracketing
or refinement pass uses at most $\min(\mathrm{iterlim},100000)$ steps.
Large intermediate shapes outside the working range stop numerically.
The five larger mixed subsets still require their own global certificates.

A cell contracts by interval Newton only when an upper bound on the
profile Schur complement $L_{aa}-L_{ap}^2/L_{pp}$ is strictly negative
throughout the cell. Logistic weight bounds enclose $L_{aa}$; the trigamma
series bounds $-L_{pp}$; the decreasing cross score bounds $L_{ap}$.
A lower derivative bound is supplied by $L_{aa}$ itself. Midpoint score
intervals then contract every possible stationary point in that cell;
likelihood and inner-shape bounds are recomputed on the contracted interval.
Cells without a verified sign retain the general global subdivision.

Held-power beta-prime transport applies coefficient enclosures only to certified parents. A rounded crossing between separated stationary profiles does not prove exact equality. Successful uncertified beta-prime and unit-first-beta-shape Burr results retain their flag; nonfinite transformed estimates or likelihoods still fail.

### Probability coordinates at large power

A nonunit scale makes subtraction of log(x) and log(scale) lose the displacement amplified by the power. The positive log-ratio helper retains the exact near-scale subtraction. For equal beta shapes, central inversion uses the original probability offset and the bounded local inverse of the symmetric log-odds density.

The concentrating symmetric tail uses t=shape2*log(x/scale), with a=shape1=shape3. Rounding its two beta coordinates can erase a resolved displacement. This probability bridge returns NaN for sqrt(a)*E > 2.5e-11 and 0 < |t| < 2E/1e-10, where E is eight binary64 machine epsilons. At t=0 the exact symmetric half-probability remains available; the stated margin is practical floating-point evidence.

For shape1 = 2, the beta-coordinate CDF is u^shape3 (1 + shape3(1-u)). Its negative logarithm is the sum of two positive logarithmic deviances. Retaining that hazard in log coordinates avoids both a cancelled complement and a backend beta normalizer whose relative error grows at tiny shapes in double-width builds. The one-shape coordinate uses its exact power CDF.

### Unequal concentrating beta shapes

The density normalizer is centered at the beta mean and combined with two nonnegative Bernoulli deviances. In the unit-power submodel, a compensated product expansion retains shape2 times the physical excess minus shape1 times scale before either ratio rounds; a rounded beta coordinate can lose the entire standardized displacement. For other powers, the log-odds kernel returns NaN near concentration when its practical coordinate-error margin exceeds 1e-12 times the log-density scale. This named precision region requires more accurate transcendental coordinates to close.

If the ordinary log-odds margin fails, two-word logarithms recompute the centered coordinate before rounding. The beta mean is subtracted in the same arithmetic. NaN remains confined to cases where this practical two-word margin also fails; the ordinary margin selects the recomputation rather than a refusal.

In the fixed-power beta-prime delegate, the public scale is the parent scale
raised to the reciprocal power. The local scale correction therefore
divides the parent log-scale correction by the held power. This native
coefficient bound and the final exponential map are checked separately from
the parent shape equations.

The powered observations are rounded before the beta-prime delegate sees
them. A final score and information check uses the original log observations;
when its correction is appreciable, it refines that transformed point before
returning it. The check uses the same rare-shape rate coordinate as the parent
so the transformation check does not restore the cancelled gamma terms.

The double-Pareto seam sends both beta shapes toward zero while power grows.
The conditional power/scale Hessian becomes nearly singular there; small
rounding differences after a change of units can greatly lengthen a grid
refinement without changing the limiting likelihood. A partially explored
refinement supplies no additional certificate of a finite maximum. The
all-free search therefore shares an evaluation allowance across its nested
power/scale solves, retaining finite witnesses when it cannot finish.


## Concentrated data with held power and scale

The two free shapes maximize the beta likelihood for logits
$t_i=a\log(x_i/b)$. For concentrated logits, the ordinary probability
transform loses relative accuracy in their dispersion. The fitter stores
the logit differences from the first observation. At the mean logit,
the dispersion term is a sum of Bernoulli KL divergences evaluated as
second-order remainders. Moving the shape ratio away from that logit
adds a single Bernoulli KL term. Brackets in the centered shape log odds
and log concentration enclose the two shape scores. The centered
representation also evaluates the likelihood at the rounded public
shapes when their odds differ from the ideal odds. The reduction requires
the likelihood at the rounded shapes to meet the likelihood accuracy target.

The [binary64 verification experiment](../../../../../dev/validation/rounding/beta_transfers.md)
checks the beta shapes when the observation transformation is fixed.

### Held-shape rounding pilot

With shape1 and shape3 held, the
[asymmetric logistic pilot](../../../../../dev/research/evaluations/2026-12-21-rounding-frontier/asymmetric.md)
proposes both shape2 and scale in C++ for nonconstant data strictly above
the threshold. For equal transformed shapes, the checker can pair log
excesses to certify symmetric two-level samples. For unequal shapes the
producer can bisect both vertical faces and tighten the existing exponential
boxes independently on each half. The [held-shape stress test](../../../../../dev/validation/rounding/certificates/stress_shapes.md)
also exercises subdivision of the location interval at fixed precision.
For two distinct positive excesses in either order, a scalar score
bracket can certify the same two coefficients. With repeated levels the
checker counts the observations at each level and weights the two score
responses by twice their empirical frequencies. For general samples
the profile checker brackets log scale separately at each endpoint of
the proposed power interval. Opposite spread signs at the two location
roots bracket the fitted power. The
[extreme shape sweep](../../../../../dev/validation/rounding/certificates/stress_extreme.md)
covers all 252 requests across five families. Subtracting an observed
log excess preserves exact zeros at repeated pivots. The checker
bounds saturated responses by monotonicity. For very large equal
shapes it computes rational exponential bounds on the rectangle faces.
The [randomized sweep](../../../../../dev/validation/rounding/certificates/stress_random.md)
separates numerical disagreements, deferrals and Lean rejections.
For exact quantile splits the producer tries the gap before the ordinary
tail solve and weights nearby observations at each endpoint power.
The [follow-up](../../../../../dev/validation/rounding/certificates/stress_frontier.md)
tests three distinct levels with one observation repeated 62 times.
It also varies both held shapes together. For an even sample and
equal shapes, a rational bound on the ratios of tail corrections
can establish the location signs inside the median gap. The same
comparison works at exact unequal quantile splits and counts repeated
endpoints. For unequal counts the producer adjusts the proposed
midpoint by the log count ratio divided by twice the power.
For large unequal shapes the validation checker shifts the location
to center the response and restores the public log scale before
testing a finite rounding cell or a scale limit.
Comparing log scale with
binary64 limits can also certify scale overflow or rounding to +0
alongside the rounded power. For nonconstant samples a sufficiently
small held shape or narrow relative excess range can prove power
overflow at the unique maximum without a scale claim. The checker
also bounds reciprocal power by a weighted sum around a sample pivot.
This can prove overflow when the full log range is too wide. The signed
gap test now covers the log count correction at a 3-to-1 split.
A finer grid covers
adjacent observations even at extreme exponents. The checker can reduce
the input logs and restore the scale enclosure by an exact power of two
before testing the rounding cell. Use the words
only after Lean accepts their U1 certificate. With finite data and
valid holds, a nonpositive excess gives a verified `invalid` outcome
under the strict fitting contract. Constant positive excesses give
a verified `unbounded` outcome.
The installed fitter keeps its existing accuracy contract.
