---
id: burr
inference_numeric:
  - regime: primary interior
    available: true
    condition: "finite shape1 > 0, shape2 > 0 and scale > 0; any regular subset free"
    classification: "dev/research/evaluations/2026-10-31-inference-1-report.md#family-by-family-classification"
regularity: []
name: Burr
support: {type: real, lower: 0, upper: inf, closed: [false, false]}
params:
- name: shape1
  symbol: 'k'
  role: shape
  domain: (0, inf)
  simulate: 1.0
  kind: regular
- name: shape2
  symbol: 'c'
  role: shape
  domain: (0, inf)
  simulate: 1
  kind: regular
- name: scale
  symbol: 's'
  role: scale
  domain: (0, inf)
  simulate: 1.0
  kind: regular
r:
  density: dburr
  sampler: rburr
  control:
    shape2: Known positive finite coefficient; NULL estimates it.
    shape1: Known positive finite coefficient; NULL estimates it.
    tol: Requested relative accuracy of every free coefficient.
    iterlim: "Work limit per solve: 1 * min(iterlim, 100000) solver iterations; per certificate: 128 * min(iterlim, 100000) certificate evaluations."
log_density: log(shape1) + log(shape2) - log(x) - shape2*log(scale/x) - (shape1+1)*log(1+(x/scale)**shape2)
limits:
  - name: unbounded likelihood
    firmness: proved
    when: The free power $c$ tends to infinity while the free scale follows a concentrating path at the common observation. With scale held, concentration is also possible at a common observation below $s$ by letting $k$ grow, or at $s$ itself.
    detect: All observations are equal and $c$ and $s$ are free. With $s$ held, $c$ is free and either every observation equals $s$, or both shapes are free and the common observation is below $s$.
    status: Unbounded
    message: unbounded
    detect_firmness: proved
    proof: ["UnivariateML.BurrHeld.first_constant_unbounded", "UnivariateML.BurrHeld.scale_constant_unbounded", "dev/research/evaluations/2026-11-02-burr-collapse-report.md#mathematical-scope"]
    detect_proof: ["univariateML-cpp/include/cppunivariate/distributions/burr/README.md#details"]
  - model: weibull
    firmness: proved
    fixed: [shape2]
    when: With $c$ held, $k$ tends to infinity and $s k^{-1/c}$ stays at a positive Weibull scale.
    detect: With $c$ held, a strict transformed-profile bound selects the exponential limit; a likelihood-margin preference alone retains an uncertified finite search.
    status: WeibullBoundary
    detect_firmness: proved
    proof: ["dev/research/evaluations/2026-11-25-burr-math-report.md#single-holds"]
    detect_proof: ["dev/research/evaluations/2026-11-25-burr-math-report.md#single-holds"]
  - model: 'weibull'
    firmness: proved
    when: The shape $k$ tends to infinity while $s k^{-1/c}$ tends to a positive Weibull scale.
    detect: All-free search strictly excludes every finite profile interval using dual/chord bounds, small-k exclusion and a signed seam bound relative to the exact Weibull optimum. Computed enclosures use the stated practical arithmetic margin.
    status: 'WeibullBoundary'
    detect_firmness: proved
    proof: ["dev/research/evaluations/2026-11-25-burr-math-report.md#all-free-burr-xii"]
    detect_proof: ["dev/research/evaluations/2026-11-25-burr-math-report.md#face-comparisons-and-equality"]
  - model: 'pareto'
    firmness: proved
    when: The power $c$ tends to infinity while $kc$ tends to a positive Pareto shape and $s$ stays at its endpoint.
    detect: All-free search strictly excludes every finite profile interval using dual/chord bounds, small-k exclusion and a signed or unsigned Weibull tail bound. Computed enclosures use the stated practical arithmetic margin.
    status: 'ParetoBoundary'
    detect_firmness: proved
    proof: ["dev/research/evaluations/2026-11-25-burr-math-report.md#all-free-burr-xii"]
    detect_proof: ["dev/research/evaluations/2026-11-25-burr-math-report.md#face-comparisons-and-equality"]
  - model: 'pareto'
    firmness: proved
    fixed: [scale]
    when: The power $c$ tends to infinity while $kc$ tends to a positive Pareto shape and $s$ stays at its endpoint.
    detect: Only scale is held and all observations are at least $s$. The all-equal-to-$s$ case has unbounded likelihood instead.
    status: 'AllGeOne'
    detect_firmness: proved
    proof: ["UnivariateML.BurrHeld.scale_pareto_limit"]
    detect_proof: ["UnivariateML.BurrHeld.scale_pareto_supremum"]
references:
- Shao, Q. (2004). Notes on maximum likelihood estimation for the three-parameter Burr XII distribution. Computational
  Statistics & Data Analysis 45, 675-687. doi:10.1016/S0167-9473(02)00367-5.
- Johnson, N. L., Kotz, S. and Balakrishnan, N. (1994). Continuous Univariate Distributions, Volume 1, Chapter 20.
  Wiley, New York.
- 'Wolodzko, T. and Klinke, S. (2026). extraDistr: Additional Univariate and Multivariate Distributions. R package
  reference manual, version 1.10.0.5. https://cran.r-project.org/web/packages/extraDistr/extraDistr.pdf.'
holds: []
examples: |
  set.seed(1)
  x <- rml(200, mlburr())
  mlburr(x)

group: beta and generalised beta
construction:
- base
- generalisation
relations:
  special_case_of:
  - family: gb2
    at:
      shape1: shape1
      shape2: shape2
      shape3: 1
      scale: scale
  - family: pareto4
    at:
      shape1: shape1
      shape2: shape2
      scale: scale
      min: 0
  transform_of:
  - family: lomax
    at:
      lambda: 1/scale**shape2
      kappa: shape1
    transform: power
    power: shape2
fit:
  method: profile-search
  certified: partial
  note: 'Joint and held-scale fits attempt Burr root and global likelihood enclosures. Held power uses Lomax; other shape holds use monotone scores or closed forms. Unclosed joint, held-scale or Lomax comparisons retain a converged, unrefuted finite search with its per-fit flag.'
areas:
- actuarial
- economics and income
classification: specialist
classification_reason: Used to model insurance severity and size data needing a flexible polynomial upper tail.
summary: Burr provides a model for insurance severity and size data needing a flexible polynomial upper tail.
aliases:
- "Burr type XII"
- "Singh–Maddala"
- "beta-P"
key_references:
- 3
existence:
  uniqueness: unknown
  statement: >-
    With all coefficients free, constant positive data have unbounded likelihood.
    For nonconstant data, a finite MLE exists if and only if some finite point
    reaches the larger of the optimized Pareto and Weibull log likelihoods
    (equality is included). These are the only likelihood-retaining escape
    faces. At least half the sample at its minimum precludes a finite MLE.
    General joint uniqueness is not established; a successful certificate
    proves uniqueness for that sample. Numerical finite/face overlap leaves a
    successful finite search uncertified.
    With only scale $s$ held, a unique finite maximum exists for nonconstant data if some observation is
    below $s$. Constant data below $s$ have unbounded likelihood.
    If all observations are at least $s$, the supremum is on the
    Pareto path, except that all observations equal to $s$ give unbounded likelihood.
    Holding $k$ gives a unique finite fit for nonconstant data, but constant data
    remain unbounded when $c$ and $s$ are free. Holding $c$ reduces existence to
    the Lomax criterion on $x_i^{c}$, with a possible Weibull limit.
    Holding both shapes gives a unique scale estimate for any positive sample.
    Holding $k$ and $s$ gives a unique finite $c$ estimate unless all observations
    equal $s$. Holding $c$ and $s$ gives a unique finite $k$ estimate.
    Holding all coefficients leaves likelihood evaluation.
  reason: >-
    With $k$ held, the log-data likelihood is strictly concave in
    $c$ and $c\log s$, with coercive profiles for nonconstant samples.
    With $c$ held, a power transformation gives a Lomax likelihood.
    With $s$ held, profiling $k$ gives a one-dimensional likelihood whose
    endpoints yield the stated existence and Pareto conditions.
    The single-coordinate scores are strictly decreasing in suitable coordinates.
    The joint certificate separately combines compact exclusion, root isolation
    and the two face bounds; conditional arguments alone do not establish it.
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

The Burr type XII distribution is a heavy-tailed model for positive size and loss data.
The scale $s$ sets the measurement scale. The shapes $k$ and $c$ control the
lower and upper tails. The upper-tail exponent is $kc$,
and the lower-tail power is $c$.

## d/p/q/r

### Extreme d/p/q arithmetic

The inverse forms $\log(e^{h/k_1}-1)/k_2$, with $h=-\log S$, in two words before one exponential, so its rounding is not multiplied by the size of the logarithm. The shape1 = 1 inverse uses the log odds. Their centered calculation retains the difference between the exact log-probability input and log(1/2), which a subsequent division by a tiny shape amplifies.

## Details

With shape2 held, the [power path](../../../../../dev/research/evaluations/2026-12-16-pareto-peaks.md)
counts all maximizing fits. On $k$ distinct positive levels at most $k-1$
finite fits can win. This bound is sharp even with the limit tied.

All-free Burr XII can also have two strict finite global maxima on exact real observations. Both limiting likelihoods are strictly below them. [Proof](../../../../../dev/research/evaluations/2026-11-25-burr2-math-report.md#two-finite-global-maximizers-above-both-faces).

With a positive power held, an exact real sample constructed on the powered scale gives two distinct joint shape–scale maxima. Holding the first shape instead gives strict log-data concavity and a unique joint power–scale fit on nonconstant data. [Proof](../../../../../dev/research/evaluations/2026-11-25-burr-math-report.md#held-power-has-an-exact-global-tie).

The all-free certificate requires at least two positive finite observations;
constant samples have unbounded likelihood. Held subsets retain their
existing sample-size contracts. The
[family analysis](../../../../../dev/research/evaluations/2026-10-29-p0-genbeta.md)
describes the limiting paths and the scope of the boundary comparisons.
The all-free fit uses the certificate in
[the root-box derivation](../../../../../dev/research/evaluations/2026-11-04-burr-root-data/derivation.md)
and [the closure analysis](../../../../../dev/research/evaluations/2026-11-03-burr-closure-report.md).
Its implementation is [certificate.hpp](certificate.hpp). All likelihoods
inside the certificate are total sample log likelihoods with a common,
explicitly restored log-data normalization constant. The Hessian is a
likelihood Jacobian used for optimization, not Fisher information.

For fixed $k$, the likelihood is strictly concave in $(c,b)$, where
$b=-c\log s$. A bracketed intercept solve and a bracketed, decreasing
profile-power score supply proposals. Holding $k$ uses log ratios relative to
a sample median so the power score retains the spread of nearly equal observations. Safeguarded Newton steps remain inside
those brackets. A 41-point logarithmic reconnaissance proposes stationary
maxima, refined by analytic three-score Newton steps. Reconnaissance need
not find every root: a missed competing root prevents global exclusion.

A preconditioned fixed-point map encloses a unique three-score root in a
box narrow enough to bound relative errors in both shapes and the reconstructed
scale by `tol`. A larger product box contains the unique conditional nuisance
maximum throughout a $k$ interval. A congruence enclosure of the negative
Hessian proves negative profile curvature there; fixed-$k$ concavity alone
would not suffice. Root boxes translate original log observations by the proposed log scale,
propagating that exact affine change through the enclosures. Standardized
coordinates or a large log offset can make the rectangular curvature extension
unnecessarily loose.
Outside the winning neighborhood, an entropy dual with one weight defined
exactly through the sum constraint bounds each fixed-$k$ optimum. Convex
chord envelopes bound intervals. Every remaining interval must be strictly
below a feasible lower bound, or is subdivided; there is no likelihood tie
preference or local-score rescue.

If $m$ observations equal the sample minimum, the small-$k$ theorem excludes
$0<k\le m/(n-m)$ against Pareto. The unsigned Weibull tail bound is
$F(k)\le W+n^2(k+1)/[2(k+1-n)^2]$, for $k>n-1$.
When the enclosed seam slope $A=\sum v_i^2/2-n$ is strictly negative,
the signed seam theorem instead excludes all $k\ge1/h$ against the same
exact Weibull optimum $W$. Its power root is bracketed and propagated into
all fitted exponentials and seam constants. A slope enclosure containing
zero supplies no signed-tail decision. A finite improvement can still use
the unsigned bound. Without either route the global certificate remains unclosed.

Certification is **in exact arithmetic, conditional on the computed
comparisons, with a stated practical floating-point margin**. Each interval
operation is enlarged by $64\epsilon(1+\max(|l|,|u|))$;
an $n$-term sum uses $64\epsilon(n+1)(1+\sum_i\max(|l_i|,|u_i|))$,
where $\epsilon=2^{-52}$. The elementary libm assumption is absolute error
at most $8\epsilon\max(1,|f|)$ for exp, log, softplus, sigmoid and entropy.
Root containment and curvature require a further 0.1 norm margin. These
allowances are practical assumptions, not a universal libm theorem or
outward-rounded interval proof. The golden root has independent exact
rational evidence in the linked research work; that evidence does not make
every production run an exact rational proof.

The global budget is `128 * min(iterlim, 100000)` cached profiles;
tail searches, root refinements and bracket solves are also bounded.
Unclosed comparisons or inclusions try the existing finite log-coordinate
search and return it with `certified=false` when it converges and no feasible
certificate bound refutes it. The held-scale path retains its successful
two-shape proposal under the same rule; held power uses the Lomax Newton
candidate. Failed searches and inconsistent likelihood reconstruction still
stop. Constant positive data return `Unbounded`. The explicit final work
allowance of `burr_mle_certified` controls certification independently of
the search allowance.

With only scale held at $s$, if all observations are at least $s$ and
at least one exceeds $s$, the supremum is the endpoint-$s$ Pareto log-likelihood minus $Z\log 2$,
where $Z$ counts observations equal to $s$. This endpoint penalty must be
retained when comparing likelihoods. If every observation equals $s$, the
likelihood is unbounded. For nonconstant data, if any observation is below $s$, a finite maximum
exists and is unique by strict concavity of the profiled power likelihood. Constant data below $s$
instead have unbounded likelihood: $k$ can grow as $c$ tends to infinity,
concentrating the distribution at that common value even with scale held.

For constant observations $x_0<s$, put $z=(x_0/s)^c$ and
profile $k=1/\log(1+z)$. The density at $x_0$ is
$\{c/(e x_0)\}z/\{(1+z)\log(1+z)\}$, asymptotic to $c/(e x_0)$.
Thus holding scale alone does not remove constant-sample collapse below it.

Holding $c$ gives a Lomax likelihood on $x^{c}$, whose exponential
limit becomes Weibull with that power held. Its existence criterion is the
one in the [Lomax dossier](../lomax/README.md), applied to the transformed
observations, with an additional strict face check. Holding $k$ instead gives a strictly concave log-data likelihood
in inverse spread and standardized location for nonconstant samples.
With $k$ and $s$ held, a free $c$ is unbounded only when every observation
equals $s$. Holding $c$ and $s$ leaves an explicit estimate of $k$.

The held-power score gate nominates a Lomax point; it does not supply its
coefficient error bound. Near the exponential face, use $w=k(x/s)^c$ and
$D=\log k-c\log s$ to separate the finite rate from the diverging shape.
For a known power $c$, put $Y=(x/e)^c$, $e=\max x$, and
$G(r)=E[\log(1+rY)]$, $H(r)=E[rY/(1+rY)]$.
The profiled equation is $(H-G+GH)/r^2=0$, with $k=1/G$ and
$s=e r^{-1/c}$. Its moment expansion retains the small
$E[Y]^2-E[Y^2]/2$ term. A signed bracket and a positive derivative bound
control both coefficients; $d\log s=-d\log r/c$ determines the required
rate precision. A local derivative bound suffices when the path to the
exponential face is not monotone.

Rounded log observations can move this weak root by much more than the
coefficient tolerance. Compensated evaluation of the raw powers, as well as
the profile equation, is needed near the face. Reciprocal data use
$Y=(e/x)^c$, $e=\min x$, and $s=e r^{1/c}$; shifted excesses retain their
subtraction residual before the power is taken.

A large finite shape can be refuted locally without selecting a global face.
For scale-profiled likelihood $L(k,c)$, put
$v_i(c)=n x_i^c/\sum_j x_j^c$ and $A(c)=\sum_i v_i(c)^2/2-n$.
For $k\ge100n$, the conditional scale equation and the alternating logarithm
series give
$|k\,\partial L/\partial\log k+A(c)|\le64n^3/k$.
In a relative coefficient box centred at $c_0$, normalized weights change
by at most $\exp(E)$, where
$E=c_0\log(x_{\max}/x_{\min})\,\mathrm{tol}/(1-\mathrm{tol})$.
Consequently $\sum v_i(c_0)^2\exp(2E)/2-n$ bounds $A$ above throughout
that box. If this upper bound remains negative after the tail remainder and
practical floating-point margin, the box contains no stationary point.
This refutes that proposed estimate; it does not prove global Weibull domination.

When both shapes are free near the Weibull face, the local step uses
`(log(k), log(c), D)` with `D = log(k) - c log(s/unit)`. Its weak shape
score retains the factor `r = exp(D + c log(x/unit))/k` before summation.
Compensated raw logarithms and information prevent a small finite shape
departure from disappearing through cancellation with the free power.
The inverse orientation reverses the raw logarithms and native scale map.

A held first shape fixes the joint step's `u = log(k)`. With scale held,
`D = u`; its score and information combine the two rate directions before
solving. The native scale projection retains the latent, unrounded shape.

## R notes

Supply `scale = s` to estimate only the shapes. The fixed-scale path profiles `shape1` exactly and certifies the unique
`shape2` maximum using strict scalar concavity and signed endpoint bounds. A
detected Pareto limit on this path stops with a recommendation to fit `mlpareto`.
Refuted candidates and failed searches have distinct error messages
and return no coefficient vector. The returned iteration count on the
all-free path is the number of attempted cached conditional profiles.
Held-$c$ inherits the separate Lomax certificate, with the Jacobian
$n\log c+(c-1)\sum\log x_i-cn\max\log x_i$ for normalized powers.
Every likelihood bound and candidate receives this shift. Powers are formed
from $\log(x_i/\max x)$, so their relative error is a few units of roundoff
times $1+c|\log(x_i/\max x)|$, not $c|\log x_i|$. The Weibull face
certificate carries that error (#177). Underflow of a
positive power stops as a numerical failure. The held-scale two-shape profile has its own strict-concavity certificate below.

## Correct rounding research

The [binary64 pilot](../../../../../dev/validation/rounding/native/burrrate64.md)
checks the first shape with scale and second shape fixed using Lean.
It runs separately from the installed fitter.

## Decision history

univariateML 1.x estimated only the shapes, with scale fixed at 1.
The current default also estimates scale. The fixed-scale limit retains
endpoint $s$, including the likelihood penalty at observations equal to it.

On 2026-11-04 (TASK-138), the all-free BFGS comparison was replaced by root
boxes plus global exclusion. The previous $10^{-8}n$ face preference could
reject a better finite maximum and is deliberately absent here. The signed
seam bound avoids the large-$k$ cost of an unsigned bound near Weibull.
The earlier quadrature curvature diagnostic had incorrect signs on two
retained workloads and is not used. See the linked derivation and
[port validation](../../../../../dev/research/evaluations/2026-11-04-burr-port-report.md)
for the retained decisions, workload outcomes and timing evidence.

### Held-scale certificate (TASK-116.4)

Write $z_i=\log(x_i/s)$, $G(c)=\sum_i\log(1+e^{cz_i})$ and
$R(c)=\sum_i\log(1+e^{-cz_i})$. Profiling $k=n/G(c)$ gives

$$\ell_p(c)=n\log n-n-\sum_i\log x_i-n\log(G(c)/c)-R(c),\qquad c>0.$$

This profile is **strictly concave**. Here is an elementary proof rather than
an assumption of unimodality. For $u>0$, set $A(u)=\log(1+e^{-u})$ and
$p=(1+e^u)^{-1}$. The inequalities $p\le A\le e^{-u}$ imply
$1-p\le p/A\le1$ and

$$(\log A)''=(p/A)(1-p-p/A)\ge-p\ge-e^{-u}.$$

Consequently $(\log(A(u)/u))''\ge u^{-2}-e^{-u}>0$, since
$u^2e^{-u}\le4/e^2<1$. Thus $A(u)/u$ is strictly log-convex.
For positive arguments, $\log(1+e^u)/u=1+A(u)/u$ is also strictly
log-convex (sums of positive log-convex functions are log-convex, with
strictness here). For $z_i=0$, the summand is $\log2/c$.
It follows that $G(c)/c$ is strictly log-convex. As $R$ is convex,
$\ell_p''(c)<0$ for every finite $c>0$.

As $c\downarrow0$, $\ell_p\to-\infty$. For nonconstant data with a negative
$z_i$, it also tends to $-\infty$ as $c\to\infty$: if any $z_i\ge0$,
the negative observations supply the diverging negative linear term;
if every $z_i<0$, its linear coefficient is
$\sum_i z_i-n\max_i z_i<0$. There is therefore exactly one finite
maximizer. Constant samples at or below $s$ instead have unbounded
likelihood. If every observation is at least $s$ and some exceeds it,
put $S=\sum_i z_i>0$ and $Z=\#\{x_i=s\}$. The profile increases to
$n\log(n/S)-n-\sum_i\log x_i-Z\log2$, strictly below which every finite
fit lies. This is the endpoint-$s$ Pareto path; the $Z\log2$ deficit is
retained in stop likelihoods. Its endpoint must stay held. A Weibull face
requires changing scale, so cannot compete in this subset.

`scale_certificate.hpp` rescales logs by $U=\max_i|z_i|$ and solves in
$t=cU$. Doubling and bisection only propose a root. Acceptance requires
strictly positive and negative enclosed scores at two positive endpoints,
and their coefficient images for both $k$ and $c$ must have relative width
at most `tol`. Strict concavity identifies the enclosed root as the unique
global maximizer. The returned shapes come from the bisected midpoint and
the profiled shape evaluated there. Endpoint tangents give an upper bound
on the peak, and the midpoint gives a lower bound. If the certificate
cannot close within `iterlim`, a converged search can still supply an
uncertified estimate after an observed-information Newton check.

The certificate is in exact arithmetic conditional on the computed
comparisons. Practical bounds reuse the all-free certificate allowance:
$64\epsilon(1+\max|a|)$ on elementary operations and transcendental
values, and $64\epsilon(m+1)(1+\sum|a_i|)$ on sums of $m$ terms.
They are practical floating-point margins, not outward-rounded interval
arithmetic or a universal libm error theorem. Close ratios use `log1p`;
otherwise differences of logs avoid ratio overflow. Very ill-conditioned
or extreme data can leave the certificate unclosed; refuted or unrepresentable search results still stop.
The [validation report](../../../../../dev/research/evaluations/2026-11-06-burr-scale-report.md)
records independent comparisons, regression tolerances, and timings.

For the held-power face check, normalize the transformed observations to
mean one and write $M_2=E[Y^2]$, $A(q)=E[\log(1+qY)]$.
The inequalities $\log(1+t)\ge 2t/(2+t)$ and weighted Jensen give
$A(q)\ge q/(1+qM_2/2)$. Thus the profile improvement over the exponential
face satisfies $h(q)\le\log(1+t)-(2/M_2)t/(1+t)$, where $t=qM_2/2$.
When $M_2<2$, this bound decreases strictly from zero up to
$t=2/M_2-1$. The remaining compact interval uses the Lomax chord bounds;
the right tail uses $h\le L-\log(z-L)$, $L=-E[\log Y]$.
The check requires strict negative bounds with practical floating-point
allowances. Failure to close any part retains the finite Newton search
uncertified; it does not prove a face or nonexistence.

A reachable Weibull face remains a likelihood lower bound when the strict
comparison does not close. Its value can refute a finite search point by a
separated gap even without proving that the face wins globally; the
unclosed face is retained as a witness, not a selected limit payload.

For concentrated samples, the held-shape likelihood must retain the small
log ratio of each observation to the fitted scale: subtracting separately
rounded logarithms can alter the reported value appreciably when the power
is large. Final values use the public coefficients and close-ratio arithmetic.

The [conditional binary64 experiment](../../../../../dev/validation/rounding/conditional.md)
covers holding `shape2` and `scale` to fit `shape1`.

### Held-shape rounding pilot

With shape1 held, the
[asymmetric logistic pilot](../../../../../dev/research/evaluations/2026-12-21-rounding-frontier/asymmetric.md)
proposes both shape2 and scale in C++ for nonconstant data strictly above
the threshold. For equal transformed shapes, the checker can pair log
excesses to certify symmetric two-level samples. The [held-shape stress test](../../../../../dev/validation/rounding/certificates/stress_shapes.md)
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
The pivoted profile now propagates input log uncertainty when it
proposes bounds for the reduced exponentials.
The [follow-up](../../../../../dev/validation/rounding/certificates/stress_frontier.md)
tests three distinct levels with one observation repeated 62 times.
Comparing log scale with
binary64 limits can also certify scale overflow or rounding to +0
alongside the rounded power. For nonconstant samples a sufficiently
small held shape or narrow relative excess range can prove power
overflow at the unique maximum without a scale claim. The checker
also bounds reciprocal power by a weighted sum around a sample pivot.
This can prove overflow when the full log range is too wide.
A finer grid covers
adjacent observations even at extreme exponents. The checker can reduce
the input logs and restore the scale enclosure by an exact power of two
before testing the rounding cell. Use the words
only after Lean accepts their U1 certificate. With finite data and
valid holds, a nonpositive excess gives a verified `invalid` outcome
under the strict fitting contract. Constant positive excesses give
a verified `unbounded` outcome.
The installed fitter keeps its existing accuracy contract.
