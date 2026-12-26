---
id: beta
inference_numeric:
  - regime: interior
    available: true
    condition: "shape1 > 0 and shape2 > 0 finite; either or both free"
    classification: "dev/roadmap/2026-10-30-inference-and-dqm.md#standard-models"
  - regime: boundary or limit
    available: false
    condition: "a shape at zero or a nonfinite limit"
    reason: "beta boundary and limit models are outside the interior derivative regime"
    classification: "dev/roadmap/2026-10-30-inference-and-dqm.md#standard-models"
regularity: []
name: Beta
support: {type: real, lower: 0, upper: 1, closed: [false, false]}
params:
- name: shape1
  symbol: '\alpha'
  role: shape
  domain: (0, inf)
  simulate: 1
  kind: regular
- name: shape2
  symbol: '\beta'
  role: shape
  domain: (0, inf)
  simulate: 1
  kind: regular
r:
  density: core_dbeta
  sampler: stats::rbeta
  control:
    shape1: Optional held shape1; `NULL` estimates it.
    shape2: Optional held shape2; `NULL` estimates it.
    tol: "Requested relative accuracy of the free shapes (default 1e-10, floored at `1e-14`)."
    iterlim: "Work limit per solve: 1 * min(iterlim, 100000) solver iterations."
log_density: (shape1-1)*log(x) + (shape2-1)*log(1-x) - loggamma(shape1) - loggamma(shape2) + loggamma(shape1+shape2)
references:
  - "Johnson, N. L., Kotz, S. and Balakrishnan, N. (1995). Continuous Univariate Distributions, Volume 2, Chapter 25. Wiley, New York."
holds: []
limits:
- name: point-mass collapse
  firmness: proved
  when: Both shapes grow as $\alpha=tc$ and $\beta=t(1-c)$ with $t\to\infty$ and $0<c<1$
  detect: All observations equal the same value $c$ and both shapes are free
  status: Degenerate
  message: does not exist
  detect_firmness: proved
  proof: ["UnivariateML.Beta.constant_unbounded"]
  detect_proof: ["UnivariateML.Beta.constant_unbounded"]
examples: |
  set.seed(1)
  x <- rml(200, mlbeta())
  mlbeta(x)

summary: The beta distribution models continuous proportions on the unit interval.
classification: classical
classification_reason: A standard model for continuous proportions with two independently adjustable boundary shapes.
aliases:
- "beta of the first kind"
key_references:
- 1

group: beta and generalised beta
construction:
- base
relations:
  special_case_of:
  - family: genbeta
    at:
      shape1: shape1
      shape2: shape2
      shape3: 1
      scale: 1
  - family: nsbeta
    at:
      shape1: shape1
      shape2: shape2
      min: 0
      max: 1
fit:
  method: scalar-solve
  certified: 'yes'
  note: 'beta/README.md, Details; beta/mle.hpp (public fitter and held overloads); beta/test.cpp: Strictly concave
    beta likelihood in its two shapes; ray scores decrease strictly and the mean profile is unimodal; held-shape
    digamma scores decrease strictly. nsbeta uses supplied endpoints; unsupported endpoint fits stop.'
areas:
- proportions
existence:
  uniqueness: proved
  statement: >-
    For a nonempty sample strictly between zero and one, the MLE with both
    shapes free exists if and only if the observations are not all equal,
    and it is then unique. With either finite positive shape held, the
    remaining shape has a unique finite MLE even for constant data.
    With both shapes held, the likelihood is evaluated at those values.
  reason: >-
    The beta family is a minimal regular exponential family with natural
    parameter $(\alpha-1,\beta-1)$ and statistic $(\log x,\log(1-x))$.
    Its log likelihood is strictly concave. The interior of the convex support
    is $e^u+e^v<1$. Strict Jensen inequalities put the mean statistic there
    exactly for nonconstant samples, giving existence of the finite maximum.
    For constant data $x=c$, the path $(\alpha,\beta)=(tc,t(1-c))$ has
    density at $c$ growing as $\sqrt{t}$ by Stirling's formula.
    With one shape $h>0$ held, the free-shape score per observation is
    $a+\psi(z+h)-\psi(z)$, where $a<0$ is the corresponding mean log observation.
    Its derivative is $\psi_1(z+h)-\psi_1(z)<0$, and its limits are
    positive infinity at zero and $a<0$ at infinity.

---

The beta distribution models proportions and other continuous quantities strictly between zero and one.

## d/p/q/r

The identity `I_x(a,b)=x^a*(1-x)^b/(a*B(a,b)) * sum(c_n)` has `c_0=1` and `c_(n+1)/c_n=x*(a+b+n)/(a+1+n)`. For `b>1` these ratios decrease; once their value is below one, a geometric majorant bounds the entire remaining positive sum.

### Probability normalization and central inversion

A difference of three log-gamma values loses the beta normalizer when one shape is large. Probability code uses exact unit-shape identities and a shifted gamma ratio or a Stirling expression with an omitted term below 3e-17. Near the median of a symmetric beta, the log-odds density is proportional to cosh(t/2)^(-2a); log(cosh(t/2)) <= t^2/8 bounds the relative error of the local linear inverse. This preserves the offset of an exact binary64 logarithmic probability from one half.

### Quantile refinement

The quantile starts from a bracketed search in log odds: Newton steps, then
bisection if they do not settle. The search returns NaN if it cannot bracket
the answer or a tail evaluation fails. Exponentiating a rounded log odds
multiplies its error by the size of the log, so one more Newton step is taken
on the smaller of x and 1-x. It compares the tail there with the caller's own
probability, on the natural scale where that is in range, and keeps the step
as a second word.

For a smaller shape of at most 1/32 the equation is divided by that shape,
because nearly all of the probability is then a power of x. A shape equal to
one has a closed form. Tails below 1e-290 (below 1e-240 where long double is
double, because the backend's power prefix then underflows), and the far tail when the smaller
shape is an integer, use a continued fraction with two-word powers: the
backend loses relative accuracy there.

Probabilities also use two-word coordinates. The log odds route remains the
fallback. A log odds whose rounding moves the tail by more than its accuracy is
rejected there. With one moderate and one huge shape every rounded log odds may
fail that test, as for qbeta(0.2, 20283.2, 1e18). The search then evaluates the
tail at the nearest binary64 coordinate instead, and the final step on that
coordinate restores the accuracy. The rounding bound uses the curvature of the
log density, which is at most about the smaller shape.

### Two large shapes

The backend's continued fraction needs about sqrt(shape) terms. Its relative
error passes 1e-10 near shape 1e10, and past its iteration cap it returned wrong
values without a signal: 0.007 for P(X<=1/2) at both shapes 1e20. When both
shapes are at least 1e5, `special/beta_large.hpp` integrates the density outward
from the point in log odds, where it is log-concave. The offset n*x-a is formed
in two words, so it does not cancel. The quantile solves for the offset of the
log odds from log(a/b) by Newton steps on that tail. Cost and accuracy do not
depend on the shapes. Independent references:
`dev/validation/beta-large/references.py`.

## Details

The [family analysis](../../../../../dev/research/evaluations/2026-10-29-p0-bounded.md) derives these boundary conditions, including the relevant held parameters.

The shapes $\alpha$ and $\beta$ control behavior near zero and one,
respectively. Values below one allow density to increase towards the
corresponding endpoint. Their ratio determines the center, while their
sum controls concentration at a fixed ratio.

With both shapes free, nonconstant data have a unique finite maximum.
The fit works in mean and precision, $\alpha=\mu t$ and $\beta=(1-\mu)t$.
With $R(z,h)=\psi(z+h)-\psi(z)-\log(1+h/z)$ and the binary Kullback–Leibler
divergence $\mathrm{KL}(\mu\Vert x)$, the scores are

$$
\begin{aligned}
n^{-1}\partial_t\ell &= -\overline{\mathrm{KL}(\mu\Vert x)}+\mu R(\alpha,\beta)+(1-\mu)R(\beta,\alpha),\\
(nt)^{-1}\partial_\mu\ell &= \overline{\operatorname{logit}x}-\operatorname{logit}\mu+R(\alpha,\beta)-R(\beta,\alpha),
\end{aligned}
$$

where the logit difference is averaged per observation with `log1p`. The
leading terms cancel analytically, so the scores keep their information for
nearly constant data and for data near zero or one. For nonconstant data,
the log likelihood along each ray of fixed $\mu$ is strictly concave in $t$
and its score has one root. The
superlevel sets of a concave function are convex, so the profile over $\mu$
is unimodal. Both levels are bracketed, safeguarded Newton root-finds in
$\log t$ and $\operatorname{logit}\mu$, with exact profile derivatives;
starts affect only speed. The outer bracket width is chosen so that both
shapes reach relative accuracy `tol`, including the quadratic
sensitivity of $t$ to $\mu$ for concentrated data. The log-likelihood uses
the same coordinates and Stirling remainders. Exhausted solves report
numerical failure. Constant data have unbounded likelihood as both shapes
increase at a fixed ratio.

With either finite positive shape held, the remaining shape has a unique
finite maximum even for constant data. Its strictly decreasing digamma
score is solved by bracketing. With both shapes held, the likelihood is
evaluated at the supplied values. Observations at zero or one are excluded
in every case.

For strongly concentrated beta samples, precision $t=\alpha+\beta$ amplifies
restoration of the mean $\mu=\alpha/t$: the leading log-likelihood loss for
a mean error $d$ is $ntd^2/(2\mu(1-\mu))$. Relative accuracy of each shape
therefore does not by itself establish log-likelihood accuracy. The returned
shape ratio must retain the mean closely enough for the likelihood target;
this is a smooth-density requirement, with no cusp allowance.

## Correct rounding research

The [binary64 pilot](../../../../../dev/validation/rounding/native/beta64.md)
checks the joint fit and either single hold with two opposite corner scores.
It runs separately from the installed optimizer.

## Decision history

### Diagnostic status contract (2026-10-31)

Empty or invalid input carries a non-success status. Degenerate samples depend
on which coefficients are free; delegate failures survive transformations.
See the [shared diagnostic contract](../../../../../dev/validation/diagnostics.md)
and the appended TASK-132 cases in `test.cpp` for the validation scope.

For one held shape $h$, the free-shape bracket starts at $z=\max(1,2h/T)$, with $T$ the negative mean log observation in the corresponding coordinate, subject to representability. The bound $\psi'(z)\le z^{-1}+z^{-2}$ implies $\psi(z+h)-\psi(z)\le2h/z$ for $z\ge1$. Thus tiny log complements retain a signed bracket without requiring hundreds of doubling passes; computed endpoint signs still decide acceptance.

### Free fit rebuilt in mean and precision (2026-11-07, TASK-148)

The inherited free fit solved a Newton iteration on $\log\beta$ with three
fixed digamma-inversion steps for $\alpha$, using $\log(1-x)$ and direct
digamma differences. It returned status `Ok` with wrong estimates on data near
zero ($\alpha$ 43% off at $x\approx10^{-17}$, where `1 - x` rounds to one) and
on nearly constant data, where concentration is a second-order difference of
mean logs. Its goldens were about $2\times10^{-9}$ off in $\alpha$. A first
replacement profiling $\alpha$ out at fixed $\beta$ fixed the boundary cases
but not the concentrated ones. The current fit agrees with 60-digit mpmath
MLEs to $3\times10^{-14}$ relative on fifteen samples, including data at
$10^{-200}$, near one, at $0.3\pm10^{-8}$, U-shaped data and $n=2$
(`dev/validation/beta-free-fit-check.py`). The beta, nsbeta and betapr
fixed-scale golden estimates were updated in place (data unchanged) to values
that agree with mpmath; the old ones were $10^{-11}$ to $2\times10^{-9}$ off.

The [binary64 verification experiment](../../../../../dev/validation/rounding/scores.md)
checks both shapes jointly and each conditional fit.
