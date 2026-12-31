---
id: invparalogis
inference_numeric:
  - regime: primary interior
    available: true
    condition: "finite shape > 0 and scale > 0; either or both free"
    classification: "dev/research/evaluations/2026-10-31-inference-1-report.md#family-by-family-classification"
regularity: []
name: Inverse paralogistic
support: {type: real, lower: 0, upper: inf, closed: [false, false]}
params:
- name: shape
  symbol: '\alpha'
  role: shape
  domain: (0, inf)
  simulate: 1
  kind: regular
- name: scale
  symbol: '\theta'
  role: scale
  domain: (0, inf)
  simulate: 1
  kind: regular
r:
  density: dinvparalogis
  sampler: rinvparalogis
  control:
    shape: Known positive finite coefficient; NULL estimates it.
    tol: Requested relative accuracy of every free coefficient.
    iterlim: "Work limit per solve: 1 * min(iterlim, 100000) solver iterations; per certificate: 128 * min(iterlim, 100000) certificate evaluations."
limits:
  - name: unbounded likelihood
    firmness: proved
    when: The free shape $\alpha$ tends to infinity while the free scale $\theta$ follows a concentrating path at the common observation.
    detect: All observations are equal and both coefficients are free.
    status: Unbounded
    message: unbounded
    detect_firmness: proved
    proof: ["univariateML-cpp/include/cppunivariate/distributions/invparalogis/README.md#details"]
    detect_proof: ["univariateML-cpp/include/cppunivariate/distributions/invparalogis/README.md#details"]
log_density: 2*log(shape) + shape*log(scale/x) - log(x) - (shape+1)*log(1+(scale/x)**shape)
references:
- Klugman, S. A., Panjer, H. H. and Willmot, G. E. (2012), Loss Models, From Data to Decisions, Fourth Edition,
  Wiley.
- 'Dutang, C., Goulet, V., & Pigeon, M. (2008). actuar: An R package for actuarial science. Journal of Statistical
  Software, 25(7), 1-37.'
- 'Dutang, C., Goulet, V. and Pigeon, M. (2008). actuar: An R Package for Actuarial Science. Journal of Statistical
  Software, 25(7), 1–37. doi:10.18637/jss.v025.i07.'
holds: []
examples: |
  set.seed(1)
  x <- rml(200, mlinvparalogis())
  mlinvparalogis(x)

group: beta and generalised beta
construction:
- base
relations:
  special_case_of:
  - family: invburr
    at:
      shape1: shape
      shape2: shape
      scale: scale
  transform_of:
  - family: paralogis
    at:
      shape: shape
      scale: 1/scale
    transform: inverse
fit:
  method: delegation
  certified: partial
  note: 'invparalogis/README.md, Global certificate; paralogis/certificate.hpp; invparalogis/test.cpp: Free-shape certification uses root enclosure, analytic tail exclusion and exhaustive compact-domain exclusion; an unclosed certificate retains the successful reciprocal search. Held shape uses the monotone Burr scale solve. Reciprocal transformation preserves the certificate and stop details.'
areas:
- actuarial
- economics and income
classification: specialist
classification_reason: Used to model insurance severity using a constrained inverse Burr family.
summary: Inverse paralogistic provides a model for insurance severity using a constrained inverse Burr family.
aliases: []
key_references:
- 3
existence:
  uniqueness: unknown
  statement: >-
    With both coefficients free, constant positive samples have unbounded
    likelihood. Nonconstant samples have a finite maximum. For every
    $k \ge 2$, some samples on $k$ distinct levels have exactly $k$ joint maxima.
    Holding scale gives a finite shape maximum for every positive sample,
    including constant data. Ties can occur in either fit, but almost every
    attaining sample has a unique fit at fixed counts. Holding shape gives a unique finite scale maximum
    for every positive sample. Holding both leaves likelihood evaluation.
    Samples whose relative spread $\delta$ is of the order of the binary64
    resolution (for example $[c,c,c^+]$) have a finite maximizer with
    $\hat\alpha\approx s^*/\delta$, $s^*=3.1927$, about $10^{16}$ and still a binary64
    number, but $\hat\theta$ lies within about 20 ulp of the data, so the log likelihood at
    the rounded coefficients is lower than the supremum by order 1 (1.05 for the
    near-constant sample of the validation layer). The fit solves such samples in an offset
    coordinate and returns the maximizer rounded once, uncertified, with `logLik` at the
    returned coefficients.
  reason: >-
    With shape $\alpha$ held, the score for log scale is strictly monotone
    and changes sign. With scale held, the log-likelihood tends to
    $-\infty$ as $\alpha$ tends to zero or infinity, including for constant
    samples. For the joint problem, the log-data density bound given below forces
    the profiled likelihood to $-\infty$ at both shape ends for nonconstant
    samples. It proves existence; the compact-domain certificate below verifies each returned free-shape fit.
    Reciprocation preserves these existence and uniqueness properties.
---

The inverse paralogistic distribution is the reciprocal of the paralogistic distribution.
It models positive size and loss data. The scale $\theta$ sets the measurement
scale and the shape $\alpha$ links the lower and upper tail behaviour.
The upper-tail exponent is $\alpha$ and the
lower-tail power is $\alpha^2$.

## Correct rounding research

[Joint and fixed shape](../../../../../dev/validation/rounding/native/paralogis64.md) · [Fixed scale](../../../../../dev/validation/rounding/native/paralogis_shape64.md) · C++ pilot using FLINT.

## Details

With both parameters free, every count from one through $k$ occurs on
$k\ge 2$ distinct positive levels. Raising the data to a common increasing
positive power strictly decreases the winning shapes. With scale held,
take powers relative to that scale. Both experiments have only finitely
many powers with ties. [Proof and rules for counting all winners](../../../../../dev/research/evaluations/2026-12-16-paralogistic.md).

With both parameters free on nonconstant data, fix the ordered counts and
let $w$ be the fraction at the highest level. Some choice of real levels
gives a tie exactly when $w<w_c$, with $w_c\approx0.13252673288819$.
On two levels below this cutoff, exactly one log spacing gives a tie.
Eight observations suffice for two global fits.
[Three global fits require at least 45 observations and occur with 114](../../../../../dev/research/evaluations/2026-12-16-paralogistic-three.md).
A log range at most $\Delta_c$ guarantees
uniqueness for any counts, with $\Delta_c\approx62.47587487392$.
[Sharp count and range tests](../../../../../dev/research/evaluations/2026-12-16-paralogistic-counts.md)
and [two-level classification](../../../../../dev/research/evaluations/2026-12-16-paralogistic-folds.md).

All stationary shapes lie in an interval $(b/2,b)$ determined by one
monotone equation. The largest and smallest globally winning shapes have
ratio strictly below $\sqrt e$. [Sharp shape bounds](../../../../../dev/research/evaluations/2026-12-16-paralogistic-width.md).

Let $M$ be the mean absolute deviation of the natural log observations
from their mean. With both parameters free on nonconstant data, $M\le11$
guarantees uniqueness. For each fixed $k$ there are at most $k$ local
maxima for sufficiently large $M$, uniformly over all counts. The proof
gives no numerical threshold for this last result.
[Spread bounds](../../../../../dev/research/evaluations/2026-12-16-paralogistic-clusters.md).

Reciprocation transports both exact real-sample global ties, with all coefficients free or with scale held at one. It inverts each maximizing scale and preserves the shape hold. [Proof](../../../../../dev/research/evaluations/2026-11-25-paralogis-math-report.md#reciprocal-transfer-and-verification).

Fitting requires a nonempty positive finite sample. The
[family analysis](../../../../../dev/research/evaluations/2026-10-29-p0-genbeta.md)
gives the boundary argument. Both coefficients are estimated unless held.
With both free, constant data permit concentration at their common value and
have unbounded likelihood. A numerical proposal is returned only after the global certificate below succeeds.

Holding scale removes that collapse. There are no nondegenerate limit-model
escapes in this conditional fit. Its log-likelihood tends to minus infinity
at both shape endpoints, including for constant data, so a finite maximum
exists. This argument does not prove uniqueness. Holding shape leaves a
strictly monotone log-scale score with a unique root, also for constant data.
The fit uses the paralogistic fitter on reciprocal observations and maps a held scale to its reciprocal. The Jacobian depends only on the data, so maximizers and failure conditions transfer.

For a direct joint existence argument, consider the paralogistic log-data
$y_i=\log x_i$, put $a=\alpha$, $v=\log\theta$ and
$t=a(y-v)+\log a$. Its density on the log axis is
$g_a(t)=a e^t/(1+e^t/a)^{a+1}$.
For $a\ge1$, its log derivative in $t$ is at most $-3/5$ when
$t\ge\log4$, while for $t\le0$ its density is at most $a e^t$.
Its maximum is at most $a$, so everywhere
$g_a(t)\le4^{3/5}a e^{-3|t|/5}$.
Writing $\Delta=\max_i y_i-\min_i y_i>0$ gives a joint log-likelihood
bound $n\log(4^{3/5}a)-(3/5)a\Delta$, which tends to minus infinity
as $a\to\infty$, uniformly in location. As $a\to0$, the maximum density
$a\{a/(a+1)\}^{a+1}$ tends to zero. On compact positive shape intervals,
escaping location also makes the likelihood tend to zero. A finite maximum
therefore exists. For constant $y_i=y_0$, choosing
$v=y_0+\log(a)/a$ gives density asymptotic to $a/e$, proving unboundedness.
Reciprocation transports the argument to the inverse distribution.

In concentrated samples, the identifiable rate is
$w=a(x/s)^{-a}$. Forming it from original log spacings separates the rate
from the large common shape and retains the spacing lost by reciprocation.
The native scale correction reverses the sign of the parent's log-scale
correction; errors in the transformed observations require a separate check
on the original likelihood.

## Global certificate

All free-shape fits use the
[paralogistic compact-domain certificate](../paralogis/README.md)
on $y_i=1/x_i$. A held inverse scale $\theta$ becomes the held paralogistic
scale $1/\theta$; a free scale is reciprocated after certification.
The Jacobian $-2\sum_i\log x_i$ is independent of the coefficients, so
existence, the enclosed stationary root and every global likelihood
comparison transfer. Candidate scale coordinates and likelihood bounds in
structured stops are transformed in the same way. Held values remain exact.

The parent certifier uses analytic tail bounds, a verified local root box
and exhaustive exclusion of competing maxima, with a budget of `128 * min(iterlim, 100000)` boxes.
It certifies in exact arithmetic conditional on the computed comparisons,
using the documented practical 64-epsilon floating-point margin. Its small
root box bounds relative shape error by $10^{-8}$ and the mapped scale
interval must have relative width below $10^{-6}$. It assumes no global
unimodality. Ambiguous arithmetic and unrepresentable reciprocals stop with
`NumericalFailure`. If reciprocal rounding merges a nonconstant sample,
the fit also stops numerically rather than declaring an unbounded likelihood.
A certificate that does not close, for example because it exhausts its
budget, keeps the converged fit and marks it uncertified. Proposal
exhaustion preserves `BfgsFailure`. The bindings transport structured stop
details.

There is no additional density in the Hellinger closure. The weak closure
on $[0,\infty)$ also contains point masses, including at zero.
Tight concentration paths at infinite shape yield weak point masses; these
do not supply a Lebesgue-density likelihood face. Constant joint samples
have unbounded likelihood, while held scale removes that collapse, as in
the parent proof. A successful uniqueness certificate applies to the supplied
sample. Other samples can have several global maxima.

## R notes

Supply `scale` to hold it at a positive finite value, or `shape` to hold the
common shape. The default estimates both. An unbounded constant-sample fit
stops instead of returning a finite approximation.

## Decision history

univariateML 1.x estimated only shape, with scale held at 1.
On 2026-10-30, the fully free constant-sample rejection was moved to the
core as `Unbounded`. Reciprocal delegation preserves this status. This moved
the former adapter decision without changing nonconstant fits.

On 2026-11-06 (TASK-116.6), free-shape proposals gained a compact-domain
certificate. A proposed concavity shortcut was rejected: dividing the
likelihood by $a+1$ does not produce the needed softplus perspective.
The implementation therefore excludes competitors explicitly. See the
[validation report](../../../../../dev/research/evaluations/2026-11-06-paralogis-cert-report.md).

Reciprocal joint and held-scale fits preserve the paralogistic parent's per-fit certification flag together with its physical likelihood and transformed witnesses.
