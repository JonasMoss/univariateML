---
id: invtrgamma
inference_numeric:
  - regime: primary interior
    available: true
    condition: "finite shape1 > 0, shape2 > 0 and scale > 0; any regular subset free"
    classification: "dev/research/evaluations/2026-10-31-inference-1-report.md#family-by-family-classification"
regularity: []
name: Inverse transformed gamma
support: {type: real, lower: 0, upper: inf, closed: [false, false]}
params:
- name: shape1
  symbol: 'k'
  role: shape
  domain: (0, inf)
  simulate: 1
  kind: regular
- name: shape2
  symbol: 'p'
  role: shape
  domain: (0, inf)
  simulate: 1
  kind: regular
- name: scale
  symbol: 'a'
  role: scale
  domain: (0, inf)
  simulate: 1
  kind: regular
r:
  density: dinvtrgamma
  sampler: rinvtrgamma
  control:
    scale: Known positive finite coefficient; NULL estimates it.
    shape2: Known positive finite coefficient; NULL estimates it.
    shape1: Known positive finite coefficient; NULL estimates it.
    tol: Tolerance in `log(shape2)` for the one-dimensional profile search (free `shape2`).
    iterlim: "Work limit per solve: 1 * min(iterlim, 100000) solver iterations; per certificate: 128 * min(iterlim, 100000) certificate evaluations."
log_density: log(shape2) + shape1*shape2*log(scale/x) - (scale/x)**shape2 - log(x) - loggamma(shape1)
limits:
  - name: fixed-endpoint Pareto face
    firmness: proved
    fixed: [scale]
    when: The gamma shape $k$ tends to zero and the power $p$ tends to infinity with $kp\to d>0$ and the scale $a$ held. The reachable trace has a loss of one log-likelihood unit per endpoint observation and is strictly beaten at a finite parameter in every bounded held-scale case.
    status: IterationFailure
    message: fixed-endpoint Pareto face
    detect: The held-scale cover can report this numerical comparison diagnostic. The reachable trace loses on the bounded branch.
    detect_firmness: numerical
    proof: ["dev/research/evaluations/2026-11-25-trgamma-math-report.md#held-scale-and-both-shapes-free"]
  - name: unbounded likelihood
    firmness: proved
    when: The free coefficients concentrate the distribution at the common positive observation.
    detect: All observations are equal and the free coefficients allow concentration. With scale free, either free shape suffices. With scale held, a free power suffices at the common observation $a$; with both shapes free, concentration is also possible below $a$.
    status: InvalidData
    message: unbounded
    detect_firmness: proved
    proof: ["dev/research/evaluations/2026-11-25-trgamma-math-report.md#existence-on-all-eight-masks"]
    detect_proof: ["dev/research/evaluations/2026-11-25-trgamma-math-report.md#existence-on-all-eight-masks"]
  - model: lnorm
    firmness: proved
    when: 'The gamma shape $k$ tends to infinity with $p\sqrt{k}\to1/\sigma$ and $\log a - \log(k)/p\to\mu$, for fixed $\sigma>0$ and $\mu$.'
    status: LognormalBoundary
    detect: The all-free profile cover selects this face within the transformed-gamma floating-point margin.
    detect_firmness: numerical
    proof: ["dev/research/evaluations/2026-11-25-trgamma-math-report.md#free-scale-and-both-shapes-free"]
  - model: pareto
    firmness: proved
    when: 'The power $p$ tends to infinity with $kp\to d>0$ and $a$ converging to a positive endpoint.'
    status: ParetoBoundary
    detect: The all-free profile cover selects this face within the transformed-gamma floating-point margin.
    detect_firmness: numerical
    proof: ["dev/research/evaluations/2026-11-25-trgamma-math-report.md#free-scale-and-both-shapes-free"]
references:
- Stacy, E. W. (1962). A generalization of the gamma distribution. The Annals of Mathematical Statistics 33(3),
  1187-1192. doi:10.1214/aoms/1177704481.
- Klugman, S. A., Panjer, H. H. and Willmot, G. E. (2012), Loss Models, From Data to Decisions, Fourth Edition,
  Wiley.
- 'Dutang, C., Goulet, V. and Pigeon, M. (2008). actuar: An R Package for Actuarial Science. Journal of Statistical
  Software, 25(7), 1–37. doi:10.18637/jss.v025.i07.'
holds: []
examples: |
  set.seed(1)
  x <- rml(200, mlinvtrgamma())
  mlinvtrgamma(x)

group: gamma and Weibull
construction:
- transformation
- generalisation
relations:
  transform_of:
  - family: trgamma
    transform: inverse
    at:
      shape1: shape1
      shape2: shape2
      scale: 1/scale
  - family: invgamma
    at:
      alpha: shape1
      beta: scale**shape2
    transform: power
    power: shape2
fit:
  method: delegation
  certified: 'yes'
  note: 'trgamma/mle.hpp: exact scalar reductions; convex-conjugate secant bounds, uniform refitted-normal seam,
    analytic power tails and certified concave root neighborhoods for the free and held-scale profiles.
    Reciprocal fits transport coefficients and all likelihood bounds. Numerical, comparison and work-budget stops retain no successful estimate.'
areas:
- actuarial
- reliability and survival
classification: specialist
classification_reason: Used to model insurance severity with reciprocal generalized-gamma tail behaviour.
summary: Inverse transformed gamma provides a model for insurance severity with reciprocal generalized-gamma tail
  behaviour.
aliases:
- "inverse generalized gamma"
key_references:
- 3
existence:
  uniqueness: unknown
  statement: >-
    With all coefficients free, constant positive samples have unbounded
    likelihood. For nonconstant samples, the lognormal or Pareto limit
    can prevent a finite MLE. The all-free fitter selects either face by
    a numerical comparison. General uniqueness of an interior maximum
    is not established. With scale free and either shape held, a unique
    finite MLE exists for nonconstant samples. With both shapes held,
    the scale MLE is unique even for constant samples. With scale and
    power held, the remaining gamma shape has a unique finite MLE.
    With scale and gamma shape held, the power MLE is unique unless
    every observation equals the held scale, when likelihood is unbounded.
    With only scale held, a finite fit strictly beats the reachable
    fixed-endpoint Pareto trace whenever the likelihood is bounded. Constant
    samples at or below the held scale give unbounded likelihood with both shapes free.
  reason: >-
    Holding the power reduces fitting to the gamma family. Holding the
    gamma shape gives a strictly concave profile in log-power after
    eliminating scale. With scale held, the gamma-shape score is strictly
    decreasing; at held gamma shape, the power log-likelihood has second
    derivative $-n/p^2-\sum_i z_i^2 e^{p z_i}<0$, where
    $z_i=\log(x_i/a)$ for transformed gamma and
    $z_i=\log(a/x_i)$ for its reciprocal. Its score crosses zero unless
    all $z_i=0$. Reciprocation adds a parameter-independent Jacobian and
    preserves maximizers.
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

The inverse transformed gamma distribution is the distribution of the
reciprocal of a transformed gamma variable; it models heavy-tailed
positive losses.

## d/p/q/r

### Small-shape reciprocal inverse

The inverse uses the corrected logarithmic Gamma normalization before taking the reciprocal power; error in that normalizer enters log X divided by shape1 shape2, with the opposite sign from the transformed-Gamma member. Its small-shape inverse sampler inherits the corrected numeric values with unchanged uniform inputs and RNG consumption.

### Coupled small-shape and large-power limit

The product shape1*shape2 can remain finite while shape2*log(x/scale) overflows. Small-shape density and tail evaluations retain that product before transforming. The Gamma integral bounds the leading small-u CDF between exp(-u) and one times u^a/Gamma(1+a); the branch requires u below 1e-12 times the smaller tail's logarithmic scale. For quantiles whose latent log coordinate overflows negatively, the same bound makes the omitted remainder negligible before division by the power. This recovers finite power-limit answers, including shape1=1e-309 and shape2=1e308, without forming the latent coordinate.

At unit power, the distribution function uses the parent gamma physical
coordinate; a log/exp round trip otherwise perturbs large-shape extreme tails.

Quantiles divide the shared two-word log gamma quantile (see the [gamma dossier](../gamma/README.md)) by `shape2` before the one exponential, so a small `shape2` does not amplify its rounding.

## Details

The lognormal limit is an interior member of the Prentice generalized gamma
family, at $Q=0$; this inverse transformed-gamma family contains only its $Q<0$ side.

With $k\downarrow0$, $p\to\infty$ and $kp\to d>0$, $p/\Gamma(k)\to d$. In the displayed density,
put $u=a/x$. For $u<1$, $u^p\to0$ and the density tends to
$d u^d/x$; for $u>1$ it tends to zero. This is the Pareto density
with endpoint $a$ (support above the endpoint). Scheffé's lemma gives
total-variation convergence. The endpoint value and a global likelihood
comparison are separate questions.

The [family analysis](../../../../../dev/research/evaluations/2026-10-29-p0-genbeta.md) describes the limiting paths and the scope of the boundary comparisons.

The scale $a$ stretches the observations, $k$ is the gamma shape and $p$ is the reciprocal power. The fit is the transformed gamma fit of $1/x$ with scale $1/a$; the
log likelihoods differ by $-2\sum_i\log x_i$. The inverse gamma
($p=1$) and inverse Weibull ($k=1$) distributions are
members. For nonconstant data, holding $k$ or $p$ fixed gives a maximum
likelihood estimate; the unrestricted fit fails to have a finite MLE with positive probability. The
inward likelihood slope from the lognormal face has the same sign as the
sample skewness of the logarithms. A positive finite improvement within $10^{-8}$ per observation of a face
stops as an unresolved comparison with both witnesses. Face selection uses
the transformed-gamma floating-point comparison margin and carries the same uncertified grade. Fits very close to that limit can have a scale outside the numerical representation range.

Held-scale fits use the reciprocal transformed gamma profile. With $a,p$ held, the score for $k$ has one root. With $a,k$ held, the likelihood in $p$ is strictly concave and has a finite maximum unless every observation equals $a$. With only $a$ held, the bounded profile strictly beats the reachable Pareto trace. The numerical comparison can still report the trace as a diagnostic, with one log-likelihood unit subtracted per observation at the held endpoint.

For narrowly spaced data with both shapes free, the comparison uses
reflected relative logs $-\log(x_i/x_0)$. Subtracting independently
rounded absolute logs can distort the Pareto shape
$n/\sum_i\log(x_i/\min x)$ even when the absolute logs are distinct.

## R notes

A detected limiting model stops with advice to fit that model. When the fitted
scale cannot be represented, the error reports its logarithm.
A near-lognormal fitted scale above the largest double stops and reports
the log scale.

## Correct rounding research

The [binary64 pilot](../../../../../dev/validation/rounding/native/trgamma64.md)
uses Lean to verify the first shape with scale and power held.
The [free-scale pilot](../../../../../dev/validation/rounding/native/powergamma64.md)
verifies scale with power fixed and shape1 either held or fitted jointly.
Both pilots run separately from the installed fitter.

## Decision history

The C++ face helper `trgamma_faces_log` accepts logarithms of observations
and returns the maximised lognormal and power likelihoods and their fitted
parameters. The derivation and numerical search qualifications are in
`dev/research/evaluations/2026-10-29-trgamma-derivation.md` in the source tree.

A transformed-gamma budget stop retains the reciprocal-scale finite candidates and the mirrored lognormal or Pareto face. Candidate and global likelihood bounds include the reciprocal transformation’s Jacobian.

The [transformed-gamma certificate](../trgamma/README.md#details) operates
on $-\log x$ and includes the held-scale profile. It maps interior scales
and power endpoints back by reciprocation, maps power faces to Pareto,
negates the fitted lognormal location, and shifts every likelihood field
by $-2\sum\log x_i$. Held endpoints remain in original coordinates even
when their reciprocals cannot be represented. The fixed-endpoint Pareto
comparison retains the $-1$ contribution of each observation at the endpoint.
The proof and numerical qualifications are in
[the certificate report](../../../../../dev/research/evaluations/2026-11-07-trgamma-seam-report.md).

With only scale held, a finite maximizer exists for every nonconstant
positive sample and for constant samples above the held scale. Constants
at or below that scale allow concentration. The positive Euler-constant
term in the parent's endpoint expansion prevents the fixed-endpoint Pareto
face from being an unattained maximum. Tolerance-level comparisons stop
as unresolved comparisons. The represented-coefficient likelihood check
is repeated after reciprocal transport, in the original coordinates.
At a held scale $s$ and common observation $x=s$, the density is
$b/[s\Gamma(a)e]$. A free power $b$ therefore gives divergence even when
$a$ is held; the reciprocal delegate's concentration flag denotes this
nonexistence, rather than invalid data.

At large gamma shape, evaluation centers $b\log(s/x)-\log(a)$ using the
original $s$ and $x$. Forming a rounded reciprocal first could lose a
material fraction of the distribution's width.

The [conditional binary64 experiment](../../../../../dev/validation/rounding/conditional.md)
covers holding `shape2` and fitting either or both remaining parameters.

See the [joint profile derivation and binary64 checks](../../../../../dev/research/joint-profiles.md).
