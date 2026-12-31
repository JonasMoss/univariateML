---
id: ferguson
name: Ferguson
summary: A finite-sample maximum can exist and still give an inconsistent estimator.
support: {type: real, lower: -1, upper: 1, closed: [true, true]}
params:
- {name: theta, symbol: '\theta', role: shape, domain: '[0, 1]', simulate: 0.25, kind: regular}
r:
  density: dferguson
  sampler: rferguson
  control:
    theta: Optional held parameter between zero and one inclusive.
    tol: Requested relative accuracy of a smooth maximizer.
    iterlim: Work limit in blocks of 64 parameter intervals, capped at 100000 blocks.
fit_args: {theta: 0.25}
log_density: 'Piecewise((-log(2), Eq(theta, 1)), (log(theta/2 + exp((1-theta)**(-4)-1)*Max(0,1-Abs(x-theta)*exp((1-theta)**(-4)-1)/(1-theta))), True))'
select: {default: false, reason: 'The maximum likelihood estimator is inconsistent.'}
classification: uncommon
classification_reason: An example of inconsistency despite existence of the finite-sample MLE.
group: counterexamples
areas: [teaching]
construction: [base]
relations: {}
regularity:
- regime: inconsistent maximum likelihood estimator
  when: "free(theta)"
  reason: The estimate converges to one even when the true parameter is below one.
  source: "dev/research/evaluations/2026-12-29-teaching.md#ferguson"
inference_numeric:
- regime: all
  condition: Free theta.
  available: false
  reason: Conventional likelihood inference is inappropriate for this inconsistent estimator.
  classification: 'dev/research/2026-11-14-pathological-families.md#3-fergusons-example'
fit:
  method: profile-search
  certified: partial
  note: The fitter checks narrow data spikes and both endpoints and bounds scores on the remaining intervals. General numerical searches leave global optimality and uniqueness undetermined.
limits: []
existence:
  uniqueness: unknown
  statement: On every nonempty sample in the support, a finite maximum exists.
  reason: For each fixed observation the density is continuous in the parameter, including at the uniform endpoint. The parameter interval is compact.
references:
- 'Ferguson, T. S. (1982). An inconsistent maximum likelihood estimate. Journal of the American Statistical Association, 77, 831–834.'
- 'Le Cam, L. (1990). Maximum likelihood, an introduction. International Statistical Review, 58, 153–171.'
key_references: [1]
examples: |
  mlferguson(c(-.2, .1, .9))
  mlferguson(c(-.2, .1, .9), theta = .25)
  mlferguson(c(-1, 1))
---

Ferguson's teaching example combines a uniform background on the interval
from minus one to one with a triangular peak. The single parameter governs
the weight, position and width of the peak. Model selection includes
this family only when explicitly requested.

## Details

At parameter zero the law is symmetric triangular. At one it is uniform.
Between them the uniform mass is the parameter itself. The remaining mass
forms a symmetric triangle centered at the parameter. As the parameter
increases towards one, that triangle grows taller and narrower even as its
mass shrinks. The maximum likelihood estimator converges almost surely to
one, including for a true parameter below one.

A maximum exists on each finite sample. The fit compares the uniform and
triangular endpoints, peaks at observations and smooth interior candidates.
The search can stop on its work limit. A separate flag indicates when
global optimality has been established. That flag concerns only the
observed sample. For an estimated parameter, `confint()` warns about
inconsistency even if the winner is certified and unique. A bootstrap
distribution of refits can concentrate near one at the wrong truth.

## Probability calculations

Put $b=(1-\theta)^{-4}-1$ and $w=(1-\theta)\exp(-b)$ for $\theta<1$.
The triangle has half-width $w$ and peak height $\exp(b)$ before adding
the uniform density. Each side integrates to a quadratic, so the quantile
uses a linear or quadratic inverse. The log density at the center can
remain finite even when the density overflows. Extremely narrow peaks can
round many distinct quantiles to the center.
