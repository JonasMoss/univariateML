---
id: sinexp
name: Sine-modulated exponential
summary: A one-parameter example of a finite likelihood supremum that no frequency attains.
support: {type: real, lower: 0, upper: inf, closed: [true, false]}
params:
- {name: freq, symbol: '\theta', role: shape, domain: '[0, inf)', simulate: 3, kind: regular}
r:
  density: dsinexp
  sampler: rsinexp
  control:
    freq: Optional held nonnegative frequency.
fit_args: {freq: 3}
log_density: '-x + log(1 + sin(2*pi*freq*(exp(-x)-1/2)))'
select: {default: false, reason: 'There is no maximizing frequency for distinct observations.'}
classification: uncommon
classification_reason: A teaching example of nonattainment through increasingly rapid oscillation.
group: counterexamples
areas: [teaching]
construction: [transformation]
relations: {}
regularity: []
inference_numeric:
- regime: all
  condition: Free frequency.
  available: false
  reason: There is either no maximum or an infinite set of maximizing frequencies.
  classification: 'dev/research/2026-11-14-pathological-families.md#12-the-sine-family-in-the-exponential-coordinate-sinexp'
fit:
  method: closed-form
  certified: 'yes'
  note: Exact equality of observations decides between a progression and nonattainment.
limits:
- kind: nonexistence
  name: finite unattained supremum
  status: Unattained
  message: The finite sine likelihood supremum is not attained for distinct observations.
  when: Frequency is free and at least two observations differ.
  detect: Compare the original finite observations for equality.
  firmness: proved
  detect_firmness: proved
  proof: ['dev/research/2026-11-14-pathological-families.md#12-the-sine-family-in-the-exponential-coordinate-sinexp']
  detect_proof: ['dev/research/2026-11-14-pathological-families.md#12-the-sine-family-in-the-exponential-coordinate-sinexp']
existence:
  uniqueness: unknown
  statement: For binary64 data a free frequency has infinitely many maximizers if all observations coincide. Otherwise the supremum is unattained.
  reason: Lindemann-Weierstrass gives rational independence of distinct transformed coordinates. Kronecker approximation gives simultaneous near-peaks.
references:
- 'Baker, A. (1975). Transcendental Number Theory, chapter 1.'
- 'Hardy, G. H. and Wright, E. M. An Introduction to the Theory of Numbers, chapter XXIII.'
examples: |
  x <- c(.25, .3, 1.7)
  mlsinexp(x, freq = 3)
  mlsinexp(rep(.25, 2))
  tryCatch(mlsinexp(x), univariateML_nomle = function(e) e$loglik_upper)
---

This teaching family modulates a unit exponential density with a sine
wave. Frequency zero recovers the unit exponential. Supply a frequency
to evaluate a fixed model. Model selection includes this family only
when explicitly requested.

## Details

Write $u_i=\exp(-x_i)-1/2$. Each factor in the likelihood is bounded
by $2\exp(-x_i)$. With two distinct finite binary64 observations, the
distinct transformed values are rationally independent. Varying the
frequency can bring all phases arbitrarily close to a crest. Exact
alignment would require rational ratios. The result is a no-MLE
condition carrying the log supremum $n\log 2-\sum_i x_i$.
The weak limit is unit exponential and its likelihood is smaller by a
factor of $2^n$.

With one distinct value, the first maximizing frequency is $1/(4u)$
for positive $u$ and $3/(4|u|)$ otherwise. All other maxima follow
at spacing $1/|u|$. The fit returns the smallest and records both
numbers in the maximizer set. Uniqueness-dependent inference is unavailable.

## Probability calculations

Substitution of $v=\exp(-x)$ gives a sine density on the unit interval.
The implementation integrates each short tail around its midpoint,
expands the integral at a density zero and inverts the smaller log tail
by bisection. Sampling uses uniform rejection in the transformed coordinate.
For large frequencies the density reduces the phase in fixed point.
At extreme frequencies representable observations can skip many periods.
