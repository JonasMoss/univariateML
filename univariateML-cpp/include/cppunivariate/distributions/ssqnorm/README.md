---
id: ssqnorm
name: Signed squared normal
summary: A movable density pole makes the likelihood unbounded even with a known scale.
support: {type: real, lower: -inf, upper: inf, closed: [false, false]}
params:
- {name: mu, symbol: '\mu', role: location, domain: '(-inf, inf)', simulate: 0, kind: regular}
- {name: sigma, symbol: '\sigma', role: scale, domain: '(0, inf)', simulate: 1, kind: regular}
r:
  density: dssqnorm
  sampler: rssqnorm
  control:
    mu: Optional held location. Hold this away from all observations for a finite fit.
    sigma: Optional held positive scale.
holds:
- {held: [], status: no-mle, reason: 'The density pole can approach an observation.'}
- {held: [sigma], status: no-mle, reason: 'The density pole can approach an observation.'}
fit_args: {mu: 0}
log_density: '-log(2)-log(2*pi)/2-log(sigma)/2-log(Abs(x-mu))/2-Abs(x-mu)/(2*sigma)'
select: {default: false, reason: 'A teaching example of an unbounded likelihood.'}
classification: uncommon
classification_reason: A teaching example where the density has an integrable singularity at its median.
group: counterexamples
areas: [teaching]
construction: [transformation, location-scale]
relations: {}
regularity: []
inference_numeric:
- regime: free location
  condition: Location is free.
  available: false
  reason: The likelihood is unbounded for every nonempty sample.
  classification: 'dev/research/2026-11-14-pathological-families.md#42-ssqnorm-signed-squared-normal'
- regime: fixed location
  condition: Location is held away from all data and scale is free.
  available: false
  reason: Numerical covariance has not been validated for the conditional scale fit.
  classification: 'dev/research/2026-11-14-pathological-families.md#42-ssqnorm-signed-squared-normal'
fit:
  method: closed-form
  certified: 'yes'
  note: The inverse scale has a strictly concave log likelihood when the location is held away from the observations.
limits:
- kind: nonexistence
  name: unbounded likelihood
  status: Unbounded
  message: likelihood is unbounded
  when: The location can approach an observation or is held exactly at one.
  detect: Check whether the location is free or matches any observation.
  firmness: proved
  detect_firmness: proved
  proof: ['dev/research/2026-11-14-pathological-families.md#42-ssqnorm-signed-squared-normal']
  detect_proof: ['dev/research/2026-11-14-pathological-families.md#42-ssqnorm-signed-squared-normal']
existence:
  uniqueness: proved
  statement: A finite maximum exists exactly when the location is held away from all observations. It is then unique.
  reason: The pole makes the likelihood diverge as the location approaches an observation. Away from the pole the score in inverse scale has a single zero.
  equivariance:
    group: affine
    map: {mu: 'A+B*mu', sigma: 'B*sigma'}
    evidence: Positive affine transformations multiply absolute distances and the fitted scale by the same factor.
  two_point:
    outcome: nonexistence(unbounded)
    evidence: The location can approach the first observation with scale fixed.
references:
- 'Ibragimov, I. A. and Has’minskii, R. Z. (1981). Statistical Estimation, chapter VI. Springer.'
examples: |
  x <- c(-2, -.5, .25, 1)
  mlssqnorm(x, mu = 0)
  dml(0, mlssqnorm(mu = 0, sigma = 1))
  tryCatch(mlssqnorm(x), univariateML_nomle = function(e) e$reason)
---

For a standard normal variable $Z$, the signed squared normal variable is
$X=\mu+\sigma Z|Z|$. It is symmetric about its median $\mu$. The density
there is infinite, yet the probability of the median itself is zero.
This teaching family enters model selection only when explicitly requested.

## Details

Moving the location towards any observation makes its density diverge.
At a fixed positive scale every other factor either tends to a positive
value or also diverges. Holding the scale alone therefore cannot give
a finite maximum. A location held exactly at a datum gives infinite
density for every scale, including a supplied scale. The fit reports
an unbounded likelihood in all these cases.

Hold the location away from the data and let $S=\sum_i|x_i-\mu|$.
As a function of $t=1/\sigma$ the log likelihood is
$(n\log t-St)/2$ plus a constant. Its unique maximum gives
$\hat\sigma=S/n$. The ratio $S/\sigma$ has a chi-squared distribution
with $n$ degrees of freedom under that fixed location.

## Probability calculations

The signed square is monotone. Its inverse takes a signed square root,
so both probability tails follow from the corresponding normal tails.
Quantiles and random draws apply the forward transformation. The
absolute distance from the location has a gamma distribution with
shape one half and scale $2\sigma$.
