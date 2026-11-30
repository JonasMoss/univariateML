---
id: nig
name: Normal inverse Gaussian
stage: dpqr
support: {type: real, lower: -inf, upper: inf, closed: [false, false]}
params:
- {name: alpha, role: shape, domain: '(0, inf)', simulate: 2}
- {name: beta, role: skewness, domain: '(-alpha, alpha)', simulate: 0.5}
- {name: delta, role: scale, domain: '(0, inf)', simulate: 1}
- {name: mu, role: location, domain: '(-inf, inf)', simulate: 0}
r:
  density: dnig
  sampler: rnig
log_density: 'log(alpha*delta/pi) - log(sqrt(delta**2+(x-mu)**2)) + log(besselk(1,alpha*sqrt(delta**2+(x-mu)**2))) + delta*sqrt((alpha-beta)*(alpha+beta)) + beta*(x-mu)'
inference_numeric:
- regime: finite interior
  available: false
  condition: 'Finite coefficients with alpha > abs(beta) and delta > 0.'
  reason: 'Fitted covariance has not been implemented or validated.'
  classification: 'dev/roadmap/2026-11-30-gh-family.md#geometry-shape-triangle'
classification: specialist
classification_reason: A normal variance-mean mixture used for asymmetric return distributions with exponential tail tempering.
group: normal convolutions
construction: [compounding]
areas: [finance]
limits:
- name: normal
  when: 'After centering by the mean and scaling by the standard deviation, $\delta\gamma\to\infty$, where $\gamma=\sqrt{\alpha^2-\beta^2}$.'
  firmness: proved
- name: Cauchy
  when: 'With $\mu,\delta$ fixed, $\alpha\delta\to0$.'
  firmness: proved
- name: shifted or reflected inverse Gaussian
  when: 'With $\delta\gamma>0$ fixed and $\beta/\alpha\to\pm1$, $(X-\mu)/(\beta\delta/\gamma)$ approaches an inverse Gaussian with mean one and shape $\delta\gamma$.'
  firmness: proved
- name: skew-Cauchy
  when: 'With $\alpha\delta>0$ and $\mu,\delta$ fixed, $\beta/\alpha\to\pm1$. The tail in the skew direction has density of order $|x|^{-3/2}$.'
  firmness: proved
relations: {}
---

The normal inverse Gaussian is a normal variance-mean mixture that allows different rates of exponential tempering in its two tails. At the skew-Cauchy corner, tempering disappears on one side.

## Quantiles near zero

A quantile close to zero can be poorly conditioned on the observation scale.
The inverse also accepts a bracket point when its probability, including
the numerical error allowance, is within relative $10^{-12}$ on the supplied
tail and scale. An interior inverse can return NaN if neither the observation
bracket nor the probability comparison establishes accuracy, for example
when the available floating-point values straddle a steep crossing.
