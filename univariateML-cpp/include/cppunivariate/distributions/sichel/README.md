---
id: sichel
name: Sichel
summary: Poisson counts with a generalized inverse Gaussian intensity.
support: {type: integer, lower: 0, upper: inf, closed: [true, false]}
params:
- {name: lambda, symbol: '\lambda', role: shape, domain: '(-inf, inf)', simulate: -0.5, kind: regular}
- {name: chi, symbol: '\chi', role: scale, domain: '(0, inf)', simulate: 4, kind: regular}
- {name: psi, symbol: '\psi', role: rate, domain: '(0, inf)', simulate: 0.1, kind: regular}
r:
  density: dsichel
  sampler: rsichel
  control:
    lambda: Fixed real index of the mixing law, or NULL to estimate.
    chi: Fixed positive reciprocal coefficient, or NULL to estimate.
    psi: Fixed positive direct coefficient, or NULL to estimate.
    tol: Relative accuracy requested for each free coefficient, with unit scale near index zero.
    iterlim: Maximum steps per candidate solve, capped at 100000.
log_density: 'lambda*log(psi/(psi+2))/2 + x*log(chi/(psi+2))/2 + log(besselk(lambda+x,sqrt(chi*(psi+2)))) - loggamma(x+1) - log(besselk(lambda,sqrt(chi*psi)))'
inference_numeric:
- regime: finite interior
  condition: 'Finite lambda, positive chi and psi and any free subset.'
  available: false
  reason: 'Numerical covariance has not been validated for inference.'
  classification: 'univariateML-cpp/include/cppunivariate/distributions/sichel/README.md#inference'
regularity: []
classification: specialist
classification_reason: Flexible overdispersion for word frequencies, species abundances and accident counts.
group: Poisson, binomial and negative binomial
construction: [compounding, generalisation]
areas: [counts and ecology, actuarial]
relations:
  mixture_of:
  - family: pois
    at: {lambda: mix}
    mixed: lambda
    mixing:
      family: gig
      at: {lambda: lambda, chi: chi, psi: psi}
holds: []
fit:
  method: multistart
  certified: 'partial'
  note: >-
    All-zero and adjacent-count limit arguments apply as described in the
    family dossier. Other fits use damped likelihood solves with conditional
    mixing moments and numerical comparisons with accessible limits.
    A finite free fit has no global optimality certificate.
limits:
- model: pois
  name: zero point mass
  when: The mixing law concentrates at zero.
  detect: All counts are zero and either the index or psi is free, or chi is free with nonpositive index.
  status: ZeroLimit
  message: unattained point-mass supremum
  firmness: proved
  detect_firmness: proved
  proof: ['univariateML-cpp/include/cppunivariate/distributions/sichel/README.md#limits']
  detect_proof: ['univariateML-cpp/include/cppunivariate/distributions/sichel/README.md#limits']
- model: pois
  name: Poisson
  when: The mixing law concentrates at a positive rate.
  detect: With at least two free coefficients, compare the Poisson fit to interior and other limiting fits. Constant and adjacent counts give a proved limit.
  status: PoissonLimit
  message: Poisson limit
  firmness: proved
  detect_firmness: numerical
  proof: ['univariateML-cpp/include/cppunivariate/distributions/sichel/README.md#limits']
- model: nbinom
  name: negative binomial
  when: The reciprocal coefficient tends to zero at a positive index.
  detect: With free chi and compatible holds, compare with a negative binomial fit. All-zero counts with only chi free select this limit at a positive held index.
  status: NbinomLimit
  message: negative binomial limit
  firmness: proved
  detect_firmness: numerical
  proof: ['univariateML-cpp/include/cppunivariate/distributions/sichel/README.md#limits']
- name: Poisson-inverse-gamma
  when: The direct coefficient tends to zero at a negative index.
  detect: With free psi and compatible holds, compare with an inverse-gamma mixture of Poisson counts.
  status: InvGammaLimit
  message: Poisson-inverse-gamma limit
  firmness: proved
  detect_firmness: numerical
  proof: ['univariateML-cpp/include/cppunivariate/distributions/sichel/README.md#limits']
existence:
  uniqueness: unknown
  statement: >-
    All-zero samples have only a limiting fit when any coefficient is free.
    For a positive sample supported on one or two adjacent counts, the
    supremum with at least two free coefficients is the Poisson fit.
    More general samples can have competing limiting laws. For every proper
    choice of free coefficients some samples have two global fits at a
    particular held value. Uniqueness with everything free is open.
  reason: >-
    At the adjacent-count Poisson fit, all directions toward a nondegenerate
    mixing distribution have negative likelihood derivative. A diverging
    concentration reaches the required limit with at most one coefficient held.
references:
- 'Stein, G. Z., Zucchini, W. and Juritz, J. M. (1987). Parameter estimation for the Sichel distribution and its multivariate extension. Journal of the American Statistical Association. DOI: 10.1080/01621459.1987.10478520.'
key_references: [1]
examples: |
  x <- c(0, 0, 0, 1, 1, 2, 3, 3, 5, 9, 14)
  mlsichel(x, lambda = -0.5)
---

The rate $W$ has generalized inverse Gaussian density proportional
to $w^{\lambda-1}\exp(-(\chi/w+\psi w)/2)$ on the positive half-line.
Given $W$, the observation has a Poisson distribution with mean $W$.

## Details

The parameters are those of the generalized inverse Gaussian mixing
law. At index $-1/2$ this is the Poisson-inverse Gaussian family with
mean $\sqrt{\chi/\psi}$ and shape $\chi$. Numerical likelihood searches
can select a limiting distribution or return an uncertified interior
estimate. The fitted index can be weakly identified.

## Probability calculations

Conditionally on count $k$ the intensity is GIG with parameters
$(\lambda+k,\chi,\psi+2)$. The mass is the ratio of the two GIG
normalizing integrals divided by $k!$. The implementation factors the
Poisson height at the posterior log mode from the ratio, avoiding
large differences of Bessel logarithms. For the tails it compares
the log intensity with an independent log gamma variable as described
in the [Poisson-lognormal dossier](../poilog/README.md#probability-calculations).
Sampling draws the mixing intensity directly before drawing the count.

## Likelihood

With both positive coefficients free, any interior stationary point
has fitted marginal mean equal to the sample mean $\bar k$. To see
this, write $M$ and $H$ for the prior means of $W$ and $1/W$, and
$M_k,H_k$ for their conditional means given count $k$. At a stationary
point the $\psi$ and $\chi$ scores give $\overline{M_k}=M$ and
$\overline{H_k}=H$. Integrating the derivative of the log-intensity
density over the real line yields
$2\lambda+\chi H-\psi M=0$ and likewise
$2(\lambda+k)+\chi H_k-(\psi+2)M_k=0$.
Average the latter identity and subtract the former to get $M=\bar k$.
The argument also works for a held index.

The solver takes damped Newton steps in $(\lambda,\log\chi,\log\psi)$
using prior and conditional moments. With all parameters free the
starting points use the inverse Gaussian slice and two moment scales
near the gamma and inverse-gamma limits. With holds the starts use
the sample mean and a scale based on the excess variance. A proposed
interior fit must have positive definite observed information on
the free coordinates, small Newton corrections and a sufficiently
small estimate of the coefficient errors from score roundoff.

The search compares these solutions with accessible limits. It stops
following paths whose likelihood levels off below a limiting fit.
For example on data with variance at most the mean it can stop near
the Poisson limit once the log-intensity curvature exceeds 1000 and
the gap per observation falls below 0.001. An inseparable comparison
with an interior fit, or a trial above all retained candidates by
more than numerical slack, gives an unresolved outcome. No general
global optimality guarantee follows from these checks. The
[uniqueness note](../../../../../dev/research/seven-families/sichel-uniqueness.md)
gives samples with two global fits.

## Limits

At $\chi=0$ and positive index the mixing law is gamma, giving negative
binomial size $\lambda$ and probability $\psi/(\psi+2)$. At $\psi=0$
and negative index the mixing law is inverse gamma with shape
$-\lambda$ and scale $\chi/2$. In both cases convergence follows by
monotone convergence of unnormalized densities as the vanishing
coefficient decreases. At fixed nonpositive index and fixed positive
$\psi$, sending $\chi$ to zero instead gives a divergent normalizing
integral at zero with bounded mass above each positive threshold.
At fixed positive index, increasing $\chi$ tilts the gamma law toward
larger intensities, so the limiting gamma mixture wins on zero data
when only $\chi$ is free.

The inward $\psi$ derivative of the average log likelihood is
$(M-\overline{M_k})/2$. At the inverse-gamma limit with shape at
most one, the prior mean diverges while each posterior mean remains
finite. Consequently the solver only retains inverse-gamma candidates
of shape greater than one.

For a free index tending to negative infinity or a free $\psi$
tending to infinity, the intensity tends to zero in probability.
Indeed each change tilts toward smaller values. The integral above
any positive threshold divided by the integral on an interval
strictly below it tends to zero by the tilt ratio. Thus the
unrestricted all-zero likelihood approaches one without attaining it.

For positive $m$ let the mode of log intensity be $\log m$, so that
$\lambda=\psi m/2-\chi/(2m)$. With the index held increase $\chi$
and solve for $\psi$. With one of the positive coefficients held
increase the other and solve for $\lambda$. In either case the
centered density has loss
$P(e^t-1-t)+Q(e^{-t}-1+t)$, where $P=\psi m/2$ and $Q=\chi/(2m)$.
As $P+Q$ diverges the law concentrates at $m$, by convexity of the
loss and its quadratic growth near zero. For adjacent counts use
the [mixed Poisson tangent inequality](../poilog/README.md#likelihood)
at the sample mean. Other comparisons with this boundary are numerical.

## Inference

In natural coordinates the score for each observation is the
posterior mean of the mixing sufficient statistics minus their prior
mean. Negative curvature is the difference of the prior and posterior
covariances. These identities give a local accuracy check, without
establishing global concavity or interval coverage.
