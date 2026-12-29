---
id: gig
name: Generalized inverse Gaussian
summary: A positive law with exponential decay in both the observation and its reciprocal.
holds: []
regularity: []
support: {type: real, lower: 0, upper: inf, closed: [false, false]}
params:
- {name: lambda, symbol: '\lambda', role: shape, domain: '(-inf, inf)', simulate: 0.5, kind: regular}
- {name: chi, symbol: '\chi', role: scale, domain: '(0, inf)', simulate: 1, kind: regular}
- {name: psi, symbol: '\psi', role: rate, domain: '(0, inf)', simulate: 1, kind: regular}
r:
  density: dgig
  sampler: rgig
  control:
    lambda: Real index to hold fixed, or NULL to estimate.
    chi: Positive coefficient of the reciprocal term to hold fixed, or NULL to estimate.
    psi: Positive coefficient of the linear term to hold fixed, or NULL to estimate.
    tol: Requested relative coefficient accuracy with unit absolute scale near index zero.
    iterlim: Maximum steps per solve, capped at 100000.
log_density: 'lambda*(log(psi)-log(chi))/2 - log(2*besselk(lambda,sqrt(chi*psi))) + (lambda-1)*log(x) - (chi/x+psi*x)/2'
inference_numeric:
- regime: finite interior
  condition: 'Finite lambda, positive chi and psi and any nonempty free subset.'
  available: false
  reason: 'Numerical covariance has not been validated for inference.'
  classification: 'dev/research/evaluations/2026-12-28-gig.md#interior-inference'
classification: specialist
classification_reason: The generalized inverse Gaussian serves as a mixing law for generalized hyperbolic returns and count models.
group: gamma and Weibull
construction: [generalisation]
areas: [finance, actuarial]
relations: {}
fit:
  method: convex-solve
  certified: 'yes'
  note: >-
    The likelihood is strictly concave in every free subset. The inward scores
    on the two possible finite boundaries decide attainment. A damped Newton
    solve uses the covariance of the sufficient statistics for curvature.
limits:
- name: unbounded concentration
  kind: nonexistence
  status: Unbounded
  message: likelihood is unbounded
  when: Diverging log-scale curvature concentrates the density at the common observation.
  detect: The sample is constant and at least two parameters are free.
  firmness: proved
  detect_firmness: proved
  proof: ['dev/research/evaluations/2026-12-28-gig.md#escape-classification']
  detect_proof: ['dev/research/evaluations/2026-12-28-gig.md#escape-classification']
- model: gamma
  name: gamma
  status: GammaLimit
  message: gamma limit
  when: '$\chi\to 0$ with $\lambda>0$ and $\psi>0$ gives shape $\lambda$ and scale $2/\psi$.'
  detect: 'The reciprocal coefficient is free and the fitted gamma has shape $k>1$ and rate $b$ with $b/(k-1)\leq \overline{1/x}$.'
  firmness: proved
  detect_firmness: proved
  proof: ['dev/research/evaluations/2026-12-28-gig.md#escape-classification']
  detect_proof: ['dev/research/evaluations/2026-12-28-gig.md#inward-scores']
- model: invgamma
  name: inverse gamma
  status: InvGammaLimit
  message: inverse gamma limit
  when: '$\psi\to 0$ with $\lambda<0$ and $\chi>0$ gives inverse gamma parameters $-\lambda$ and $\chi/2$.'
  detect: 'The linear coefficient is free and the gamma fit to the reciprocals has shape $k>1$ and rate $b$ with $b/(k-1)\leq \bar x$.'
  firmness: proved
  detect_firmness: proved
  proof: ['dev/research/evaluations/2026-12-28-gig.md#escape-classification']
  detect_proof: ['dev/research/evaluations/2026-12-28-gig.md#inward-scores']
existence:
  uniqueness: proved
  statement: >-
    Constant positive observations give an unbounded likelihood when at least
    two parameters are free. Otherwise there is a unique finite maximum
    unless a compatible gamma or inverse gamma boundary has a nonpositive
    inward score. This includes equality. Holding all three parameters
    gives direct evaluation.
  reason: >-
    Strict concavity follows from linear independence of the sufficient
    statistics and the constant function. The two integrable boundaries
    exhaust possible escapes with competitive likelihood on nonconstant data.
references:
- 'Jørgensen, B. (1982). Statistical Properties of the Generalized Inverse Gaussian Distribution. Springer.'
key_references: [1]
examples: |
  x <- c(0.25, 0.5, 1, 2, 4)
  mlgig(x)
  mlgig(x, lambda = -0.5)
---

The generalized inverse Gaussian density is proportional to
$x^{\lambda-1}\exp\{-(\chi/x+\psi x)/2\}$ for $x>0$.

## Details

At $\lambda=-1/2$ this is an inverse Gaussian with mean
$\sqrt{\chi/\psi}$ and shape $\chi$. Reciprocation negates $\lambda$
and exchanges $\chi$ and $\psi$. Multiplication by a positive factor
$c$ takes $(\lambda,\chi,\psi)$ to $(\lambda,c\chi,\psi/c)$.

The fit matches the sample and model means of the sufficient statistics
for the free coefficients. A gamma or inverse gamma limit reports the
limiting coefficients and log likelihood. A numerically ambiguous boundary
comparison can leave the fit unresolved.

The [gamma face analysis](../../../../../dev/research/evaluations/2026-12-29-gig-faces.md)
classifies the probability limits for each choice of held coefficients.
At a gamma or inverse gamma truth the ideal fit selects that face with
limiting probability zero through shape one, $1-1/p$ at shape $1<p<2$,
and one half from shape two onward. At two the inward rate has a
logarithmic correction. Finite samples can differ substantially.

## Probability calculations

For $Y=\log X$ the mode is
$m=\tfrac12\log(\chi/\psi)+\operatorname{asinh}(\lambda/\sqrt{\chi\psi})$.
Writing $P=\psi e^m/2$ and $M=\chi e^{-m}/2$, the loss at $m+t$ is
$D(t)=P(e^t-1-t)+M(e^{-t}-1+t)$. Integrating the density relative to its
peak avoids evaluating an underflowed Bessel function. The outward tail
uses the same calculation relative to the endpoint height. Quantiles
invert these log tails with a bracketed Newton iteration. If the
iteration continues past ten steps, every second step bisects the
bracket. On very broad laws this prevents a long sequence of steps
that each move by only one log unit.

On each side choose a width $w$ with $D(\pm w)\ge 1$. Convexity bounds
the relative density by one up to $w$ and by $\exp(-|t|/w)$ beyond it.
The sampler uses independent rejection draws from these two envelopes,
with side probabilities proportional to the widths.

### Broad-law quantile check

For [#156](https://github.com/JonasMoss/univariateML/issues/156) set
$\chi=\psi=z$, $\lambda=-z$ and $t=z/(2x)$. Substitution gives
$$
 F(x)=\frac{\int_t^\infty u^{z-1}\exp(-u-z^2/(4u))\,du}
 {2 K_z(z)(z/2)^z}.
$$
The numerator lies between $\exp(-z^2/(4t))\Gamma(z,t)$ and
$\Gamma(z,t)$. At the four [test points](test.cpp) $t>6$ and
$z<10^{-60}$. The following independent mpmath calculation reproduces
the lower quantiles. Reciprocation gives the opposite tail at order $z$.

~~~python
import mpmath as m
m.mp.dps = 72
p = m.mpf(1.6427283930225955e-7)
for z in map(m.mpf, [9.260541887984375e-61, 1e-120, 1e-215, 1e-295]):
    c = p * 2 * m.besselk(z, z) * (z/2)**z
    t = m.findroot(lambda u: m.log(m.gammainc(z, u, m.inf)/c), (5, 11))
    assert t > 6
    print(m.nstr(z/(2*t), 20))
~~~
