---
id: hyperbolic
name: Hyperbolic
stage: dpqr
support: {type: real, lower: -inf, upper: inf, closed: [false, false]}
params:
- {name: alpha, symbol: '\alpha', role: shape, domain: '(0, inf)', simulate: 2, kind: regular}
- {name: beta, symbol: '\beta', role: skewness, domain: '(-alpha, alpha)', simulate: 0.5, kind: regular}
- {name: delta, symbol: '\delta', role: scale, domain: '(0, inf)', simulate: 1, kind: regular}
- {name: mu, symbol: '\mu', role: location, domain: '(-inf, inf)', simulate: 0, kind: regular}
r:
  density: dhyperbolic
  sampler: rhyperbolic
log_density: 'log(sqrt((alpha-beta)*(alpha+beta))/(2*alpha*delta)) - log(besselk(1,delta*sqrt((alpha-beta)*(alpha+beta)))) - alpha*sqrt(delta**2+(x-mu)**2) + beta*(x-mu)'
inference_numeric:
- regime: finite interior
  condition: 'Finite coefficients with alpha > abs(beta) and delta > 0.'
  available: false
  reason: 'Numerical covariance has not been implemented or validated.'
  classification: 'dev/research/evaluations/2026-12-28-hyperbolic-theory.md#density-and-scores'
regularity: []
summary: A smooth log-concave density with distinct exponential decay rates in the two tails.
classification: specialist
classification_reason: The hyperbolic family models asymmetric returns and log particle sizes.
group: normal convolutions
construction: [compounding]
areas: [finance]
relations: {}
references:
- 'Barndorff-Nielsen, O. (1977). Exponentially decreasing distributions for the logarithm of particle size. Proceedings of the Royal Society of London A, 353, 401–419.'
key_references: [1]
---

The classical hyperbolic distribution is the $\lambda=1$ member of the
generalized hyperbolic family. With $y=x-\mu$ and
$\gamma=\sqrt{\alpha^2-\beta^2}$ its density is

$$
f(x)=\frac{\gamma}{2\alpha\delta K_1(\delta\gamma)}
\exp\{\beta y-\alpha\sqrt{\delta^2+y^2}\}.
$$

Here $K_1$ is the modified Bessel function of the second kind. The parameters
satisfy $\alpha>|\beta|$ and $\delta>0$. The left and right tail rates are
$\alpha+\beta$ and $\alpha-\beta$, respectively.

## Details

The mode is $\mu+\delta\beta/\gamma$. Reflection about $\mu$ negates
$\beta$. Under $X\mapsto A+B X$ for $B>0$, the coefficients become
$(\alpha/B,\beta/B,B\delta,A+B\mu)$.

For a normal mixture representation, let $W$ have density proportional to
$\exp\{-(\delta^2/w+\gamma^2 w)/2\}$ on $w>0$. Then
$X\mid W=w$ is normal with mean $\mu+\beta w$ and variance $w$. The
[normal inverse Gaussian](../nig/README.md) uses a different mixing law.

At fixed $\alpha,\beta,\mu$, as $\delta$ decreases to zero,
$zK_1(z)\to1$ gives the asymmetric Laplace density
$\gamma^2\exp\{\beta y-\alpha|y|\}/(2\alpha)$. With $\beta=0$ the
limit is [Laplace](../laplace/README.md) with scale $1/\alpha$.
