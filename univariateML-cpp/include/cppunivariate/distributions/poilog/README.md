---
id: poilog
name: Poisson-lognormal
summary: Counts from a Poisson law whose intensity varies lognormally between observations.
support: {type: integer, lower: 0, upper: inf, closed: [true, false]}
params:
- {name: meanlog, symbol: '\mu', role: location, domain: '(-inf, inf)', simulate: 0.5, kind: regular}
- {name: sdlog, symbol: '\sigma', role: scale, domain: '[0, inf)', simulate: 0.9, kind: regular}
r:
  density: dpoilog
  sampler: rpoilog
  control:
    meanlog: Fixed mean of the log intensity, or NULL to estimate.
    sdlog: Fixed standard deviation of the log intensity, or NULL to estimate. Zero gives a Poisson law.
    tol: Relative accuracy requested for each free coefficient, with unit scale near meanlog zero.
    iterlim: Maximum iterations per profile scan and scalar solve, capped at 100000.
log_density: 'Piecewise((x*meanlog-exp(meanlog),Eq(sdlog,0)), (log(Integral(exp((x-1)*log(z)-z-((log(z)-meanlog)/sdlog)**2/2),(z,0,oo))) - log(2*pi)/2 - log(sdlog),True)) - loggamma(x+1)'
inference_numeric:
- regime: interior and Poisson boundary
  condition: 'Finite meanlog and nonnegative sdlog, with any free subset.'
  available: false
  reason: 'Numerical covariance is unvalidated. A free sdlog at zero gives a singular score.'
  classification: 'univariateML-cpp/include/cppunivariate/distributions/poilog/README.md#inference'
regularity:
- regime: Poisson boundary
  when: 'free(sdlog) && sdlog == 0'
  reason: 'The distribution depends on the variance and the standard deviation score vanishes at zero.'
  source: 'univariateML-cpp/include/cppunivariate/distributions/poilog/README.md#inference'
classification: specialist
classification_reason: Poisson-lognormal sampling is used for ecological abundance counts.
group: Poisson, binomial and negative binomial
construction: [compounding]
areas: [counts and ecology]
aliases: [PLN]
relations:
  mixture_of:
  - family: pois
    at: {lambda: mix}
    mixed: lambda
    mixing:
      family: lnorm
      at: {meanlog: meanlog, sdlog: sdlog}
    when: sdlog > 0
holds: []
fit:
  method: profile-search
  certified: 'partial'
  note: >-
    The fixed-sdlog mean score is monotone. A constant or adjacent sample
    with free meanlog and sdlog selects the Poisson member. Other free-scale
    fits use a numerical profile scan and report unknown global optimality.
limits:
- model: pois
  name: zero point mass
  when: 'The log intensity moves to negative infinity at fixed scale.'
  detect: All counts equal zero and meanlog is free.
  message: unattained point-mass supremum
  status: ZeroLimit
  firmness: proved
  detect_firmness: proved
  proof: ['univariateML-cpp/include/cppunivariate/distributions/poilog/README.md#zero-counts']
  detect_proof: ['univariateML-cpp/include/cppunivariate/distributions/poilog/README.md#zero-counts']
- kind: nonexistence
  name: finite unattained supremum
  when: The standard deviation diverges at fixed meanlog.
  detect: All counts equal zero, meanlog exceeds log(log(2)) and only sdlog is free.
  fixed: [meanlog]
  message: supremum is not attained
  status: Unattained
  firmness: proved
  detect_firmness: proved
  proof: ['univariateML-cpp/include/cppunivariate/distributions/poilog/README.md#zero-counts']
  detect_proof: ['univariateML-cpp/include/cppunivariate/distributions/poilog/README.md#zero-counts']
existence:
  uniqueness: unknown
  statement: >-
    For data containing any positive count, a finite maximum exists including
    the Poisson member at zero scale. With fixed scale it is unique. A
    positive sample confined to one or two adjacent counts has its unrestricted
    maximum at the Poisson member. All-zero observations require a separate test.
  reason: >-
    Each positive count rules out diverging scale and either diverging meanlog
    at bounded scale. Convolution with the Gaussian gives a strictly concave
    log probability in meanlog. With meanlog held, some samples have two global
    fits at a particular held value. Uniqueness with both coefficients free is open.
examples: |
  x <- c(0, 0, 0, 1, 1, 2, 3, 3, 5, 9, 14)
  mlpoilog(x)
  mlpoilog(x, sdlog = 0.8)
---

Let $T$ be normal with mean $\mu$ and standard deviation $\sigma$.
Conditional on $T$, the count has Poisson mean $\exp(T)$.
The marginal mean is $m=\exp(\mu+\sigma^2/2)$ and the variance is
$m+m^2(\exp(\sigma^2)-1)$. The fitted marginal mean can differ from
the sample mean.

## Details

At fixed scale the log likelihood is strictly concave in the log
intensity mean. With both coefficients free, a numerical search compares
local maxima of the scale profile with the Poisson member at zero.
The search can miss further maxima. Such fits carry an uncertified flag.

## Probability calculations

Write $X=\log(\mathrm{rate})$. For count $k$ the joint integrand per
unit log intensity is proportional to
$\exp(kX-e^X-(X-\mu)^2/(2\sigma^2))$. Its unique mode solves
$t+\sigma^2 e^t=\mu+k\sigma^2$. The program solves for the Lambert
function in log coordinates or directly for the offset from $\log k$
when $k\sigma^2$ is large. In either direction $d$ from the mode the
loss equals $d^2/(2\sigma^2)+e^t(\exp(d)-1-d)$. The two half integrals
use Gauss-Legendre panels scaled by curvature and the density at the
mode. These are numerical approximations.

Two findings from before the fitter was written may save time. A 40-node
Gauss-Hermite rule centred at the mode stalls at errors of about
$2$ to $4\times10^{-10}$ in the log pmf for small $k$ and moderate or large
$\sigma$. A plain trapezoid rule reached $10^{-15}$ with 80 to 160 points in
all five tested cases. For checking fits, `poilogMLE` is an independent
reference with about six digits. `PLNmodels` maximizes a variational lower
bound, so it is not a reference for the maximum likelihood estimate.

For $n=\lfloor q\rfloor+1$ take an independent
$Y=\log(\mathrm{Gamma}(n,1))$. Then $P(K>q)=P(X>Y)$. This identity
also gives the Sichel tails. When the mode of $X$ is left of the mode
of $Y$, let $t$ maximize $f_X(t)f_Y(t)$. Split the probability into
$P(X>t)P(Y<t)$, the integral of $f_X(x)F_Y(x)$ to the left of $t$,
and the integral of $f_Y(y)(1-F_X(y))$ to its right. Factoring out
the product of the two densities leaves just outward tail integrals
relative to their endpoint heights. When the modes reverse, exchange
the roles of $X$ and $Y$. This computes very small probabilities
directly without summing over the infinite count support.

## Likelihood

For $k>0$, integration of the conditional mass over all log rates
gives $1/k$. Hence $p_k\leq1/(k\sigma\sqrt{2\pi})$ uniformly in
$\mu$. At bounded scale, divergence of the location in either direction
also forces $p_k$ to zero by dominated convergence. This proves
attainment with any positive observation. For fixed positive scale the
normal convolution preserves log concavity. Analyticity and decay in
at least one direction exclude a flat segment. At zero scale the
Poisson log likelihood in $\mu$ has strictly negative curvature.

For a sample on $\{k,k+1\}$ with positive mean $m$, consider the
directional derivative from the Poisson law of mean $m$ toward a
Poisson law of mean $u$. Per observation, it equals
$\exp(m-u)(u/m)^k(1-b+bu/m)-1$ for fraction $b$ at the higher count.
The expression before subtracting one is log concave and uniquely
maximal at $m$. Integrating the inequality over any mixing distribution
and applying the tangent bound for the logarithm proves that the fitted
Poisson dominates every mixed Poisson. This includes constant samples.

For free scale the search takes doubling steps, starting from zero
and $\min(1/8,1/\sqrt{\bar x})$, and refines detected downward score
crossings. The [uniqueness note](../../../../../dev/research/seven-families/poilog-uniqueness.md)
proves a tie at a held log mean. The search stops at the positive-count likelihood bound above,
tightened by the zero-count bound at fixed location. Mean solves and profile
roots require sign checks near the fitted coefficients. Between
sampled scales narrow peaks can remain undetected. No claim of global
certification rests on this scan.

## Zero counts

With free meanlog, moving it to negative infinity gives a zero point
mass, impossible at any finite coefficients. With meanlog held, pair
the normal draws at opposite signs. The resulting conditional zero
probability at offset $a\geq0$ equals
$(\exp(-e^{\mu+a})+\exp(-e^{\mu-a}))/2$. For $a>0$ its derivative
has the sign of $e^\mu\sinh(a)/a-1$, which increases through at most
one zero. The supremum is the larger of $\exp(-e^\mu)$ and $1/2$.
The former is attained at zero scale, the latter approached at infinite
scale by dominated convergence.

## Inference

In $h=\sigma^2/2$, the heat equation gives
$\partial_h p_k=\partial_\mu^2 p_k$. Thus at the Poisson fit the
profile derivative in $h$ is $n(v-\bar x)$ for variance $v$ with
divisor $n$. This is a local diagnostic. The score in $\sigma$
vanishes at zero. Interior likelihood derivatives use Gaussian moments
or equivalent derivatives of the Poisson mass under the integral.
These identities do not validate an interval procedure.
