---
id: hyperbolic
name: Hyperbolic
support: {type: real, lower: -inf, upper: inf, closed: [false, false]}
params:
- {name: alpha, symbol: '\alpha', role: shape, domain: '(0, inf)', simulate: 2, kind: regular}
- {name: beta, symbol: '\beta', role: skewness, domain: '(-alpha, alpha)', simulate: 0.5, kind: regular}
- {name: delta, symbol: '\delta', role: scale, domain: '(0, inf)', simulate: 1, kind: regular}
- {name: mu, symbol: '\mu', role: location, domain: '(-inf, inf)', simulate: 0, kind: regular}
r:
  density: dhyperbolic
  sampler: rhyperbolic
  control:
    alpha: Optional held positive tail parameter.
    beta: Optional held tilt with absolute value below alpha.
    delta: Optional held positive scale.
    mu: Optional held location.
    tol: Requested relative coefficient accuracy.
    iterlim: Maximum steps per solve, capped at 100000. The global search allows 128 cells per step.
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
holds: []
fit:
  method: profile-search
  certified: partial
  note: 'All-free estimates use profile bounds and isolation. The direct conditional solves are certified. Other held fits are numerical and flagged.'
existence:
  uniqueness: unknown
  statement: >-
    A nonconstant sample has bounded likelihood. A finite maximum exists if
    and only if a finite point attains or exceeds the best compatible boundary
    value. For an unrestricted fit a sample endpoint that is a median gives
    an unattained shifted exponential supremum.
  reason: >-
    Compactness of competitive modes and scales leaves only the shape boundaries.
    An isolated winning region certifies uniqueness for that sample.
  equivariance:
    group: affine
    map: {alpha: 'alpha/B', beta: 'beta/B', delta: 'B*delta', mu: 'A+B*mu'}
    evidence: Under a positive affine transformation the exponent is invariant and the density is divided by B.
  two_point:
    outcome: limit
    evidence: An endpoint of every two-level sample is a median, so a shifted exponential reaches the sharp likelihood bound.
limits:
- kind: nonexistence
  name: unbounded likelihood
  when: A diverging free alpha concentrates the density at a common observation.
  detect: Constant data with free alpha and either free beta, free mu or mu held at that observation.
  status: Unbounded
  message: likelihood is unbounded
  firmness: proved
  detect_firmness: proved
  proof: ['dev/research/evaluations/2026-12-28-hyperbolic-theory.md#additional-conditional-decisions']
  detect_proof: ['dev/research/evaluations/2026-12-28-hyperbolic-theory.md#additional-conditional-decisions']
- name: normal
  model: norm
  when: The radial argument increases without bound at finite center and positive limiting variance.
  detect: Compare the compatible normal likelihood with finite points and all other reachable limits.
  status: NormalLimit
  message: normal limit
  firmness: proved
  proof: ['dev/research/evaluations/2026-12-28-hyperbolic-theory.md#escape-classification']
  detect_firmness: numerical
- name: symmetric or asymmetric Laplace
  when: Scale tends to zero at finite shape parameters.
  detect: Optimize the limiting rates and location under the requested holds and compare likelihoods.
  status: LaplaceLimit
  message: Laplace limit
  firmness: proved
  proof: ['dev/research/evaluations/2026-12-28-hyperbolic-theory.md#escape-classification']
  detect_firmness: numerical
- name: shifted or reflected exponential
  when: The tilt ratio approaches either endpoint as the radial argument tends to zero.
  detect: A compatible endpoint median gives an exact decision. Other cases compare the fitted endpoint rate.
  status: ExponentialLimit
  message: exponential limit
  firmness: proved
  proof: ['dev/research/evaluations/2026-12-28-hyperbolic-theory.md#escape-classification']
  detect_firmness: numerical
- name: one-sided generalized inverse Gaussian of index one
  when: The tilt ratio approaches either endpoint at positive finite radial argument.
  detect: Compare the supported one-sided likelihood with the interior and other limits.
  status: GigLimit
  message: generalized inverse Gaussian limit
  firmness: proved
  proof: ['dev/research/evaluations/2026-12-28-hyperbolic-theory.md#escape-classification']
  detect_firmness: numerical
examples: |
  x <- rep(c(-17.2, -1.2, -.72, -.24, .24, .72, 1.2, 22),
           c(1, 51, 24, 24, 24, 24, 51, 1))
  mlhyperbolic(x)
  mlhyperbolic(x, delta = 1, mu = 0)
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

## Probability calculations

[The C++ implementation](dpqr.hpp) uses the scaled Bessel function
$F=z e^z K_1(z)$ with $z=\delta\gamma$. Put $C=\sqrt z$,
$\rho=\beta/\alpha$, $h=\operatorname{asinh}(y/\delta)
-\operatorname{atanh}(\rho)$ and $s=2C\sinh(h/2)$. The log density
drops by $s^2/2$ from its value at the mode. With $r=|s|$ and
$q=\sqrt{C^2+r^2/4}$, the density in $s$ is

$$
\frac{e^{-r^2/2}}{2F}
\left[(1+\operatorname{sign}(s)\rho)r+H(r)\right],
\qquad H(r)=\frac{C^4}{q(q+r/2)^2}.
$$

The first term integrates as a Rayleigh tail. Adaptive Gauss quadrature
integrates the second in $w=z e^{-|h|}$, where $-dw=H(r)\,dr$.
The quadrature tolerance is empirical. Quantiles use bracketed Newton
iterations in $r$ on the log tail or the mass near the mode. The sampler
mixes signed Rayleigh proposals with normal proposals, accepting the latter
with probability $H(r)/C$. A rejection restarts the whole mixture. The
limits of 128 quantile iterations and 1,000 proposals return NaN on
exhaustion.

The [independent reference](truth.py) integrates in observation space at
70 decimal digits. Run `just dpqr-truth hyperbolic` to reproduce the
[table](truth.json). The [C++ tests](test.cpp) also check the normal and
Laplace limits, reflection, extreme shifts and the sample distribution.

## Unrestricted likelihood

The C++ entry point `cppunivariate::hyperbolic_mle(x)` in
[`mle.hpp`](mle.hpp) fits all four parameters. With a finite sample
in a `std::vector<double> values`, the full call is

~~~cpp
const auto fit = cppunivariate::hyperbolic_mle({values.data(), values.size()});
const auto result = cppunivariate::outcome(fit);
~~~

Read `alpha`, `beta`, `delta`, `mu` and `logLik` for an estimate.
For a limit, `stop_detail` gives the model, coefficients and total log
likelihood. A shifted or reflected index-one GIG uses threshold, $v$
and $z$. An asymmetric Laplace uses location, left rate and right rate.
The other limits are normal, Laplace and shifted or reflected exponential.

The [global search](../../../../../dev/research/evaluations/2026-12-28-hyperbolic-global.md)
profiles location and inverse scale on two compact shape rectangles.
Support lines bound whole rectangles. The solver checks local uniqueness
and excludes every competing region before certifying a finite estimate.
Certificates are conditional on computed signs and special function
evaluations. The interval expressions use ordinary floating-point arithmetic.
The default `tol` is $10^{-10}$ and `maxit` is 200. The cell budget is
$128\min(\mathrm{maxit},100000)$. The result reports a budget stop,
unresolved comparison or numerical failure if it cannot finish the checks.

## Conditional likelihood calculations

The [likelihood analysis](../../../../../dev/research/evaluations/2026-12-28-hyperbolic-theory.md)
proves the score reductions and describes the normal, asymmetric Laplace,
shifted exponential and one-sided generalized inverse Gaussian limits.
The [internal solver](conditional.hpp) takes parameters in dossier order.
NaN means free. With $\delta$ held it evaluates fully held parameters
and solves the following cases uniquely whenever a finite solution exists.

- Hold $\mu$ and vary either or both of $\alpha,\beta$.
- Hold both shapes and vary $\mu$.
- Hold $\beta=0$ and vary $\alpha,\mu$.

For the joint shape solve let $A$ be the mean of $\sqrt{\delta^2+y^2}$,
$B$ the mean of $y$ and $G=A-\sqrt{\delta^2+B^2}$. The [root routines](roots.hpp)
use $\rho=B/(A+1/\alpha)$ and bisect in $w=\alpha G\in(0,1)$.
A tangent remainder retains $G$ when the data nearly coincide. With a
single shape free, use $1/\alpha$ or $|\beta|/\alpha$. The location
score decreases strictly and has an explicit bracket. The shared
iteration cap applies across both solves when fitting the symmetric
case. The final brackets are checked by score signs. Accuracy uses
$\alpha$ as the scale for both shapes and $\delta$ for location, with
a method resolution of $10^{-13}$. The [reference calculation](../../../../../dev/research/evaluations/2026-12-28-hyperbolic-theory/check.py)
solves the original scores directly at 60 digits for the test sample.

For a nonconstant sample with both shapes and scale free, a sample
endpoint that is also a median gives a proved shifted exponential
limit if location is free or held at that endpoint. Both directions
are retained when both qualify. The solver also detects constant
samples with unbounded likelihood. The same C++ entry point accepts holds
in dossier order, with NaN for each free coefficient.

## Fitting with holds

Use `mlhyperbolic(x, delta = 1)` in R or
`api.hyperbolic.fit(data, {delta: 1})` in JavaScript to hold scale at one.
Omit a coefficient to estimate it. All 16 combinations are supported.
The [held solver](held.hpp) optimizes the free shapes conditionally,
then checks local curvature, Newton corrections, the public likelihood
and the [compatible boundary models](held_limits.hpp). The
[held likelihood note](../../../../../dev/research/evaluations/2026-12-28-hyperbolic-holds.md)
details the search and the exact exceptions.

These numerical estimates have `certified = FALSE` and unknown uniqueness
(`NA` in R, `null` in JavaScript). Numerical decisions for a limit also
have `certified = FALSE`. The direct conditional results above and the
proved special cases retain their certificates. Numerical covariance
and standard errors are unavailable.
