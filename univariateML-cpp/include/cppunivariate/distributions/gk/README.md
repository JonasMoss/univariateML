---
id: gk
name: g-and-k
summary: A four-parameter normal transformation with polynomial growth in the normal quantile.
support: {type: real, lower: -inf, upper: inf, closed: [false, false]}
params:
- {name: mu, symbol: '\mu', role: location, domain: '(-inf, inf)', simulate: 0, kind: regular}
- {name: sigma, symbol: '\sigma', role: scale, domain: '(0, inf)', simulate: 1, kind: regular}
- {name: g, symbol: 'g', role: skewness, domain: '(-inf, inf)', simulate: 0.35, kind: regular}
- {name: k, symbol: 'k', role: shape, domain: '[0, inf)', simulate: 0.2, kind: regular}
r:
  density: dgk
  sampler: rgk
  control:
    mu: Optional held median.
    sigma: Optional held positive scale.
    g: Optional held skew parameter. Positive values give right skew.
    k: Optional held nonnegative tail parameter.
    tol: Requested relative coefficient accuracy.
    iterlim: Maximum Newton updates per start, capped at 100000.
fit_args: {k: 0.2}
log_density: '-log(sigma)-log(2*pi)/2-z**2/2-k*log(1+z**2)-log((1+4*tanh(g*z/2)/5)*(1+2*k*z**2/(1+z**2))+2*g*z*(1-tanh(g*z/2)**2)/5)'
inference_numeric:
- regime: conditional fits
  condition: Any free subset with a finite estimate.
  available: false
  reason: Conditional information and numerical covariance have not been validated.
  classification: 'univariateML-cpp/include/cppunivariate/distributions/gk/README.md#inference'
regularity:
- regime: tail boundary
  when: "free(k) && k == 0"
  reason: The fitted tail coefficient is on its lower boundary.
  source: 'univariateML-cpp/include/cppunivariate/distributions/gk/README.md#inference'
classification: specialist
classification_reason: Simulation studies use this model to vary skewness and tail weight separately.
group: skewed and robust location-scale
construction: [transformation, location-scale]
areas: [robust modelling, teaching]
relations: {}
holds:
- {held: [], status: no-mle, reason: 'The g-and-k likelihood is unbounded.'}
- {held: [g], status: no-mle, reason: 'The g-and-k likelihood is unbounded.'}
fit:
  method: multistart
  certified: partial
  note: >-
    The normal subfamily uses its exact fit. Other conditional fits
    require positive local curvature and small Newton corrections.
    Global optimality and uniqueness are then undetermined.
limits:
- kind: nonexistence
  name: unbounded likelihood
  status: Unbounded
  message: likelihood is unbounded
  when: The transformation concentrates density at one or more observations
  detect: >-
    Free scale and tail suffice if location is free or equals a datum.
    A constant sample at a freely scalable median also permits collapse.
  firmness: proved
  detect_firmness: proved
  proof: ['univariateML-cpp/include/cppunivariate/distributions/gk/README.md#likelihood-spikes']
  detect_proof: ['univariateML-cpp/include/cppunivariate/distributions/gk/README.md#likelihood-spikes']
- kind: nonexistence
  name: finite unattained supremum
  status: Unattained
  message: supremum is not attained
  when: The skew tends to infinity and the normal coordinate tends to zero
  detect: Constant observations with free location and skew but held scale
  firmness: proved
  detect_firmness: proved
  proof: ['univariateML-cpp/include/cppunivariate/distributions/gk/README.md#likelihood-spikes']
  detect_proof: ['univariateML-cpp/include/cppunivariate/distributions/gk/README.md#likelihood-spikes']
existence:
  uniqueness: unknown
  statement: >-
    The all-free likelihood is unbounded for every nonempty sample.
    With both shapes held at zero, the normal fit is unique when attained.
    Conditional fits outside this case can have competing maxima.
  reason: Scale collapse can concentrate density at an observation while the tail parameter diverges.
  equivariance:
    group: affine
    map: {mu: 'A+B*mu', sigma: 'B*sigma'}
    evidence: Positive affine transformations preserve the standardized observations.
examples: |
  x <- c(-3, -1, 0, 0.25, 1, 2, 6)
  mlgk(x, g = 0.35, k = 0.2)
  mlgk(x, g = 0, k = 0)
---

The g-and-k distribution transforms a standard normal variate to model
asymmetry and tail weight. Its location is the median and its scale is
the derivative of the transformation at the median.

## Details

The model uses the conventional constant 0.8 and the branch with
nonnegative tail weight. Hold the tail weight to fit location, scale
and skewness. Estimating location, scale and tail weight together
gives an unbounded likelihood for every nonempty sample.

Both shapes zero give the normal family. Otherwise the solver compares
fits from sample quantiles and the symmetric shape, including the
zero-tail boundary when available. For pronounced skew it also matches
the narrow shoulder of the zero-tail transformation to the sample
octile on the compressed side. With the tail weight held, a small
sample can have its maximum at a skew of order one hundred, where one
observation sits in the narrow interval of high density. The solver
therefore also starts from the best such placement. If the likelihood at a
skew of a million is higher still, the fit is unresolved. It differentiates the inverse
transformation implicitly. A successful numerical estimate has passed
local accuracy checks. The global optimum and its uniqueness can
remain unknown. An unresolved comparison or unsuccessful solve stops
the fit.

## Probability calculations

For standard normal $Z$ use
$X=\mu+\sigma Z(1+0.8\tanh(gZ/2))(1+Z^2)^k$.
The choice $k\ge0$ gives a rectangular parameter domain with a
strictly increasing transform for every skewness. Indeed, after dividing
the derivative by $\sigma(1+z^2)^k$ it is at least
$1+0.8(\tanh t+t\operatorname{sech}^2 t)$ with $t=gz/2$.
The bracket has maximum absolute value $a$ at $|t|=a$, where
$a\tanh a=1$. Since $1.25\tanh(1.25)>1$, this lower bound is
strictly positive. Some negative exponents are monotone at particular
skews. They lie outside this branch. Inversion uses a bracketed solve
in log absolute normal radius.

## Likelihood spikes

With free scale and tail put the median at any datum and set
$\sigma=e^{-t}$ and $k=t$ with fixed $g$. Each median hit gains $t$
in log density. At any other datum the absolute normal coordinate
tends to $\sqrt{e-1}$ and the derivative in data units is of order
$t$. Each loss is only $\log t+O(1)$. The likelihood therefore
diverges. The same construction works if the held median equals a
datum. Constant data at the median allow scale collapse for any
fixed shape values.

With constant data and held scale but free median and skew, the
derivative bound above implies a density upper bound of
$1/(\sqrt{2\pi}\sigma(1-0.8a))$. Equality requires $z=0$ for the
normal density, where the standardized derivative is one. The bound
is approached by taking $g$ to infinity and adjusting the median to
make $z=-2a/g$ at the common observation. No finite fit attains it.

## Inference

When a free k equals zero the parameter space excludes negative
perturbations. Ordinary two-sided normal inference need not apply.
The fitted model supplies no numerical covariance estimate.

## Validation

[The independent probability calculation](truth.py) bisects directly in
the normal coordinate and uses mpmath for both tails. The substitution
through the strictly increasing transformation integrates the density
to one. The generator checks the Jacobian by differentiating the CDF.
[The likelihood oracle](spec.py) supplies implicit derivatives for the
50-digit local Newton reference on the [frozen sample](golden.json)
with $k=0.2$ held. Its separate eight-start numerical comparison
found no improvement beyond floating-point error. The [C++ tests](test.cpp)
exercise all sixteen hold patterns, including fixed evaluation, on
that sample. They also check reflection, scale and location changes,
the exact normal case and multiple numerical peaks.

The fitter accepts a local candidate after two consecutive small
undamped Newton corrections and a score check. At zero tail weight
a negative one-sided score removes that coordinate from the curvature
test. A better visited point without a resolved maximum stops the fit.
The search can miss other peaks and limits, including the discontinuous-density limit as the skew diverges.
