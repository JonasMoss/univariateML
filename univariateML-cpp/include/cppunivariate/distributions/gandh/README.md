---
id: gandh
name: Tukey g-and-h
summary: A normal quantile transformation with skewness and power tails.
support: {type: real, lower: "if (h > 0) -Inf else if (g > 0) mu - sigma/g else -Inf", upper: "if (h > 0) Inf else if (g < 0) mu - sigma/g else Inf", closed: [true, true], endpoint_log_density: {lower: "-Inf", upper: "-Inf"}}
params:
- {name: mu, symbol: '\mu', role: location, domain: '(-inf, inf)', simulate: 0, kind: regular}
- {name: sigma, symbol: '\sigma', role: scale, domain: '(0, inf)', simulate: 1, kind: regular}
- {name: g, symbol: 'g', role: skewness, domain: '(-inf, inf)', simulate: 0.35, kind: regular}
- {name: h, symbol: 'h', role: shape, domain: '[0, inf)', simulate: 0.2, kind: regular}
r:
  density: dgandh
  sampler: rgandh
  control:
    mu: Optional held median.
    sigma: Optional held positive scale.
    g: Optional held skew parameter. Positive values give right skew.
    h: Optional held nonnegative tail parameter.
    tol: Requested relative coefficient accuracy.
    iterlim: Maximum Newton updates per start, capped at 100000.
select: {default: false, reason: 'The unrestricted likelihood is unbounded for every sample.'}
fit_args: {g: 0.35, h: 0.2}
log_density: '-log(sigma)-log(2*pi)/2-(1+h)*z**2/2-log(exp(g*z)+h*z**2*exprel(g*z))'
inference_numeric:
- regime: conditional fits
  condition: Any free subset with a finite estimate.
  available: false
  reason: Conditional information and numerical covariance have not been validated.
  classification: 'univariateML-cpp/include/cppunivariate/distributions/gandh/README.md#inference'
regularity:
- regime: tail boundary
  when: "free(h) && h == 0"
  reason: The fitted tail coefficient is on its lower boundary.
  source: 'univariateML-cpp/include/cppunivariate/distributions/gandh/README.md#inference'
classification: specialist
classification_reason: The transformation separates skewness from heavy tail behaviour in risk models.
group: skewed and robust location-scale
construction: [transformation, location-scale]
areas: [actuarial, finance]
relations: {}
holds:
- {held: [], status: no-mle, reason: 'The Tukey g-and-h likelihood is unbounded.'}
- {held: [g], status: no-mle, reason: 'The Tukey g-and-h likelihood is unbounded.'}
- {held: [h], status: no-mle, reason: 'The Tukey g-and-h likelihood is unbounded.'}
- {held: [sigma], status: no-mle, reason: 'The Tukey g-and-h likelihood is unbounded.'}
- {held: [mu], status: no-mle, reason: 'The Tukey g-and-h likelihood is unbounded.'}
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
    Free skewness together with two other free coefficients suffices.
    Further tests include repeated extremes and heavy-tail collapse.
  firmness: proved
  detect_firmness: proved
  proof: ['univariateML-cpp/include/cppunivariate/distributions/gandh/README.md#likelihood-spikes']
  detect_proof: ['univariateML-cpp/include/cppunivariate/distributions/gandh/README.md#likelihood-spikes']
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
  mlgandh(x, g = 0.35, h = 0.2)
  mlgandh(x, g = 0, h = 0)
---

The Tukey g-and-h distribution transforms a standard normal variate to model
asymmetry and tail weight. Its location is the median and its scale is
the derivative of the transformation at the median.

## Details

Hold both shapes to fit location and scale. Estimating three or four
coefficients gives an unbounded likelihood for every nonempty sample.
At zero tail weight, nonzero skew gives a translated or reflected
lognormal with zero density at the finite support endpoint.

Both shapes zero give the normal family. Otherwise the solver compares
fits from sample quantiles and the symmetric shape, including the
zero-tail boundary when available. It differentiates the inverse
transformation implicitly. A successful numerical estimate has passed
local accuracy checks. The global optimum and its uniqueness can
remain unknown. An unresolved comparison or unsuccessful solve stops
the fit.

## Probability calculations

For standard normal $Z$ use
$X=\mu+\sigma T(Z)$ with
$T(z)=z\,\operatorname{exprel}(gz)\exp(hz^2/2)$.
Here $\operatorname{exprel}(v)=(\exp(v)-1)/v$ equals one at zero.
The derivative $\exp(hz^2/2)(\exp(gz)+hz^2\operatorname{exprel}(gz))$
is strictly positive. At $h=0$ the inverse uses a logarithm. Otherwise
a bracketed solve in log absolute normal radius retains both log tails.

## Likelihood spikes

With free scale and tail and the median at a datum, set $\sigma=e^{-t}$
and $h=t$ with fixed $g$. Each median hit gains $t$ in log density.
At each other datum the absolute normal coordinate tends to $\sqrt 2$
and the Jacobian in data units is of order $t$. Each loss is only
$\log t+O(1)$. If $h$ is held but median, scale and skew are free, use
the sample minimum as median, $\sigma=e^{-t}$ and $g=t$. The nonzero
normal coordinates tend to one and the same comparison applies.

At $h=0$ and $|g|=t$ the point $z=-g$ has density proportional to
$e^{t^2/2}/\sigma$. With free median put this point at the sample
extreme next to the finite endpoint. With fixed median and free
scale choose a nonzero extreme displacement $d$ and set
$g=-\operatorname{sign}(d)t$ and
$\sigma=t|d|/(1-e^{-t^2})$. The other observations cost at most
$O(\log t)$ each. For a constant sample at the median shrink scale.
These arguments also cover free $h$ by choosing zero.

For fixed $h>0$ and $g=t$ put $z=-2\log(t)/t$ at the minimum.
With free median and held scale each of the $m$ repeated minima gains
$2\log t-O(\log\log t)$ and the rest lose $\log t+O(1)$ each.
Thus $3m>n$ suffices. Reflection handles the maximum. For held median
and free scale, align the same normal coordinate with a nonzero
extreme displacement by taking scale of order $t$. Each hit then gains
$\log t-O(\log\log t)$, so $2m>n$ suffices.

With held $g,h$ and $h>0$, take scale $e^{-t}$ at a feasible median
hit. Other normal radii are $\sqrt{2t/h}+O(1)$, costing $t/h+o(t)$
in log density each. Therefore $mh>n-m$ suffices. At equality any
residual on the side with $gz>0$ gives a positive term of order
$\sqrt{t}$, since $z^2/2=t/h-gz/h+O(1)$. The Jacobian costs only
$O(\log t)$. For $g=0$, solving $|x-\mu|=e^{-t}|z|e^{hz^2/2}$
instead gives a net correction $(1/h-1)\log|z|+O(1)$ per nonzero
residual. Thus equality with $g=0$ and $h<1$ also diverges.

For held median and free scale and skew, take $|g|=t$ and
$\sigma=e^{-t}$ with the sign favouring the more numerous side.
The corresponding observations cost $O(\log t)$ each as above.
Only the smaller group costs $t/h+o(t)$ per observation, so
$mh$ greater than its size suffices.

## Inference

When a free h equals zero the parameter space excludes negative
perturbations. Ordinary two-sided normal inference need not apply.
The fitted model supplies no numerical covariance estimate.

## Validation

[The independent probability calculation](truth.py) bisects directly in
the normal coordinate and uses mpmath for both tails. The substitution
through the strictly increasing transformation integrates the density
to one. The generator checks the Jacobian by differentiating the CDF.
[The likelihood oracle](spec.py) supplies implicit derivatives for the
50-digit local Newton reference on the [frozen sample](golden.json)
with $g=0.35$ and $h=0.2$ held. Its separate eight-start numerical comparison
found no improvement beyond floating-point error. The [C++ tests](test.cpp)
exercise all sixteen hold patterns, including fixed evaluation, on
that sample. They also check reflection, scale and location changes,
the exact normal case and a vanishing tail parameter at the finite lognormal endpoint.

The fitter accepts a local candidate after two consecutive small
undamped Newton corrections and a score check. At zero tail weight
a negative one-sided score removes that coordinate from the curvature
test. A better visited point without a resolved maximum stops the fit.
The search can miss other peaks and limits.
