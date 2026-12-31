---
id: pareto2
inference_numeric:
  - regime: primary interior
    available: true
    condition: "finite shape > 0, scale > 0 and min; min held; shape and/or scale free"
    classification: "dev/roadmap/2026-10-30-inference-and-dqm.md#moving-support"
regularity:
  - regime: free endpoint
    when: "free(min)"
    affects: [min]
    reason: "refits never pass the observed extreme, so the percentile interval excludes the true endpoint almost surely"
    source: "dev/research/asymptotics-coverage/coverage.csv"
name: Pareto type II
support: {type: real, lower: "min", upper: "inf", closed: [true, false], endpoint_log_density: {lower: "log(shape) - log(scale)"}}
params:
- name: shape
  symbol: '\alpha'
  role: shape
  domain: (0, inf)
  simulate: 1
  kind: regular
- name: scale
  symbol: '\sigma'
  role: scale
  domain: (0, inf)
  simulate: 1
  kind: regular
- name: min
  symbol: '\mu'
  role: lower endpoint
  domain: (-inf, inf)
  simulate: 0
  advice: 'The fully free likelihood is unbounded. Omitting min is not supported. Supply a finite threshold to hold it or NULL to estimate it.'
  kind: threshold
r:
  density: dpareto2
  sampler: rpareto2
  control:
    min: Known finite lower endpoint.
    tol: Requested relative accuracy of every free coefficient.
    iterlim: "Work limit per solve: 1 * min(iterlim, 100000) solver iterations; per certificate: 128 * min(iterlim, 100000) certificate evaluations."
    shape: Known positive finite coefficient; NULL estimates it.
    scale: Known positive finite coefficient; NULL estimates it.
log_density: log((1/scale)) + log(shape) - (shape + 1)*log(1 + (1/scale)*(x-min))
limits:
- when: The shape $\alpha$ and scale $\sigma$ tend to infinity with $\alpha/\sigma$ fixed at a positive rate.
  firmness: proved
  detect: With threshold held and both other coefficients free, the certified profile bound excludes improvement over the best shifted exponential greater than $10^{-8}n$ log-likelihood units.
  status: ExponentialLimit
  name: shifted exp; subtract min before fitting
  detect_firmness: numerical
  proof: ["UnivariateML.Transfer.ParetoII.face_path"]
  detect_proof: ["univariateML-cpp/include/cppunivariate/distributions/pareto2/README.md#details"]
  fixed: [min]
- name: critical scale collapse
  status: Unattained
  message: 'finite unattained supremum'
  fixed: [shape]
  when: 'The scale decreases to zero and the threshold gap stays at its density-maximizing ratio to scale.'
  detect: 'With a free threshold and scale, the lower power is at least one and the collapse exponent is exactly zero.'
  firmness: proved
  detect_firmness: proved
  proof: ["dev/research/evaluations/2026-11-25-thresh-math-report.md#fixed-shapes-and-free-scale"]
  detect_proof: ["dev/research/evaluations/2026-11-25-thresh-math-report.md#fixed-shapes-and-free-scale"]
- kind: nonexistence
  name: unbounded free-threshold likelihood
  status: Unbounded
  message: unbounded
  when: 'With a free threshold, scale collapse at the sample minimum or concentration as the shape increases can make the likelihood unbounded.'
  detect: 'With threshold and scale free, the exponent $\alpha(n-k)-k$ is negative for the held or a feasible free shape, where $k$ is the minimum multiplicity. With scale held and shape free, all observations equal the sample minimum.'
  firmness: proved
  detect_firmness: proved
  proof: ["dev/research/evaluations/2026-11-25-thresh-math-report.md#fixed-shapes-and-free-scale", "dev/research/evaluations/2026-11-25-thresh-math-report.md#structural-spikes", "dev/research/evaluations/2026-11-25-thresh-math-report.md#fixed-scale-and-free-upper-tail-shape"]
  detect_proof: ["dev/research/evaluations/2026-11-25-thresh-math-report.md#fixed-shapes-and-free-scale", "dev/research/evaluations/2026-11-25-thresh-math-report.md#structural-spikes", "dev/research/evaluations/2026-11-25-thresh-math-report.md#fixed-scale-and-free-upper-tail-shape"]
holds:
- held: []
  status: no-mle
  reason: 'With these holds, a free endpoint permits likelihood divergence.'
fit_args:
  min: 0
examples: |
  set.seed(1)
  x <- rml(200, mlpareto2())
  mlpareto2(x, min = 0L)

group: Pareto and Lomax
construction:
- base
- generalisation
relations:
  special_case_of:
  - family: pareto4
    at:
      shape1: shape
      shape2: 1
      scale: scale
      min: min
  - family: gpd
    at:
      mu: min
      sigma: scale/shape
      xi: 1/shape
  transform_of:
  - family: lomax
    transform: shift
    at:
      kappa: shape
      lambda: 1/scale
    shift: min
fit:
  method: delegation
  certified: 'yes'
  note: 'pareto2/README.md, Details; pareto2/mle.hpp (public fitter and held overloads); pareto2/test.cpp: Every supported subset with min held is exactly Lomax on x-min: the joint certificate, monotone held-shape solve, or closed-form held-scale solve. Stops retain diagnostics; exponential face coefficients refer to excess data.'
areas:
- actuarial
- economics and income
classification: specialist
classification_reason: Used to model thresholded income or loss sizes with a Lomax excess distribution.
summary: Pareto type II provides a model for thresholded income or loss sizes with a Lomax excess distribution.
aliases: []
references:
- 'Dutang, C., Goulet, V. and Pigeon, M. (2008). actuar: An R Package for Actuarial Science. Journal of Statistical
  Software, 25(7), 1–37. doi:10.18637/jss.v025.i07.'
key_references:
- 1
existence:
  uniqueness: unknown
  statement: >-
    With all coefficients free, the likelihood is unbounded for every nonempty
    sample. With $\mu$ held and all observations strictly above it, existence
    is exactly the Lomax existence criterion on the excesses. The exponential
    limit may supply the supremum, and joint uniqueness fails for some samples.
    Holding either shape or scale as well gives a unique finite estimate of
    the remaining coefficient. With positive scale and shape held, the lower
    endpoint power is one. The density decreases strictly with excess, so
    the unique threshold is the sample minimum, where the inside-support
    density is finite. The likelihood tends to zero as the threshold tends
    to minus infinity. Holding all coefficients leaves likelihood evaluation.
  reason: >-
    If the sample minimum $m$ occurs $k$ times, set $\mu=m-\varepsilon$
    and $\sigma=\varepsilon$. The likelihood has order
    $\varepsilon^{\alpha(n-k)-k}$, which diverges for sufficiently small
    positive $\alpha$. With $\mu$ held, subtracting it gives precisely a
    Lomax likelihood with $\kappa=\alpha$ and $\lambda=1/\sigma$.
    With scale held the shape likelihood is strictly concave. With shape
    held the score in $\log\lambda$ decreases strictly from $n$ to $-n\alpha$.
---

Pareto type II models sizes above a lower endpoint $\mu$ with Lomax-distributed excesses. The scale $\sigma$ sets the size unit and the shape $\alpha$ controls tail decay.

## d/p/q/r

### Extreme d/p/q arithmetic

The quantile takes the hazard $h=-\log S$ in two words and adds the location to the unrounded product `scale*expm1(h/shape)`. A final addition to a rounded positive quantile loses a small answer when location and scale cancel. At shape one the log odds replace the log hazard.

The density and the CDF are those of Pareto IV at $\gamma=1$. They work with $\log((x-\mu)/\sigma)$, which stays finite where the reciprocal of a subnormal scale overflows.
References at the extremes come from [closed.py](../../../../../dev/validation/silent-failures/closed.py).

## Correct rounding research

[Conditional Pareto II](../../../../../dev/validation/rounding/native/pareto264.md) · C++ pilot and Lean replay.

## Details

At fixed minimum, the [power path](../../../../../dev/research/evaluations/2026-12-16-pareto-peaks.md)
counts all maximizing fits. On $k$ distinct positive excesses at most $k-1$
finite fits can win. This bound is sharp even with the limit tied.

Fitting holds the threshold fixed and accepts finite observations at or above it. Threshold ties follow the endpoint rules above. For strictly positive excesses, subtracting the threshold reduces the fit to [Lomax](../lomax/README.md), with shape $\kappa=\alpha$ and rate $\lambda=1/\sigma$.

For the joint excess fit, put $y_i=x_i-\mu$, $z_i=y_i/\bar y$, $\bar u=\bar y/(\prod_i y_i)^{1/n}$ and $\psi(u)=n^{-1}\sum_i\log(e^{-u}+uz_i)$. A finite maximum exists exactly when $\psi(u)\le0$ somewhere in $0<u<\bar u$. Otherwise the supremum is the shifted exponential limit. This profile comparison does not establish uniqueness. The certified Lomax search bounds the entire existence interval and stops if its comparison cannot be resolved; see [Lomax](../lomax/README.md) for the practical floating-point margin.

Holding scale gives $\hat\alpha=n/\sum_i\log(1+y_i/\sigma)$. Holding shape gives a unique scale-score root. Both cases permit constant positive excesses. If shape and scale are held while the threshold is free, the likelihood increases up to the sample minimum, giving a finite endpoint maximum. With shape held and scale free, the sign of the collapse exponent distinguishes divergence, finite nonattainment and a finite endpoint maximum.

The [family analysis](../../../../../dev/research/evaluations/2026-10-29-p0-genbeta.md) gives the endpoint-collapse argument and boundary comparisons.

## R notes

Constant original data strictly above the held threshold inherit the exact constant-sample Lomax limit proof after translation. For positive excesses the held-shape solve delegates to the signed Lomax log-rate bracket of width at most `tol/2` with log-rate restoration allowance `tol/4` before converting rate to scale.

With `min = 0`, the fit agrees with `mllomax(x)` after reciprocal conversion of the rate. Numerical comparisons prefer the exponential face within $10^{-8}n$ log-likelihood units, so a tied or slightly better finite maximum can be rejected. A detected face stops with a recommendation to use `mlexp(x - min)`. Unresolved searches stop.

The held lower endpoint is included in the support. If $k>0$ observations
are exactly there, free shape and scale give unbounded likelihood. With
shape $a$ held and scale free, the collapse exponent is $a(n-k)-k$.
A negative exponent gives divergence; equality leaves the strictly decreasing
profile $n\log a-(a+1)\sum_{x_i>\min}\log(\sigma+x_i-\min)$ and a finite
unattained supremum. A positive exponent gives a unique scale root: its
log-scale score divided by $a+1$ is
$[a(n-k)-k]/(a+1)-\sum_{x_i>\min}\sigma/(\sigma+x_i-\min)$,
which is strictly decreasing. The score's practical sign margin is
$128\epsilon[n+|\text{constant}|+\sum|\text{terms}|]$.
With scale held, the free shape is $n/\sum\log(1+(x_i-\min)/\sigma)$;
when every observation equals the endpoint, a free shape diverges instead.
