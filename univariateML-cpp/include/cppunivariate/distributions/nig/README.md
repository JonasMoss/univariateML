---
id: nig
name: Normal inverse Gaussian
support: {type: real, lower: -inf, upper: inf, closed: [false, false]}
params:
- {name: alpha, role: shape, domain: '(0, inf)', simulate: 2}
- {name: beta, role: skewness, domain: '(-alpha, alpha)', simulate: 0.5}
- {name: delta, role: scale, domain: '(0, inf)', simulate: 1}
- {name: mu, role: location, domain: '(-inf, inf)', simulate: 0}
r:
  density: dnig
  sampler: rnig
  control:
    alpha: Optional held positive tail parameter.
    beta: Optional held tilt, with absolute value less than alpha.
    delta: Optional held positive scale.
    mu: Optional held location.
    tol: Requested relative coefficient accuracy (default 1e-10).
    iterlim: 'Per solve: min(iterlim, 100000) iterations. Per side comparison: 128 * min(iterlim, 100000) cell subdivisions.'
log_density: 'log(alpha*delta/pi) - log(sqrt(delta**2+(x-mu)**2)) + log(besselk(1,alpha*sqrt(delta**2+(x-mu)**2))) + delta*sqrt((alpha-beta)*(alpha+beta)) + beta*(x-mu)'
inference_numeric:
- regime: finite interior
  available: false
  condition: 'Finite coefficients with alpha > abs(beta) and delta > 0.'
  reason: 'Fitted covariance has not been implemented or validated.'
  classification: 'dev/research/evaluations/2026-11-30-nig-math-report.md#holds-and-uniqueness'
regularity: []
classification: specialist
classification_reason: A normal variance-mean mixture used for asymmetric return distributions with exponential tail tempering.
group: normal convolutions
construction: [compounding]
areas: [finance]
limits:
- kind: nonexistence
  name: unbounded likelihood
  when: Free scale can concentrate at an eligible data atom, or a normal peak can concentrate on a constant sample.
  detect: >-
    On nonconstant data with free scale $\delta$, check every atom of
    multiplicity $m$, or only the atom at the held location $\mu$.
    Test $3m>n$ at an extreme when both $\alpha$ and $\beta$ are free,
    and $2m>n$ at interior atoms or at any eligible atom when either
    $\alpha$ or $\beta$ is held. With scale held, skip these checks.
    On nonempty constant data, location is matched if it is free or held at
    the common observation. The likelihood is unbounded if scale is free
    and location is matched, or if $\alpha$ is free and either $\beta$ is free
    or location is matched. Every nonempty all-free constant sample is unbounded
  status: Unbounded
  message: likelihood is unbounded
  firmness: proved
  detect_firmness: proved
  proof: ["dev/research/evaluations/2026-11-30-nig-math-report.md#attainment-and-exact-mass-checks", "dev/research/evaluations/2026-11-30-nig-math-report.md#holds-and-uniqueness"]
  detect_proof: ["dev/research/evaluations/2026-11-30-nig-math-data/escape-proof.md#concentrating-traces", "dev/research/evaluations/2026-11-30-nig-math-report.md#holds-and-uniqueness", "dev/research/evaluations/2026-11-30-lean-nig-report.md#4-strict-mass-and-constant-data-collapse"]
- name: normal
  model: norm
  when: 'The center tends to a finite value and the variance tends to a positive finite value as $\delta\gamma\to\infty$'
  detect: 'In the all-free fit, the normal face can be selected by a numerical likelihood margin'
  status: NormalLimit
  message: normal limit
  firmness: proved
  detect_firmness: numerical
  proof: ["dev/research/evaluations/2026-11-30-nig-math-report.md#shape-limits-and-boundary-rates"]
- name: translated or reflected inverse Gaussian
  when: '$\delta\to0$, $\alpha\delta^2\to h>0$ and $\alpha-|\beta|\to t>0$ at finite location.'
  detect: 'A profiled threshold and negative inward noise score can select this face by numerical margin.'
  status: InvGaussLimit
  message: inverse Gaussian limit
  firmness: proved
  detect_firmness: numerical
  proof: ["dev/research/evaluations/2026-11-30-nig-math-data/escape-proof.md#nondegenerate-traces"]
- name: normal with held location
  model: norm
  fixed: [mu]
  when: 'With $\mu$ held, $\alpha$ and $\delta$ free and a finite tilt, $\delta\gamma\to\infty$ at finite positive limiting variance'
  detect: 'With $\alpha$, $\beta$ and $\delta$ free, nonconstant data all at the same positive distance from the held location give normal escape'
  status: NormalLimit
  message: normal limit
  firmness: proved
  detect_firmness: proved
  proof: ["dev/research/evaluations/2026-11-30-lean-nig-report.md#2-held-location-normal-comparison-and-path"]
  detect_proof: ["dev/research/evaluations/2026-11-30-nig-math-report.md#holds-and-uniqueness"]
- name: normal with held tilt and location
  fixed: [beta, mu]
  when: 'With $\beta$ and $\mu$ held, $\alpha$ and $\delta$ free and $\delta\gamma\to\infty$, the normal has variance $v>0$ and mean $\mu+\beta v$'
  detect: 'With $\alpha$ and $\delta$ free, all observations at the same positive distance from the held location give normal escape, including a constant sample at a different location'
  status: NormalLimit
  message: normal limit
  firmness: proved
  detect_firmness: proved
  proof: ["dev/research/evaluations/2026-11-30-lean-nig-report.md#2-held-location-normal-comparison-and-path"]
  detect_proof: ["dev/research/evaluations/2026-11-30-nig-math-report.md#holds-and-uniqueness"]
holds: []
relations:
  closure_point:
  - name: Cauchy
    path: '$\alpha\to0$ at finite location and finite positive scale'
    reachability: never
    reason: For every nonempty finite sample with shape free and tilt free or held at zero, increasing shape from zero at zero tilt strictly improves the joint likelihood.
  - name: skew-Cauchy
    path: '$\alpha\to\alpha_*>0$ and $|\beta|\to\alpha_*$ at finite location and finite positive scale'
    reachability: never
    reason: For every nonempty finite sample when tilt or shape is free, reducing absolute tilt or increasing shape at held tilt strictly improves the joint likelihood.
  - name: translated or reflected Lévy
    path: '$\delta\to0$, $\alpha\delta^2\to h>0$ and $\alpha-|\beta|\to0$ at finite location'
    reachability: never
    reason: With shape, tilt and scale free, a small positive rate at the same threshold and side scale strictly improves any positive joint Lévy likelihood. A zero joint likelihood is beaten by any finite feasible NIG.
fit:
  method: profile-search
  certified: partial
  note: 'Exact atom counts and the held-location normal envelope give proved stops. Global optimality of finite candidates and numerical normal or side selections remains open in general.'
existence:
  uniqueness: unknown
  statement: >-
    In bounded all-free cases, attainment is equivalent to a finite likelihood at
    least as large as the best boundary value. At an eligible extreme atom
    with $3m=n$ and free $\alpha$, $\beta$ and $\delta$, the one-sided
    collapse has a finite sharp envelope. With free $\delta$, the bounded-shape
    collapse has a finite sharp envelope at $2m=n$ in the interior, or at
    any eligible atom when either $\alpha$ or $\beta$ is held. Held location
    restricts contacts to that location. These envelopes enter the comparison
    with the regular faces and the finite likelihood. Even distinct samples
    can have multiple all-free maximizers.
  reason: >-
    The one-sided and bounded-shape collapses have different powers of the
    collapsing scale. On each count stratum with more than twice as many
    distinct levels as free coefficients, an attained MLE is unique almost
    everywhere in the levels, for fixed held values.
  equivariance:
    group: affine
    map: {alpha: 'alpha/B', beta: 'beta/B', delta: 'B*delta', mu: 'A+B*mu'}
    evidence: The radial argument and exponential tilt are invariant under this map. The density prefactor scales by the inverse of B.
  two_point:
    outcome: nonexistence(unbounded)
    evidence: One extreme always has mass at least one half, above its one-third collapse threshold.
  strict_exceptions:
  - class: ties
    outcome: nonexistence(unbounded)
    argument: The repeated interior observation has mass two thirds, above one half.
  - class: tie3
    outcome: nonexistence(unbounded)
    argument: The repeated extreme has mass two thirds, above one third.
  - class: near-constant
    outcome: nonexistence(unbounded)
    argument: The repeated minimum has mass two thirds even when the maximum is its adjacent floating-point value.
examples: |
  x <- c(-4, -1, -.5, -.2, 0, .2, .5, 1, 4)
  mlnig(x)
---

The normal inverse Gaussian is a normal variance-mean mixture that allows different rates of exponential tempering in its two tails. At the skew-Cauchy corner, tempering disappears on one side.

## Correct rounding research

The [native pilot for shape and tilt fits](../../../../../dev/validation/rounding/native/nig64.md)
records the global arguments and numerical checks for [#90](https://github.com/JonasMoss/univariateML/issues/90).

## Details

The losing regular faces and the critical collapse envelopes are derived in the
[escape proof](../../../../../dev/research/evaluations/2026-11-30-nig-math-data/escape-proof.md)
and the [attainment analysis](../../../../../dev/research/evaluations/2026-11-30-nig-math-report.md#attainment-and-exact-mass-checks).
The [Lean proofs of strict improvement](../../../../../dev/research/evaluations/2026-11-30-lean-nig-report.md#6-regular-faces-inward-improvements-and-attainment)
and the [collapse formalization](../../../../../dev/research/evaluations/2026-11-30-lean-nig2-report.md#2-concentrating-traces-and-contact-envelopes)
cover the corresponding regular faces and contact bounds.
The [uniqueness analysis](../../../../../dev/research/evaluations/2026-11-30-nig-uniq-report.md)
gives the reflected maximizers and the almost-everywhere result.

## Accuracy of d/p/q

With $h=\operatorname{asinh}((x-\mu)/\delta)$, the density is $e^{-E}$ times
algebraic factors and $zK_1(z)e^z$, where $z=\alpha q$,
$q=\sqrt{\delta^2+(x-\mu)^2}$ and, for a positive $\delta\gamma+\beta(x-\mu)$,

$$E=\frac{(\gamma(x-\mu)-\beta\delta)^2}{z+\delta\gamma+\beta(x-\mu)}.$$

$E$ is kept in two words, and the other factors are multiplied on their natural
scale with a separate binary exponent, so one logarithm is taken of the finished
value. Tail integrals use the same factors and the closed increments of $\cosh$.
For $\beta=0$ and a probability within 0.25 of one half, the quantile solves for
the mass between $\mu$ and $x$ instead of the tail. Other quantiles are polished
by Newton steps against the supplied probability before the acceptance check.

## Quantiles near zero

A quantile close to zero can be poorly conditioned on the observation scale.
The inverse also accepts a bracket point when its probability, including
the numerical error allowance, is within relative $10^{-12}$ on the supplied
tail and scale. An interior inverse can return NaN if neither the observation
bracket nor the probability comparison establishes accuracy, for example
when the available floating-point values straddle a steep crossing.
