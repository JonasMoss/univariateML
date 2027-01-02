---
id: triang
inference_numeric:
  - regime: "interior mode"
    available: false
    condition: "known endpoints a < c < b; mode c free"
    reason: "the moving kink invalidates ordinary observed-Hessian sensitivity despite DQM"
    classification: "dev/roadmap/2026-10-30-inference-and-dqm.md#triangular"
  - regime: "endpoints free"
    available: false
    condition: "at least one endpoint free"
    reason: "moving endpoints have divergent squared scores and are not free inference coordinates"
    classification: "dev/roadmap/2026-10-30-inference-and-dqm.md#triangular"
regularity:
  - regime: free endpoint
    when: "free(a) || free(b)"
    affects: [a, b]
    reason: "the Fisher information of a free endpoint is infinite and its estimate is not root-n normal"
    source: "dev/research/evaluations/2026-11-25-infer2-math-report.md#triangular"
  - regime: mode at an endpoint
    when: "free(c) && (c == a || c == b)"
    reason: "the mode estimate has no normal limit at an endpoint"
    source: "dev/research/evaluations/2026-11-25-infer2-math-report.md#triangular"
name: Triangular
support: {type: real, lower: "a", upper: "b", closed: [true, true], endpoint_log_density: {lower: "if (c == a) log(2) - log(b-a) else -Inf", upper: "if (c == b) log(2) - log(b-a) else -Inf"}}
params:
- name: a
  symbol: 'a'
  role: location
  domain: (-inf, b)
  simulate: 0
  kind: endpoint
- name: b
  symbol: 'b'
  role: location
  domain: (a, inf)
  simulate: 1
  kind: endpoint
- name: c
  symbol: 'c'
  role: location
  domain: '[a, b]'
  simulate: 0.5
  kink: yes
  kind: regular
r:
  density: dtriang
  sampler: rtriang
  control:
    a: Optional held a; `NULL` estimates it.
    b: Optional held b; `NULL` estimates it.
    c: Optional held c; `NULL` estimates it.
    tol: Relative endpoint accuracy in units of support width, checked by the information correction in reciprocal endpoint distances.
    iterlim: "Work limit per solve: 1 * min(iterlim, 100000) solver iterations."
log_density: log(2) - log(b-a) + Piecewise((log((x-a)/(c-a)), x < c), (log((b-x)/(b-c)), x > c), (0, True))
holds: []
limits:
- name: zero-width collapse
  firmness: proved
  when: The free width $b-a$ tends to zero around the common observation.
  detect: The sample is constant, at least one endpoint is free, and every held coefficient equals the observation.
  status: Unbounded
  message: unbounded
  detect_firmness: proved
  proof: ["univariateML-cpp/include/cppunivariate/distributions/triang/README.md#details"]
  detect_proof: ["univariateML-cpp/include/cppunivariate/distributions/triang/README.md#details"]
- name: incompatible held parameters
  firmness: proved
  when: A valid held endpoint excludes an observation or forces zero density there.
  detect: An observation lies outside a held endpoint, or an observed held endpoint cannot also be the mode.
  status: Incompatible
  message: incompatible
  detect_firmness: proved
  proof: ["univariateML-cpp/include/cppunivariate/distributions/triang/README.md#details"]
  detect_proof: ["univariateML-cpp/include/cppunivariate/distributions/triang/README.md#details"]
examples: |
  set.seed(1)
  x <- rml(200, mltriang())
  mltriang(x)

group: bounded continuous
construction:
- base
relations: {}
fit:
  method: profile-search
  certified: 'yes'
  note: "triang/mle.hpp: Finite observation-mode enumeration uses concave endpoint solves and tangent upper bounds to prune mode intervals; unresolved candidate solves return IterationFailure. Certification is in exact arithmetic conditional on computed comparisons, with pruning allowance 1e-11*n*(1+abs(logLik)/n) and 1e-10*n separation. It does not imply uniqueness."
areas:
- proportions
classification: specialist
classification_reason: Used to model bounded measurements with a specified interior or endpoint mode.
summary: Triangular provides a model for bounded measurements with a specified interior or endpoint mode.
aliases: []
references:
- 'Wolodzko, T. and Klinke, S. (2026). extraDistr: Additional Univariate and Multivariate Distributions. R package
  reference manual, version 1.10.0.5. https://cran.r-project.org/web/packages/extraDistr/extraDistr.pdf.'
key_references:
- 1
existence:
  uniqueness: unknown
  statement: >-
    With all three coefficients free, every nonconstant finite sample has an attained MLE, which need not be unique. For compatible held coefficients, a maximum is attained unless the sample is constant and every held coefficient equals that observation. In the latter case, free endpoints permit unbounded width collapse. With all coefficients held, only positive-likelihood compatibility is evaluated.
  reason: >-
    The density is bounded above by $2/(b-a)$. Nonconstant data, or a held value different from a constant observation, bound the width away from zero. Likelihood tends to zero as width diverges. On the remaining bounded parameter set, the endpoint-mode convention makes likelihood upper semicontinuous, so a positive candidate yields attainment. Shrinking a compatible interval around a constant observation proves the collapse case. This argument does not establish uniqueness.
  equivariance:
    group: affine
    map: {a: "A + B*a", b: "A + B*b", c: "A + B*c"}
    evidence: >-
      The density is $2/(b-a)$ times a function of $(x-a)/(b-a)$ and
      $(c-a)/(b-a)$. dev/validation/equivariance.py checks the density
      identity at 24 seeded points on the dossier density (40 digits, largest
      relative difference below $10^{-39}$) and dpqr.hpp (binary64); SymPy did
      not simplify it within its guard.
---

The triangular distribution describes bounded measurements between endpoints $a$ and $b$, with mode $c$. Holding an endpoint specifies a known bound; holding the mode specifies the peak, which may lie outside the observed range.

## d/p/q/r

### Extreme d/p/q arithmetic

On the right branch with a small lower probability, rationalizing the inverse gives a + ((c-a)+F(b-c))/(1+sqrt(S(b-c)/(b-a))). Its positive numerator avoids cancellation between a support width and its nearly equal square root.

A width $b-a$ that overflows is formed from quarters of the endpoints in the density and the CDF.
References at the extremes come from [closed.py](../../../../../dev/validation/silent-failures/closed.py).

## Details

At fixed interior mode fraction the positive standardized density is strictly log-concave. The inverse-scale log likelihood gives a unique positive location–scale fit on a feasible, noncollapsing slice. A held physical endpoint gives an affine constraint in inverse scale and scaled location. [Proof](../../../../../dev/research/evaluations/2026-11-25-transfer-math-report.md#appendix-dossier-ready-existence-and-uniqueness-text).


The [family analysis](../../../../../dev/research/evaluations/2026-10-29-p0-bounded.md) derives these boundary conditions, including the relevant held parameters.

Constant samples can have an attained maximum when a held endpoint or mode prevents the interval from collapsing.

Endpoint modes are included, with one-sided density $2/(b-a)$ at the mode.
Every nonconstant compatible sample has an attained maximum; constant data
have unbounded likelihood only when the held parameters allow the width to
collapse at the observation. Observations outside held endpoints, both held
endpoints observed, or held parameters inconsistent with $a<b$ and $a\le c\le b$ are incompatible with a positive-likelihood fit. Distinct maximizing modes can tie. A free mode is sought among the distinct observations, with endpoint profiles solved numerically. The interval bounds used to prune candidates do not prove uniqueness.

Nonuniqueness occurs already for observations $(0,1)$. The reflected fits $(a,b,c)=(0,3/2,0)$ and $(-1/2,1,1)$ both maximize likelihood at $16/27$. At fixed endpoints the log-likelihood is convex between successive observations as a function of mode, so a free maximizing mode can be chosen at an observation. With distinct observations, the $j$th smallest can be a local maximum only if $(j-1)/n\le(x_{(j)}-a)/(b-a)\le j/n$. With $c=0$, maximizing first over $a$ gives $a=0$, then maximizing $(b-1)/b^3$ gives $b=3/2$. Reflection gives the other maximizer. No choice between them is symmetric, so the fit returns the first in the order $(a,b,c)$ and says that the choice is arbitrary.

For a constant sample at $z$ and held mode $c<z$, a free lower endpoint equals $c$, and a free upper endpoint is $z+\sqrt{(z-a)(z-c)}$. The reflected formulas apply when $c>z$. These attained exterior-mode maxima are evaluated directly.

Near a held endpoint, profile density factors use endpoint distances rather
than subtracting a ratio from one. A free observation-mode retains the original
observation exactly after standardization. The restored support must contain
the original data and its raw log likelihood must agree with the certified
profile value within a practical 256-double-epsilon operand margin. At tiny
sample ranges relative to their offset, a continuous optimum can lie between
widely spaced representable endpoints. For an observation endpoint mode,
reciprocal-width concavity and signed scores at the adjacent public endpoints
bracket the scalar optimum; `log1p` likelihood differences identify the best
representable endpoint. Such a point is accepted beyond the evaluation margin
when the global continuous upper bound puts the continuous optimum it was
rounded from within `tol * max(1, abs(logLik))` of the certified value (the
steep-maximizer rule, decided 2026-11-14): the public likelihood can then be
below the supremum by more than `tol`, and `logLik` is the value at the
returned endpoint. The fit reports numerical failure only when the public
point is not the best representable endpoint or the continuous solve is not
certified. See the
[400-digit endpoint checks](../../../../../dev/research/evaluations/2026-11-10-triang-endpoint-data/reference.json).

## R notes

Invalid held ordering is rejected as invalid input. For balanced two-point samples with both endpoints held, the likelihood
comparison reduces to the sign of the exact difference between the two sums
of endpoints and observations. Other close comparisons with both endpoints
held enclose a likelihood ratio. With free endpoints, feasible likelihoods
and profile upper bounds distinguish separated competitors. When the
comparison remains unresolved, the fit exposes the surviving modes and
withdraws certification. For a symmetric sample with midrange $s/2$, reflection maps each fit to
$(s-b,s-a,s-c)$ when both endpoints are free or held symmetrically. An
off-center mode and its reflection form the complete maximizing pair when
the profile excludes every other mode. With free endpoints, each active
reciprocal width $p$ has an extreme observation contributing $\log(1-p)$.
The remaining profile is concave, so the score norm bounds the root distance
in these coordinates. Physical enclosures must also meet the endpoint
accuracy contract before the pair is returned.

## Correct rounding research

[Single-free triangular fits](../../../../../dev/validation/rounding/native/triang64.md)
use exact integer comparisons for every maximizing mode or the nearest-even
free endpoint in a separate [#90](https://github.com/JonasMoss/univariateML/issues/90) pilot.
Lean checks the full set of mode winners, both endpoint rounding cells,
overflow and unbounded collapse at a common endpoint and mode.

## Decision history

### Endpoint-mode inversion (TASK-134)

For `c = a`, write `z = (x-a)/(b-a)`. Then `F = z(2-z)`, so the
lower inverse is `z = p/(1+sqrt(1-p))`. For `c = b` the reflected
formula gives the distance from `b`. These identities avoid cancellation in
the short distance; the other half of each inverse uses the direct square
root. Public quantiles form widths, tails and roots in two words, take the
square roots factor by factor so that no product leaves the range, and halve a
log input before exponentiating it. An overflowing width is quartered first. The historical sampling transform is retained for seeded
sampling compatibility.
