---
id: genbeta
inference_numeric:
  - regime: "identifiable interior submodel"
    available: true
    condition: "finite shape1 > 0, shape2 > 0, shape3 > 0 and scale > 0 held; any nonempty supported free subset except shape2 = 1 with both shape1 and shape3 free"
    classification: "dev/research/evaluations/2026-11-04-dqm-a-report.md#genbeta-an-interior-identification-ridge"
  - regime: "singular information"
    available: false
    condition: "finite shape1 > 0, shape2 > 0, shape3 > 0 and scale > 0 held; shape2 = 1 with both shape1 and shape3 free"
    reason: "DQM holds but the free information has a null direction; ordinary observed or sandwich covariance is unavailable"
    classification: "dev/research/evaluations/2026-11-04-dqm-a-report.md#genbeta-an-interior-identification-ridge"
regularity:
  - regime: singular information
    when: "free(shape1) && free(shape3) && shape2 == 1"
    reason: "only the product shape1 * shape3 is identified at shape2 = 1"
    source: "dev/research/evaluations/2026-11-04-dqm-a-report.md#genbeta-an-interior-identification-ridge"
name: Generalized beta of the first kind
support: {type: real, lower: "0", upper: "scale", closed: [false, true], endpoint_log_density: {upper: "if (shape2 < 1) Inf else if (shape2 > 1) -Inf else log(shape3) - log(scale) - lbeta(shape1, shape2)"}}
params:
- name: shape1
  symbol: 'p'
  role: shape
  domain: (0, inf)
  simulate: 1
  kind: regular
- name: shape2
  symbol: 'q'
  role: shape
  domain: (0, inf)
  simulate: 2
  kind: regular
- name: shape3
  symbol: 'a'
  role: shape
  domain: (0, inf)
  simulate: 1
  kind: regular
- name: scale
  symbol: 'b'
  role: upper endpoint
  domain: (0, inf)
  simulate: 1
  advice: 'With scale and all shapes free, the likelihood is unbounded because shape2 can be below one at the upper endpoint. Supply scale, for example mlgenbeta(x, scale = 1). Estimating scale with shapes held is not supported.'
  kind: threshold
r:
  density: dgenbeta
  sampler: rgenbeta
  control:
    scale: Known positive finite upper endpoint, strictly above every observation.
    tol: Requested relative accuracy of every free coefficient.
    iterlim: "Work limit: min(iterlim, 100000) iterations per solve and 128 * min(iterlim, 100000) certificate evaluations."
log_density: log(shape3)-log(x)-loggamma(shape1)-loggamma(shape2)+loggamma(shape1+shape2)+shape1*shape3*log(x/scale)+(shape2-1)*log(1-(x/scale)**shape3)
limits:
  - name: unbounded likelihood
    firmness: proved
    when: The free shapes concentrate the distribution at the common observation while $b$ remains held.
    detect: All observations are equal, $q$ is free, and at least one of $p$ and $a$ is free.
    status: InvalidData
    message: unbounded
    detect_firmness: proved
    proof: ["dev/research/evaluations/2026-11-25-genbeta-limits-math-report.md#2-held-endpoint-constant-data"]
    detect_proof: ["dev/research/evaluations/2026-11-25-genbeta-limits-math-report.md#2-held-endpoint-constant-data"]
  - {firmness: proved, model: lgamma, name: log-gamma on scale / x, when: 'The shape $p$ tends to infinity and the power $a$ tends to zero with $pa\to\lambda>0$ and $q,b$ fixed. Then $-\log(X/b)$ tends to a gamma law with shape $q$ and rate $\lambda$.', detect: 'On a near-constant sample (relative spread of $-\log(x/b)$ at most $10^{-6}$) whose search ends unresolved, this face and the power face are compared by their log likelihoods evaluated from offsets; this face is returned when it is higher, which happens when $s/g<0.6577$ ($s$ the standard deviation of $-\log x$, $g$ its mean distance to the minimum), uncertified.', status: UnitGammaBoundary, detect_firmness: numerical, proof: ["dev/research/evaluations/2026-11-25-genbeta-limits-math-report.md#1-held-endpoint-nonconstant-data"]}
  - {firmness: proved, model: power, when: 'The power $a$ tends to infinity with $pa\to\lambda>0$, while $\log(q)/a\to c>0$ and $q e^{-ac}\to0$. The moving power law has upper endpoint $be^{-c}$, with $c=\log(b/\max_i x_i)$ at the best face.', detect: 'A signed large-power neighborhood and a compact value cover can certify this face. On a near-constant sample, such as $[c,c,c^+]$ with $s/g=0.707$, the power face is returned when $s/g>0.6577$, uncertified. The profile in $a$ is flat at the log-gamma level for $a\lesssim10^{12}$ (relative spread $10^{-16}$), dips, and rises to the power face as $a\to\infty$ (numerical, 60 digits); the finite points are not excluded by a bound.', status: PowerBoundary, detect_firmness: proved, detect_proof: ["univariateML-cpp/include/cppunivariate/distributions/genbeta/README.md#details"], proof: ["dev/research/evaluations/2026-11-25-genbeta-limits-math-report.md#1-held-endpoint-nonconstant-data"]}
holds:
- held: []
  status: no-mle
  reason: 'Estimating scale is not supported. The unrestricted likelihood is unbounded when shape2 is free or below one. With other held shapes, a finite MLE may exist but is not computed. Supply scale.'
- held: [shape1]
  status: no-mle
  reason: 'Estimating scale is not supported. The unrestricted likelihood is unbounded when shape2 is free or below one. With other held shapes, a finite MLE may exist but is not computed. Supply scale.'
- held: [shape2]
  status: not-implemented
  reason: 'Estimating scale is not supported. The unrestricted likelihood is unbounded when shape2 is free or below one. With other held shapes, a finite MLE may exist but is not computed. Supply scale.'
- held: [shape1, shape2]
  status: not-implemented
  reason: 'Estimating scale is not supported. The unrestricted likelihood is unbounded when shape2 is free or below one. With other held shapes, a finite MLE may exist but is not computed. Supply scale.'
- held: [shape3]
  status: no-mle
  reason: 'Estimating scale is not supported. The unrestricted likelihood is unbounded when shape2 is free or below one. With other held shapes, a finite MLE may exist but is not computed. Supply scale.'
- held: [shape1, shape3]
  status: no-mle
  reason: 'Estimating scale is not supported. The unrestricted likelihood is unbounded when shape2 is free or below one. With other held shapes, a finite MLE may exist but is not computed. Supply scale.'
- held: [shape2, shape3]
  status: not-implemented
  reason: 'Estimating scale is not supported. The unrestricted likelihood is unbounded when shape2 is free or below one. With other held shapes, a finite MLE may exist but is not computed. Supply scale.'
- held: [shape1, shape2, shape3]
  status: not-implemented
  reason: 'Estimating scale is not supported. The unrestricted likelihood is unbounded when shape2 is free or below one. With other held shapes, a finite MLE may exist but is not computed. Supply scale.'
fit_args:
  scale: 1
examples: |
  set.seed(1)
  x <- rml(200, mlgenbeta())
  mlgenbeta(x, scale = 1L)

group: beta and generalised beta
construction:
- base
- generalisation
relations:
  transform_of:
  - family: nsbeta
    at:
      shape1: shape1
      shape2: shape2
      min: 0
      max: scale**shape3
    transform: power
    power: shape3
fit:
  method: profile-search
  certified: partial
  note: 'With endpoint and power held, beta-shape fitting is strictly concave. With both beta shapes held,
    padded opposite score signs certify the unique power root. Held shape1 = 1 with shape2 and power free
    delegates to certified Kumaraswamy; held shape2 = 1 is the exact identified-product fit.
    Other held shape1 values use uniform tail bounds and complete interval score/curvature enumeration
    to certify shape2 and power, or stop with witnesses. Held shape2 != 1 with shape1 and power free
    uses conditional-shape inclusion, uniform gamma/power bounds and complete compact interval coverage;
    unresolved held-shape face neighborhoods stop. Certified finite all-free fits use conditional beta-shape rectangles,
    conjugate upper bounds, uniform gamma/moving-endpoint tail exclusion and complete scalar interval
    score/curvature coverage with joint coefficient inclusion. The moving-power boundary uses a signed
    tail bound and complete compact cell upper bounds, including analytic elimination of shape2 at
    large power. Incomplete all-free coverage retains the successful legacy result, marked uncertified;
    only proved contradictions or failed legacy searches stop. Gamma certification uses a signed
    quadratic power term with an explicit fourth-order
    remainder, gamma coefficient enclosures, and complete compact comparison. Unclosed gamma
    cases retain their structured legacy limit payload uncertified. The linear power term cancels
    after fitting the gamma rate; quadratic-zero seams remain open. A uniform shape2 strip around
    one is excluded by
    the moving-endpoint face.'
areas:
- actuarial
- economics and income
classification: specialist
classification_reason: Used to model bounded loss sizes with a power transform and two beta shapes.
summary: Generalized beta of the first kind provides a model for bounded loss sizes with a power transform and two
  beta shapes.
aliases:
- "GB1"
references:
- 'Dutang, C., Goulet, V. and Pigeon, M. (2008). actuar: An R Package for Actuarial Science. Journal of Statistical
  Software, 25(7), 1–37. doi:10.18637/jss.v025.i07.'
key_references:
- 1
existence:
  uniqueness: unknown
  statement: >-
    With all coefficients free, the likelihood is unbounded for every
    positive sample. With the upper endpoint $b$ held above the data,
    constant samples can still have unbounded likelihood when concentration
    remains free. For nonconstant samples the gamma and power limits may
    prevent attainment. No general uniqueness theorem is established for
    the three-shape fit. With $b$ and $a$ held, the two beta shapes have a
    unique finite MLE for nonconstant data; holding either beta shape as
    well gives a unique finite MLE even for constant data. With $p,b$ held
    and $q,a$ free, every nonconstant sample has a finite maximum. When $q=1$,
    only the product $pa$ is identified if both factors are free.
  reason: >-
    For $0<q<1$, moving $b$ down to the sample maximum makes its density
    diverge there. At held $a,b$, transforming to $(x/b)^a$ gives a beta
    likelihood, strictly concave in its shapes with an interior sufficient
    statistic for nonconstant samples. A held beta shape leaves a strictly
    decreasing score with opposite signs at its endpoints. At $q=1$ the
    density depends on $p,a$ only through their product.
---

The generalized beta of the first kind models positive observations below a supplied upper endpoint.

## d/p/q/r

### Endpoint power

The zero-endpoint classification uses the residual of the exact binary64 shape-times-power product minus one. Rounding that product first can falsely select a finite density when the exact endpoint density is zero or infinite.

For shape2 = 2, write u = (x/scale)^shape3. The CDF u^shape1 (1 + shape1(1-u)) is evaluated through positive logarithmic deviances, with a Taylor remainder bound when the hazard is too small to materialize. This avoids the double-width beta-backend normalization error on reciprocal-power paths. Shape2 one uses the exact power law.

### Concentrating beta coordinates

At unit power the affine beta density retains the physical displacement through compensated products. Other powers use the centered beta log-odds density. Its practical coordinate margin includes amplification by 1/(1-y) when y=(x/scale)^power approaches one. The density returns NaN near concentration if that margin exceeds 1e-12 times its log-density scale; this named precision region requires more accurate transcendental coordinates.

If the ordinary log-odds margin fails, two-word logarithms recompute the centered coordinate before rounding. The beta mean is subtracted in the same arithmetic. The complement uses a direct expm1 series near zero, so forming one minus a rounded exponential cannot erase it. NaN remains confined to cases where this practical two-word margin also fails; the ordinary margin selects the recomputation rather than a refusal.

### Quantile power

The quantile applies the [beta quantile refinement](../beta/README.md#quantile-refinement) and takes the root 1/shape3 of the two-word beta
coordinate. For small shape3 the root multiplies the relative error of that
coordinate by 1/shape3; this conditioning is what remains.

## Details

At $q=1$, with the endpoint held, the density depends on the product of the two remaining shape and power coordinates. A finite optimal product gives a curve of maximizing pairs. [Proof](../../../../../dev/research/evaluations/2026-11-25-transfer-math-report.md#appendix-dossier-ready-existence-and-uniqueness-text).


The endpoint is $b$, the power is $a$, and $(X/b)^a$ has beta shapes $p,q$.
Each shape may be held. The endpoint is held strictly above every observation.
At fixed $a$, constant samples have unbounded likelihood when both beta shapes
are free. Holding either beta shape gives a finite fit. With $a,q$ free,
concentration remains possible on constant samples even with $p$ held.
Distinct observations whose logarithms round to a constant stop numerically
when concentration remains free; rounded transformed ties do not establish
an unbounded likelihood for the original sample.

For $q=1$, only $pa$ is identified if both factors are free. Away from this
ridge, the exponential tail of $Y=-\log(X/b)$ identifies $pa$, and its first
nonzero exponential correction identifies $a$ and $q$. Beta ($a=1$),
Kumaraswamy ($p=1$), and power ($q=1$) are attained subfamilies.

At fixed $a$, the likelihood is strictly concave in the beta shapes. For an
all-free finite fit, monotone conditional-shape solves over whole intervals of
the other shape enclose the joint beta maximizer, and concave tangent planes
bound its likelihood. A feasible finite witness must exclude the small-power
gamma neighborhood and the moving-endpoint large-power neighborhood uniformly.
The remaining compact power interval is covered by score and curvature bounds;
strictly concave cells isolate roots, other cells subdivide, and all maxima
are compared. Certification requires joint relative coefficient inclusion. A successful legacy
answer is retained with `allfree_certified=false` when the additional certificate
cannot close and has not proved it inferior. Finite R and JavaScript results
expose a numeric `certified` attribute/property (one or zero).

A uniform interval of $q$ around one is inferior to the moving-endpoint face.
Finite proposals there stop with witnesses, so the attained $q=1$ ridge is a
non-uniqueness example for the held-$q$ subset, rather than an all-free global
maximum. The moving-power boundary has its own complete certificate: a signed
large-power neighborhood and compact cell upper bounds compare every finite
member against the face. A scalar gamma-conjugate envelope eliminates $q$
analytically where its moving-endpoint values would otherwise be enormous.
Incomplete optional coverage retains the legacy selected face, marked uncertified,
with an infinite global upper bound; proved contradictions still stop.
If $q e^{-ac}$ tends to a positive constant $L$, the same weak limit has a
sample log likelihood lower by $kL$, where $k$ observations equal the sample
maximum. The fitted face has rate $1/\overline{\log(M/x_i)}$ and
uses $M=\max_i x_i$ and the path with vanishing contact penalty.


An all-free gamma-boundary proposal is certified when a signed neighborhood,
requested gamma coefficient enclosures, the large-power tail and every compact
cell are verified. The linear power term is a gamma rate score and vanishes at
its fit for every sample. In squared power, the first coefficient is
$(q-1)\{\overline{v^2}-(q+1)/q\}/24$, evaluated at the fitted gamma shape $q$
for mean-one $v$. Gamma curvature
bounds absorb both nuisance-parameter motions into an explicit fourth-order
remainder. A strictly negative bound excludes the whole small-power neighborhood.
Quadratic-zero seams and unfinished coverage retain the legacy `UnitGammaBoundary`
payload with `allfree_certified=false`; its binding message labels the global
comparison uncertified and advises `mllgamma(scale / x)`. See the
[derivation](../../../../../dev/research/evaluations/2026-11-09-genbeta-allfree-data/review-gamma-expansion.md).
The [all-free proof](../../../../../dev/research/evaluations/2026-11-09-genbeta-allfree-data/proof.md)
states the bound domains, compact coverage argument and floating-point margins.

With $q\ne1$ held and $p,a$ free, the conditional $p$ score decreases strictly
from positive infinity to a negative value. Independently padded opposite
signs enclose its unique root. Uniform upper bounds relative to the gamma
face retaining $q$, and the power face retaining $b$, exclude both tails
when a finite lower witness dominates them. Complete interval score and
curvature bounds then isolate and compare all surviving compact maxima,
without a unimodality assumption. Relative enclosures of both free
coefficients must be narrower than $\min(\mathrm{tol},10^{-9})/2$.
Unresolved face neighborhoods, coefficient signs and arithmetic stop
numerically; exhausted coverage stops with a budget. No limit face is
selected by this route. The
[held-q proof](../../../../../dev/research/evaluations/2026-11-08-genbeta-rest-data/held-q-proof.md)
states the bounds and practical floating-point margins. In particular, when
$q>1$, a sufficiently large finite power strictly improves on the fixed-endpoint
power face; a tolerance-based power selection can therefore be false.

With both beta shapes held, the power likelihood is strictly concave even
when $0<q<1$. For $y_i=\log(b/x_i)>0$, its second derivative is
$-n/a^2-(q-1)\sum y_i^2e^{ay_i}/(e^{ay_i}-1)^2$.
The inequality $(z/(2\sinh(z/2)))^2<1$ makes this less than
$-nq/a^2$ when $q<1$. The score changes from positive to negative at the
two ends, so signed bracketing and bisection give the unique global maximum,
including constant samples. The power bracket is refined to relative width
$2\cdot10^{-13}$. Acceptance also requires opposite signs outside a practical
rounding allowance at the proposal times $1\pm\min(\mathrm{tol},10^{-10})/4$.
Strict concavity then encloses the unique maximizer within that relative
coefficient radius, conditional on the computed comparisons. Nonconvergence,
unresolved signs or an unrepresentable bracket stops numerically and retains
a finite witness when available. The allowance is $64\epsilon$ times the
absolute score terms, with the exponential-tail terms weighted by their
logarithm/exponent magnitudes, plus the Bernoulli truncation bound. This route
uses at most $\min(\mathrm{iterlim},100000)$ steps per bracketing or root solve. For $q<1$, the score is evaluated as
$q-pa\bar y+(q-1)\overline{r(ay)}$, where
$r(z)=z/\operatorname{expm1}(z)-1$. Below $z=0.01$ an eighth-order Bernoulli
expansion evaluates $r$ without cancellation; the first omitted term is
$z^{10}/47900160$. This retains the small positive score scale when $q$ is
far below machine epsilon. When every $ay_i<0.01$, its linear term is
combined with $pa\bar y$ before subtraction; this also resolves the
critical held $p=1/2$ case, whose power is of order $\sqrt q$. For $q\ge1$, the positive correction
avoids subtracting quantities of size $q$. At large $z$ it is evaluated as
$z\exp\{\log(q-1)-z\}$ before summation, retaining a material weighted
exponential tail even above $z=700$. The discarded denominator correction
for $z>50$ is below $2\cdot10^{-22}$ relatively.

Held $p=1$ with $q,a$ free uses the Kumaraswamy certificate on $x/b$,
with coefficients $(a,q)$ and likelihood shift $-n\log b$. Its coefficient
inclusion tolerance is inherited from Kumaraswamy (relative power bracket
at most $5\cdot10^{-7}/\max(1,a\bar y)$ and relative $q$ enclosure below
$10^{-6}$), rather than the tighter scalar-power tolerance above. Parent
numerical and budget failures remain failures; their witnesses are reordered
to $(p,q,a,b)$ and shifted to the original likelihood. If division by $b$
rounds an observation to zero or one, this route stops numerically. A free
$p$ whose estimate happens to equal one does not qualify for the reduction.

With $p,b$ held and $q,a$ free, every nonconstant sample has a finite
global maximum. Uniform bounds exclude both power tails, including arbitrary
variation in $q$. On the remaining interval, bounds on the profile score and
curvature exclude monotone cells and minima, and isolate every retained
maximum in a strictly concave cell. Both coefficients are enclosed to relative
width at most $\min(\mathrm{tol},10^{-9})/2$. Overlapping objective
intervals retain their finite witnesses as an unresolved comparison;
certificate exhaustion stops as a budget; uncertain signs or failed inner
solves stop numerically. Finite witnesses remain diagnostic.
The [bounds and proof](../../../../../dev/research/evaluations/2026-11-07-genbeta-cert-data/bounds.md)
do not assume uniqueness. Computed signs use practical allowances of
$64\epsilon$ for the beta-shape score, $256\epsilon$ for the profile score,
and $512\epsilon$ or $1024\epsilon$ for interval and curvature comparisons,
scaled by the absolute terms. These are conditional floating-point
certificates, without outward-rounded arithmetic.

The [family analysis](../../../../../dev/research/evaluations/2026-10-29-p0-genbeta.md)
describes the limiting paths and boundary comparisons. The transformed density is
$a e^{-pay}(1-e^{-ay})^{q-1}/B(p,q)$ for $y>0$.
If $pa\to\lambda>0$, $a\to0$ and $q>0$ is fixed, the relation
$\Gamma(p+q)/\Gamma(p)\sim p^q$ gives a gamma limit for $Y$, with
shape $q$ and rate $\lambda$. Thus $b/X$ has a log-gamma limit. Its density
must be transformed back to $X$ with Jacobian $b/x^2$.

If instead $a\to\infty$, $pa\to\lambda>0$, $q$ is bounded away from
zero and $\log(q)/a\to c\ge0$, then $1/B(p,q)\sim p q^p$.
The factor $(1-e^{-ay})^{q-1}$ tends to zero for $y<c$ and one for $y>c$.
The limiting density is $\lambda e^{-\lambda(y-c)}\mathbf1_{y>c}$.
Scheffé's lemma gives convergence in total variation. Transforming back gives
a power law with endpoint $be^{-c}$. Its fitted endpoint is the sample
maximum and its fitted shape is
$1/(\log(\max_i x_i)-\overline{\log x})$ for nonconstant samples.
With $q$ held, the limiting endpoint remains $b$. At $q=1$, that power
law is attained and is returned as a member rather than an escape.

For free $b$, fix $0<q<1$ and positive $p,a$. At $k$ tied sample maxima,
letting $b=\max_i x_i+\varepsilon$ gives likelihood proportional to
$\varepsilon^{k(q-1)}$. The other factors approach positive constants.
The unrestricted likelihood therefore diverges for every positive sample.
This argument does not exclude MLEs with held shapes. For example, holding
$p=q=a=1$ gives a uniform law whose upper endpoint MLE is the sample
maximum under the declared endpoint closure. Such endpoint fits are not implemented.

The gamma-limit rate is $q/\bar Y$. After profiling that rate, the first
nonzero local log-likelihood correction is
$n a^2(q-1)\{\overline{Y^2}-\bar Y^2(q+1)/q\}/24$.
A positive coefficient rules out a local maximum at that limit. A negative
coefficient is only a local condition; the full profile still needs search.
No simple necessary and sufficient sample inequality for a finite
three-shape maximum is claimed.

Mixed limits also occur. If $p,q\to0$, $a\to\infty$,
$pa\to\lambda>0$ and $p/q\to r>0$, then $Y$ has mass $r/(1+r)$
at zero and an exponential continuous part of weight $1/(1+r)$.
For the fitted samples, which exclude observations at $b$, this atom only
reduces the likelihood. Its best weight is zero, already covered by the
power comparison. This is a closure analysis, not a proof that every joint
parameter path has been exhausted.

## Correct rounding research

The [binary64 pilot](../../../../../dev/validation/rounding/native/betatransfer64.md)
uses Lean to verify both beta shapes or either single free shape with the transform fixed.
It runs separately from the installed fitter.

## R notes

Supply scale; scale = NULL stops with the endpoint explanation. The former
actuar notation is alpha = shape1, beta = shape2, tau = shape3, theta = scale.
The log-gamma limit on scale / x has shapelog = shape2 and ratelog equal to
the limiting product shape1 * shape3. With shape2 held, the limit retains
that shapelog value. The mllgamma fitter currently estimates shapelog, so
there is no matching constrained log-gamma fit; the error states that restriction.
A power limit with endpoint held can be fitted by
mlgenbeta(x, scale = scale, shape2 = 1); mlpower estimates its endpoint.

With shape2 held at one, put $y_i=-\log(x_i/\mathrm{scale})$ and
$\lambda=\mathrm{shape1}\,\mathrm{shape3}$. The log likelihood in the
identified product is $n\log\lambda-\lambda\sum_i y_i-\sum_i\log x_i$,
strictly concave with maximizer $n/\sum_i y_i$. If both factors are free,
every positive pair with that product is a maximizer, proving non-uniqueness.

When shape2 = 1 and shape1 and shape3 are free, the fitter returns shape3 = 1
and records it as fixed, so likelihood degrees of freedom count only the
identified product.
The Fisher information has rank 2 of 3 on that surface and is nearly singular
near it, so Wald intervals for shape1 and shape3 separately are unreliable when
shape2 is close to 1; elsewhere in the interior it is nonsingular
([classification](../../../../../dev/research/evaluations/2026-11-04-dqm-a-report.md)).

The initial mesh proposals retain their legacy likelihood tie tolerance.
Finite and moving-power decisions then pass independent global certificates.
A completed gamma certificate selects its fitted limit; other gamma proposals
retain an uncertified legacy payload. Unfinished
all-free certificates retain successful legacy answers unless contradicted by
a proved improvement; failures of the legacy search still stop with witnesses.

The weak power direction near the gamma face requires cancellation before
score evaluation. With $k=\mathrm{shape1}\,\mathrm{shape3}$, the correction
$C(p,q)=\log\Gamma(p)+q\log p-\log\Gamma(p+q)$ removes the common gamma-limit
terms; $C$ tends to zero as $p$ tends to infinity with $q$ fixed. This avoids
amplifying rounded beta-shape scores along the power profile. With power held,
concentrated samples instead use beta mean/precision coordinates, and a single
free beta shape has a monotone digamma-increment score. Its conditional
statistics are the means of $\log(x/\mathrm{scale})$ and
$\log(1-(x/\mathrm{scale})^{\mathrm{shape3}})$. For held shape2 = 2 and
shape3 = 1, setting $c=-\operatorname{mean}\log(x/\mathrm{scale})$ gives
$1/p+1/(p+1)=c$, hence $p=(2-c+\sqrt{c^2+4})/(2c)$ for shape1. This
strictly decreasing score has a unique finite root for every $c>0$.
`tol` defaults to `1e-10`.

Large beta shapes amplify rounding in the powered log ratio even when the
conditional solve has converged. The final likelihood retains that nonlinear
coordinate through the beta deviance calculation instead of subtracting large
log-beta and sufficient-statistic terms.

The [binary64 verification experiment](../../../../../dev/validation/rounding/beta_transfers.md)
checks the beta shapes when the observation transformation is fixed.
