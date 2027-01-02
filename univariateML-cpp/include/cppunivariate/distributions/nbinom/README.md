---
id: nbinom
inference_numeric:
  - regime: primary interior
    available: true
    condition: "finite size > 0 and 0 < prob < 1; either or both free"
    classification: "dev/research/evaluations/2026-10-31-inference-1-report.md#family-by-family-classification"
regularity:
  - regime: boundary of the parameter space
    when: "(free(size) && size == 0) || (free(prob) && prob == 1)"
    reason: "the estimate lies on the edge of the parameter space, where its limit is not normal"
    source: "dev/research/asymptotics-coverage/coverage.csv"
name: Negative binomial
support: {type: integer, lower: 0, upper: inf, closed: [true, false]}
params:
- name: size
  symbol: 'r'
  role: shape
  domain: '[0, inf)'
  simulate: 1
  kind: regular
- name: prob
  symbol: 'p'
  role: probability
  domain: (0, 1]
  simulate: 0.5
  kind: regular
r:
  density: core_dnbinom
  sampler: stats::rnbinom
  control:
    tol: "Requested relative accuracy of `size` (default 1e-10): relative Newton step below `tol`. The certificate bracket has a fixed relative width of 5e-7 (see the known gap in the step 5c job 2b report)."
    iterlim: "Work limit per solve: 1 * min(iterlim, 100000) solver iterations; per certificate: 128 * min(iterlim, 100000) certificate evaluations."
    size: "Optional fixed nonnegative size (including fractional values); NULL estimates size."
    prob: "Optional held prob; NULL estimates it."
log_density: "loggamma(x + size) - loggamma(size) - loggamma(x + 1) + size*log(prob) + x*log(1 - prob)"
limits:
  - model: pois
    firmness: proved
    when: 'the size $r$ tends to infinity and $p$ tends to one with $r(1-p)/p=\bar x>0$ fixed'
    detect: 'both coefficients are free, $\bar x>0$, and $S^2=n^{-1}\sum_i(x_i-\bar x)^2\le\bar x$'
    status: Underdispersed
    detect_firmness: proved
    proof: ["UnivariateML.NegBinomial.profile_tendsto_poisson"]
    detect_proof: ["UnivariateML.NegBinomial.poisson_supremum"]
references:
- Johnson, N. L., Kemp, A. W. and Kotz, S. (2005). Univariate Discrete Distributions, third edition. Wiley. doi:10.1002/0471715816.
- Brøns, H. and Jensen, S. T. (1988). Maximum Likelihood Estimation in the Negative Binomial Distribution. University of Copenhagen, Institute of Mathematical Statistics, Preprint 1988 No. 8.
- 'Levin, B. and Reeds, J. (1977). Compound Multinomial Likelihood Functions are Unimodal: Proof of a Conjecture of I. J. Good. Annals of Statistics, 5(1), 79–87. doi:10.1214/aos/1176343741.'
- Wang, Y. (1996). Estimation problems for the two-parameter negative binomial distribution. Statistics & Probability Letters, 26(2), 113–114. doi:10.1016/0167-7152(94)00259-2.
examples: |
  set.seed(1)
  x <- rml(200, mlnbinom())
  mlnbinom(x)

group: Poisson, binomial and negative binomial
construction:
- compounding
relations:
  special_case_of:
  - family: nbinom
    at:
      size: size
      prob: prob
      pi: 0
    configuration:
      kernel: zinb
      zero: inflated
    coefficient_map:
      size: size
      prob: prob
      pi: 0
  - family: nbinom
    at:
      size: size
      prob: prob
      p0: pi+(1-pi)*prob**size
    source_configuration:
      kernel: zinb
      zero: inflated
      coefficient_map:
        size: size
        prob: prob
        pi: pi
    configuration:
      kernel: zmnbinom
      zero: modified
    coefficient_map:
      size: size
      prob: prob
      p0: pi+(1-pi)*prob**size
  - family: nbinom
    at:
      size: size
      prob: prob
      p0: 0
    source_configuration:
      kernel: ztnbinom
      zero: truncated
      coefficient_map:
        size: size
        prob: prob
    configuration:
      kernel: zmnbinom
      zero: modified
    coefficient_map:
      size: size
      prob: prob
      p0: 0
  mixture_of:
  - family: pois
    at:
      lambda: mix
    mixed: lambda
    mixing:
      family: gamma
      at:
        shape: size
        scale: (1-prob)/prob
    when: size > 0 && prob < 1
  modification_of:
  - family: nbinom
    at:
      size: size
      prob: prob
    type: zero-inflated
    mass: pi
    source_configuration:
      kernel: zinb
      zero: inflated
      coefficient_map:
        size: size
        prob: prob
        pi: pi
  - family: nbinom
    at:
      size: size
      prob: prob
    type: zero-modified
    mass: p0
    source_configuration:
      kernel: zmnbinom
      zero: modified
      coefficient_map:
        size: size
        prob: prob
        p0: p0
  - family: nbinom
    at:
      size: size
      prob: prob
    type: zero-truncated
    source_configuration:
      kernel: ztnbinom
      zero: truncated
      coefficient_map:
        size: size
        prob: prob
fit:
  method: scalar-solve
  certified: 'yes'
  note: 'Unique-root certificate with padded opposite score signs, analytic held-size probability, and a structured Poisson-limit stop. Exact-arithmetic certificate conditional on computed comparisons; unresolved arithmetic or budget stops.'
areas:
- counts and ecology
classification: classical
classification_reason: A standard model for overdispersed event counts with gamma-mixed Poisson intensity.
summary: Negative binomial provides a model for overdispersed event counts with gamma-mixed Poisson intensity.
aliases:
- "Pólya"
- "gamma–Poisson"
key_references:
- 1
existence:
  uniqueness: proved
  statement: >-
    With both coefficients free and at least one positive count, a finite
    MLE exists and is unique if and only if $S^2>\bar x$, where
    $S^2=n^{-1}\sum_i(x_i-\bar x)^2$. Otherwise the supremum is the
    Poisson limit. For all-zero data, the maximum is attained by every
    pair with $r=0$ or $p=1$, so the coefficients are not unique.
    With $r>0$ held, the free probability has a unique MLE, including
    $p=1$ for all-zero data. With $0<p<1$ held, the free size has a unique
    MLE, including $r=0$ for all-zero data. Held $r=0$ or $p=1$ permits
    only zeros and leaves the other free coefficient unidentified.
    Holding both coefficients leaves only likelihood evaluation.
  reason: >-
    The free-fit criterion and uniqueness for positive-mean samples are
    proved below by expanding the convexity argument of Brøns and Jensen
    (1988), including strictness and the equality case. Levin and Reeds
    (1977) is the classical published reference; its proof was not accessible
    in this check. Aragón, Eberly and Eberly (1992) is not used as a proof
    authority because Wang (1996) reports an error in its argument.
    For held positive size, maximizing in probability gives
    $p=r/(r+\bar x)$. For held $0<p<1$, the size score is
    $n\log p+\sum_i\sum_{j=0}^{x_i-1}(r+j)^{-1}$.
    If some count is positive, it decreases strictly from infinity to
    $n\log p<0$, so it has one root. If all counts vanish, the likelihood
    is $p^{nr}$ and its maximum is attained at $r=0$.
modifiers:
  zero:
    truncated:
      status: implemented
      regularity: []
      certified: partial
      note: Existing conditional/hurdle/mixture fitter; every hold is forwarded.
      limits:
      - model: pois
        configuration: {zero: truncated}
        firmness: proved
        when: As $r\to\infty$ and $p\to1$ with $r(1-p)/p\to\lambda>0$, the law tends to a zero-truncated Poisson
          law.
        detect: With both coefficients free and some count above one, the certificate proves that the finite-size
          profile increases throughout its domain and approaches the fitted zero-truncated Poisson law.
        status: PoissonLimit
        detect_firmness: proved
    modified:
      status: implemented
      regularity:
        - regime: zero probability at zero or one
          when: "p0 == 1 || (free(p0) && p0 == 0)"
          reason: "the zero probability lies on the edge of its range"
          source: "dev/research/evaluations/2026-10-31-inference-1-report.md#family-by-family-classification"
      certified: partial
      note: Existing conditional/hurdle/mixture fitter; every hold is forwarded.
      limits:
      - model: pois
        configuration: {zero: modified}
        firmness: proved
        when: The size $r$ tends to infinity and $p$ tends to one with $r(1-p)/p$ tending to a finite positive rate
          and $p_0$ unchanged.
        detect: Size and probability are free and the delegated positive-count certificate proves that its finite-size
          profile increases throughout the domain to the zero-truncated Poisson limit.
        status: PoissonLimit
        detect_firmness: proved
    inflated:
      status: implemented
      regularity:
        - regime: inflation at zero or one
          when: "pi == 1 || (free(pi) && pi == 0)"
          reason: "the inflation probability lies on the edge of its range"
          source: "dev/research/evaluations/2026-10-31-inference-1-report.md#family-by-family-classification"
      certified: partial
      note: Existing conditional/hurdle/mixture fitter; every hold is forwarded.
      limits:
      - model: pois
        configuration: {zero: inflated}
        firmness: proved
        when: The size $r$ tends to infinity and $p$ tends to one with $r(1-p)/p$ fixed and positive inflation.
        detect: Size and probability are free. With no zeros and positive held inflation, a certified
          ordinary-NB reduction gives the Poisson rate at the held inflation. Otherwise, a signed Poisson-tail
          bound and complete finite-rectangle cover select ZIP for free or positive held inflation.
          With free inflation, certified positive-count exclusion and strict NB comparison can also select ZIP.
          Unresolved comparisons retain witnesses without selecting a limit.
        status: ZipLimit
        detect_firmness: proved
        detect_proof: ["UnivariateML.NegBinomial.poisson_supremum", "dev/research/evaluations/2026-11-06-zinb-cert-report.md#implementation-and-mathematical-scope"]
      - model: pois
        firmness: proved
        when: The size $r$ tends to infinity and $p$ tends to one with $r(1-p)/p$ fixed, while inflation tends to
          zero.
        detect: Size and probability are free. Zero held inflation, no zeros with free inflation, or a
          proved zero deficit reduces the comparison to ordinary NB. With free inflation, a signed
          tail and complete rectangle cover or a strict positive-count and NB comparison can select
          the face at zero inflation. Unresolved comparisons retain witnesses without selecting a limit.
        status: PoissonLimit
        detect_firmness: proved
        detect_proof: ["UnivariateML.NegBinomial.poisson_supremum", "dev/research/evaluations/2026-11-06-zinb-cert-report.md#implementation-and-mathematical-scope"]
  truncate:
    status: implemented
    certified: 'yes'
    requires_held:
    - size
    domain_bounded: parent parameter domain
    note: Concave conditional exponential family; size held only.
    holds:
    - held: []
      status: not-implemented
      reason: General truncation requires size held; zero truncation also supports size free.
    limits:
    - when: prob tends to zero on a finite retained window
      detect: sample mean is at or above the limiting conditional mean
      name: finite-window negative-binomial zero-probability limit, with weights (size)_k/k!
      status: UpperLimit
      detect_firmness: proved
    - when: all observations equal the lowest retained integer above zero, outside the declared positive-truncation
        extension
      detect: sample is constant at the retained lower bound
      name: point mass at the lowest retained integer
      status: LowerLimit
      detect_firmness: proved
---

The negative binomial distribution models nonnegative counts with overdispersion relative to a Poisson distribution. The size $r$ need not be an integer. The probability $p$ determines the mean together with $r$, through $r(1-p)/p$.

## d/p/q/r

$P(X\le q)=I_p(r,q+1)$ takes the same routes as `pbeta`. Boost's incomplete beta loses digits as the shapes grow and returned NaN at means beyond about $10^8$. A count $q+1$ above $2^{53}$ carries a second word. At size one the CDF is the geometric closed form.

## Details

With both coefficients free and a positive sample mean, the probability profiles out as $p=r/(r+\bar x)$. The size estimate solves a scalar score equation. A finite solution exists exactly when the sample variance, computed with divisor $n$, exceeds the sample mean. Equality also gives an unattained Poisson supremum. Holding a positive size removes this escape. Holding a probability strictly below one leaves a strictly decreasing size score and a unique finite solution when a count is positive.

Size zero and probability one each describe the point mass at zero. These are attained members of the family, not escapes. All-zero samples therefore have a maximum, but the free pair of coefficients is not identified. Held size zero or held probability one is incompatible with positive observations. Holding both coefficients evaluates the likelihood without estimation.

## Existence and uniqueness proof

Let $x_1,\ldots,x_n$ be nonnegative integers, $n\ge1$, with
$m=\bar x>0$ and $v=n^{-1}\sum_i(x_i-m)^2$. This proof expands the
convexity construction of [Brøns and Jensen (1988), §§2–3](https://www.math.ku.dk/bibliotek/arkivet/preprints-fra-ims/1988/preprint_1988_-_no._8_br_ns__hans_and_jensen__s_ren_tolver_-_maximum_likelihood_estimation_in_the---.pdf).
It does not depend on the disputed Aragón–Eberly–Eberly proof. The
[source-access report](../../../../../dev/research/evaluations/2026-11-07-nb-proof-report.md)
distinguishes the inspected preprint from the published proofs and Wang's note.

For each $r>0$, strict concavity in $p$ gives the unique conditional
maximum $p(r)=r/(r+m)$. Write $f(r)=-\ell(r,p(r))$ and let
$\sum_{i,j}$ denote $\sum_{i=1}^n\sum_{j=0}^{x_i-1}$, with empty sums zero.
Then

$$
 f'(r)=n\log(1+m/r)-\sum_{i,j}\frac1{r+j},\qquad
 f''(r)=-\frac{nm}{r(r+m)}+\sum_{i,j}\frac1{(r+j)^2}.
$$

Use the increasing coordinate $b(r)=r\log(1+m/r)/m$, from $(0,\infty)$
onto $(0,1)$. Direct differentiation gives

$$
 b'(r)=\frac{\log(1+m/r)-m/(r+m)}m>0,\qquad
 b''(r)=-\frac{m}{r(r+m)^2}<0.
$$

We first prove a curvature inequality. For every integer $q\ge1$, set

$$T_q(r)=r(r+m)^2\sum_{k=0}^{q-1}(r+k)^{-2}.$$

Choose $d=\min(q-1,\lfloor m\rfloor)$. The telescoping identity

$$
 r\sum_{k=0}^d\frac1{(r+k)^2}
 =\frac{d+1}{r+d}+\sum_{k=1}^d\frac{k}{(r+k)^2(r+k-1)}
$$

holds by subtraction of consecutive $d$ values (and directly for $d=0$).
Consequently

$$
 T_q(r)=(d+1)\frac{(r+m)^2}{r+d}
 +\sum_{k=1}^d\frac{k(r+m)^2}{(r+k)^2(r+k-1)}
 +\sum_{k=d+1}^{q-1}\frac{r(r+m)^2}{(r+k)^2}.
$$

Every term has nonnegative second derivative. For the first term use
$(r+m)^2/(r+d)=r+2m-d+(m-d)^2/(r+d)$.
For $1\le k\le d\le m$, the logarithm of the positive middle factor has
second derivative

$$-\frac2{(r+m)^2}+\frac2{(r+k)^2}+\frac1{(r+k-1)^2}>0,$$

which implies strict convexity of that factor. Every final-sum index
satisfies $k>m$, and direct differentiation gives

$$
 \left[\frac{r(r+m)^2}{(r+k)^2}\right]''
 =\frac{2(m-k)(m-3k)r+4mk(k-m)}{(r+k)^4}>0.
$$

Strictness always holds: if $d=0$ the first term has positive curvature
because $m>0$; if $d\ge1$ a middle term does. Thus $T_q''(r)>0$.

Now define

$$
 h(r)=\frac{f''(r)}{b''(r)}
      =n(r+m)-\frac1m\sum_{i:x_i>0}T_{x_i}(r).
$$

At least one count is positive, so $h''<0$. Expanding the finite sums at
infinity gives the finite limit

$$
 h(\infty)=\frac{\sum_i x_i(x_i-1)-nm^2}{m}
          =\frac{n(v-m)}m.
$$

A strictly concave twice differentiable function with a finite limit at
infinity must have $h'(r)>0$ everywhere: if $h'$ were nonpositive at any
point, its strict decrease would make it bounded above by a negative
constant thereafter, contradicting the finite limit.

Since $f'(\infty)=b'(\infty)=0$ and their second derivatives are
integrable on $[r,\infty)$, their ratio is a weighted average:

$$
 G(r):=\frac{f'(r)}{b'(r)}
 =\frac{\int_r^\infty h(t)[-b''(t)]\,dt}
        {\int_r^\infty[-b''(t)]\,dt}>h(r).
$$

Both integrals converge because $h$ is bounded on this interval.
It follows that

$$G'(r)=\frac{b''(r)}{b'(r)}[h(r)-G(r)]>0.$$

Thus $f$ is strictly convex in $b$, although the original profile score
need not be monotone in $r$. If $a=\#\{i:x_i>0\}$, then
$f'(r)=-a/r+O(\log(1/r))$ near zero, so $G(0+)=-\infty$.
The same weighted-average formula gives $G(\infty)=n(v-m)/m$.
Continuity and strict increase therefore give exactly one root if
$v>m$, and none if $v\le m$. In the latter case $G(r)<0$ at every finite
$r$, including when $v=m$.

The profile score is $\ell_{\rm prof}'=-f'$. When $v>m$ it is strictly
positive before its unique root and strictly negative after it. The root
is therefore the unique global size maximum, and its unique profiled
probability completes the joint MLE. When $v\le m$ the profile increases
strictly to its unattained Poisson supremum. Indeed, for fixed integer $x$,

$$
 P_{r,p(r)}(x)=\frac{m^x}{x!}
 \left[\prod_{j=0}^{x-1}(1+j/r)\right](1+m/r)^{-(r+x)}
 \longrightarrow e^{-m}m^x/x!.
$$

Every unprofiled likelihood is bounded by its profile. With positive
observations the finite boundary members $r=0$ and $p=1$ have zero
likelihood, so none adds a maximizer. The size-zero endpoint of the
profile also has zero likelihood. If all observations are zero, instead,
$L=p^{nr}$ on the interior and its extension has maximum one precisely
on the union $r=0$ or $p=1$ in the declared parameter domain.

## R notes

Supplying `size` holds any finite nonnegative size, including fractional values. `size = NULL` estimates it, and `prob = NULL` estimates the probability. All-zero data with free size return `size = 0`, preserving a held probability or choosing `prob = 0.5` as a representative when both are free. With positive size held, all-zero data estimate `prob = 1`. These attained boundary fits are silent. For positive-mean data whose variance is no greater than their mean, the free fit stops and recommends `mlpois`.

## Decision history

2026-10-30 (adapter independence): the held-size/free-probability precision guard now lives in the core. A positive count total with `size/(size+mean(x))` rounding to one returns `PrecisionFailure`, preserving the former adapter rejection.

The profile score is positive near zero for nonzero, overdispersed data,
and negative for sufficiently large size: its leading large-size term is
proportional to the mean minus the population-form sample variance. The
existence and uniqueness proof below therefore places the finite maximizer
between any two sizes with opposite score signs.
The computed signs are floating-point approximations. The 2026-11-05 certificate below adds a practical sign margin and mandatory root enclosure; no outward-rounded interval arithmetic is claimed. Failure to find a usable bracket is a precision failure, not evidence of a Poisson escape.

2026-11-01 (variance cancellation): the raw-moment variance can fall below
its true value for large, tightly clustered counts. Before classifying a
sample as underdispersed the fitter recomputes its variance around the sample
mean. For example, the two counts $m-k,m+k$, with $m=k^2-1$, have mean $m$
and population variance $k^2$ exactly. This reduces cancellation in the
classification; it is not an exact-arithmetic certificate for every possible
input or platform.

## Scalar certificate

The uniqueness theorem quoted above means that any positive and negative
profile-score endpoints enclose the global maximizer. The held-probability
score is strictly decreasing and has the same property. `certificate.hpp`
uses the old solver only as a proposer; it doubles/halves until the signs
are resolved and bisects to a width below $1.9\,\mathrm{tol}$ times the
lower endpoint. If the midpoint sign is unresolved, it probes on either
side at the requested resolution. The Newton proposal can be retained
when its distances to both signed endpoints meet the tolerance. Otherwise,
the midpoint meets the size tolerance by the bracket width.
The profiled probability $r/(r+\bar x)$ increases with $r$ and has relative
sensitivity at most one, so the size enclosure also controls probability.

For integer counts, the score is evaluated through
$\psi(r+x)-\psi(r)=\sum_{j=0}^{x-1}(r+j)^{-1}$.
The implementation uses $r$ times the mean score to avoid small magnitudes.
Counts through 4096 use recurrence; larger counts use digamma at $r<16$,
and the Euler--Maclaurin expansion through the $r^{-10}$ term at $r\ge16$.
Near the Poisson face, when the dispersion numerator can be formed
exactly, the recurrence removes both the mean and the first-order
dispersion terms before summation. With $u=\bar x/r$, the logarithmic
term then uses the remainder $\log(1+u)-u+u^2/2$, evaluated by an
alternating series through degree 22 for $u\le1/8$. The remaining signed
first-order term is $(\bar x-S^2)/(2r)$. The omitted Euler--Maclaurin
term is bounded by $691r^{-11}/32760$ for this positive-real
asymptotic expansion. For samples with only large counts, the
Euler--Maclaurin integrals can also be centered at $\bar x$.
The linear terms in $z_i=(x_i-\bar x)/(r+\bar x)$ sum to zero,
leaving the remainders $\log(1+z_i)-z_i$ and the endpoint corrections.
The positive-real remainder and its sign are given in
[NIST DLMF 5.11(ii)](https://dlmf.nist.gov/5.11.ii). The two digamma
remainders have the same sign, so the error of their difference is bounded
by the larger first-neglected-term bound. The practical sign pad adds
$16\epsilon$ times the magnitude of the terms after cancellation;
the small-$r$ digamma route adds a separate pad depending on both
digamma magnitudes. This certificate is exact in arithmetic conditional on
the comparisons, with this practical floating-point margin; it does not
prove a universal libm error bound or use outward-rounded intervals.

The dispersion decision is guarded by a centered-moment comparison.
Ordinary integer-moment products within $2^{53}$ permit exact equality;
otherwise a comparison within a $256\epsilon$ scale allowance stops.
Unresolved root signs, nonfinite arithmetic, a probability rounding to one,
or exhaustion of $128\min(\mathrm{maxit},100000)$ certificate evaluations
return `PrecisionFailure`. Near the Poisson limit, the fitted probability
can round enough to put the represented point below the Poisson likelihood.
A comparison with a floating-point margin reports a precision failure and
retains the finite witness in that case. A numerical search cap never diagnoses a
Poisson limit. The genuine `Underdispersed` stop includes the Poisson mean
and log likelihood in `StopDetail`; the binding exposes these on the error.

The certificate transfers to an actual call of `nbinom_mle` made by another
family. It does not certify a truncated/mixture likelihood, an outer search,
or a caller that discards failure statuses. No other family's certification
claim is changed here.

### Probability evaluation near the Poisson limit

At fixed mean and large size, subtracting `logGamma(size)` from `logGamma(size+x)` loses the finite rising-factorial correction. The PMF uses the shared shifted gamma-ratio expansion; the exact size and count enter before the nearly equal gamma terms are combined.

Every fit reports the sum of this PMF at the returned coefficients, with a held
size as well. Summing log-gamma differences instead is wrong by 0.42 for the
counts 0, 1, 5 at size $10^{14}$. Tests compare held sizes from $10^6$ to
$10^{14}$ with 50-digit references (#184).

### Concentrated count density

The identity mass(k;r,p) = p*beta_density(p;r,k+1)/(r+k) retains the beta mean displacement without subtracting a large gamma normalizer. The branch requires an exact k+1 and a finite r+k; the zero-count mass is evaluated directly as p^r.

For larger counts whose unit shift rounds away, the mass instead uses a gamma-binomial split with two nonnegative deviances. A scaled product expansion retains p*(r+k)-r without forming an overflowing sum. The log normalizer uses log(r+k) through a ratio and a sum; all Stirling arguments are at least 16.

The positive-conditioned law at prob = 1 is the point mass at one for every size, so estimating size there is not unique. Zero-modified fits inherit this lack of identification when positive observations occur; without any positive observations, every free parent coordinate is unidentified.

For held positive size $r$ and a finite retained count window, the
excluded $p=0$ law has mass proportional to $(r)_k/k!$. The limit
condition identifies this law by its size and integer cuts and carries
its conditional log likelihood. At size one it is the discrete uniform.

### Fixed zero inflation

For mixed samples with overall mean $a$ and positive mean $b$, hold inflation $\pi<1$ and size $r>0$. The [uniqueness criterion](../../../../../dev/research/evaluations/2026-12-16-inflated-counts.md) gives one fit for every such hold unless $b-a>(\sqrt{1+a/r}+\sqrt{1+b/r})^2$. In that case exactly one inflation probability gives two global fits and every other one gives a unique fit. In particular, the fit is always unique on mixed samples at $0<r\le 1$.

### Fixed parent probability and free size

With positives and $0<p<1$ fixed, the [inflated size likelihood](../../../../../dev/research/evaluations/2026-12-16-inflated-size.md#held-inflation) has at most two winners. If two sizes can win together, exactly one held inflation produces that tie. Fitting inflation jointly gives a unique fit. The [positive-truncated score](../../../../../dev/research/evaluations/2026-12-16-inflated-size.md#positive-truncation-and-hurdle-models) decreases strictly, with an explicit test for the size-zero logarithmic endpoint. This also determines the size in the zero-modified model.

### Zero inflation with both parent parameters free

With positives, [varying held inflation](../../../../../dev/research/evaluations/2026-12-16-inflated-joint.md#negative-binomial-with-held-inflation) gives a finite sequence of switches between winning branches. On [$(0,6,14)$](../../../../../dev/research/evaluations/2026-12-16-inflated-joint.md#two-finite-global-fits-on-three-observations) exactly one inflation gives two finite fits. With inflation free, a [histogram-based rule](../../../../../dev/research/evaluations/2026-12-16-inflated-joint.md#negative-binomial-with-free-inflation) counts winners using monotone equations and exact real comparisons. Universal uniqueness with positives remains open. These results do not change the numerical certificate.

The [exact binary64 experiment](../../../../../dev/validation/rounding/exact.md)
checks the free probability at fixed size.

The [native binary64 pilot](../../../../../dev/validation/rounding/native/exact64.md)
records supported holds and exact integer rounding checks for this family.

With binary64 size held, a probability rounded to one remains admissible.
The [Lean model](../../../../../dev/lean/UnivariateML/Family/NegBinomialFit.lean)
proves the outcome and nearest-even rounding for unique fits.
The [replay](../../../../../dev/validation/rounding/native/exact64.md#final-three-configurations)
checks agreement with C++ on selected inputs.

## Joint binary64 validation

The [paired count pilot](../../../../../dev/validation/rounding/count_fit.md)
checks both free coefficients using exact harmonic sums and bounded logarithms at size and transformed probability cuts.
The [native pilot](../../../../../dev/validation/rounding/native/count64.md) adds C++ search and Lean replay.
Lean derives both roundings and uniqueness from acceptance of the joint check.
The package fitting contract is unchanged.
