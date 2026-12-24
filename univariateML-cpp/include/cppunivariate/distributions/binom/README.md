---
id: binom
inference_numeric:
  - regime: interior
    available: true
    condition: "known integer size >= 1, 0 < prob < 1; prob free and size held"
    classification: "dev/roadmap/2026-10-30-inference-and-dqm.md#standard-models"
  - regime: boundary or limit
    available: false
    condition: "size = 0, prob = 0 or prob = 1"
    reason: "the law is degenerate, so the probability information is zero; unknown size is discrete"
    classification: "dev/roadmap/2026-10-30-inference-and-dqm.md#standard-models"
regularity:
  - regime: integer coefficient
    when: "free(size)"
    affects: [size]
    reason: "an integer coefficient has no root-n normal limit"
    source: "dev/research/asymptotics-coverage/coverage.csv"
  - regime: size zero
    when: "size == 0"
    reason: "the probability is not identified"
    source: "dev/research/evaluations/2026-11-04-dqm-c-report.md#exact-information-rank-exceptions"
  - regime: boundary of the parameter space
    when: "free(prob) && (prob == 0 || prob == 1)"
    reason: "the estimate lies on the edge of the parameter space, where its limit is not normal"
    source: "dev/research/asymptotics-coverage/coverage.csv"
name: Binomial
support: {type: integer, lower: "0", upper: "size", closed: [true, true]}
params:
- name: size
  symbol: 'n'
  role: trials
  domain: '[0, inf)'
  simulate: 10.0
  integer: yes
  kind: design
- name: prob
  symbol: 'p'
  role: probability
  domain: '[0, 1]'
  simulate: 0.5
  kind: regular
r:
  density: core_dbinom
  sampler: stats::rbinom
  control:
    size: "Optional fixed number of trials; NULL estimates size."
    tol: Relative padding for the held-probability size search tail bound. The signed integer bracket is searched to adjacent integers.
    iterlim: "Allows min(iterlim, 100000) solver steps and 128 times that many work units for each of the two joint profile certificates."
    prob: "Optional fixed probability in `[0, 1]`; NULL estimates it."
log_density: "loggamma(size + 1) - loggamma(x + 1) - loggamma(size - x + 1) + x*log(prob) + (size - x)*log(1 - prob)"
limits:
  - model: pois
    firmness: proved
    when: The trial count tends to infinity and the probability tends to zero with $np=\bar x>0$ fixed
    detect: Both $n$ and $p$ are free and $0<\bar x\le m^{-1}\sum_i(x_i-\bar x)^2$, where $m$ is sample size
    status: Underdispersed
    detect_firmness: proved
    proof: ["UnivariateML.BinomialSize.exp_profile_eq_sampleLikelihood", "UnivariateML.BinomialSize.profile_tendsto_poisson"]
    detect_proof: ["UnivariateML.BinomialSize.joint_mle_iff_underdispersion", "UnivariateML.BinomialSize.profile_lt_poisson_of_overdispersion", "UnivariateML.BinomialSize.profile_sSup_eq_poisson"]
references:
  - "Johnson, N. L., Kemp, A. W., and Kotz, S. (2005). Univariate Discrete Distributions (3rd ed.). Wiley. doi:10.1002/0471715816."
  - "Olkin, I., Petkau, A. J., and Zidek, J. V. (1981). A comparison of n estimators for the binomial distribution. Journal of the American Statistical Association, 76(375), 637-642. doi:10.1080/01621459.1981.10477697."
  - "Carroll, R. J. and Lombard, F. (1985). A Note on N Estimators for the Binomial Distribution. Journal of the American Statistical Association, 80(390), 423-426."
  - "DasGupta, A. and Rubin, H. (2005). Estimation of binomial parameters when both n,p are unknown. Journal of Statistical Planning and Inference, 130(1-2), 391-404."
  - "DeRiggi, D. F. (1983). Unimodality of Likelihood Functions for the Binomial Distribution. Journal of the American Statistical Association, 78(381), 181–183. doi:10.1080/01621459.1983.10477949."
  - "Wang, Y. (1995). Characterizations Based on Conditional Structure and Their Statistical Application. Dissertation, Bowling Green State University, §5.3."
fit_args:
  size: ~
examples: |
  set.seed(1)
  x <- rml(200, mlbinom())
  mlbinom(x, size = 10)

summary: The binomial distribution counts successes in a fixed number of independent trials with a common success probability.
classification: classical
classification_reason: A standard model for success counts from independent trials with a common success probability.
aliases: []
key_references:
- 1
- 2

group: Poisson, binomial and negative binomial
construction:
- base
relations:
  special_case_of:
  - family: cmb
    at:
      size: size
      prob: prob
      nu: 1
    when: size <= 10000000
  - family: binom
    at:
      size: size
      prob: prob
      pi: 0
    configuration:
      kernel: zib
      zero: inflated
    coefficient_map:
      size: size
      prob: prob
      pi: 0
  - family: binom
    at:
      size: size
      prob: prob
    configuration:
      kernel: tbinom
      truncate:
      - max(0, floor(-1)+1)
      - floor(size)
    coefficient_map:
      size: size
      prob: prob
      a: -1
      b: size
  - family: binom
    at:
      size: size
      prob: prob
      p0: 0
    source_configuration:
      kernel: ztbinom
      zero: truncated
      coefficient_map:
        size: size
        prob: prob
    configuration:
      kernel: zmbinom
      zero: modified
    coefficient_map:
      size: size
      prob: prob
      p0: 0
  truncation_of:
  - family: binom
    at:
      size: size
      prob: prob
    source_configuration:
      kernel: tbinom
      truncate:
      - max(0, floor(a)+1)
      - floor(b)
      coefficient_map:
        prob: prob
        size: size
  modification_of:
  - family: binom
    at:
      size: size
      prob: prob
    type: zero-inflated
    mass: pi
    source_configuration:
      kernel: zib
      zero: inflated
      coefficient_map:
        size: size
        prob: prob
        pi: pi
  - family: binom
    at:
      size: size
      prob: prob
    type: zero-modified
    mass: p0
    source_configuration:
      kernel: zmbinom
      zero: modified
      coefficient_map:
        size: size
        prob: prob
        p0: p0
  - family: binom
    at:
      size: size
      prob: prob
    type: zero-truncated
    source_configuration:
      kernel: ztbinom
      zero: truncated
      coefficient_map:
        size: size
        prob: prob
fit:
  method: integer-search
  certified: partial
  note: 'binom/README.md, Details; binom/mle.hpp. The joint fit certifies the integer maximum with Taylor models of the profile increment, or else with a Poisson tail bound and finite interval comparisons.
    Held-probability comparisons certify a pair or a strict winner when resolved. An unresolved comparison leaves a successful search candidate uncertified.'
areas:
- counts and ecology
existence:
  uniqueness: unknown
  statement: >-
    For a nonempty sample of nonnegative integer counts with positive mean,
    a finite MLE with both $n$ and $p$ free exists exactly when
    $\bar x>v$, where $v=m^{-1}\sum_i(x_i-\bar x)^2$ and $m$ is sample size.
    All-zero data also attain a maximum, but do not identify the parameters.
    With probability held, integer maximizers need not be unique. Joint positive-mean multiplicity remains open. With $n>0$ held at an integer
    at least $\max_i x_i$, $\hat p=\bar x/n$ is unique.
    Holding $n=0$ requires all-zero data and leaves $p$ unidentified.
    With $0<p<1$ held, a finite integer maximum exists, possibly at two
    adjacent sizes. Holding $p=0$ requires all-zero data and leaves $n$
    unidentified. Holding $p=1$ requires constant counts and fixes $n$
    to that count. With both coefficients held, the observations must
    have positive probability under the supplied model.
  reason: >-
    The positive-mean existence criterion follows from the Poisson comparison.
    Wang (1995, §5.3) identified a gap in DeRiggi’s (1983) unimodality argument.
    A strict Poisson witness bounds the tail, leaving finitely many sizes to compare.
    For a held interior probability, the adjacent
    log-likelihood difference is
    $m\log(1-p)-\sum_i\log(1-x_i/(n+1))$.
    It is strictly decreasing when some count is positive and tends to
    $m\log(1-p)<0$, certifying a finite maximum and at most two adjacent
    maximizers. For example, counts all equal to one and held $p=1/2$
    give equal maxima at $n=1$ and $n=2$. All-zero counts give a decreasing
    likelihood in $n$ for held $0<p<1$. The held-size result follows from
    the Bernoulli log likelihood. The uniqueness label does not assert a
    unique joint integer estimate for every sample.

modifiers:
  zero:
    truncated:
      status: implemented
      regularity:
        - regime: size one
          when: "size == 1"
          reason: "the free coefficients are not identified at size one"
          source: "dev/research/evaluations/2026-11-04-dqm-c-report.md#exact-information-rank-exceptions"
      certified: partial
      note: Existing conditional/hurdle/mixture fitter; every hold is forwarded.
      limits:
      - model: pois
        configuration: {zero: truncated}
        firmness: proved
        when: As $n\to\infty$ and $p\to0$ with $np\to\lambda>0$, the positive-count law tends to a zero-truncated
          Poisson law.
        detect: For free size and probability, a certified $\sum_i x_i(x_i-1)/\sum_i x_i>\lambda$ at the
          mean-matched positive-Poisson rate proves the escape directly. If the sign is unresolved, the
          signed-tail and finite-prefix certificate can still decide it.
        status: PoissonLimit
        detect_firmness: proved
        proof: ["dev/research/evaluations/2026-11-25-tbinom-math-report.md#profile-and-limit"]
        detect_proof: ["dev/research/evaluations/2026-11-25-tbinom2-math-report.md#the-moment-envelope-for-pure-zero-truncation", "dev/research/evaluations/2026-11-25-tbinom-math-report.md#a-finite-decision-certificate"]
    modified:
      status: implemented
      regularity:
        - regime: zero probability at zero or one
          when: "p0 == 1 || (free(p0) && p0 == 0)"
          reason: "the zero probability lies on the edge of its range"
          source: "dev/research/evaluations/2026-10-31-inference-1-report.md#family-by-family-classification"
        - regime: size one
          when: "size == 1 && free(prob)"
          reason: "the free coefficients are not identified at size one"
          source: "dev/research/evaluations/2026-11-04-dqm-c-report.md#exact-information-rank-exceptions"
      certified: partial
      note: Existing conditional/hurdle/mixture fitter; every hold is forwarded.
      limits:
      - model: pois
        configuration: {zero: modified}
        firmness: proved
        when: As $n\to\infty$ and $p\to0$ with $np\to\lambda>0$, the positive-count law tends to a zero-truncated
          Poisson law. The zero probability $p_0$ remains fixed, giving a zero-modified Poisson law.
        detect: The positive-count fit certifies escape by the factorial-moment comparison or the signed-tail
          and finite-prefix comparison. The Bernoulli zero-indicator likelihood uses the same held or fitted zero probability.
        status: PoissonLimit
        detect_firmness: proved
        proof: ["dev/research/evaluations/2026-11-25-tbinom-math-report.md#profile-and-limit"]
        detect_proof: ["dev/research/evaluations/2026-11-25-tbinom2-math-report.md#the-moment-envelope-for-pure-zero-truncation", "dev/research/evaluations/2026-11-25-tbinom-math-report.md#a-finite-decision-certificate"]
      - model: pois
        configuration: {zero: modified}
        firmness: proved
        when: As $n\to\infty$ and $p\to0$ with $np\to\lambda>0$, the positive-count law tends to a zero-truncated
          Poisson law. The zero probability $p_0$ remains fixed, giving a zero-modified Poisson law.
        detect: The positive-count fit certifies escape by the factorial-moment comparison or the signed-tail
          and finite-prefix comparison. The Bernoulli zero-indicator likelihood uses the same held or fitted zero probability.
        status: PoissonLimit
        fixed:
        - p0
        detect_firmness: proved
        proof: ["dev/research/evaluations/2026-11-25-tbinom-math-report.md#profile-and-limit"]
        detect_proof: ["dev/research/evaluations/2026-11-25-tbinom2-math-report.md#the-moment-envelope-for-pure-zero-truncation", "dev/research/evaluations/2026-11-25-tbinom-math-report.md#a-finite-decision-certificate"]
    inflated:
      status: implemented
      regularity:
        - regime: inflation at zero or one
          when: "pi == 1 || (free(pi) && pi == 0)"
          reason: "the inflation probability lies on the edge of its range"
          source: "dev/research/evaluations/2026-10-31-inference-1-report.md#family-by-family-classification"
        - regime: size one
          when: "size == 1 && free(prob) && free(pi)"
          reason: "the free coefficients are not identified at size one"
          source: "dev/research/evaluations/2026-11-04-dqm-c-report.md#exact-information-rank-exceptions"
      certified: partial
      note: Existing conditional/hurdle/mixture fitter; every hold is forwarded.
      limits:
      - model: pois
        configuration: {zero: inflated}
        firmness: proved
        when: The trial count $n$ tends to infinity and $p$ tends to zero with $np$ tending to a finite positive
          rate.
        detect: The relaxed zero-modified signed-tail and finite-prefix certificate proves an admissible ZIP face
          wins; samples without zeros delegate to the ordinary binomial certificate. Noninflated faces also use
          a compact rate certificate that proves inflation is inactive near the Poisson optimum. Other comparisons
          remain unresolved.
        status: ZipLimit
        detect_firmness: proved
      - model: pois
        configuration: {zero: inflated}
        firmness: proved
        when: The trial count $n$ tends to infinity and $p$ tends to zero with $np$ tending to a finite positive
          rate.
        detect: Zero inflation or a sample without zeros delegates to the binomial face decision, retaining held
          inflation. With observed zeros and nonzero held inflation, an inflation-uniform or localized signed rate
          bound and complete prefix exclusion prove the held ZIP face wins; otherwise the comparison remains unresolved.
        status: ZipLimit
        fixed:
        - pi
        detect_firmness: proved
      - model: pois
        configuration: {zero: inflated}
        firmness: proved
        when: As trial count tends to infinity and success probability tends to zero with their product fixed, the
          law tends to zero-inflated Poisson with the same inflation.
        detect: Signed tail and complete finite-prefix exclusion prove escape, while the held-inflation ZIP certificate
          cannot order multiple face-rate maxima at its comparison margin.
        status: FaceTie
        fixed:
        - pi
        detect_firmness: proved
  truncate:
    status: implemented
    regularity: []
    certified: 'partial'
    domain_bounded: parent parameter domain
    note: Fixed-size concavity and free-size Poisson-face certificates. For a lower-only positive window
      with matched Poisson rate at most $6/5$, strict adjacent step signs certify a unique winning size.
      Unresolved comparisons retain the uncertified search fallback.

    limits:
    - name: point mass at lowest support point
      firmness: proved
      when: With size fixed, $p\to0$ on a nonsingleton window whose lowest retained count is positive.
      detect: Size is held, probability is free, and every observation equals the strictly positive lowest count
        of a nonsingleton retained window.
      status: LowerPointMass
      detect_firmness: proved
    - name: point mass at highest support point
      firmness: proved
      when: With size fixed, $p\to1$ on a nonsingleton window whose highest retained count is below $n$.
      detect: Size is held, probability is free, and every observation equals the highest count of a nonsingleton
        retained window below $n$.
      status: UpperPointMass
      detect_firmness: proved
    - name: point mass at highest support point
      firmness: proved
      when: The size satisfies $n\to\infty$ with $0<p<1$ held and a finite upper truncation bound.
      detect: Size is free, probability is held strictly between zero and one, and constant data equal the finite
        upper truncation edge and no feasible size can make the retained support singleton.
      fixed:
      - prob
      status: UpperPointMass
      detect_firmness: proved
    - model: pois
      configuration: {truncate: [a, b]}
      firmness: proved
      when: The size satisfies $n\to\infty$ and $p\to0$ with $np$ tending to a finite positive rate on the same
        truncation window.
      detect: On effective window $[1,\infty)$, the positive-Poisson moment comparison can prove escape directly.
        Otherwise a signed tail with finite-prefix exclusion or an exact finite-window moment certificate can
        prove escape. An unresolved comparison can retain an uncertified finite fit.
      fixed: []
      status: TpoisLimit
      detect_firmness: proved
      proof: ["dev/research/evaluations/2026-11-25-tbinom-math-report.md#profile-and-limit"]
      detect_proof: ["dev/research/evaluations/2026-11-25-tbinom2-math-report.md#the-moment-envelope-for-pure-zero-truncation", "dev/research/evaluations/2026-11-25-tbinom-math-report.md#a-finite-decision-certificate"]
    - model: pois
      configuration: {truncate: [a, b]}
      firmness: proved
      when: The size satisfies $n\to\infty$ and $p\to0$ with $np$ tending to a finite positive rate on the same
        truncation window.
      detect: On effective window $[1,\infty)$, the positive-Poisson moment comparison can prove escape directly.
        Otherwise a signed tail with finite-prefix exclusion or an exact finite-window moment certificate can
        prove escape. An unresolved comparison can retain an uncertified finite fit.
      fixed:
      - a
      status: TpoisLimit
      detect_firmness: proved
      proof: ["dev/research/evaluations/2026-11-25-tbinom-math-report.md#profile-and-limit"]
      detect_proof: ["dev/research/evaluations/2026-11-25-tbinom2-math-report.md#the-moment-envelope-for-pure-zero-truncation", "dev/research/evaluations/2026-11-25-tbinom-math-report.md#a-finite-decision-certificate"]
    - model: pois
      configuration: {truncate: [a, b]}
      firmness: proved
      when: The size satisfies $n\to\infty$ and $p\to0$ with $np$ tending to a finite positive rate on the same
        truncation window.
      detect: On effective window $[1,\infty)$, the positive-Poisson moment comparison can prove escape directly.
        Otherwise a signed tail with finite-prefix exclusion or an exact finite-window moment certificate can
        prove escape. An unresolved comparison can retain an uncertified finite fit.
      fixed:
      - b
      status: TpoisLimit
      detect_firmness: proved
      proof: ["dev/research/evaluations/2026-11-25-tbinom-math-report.md#profile-and-limit"]
      detect_proof: ["dev/research/evaluations/2026-11-25-tbinom2-math-report.md#the-moment-envelope-for-pure-zero-truncation", "dev/research/evaluations/2026-11-25-tbinom-math-report.md#a-finite-decision-certificate"]
    - model: pois
      configuration: {truncate: [a, b]}
      firmness: proved
      when: The size satisfies $n\to\infty$ and $p\to0$ with $np$ tending to a finite positive rate on the same
        truncation window.
      detect: On effective window $[1,\infty)$, the positive-Poisson moment comparison can prove escape directly.
        Otherwise a signed tail with finite-prefix exclusion or an exact finite-window moment certificate can
        prove escape. An unresolved comparison can retain an uncertified finite fit.
      fixed:
      - a
      - b
      status: TpoisLimit
      detect_firmness: proved
      proof: ["dev/research/evaluations/2026-11-25-tbinom-math-report.md#profile-and-limit"]
      detect_proof: ["dev/research/evaluations/2026-11-25-tbinom2-math-report.md#the-moment-envelope-for-pure-zero-truncation", "dev/research/evaluations/2026-11-25-tbinom-math-report.md#a-finite-decision-certificate"]
---

The binomial distribution models the number of successes in a fixed number of independent Bernoulli trials.

## d/p/q/r

### Concentrated count density

The identity mass(k;n,p) = beta_density(p;k+1,n-k+1)/(n+1) replaces three large log-gamma terms with the beta density's compensated physical mean displacement. All three count increments must be exact in binary64 before this branch applies.

Counts below 16 use the finite binomial product directly, including Poisson limits with arbitrarily large represented trial counts. Once adding one ceases to be exact, two nonnegative binomial deviances replace the shifted-beta identity. FMA retains np-k; Stirling remainders at counts at least 16 bound the normalizer truncation.

### Distribution function

$P(X\le q)$ is the upper tail of a beta law with shapes $q+1$ and $n-q$ at the success probability. It takes the same routes as `pbeta`, because Boost's incomplete beta loses digits as the shapes grow: the relative error was $2\times10^{-7}$ at $n=10^{13}$. Shapes above $2^{53}$ carry a second word, which moves the two-word success probability so that the distance $(a+b)x-a$ from the mean stays exact. Central tails become NaN near sizes of $10^{40}$, where the shared beta expansion no longer resolves its argument.

The sampler inverts Boost's distribution function for sizes below $2\times10^5$, where it is accurate and defines the existing streams, and this one above.

## Details

The trial count $n$ is a nonnegative integer and $p$ is the common success
probability. Holding the trial count estimates only the probability and
requires $n\ge\max_i x_i$. With $n>0$, the estimate is $\bar x/n$.
At $n=0$, only zero counts are possible and the probability is unidentified.

When both coefficients are free, the fit profiles the probability at
$\bar x/n$ and searches the integer trial counts. For positive-mean data,
a finite maximum exists exactly when the sample mean exceeds the variance
computed with divisor equal to sample size. Otherwise the supremum is the
Poisson limit. The comparison is the exact integer test $nS+S^2\le nQ$ with $S=\sum x_i$, $Q=\sum x_i^2$, in 128-bit integers (binary64 misdecides exact ties such as $(68,56,51,51,44,43,49,59,53)$, where mean and variance are both $158/3$); samples of $2^{32}$ or more observations, or a compiler without 128-bit integers, use the binary64 ratio. Wang (1995, §5.3, Example 5.3.1) identified a gap in the
unimodality argument of [DeRiggi (1983)](https://doi.org/10.1080/01621459.1983.10477949).
The profile need not be unimodal: with one zero and 177 copies of 100 it has
strict local maxima at sizes 100 and 103, and 103 is the global maximum. The
joint estimate is certified without a unimodality theorem. A certificate built
on Taylor models of the per-observation profile increment runs first. It
proves a strict global maximizer with a number of model builds logarithmic in
$\max_i x_i$. Classifying the increment signs adds work that depends on how
close the increment comes to a double zero and grows logarithmically with the
fitted size. It declines on tied or
unresolved candidate heights, on increments too small for its floating-point
margins, and on an exhausted budget. For one zero and $h$ copies of $h$
(fitted size about $h^2/3$) it certified $h=3\times10^7$ and declined at
$h=10^8$ with long-double intermediates. The double-only build certified
$h=10^6$ and declined at $h=10^7$.
A Poisson tail bound with finite interval comparisons then runs on its own
budget. That scan can prove exact ties, but its work grows with the fitted
size.
If neither certificate closes, the search candidate is returned flagged
uncertified. When the scan has found a strictly higher size but cannot
finish, the refuted candidate is not returned and the fit reports
non-convergence.
[Taylor certificate](../../../../../dev/research/evaluations/2026-11-29-binom-fastcert-report.md) ·
[Finite scan](../../../../../dev/research/evaluations/2026-11-29-binom-scan-report.md)

For all-zero data the maximum is attained exactly on $n=0$ or $p=0$, intersected with the holds.
Constant positive counts give $n=\bar x,p=1$.

A held probability is preserved exactly. For $0<p<1$, adjacent likelihood
ratios decrease strictly when any count is positive. An exact adjacent
ratio of one therefore identifies the full maximizing pair. The fitter
checks both feasible neighbors of the proposed size using the dyadic
value of the held probability and reports the smaller size with both
maximizers. A singleton requires strict signs on the feasible sides.
When exact ordering and the floating-point margin both leave a sign
unresolved, the search candidate is flagged uncertified.
[Exact size-tie derivation](../../../../../dev/research/evaluations/2026-11-25-binom-ties-math-report.md).
Boundary
probabilities require positive likelihood for the observations. Holding
$p=0$ requires all-zero data and leaves the trial count unidentified,
represented by zero. Holding $p=1$ requires constant counts and sets the
trial count to that value. With a held zero trial count and free probability,
the reported probability is zero by convention.

The estimated trial count can be unstable. Alternatives are discussed by
Carroll and Lombard (1985) and DasGupta and Rubin (2005). These references
concern estimation choices rather than a guarantee of numerical accuracy.

## R notes

Supply `size` explicitly. A numeric value holds the trial count, while
`size = NULL` requests its estimation. Supplying `prob` holds the success
probability. When both are free and the Poisson supremum is not attained,
the fit stops with advice to use `mlpois` or supply `size`.

The integer searches stop on exhaustion of `iterlim`. The free-size search
has no fixed magnitude cap, but finite arithmetic can limit resolvable
integer sizes. Raising `iterlim` addresses a work-budget failure and does
not guarantee resolution of every mathematical maximum. The held-probability
search also stops if its integer-resolution guard is reached.

## Decision history

### Diagnostic status contract (2026-10-31)

Invalid and empty samples carry non-success statuses, including delegate paths.
See the [shared diagnostic contract](../../../../../dev/validation/diagnostics.md)
and the appended TASK-132 cases in `test.cpp`.

### Double-width intermediate likelihood (2026-11-01)

When the maximum observed count is at most 100000 and intermediates are
double-width, the likelihood
forms the falling-factorial correction as a sum of `log1p(-j/size)` and
combines the size powers with the fitted probability. This avoids subtracting
large log-gamma values. Prefix sums make this O(maximum count + number of
distinct observations) in work and O(maximum count) in temporary memory.
Larger counts retain the existing calculation; its accuracy on double-width
targets is an open validation gap. The large-size
profile comparison in `test.cpp` exercises the moderate-count path.

At large counts, a difference of log-gamma values can lose the likelihood
accuracy even after the integer maximizer is found. Final values sum the
stable binomial log mass at the returned size and probability in both
precision modes.

The integer size fit reports a singleton if the computed increments on either side of the winner have strict signs with a roundoff margin. At the smallest admissible size only the outgoing increment is needed. Exact atom and adjacent-size sets use their analytic cardinality.

After positive conditioning, size one gives a point mass at one for every prob, and prob zero gives that same law at every positive size. In the inflated size-one law only the product (1-pi)*prob is observed; when both coordinates are free and the empirical success probability is below one, their maximum is not unique.

On a finite window whose upper endpoint is the sample maximum, every feasible
size gives the same conditioning support. After matching the conditional
mean, each finite binomial law is smaller in convex order than the Poisson
limit. The ratio of their conditional weights has increasing adjacent ratios,
and equal means force the required two-crossing pattern. If the empirical
distribution itself dominates the fitted Poisson law in convex order, the
size-profile derivative is strictly positive. Its score is the difference in
expectations of the strictly convex function
$k\mapsto\sum_{j<k}(n-j)^{-1}$. This provides a Poisson-face certificate without
covering an integer prefix up to a size cutoff.

On a window retaining exactly two adjacent counts $L,L+1$, with both
counts observed and both parent coefficients free, every integer
$n\ge L+1$ attains at $p=A/(n-L+A)$, where $A=(L+1)$ times the
observed frequency ratio of $L+1$ to $L$. The fit reports this
integer-indexed maximizer set.

### Fixed zero inflation

For mixed samples with overall mean $a$ and positive mean $b$, hold inflation $\pi<1$ and size $N>0$. The [uniqueness criterion](../../../../../dev/research/evaluations/2026-12-16-inflated-counts.md) gives one fit for every such hold unless $b-a>(\sqrt{1-a/N}+\sqrt{1-b/N})^2$. In that case exactly one inflation probability gives two global fits and every other one gives a unique fit. For example, [two observations](../../../../../dev/research/evaluations/2026-12-16-inflated-counts.md#a-golden-ratio-example) can give a tie between $p=(\sqrt 5-1)/2$ and $p=1$.

### Fixed parent probability and free size

With at least one positive count and both probability and inflation held, [at most four sizes win](../../../../../dev/research/evaluations/2026-12-16-inflated-size.md#held-inflation). The sample $(0,9)$ at $p=1/2$ and $\pi=3/32771$ gives [exactly sizes 13 through 16](../../../../../dev/research/evaluations/2026-12-16-inflated-size.md#the-four-winners). Freeing inflation leaves at most two consecutive sizes. These counts describe the mathematical maximizing set, independently of numerical search budgets.

### Fixed inflation with both parent parameters free

With positives, a [finite size cutoff](../../../../../dev/research/evaluations/2026-12-16-inflated-joint.md#binomial-with-held-inflation) covers every fit even at equality with the ZIP limit. The mathematical comparison terminates for algebraic inflation. As inflation increases, winning sizes decrease weakly. One [33-count sample](../../../../../dev/research/evaluations/2026-12-16-inflated-joint.md#infinitely-many-binomial-switches) visits every sufficiently large size with infinitely many exact ties between neighbors. The numerical fitter retains its existing search budget.

The [exact binary64 experiment](../../../../../dev/validation/rounding/exact.md)
checks the free probability at fixed size.

The [native binary64 pilot](../../../../../dev/validation/rounding/native/exact64.md)
records supported holds and exact integer rounding checks for this family.

The [executable Lean model](../../../../../dev/lean/UnivariateML/Family/CountFit.lean)
covers the binomial probability at held integer size. See the
[rounding proof scope and native replay](../../../../../dev/validation/rounding/native/exact64.md#ten-additional-configurations)
for domain flags, arithmetic assumptions and test cases.
