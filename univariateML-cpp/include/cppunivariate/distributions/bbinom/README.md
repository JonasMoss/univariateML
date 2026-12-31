---
id: bbinom
inference_numeric:
  - regime: "size zero"
    available: false
    condition: "known integer size = 0 held; the law is a point mass and every regular score is zero"
    reason: "The free information is structurally singular; neither observed nor sandwich covariance can be inverted"
    classification: "univariateML-cpp/include/cppunivariate/core/inference.md#finite-support-rank-and-known-design-submodels"
  - regime: "size one with one shape known"
    available: true
    condition: "known size = 1; exactly one positive finite shape free; the other shape known; rank one for the two-shape model; the scalar known-nuisance submodel is identifiable"
    classification: "univariateML-cpp/include/cppunivariate/core/inference.md#finite-support-rank-and-known-design-submodels"
  - regime: "size one with both shapes free"
    available: false
    condition: "known size = 1; both positive finite shapes free; DQM and pointwise C2 hold, but joint information has rank one and covariance is singular"
    reason: "The free information is structurally singular; neither observed nor sandwich covariance can be inverted"
    classification: "univariateML-cpp/include/cppunivariate/core/inference.md#finite-support-rank-and-known-design-submodels"
  - regime: "primary interior"
    available: true
    condition: "known integer size >= 2 held; finite alpha > 0 and beta > 0; either or both free"
    classification: "univariateML-cpp/include/cppunivariate/core/inference.md#finite-support-rank-and-known-design-submodels"
regularity:
  - regime: integer coefficient
    when: "free(size)"
    affects: [size]
    reason: "an integer coefficient has no root-n normal limit"
    source: "dev/research/asymptotics-coverage/coverage.csv"
  - regime: size zero or one
    when: "size == 0 || (size == 1 && free(alpha) && free(beta))"
    reason: "the free shapes are not identified"
    source: "dev/research/evaluations/2026-11-04-dqm-c-report.md#exact-information-rank-exceptions"
name: Beta-binomial
support: {type: integer, lower: "0", upper: "size", closed: [true, true]}
params:
- name: size
  symbol: 'n'
  role: trials
  domain: '[0, inf)'
  simulate: 10
  integer: yes
  kind: design
  advice: Supply the number of trials.
- name: alpha
  symbol: '\alpha'
  role: shape
  domain: (0, inf)
  simulate: 1
  kind: regular
- name: beta
  symbol: '\beta'
  role: shape
  domain: (0, inf)
  simulate: 1
  kind: regular
r:
  density: dbbinom
  sampler: rbbinom
  control:
    size: "Required number of trials; NULL estimates size when either shape is held or all counts are zero."
    alpha: "Optional fixed positive alpha; NULL estimates it."
    beta: "Optional fixed value of `beta`; `NULL` (the default) estimates it."
    tol: "Relative accuracy required in every free shape coefficient; a curvature and score enclosure must pass before acceptance."
    iterlim: "Work limit per solve: 1 * min(iterlim, 100000) solver iterations (default iterlim 500); per certificate: 128 * min(iterlim, 100000) certificate evaluations; per enumeration: 100000 * min(iterlim, 100000) enumeration cells."
log_density: "loggamma(size + 1) - loggamma(x + 1) - loggamma(size - x + 1) + loggamma(x + alpha) + loggamma(size - x + beta) - loggamma(size + alpha + beta) - loggamma(alpha) - loggamma(beta) + loggamma(alpha + beta)"
limits:
  - model: binom
    firmness: proved
    when: '$\alpha + \beta \to \infty$ with $\alpha/(\alpha + \beta)$ fixed'
    detect: 'With size $m$ held, both shapes free, and an interior count, $mn\sum_i x_i(x_i-1) \le (m-1)(\sum_i x_i)^2$, where $n$ is the sample length.'
    status: BinomialLimit
    detect_firmness: proved
    proof: ["UnivariateML.BetaBinomial.logLik_tendsto"]
    detect_proof: ["UnivariateML.BetaBinomial.binomial_sup_of_nonpos", "UnivariateML.BetaBinomial.necessity"]
  - name: two-point law on 0 and n
    firmness: proved
    when: '$\alpha, \beta \to 0$ with $\alpha/(\alpha + \beta)$ fixed'
    detect: '$n \ge 2$, every observation is 0 or $n$, and both values occur'
    status: TwoPointLimit
    detect_firmness: proved
    proof: ["dev/research/evaluations/2026-11-25-bbinom-math-report.md#global-necessity-proof"]
    detect_proof: ["dev/research/evaluations/2026-11-25-bbinom-math-report.md#global-necessity-proof"]
  - model: binom
    firmness: proved
    when: '$\alpha/(\alpha + \beta) \to 0$ or $1$'
    detect: 'all observations are 0, or all equal $n$'
    status: PointMass
    detect_firmness: proved
    proof: ["dev/research/evaluations/2026-11-25-bbinom-math-report.md#global-necessity-proof"]
    detect_proof: ["UnivariateML.BetaBinomial.allSize_sup", "UnivariateML.BetaBinomial.allZero_sup"]
  - model: nbinom
    fixed: [alpha]
    firmness: proved
    when: '$N,\beta\to\infty$ with $\alpha$ held and $\beta/N\to\alpha/\bar x$'
    detect: 'The fitted negative binomial beats every possible finite peak and the signed tail bound excludes all larger sizes.'
    status: NbinomLimit
    detect_firmness: proved
    proof: ["dev/research/evaluations/2026-11-27-uniq-atlas-math-report.md#bbinom-held-alpha"]
    detect_proof: ["dev/research/evaluations/2026-12-29-bbinom-size.md#signing-the-tail-even-when-the-limit-wins"]
references:
- Griffiths, D. A. (1973). Maximum likelihood estimation for the beta-binomial distribution and an application to
  the household distribution of the total number of cases of a disease. Biometrics, 29(4), 637-648. doi:10.2307/2529131.
- Johnson, N. L., Kemp, A. W. and Kotz, S. (2005). Univariate Discrete Distributions, third edition. Wiley. doi:10.1002/0471715816.
fit_args:
  size: 10
examples: |
  set.seed(1)
  x <- rml(200, mlbbinom())
  mlbbinom(x, size = 10L)

group: Poisson, binomial and negative binomial
construction:
- compounding
relations:
  mixture_of:
  - family: binom
    at:
      size: size
      prob: mix
    mixed: prob
    mixing:
      family: beta
      at:
        shape1: alpha
        shape2: beta
fit:
  method: profile-search
  certified: partial
  note: "bbinom/mle.hpp and acceptance.hpp: Certified fixed-size finite fits require a negative-curvature region, score-based enclosures transported to every free public shape, and strict tangent/chord exclusion outside that region. Binomial-limit stops use a signed uniform near-face bound; size-two saturated fits are algebraic. Certificates are conditional on computed comparisons with practical floating-point margins. Unclosed finite or face comparisons, coefficient inclusion and certificate work limits return the successful finite search result uncertified; a failed local solve without a candidate stops. Free-size fits with a held shape use signed tail and interval comparisons; the unrestricted free-size fit is supported for all-zero samples. See Details, Fixed-size coefficient acceptance."
  sample_restrictions: [{held: [], condition: "All observations must be zero."}]
areas: [counts and ecology]
classification: specialist
classification_reason: Used to model overdispersed success counts with heterogeneous binomial probabilities.
summary: Beta-binomial provides a model for overdispersed success counts with heterogeneous binomial probabilities.
aliases: []
key_references:
- 2
existence:
  uniqueness: unknown
  statement: >-
    Take $n \ge 2$ known and both shapes free. If every count is 0 or $n$, no MLE
    exists: the likelihood is maximised in the limit by a two-point law on 0
    and $n$ when both values occur, and by a point mass when only one does.
    Otherwise the binomial is the only possible escape. Strict overdispersion, $S^2 > n\hat p(1-\hat p)$ with
    $\hat p = \bar x/n$ and $S^2$ the sample variance with the number of
    observations as divisor, is necessary and sufficient for $n \ge 2$
    when at least one count is interior. Holding one shape leaves only the
    point-mass case. With $n = 1$ the shapes are not identified, because the
    model is a Bernoulli distribution. At $n=0$ both shapes are also
    unidentified. At every known size of at least two, an attained two-shape fit
    is unique. With beta held and size free,
    constant positive data have only a point-mass supremum; all-zero data
    attain likelihood one at size zero with alpha unidentified. For other
    samples a finite maximum exists, though the numerical search may stop
    without resolving it. With alpha held and size free, constant positive
    data have a point-mass supremum and all-zero data attain likelihood one
    at size zero with beta unidentified. Otherwise the fitted negative
    binomial is the only competing limit at growing sizes. Strict size
    comparisons and the conditional score identify a unique finite winner
    when the certificate closes.
  reason: >-
    At size two the interior histogram is saturated when the fitted dispersion
    is positive. At every fixed size $n \ge 2$, the log likelihood has negative
    definite Hessian at every stationary point. Profiling the mean at fixed
    concentration gives a strictly downward score crossing at each root,
    hence at most one root.
    Write $p = \alpha/(\alpha+\beta)$ and $s = 1/(\alpha+\beta)$. A sample with
    a count strictly between 0 and $n$ loses all likelihood as $s \to \infty$
    or as $p$ tends to 0 or 1, so the binomial face $s = 0$ is its only
    escape. On that face the profile score in $s$ has the sign of
    $S^2 - n\hat p(1-\hat p)$, so overdispersion makes the likelihood increase
    into the interior.
---

The beta-binomial distribution is a binomial distribution whose success probability is itself beta distributed. It models overdispersed counts out of a known number of trials $n$.

## d/p/q/r

The mass factors as `Gamma(N+1)/Gamma(N+alpha+beta) * Gamma(x+alpha)/Gamma(x+1) * Gamma(N-x+beta)/Gamma(N-x+1) / B(alpha,beta)`. For bounded shapes, these gamma-ratio logarithms grow only as `log(N)`, whereas separate factorial logarithms grow as `N log(N)`.

## Correct rounding research

[Conditional beta count fits and rounding checks](../../../../../dev/validation/rounding/native/betacount64.md)
describes a separate research pilot for [#90](https://github.com/JonasMoss/univariateML/issues/90).
With both shapes held, Lean checks [all maximizing trial counts](../../../../../dev/research/bbinom-trials.md)
and whether any winner exceeds the signed 64-bit range.

## Details

The limit and sample conditions are supported by the [existence analysis](../../../../../dev/research/evaluations/2026-10-31-open-existence-report.md). The number of trials $n$ is normally known. A binomial-limit declaration requires the signed certificate below; a small finite likelihood gain is never discarded in favour of that limit.

With both shapes held it can also be estimated: each observed probability decreases in $n$ once $n + 1 \ge x(\alpha + \beta - 1)/\alpha$, so a finite search over $n$ finds the maximum. For a positive constant count $x$, the adjacent ratio crosses one at $x(\alpha+\beta-1)=\alpha(n+1)$. Equality is checked with an error-free expansion for the supplied shape values. The search charges a sample pass per likelihood ratio. With $n$ also held, the likelihood is simply evaluated. Estimating $n$ with $\alpha$ held uses a negative-binomial face and a uniform tail bound; with both shapes free only the all-zero sample is supported. There the maximum requires size zero and every pair of positive shapes attains it. Holding $\beta$ is not equivalent to holding $\alpha$ after reflecting the counts, because the reflection $x \mapsto n - x$ depends on the unknown $n$.

The [unbounded-size analysis](../../../../../dev/research/evaluations/2026-12-13-bbinom-tails.md)
gives a mathematical enumeration for algebraic held alpha. On $(0,0,0,2)$
there are infinitely many held alpha values approaching one from below
at which exactly two adjacent sizes maximize. With [beta held](../../../../../dev/research/evaluations/2026-12-14-bbinom-beta.md)
and a nonconstant sample, ties occur only at algebraic holds and finitely
often on any bounded interval. On $(7,8,13)$ exactly sizes 13 and 14 win
at the first switch. With both shapes free, the
finite reduction includes the Poisson case even when the fourth-order
term vanishes. The remaining exact comparison with a fitted negative
binomial uses [real Schanuel](../../../../../dev/research/transcendence/README.md), now proved.
The [implemented size certificate](../../../../../dev/research/evaluations/2026-12-29-bbinom-size.md)
uses one or both held shapes. Its work depends on the number of score
evaluations and size intervals, so a fitted size can exceed $10^7$.
The bound for a user-supplied fixed size remains $10^7$.

## Signed binomial-face certificate

Write $h$ for the number of observations, $N$ for the known size,
$S=\sum x_i$, $Q=\sum x_i^2$, and $p_0=S/(hN)$. For a sample with
an interior count the only escape is $s=0$. With the rising-factorial
numerator denoted by $V(p,s)$ and the denominator by
$D(s)=h\sum_j\log(1+js)$, $V$ is jointly concave. Its tangent at
$(p_0,0)$ has zero $p$ slope. Since $-D''(s)\le B=h\sum_j j^2$,
this gives the bound, uniform over every $0<p<1$,

$$
L(s)-L(0)\le g_0s+\tfrac12 Bs^2,\qquad
 g_0=\frac{NhQ-(N-1)S^2-NhS}{2hNp_0(1-p_0)}.
$$

If $g_0<0$, the interval $0<s\le -g_0/B$ is strictly below the face.
The score numerator is evaluated with extended intermediates and a
$64\epsilon$ absolute-sum margin. An exactly zero numerator is used only
when the integer products and their sum fit the intermediate mantissa.
For a zero score, or to enlarge a small negative-score strip, the solver
brackets every profiled mean in a rectangle by
uniform signs of the mean score. Rational endpoint bounds on that rectangle
bound $L''=\ell_{ss}+\ell_{ps}^2/(-\ell_{pp})$. A strictly negative bound
proves that its positive-$s$ portion also lies below the face whenever
$g_0\le0$. The curvature
and score comparisons include a $1024\epsilon$ scale margin. If neither
argument closes a neighbourhood, the comparison remains unresolved.

Outside that neighbourhood, the tangent/chord upper bounds must be strictly
below the face, including their rounding margin. The tail beyond
$hH_{N-1}/\#\{0<x_i<N\}$ has negative dispersion score for every mean.
Together these bounds prove nonattainment at finite shapes, conditional on
computed comparisons. They use practical floating-point margins rather than
outward rounding. A negative boundary score by itself is not treated as a
global criterion.

For $N=2$, an overdispersed empirical table is itself a beta-binomial law,
so its shapes are obtained algebraically and its likelihood attains the
saturated multinomial upper bound. For $N>2$, finite candidates must beat
the face by a $1024\epsilon$
likelihood-scale margin. Their global tangent/chord check strictly excludes every point outside
a region whose curvature proves a unique stationary maximum, and the score
encloses its public coefficients as described below. For example, at $N=2$, frequencies $(25001,50000,25001)$
have the exact finite fit $\alpha=\beta=25000$, although its improvement is
below the former face preference. At $N=1$ every pair with the same shape
ratio gives the same fitted Bernoulli law, providing a continuum of maxima.
Other unresolved comparisons, coefficient inclusion failures and exhausted certificates return the successful finite search result with `certified = FALSE`. A failed local search without a finite candidate still stops. Proof details and reproducible checks are in the
[face report](../../../../../dev/research/evaluations/2026-11-07-bbinom-face-report.md).

## Free-size research: joint held-beta tail

Let $h$ be the number of observations, $m>0$ the number of positive
observations, $M=\max x_i$, and let $b>0$ be held. For $N\ge2M$ put
$H_N=\sum_{j=0}^{N-1}(b+1+j)^{-1}$. The held-beta inequalities proved in
`dev/research/evaluations/2026-10-30-holds-bbinom-report.md` give, for
$0<a\le1$, $P_0\le e^{-aH_N}$ and
$P_x\le 2^x a e^{-aH_N}$ for $x>0$. For $a\ge1$, stochastic monotonicity
and the same report give $P_0\le e^{-H_N}$ and
$P_x\le(2^{x+1}-1)e^{-H_N}$. Thus the **whole likelihood**, uniformly in
$a>0$, is at most

$$
\max\left\{2^{\sum_i x_i}\left(\frac{m}{e h H_N}\right)^m,
 e^{-hH_N}\prod_{x_i>0}(2^{x_i+1}-1)\right\}.
$$

The first term maximises $a^m e^{-haH_N}$ over all $a>0$; allowing
$a>1$ in that maximisation only weakens the bound. Both terms decrease in
$N$. A candidate with positive likelihood supplies a finite cutoff, but
that cutoff can be impractically large. This improves the earlier
single-observation $O(1/\log N)$ likelihood bound to
$O((\log N)^{-m})$. The power is sharp in general: along
$a=t/\log N$ for fixed $t>0$, $P_0\to e^{-t}$ and
$P_x\sim e^{-t}t/(x\log N)$ for each fixed $x>0$. Consequently the
likelihood times $(\log N)^m$ tends to
$e^{-ht}t^m/\prod_{x_i>0}x_i$.

The earlier bound alone does not certify the integer profile comparison: the
fixed-size coefficient enclosures alone do not order different integer sizes;
the free-size comparisons retain their separate likelihood margins. Held alpha has a fixed-shape
negative-binomial face, while the unrestricted subset also has arbitrary
negative-binomial and Poisson faces and fixed-size binomial and endpoint
faces. The unrestricted numerical search needs a joint comparison of these faces. The held-shape searches below supply separate certificates. Details and numerical checks are recorded in
`dev/research/evaluations/2026-11-01-bbinom-size-report.md`.

## R notes

`size = NULL` estimates the number of trials when either shape is held; the search may stop without resolving the face or exhausting its size budget. A supplied `size` is held fixed and is not counted in the degrees of freedom of `logLik()`, AIC or BIC. `model_select()` skips this family because it cannot supply `size`.


## Held beta: finite profile and size certificate

Fix $b>0$, write $h$ for sample size, $m$ for the number of positive
counts and $M$ for their maximum. At fixed $N$, the profile in $a$ is
not generally concave in $\log a$: for one observation $x=N=2$ and
$b=10$, its second derivative in $\log a$ is positive for sufficiently
small $a$, with leading coefficient $1-1/10-1/11$ times $a$. Its score is
a sum of positive numerator terms and negative denominator terms. The
implementation uses the analytic score signs to bound the search domain,
proposes roots on a log grid, and accepts only after the fixed-size coefficient
certificate below. No grid spacing is assumed to isolate every mode.

At fixed $N>0$, $a\to0$ gives a point mass at zero and $a\to\infty$
a point mass at $N$. For nonconstant data both faces have zero likelihood.
For constant positive data $N=M$ has supremum one at the upper point mass,
which no finite positive shapes attain. For all-zero data, $N=0$ attains
likelihood one and leaves $a$ unidentified. For a positive observation the
joint likelihood tends to zero uniformly as $N\to\infty$, as shown above.

A practical tail certificate follows from the exact ratio
$$
\frac{P_{N+1,a,b}(x)}{P_{N,a,b}(x)}
=\frac{N+1}{N+1-x}\frac{N-x+b}{N+a+b}.
$$
It is at most one when $a\ge x(b-1)/(N+1-x)$. For $b\le1$
every likelihood decreases in $N$. Otherwise the alpha score at size $N+1$
is positive below $m/(hH)$, where $H=\sum_{j=0}^{N}(b+j)^{-1}$.
Consequently every maximizer lies above this bound. If
$m(N+1-M)\ge hM(b-1)H$, the profile at $N+1$ cannot exceed that at $N$.
The left side divided by $H$ increases with $N$, so this comparison
holds for all subsequent sizes. The search doubles $N$ until the test
succeeds with $H$ replaced by its upper bound $1/b+\log(1+N/b)$.
It then excludes intervals by the sign of the optimized size derivative.
With both shapes held, the scaled log ratio is strictly decreasing for
$b>1$, so the search bisects directly at its crossing.


## Held alpha: negative-binomial face and uniform size bound

Let $a>0$ be held, $h$ be the sample size, $S=\sum x_i>0$,
$M=\max x_i$, and $N>M$. The consecutive-size ratio displayed above is
at most one exactly when $a(N+1)\ge x(a+b-1)$. An upper bound on
$b$ at all profile maxima that would force this inequality is not available
from a fixed bound: on the path $b=N a/\mu$, the law tends to the negative
binomial with shape $a$ and mean $\mu>0$, so $b$ diverges linearly. The
ordinary beta score yields the weaker finite-size bound
$b\le(hN-S)(a+N)/S$ at a stationary point.
For nonconstant data with $S>0$, bounded $b$ makes the likelihood tend
to zero, while the negative-binomial path gives a positive limit. More
generally, $b/N\to0$ forces the likelihood to zero by the small-beta bound
below, and $b/N\to\infty$ does so because
$P(X\ge1)\le E[X]=Na/(a+b)$. On compact positive ranges of $b/N$ the
likelihood converges uniformly to its negative-binomial counterpart, whose
mean profile has the unique maximizer $\bar x$. Thus any global profile
maximizers satisfy $b/N\to a/\bar x$; in particular no fixed upper bound
on them exists.

The negative-binomial face has maximized log likelihood
$$
F=\sum_i\log\frac{(a)_{x_i}}{x_i!}
 + S\log\frac{\bar x}{a+\bar x}
 + ha\log\frac{a}{a+\bar x},\quad \bar x=S/h.
$$
For any $c>0$ split the parameter space at $b=cN$. For $b\le cN$,
$P_N(x)/P_N(0)\le (a)_x/x!\,[N/(N-M)]^x$, and
$P_N(0)\le[(a+b)/(a+b+N)]^a$. Thus its log likelihood is at most
$$
B(N,c)=\sum_i\log\frac{(a)_{x_i}}{x_i!}
 +S\log\frac{N}{N-M}
 +ha\log\frac{a+cN}{a+(1+c)N}.
$$
For $b\ge cN$, compare to a negative binomial with shape $a$ and mean
$aN/b$. Their exact pmf ratio is
$$
\prod_{j=0}^{x-1}\frac{(N-j)(N+b)}{N(b+N-x+j)}\;
\exp\!\left[a\log(1+N/b)-\sum_{j=0}^{N-1}\log\left(1+\frac a{b+j}\right)\right].
$$
Bounding the product and applying $\log(1+t)\ge t-t^2/2$
and a decreasing-sum integral bound yields the uniform upper bound
$$
\ell_N(b)\le F + \frac{\sum_i x_i(x_i+1)}{2(N-M)}
 +\frac{ha^2}{2}\left(\frac1{cN}+\frac1{(cN)^2}\right).
$$
A single bound works for all $b>0$. Compare the mass with the negative
binomial of success probability $(a+b)/(N+a+b)$. The bound on $P_N(0)$
above handles zero. Each positive-count factor in the ratio is at most
$1+(a+1)/(N-M)$, giving
$$
\ell_N(b)\le F+S\log(1+(a+1)/(N-M)).
$$
The fitter uses this bound when a finite witness beats the face. It also
bounds the signed derivative throughout the tail. A strictly increasing
tail lies below $F$, so a comparison with the remaining finite peaks can
establish a negative-binomial limit. A strictly decreasing tail leaves
only the finite search interval.

### Comparing trial counts

[The proof](../../../../../dev/research/evaluations/2026-12-29-bbinom-size.md)
gives the interval bounds in `size_profile.hpp`. For each real trial count
between two integer endpoints, the free shape is the unique zero of its
score. It varies monotonically with the trial count. Bracketing this zero
at both ends bounds the derivative of the optimized log likelihood across
the interval. The search bisects intervals of uncertain sign and retains
all possible integer peaks. Close neighbours with beta held use an
adjacent likelihood ratio plus the integral of the shape score.

For the sample $(2,4,0,1,4,0,1,2,1,4,3,3,0,1,0,0)$ with $b=10^9$,
the best size is $564234131$. The log likelihood exceeds that at the
previous integer by about $1.05\cdot10^{-18}$. With $(0,3000,0,0)$ and
$a=1.36$ the fitted negative binomial wins at $-36.78671$. The
[reference code](../../../../../dev/validation/silent-failures/fits.py)
checks the heights and neighbours at 50 and 75 digits.

If the certificate fails, `explore.hpp` can still locate an interior
candidate on a bounded grid. The returned estimate is then uncertified
and must pass the local coefficient check. A winning grid endpoint
stops with a work-budget diagnostic. With alpha held, the diagnostic
names the fitted negative binomial when no visited size beats it.
The implemented inequalities use floating-point safety margins.

With both shapes free the unrestricted face comparison also involves
the Poisson, fixed-size binomial and endpoint faces. The
[closure analysis](../../../../../dev/research/evaluations/2026-11-03-bbinom-closure-report.md)
and [finite reduction](../../../../../dev/research/evaluations/2026-12-13-bbinom-tails.md)
give the mathematical comparison. The joint numerical search remains
unsupported outside the all-zero case.

## Stop details

A certified negative-binomial limit reports its shape, success probability
and log likelihood. At a budget stop the upper bound remains infinite.
An unresolved comparison of finite peaks retains the enclosed candidates.
The search charges each data pass to the enumeration budget and each
subdivided or excluded interval to the certificate budget.

## Fixed-size coefficient acceptance

For a finite both-shapes-free proposal, `acceptance.hpp` brackets the profiled
mean throughout a dispersion interval by decreasing rational score bounds.
On the resulting rectangle it bounds $-\ell_{pp}\ge M>0$,
$|\ell_{ps}|\le B$, and
$\ell_{ss}+\ell_{ps}^2/(-\ell_{pp})\le-K<0$.
The residual profile score, including the mean bracket's contribution,
therefore bounds the root's dispersion error by $\delta_s=|L'|/K$;
the mean error is at most its bracket radius plus $B\delta_s/M$.
The image of this rectangle under $\alpha=p/s$, $\beta=(1-p)/s$
must meet the requested relative accuracy in each free public shape.
With one shape held, a negative scalar-curvature bound gives the analogous
score-to-root enclosure directly in the other shape.

The region has at most one stationary maximum. The enclosed root lies strictly
inside it; strict tangent/chord bounds exclude its entire complement in the
analytic compact search domain. Thus acceptance proves global optimality and
uniqueness for that sample, conditional on the comparisons. The `certified` flag records whether these exclusions close. Separated proposed maxima with indistinguishable likelihoods, coefficient inclusion failures and exhausted certificates return the successful finite search result uncertified. The
size-two saturated solution retains its algebraic reduction.

Near the binomial face the dispersion score subtracts its face value
symbolically, using the integer moment numerator above and a rational
remainder, to avoid cancellation of large summands. Score margins use
$32\epsilon_L$ absolute sums, curvature uses $128\epsilon_L$, and public
coefficient conversion reserves $8\epsilon$; $\epsilon_L$ is the arithmetic
precision of the intermediates. Global comparisons include the existing
$128\epsilon$ upper padding and an additional feasible-anchor margin.
These are practical floating-point margins, not outward-rounded intervals.
For known $n \ge 2$ the [stationary curvature proof](../../../../../dev/research/evaluations/2026-12-13-bbinom-uniqueness.md)
establishes uniqueness whenever the fit exists. Root accuracy and comparisons
across different trial counts require separate checks.

An uncertified finite proposal is refined conditional on its selected integer
size. The natural-shape score and information are rational rising-factorial
sums, evaluated with two-component arithmetic. This
also covers a held shape of order $10^9$; convergence of the old profile
coordinate alone does not control the other public shape.

For a symmetric histogram with size two or three, the finite shape pair is
available as an exact count ratio. Reflection gives the stationary mean one
half; the remaining profile is binomial in the endpoint frequency. This avoids
amplifying score cancellation near the binomial face in a joint log-shape
Newton solve.

### Extreme d/p/q arithmetic

The log mass is minus a sum of four nonnegative deviance terms of the table $x,n-x;\alpha,\beta$, plus half logs and Stirling remainders, so it stays accurate at any size and shape. Tails are summed outward on the lighter side by exact ratios or by quadrature instead of over the whole support. See the [table-law note](../../../../../dev/research/evaluations/2026-12-22-count-table-tails.md).

In the mass ratio the remaining integer count is formed before adding beta. Subtracting the counts after adding a tiny beta can discard its significant digits at the last cell, contaminating both summed tails.

Zero size and all-zero counts with free size have likelihood one for every positive free shape. A representative uses size zero and each free shape equal to one. With one trial and both shapes free, the identified coordinate is $p=\bar x$ and every $(\alpha,\beta)=c(p,1-p)$, $c>0$, maximizes the Bernoulli likelihood; the representative uses $c=1$. These analytic non-unique fits retain the held shapes and report `unique = FALSE`. The complete one-trial ray is specified by `maximizer_shape_ray = c(p, 1-p)`; at size zero, the alpha/beta flags in `free_positive_shapes` specify which shapes range independently over $(0,\infty)$. A free-size profile tie returns its best listed fixed-size fit uncertified; a fixed-size comparison uses the refined shape or mean/dispersion enclosure of each checked root. The likelihood is evaluated at the enclosed public shapes. An enclosed winner can be returned uncertified. Where the leading root lacks an enclosure, the ordinary finite-search fallback must pass its own accuracy check.
