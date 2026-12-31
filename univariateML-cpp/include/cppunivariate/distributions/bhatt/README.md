---
id: bhatt
inference_numeric:
  - regime: "normal member with width known"
    available: true
    condition: "finite mu and sigma > 0; a = 0 held; mu and/or sigma free"
    classification: "univariateML-cpp/include/cppunivariate/core/inference.md#known-boundary-submodels"
  - regime: primary interior
    available: true
    condition: "finite mu, sigma > 0 and a > 0; any regular subset free"
    classification: "dev/research/evaluations/2026-10-31-inference-1-report.md#family-by-family-classification"
regularity:
  - regime: normal member
    when: "free(a) && a == 0"
    reason: "the information is singular at a = 0"
    source: "dev/research/asymptotics-coverage/coverage.csv"
name: Bhattacharjee
support: {type: real, lower: -inf, upper: inf, closed: [false, false]}
params:
- name: mu
  symbol: '\mu'
  role: location
  domain: (-inf, inf)
  simulate: 0
  kind: regular
- name: sigma
  symbol: '\sigma'
  role: scale
  domain: (0, inf)
  simulate: 1
  kind: regular
- name: a
  symbol: 'a'
  role: half-width
  domain: '[0, inf)'
  simulate: 1
  kind: regular
r:
  density: dbhatt
  sampler: rbhatt
  control:
    mu: Optional held mu; NULL estimates it.
    sigma: Optional positive held sigma; NULL estimates it.
    a: Optional nonnegative held a; NULL estimates it.
    tol: "Requested relative accuracy (default 1e-10); certified fits require coefficient enclosures with sigma as the location floor."
    iterlim: "Work limit: 1 * min(iterlim, 100000) iterations per solve and 128 * min(iterlim, 100000) certificate evaluations."
log_density: log((erf((x-mu+a)/(sqrt(2)*sigma))-erf((x-mu-a)/(sqrt(2)*sigma)))/(4*a))
limits:
  - model: unif
    firmness: proved
    when: 'The normal scale satisfies $\sigma\to0$ with positive half-width $a$ fixed or approaching a positive limit.'
    detect: 'Positive held a uses proved covering and endpoint bounds. Free a uses a global width certificate with a whole-neighbourhood small-sigma bound and compatible normal and uniform comparisons. A numerical fallback can select the uniform face by a likelihood margin, with the limit marked uncertified.'
    status: UniformLimit
    detect_firmness: proved
    proof: ["dev/research/evaluations/2026-11-25-bhatt-math-report.md#existence-and-the-faces"]
    detect_proof: ["dev/research/evaluations/2026-11-25-bhatt-math-report.md#finite-stationary-width-criterion-proved", "dev/research/evaluations/2026-11-25-bhatt-math-report.md#existence-and-the-faces"]
holds: []
examples: |
  set.seed(1)
  x <- rml(200, mlbhatt())
  mlbhatt(x)

group: normal convolutions
construction:
- compounding
relations:
  convolution_of:
  - family: norm
    operation: sum
    components:
    - family: norm
      at:
        mean: mu
        sd: sigma
    - family: unif
      at:
        min: -a
        max: a
    when: a > 0
fit:
  method: profile-search
  certified: 'partial'
  note: 'bhatt/README.md, Details: positive held a uses concavity; held a=0 and direct held-sigma normal domination use normal certificates. Free-a finite and uniform winners are certified only when the global width comparison closes, with coefficient enclosures for finite fits. All-free normal choices and other successful inconclusive searches remain per-fit certified=0.'
areas:
- measurement and errors
classification: uncommon
classification_reason: Introduced for dimensional chains involving rectangular and normal errors; broader adoption
  is not established by the sources checked.
summary: Bhattacharjee provides a model for dimensional tolerance chains combining rectangular and Gaussian errors.
aliases: []
references:
- Bhattacharjee, G. P., Pandit, S. N. N. and Mohan, R. (1963). Dimensional chains involving rectangular and normal
  error-distributions. Technometrics, 5, 404–406.
key_references:
- 1
existence:
  uniqueness: unknown
  statement: >-
    With all coefficients free, constant samples have unbounded likelihood.
    For nonconstant samples the only unattained nonzero limiting face is
    uniform; the normal case $a=0$ is an attained member. General joint
    uniqueness and a complete data-only existence criterion are not
    established. With positive $a$ held and location free, an MLE exists
    exactly when the sample range exceeds $2a$; otherwise the uniform
    supremum is unattained. Holding $\sigma>0$ guarantees attainment,
    whether location is held or free.
    With positive a held, an attained maximum is unique, whether location is held or free. With both scales held, free location has a unique finite maximum.
    Holding $a=0$ gives the corresponding normal fitting problem.
  reason: >-
    The density is bounded by both $1/(2a)$ for $a>0$ and
    $1/(\sqrt{2\pi}\sigma)$. Diverging scales or location lose likelihood;
    joint scale collapse loses likelihood for nonconstant data. Conditional
    location is strictly log concave. Uniform-face bounds and the endpoint
    penalties below establish the stated held-width criterion.
---

The Bhattacharjee distribution is the convolution of a normal distribution and a symmetric uniform distribution.

The coefficient $\mu$ is the centre, $\sigma$ is the normal standard
deviation and $a$ is the uniform half-width. Holding a coefficient fixes its
physical value, rather than a dimensionless shape ratio.

## d/p/q/r

### Extreme d/p/q arithmetic

Near an edge of the uniform convolution, subtract its physical half-width before dividing by the Gaussian scale. Subtracting two separately standardized coordinates loses the edge distance when the Gaussian scale is small.
Both $x-\mu$ and the edge distance keep their rounding residuals, and the
density is the hazard times the tail that the CDF reports, so that the two agree
where a residual decides the side of an edge. Quantiles displace from the
two-word edge $\mu\pm a$ for the same reason.
References at the extremes come from
[closed.py](../../../../../dev/validation/silent-failures/closed.py).

With $b=a/\sigma$, $z=|x-\mu|/\sigma$ and $H(u)=\varphi(u)-u\,Q(u)$, where
$Q$ is the upper normal tail, the smaller tail is
$S(z)=[H(z-b)-H(z+b)]/(2b)$. The code evaluates $H/\varphi$ from a Chebyshev
fit of $(1+u)^2H(u)/\varphi(u)$ in $(u-4)/(u+4)$ on $[0,\infty)$: 64-node
interpolation at 60 digits in mpmath, cut at degree 26, where the dropped
coefficients sum to $1.5\times10^{-17}$. For $b(1+z)\le1$ the difference
cancels, and the Hermite expansion
$S(z)=Q(z)+\varphi(z)\sum_{k\ge1}He_{2k-1}(z)\,b^{2k}/(2k+1)!$ replaces it.
Quantiles use Halley steps on $\log S$, on the expansion of
$S(0)-S(z)$ about the median when that is at most $1/4$, or on $H$ at the
nearer edge when $b\ge18$. Accuracy was compared with the 80-digit truth table
and with mpmath at random points; there is no rounding-error proof.

## Correct rounding research

The [conditional pilot](../../../../../dev/validation/rounding/native/bhatt64.md)
checks fixed-width fits and normal winners at held Gaussian scale for
[#90](https://github.com/JonasMoss/univariateML/issues/90).

## Details

With Gaussian scale fixed, [the width classification](../../../../../dev/research/evaluations/2026-12-16-bhatt-width.md)
gives all maximizers as the sample spread varies, whether location is held
or fitted. Any positive number of distinct widths can maximize the likelihood,
even on asymmetric samples with no repeated observations.

With dimensionless width held, the Gaussian convolution kernel is strictly log-concave. A nonconstant sample then has one joint location–scale optimum. A physical half-width hold links dimensionless width to scale. [Proof](../../../../../dev/research/evaluations/2026-11-25-transfer-math-report.md#appendix-dossier-ready-existence-and-uniqueness-text).


Real-sample crossings give an attained normal/positive-width tie with both scales free and exactly two optimizing widths in another sample at held Gaussian scale one. [Proof](../../../../../dev/research/evaluations/2026-11-25-bhatt-math-report.md#exact-crossings).

When both scales vary and the residual radius is positive, compare the normal fit and all stationary widths on the compact dimensionless-width interval with the uniform envelope. A finite fit exists exactly when the largest finite candidate ties or exceeds that envelope. With half-width held, endpoint factors enter the path likelihood, including a factor of one half per observation at a held endpoint with location held. At range equal to the full held width and free location, the endpoint factors are their relative multiplicities. [Proof](../../../../../dev/research/evaluations/2026-11-25-bhatt-math-report.md#finite-stationary-width-criterion-proved).

At $a=0$ fitting reduces to the conditional normal problem. Positive held
$a$ has an additional concavity structure: in $(u,b)=(\mu/\sigma,1/\sigma)$,

$$
L(u,b)=-n\log(2a)+\sum_i\log\{\Phi(b(x_i+a)-u)-\Phi(b(x_i-a)-u)\}.
$$

Normal interval probability is log concave in its two endpoints, by
Prékopa's theorem. Both endpoints are affine here. Holding $\mu$ imposes
$u=b\mu$; holding $\sigma$ fixes $b$. Thus the held-width problems are
concave on convex domains, including the location-only slice. An enclosed
score root with negative definite local Hessian proves a unique global
maximum. The numerical certificate requires a coefficient enclosure within
`tol`, with $\sigma$ as the natural location floor; a small score alone
does not suffice. With free $\mu$, positive held $a$ and range greater than $2a$, the maximum is attained and unique.
Holding $k=a/\sigma$ instead specifies a different concave slice. The
normal member at held `a=0` keeps its closed-form fit when only the practical
coefficient inclusion fails; physical residual scores still reject a displaced
normal mean or scale.

With $\sigma$ held and $a$ free, put $k=a/\sigma$. At each fixed $k$,
location is strictly log concave. The profiled objective $P(k)$ satisfies
$P(k)+n\log k$ concave. Supporting tangents of this adjusted profile give
upper bounds for every width interval, using enclosed inner optima.
Negative definite Hessian boxes and uniform nuisance inclusions isolate
stationary winners; every other interval must be excluded before accepting
a finite fit. Large widths are bounded by $f\le1/(2a)$. For small widths,
Hoeffding's inequality bounds the convolution by the corresponding normal
likelihood plus $k^2\sum_i((x_i-\mu)/\sigma)^2/2$, optimized at the
conditional normal mean. A normal comparison that cannot be excluded leaves a successful search result uncertified. With $\sigma$ held, the normal member is the unique global winner when
$\sum_i(x_i-\mu)^2\le n\sigma^2$ for held location, or
$\sum_i(x_i-\bar x)^2\le n\sigma^2$ for free location. The numerical
comparison requires a padded upper bound; an unresolved comparison keeps a
successful search uncertified.

To prove this, let $W$ be standard normal truncated to $[-k,k]$,
$v=\operatorname{Var}(W)<1$, and
$C(k)=E_{U[-k,k]}\exp(-U^2/2)$. Exponentially tilting $W$ cannot increase
its variance away from zero. Indeed, for two independent tilted copies put
$H=(W_1+W_2)/2$ and $R=(W_1-W_2)/2$. Conditional $E[R^2\mid |H|]$
decreases with $|H|$, whereas
$E[H\mid |H|]=|H|\tanh(2t|H|)$ increases for positive tilt $t$.
Thus $d\operatorname{Var}_t(W)/dt=4\operatorname{Cov}_t(R^2,H)\le0$,
and $\log E\exp(zW)\le vz^2/2$. Also $-\log C(k)\ge v/2$:
write $w=k^2$ and integrate the decreasing second moment under the density
proportional to $\exp(-wU^2/2)$ on $[-1,1]$. The density ratio therefore obeys

$$
\log\frac{f(x;\mu,\sigma,a)}{\phi_\sigma(x-\mu)}
\le \frac v2\left\{\frac{(x-\mu)^2}{\sigma^2}-1\right\}.
$$

For free location, completing the normal square gives

$$
L(\mu,\sigma,a)-L_N(\bar x,\sigma)
\le\frac v2\left\{\frac{\sum_i(x_i-\bar x)^2}{\sigma^2}-n\right\}
-\frac{(1-v)n(\mu-\bar x)^2}{2\sigma^2}.
$$

The held-location case follows by summation. The central-mass inequality is
strict for $k>0$, giving uniqueness at $a=0$ under the stated condition.
This comparison holds at fixed normal scale; it does not certify an
unrestricted normal winner when $\sigma$ can decrease as $a$ increases.

For a Gaussian interval far into one tail, the conditional location
solver evaluates the nearer endpoint's Mills hazard directly when the
remote endpoint contributes less than $e^{-40}$. The continued fraction
also supplies its derivative, avoiding cancellation between terms of
order the squared standardized distance.

The normal-interval and score comparisons use practical binary64 margins,
conditional on computed comparisons. Their scope is the enclosed score root
and the likelihood bounds above. Coefficient enclosures are checked in original
units, and finite stopped witnesses are evaluated at their recovered physical
coefficients. An inconclusive comparison retains the existing search result with per-fit `certified=0`, unless an evaluated certificate witness proves that result loses or the search itself fails. An unproved uniform-face selection tries a finite search with face screening disabled; only the closed comparison selects a limit stop.

With both scales free, the width certificate profiles $(u,b)$ at fixed
$k=a/\sigma$, imposing $u=b\mu$ when location is held. The adjusted
profile $P(k)+n\log k$ is concave: its joint objective is a sum of
log-concave normal interval masses with affine endpoints, plus $n\log b$.
The same supporting tangents and winner boxes therefore apply with free
location. For small $k<1$, optimizing the Hoeffding bound over normal scale
gives the normal maximum minus $n\log(1-k^2)/2$.

For $k\ge2n$, let $r$ be the sample half-range with free location, or
$\max_i|x_i-\mu|$ with location held. At least one observation is at
distance at least $r$ from every compatible centre. The peak bound covers
$a\ge r$. For $a<r$, putting $t=r/a>1$ gives

$$
\prod_i f(x_i)\le(2r)^{-n}t^n\Phi(-k(t-1)).
$$

The derivative of $n\log t+\log\Phi(-k(t-1))$ is
$n/t-kR(k(t-1))<0$, since the inverse Mills ratio satisfies
$R(v)\ge\sqrt{2/\pi}$ for $v\ge0$. This bounds the **whole**
small-$\sigma$ neighbourhood by the compatible uniform face. An earlier
cutoff $K$ can be used when an interior witness dominates that face:
$\Phi(-v)\le\exp(-v^2/2)/2$ and $\log t\le t-1$ bound the
whole $k\ge K$ tail by the uniform log likelihood plus
$\max(0,n^2/(2K^2)-\log2)$. A finite
winner is accepted only after every remaining width interval is excluded
or covered by an isolated strictly concave winner region, its coefficient
enclosure meets `tol`, and its likelihood separates from both faces
and every other surviving winner. Indistinguishable certificate winners prevent certified acceptance.
Unexcluded faces, failed enclosures and exhausted certificate budgets leave a successful existing search result uncertified. Stops remain when the search fails or an evaluated certificate witness proves its result wrong.
In particular, numerical proximity to
$a=0$ does not prove that the normal member is the global winner.

Identification follows from $E[X]=\mu$, $\kappa_4=-2a^4/15$ and
$\operatorname{Var}(X)=\sigma^2+a^2/3$. The bounds $f\le1/(2a)$ and
$f\le1/(\sqrt{2\pi}\sigma)$ exclude diverging scales on a positive
likelihood level set. With bounded scales, escaping location loses
likelihood. Joint scale collapse is unbounded only when location can
coincide with a constant sample; for nonconstant data, the only nonzero
faces are normal ($a=0$, attained) and uniform ($\sigma\to0$, unattained).
These facts do not establish joint uniqueness with both scales free.

For free width the uniform face uses the midrange and half-range, or the
maximum distance from held $\mu$. Endpoints can expand more slowly than
$\sigma$ vanishes. For held positive $a$, range below $2a$ gives face
likelihood $(2a)^{-n}$. At range $2a$, endpoint multiplicities $j,l$ give
the additional factor $(j/(j+l))^j(l/(j+l))^l$, by optimizing the two
complementary normal endpoint probabilities. With location held instead,
each observation exactly at an endpoint contributes $1/2$. Pointwise and
complementary endpoint bounds prove that these held-width faces dominate
every positive-scale fit. Range greater than $2a$, or a distance greater
than $a$ with location held, instead forces likelihood to zero as
$\sigma\to0$ and gives an attained positive-scale maximum.

Winning uniform faces need not have a unique centre. For data
$\{-1,0,1\}$ with $a=2$ held, every centre in $(-1,1)$ gives the same
unattained supremum $-3\log4$ as $\sigma\to0$. This does not contradict
uniqueness of an attained positive-scale maximum with width held.

With $\sigma>0$ held, compactness and continuity give attainment with
location held or free, since width divergence loses likelihood and $a=0$
is included. Attainment alone does not certify the width search or imply
uniqueness.

The unrestricted uniform face is always a local maximum of the likelihood
closure. Writing $r$ for the sample half-range, the peak bound rules out
improvement for $a\ge r$, and the extreme-pair probability bound does so
for $r4^{-1/n}\le a<r$. This closure maximum need not be global: twenty
zeros with one observation at each of $-10$ and $10$ have a normal-member
witness with higher likelihood. Conditional location uniqueness therefore
does not imply a single maximum of the likelihood closure. At the normal maximum for this sample, the standardized fourth Hermite
sum is 176. With total variance $v=\sigma^2+a^2/3$ and
$\eta=a/\sqrt v$, profiling the regular normal coordinates gives
$L(\eta)=L_N-44\eta^4/45+O(\eta^6)$, so the normal member is also a
strict local maximum. This local expansion does not prove global normal
domination. No example of multiple finite global scale maximizers is asserted.

For a narrow latent uniform component, the local information uses the
analytic series for $E[\exp(zU-U^2/2)]$, rather than differencing two nearly
equal normal probabilities. In the distant normal tail the endpoint square
difference is formed as $2za$ before evaluation. The conditional location
identity $\mu=\bar x-E[U\mid x]$, with $|U|\le a$, also bounds location
without resolving an unrepresentably small endpoint displacement.

At the normal member, an estimated smoothing width needs a one-sided check.
With Gaussian scale free, profiling total variance removes the quadratic width
term; in normalized width $\eta=a/\sqrt v$, the quartic coefficient is
$-\sum H_4(z_i)/180$. A negative
Hermite sum refutes the normal-member proposal. With Gaussian scale held,
the quadratic coefficient in $a/\sigma$ is $\sum(z_i^2-1)/6$; when it vanishes, the quartic
coefficient is negative. These are local tests, independent of the global
normal-versus-uniform comparison.

Near normality, total variance $v=\sigma^2+a^2/3$ separates smoothing width
from the regular variance direction. For $z=(x-\mu)/\sqrt v$ and
$\eta=a/\sqrt v$, the density divided by the matching Gaussian has Hermite
coefficients generated by $\exp(-t^2/6)\sinh(t)/t$. The quadratic coefficient
vanishes identically. Keeping this cancellation analytic makes the small
width score resolvable without subtracting the two variance scores. For
$\eta\le1/4$ and $|\eta z|\le1$, a Cauchy bound on the circle of radius
$3\eta$ bounds the retained expansion's value remainder by $3\times10^{-29}$.
The fourth-cumulant identity $\kappa_4=-2a^4/15$ supplies a finite starting
point when the normal member is refuted locally.

At a held Gaussian scale, the normal-width quadratic sign uses exact sums
of binary64 products. With a free centre, eliminating the arithmetic mean
reduces that comparison to $nA-B^2$, where
$A=\sum(x_i-\mu)^2-n\sigma^2$ and $B=\sum(x_i-\mu)$.
A fixed binary superaccumulator retains products below the floating-point
underflow threshold and distinguishes an exact normal moment equation from
a rounded zero. Exact normal members remain available below the ordinary
floating-point accuracy margin.

At the normal-width seam, the next term after the fourth Hermite sum is
$\sum H_6(z_i)\eta^6/2835$. With both sums negative, the local root starts at
$\eta^2=10.5\sum H_4/\sum H_6$. Compensated raw moments distinguish this
finite width from the normal member even when its likelihood improvement
is below a double spacing. Scaling the log-width coordinate by the cube of
this starting width conditions the information; the coefficient error still
uses $a=S\eta$ and $\sigma=S\sqrt{1-\eta^2/3}$.

With Gaussian scale held, write $H_j=\sum_i H_j((x_i-\mu)/\sigma)$ and
$Q=\sum_i[H_4(z_i)/120-H_2(z_i)^2/72]$. The small-width root starts at
$(a/\sigma)^2=-H_2/(12Q)$ when $H_2>0$ and $Q<0$. Its log-width
information is fourth order, so the compensated step uses the square of
this starting width for its coordinate scale. The held sigma remains literal.

## R notes

`mlunif` fits unrestricted endpoints and does not preserve held `mu` or `a`.
Normal-member comparisons retain held `mu` and `sigma`. A proved normal
winner is returned with `a = 0`; an unresolved comparison retains a successful search result with `certified=0`.

The normal-member arithmetic shares its fixed-width integer operations with
the [exact binary64 pilot](../../../../../dev/validation/rounding/native/exact64.md).
