---
id: std
inference_numeric:
  - regime: primary interior
    available: true
    condition: "finite mean, sd > 0 and nu > 2; any regular subset free"
    classification: "dev/research/evaluations/2026-10-31-inference-1-report.md#family-by-family-classification"
regularity: []
name: Student-t
support: {type: real, lower: -inf, upper: inf, closed: [false, false]}
params:
- name: mean
  symbol: '\mu'
  role: location
  domain: (-inf, inf)
  simulate: 0.0
  kind: regular
- name: sd
  symbol: '\sigma'
  role: scale
  domain: (0, inf)
  simulate: 1.0
  kind: regular
- name: nu
  symbol: '\nu'
  role: df
  domain: (2, inf)
  simulate: 5
  kind: regular
r:
  density: dstd
  sampler: rstd
  control:
    nu: Optional held nu; NULL estimates it.
    sd: Optional held sd; NULL estimates it.
    mean: Optional held mean; NULL estimates it.
    tol: Relative coefficient accuracy in public mean, standard deviation and degrees of freedom. Joint interior representatives use an analytic observed-information Newton correction. Scalar held fits use signed coefficient brackets.
    iterlim: "Work limit per solve: 1 * min(iterlim, 100000) solver iterations; per certificate: 128 * min(iterlim, 100000) certificate evaluations."
log_density: loggamma((nu+1)/2) - loggamma(nu/2) - log((nu-2)*pi)/2 - (nu+1)*log(1+((x-mean)/sd)**2/(nu-2))/2 - log(sd)
limits:
  - name: scale collapse
    firmness: proved
    when: The free scale tends to zero at the fitted or held location.
    detect: The collapse exponent is negative at an attainable location; critical equality uses the separate fixed-shape analysis.
    status: Unbounded
    message: "collapse"
    detect_firmness: proved
    proof: ["dev/research/evaluations/2026-11-25-tcert-math-report.md#2-compactness-and-face-comparisons"]
    detect_proof: ["dev/research/evaluations/2026-11-25-tcert-math-report.md#2-compactness-and-face-comparisons"]
  - name: scale collapse
    firmness: proved
    fixed: [nu]
    when: "The ordinary t scale tends to zero at the free or held location."
    detect: 'The location has multiplicity $k>\nu(n-k)$ in a sample of size $n$.'
    status: Unbounded
    detect_firmness: proved
    proof: ["dev/research/evaluations/2026-11-25-tcert-math-report.md#2-compactness-and-face-comparisons"]
    detect_proof: ["UnivariateML.TDist.std_heldLocation", "UnivariateML.TDist.std_joint_unbounded", "UnivariateML.TDist.exponent_all_tied"]
  - name: tie equality boundary
    firmness: proved
    fixed: [nu]
    when: "The ordinary t scale tends to zero at the free or held location."
    detect: 'Exact equality $k=\nu(n-k)$ gives a finite unattained scale-zero supremum.'
    status: ScaleBoundary
    detect_firmness: proved
    proof: ["dev/research/evaluations/2026-11-25-tcert-math-report.md#2-compactness-and-face-comparisons"]
    detect_proof: ["UnivariateML.TDist.std_heldLocation", "dev/research/evaluations/2026-11-07-std-held-data/derivation.md#joint-critical-atom-at-held-shape-at-least-one"]
  - name: fixed-sd collapse
    firmness: proved
    fixed: [mean, sd]
    when: 'Shape decreases to two with supplied mean and standard deviation held.'
    detect: 'At critical multiplicity k=2(n-k), exhaustive scalar certificates compare the finite unattained collapse supremum to every interior maximum and the normal face.'
    status: ScaleBoundary
    detect_firmness: proved
    proof: ["dev/research/evaluations/2026-11-25-tcert-math-report.md#2-compactness-and-face-comparisons"]
    detect_proof: ["dev/research/evaluations/2026-11-25-tcert-math-report.md#2-compactness-and-face-comparisons", "dev/research/evaluations/2026-11-25-tcert-math-report.md#cover-and-inclusion"]
  - model: 'norm'
    firmness: proved
    when: 'The shape $\nu$ tends to infinity with mean and sd fixed.'
    detect: All-free and shape-only held fits use exhaustive finite-interval and tail certificates. Joint held profiles can certify normal with a strictly negative first-order term, a uniform tail remainder and a complete compact cover; unresolved profiles retain legacy finite or limit decisions marked uncertified.
    status: 'NormalBoundary'
    detect_firmness: proved
    proof: ["UnivariateML.TDist.std_density_tendsto_normal"]
    detect_proof: ["dev/research/evaluations/2026-11-25-tcert-math-report.md#normal-face", "dev/research/evaluations/2026-11-25-tcert-math-report.md#cover-and-inclusion"]
  - model: lst
    firmness: proved
    when: 'The shape $\nu$ decreases to two with mean and ordinary t scale fixed; sd diverges.'
    detect: All-free fits use exhaustive profile and tail bounds; held-location/free-scale shape profiles retain converged numerical fits marked uncertified if the constrained comparison is unresolved.
    status: 'DfTwoBoundary'
    detect_firmness: proved
    proof: ["dev/research/evaluations/2026-11-25-tcert-math-report.md#normal-face"]
    detect_proof: ["dev/research/evaluations/2026-11-25-tcert-math-report.md#2-compactness-and-face-comparisons", "dev/research/evaluations/2026-11-25-tcert-math-report.md#cover-and-inclusion"]
references:
- Johnson, N. L., Kotz, S. and Balakrishnan, N. (1994). Continuous Univariate Distributions, Volume 1, Chapter 13.
  Wiley, New York.
- 'fGarch documentation (accessed 2026-10-31). fGarch: Rmetrics - Autoregressive Conditional Heteroskedastic Modelling.
  R package reference manual. https://cran.r-project.org/web/packages/fGarch/fGarch.pdf.'
holds: []
examples: |
  x <- diff(log(datasets::EuStockMarkets[, "DAX"]))
  mlstd(x)

group: normal and Student
construction:
- location-scale
relations:
  special_case_of:
  - family: sstd
    at:
      mean: mean
      sd: sd
      nu: nu
      xi: 1
  - family: lst
    at:
      mu: mean
      sigma: sd*sqrt((nu-2)/nu)
      df: nu
fit:
  method: profile-search
  certified: partial
  note: 'lst/certificate.hpp; lst/shape_certificate.hpp; lst/signed_face_certificate.hpp; lst/held_profile_certificate.hpp: All-free, fixed-shape and closed shape-only fits use global certificates conditional on practical arithmetic comparisons. Joint held profiles can certify finite winners by covering the conditional scale tube or the full location and shape box. Constrained normal limits use signed profile tails and complete compact covers. Balanced separated atoms with sd held can prove global nonuniqueness. Unresolved finite or limit nominations retain converged legacy decisions marked uncertified; failed searches and unsupported sub-epsilon precision requests stop. Coverage remains partial.'
areas:
- finance
- measurement and errors
classification: classical
classification_reason: A standard model for finite-variance Student errors parameterised by mean and standard deviation.
summary: Student-t provides a model for finite-variance Student errors parameterised by mean and standard deviation.
aliases: []
key_references:
- 2
existence:
  uniqueness: unknown
  statement: >-
    With all coefficients free, a finite MLE is not guaranteed: scale collapse, a normal limit or a location-scale $t_2$ limit can prevent attainment. Global uniqueness is unknown. Holding $\nu>2$ removes both shape limits; a tie of multiplicity $k$ gives unbounded likelihood if $k>\nu(n-k)$, while exact equality gives an unattained scale-zero supremum. With $\mu$ and shape held, a unique positive scale maximum exists exactly when $\nu(n-k)>k$, where $k$ counts observations at that location. Holding $\sigma$ removes scale collapse only when shape is also held; free shape can still collapse as $\nu\downarrow2$. Shape-only held fits isolate every maximum and compare the actual-hold faces. Joint held profiles can certify a finite winner when the compact cover and the applicable face comparisons close. Holding all coefficients leaves likelihood evaluation.
  reason: >-
    For ordinary t scale $a$, collapse contributes $a^{\nu(n-k)-k}$. With location and shape held, the log-scale score $\sum_i(\nu+1)d_i^2/(\nu a^2+d_i^2)-n$ decreases strictly from $\nu(n-k)-k$ to $-n$ when any residual is nonzero. The density limits in Details establish the shape faces, not global profile optimality.
  equivariance:
    group: affine
    map: {mean: "A + B*mean", sd: "B*sd"}
    evidence: >-
      The density has the form $\sigma^{-1} g((x-\mu)/\sigma)$ with $g$ free
      of location and scale. dev/validation/equivariance.py shows the density
      identity symbolically (SymPy) and at 24 seeded points on the dossier
      density (40 digits) and dpqr.hpp (binary64).
  collapse:
    at: any
    exponent: "nu*(n - k) - k"
    infimum: "2*n - 3*k"
    attained: false
    evidence: >-
      This dossier (existence reason): collapse contributes $a^{\nu(n-k)-k}$
      for the ordinary t scale $a$; for $k<n$, on the domain $\nu > 2$ the infimum
      $2n-3k$ is approached only as $\nu \downarrow 2$. At $k=n$ the exponent is $-n$ at every admissible shape.
---

The Student-t distribution is a symmetric, heavy-tailed alternative to the normal distribution.

## Details

With nu and sd held, [a polynomial sign formula](../../../../../dev/research/evaluations/2026-12-16-location-multiplicity.md)
counts all maximizing locations. On $k$ distinct observation levels the
sharp upper bound is $k$ when frequencies may vary. Every count from one
to $k$ occurs.

The location $\mu$ is the mean and $\sigma$ is the standard deviation. Smaller $\nu>2$ gives heavier tails. Held moments are preserved. Shape-only held fits use exhaustive scalar certificates; unresolved two-dimensional free-shape held profiles retain converged numerical fits marked uncertified.

For fixed mean and standard deviation, the ordinary t scale is
$\sigma\sqrt{(\nu-2)/\nu}$; the gamma ratio in the t normalizer
and $(1+z^2/\nu)^{-(\nu+1)/2}\to e^{-z^2/2}$ give the normal
density as $\nu\to\infty$. For the $t_2$ face, instead fix ordinary
t scale $a>0$ and let $\sigma=a\sqrt{\nu/(\nu-2)}$ diverge as
$\nu\downarrow2$; continuity of the ordinary t density gives the
location-scale $t_2$ density. Scheffé's lemma upgrades each to
total-variation convergence. Neither limit certifies the fitter's
numerical boundary comparison.

The [family analysis](../../../../../dev/research/evaluations/2026-10-29-p0-locscale.md) describes the limiting paths and the scope of the boundary comparisons.

With free degrees of freedom, a tie of multiplicity $k>2(n-k)$ makes the likelihood unbounded; equality enters the global comparison through its exact collapse supremum. A selected bounded collapse path stops separately from unboundedness; an unresolved comparison stops with a certificate failure.

This is the fGarch parameterisation: $\mu$ and $\sigma$ are the mean and standard deviation, and $\nu$ is greater than 2. A location-scale t distribution with 2 degrees of freedom has infinite variance and cannot be represented by finite coefficients in this parameterisation.

With $\nu$ held fixed, only location and scale are estimated by monotone
EM, stopping when the norm of the scale-standardized location and log-scale
scores is below the requested score tolerance. This nominates a point for the joint fixed-shape root inclusion below; score convergence alone is not its certificate. Failure to reach that tolerance is an error.
The normal and two-degree-of-freedom escapes do not apply to this subset.
Fixed $\nu$ must exceed 2.
For multiplicity $k$ in a sample of size $n$, collapse of ordinary t scale $a$ has likelihood
proportional to $a^{\nu(n-k)-k}$. A negative exponent is reported as
unbounded; equality is reported separately as a scale-collapse boundary,
without claiming unboundedness or certifying a regular MLE (Cauchy equality
can have nonunique attained fits). Strictly positive exponents for every tie
permit the regular fixed-parameter fit.


Holds use the ordinary t scale $\sigma\sqrt{(\nu-2)/\nu}$. With mean held, only its tie multiplicity drives scale collapse. With standard deviation held, the $\nu\downarrow2$ limit forces ordinary scale to zero, rather than giving a finite-scale t2 law. The conditional normal face remains eligible. When the standard deviation is free, the conditional ordinary t2 face is eligible but requires a separate global comparison. Shape-only fits compare their actual-hold normal and collapse faces with exhaustive finite-interval and tail bounds. Two-dimensional held searches without global enclosures retain converged numerical fits marked uncertified. Fixed-shape location and scale subsets use the certificates below.

The [2026-11-04 certificate study](../../../../../dev/research/evaluations/2026-11-04-t-cert-report.md)
proves geodesic convexity of the fixed-shape nuisance objective for
$\nu\ge1$, gives explicit nuisance containment and finite-interval profile
upper bounds, and derives the refitted normal-seam expansion. With $z_i=(x_i-\bar x)/s_N$ and
$s_N^2=n^{-1}\sum_i(x_i-\bar x)^2$, its first coefficient in
$\xi=1/\nu$ is $n(\overline{z^4}-3)/4$. A negative coefficient certifies
only local preference for the normal limit: the study retains a sample with
negative slope and a strictly better finite fit. The subsequent root inclusion and uniform-neighborhood arguments supply coefficient and global exclusion checks in the native certificate described below.

When the largest tie multiplicity satisfies $k<2n/3$, a finite all-free
maximum exists if and only if some point with $\nu>2$ reaches or exceeds
both the optimized normal likelihood and the optimized ordinary-scale
$t_2$ likelihood. Equality is included. The linked study proves this
criterion using uniform nuisance containment and profile continuity; it
does not establish general shape unimodality or uniqueness. The all-free native certificate now makes exhaustive comparisons conditional on its computed enclosures.


The 2026-11-06 native port makes the certificate the all-free default.
The [arithmetic and acceptance note](../../../../../dev/research/evaluations/2026-11-06-t-port-data/arithmetic.md)
records formulas, margins, rejected arithmetic choices and guarded failures.
The grid supplies proposals only. Root acceptance requires a strict
contraction self-map, a uniform nuisance-ball inward bound and a positive
Hessian congruence throughout a larger product neighborhood. Geodesic
convexity identifies every conditional nuisance optimum there; the Schur
complement makes the retained profile neighborhood strictly concave.
Every exterior finite shape interval receives a chord upper bound, and the
entire normal tail receives a signed or unsigned bound. At the lower face,
the relative endpoint chord compares the same exact endpoint on both sides.
A positive-scale endpoint additionally needs nuisance root inclusion.

The [shared Student certificate](../../../../../dev/research/evaluations/2026-12-29-student-cert.md)
measures local location displacements in units of the proposed ordinary
t scale. Its curvature box may reach the $t_2$ face under strict atom
mass. An interior root box must stay strictly above two before conversion
to standard deviation.

With both nuisance coefficients free, the normal-seam search and root
inclusion use ordinary t scale and $\tau=1/\nu$. A resolved positive
normal-face profile score excludes the normal recommendation. Positive
ordinary-scale boxes with $\tau<1/2$ map to standard deviation by the
factor $(1-2\tau)^{-1/2}$. Refinement uses ordinary log scale and inverse df,
with the Newton correction evaluated in mean/SD units.
[Normal-seam derivation and seeded replay](../../../../../dev/research/evaluations/2026-12-01-lst-seam-report.md).

Arithmetic is binary64, with operation margins of 64 epsilon times endpoint
magnitude plus the minimum subnormal; cancellation branches use the operand
magnitudes. Sums have a separate depth-dependent margin.
Normalization uncertainty is propagated from the original observations.
Gamma-ratio recurrences and integrated alternating remainders avoid large
gamma subtraction. Relative normal losses and log1p remainders avoid
subtracting full likelihoods at the normal seam. Certification is in exact
arithmetic conditional on the computed bounds and strict comparisons, with
these practical floating-point margins; it is not outward-rounded interval
arithmetic.

Binary-carry pairwise sums limit accumulation depth. The stable point-score
combination in the linked note preserves shape/nuisance cancellation near
normal. Exact common replication is reduced before fitting and all likelihood
bounds are multiplied back.

All proposal, line-search and neighborhood loops are bounded. The default
cache permits `128 * min(iterlim, 100000)` profiles; shapes beyond 1e14 are a numerical-domain
refusal, never a fitted cap. When the all-free global comparison or basin
inclusion remains open, a feasible improving nomination can be returned as
uncertified after a successful coefficient-accuracy check. Location width is
measured in empirical normal-scale units; scale and shape widths are relative.
The all-free enclosure isolates a basin at relative width $10^{-6}$.
An analytic observed-information Newton correction then checks the requested
accuracy of the public coefficients. Held fixed-shape and shape-only subsets use the certificates below; unresolved two-dimensional free-shape held profiles retain converged numerical fits marked uncertified.

Normal stops carry `(mean,sd)`; positive ordinary-scale t2 stops carry
`(mu,sigma,df=2)`. A bounded collapse stop carries the diagnostic path
`(mu,df)` under the descriptive label `unavailable:t-scale-collapse`, with its limiting likelihood bounds.
That path is not a public density family and does not assign a continuous
density to an atomic weak limit. Budget and numerical stops preserve finite
witnesses where available; unknown global upper bounds remain infinite.

## Decision history

The all-free default uses the native certificate. Held subsets use the fixed-shape and scalar shape certificates below; unresolved joint free-shape profiles retain converged numerical fits marked uncertified.

The 2026-11-04 TASK-140 study retains the existing default: its whole-profile
value enclosures do not yet establish a certified global coefficient vector.
See the linked certificate study for proofs, counterexamples and reproducible
checks.

The 2026-10-31 fit-speed revision hoists the fixed-df normalizer in the shared
lst conditional search used by held-scale fits. It preserves scale
reconstruction, likelihood grouping, observation order and all nominated/refined
points. See the lst dossier for the shared method; this does not certify the
existing numerical grid globally. See the [paired evidence and rejected
trials](../../../../../dev/research/evaluations/2026-10-31-fit-speed-report.md).

The shared profile search caches grid-point values, avoiding repeated nested
location profiles without changing the grid, refinement or convergence checks.
This reuse does not certify that the grid finds every mode.

When standard deviation is held and shape is free, each proposed
$\nu>2$ gives the ordinary scale $s=\mathrm{sd}\sqrt{(\nu-2)/\nu}$.
At that scale the shared location search bounds blocks of candidates by
allowing each observation its own nearest location in the expanded block.
The [bound and replay](../../../../../dev/research/evaluations/2026-12-29-student-held.md)
describe the comparison margin and the separate certificate in the
original standard-deviation coordinates.

At a critical atom b with multiplicity $k=2(n-k)$, the fixed-shape
ordinary t2 supremum is
$-n\log2-3\sum_{x_i\ne b}\log|x_i-b|$, approached by ordinary scale
collapse. It is unattained at positive scale. The endpoint value alone
does not decide the all-free fit. Balanced two-point data instead have a
strictly increasing optimized likelihood throughout $\nu>2$ and select
the normal supremum.

For the symmetric three-point sample with mass $2/3$ at b and $1/6$ each
at $b-d$ and $b+d$, $d>0$, the entire profile is strictly decreasing as
$\nu$ increases over $(2,\infty)$. Its collapse supremum is approached
as $\nu\downarrow2$. Its normal
seam slope is exactly zero, with positive second coefficient $n/4$;
the zero slope does not make the normal the winner. The ordinary fitted
scale satisfies $s^2=d^2(\nu-2)/(3\nu)$ and standard deviation stays
$d/\sqrt3$ along this path. This is a collapse limit, with supremum
$-n\log(2d)$, rather than a positive ordinary-scale t2 fit.

The [root and lower-face derivation](../../../../../dev/research/evaluations/2026-11-05-t-root-data/derivation.md)
proves these endpoint statements and gives a relative chord inequality
that can exclude a whole punctured endpoint neighborhood. It also derives
the analytic Hessian in upper-half-plane coordinates, root inclusion and
uniform nuisance/profile-curvature checks. These arguments underlie the all-free native certificate; held profiles require their own constrained bounds.

## Fixed-shape held certificates

At held $\nu>2$, the ordinary scale is
$s=\sigma\sqrt{(\nu-2)/\nu}$. The [lst fixed-shape certificates](../lst/README.md)
therefore apply to free mean, free standard deviation, or their joint fit.
The relative standard-deviation enclosure has the same width as ordinary
scale because shape is held. Candidate diagnostics are transformed back
to `(mean,sd,nu)` for held-standard-deviation location ties.

For observations $\pm b$ and held sd, two equal location maxima occur at
$\pm\sqrt{b^2-(\nu-2)\sigma^2}$ when
$b^2>(\nu-2)\sigma^2$; the fitter retains both and stops as
`CertificateTie`. Joint fixed-shape root inclusion uses the strict atom
condition; it does not extend to general free-shape held constraints.

The [held-subset derivation and validation](../../../../../dev/research/evaluations/2026-11-07-std-held-report.md)
records the proofs and remaining bounds. In particular, holding sd while
shape varies changes ordinary scale and the lower face. Unresolved two-dimensional free-shape profiles retain converged numerical fits marked uncertified; the family-wide certification remains partial.

With mean and sd held, a closed `lst/shape_certificate.hpp` cover isolates
every possible shape maximum and compares the conditional normal and lower faces. For
$k$ observations at the held mean, the lower-face exponent is $n-3k/2$.
At critical equality its finite collapse supremum is
$-n\log(2\sigma)-3\sum_{x_i\ne\mu}\log(((x_i-\mu)/\sigma)^2)/2$;
a relative endpoint bound excludes the whole punctured neighborhood.
The lower face has zero ordinary scale and is distinct from the positive
ordinary-scale $t_2$ face eligible when sd is free.

Transport to standard deviation must preserve the certified relative scale
accuracy, including for subnormal coefficients. If a held standard deviation
maps to a nonnormal ordinary scale, nonconstant location search refuses;
all-held points and constant-sample location maxima are evaluated directly
in standardized coordinates.

The [constrained-shape derivation](../../../../../dev/research/evaluations/2026-11-08-std-free-data/derivation.md)
gives the actual-hold normal-tail bounds and relative collapse-face inequality.

With standard deviation held, consider equally weighted atoms separated by
more than $30\,\mathrm{sd}$. Let $d$ be their half-gap, $u$ the displacement
of the mean from their midpoint, and $h=(\nu-2)\,\mathrm{sd}^2$. The product
of the two density denominators is
\[
  (u^2-d^2+h)^2+4d^2h.
\]
The centered maximum for $h\ge d^2$ is excluded by the variance bound
$f(b)\le 3/(2b^3)$ at standardized distance $b>15$, which a shape-three
off-center witness exceeds. For $h<d^2$ the maximizing locations satisfy
$u=\pm\sqrt{d^2-h}$. In $t=\nu-2$ the off-center profile's score, multiplied
by $4/n$, is
\[
  2\{\psi((t+3)/2)-\psi((t+2)/2)\}+1+1/t-\log(4d^2/(t\,\mathrm{sd}^2)).
\]
It tends to positive infinity at zero and decreases strictly up to $t=1$.
The bound $\psi_1(z)\le 1/z+1/z^2$ gives a negative score on $[1,8]$
and on $[8,d^2/\mathrm{sd}^2]$, using the respective logarithm lower
bounds $\log(900/8)$ and $\log 4$. Thus there is one shape root and
exactly two maximizing coefficient vectors. Signed bisection and interval
transport enclose both at the requested tolerance. If either enclosure
cannot meet that tolerance, the symmetry proof still supplies the two
likelihood witnesses for an unresolved stop.

With mean held and sd free, the conditional normal profile has first
coefficient $n(b_2-3)/4$, with kurtosis measured about the held mean.
With sd held, its coefficient is
$\sum_i(z_i^4-6z_i^2+3)/4$ at the fitted normal centre. A negative
coefficient closes an infinite tail only after nuisance bounds are checked;
finite shape and location boxes complete a global normal-face proof.
The [signed-face derivation](../../../../../dev/research/evaluations/2026-11-08-std-free-data/signed-derivation.md)
includes a negative-coefficient sample whose finite Student fit still
beats normal. An unresolved positive-scale $t_2$ nomination keeps the
`mllst` limit decision and an uncertified flag.

## d/p/q/r

Normal convergence at fixed standardized observations is not uniform at
observations of order $\sqrt{\nu}$. The [overflow checks](../../../../../dev/research/evaluations/2026-11-09-tail-extreme-data/std-overflow-oracle.py)
cover densities where the observation's square overflows but its ratio to
shape remains finite.

With held standard deviation, shape refinement differentiates the ordinary scale factor $\sqrt{(\nu-2)/\nu}$ as well as the Student kernel; treating that factor as constant solves a different likelihood.

The CDF and quantile use the [Student tail and quantile coordinates](../lst/README.md#tail-and-quantile-coordinates)
with the scale sqrt((shape-2)/shape) carried inside the ratio.

## Finite joint free-shape profiles

With mean held at the exact center of reflection of the sample, the unique fixed-shape nuisance maximum shares that center under strict atom mass. A finite all-free global certificate then also covers the held-mean likelihood. The constrained refinement checks the returned standard deviation and degrees of freedom in public units.

With standard deviation held and an interior shape proposal, a joint interval cover can exclude other location and shape branches. The finite witness must beat both eligible shape tails, and contraction must enclose the root at the requested coefficient accuracy. An unclosed cover leaves the checked search flagged uncertified.

For other held-mean interior nominations with a separated positive normal-face coefficient, the monotone scale score encloses the full conditional scale tube at each shape. A finite certificate needs the entire shape cover and a joint root inclusion in the two free coordinates.

## Exact rounding pilot

Hold the mean and $ν>2$. Setting $B=ν-2$ compares the public standard deviation directly, avoiding a rounded intermediate scale.
The [Lean scale search](../../../../../dev/lean/UnivariateML/Family/StudentScaleCheck.lean)
classifies the collapse exponent and proves nearest-even rounding for
positive-exponent fits on rational inputs. The [regression checks](../../../../../dev/validation/rounding/StudentScaleChecks.lean)
exercise the shared scale kernel. The [C++17 pilot](../../../../../dev/validation/rounding/native/rational64.md)
implements these comparisons with a checked integer budget. The package
fitter remains unchanged.
