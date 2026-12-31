---
id: lst
inference_numeric:
  - regime: primary interior
    available: true
    condition: "finite mu, sigma > 0 and df > 0; when df and mu are both free require df > 1; any regular subset free"
    classification: "dev/research/evaluations/2026-10-31-inference-1-report.md#family-by-family-classification"
regularity: []
name: Location-scale Student-t
support: {type: real, lower: -inf, upper: inf, closed: [false, false]}
params:
- name: mu
  symbol: '\mu'
  role: location
  domain: (-inf, inf)
  simulate: 0.0
  kind: regular
- name: sigma
  symbol: '\sigma'
  role: scale
  domain: (0, inf)
  simulate: 1.0
  kind: regular
- name: df
  symbol: '\nu'
  role: df
  domain: '(0, inf)'
  simulate: 5
  fit_domain:
    lower: 1.0
    restriction:
      mechanism: collapse
      exempt_when_held:
      - - mu
      reason: Estimating df with free mu is restricted to df >= 1 to exclude
        small-shape scale collapse. Holding mu removes this fitting bound,
        but observations equal to that mu still require collapse diagnostics.
  kind: regular
r:
  density: dlst
  sampler: rlst
  control:
    df: Optional held df; NULL estimates it.
    sigma: Optional held sigma; NULL estimates it.
    mu: Optional held mu; NULL estimates it.
    tol: Relative coefficient accuracy. Joint interior representatives use an analytic observed-information Newton correction. Scalar held fits use signed coefficient brackets.
    iterlim: "Work limit per solve: 1 * min(iterlim, 100000) solver iterations; per certificate: 128 * min(iterlim, 100000) certificate evaluations."
log_density: loggamma((df+1)/2) - loggamma(df/2) - log(df*pi)/2 - log(sigma) - (df+1)*log(1+((x-mu)/sigma)**2/df)/2
limits:
  - name: scale collapse
    firmness: proved
    when: The free scale tends to zero at the fitted or held location.
    detect: The collapse exponent is negative at an attainable location; critical equality uses the separate fixed-shape analysis.
    status: Unbounded
    message: "scale"
    detect_firmness: proved
    proof: ["UnivariateML.TDist.collapse_power", "UnivariateML.TDist.collapse_unbounded"]
    detect_proof: ["dev/research/evaluations/2026-11-25-tcert-math-report.md#2-compactness-and-face-comparisons"]
  - name: scale collapse
    firmness: proved
    fixed: [df]
    when: "The scale tends to zero at the free or held location."
    detect: 'The location has multiplicity $k>\nu(n-k)$ in a sample of size $n$.'
    status: Unbounded
    detect_firmness: proved
    proof: ["dev/research/evaluations/2026-11-25-tcert-math-report.md#2-compactness-and-face-comparisons"]
    detect_proof: ["UnivariateML.TDist.collapse_unbounded", "UnivariateML.TDist.joint_unbounded"]
  - name: tie equality boundary
    firmness: proved
    fixed: [df]
    when: "The scale tends to zero at the free or held location."
    detect: 'At $k=\nu(n-k)$, held location gives an unattained supremum. With free location, $k$ counts the largest atom. At shape at least one equality is unattained except for the attained balanced two-point Cauchy curve. Below shape one, joint equality can return an uncertified finite result. The equality-specific numerical stop applies if the search has no successful candidate.'
    status: ScaleBoundary
    detect_firmness: proved
    proof: ["dev/research/evaluations/2026-11-25-tcert-math-report.md#2-compactness-and-face-comparisons"]
    detect_proof: ["UnivariateML.TDist.heldLocation_equality", "dev/research/evaluations/2026-11-07-std-held-data/derivation.md#joint-critical-atom-at-held-shape-at-least-one"]
  - model: norm
    firmness: proved
    when: 'The shape $\nu$ tends to infinity, retaining finite location and scale.'
    detect: All-free and shape-only held fits use exhaustive finite-interval and tail certificates. Joint held profiles can certify normal with a strictly negative first-order term, a uniform tail remainder and a complete compact cover; unresolved profiles retain legacy finite or limit decisions marked uncertified.
    status: NormalBoundary
    detect_firmness: proved
    proof: ["UnivariateML.TDist.density_tendsto_normal"]
    detect_proof: ["dev/research/evaluations/2026-11-25-tcert-math-report.md#normal-face", "dev/research/evaluations/2026-11-25-tcert-math-report.md#cover-and-inclusion"]
holds: []
examples: |
  x <- diff(log(datasets::EuStockMarkets[, "DAX"]))
  mllst(x)

group: normal and Student
construction:
- location-scale
relations: {}
fit:
  method: profile-search
  certified: partial
  note: 'lst/certificate.hpp; lst/shape_certificate.hpp; lst/signed_face_certificate.hpp; lst/held_profile_certificate.hpp: All-free, fixed-shape scalar and closed shape-only fits use global certificates conditional on practical arithmetic bounds. Joint held-shape fits at shape >= 1 and a held-scale Cauchy regime retain their certificates. Joint held profiles can certify finite winners by covering the conditional scale tube or the full location and shape box. Constrained normal limits use signed profile tails and compact covers. Unresolved finite or limit nominations retain converged legacy decisions marked uncertified. Symmetric subunit samples can prove global nonuniqueness; generic subunit joint fits use a locally accurate search without a global certificate.'
areas:
- measurement and errors
classification: classical
classification_reason: A standard model for robust location-scale errors allowing Student degrees of freedom below
  two.
summary: Location-scale Student-t provides a model for robust location-scale errors allowing Student degrees of
  freedom below two.
aliases:
- "location-scale t"
- "Student t"
- "Pearson type VII"
references:
- 'Wolodzko, T. and Klinke, S. (2026). extraDistr: Additional Univariate and Multivariate Distributions. R package
  reference manual, version 1.10.0.5. https://cran.r-project.org/web/packages/extraDistr/extraDistr.pdf.'
key_references:
- 1
existence:
  uniqueness: unknown
  statement: >-
    With all coefficients free, fitting is restricted to $\nu\ge1$; a finite MLE is not guaranteed because scale collapse or the normal limit can intervene. Global uniqueness is unknown. Holding positive $\nu$ removes the normal escape; collapse has exponent $\nu(n-k)-k$ at a location with $k$ ties. With $\mu$ and $\nu$ held, a unique positive scale maximum exists exactly when $\nu(n-k)>k$; equality gives a finite unattained scale-zero supremum. Holding $\mu$ exempts estimated $\nu$ from the lower fitting bound, and any observation at that location then makes the free-scale, free-$\nu$ likelihood unbounded. Holding $\sigma$ removes scale collapse. A joint held profile can certify a finite winner when its boundary and stationary-point comparisons close. Global uniqueness across generic free-shape samples remains open. Holding all coefficients leaves likelihood evaluation.
    With all parameters free and each atom strictly below half the sample,
    empirical kurtosis above three guarantees finite attainment. A sufficient
    test for normal escape uses a bound from pairwise spacings, valid also
    for asymmetric samples.
  reason: >-
    The scale score at fixed location and shape is $\sum_i(\nu+1)d_i^2/(\nu\sigma^2+d_i^2)-n$. It decreases strictly from $\nu(n-k)-k$ to $-n$ when any residual is nonzero. Its equality case is strictly negative at every positive scale. Free location or shape lacks this monotonicity argument.
  equivariance:
    group: affine
    map: {mu: "A + B*mu", sigma: "B*sigma"}
    evidence: >-
      The density has the form $\sigma^{-1} g((x-\mu)/\sigma)$ with $g$ free
      of location and scale. dev/validation/equivariance.py shows the density
      identity symbolically (SymPy) and at 24 seeded points on the dossier
      density (40 digits) and dpqr.hpp (binary64).
  collapse:
    at: any
    exponent: "df*(n - k) - k"
    infimum: "n - 2*k"
    attained: true
    evidence: >-
      This dossier (existence statement and reason) gives the collapse
      exponent $\nu(n-k)-k$. With location free, estimated shape ranges over
      $\nu\ge1$ and the infimum is attained at $\nu=1$. With location held and
      $k<n$, free shape ranges over $\nu>0$ and gives infimum $-k$ as $\nu\downarrow0$.
---

The location-scale Student t includes heavy-tailed distributions with infinite variance.

## Details

With df and sigma held, [a polynomial sign formula](../../../../../dev/research/evaluations/2026-12-16-location-multiplicity.md)
counts all maximizing locations. On $k$ distinct observation levels the
sharp upper bound is $k$ when frequencies may vary. Every count from one
to $k$ occurs.

The location $\mu$ is the centre of symmetry, $\sigma$ is the ordinary Student scale, and $\nu$ controls tail weight. The mean exists only for $\nu>1$ and the variance only for $\nu>2$. Holding a coefficient preserves its value while the others are fitted.

The [family analysis](../../../../../dev/research/evaluations/2026-10-29-p0-locscale.md) describes the limiting paths and the scope of the boundary comparisons.

$\sigma$ is a scale, not a standard deviation. With location free, estimating shape restricts $\nu$ to be at least 1 and includes the attained Cauchy member at $\nu=1$. Unrestricted positive degrees of freedom allow unbounded likelihood through scale collapse. Strictly more than half the observations at one value makes the all-free likelihood unbounded. At exact half mass the finite Cauchy collapse supremum enters the global comparison; it is not an automatic all-free failure. Balanced two-point data select the normal supremum by an exact monotonicity theorem.

The main all-free certificate requires root inclusion, a uniform profile neighborhood and exclusion of every other shape interval and the normal tail.

If that calculation fails numerically, a
[paired-gap bound](../../../../../dev/research/evaluations/2026-12-29-wide-student.md)
can certify the Cauchy endpoint directly. This helps when outliers make
the fitted scale tiny in units of the empirical standard deviation.
Each atom must have strictly less than half the mass. A Cauchy disk
encloses the unique conditional maximum within the requested tolerance.
For its mean log likelihood lower bound $L$, pair the smallest observation
with the largest, the next smallest with the next largest, and so on.
If the positive pair differences $g_j$ satisfy
$\sum_j\max(0,\log g_j + L + \log 4)>n\log 2$, every larger shape and
the normal limit lose strictly. The result is certified with `df = 1`
and `unique = TRUE`. If only the disk closes and the ordinary fallback
also fails, the fit reports the unresolved shape comparison and retains
the Cauchy point as a witness.

With $\nu\ge1$ held fixed, monotone EM nominates location and scale when the norm of the scale-standardized location and log-scale scores is below the requested score tolerance. For held shape at least one, this nominates a point for the root inclusion below. Failure to reach the score tolerance is an error; a small residual alone is not the certificate.
The normal escape does not apply to this subset.
Fixed $\nu$ may be any positive finite value when its collapse condition
permits a finite MLE.
For multiplicity $k$ in a sample of size $n$, scale collapse has likelihood
proportional to $\sigma^{\nu(n-k)-k}$. A negative exponent is reported as
unbounded; equality is reported separately as a scale-collapse boundary,
without claiming unboundedness or certifying a regular MLE (Cauchy equality
can have nonunique attained fits). Strictly positive exponents for every tie
permit the regular fixed-parameter fit.


Conditional fits preserve held location $\mu$ and scale $\sigma$. With location held and scale free, only ties at that location contribute to collapse: the exponent is $\nu(n-k)-k$. A negative exponent is unbounded; at equality and fixed shape the collapse supremum is not attained. Free shape has lower bound one with location free; held location exempts that bound. The conditional normal face requires an actual-hold tail certificate. Holding scale removes scale collapse. Held-scale/free-location/free-shape fits can certify the Cauchy face using a uniform shape-score bound. Shape-only fits use exhaustive scalar certificates. Unclosed two-dimensional held profiles retain successful numerical results marked uncertified. At fixed shape, held-scale location fits use exhaustive stationary-point isolation.

With shape free, any observation equal to the held location permits scale collapse
through sufficiently small positive shape when scale is free, and fitting stops.

With $\mu$ held, the lower shape restriction is exempt. Observations equal to that location make the free-scale/free-shape likelihood unbounded; unresolved two-dimensional free-shape cases retain converged numerical fits marked uncertified.

The [2026-11-04 certificate study](../../../../../dev/research/evaluations/2026-11-04-t-cert-report.md)
proves geodesic convexity of the fixed-shape nuisance objective for
$\nu\ge1$, gives explicit nuisance containment and finite-interval profile
upper bounds, and derives the refitted normal-seam expansion. With $z_i=(x_i-\bar x)/s_N$ and
$s_N^2=n^{-1}\sum_i(x_i-\bar x)^2$, its first coefficient in
$\xi=1/\nu$ is $n(\overline{z^4}-3)/4$. A negative coefficient certifies
only local preference for the normal limit: the study retains a sample with
negative slope and a strictly better finite fit. The subsequent root inclusion and uniform-neighborhood arguments supply coefficient and global exclusion checks in the native certificate described below.

When the largest tie multiplicity satisfies $k<n/2$, a finite all-free
maximum exists if and only if some finite admissible point reaches or exceeds
the optimized normal likelihood. Equality is included. The Cauchy member is
attained within the fitting domain; it remains eligible as a finite maximum.
The linked study proves this criterion using uniform nuisance containment
and convergence of the profile to the normal likelihood.

Under this same strict mass condition, the
[sample-only tests](../../../../../dev/research/evaluations/2026-12-29-student-existence.md)
can sometimes settle existence before fitting. A fourth standardized
moment above three gives a finite fit. For the opposite direction, the
pairwise distance bound compares every finite Student likelihood with
the fitted normal. Checking the bound at both ends of each interval in
$1/\nu$ suffices by convexity when the same pair weights serve both ends.
If all comparisons are strict in favor of the normal, the supremum is
unattained. The study measures how often these tests leave the answer
open. The package continues to use the full search.

## R notes

Estimated coefficients on an applicable `fit_domain` bound carry `restricted`
and emit a warning of class `univariateML_restricted`. Held coefficients are
not flagged. README hold exemptions apply to free coefficients. Failed
optimizers return a failure status unless the score norm in fitting
coordinates is below `1e-3`; unresolved scalar searches stop.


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

For an interior fit near the Cauchy restriction the certificate measures
location displacements in units of the proposed ordinary scale. Mixed
derivatives bound the change in nuisance scores across the shape interval.
The larger curvature box may cover $\nu=1$ under strict atom mass, while
the interior root enclosure must stay strictly above one. A stalled
subdivision leaves the comparison unresolved.
[Derivation and boundary regressions](../../../../../dev/research/evaluations/2026-12-29-student-cert.md).

At the normal limit the inward profile score is
$\tfrac14\sum_i(z_i^4-3)$, with $z_i$ standardized by the fitted normal.
A resolved positive score excludes the normal recommendation. When the
shape grid supplies no improving point, the profile's quadratic expansion
nominates a shape in $\tau=1/\nu$ for a likelihood check. Near the limit,
root inclusion and coefficient refinement use $(\mu,\log\sigma,\tau)$.
The Hessian and nuisance tube can enclose the whole collar through $\tau=0$.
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
accuracy of the public coefficients. Shape-only and fixed-shape held subsets use the certificates below; unresolved two-dimensional free-shape profiles retain successful numerical results marked uncertified.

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

The 2026-10-31 fit-speed revision computes the fixed-df likelihood normalizer
once per conditional nuisance search. It retains the scale reconstruction
exp(log(s)), per-observation grouping and input-order reduction of LstCost, so
repeated evaluations have the same represented values. The shared routine is
also used by held-scale standardized Student-t fits. No grid or stopping rule
changes. See the [paired evidence and rejected
trials](../../../../../dev/research/evaluations/2026-10-31-fit-speed-report.md).

The shared profile search caches each grid-point value within a search. This
avoids repeating nested location profiles while preserving the grid, refinement,
comparisons and convergence checks; it does not strengthen global guarantees.

When scale is held and location and shape are free, the numerical search
can skip blocks of location candidates at each proposed shape. Projecting
each observation onto the block gives its greatest possible density there.
The block includes both neighboring grid points to cover the full refinement
brackets. A block is skipped only if the summed log bound, with a rounding
allowance, falls strictly below an evaluated grid value. The full search
remains available when squared standardized distances could overflow.
The [paired checks](../../../../../dev/research/evaluations/2026-12-29-student-held.md)
cover both scale conventions. Global certification uses the separate
location and shape cover.

The held-location scale route retains residual log magnitudes to avoid squared-residual overflow; the strengthened bracket acceptance is described below.

At a critical half-mass atom b, the fixed-shape Cauchy supremum is
$-n\log\pi-2\sum_{x_i\ne b}\log|x_i-b|$. It is attained only for
balanced two-point data, with nonunique nuisance fits. That exceptional
Cauchy member is strictly dominated in the all-free problem: for balanced
two-point data the optimized likelihood is strictly increasing in shape
toward the normal supremum. With more support points the Cauchy collapse
endpoint is unattained; its value alone does not decide the all-free fit.

The [root and lower-face derivation](../../../../../dev/research/evaluations/2026-11-05-t-root-data/derivation.md)
proves these endpoint statements and gives a relative chord inequality
that can exclude a whole punctured endpoint neighborhood. It also derives
the analytic Hessian in upper-half-plane coordinates, root inclusion and
uniform nuisance/profile-curvature checks. These arguments underlie the all-free native certificate; held profiles require their own constrained bounds.

## Fixed-shape held certificates

With both location and shape held, the strictly decreasing log-scale score
brackets the unique maximum when the collapse exponent is positive. The
returned log-scale bracket must have width at most $10^{-10}$; score signs
at offsets $5\times10^{-9}$ must additionally exceed a roundoff allowance
$256\epsilon n\max(4+\log(1+\nu)+n,\max_i|w_i|)$, where
$w_i=2(\log|x_i-\mu|-\log s)-\log\nu$ and $s$ is ordinary t scale.
Equality yields the unattained scale-zero supremum with its likelihood.

With ordinary scale and shape held, every stationary location lies in the
sample range. `lst/location_certificate.hpp` covers that range with score
and curvature enclosures, isolates all possible maxima, and compares their
likelihood intervals. Two observations at $\pm b$ have two equal maxima
$\pm\sqrt{b^2-\nu s^2}$ when $b^2>\nu s^2$. Such comparisons stop as
`CertificateTie` with both candidates; no uniqueness is assumed. Degenerate
curvature, insufficient coefficient accuracy and exhausted work stop.
The arithmetic uses the existing practical $64\epsilon$ enclosure margins;
it does not claim outward-rounded intervals.

For joint location/scale with held shape at least one and the strict atom
inequality, geodesic convexity makes an included stationary root global.
EM nominates the point; Newton refinement and a two-dimensional contraction
inclusion verify it. The complete location and relative scale widths must
be below $10^{-6}$. The balanced two-point Cauchy equality keeps its existing
attained, nonunique route after verifying its maximizing curve in physical coordinates. An endpoint-rounded midpoint stops numerically. Subunit-shape joint fits retain the symmetry exclusion when it proves nonuniqueness. Otherwise quantile starts nominate local maxima, checked with analytic observed information and contracting Newton corrections. Failed joint inclusion at shape at least one retains the locally accurate search point without a global certificate.

The [held-subset derivation and validation](../../../../../dev/research/evaluations/2026-11-07-std-held-report.md)
records the proofs, actual-hold normal-seam coefficients, unresolved
free-shape bounds and regression evidence. These gaps keep certification
partial; unresolved two-dimensional free-shape profiles retain converged numerical fits marked uncertified.

With location and ordinary scale held, `shape_certificate.hpp` covers the
whole positive shape axis. The bound $f_\nu(x;\mu,\sigma)\le
\sqrt{\nu}/(2\sigma)$ excludes a neighborhood of zero using a finite
witness. A closed scalar root cover and actual-hold normal-tail bounds
then compare all maxima and the normal supremum. Holding location exempts
shape from the lower fitting restriction; no artificial shape floor is used.

Outside the decreasing-shape Cauchy and certified normal regimes,
converged two-dimensional nominations retain their finite or limit decisions
with `certified=false`. A failed solve still stops; a strictly better
likelihood witness rejects a proposed face.

With scale held and location free, a sufficiently large sample range permits
a uniform-in-location proof that the likelihood strictly decreases in shape
on $\nu\ge1$. The fitter bounds the shape derivative on a finite interval
and closes the infinite tail analytically, then certifies the location fit
at the attained Cauchy endpoint. The [derivation](../../../../../dev/research/evaluations/2026-11-07-std-held-data/derivation.md#held-scale-decreasing-shape-regime)
gives the sufficient bound; failure of that bound implies no shape decision.
Both stages share the certificate evaluation budget. This regime needs
ordinary scale held and does not transfer to held standard deviation.

Collapse equality is evaluated at the supplied binary64 shape, using fused
multiply-add for $\nu(n-k)-k$. A rounded product can otherwise manufacture
equality; for example, stored `8/3` is slightly below the exact 8-to-3
critical ratio and gives strict unboundedness.

Location accuracy with scale held uses the sample range as its floor (the supplied scale for a constant sample),
so a large held scale cannot mask an inaccurate location. Scale estimates
must survive logarithmic round-trip checks after conversion to physical
coordinates; an unrepresentable accurate estimate causes a numerical stop.
The [constrained-shape derivation](../../../../../dev/research/evaluations/2026-11-08-std-free-data/derivation.md)
gives the exempt lower-shape tail and actual-hold normal-tail bounds.

At held shape below one, strict atom inequalities imply existence but do not
imply uniqueness. For exactly symmetric data, the fitter bounds the entire
centered scale profile using its monotone scale score. If reflected finite
witnesses both strictly beat that bound, symmetry proves at least two distinct
global maximizers. For example, $(-100,-99,0,99,100)$ at shape $1/2$ passes this
test. Candidate coefficients in this stop are likelihood witnesses, not
maximizer enclosures. If the symmetry proof does not close, the joint search
retains a locally checked uncertified fit when it converges. Exact symmetry
is verified on binary64 input sums.

For held location and free scale, the first normal-profile coefficient is
$n(b_2-3)/4$ about the supplied centre. For held ordinary scale it is
$\sum_i(z_i^4-2z_i^2-1)/4$ about the fitted normal location. Uniform
remainders, nuisance root brackets and the finite shape/location cover
can certify the normal limit despite location modes on the Cauchy face.
The [signed-face derivation](../../../../../dev/research/evaluations/2026-11-08-std-free-data/signed-derivation.md)
explains the actual-hold bounds. Zero or uncertain first-order signs retain
uncertified legacy decisions when the search converges.

## d/p/q/r

At large degrees of freedom, direct Student tails avoid a beta argument whose
complement has rounded away. From df=1e8 a tail at z is the density at z times
the integral over s of exp(-(df+1)/2 log1p(((z+s)^2-z^2)/(df+z^2))), taken by
quadrature, with the log density in two words. The difference 1-z of the beta
coordinate is never formed: at df=1e17 it had lost every digit, and log P at
z=-150.77 was wrong. A calculation that does not converge returns NaN.
References: `dev/validation/silent-failures/special.py`. The
[extreme-shape checks](../../../../../dev/research/evaluations/2026-11-09-tail-extreme-data/run-targeted.sh)
cover the half-t, standardized-t and skew-t consumers as well.

The symmetry proof's candidates are likelihood witnesses, not maximizers within `tol`, so the proved non-uniqueness stops as unresolved with both witnesses attached.

### Tail and quantile coordinates

The two-sided Student tail is a beta tail in z^2/(df+z^2). That coordinate is
formed in two words, on the natural scale where it is in range. The quantile
radius is the square root of the two-word odds from the
[beta quantile refinement](../beta/README.md#quantile-refinement),
and a probability near one half is inverted from the central mass. From
df=1e8 the central mass uses a series, and other quantiles solve for log z by
Newton steps on the direct tail.

## Finite joint free-shape profiles

At a held location equal to the exact center of sample reflection, the unique fixed-shape nuisance optimum for $\nu\ge1$ lies at that center under strict atom mass. The all-free finite certificate covers those shapes. A monotone scale tube and the uniform $B(\nu)\le\nu/2$ tail bound can exclude the additional held-location shapes below one before certifying the joint fit.

With ordinary scale held and an interior shape proposal, a joint interval cover can exclude other location and shape branches. The finite witness must beat both eligible shape tails, and contraction must enclose the root at the requested coefficient accuracy. An unclosed cover leaves the checked search flagged uncertified.

For other held-location interior nominations with a separated positive normal-face coefficient, the monotone scale score encloses the full conditional scale tube at each shape. A finite certificate needs the entire shape cover and a joint root inclusion in the two free coordinates.

## Exact rounding pilot

Hold location and $ν>0$, and set $B=ν$.
The [Lean scale search](../../../../../dev/lean/UnivariateML/Family/StudentScaleCheck.lean)
classifies the collapse exponent and proves nearest-even rounding for
positive-exponent fits on rational inputs. The [regression checks](../../../../../dev/validation/rounding/StudentScaleChecks.lean)
exercise the shared scale kernel. The [C++17 pilot](../../../../../dev/validation/rounding/native/rational64.md)
implements these comparisons with a checked integer budget. The package
fitter remains unchanged.
