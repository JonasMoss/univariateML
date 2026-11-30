# TASK-601.1 — Normal inverse Gaussian d/p/q/r

Implemented in `codex/nig-dpqr` from `238a588b`. The staged family takes
`alpha, beta, delta, mu` in that order, with \(\alpha>|\beta|\),
\(\delta>0\), and finite coefficients. The staged R and JavaScript generators
accept the dependent domain `(-alpha, alpha)` from the dossier. A joint
domain violation returns NaN in the core and goes through the ordinary
binding diagnostics. [NIG dossier](../../../univariateML-cpp/include/cppunivariate/distributions/nig/README.md)

## Bessel functions and the density

For \(K_0\) and \(K_1\), the seam switches at \(10^{-5}\) and \(32\). Below
the first switch it uses the small-argument series. In the middle it
evaluates Boost's integer-order kernels through the no-throw policy. Above
the second switch it uses the large-argument recurrence for the scaled
function. The real-positive-argument remainder bound controls the first
omitted term at these orders. The logarithmic member supplies the finite
value when the scaled \(K_1\) exceeds binary64 range. [DLMF `10.40](https://dlmf.nist.gov/10.40)

The 70-digit comparison used 2,745 arguments per order across the binary64
range, with adjacent floating-point values on both sides of the switches.
At large arguments the reference uses the high-precision large-argument
series where its omitted term is below the reference precision.

| Quantity | Native maximum ulp | Double-only maximum ulp |
| --- | ---: | ---: |
| \(e^z K_0(z)\) | 2.19 | 2.19 |
| Representable \(e^z K_1(z)\) | 2.42 | 2.61 |
| \(\log(e^z K_1(z))\) on the 81 scaled-overflow probes, measured against the rounded reference | 0 | 0 |

Put \(y=x-\mu\), \(q=\operatorname{hypot}(\delta,y)\),
\(z=\alpha q\), \(\gamma=\sqrt{(\alpha-\beta)(\alpha+\beta)}\), and
\(\zeta=\delta\gamma\). The log density is
\[
\log\delta-2\log q-\log\pi+\log(z e^zK_1(z))-E,\qquad
E=\alpha q-\gamma\delta-\beta y.
\]
The two vectors \((\delta,y)/q\) and \((\gamma,\beta)/\alpha\) have
unit length. Their angle \(\theta\) gives \(E=z(1-\cos\theta)\).
The normalized cross product gives the rationalization
\(E=z\sin^2\theta/(1+\cos\theta)\) near parallel alignment. Binary
rescaling keeps the vector norms and coefficient sum in range, and
compensated arithmetic retains the cross product near the saddle. The
hyperbolic form of \(E\) also covers nearly antiparallel directions.
The identities are exact. The worst measured scaled log-density error,
with denominator \(\max(1,|\log f|)\), was \(9.17\times10^{-14}\) across
both modes. C++ tests also check scale equivariance when floating-point
subtraction would overflow \(x-\mu\) or addition would overflow
\(\alpha+|\beta|\).
[Density and tail kernel](../../../univariateML-cpp/include/cppunivariate/distributions/nig/dpqr.hpp)

## Probability routes

The density route changes variables to \(h=\operatorname{asinh}(y/\delta)\)
and \(\phi=\operatorname{asinh}(\beta/\gamma)\). Then
\(E=2\zeta\sinh^2((h-\phi)/2)\), and the Jacobian cancels the \(1/q\)
in the density. Tail intervals split at the saddle. Each resulting
segment travels away from the saddle and uses increments of the
convex phase with an endpoint scale based on its slope and curvature.
The scaled Bessel integral implies a logarithmic derivative in
\([-1,-1/2]\) with respect to \(\log z\), which bounds its decay once
the chart moves outward. Finite panels use adaptive Gauss comparisons
after separating the phase and bounding the outer envelope. The
panel error estimate and its floating-point allowance have numerical
validation.

The IG route conditions on \(W\). In log mixing time, the normal
tail exponent combines algebraically with the IG exponent on the
positive-normal-argument interval. This leaves a Mills-ratio factor.
Centering the chart on the IG log-time density, including its
Jacobian, resolves the Cauchy regime. Splitting around the conditional
normal transition resolves the shifted-IG regime, where its width
can be much smaller than the mixing density's width.

The contour route uses Temme's real integral after translating to
the saddle and factoring the two pole denominators. It includes the
half-residue at the saddle. The large-phase branch integrates the
Taylor polynomial of the rational weight against Gaussian moments.
If the nearer pole has scaled square \(E\), the farther one has
scaled square \(E+2\zeta\). All three reciprocal scales in the weight
are at most \(1/256\) for the production cutoff \(E\ge256\).
The Taylor remainder for the product of the inverse factors is
bounded by the next coefficient times the next power on the positive
axis, since the derivatives alternate and their magnitudes decrease
there. Integrating the remainder for the degree-16 weight, including
the linear numerator, bounds the error relative to the leading
Gaussian integral by \(1.80\times10^{-25}\) in exact arithmetic.
[Temme, equations (3.5)–(3.8) and (4.1)–(4.3)](https://arxiv.org/abs/2509.05664)

Production uses positive density quadrature for \(E<256\), including
the center, the Cauchy and shifted-IG faces, and the power-law portion
of the skew-Cauchy corner. This chart covers products outside the
binary64 range and provides one positive integral across the
near-pole region. It uses Temme's bounded expansion for \(E\ge256\)
in either tail. The exact contour was faster at many ordinary
points, with larger errors in the skew-Cauchy cases and range
failures on the product stresses. The IG route was especially
accurate on the shifted-IG grid and slower there. Production
evaluates the smaller tail directly and uses `log1mexp` for its
complement.

### CDF accuracy and cost

Each cell gives maximum relative probability error, maximum
relative log error, median microseconds per call, and the number of
failed calls. Errors refer to the smaller tail. The probability
error uses rows whose reference probability is at least the
smallest normal binary64 number. Failure counts and timings cover
both tail requests. The Temme column combines its exact integral
and asymptotic branch. The table uses the workstation's double-only
comparison.


| Region | Production | Density quadrature | IG mixture | Temme |
| --- | --- | --- | --- | --- |
| interior | 2.3e-13 / 6.9e-16 / 75 / 0 | 2.3e-13 / 6.9e-16 / 84 / 0 | 1.4e-14 / 3.1e-16 / 2.2e+02 / 0 | 2.3e-13 / 8.9e-16 / 32 / 0 |
| interior reflected | 2.3e-13 / 4.8e-16 / 66 / 0 | 2.3e-13 / 4.8e-16 / 76 / 0 | 1.1e-13 / 3.7e-16 / 2e+02 / 0 | 4.5e-13 / 8.9e-16 / 32 / 0 |
| near saddle | 2.2e-16 / 2.4e-16 / 1.4e+02 / 0 | 2.2e-16 / 2.4e-16 / 1.4e+02 / 0 | 2.2e-16 / 2.4e-16 / 1.5e+02 / 0 | 3.3e-16 / 3.7e-16 / 43 / 0 |
| normal | 2e-13 / 2.6e-15 / 74 / 0 | 2e-13 / 2.6e-15 / 92 / 0 | 5.6e-11 / 3.2e-11 / 3.9e+02 / 0 | 2e-13 / 2.6e-15 / 32 / 0 |
| Cauchy | 8.5e-14 / 5.8e-16 / 1.2e+02 / 0 | 8.5e-14 / 5.8e-16 / 1.2e+02 / 0 | 4.3e-14 / 4.3e-15 / 2e+02 / 0 | 8.5e-14 / 5.8e-16 / 33 / 0 |
| shifted IG | 8.9e-15 / 4.8e-15 / 81 / 0 | 8.9e-15 / 4.8e-15 / 81 / 0 | 2.2e-16 / 4.9e-16 / 4e+02 / 0 | 4.9e-15 / 3.9e-15 / 33 / 0 |
| skew-Cauchy | 2.8e-13 / 2.2e-15 / 77 / 0 | 2.8e-13 / 2.2e-15 / 88 / 0 | 2.8e-13 / 2.1e-15 / 3.3e+02 / 0 | 1.1e-12 / 1.1e-13 / 32 / 0 |
| skew-Cauchy reflected | 2.8e-13 / 2.2e-15 / 74 / 0 | 2.8e-13 / 2.2e-15 / 82 / 0 | 2.8e-13 / 2.1e-15 / 2.3e+02 / 0 | 1.1e-12 / 1.1e-13 / 31 / 0 |
| tiny scale | 2.3e-13 / 4.8e-16 / 64 / 0 | 2.3e-13 / 4.8e-16 / 72 / 0 | 1.1e-13 / 3.1e-16 / 1.5e+02 / 0 | 4.5e-13 / 7.8e-16 / 31 / 0 |
| huge scale | 2.8e-13 / 8.1e-16 / 63 / 0 | 2.8e-13 / 8.1e-16 / 72 / 0 | 1.1e-13 / 3.2e-16 / 1.5e+02 / 0 | 4.5e-13 / 8.1e-16 / 31 / 0 |
| overflowed shape | 5.8e-13 / 8.8e-14 / 1.5 / 0 | 5.8e-13 / 8.8e-14 / 84 / 0 | — / — / — / 10 | — / — / — / 10 |
| underflowed shape | 2.8e-14 / 1.9e-16 / 1.8e+02 / 0 | 2.8e-14 / 1.9e-16 / 1.8e+02 / 0 | — / — / — / 10 | — / — / — / 10 |

Production returned all 164 finite-observation tail requests on the original comparison grid in
each precision mode. Its maxima were \(5.83\times10^{-13}\)
for relative small-tail probability error, \(8.82\times10^{-14}\)
for relative small-tail log error, and \(5.83\times10^{-13}\) for
relative large-tail log error. The two JSON files retain complement
errors, pairwise agreement, asymptotic-only timings and inverse
comparisons by region. The contour and IG comparison variants use
ordinary dimensionless products and explicitly expose their range
failures on the overflowed and underflowed shape rows.
[Native comparison](2026-11-30-nig-dpqr-data/comparison-native.json),
[double-only comparison](2026-11-30-nig-dpqr-data/comparison-double.json),
[C++ variants](2026-11-30-nig-dpqr-data/routes.hpp)

## Quantiles and draws

The inverse uses the smaller log tail and brackets the crossing.
Normal, exponential, Cauchy or skew-Cauchy estimates give the
initial step. A safeguarded Newton proposal stays inside the bracket
and bisection takes over when needed. The density is strictly
positive, so a crossing is unique. The forward test requires separated probability comparisons at the ends
of a bracket with relative half-width at most \(9\times10^{-11}\).
The numerical allowance in log probability is
\[
8\times10^{-13}+5\times10^{-13}\max(0,|\log p_*|-32)
\]
for the smaller tail \(p_*\). The relative bracket is conditional
on that allowance. A finite-range overflow result also requires a
separated comparison at the last finite number. A symmetric
near-median branch uses the density at the median and the
quadratic order of its local variation. C++ cases cover finite
roots near the largest double and quantiles beyond finite range.

All 62 finite oracle inverses on the original grid succeeded in both modes. The worst
relative error was \(1.96\times10^{-12}\) on the shifted-IG face.
The tests also cover eight probability endpoints, log inputs
down to \(-10^4\) in the oracle table and round trips across the
four face regimes and extreme scales. The comparison harness
inverts the three probability routes by separate bisection as a
check on the production solve.

When the relative observation bracket is unresolved, the inverse checks
its midpoint and endpoints for backward accuracy. It transfers the
log-tail error interval to the requested tail before testing the input
scale. For natural inputs it uses the exact log-ratio bounds
\(\log(1\pm10^{-12})\). The tighter quadrature is used when
\(|\log(\alpha\delta)|\le16\), \(|h|\le16\), and
\(\log p_*\ge-8\). It uses a practical absolute log-tail allowance of
\(8\times10^{-14}\), checked against the central oracle rows. The comparison
also accounts for the difference from ordinary CDF evaluation.

The upper log input \(-0.460132761607853\) at
\((\alpha,\beta,\delta,\mu)=(2,1/2,1,0)\) now produces a finite quantile
near \(0.002\). The follow-up adds high-precision reference rows at six
near-zero observations, including a shifted reflection with \(\mu=1\).
A dense sweep covers 199 probabilities, both tails and both scales for
three asymmetric laws, with additional round trips down to observation
magnitudes of \(10^{-9}\). The tests require finite answers and enforce
the forward or backward contract. Interior NaN remains possible when
neither test closes, for example when the representable abscissae
straddle a steep crossing outside the available probability allowance.

The sampler draws \(W\) from the package's IG sampler in its usual
parameter range and uses algebraically rescaled versions of the
same reciprocal roots near the limiting mixing laws. For large
\(\zeta\) the normalized root logs are
\(\pm2\,\operatorname{asinh}(|Z_0|/(2\sqrt{\zeta}))\), which retain
the drift fluctuation about the mean. Conditional on \(W\), a
fresh normal gives \(X=\mu+\beta W+\sqrt W Z\). The mixture proves
\(E[X]=\mu+\beta\delta/\gamma\) and
\(\operatorname{Var}(X)=\delta\alpha^2/\gamma^3\).
The seeded 2,048-draw C++ check of moments and the probability
integral transform passed in both modes. An independent R RNG run
of the same size gave mean \(0.02144\) against \(0.00820\),
second moment about the true mean \(0.55479\) against \(0.55082\),
and KS distance \(0.01669\) against a threshold of \(0.03867\).

## Face paths and independent evidence

Write \(U=W/\delta^2\) and \(V=\zeta U\). The Laplace transform of
\(U\) is \(\exp(\zeta-\sqrt{\zeta^2+2s})\). As \(\zeta\to0\),
\(U\) converges to the positive Lévy variable with transform
\(\exp(-\sqrt{2s})\). When \(\alpha\delta\to0\) with fixed
\(\delta,\mu\), also \(\beta\delta\to0\), and the normal component
mixed by that Lévy variable gives Cauchy scale \(\delta\). At either
corner with fixed positive \(\alpha\delta\), the limiting Lévy
mixture retains the drift. The large-\(z\) Bessel term gives
density \(\delta\sqrt{\alpha/(2\pi)}\,|y|^{-3/2}\) asymptotically
on the untempered side.

The variable \(V\) is IG with mean one and shape \(\zeta\). At
fixed positive \(\zeta\) and \(|\beta|/\alpha\to1\), dividing
\(X-\mu\) by \(\beta\delta/\gamma\) gives \(V\) in the limit.
The normal coefficient in this representation tends to zero.
As \(\zeta\to\infty\), the IG transform gives
\(\sqrt{\zeta}(V-1)\Rightarrow N(0,1)\) and \(V\to1\). After
centering and scaling \(X\), the IG and independent normal
components have weights tending along subsequences to
\(\beta/\alpha\) and \(\gamma/\alpha\), whose squares sum to one.
This proves the standardized normal limit.

The original 60-digit mpmath grid supplies 82 finite observations
and 24 support endpoint rows across 12 parameter settings. The
follow-up adds six observations near zero and 24 inverse rows. It uses
the IG integral for probabilities and mpmath Bessel values for
densities, with a bounded large-argument expansion when needed.
The independent 65-digit contour audit compared 36 smaller
log tails and reached a discrepancy of \(4.62\times10^{-39}\)
or less. The grid includes both skew directions, a nearly
coalescent pole, shape products near \(10^{600}\) and \(10^{-600}\),
and observation scales near \(10^{280}\) and \(10^{-280}\).
[Truth generator](../../../univariateML-cpp/include/cppunivariate/distributions/nig/truth.py),
[truth table](../../../univariateML-cpp/include/cppunivariate/distributions/nig/truth.json),
[contour audit](2026-11-30-nig-dpqr-data/oracle-audit.json)

To replay the evidence from the repository root, use the
single-slot lock and the project's validation modules.

```sh
export TMPDIR="$PWD/build/tmp"
mkdir -p "$TMPDIR"
export JUST_TEMPDIR="$TMPDIR" XDG_RUNTIME_DIR="$TMPDIR"
export PYTHONPATH="$PWD/dev/validation"
nig_data=dev/research/evaluations/2026-11-30-nig-dpqr-data
nig_family=univariateML-cpp/include/cppunivariate/distributions/nig
/tmp/umvl-cpu/run python3 "$nig_family/truth.py"
/tmp/umvl-cpu/run python3 "$nig_data/oracle_audit.py"
/tmp/umvl-cpu/run python3 "$nig_data/compare.py"
```

## External implementations (added by Claude at merge)

Independent oracle comparison, not a test: scipy 1.18.0 `norminvgauss` and
fBasics 4052.98 `dnig`/`pnig` against this truth table, on the 72 rows whose
truth log values exceed \(-600\). On the ordinary sets both match the log
density to about \(10^{-16}\), which independently confirms the density formula
and the coefficient mapping. Their CDFs use default-tolerance quadrature: about
\(10^{-8}\) relative on ordinary rows, below this contract. fBasics forms the
upper tail as \(1-p\) (43% error at \(x=30\), total loss at \(x=130\) for
the first set). Both return NaN, infinity or order-one errors at the corner,
extreme-scale and near-face sets; scipy's quantile solver raises on one set.
Within 1e-8 on both log density and log smaller tail: scipy 37 of 72, fBasics 17
of 72. Neither is usable as a reference at contract precision.
[Scripts and outputs](2026-11-30-nig-dpqr-data/external/)

## Final validation

| Check | Machine | Result |
| --- | --- | --- |
| `just cpp-test` | Workstation, GCC 15.2 | 137 passed |
| `just cpp-test-no-long-double` | Workstation, GCC 15.2 | 182 passed |
| `just test-full` | Workstation, R 4.6.1 | 36 truth checks passed. R reported 68,353 passes, one skip, zero failures and zero warnings. |
| `just js-build` | Workstation | Passed |
| `just js-test` | Workstation | 603 passed |
| `just site-check` | Workstation | Passed, including the browser checks and 86 generated C++ snippets. |

Simbox returned 75 on the native C++ and full R invocations, so
both ran on the workstation. The shared-header selection from
`just test-changed --no-long-double --dry-run` was covered by the
full recipes above. The initial local R invocation exited during
compilation. The complete retry passed. Two double-only runs were
found writing to the same log. The earlier duplicate process
group was terminated, and the retained run completed all 182
cases with exit zero. The first site run hit the 30-second
inference screenshot timeout. The successful retry used a
temporary 180-second browser timeout, the same assertions, and
scratch paths for the new browser captures.


### Near-zero quantile follow-up

The workstation checks passed on the revised source. The isolated
NIG doctest build used the repository test harness in both precision
modes and passed 11 cases and 8,797 assertions per mode. The
targeted R run passed 128 expectations, with three empty-filter
skips. All three targeted JavaScript tests passed. The dossier
also passed the site check with the 180-second browser timeout.
