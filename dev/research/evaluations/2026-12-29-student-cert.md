# Certifying interior Student fits near the Cauchy restriction

[Issue #163](https://github.com/JonasMoss/univariateML/issues/163) follows
the [sample-only existence study](2026-12-29-student-existence.md).
A positive derivative in reciprocal shape at the fitted normal excludes
the normal limit. With strict atom mass this gives finite attainment.
Identifying a global maximizer still requires comparing all finite shapes.

## Where the comparison stopped

At `79d098b67` the [seeded replay](2026-12-29-student-existence-compare.py)
had 92 finite fits flagged uncertified. All passed local refinement.
The generating law was Cauchy on 91 rows and Student with three degrees
of freedom on one. Trace `t_certificate(x,1,certificate_budget(200),200,1e-6)`
on those rows, numbered from zero before filtering.

* On 81 rows a strict joint root enclosure and a surrounding interval of
  strictly concave profile were available. The shape interval was only
  $6\times10^{-8}$ to $3.08\times10^{-5}$ wide. Just outside it the
  profile upper bound still overlapped the feasible lower bound when the
  computed geometric midpoint rounded to an endpoint. Subdivision can
  shrink the chord error to zero and still leave the endpoint value
  enclosures overlapping.
* On 11 rows `isolate` reached stage 3. The root enclosure succeeded,
  but the larger neighborhood needed to control the conditional optima
  could not be verified.

For row 65 the old interval was $1.07220262\pm10^{-5}$. At the stalled
segment near $1.072192619$, the upper bound exceeded the feasible lower
bound by $3.16\times10^{-10}$ in total log likelihood. The feasible
point's own value enclosure was $4.47\times10^{-10}$ wide. Row 296
reached stage 3 at $\nu\simeq1.03693$. Its empirical standard deviation
was 26.57 and its fitted ordinary scale was 0.9475. The old calculation
used the former as its unit of location throughout.

## Uniform comparison near a root

Write $F$ for the total negative log likelihood in the normalized
coordinates of [the certificate](../../../univariateML-cpp/include/cppunivariate/distributions/lst/certificate.hpp).
Let $x=(m,t)$ denote location and log ordinary scale, $q=\nu/\nu_0$
the shape coordinate and $(x_*,q_*)$ the numerical center. The small
root box still has to pass the contraction test and lie strictly above
the restriction. The following calculation concerns the larger box.

Fix $D=\operatorname{diag}(\exp(t_*),1)$ and write $x=x_*+Dy$.
The first entry of $D$ can be any fixed positive number. Using the
fitted scale makes a location displacement comparable to a change in
log scale even when an outlier dominates the empirical variance.
The box encloses $\|y\|\le r$ for each $q$ in the proposed interval $Q$.
Let $H$ enclose the full Hessian on this box. Test positive definiteness
in the original chart and bound the smallest eigenvalue of
$D H_{xx}D$ below by $\lambda>0$.

At the fixed center, the mean value theorem encloses the gradient in
the new nuisance coordinates by

$$
 G = D\left[F_x(x_*,q_*)+H_{xq}(Q-q_*)\right].
$$

Evaluating the small residual at a single shape preserves cancellation.
For this score bound only the mixed derivatives need to cover the shape
interval. If the upper bound on $\|G\|$ is below $\lambda r$, the radial derivative
on the sphere is positive since

$$
 y^\top D F_x(x_*+Dy,q) \ge \lambda r^2-r\sup\|G\|>0.
$$

The conditional minimum lies inside the ball. Fixed-shape
[geodesic convexity and strict atom mass](2026-11-04-t-cert-report.md)
identify it as the unique global conditional optimum. The Schur
complement of the positive definite joint Hessian gives strictly
positive profile curvature for $F$. Thus the enclosed stationary
point maximizes the log likelihood throughout the covered interval.
The larger box may straddle the shape restriction provided its lower
shape still exceeds $k/(n-k)$ for largest atom count $k$. Only the
admissible part is removed from the remaining comparison. The exterior
chord and infinite-tail checks are unchanged.

An unsplittable segment records its bounds and stops numerically.
It supplies no evidence of equal maxima. A successful local fallback
still carries `certified=false`. All certificate claims are conditional
on the existing [binary64 margins](2026-11-06-t-port-data/arithmetic.md)
without directed rounding.

## Moving the largest observation

The [native regressions](../../../univariateML-cpp/include/cppunivariate/distributions/lst/test.cpp)
retain both rows and vary just the largest observation of row 65.

| Largest observation | Result |
| ---: | --- |
| 32.089573006445356 | Interior, $\nu\simeq1.07220262$ |
| 39.68589241164029 | Interior, $\nu\simeq1.0000015$, with the restriction in the larger box |
| 39.68608265759837 | Root too close to 1 for the small box, local fit explicitly uncertified |
| 40 | Certified Cauchy endpoint |

The two middle observations solve the three score equations with
$\nu-1$ fixed at $1.5\times10^{-6}$ and $10^{-11}$ respectively,
varying location, scale and the largest observation.

## Seeded replay

The [probe](2026-12-29-student-cert.cpp) uses public `lst_mle` with
`tol=1e-10` and `maxit=200`. Old headers are from `79d098b67`, new
headers from `c06f86f4f`. Both use the same seed 42520261127 and the
original draw order. “Deferred” means the sample-only tests in #134
gave no decision. Each cell counts samples.

| Sample-only decision | Old fitter | New fitter | Count |
| --- | --- | --- | ---: |
| Finite | Certified finite | Certified finite | 1,197 |
| Finite | Uncertified finite | Certified finite | 92 |
| Normal | Certified normal | Certified normal | 313 |
| Deferred | Certified normal | Certified normal | 181 |
| Deferred | Certified finite | Certified finite | 17 |

The 1,708 previously certified rows kept identical outcomes, coefficients
and log likelihoods. The 92 new fits had $1.00117<\hat\nu<1.57171$.
The pilot now has 1,306 certified finite fits and 494 certified normal
limits. This is coverage on the seeded draws, without a general
uniqueness claim for the family.

The [independent check](2026-12-29-student-cert.py) starts from the
sample median and median absolute deviation. It fits location and
scale by reweighting at 401 log-spaced shapes between 1 and 1,000.
From the best grid point it solves all three score equations at
50 decimal digits and checks positive definite observed information.
It also fits the Cauchy endpoint at 50 digits and evaluates the fitted
normal. All 92 roots beat both endpoints and matched or improved on
the grid within its numerical tolerance. The smallest total log
likelihood gains over Cauchy and normal were $2.0454\times10^{-5}$
and $7.2483$ respectively. The largest scaled coefficient error was
$2.2133\times10^{-15}$, using $\max(|\mu|,\sigma)$ for location and
relative errors for scale and shape. The largest absolute log
likelihood error was $2.33\times10^{-13}$. These checks test the
public coefficients independently. Global exclusion comes from the
C++ interval and tail comparisons.

Summed CPU seconds inside the public call, excluding compilation and
input/output, varied on this shared worker. The paired native run
measured 223.52 seconds before and 118.44 after. The 92 changed rows
accounted for 113.92 and 31.10 seconds respectively. A second baseline
measurement gave 158.19 seconds overall and 86.39 on the 92, with
identical outputs. These measurements describe this replay only.

## Reproduction

Run from the repository root with GCC 14.2, Boost 1.83, Python 3.12,
NumPy 2.3.5, SciPy 1.17 and mpmath 1.3. Set `CPPFLAGS` for a
nonstandard Boost include directory if necessary.

~~~sh
export OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 MKL_NUM_THREADS=1
p=dev/research/evaluations/2026-12-29-student-cert
b=build/student-163-replay
mkdir -p "$b/base"
git archive 79d098b67 univariateML-cpp/include | tar -x -C "$b/base"
python3 "$p.py" --input > "$b/input"
for version in old new; do
  inc=univariateML-cpp/include
  if [ "$version" = old ]; then inc="$b/base/$inc"; fi
  c++ -std=c++17 -O1 -I"$inc" $CPPFLAGS "$p.cpp" -o "$b/$version"
  "$b/$version" < "$b/input" > "$b/$version.out"
done
python3 "$p.py" "$b/old.out" "$b/new.out"
~~~

For the reduced-precision build add
`-DBOOST_MATH_NO_LONG_DOUBLE_MATH_FUNCTIONS -DCPPUNIV_NO_INT128`.
The reduced-precision replay matched all five output fields before
the timing column on every row. The `lst` and `std` distribution
tests passed in both builds (86 and 52 cases). The native `st` and
`qgauss` suites also passed (60 and 26 cases).
