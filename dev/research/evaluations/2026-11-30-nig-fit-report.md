# NIG fitter (TASK-601.3)

Implemented in `codex/nig-fit` on base `ab9531f3`. The C++ fitter and the R
and JS entry points accept all four holds in any combination. The held
coefficients retain their supplied values.

## Fitter and outcome

The fitter counts ties in the original observations before rescaling.
An eligible extreme atom requires mass greater than one third when scale
and both tail coefficients are free. The other scale-collapse cases use
strict half mass. With held location, only an atom there is eligible.
Equality enters the boundary comparison. The all-free search uses a
moment chart near the normal and inverse Gaussian seams. The finite
search profiles the strictly concave tilt, uses multiple starts, and
checks the final coefficients with observed curvature and contracting
Newton corrections. The accuracy check accounts for the sensitivity of
the public coefficients to the local coordinates.

Each reachable inverse Gaussian orientation uses the closed-form mean
distance and shape profile. The threshold search brackets sign changes
and uses monotone cell and endpoint bounds to compare the side suprema
against a finite witness. The comparison allowance is `1e-8` per
observation in normalized likelihood units. A numerical side selection
also requires a negative inward score below `-1e-5` in the moment noise
coordinate. At held threshold the score differentiates with the
threshold fixed. Unboundedness and the equal-positive-distance
held-location normal escape have proofs. Other selected limits carry
`certified = FALSE`. Finite estimates carry `certified = FALSE` and
`unique = NA`. [Likelihood analysis](2026-11-30-nig-math-report.md)

The shared `StopModel` identifiers `TranslatedInvGauss` and
`ReflectedInvGauss` carry threshold, mean distance and shape in that
order. The threshold is finite and the mean distance and shape are positive
and finite. The R and JS payloads use distinct model IDs and the
coefficient names `threshold`, `mean_distance` and `shape`.
Both bindings check the selected limit and candidate model IDs and
recompute the likelihood from signed threshold distances in the
original data units.

For the rational nine-point sample, the fitted finite likelihood is about
`-17.0547`. The computed upper bound across the competitive faces is
`-17.07337`, including the allowance. This establishes finite attainment
conditional on the computed comparisons. The location of the global
maximum still requires a finite-region cover.

## Golden and held-subset census

The frozen sample has 500 observations from seed 12663. The independent
50-digit Newton reference has log likelihood `-547.238437655258099`,
score norm `1.95e-58` and negative-definite observed curvature.
`just quality nig` passed the density, score and curvature, and
multistart checks. The numerical multistart likelihood gap was
`3.41e-13`. [Golden and reference](../../../univariateML-cpp/include/cppunivariate/distributions/nig/golden.json)

Holds in the census use the sampler coefficients `(2, .5, 1, 0)` in
public order. All 16 masks returned finite fits in native and double-only
precision. Times are native workstation wall times for one fit in the
single-slot replay. Estimates and timings for both builds are in the
recorded data. [Native replay](2026-11-30-nig-fit-data/results.json) ·
[Double-only census and stress cases](2026-11-30-nig-fit-data/results-double.json)

| Held coefficients | Status | Log likelihood | Wall ms |
|---|---|---:|---:|
| None | `Ok` | -547.238438 | 380.46 |
| alpha | `Ok` | -547.640242 | 153.20 |
| beta | `Ok` | -547.709759 | 271.28 |
| alpha, beta | `Ok` | -547.744941 | 169.90 |
| delta | `Ok` | -547.595661 | 175.36 |
| alpha, delta | `Ok` | -547.646260 | 104.94 |
| beta, delta | `Ok` | -547.796477 | 345.17 |
| alpha, beta, delta | `Ok` | -547.824748 | 108.62 |
| mu | `Ok` | -547.892710 | 59.52 |
| alpha, mu | `Ok` | -547.905614 | 31.81 |
| beta, mu | `Ok` | -548.006616 | 67.83 |
| alpha, beta, mu | `Ok` | -548.053785 | 31.99 |
| delta, mu | `Ok` | -547.947777 | 38.93 |
| alpha, delta, mu | `Ok` | -547.984994 | 0.13 |
| beta, delta, mu | `Ok` | -548.065582 | 39.90 |
| alpha, beta, delta, mu | `Ok` | -548.065620 | 0.11 |

## Face stress and seeded comparison

The replay used the same 160 length-1000 normal samples as TASK-601.2
from NumPy seed 6012, advancing past the four smaller sample sizes.
The 85 inverse Gaussian selections and 75 checked finite fits agree
case by case with the mathematics report. These are numerical
classifications of the selected likelihood outcomes. [Replay program](2026-11-30-nig-fit-data/replay.py) ·
[Comparison data](2026-11-30-nig-fit-data/results.json)

The stress set covers constants, exact mass equality and both strict sides
of each atom criterion, both IG orientations, and the proved held-location
normal cases with free and held tilt. Both builds agreed on every stress
status. The rational sample fit at scales `2^-500` and `2^500` gives the
same transported coefficients and likelihood after the scale Jacobian.

## Verification

Simbox returned exit 75 for the native C++ and full R runs. All reported checks ran on the
workstation. The C++ builds used GCC 15.2.

| Check | Result |
|---|---|
| `just gen`, `just goldens`, `just golden-reference --write nig`, `just quality nig` | Passed |
| `just cpp-test` and targeted native retest | 136 other shards passed. The NIG shard passed after correcting an unsigned multiplication in the new scale test. |
| `just cpp-test-no-long-double` | 183/183 passed |
| `just dpqr-truth nig` | Passed at 60 digits. The fitted golden point is the second sampler selection. |
| `just test-full` | All 36 truth checks passed. The R tier had 68,656 passes, zero failures or warnings, and one skip for absent Zipf reference values. It includes the generated d/p/q/r checks and the NIG binding tests. |
| `just js-build` and `just js-test` | Passed, 608/608 JS tests. After the truth refresh, the NIG-filtered JS run passed 240/240. |
| C++ truth consumer retests | Both NIG shards passed in each precision mode after the truth refresh. |
| `just site-check` | Passed, including 87 generated C++ snippets and browser checks |
| `just relations` | 158 edges, zero failures |
| `just strict` | Passed on 29 NIG snapshot cases per mode and the existing archive seam checks. The cache-only refinement had zero entries for these snapshots. |

The strict harness needed the signed parameter reference `-alpha` in
the equivariance check and the oriented IG coordinate map for density
checks. The quality harness now maps symbolic Bessel K to SciPy for its
scalar score and Hessian evaluation. The strict dossier gives the exact
atom outcomes on `ties`, `tie3` and `near-constant`.

The shared truth recipe dispatches to the NIG curated generator at its
original 60-digit precision. The table diff adds one parameter point,
one normalization record, five density and tail rows, and two quantile
rows. The second sampler index moved from 0 to 12 and the fingerprint
was refreshed. Removing those appended rows and restoring the old index
and fingerprint reproduced the original file byte for byte. All 12
existing parameter and normalization records, 112 density and tail
rows, and 94 quantile rows were preserved. [Regenerated truth table](../../../univariateML-cpp/include/cppunivariate/distributions/nig/truth.json)

## Open

- **Global finite region and boundary collars.** An upper cover in the
  finite parameter region and quantitative cutoffs across its seams
  would certify the global comparison. The inward score establishes
  local separation at a regular IG face. The all-free normal and IG
  examples use numerical selections.
- **Critical contacts.** The one-third equality stress sample and the
  equally spaced three-point sample ended in numerical failure after
  multistart and the contact comparison. Closing those cases requires
  either an accurate finite maximizer above the contact and side
  competitors or a signed contact collar and an upper cover away from
  it. The magnitude snapshots also record numerical failures on
  subnormal, huge-offset, largest-magnitude and widely spaced data.
  These paths lack a checked representable finite or limit result.
