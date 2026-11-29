# Binomial certificates through tbinom and ZIB

TASK-590 · Worktree `codex/binom-delegates` · Base `1f00078fc4675acdab9d27dd496530c094260a0c`

## Caller audit

| Caller | Previous behavior | Current behavior |
|---|---|---|
| [Full-window `tbinom_design_proposal`](../../../univariateML-cpp/include/cppunivariate/distributions/binom/tbinom_mle.hpp) | Copied size, probability, likelihood, iterations and mapped status. Certification defaulted to true and singleton provenance and co-winners were lost. | Copies certification, uniqueness, singleton provenance and the maximizing set. The set uses `(prob, size)` with the window bounds fixed on the result. The public modifier exposes the corresponding `(size, prob)` set. The full-window result bypasses the general truncated-profile refinement, preserving an uncertified base candidate as an estimate. |
| [Exact reduction in `zib_mle_search`](../../../univariateML-cpp/include/cppunivariate/distributions/binom/zib_mle.hpp) | Copied size and probability, chose inflation, and reevaluated the likelihood. Certification defaulted to true and the outer fitter replaced singleton provenance. | Copies certification, uniqueness and singleton provenance. Appends fixed inflation to each maximizing point and enclosure, or to both boxes for the all-zero law. The shared binding publishes the set. An uncertified base estimate returns directly with the existing stable likelihood evaluation. |
| [Free-inflation ZIP comparison in `zib_mle_search`](../../../univariateML-cpp/include/cppunivariate/distributions/binom/zib_mle.hpp) | Used a finite binomial estimate at `pi = 0` as the incumbent with default certification. Used the proved binomial escape to select a boundary cutoff when applicable. | Marks a finite binomial incumbent uncertified for the full ZIB family and makes it available for the existing fallback. The ZIB search still checks other sizes and inflation values. A base singleton or co-winner set proves a claim on the binomial face only. The proved-escape cutoff path is preserved. |
| [Ordinary binomial binding](../../../bindings/common/distributions/binom/fit.hpp) | Used the base outcome and attached the base maximizing set. | Already forwards both. |

The remaining references are tests, diagnostics, or research probes. The
[diagnostic audit](../../validation/diagnostics-audit.cpp) observes the result
and the [inference pilot](../../validation/inference-numeric-mc-pilot.cpp)
uses the fixed-size fit for its numerical experiment. The
[late-metadata probe](2026-11-14-core5b-d-data/late-metadata.cpp),
[tolerance probe](2026-11-20-ctrl-js-data/fit-tolerance.py), and
[scan replay](2026-11-29-binom-scan-data/replay.cpp) inspect the base fitter
directly. No other family calls `binom_mle` to produce a fit.

## What transfers

On a full window the truncation normalizer is one. For ZIB with `pi = 0`,
the likelihood is the ordinary binomial likelihood. On a sample without
zeros and with fixed `pi < 1`, the log likelihood adds the constant
`n * log1p(-pi)`. If inflation is free on such a sample, this term is strictly
decreasing and its maximum is at zero. These exact likelihood identities
preserve the base maximizing set, including its cardinality. The transferred
numerical certification has the same floating-point comparison margin as the
[base scan](2026-11-29-binom-scan-report.md#finite-branch-and-bound-scan).

## Regression coverage

- The existing starved sample with one zero and twenty copies of 20 returns
  size 136 at `iterlim = 11` in both exact delegates. Both outcomes are
  successful, uncertified, and have unknown cardinality.
- One zero and 177 copies of 100 returns size 103 with a proved singleton
  through full-window tbinom and ZIB with inflation held at zero. Free ZIB
  has a different likelihood on this sample. Size 100, probability one,
  and inflation `1/178` reproduce the empirical distribution exactly.
- The no-zero ZIB test checks the singleton proof and the likelihood shift
  with free and held nonzero inflation. The existing large-count likelihood
  regression now checks certification against the actual base fit. Its
  successful status, size 1000023, zero inflation, and 80-digit likelihood
  reference checks are retained.
- A synthetic two-point set checks coordinate ordering, fixed inflation and
  preservation of an enclosed point. An all-zero ZIB fit with inflation
  held at zero checks the transferred two-box set and excludes positive
  inflation. [C++ regressions](../../../univariateML-cpp/include/cppunivariate/distributions/binom/test.cpp)

## Verification

All final runs used the workstation and the local slot wrappers.

| Check | Result |
|---|---|
| `just test-changed --no-long-double` | Passed. Native C++ 136/136, double-only C++ 181/181, R dev 38,424 passes with 157 skips and zero failures or warnings, JavaScript build and tests 601/601. The shared proof inventory made the runner select all families. |
| `just quality binom` | Passed the symbolic likelihood, score and Hessian, and numerical multistart checks. |
| [Modifier quality replay](2026-11-29-binom-delegates-data/modifier-quality.py) | Passed for tbinom and ZIB. The stock CLI expects standalone family dossiers. The replay supplies their retired fixture metadata to the same harness and uses the stored goldens. The numerical multistart checks hold integer size at the golden value. |
| `python3 dev/validation/strict-uniqueness.py` | Passed, covering 227 proof sites. |

The initial native run exposed the stale large-count ZIB certification
assertion. The final native run includes its replacement. The golden files
and the tested coefficient and likelihood references are unchanged.

## Open entries

- An exact positive-mean, all-free binomial co-winner sample is still open
  in the base scan. The point transformation is tested directly with a
  synthetic set. An exact sample would support an end-to-end co-winner
  regression in both exact delegates.
- The retired private R tbinom kernel returns four coordinates, including the
  infinite upper design bound. The [version 1 point format](../../design/maximizer-sets.md)
  requires finite coefficients, so the private kernel retains its existing
  comparison representation for infinite designs. Publishing a typed
  four-coordinate set there requires either a wire representation for a
  fixed infinite design coordinate or a contract for carrying fixed design
  separately. The C++ result and public binomial modifier can carry the set
  in the fitted coordinates.
