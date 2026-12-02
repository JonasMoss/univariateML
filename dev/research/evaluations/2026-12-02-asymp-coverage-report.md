# TASK-635 — pointwise asymptotics coverage map

2026-12-02 · source snapshot `83227801` · branch `codex/asymp-coverage`

## Deliverables

- [Coverage CSV](../asymptotics-coverage/coverage.csv)
- [Coverage analysis and proposed job order](../asymptotics-coverage/README.md)

The map contains 1,025 point/regime rows and exactly the 523 family/held-mask
keys in the existence atlas, across all 88 current family dossiers. Of these
rows, 72 are all-held evaluations and 953 concern estimation. PGW is included
as the atlas's dpqr-only family. The generic modifier atlas is not counted as
additional base families.

| Grade | Estimation rows |
|---|---:|
| Lean | 40 |
| Lean conditional | 3 |
| Written | 9 |
| None | 901 |
| Simulation only / literature only | 0 |

The local-type totals are 394 regular, 343 support-change or non-DQM
moving-feature, 116 unknown, 46 singular, 29 finite-information face, and
25 nonsmooth-DQM. These are planning counts by stratum, not counts of
independent theorems or a statistical estimate of coverage. Many of the
regular rows have local DQM/rank evidence but no global MLE limit.

## Main conclusions

The cheapest next additions are held exponential-family slices and
additional fixed-parameter convex likelihoods. Existing all-free leaves
must not be credited automatically to constrained submodels. The
negative-binomial Poisson face is the strongest completed boundary pilot;
the Student normal face has conditional Lean results and strong written
and simulation evidence, but the actual fitter has documented erroneous
escape outcomes. Skew-normal at symmetry is a distinct rank-loss
problem from the regular two-piece skew-normal. The fractional-rate
direct-coordinate limit is written, not yet Lean.

The NIG normal cusp, IG sides and Cauchy edge remain particularly
interesting for the escape paper; the more recent NIG existence
classification also exposes skew-Cauchy and Lévy laws. Finite-sample
critical contact envelopes do not count as true density-bearing
boundary laws.

Discrete atom paths instead belong to the dominated counting-measure
closure. Their local alternative scale is a rare-event leakage
probability of order inverse sample size. Under an exact atom truth the
sample is deterministic and a unique closure law estimator can be exact;
that is not a Gaussian cone limit. At a moving continuous endpoint,
the rate belongs to the endpoint functional and depends on the
small-edge probability exponent. An extreme-value theorem is distinct
from localization and the limit of a general likelihood argmax.

## Evidence and open questions

The source of each named atlas limit is recorded in the CSV; non-law
collapse and incompatible parameter traces are excluded from the
point list. The [earlier DQM inventory](../../roadmap/2026-10-30-inference-and-dqm.md#pointwise-interior-classification-2026-11-04)
supports a local classification but is not a global consistency proof.
The README explains the grading and orders ten follow-up jobs.

Open rows name the missing rate, chart, localization, identifiability,
or transfer obligation. In particular, a finite-sample maximizing
escape atlas is not an exhaustive weak-closure theorem. The held slices
of closure paths, losing density-bearing limits, and intersections with
fitter restrictions require further probability-law geometry when not
already established. Predicted rates are explicitly not proved MLE
limits; the documentation does not extend all-free boundary limits to
held submodels on the strength of a similar-looking limit density.

## Verification

Workstation, source inspection and targeted one-slot checks only:

- Exact parity of all 523 atlas family/held/free keys: passed.
- Exact parity of the 88 dossier directory names: passed.
- Unique family/regime/point keys and required CSV fields: passed.
- Repository-relative evidence file existence: passed.
- Source declaration and namespace check for all 38 distinct cited Lean
  theorem/path pairs: passed. Model-specific hypotheses remain for the
  generalized-gamma and Student-t conditional entries.
- `git diff --check`: passed.

No C++, R, JS or Lean builds were run: this job explicitly excludes builds
and modifies research documents only. There are no changed family tests
to execute. No package installation, simbox use, board edit, commit,
or sub-agent work was performed.
