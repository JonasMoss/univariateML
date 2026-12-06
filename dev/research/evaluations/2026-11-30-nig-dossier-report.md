# NIG dossier limits and detector wording

TASK-601.9 · Worktree `codex/nig-dossier` · Base `b35be9ea`

## Detector and boundary paths

The dossier states the exact strict mass rules on nonconstant data. With
scale free, the threshold is one third at an extreme when both tilt and
shape are free, and one half at every other eligible atom. Held location
restricts eligibility to the atom there. Held scale skips the nonconstant
collapse test. On nonempty constant data, the C++ predicate is
`(free_d && matched) || (free_a && (free_b || matched))`, with location
matched when free or equal to the common observation. The dossier cites
the separate constant-data proof. The strict mass and equidistant
normal branches agree with their stated proofs on inspection. [Dossier](../../../univariateML-cpp/include/cppunivariate/distributions/nig/README.md) · [Mass and constant checks](../../../univariateML-cpp/include/cppunivariate/distributions/nig/mle.hpp#L493) · [Written constant-data proof](2026-11-30-nig-math-report.md#holds-and-uniqueness)

Cauchy, skew-Cauchy and translated or reflected Lévy are declared as
`relations.closure_point` records following the inverse Gaussian dossier.
Their paths reach boundary laws, and the listed strict improvements
exclude every such value from winning. The existence statement gives the
one-third and one-half envelopes as finite likelihood comparisons. The
schema reserves detector-free descriptive `limits` for distribution-only
dossiers. In a fitting dossier, generated R help treats a `limits` record
as a potential stop. The closure records and existence statement therefore
carry the losing paths and critical envelopes, with proof anchors in the
dossier prose. The Lean and written evidence distinguish joint likelihood
improvements from density convergence. [Schema](../../../univariateML-cpp/include/cppunivariate/distributions/README_SCHEMA.md) · [Escape proof](2026-11-30-nig-math-data/escape-proof.md) · [Lean face improvements](2026-11-30-lean-nig-report.md#6-regular-faces-inward-improvements-and-attainment) · [Lean contact envelopes](2026-11-30-lean-nig2-report.md#2-concentrating-traces-and-contact-envelopes)

The uniqueness statement now records that even a distinct all-free sample
can have multiple global maximizers. With fixed held values, an attained
MLE is unique almost everywhere on each count stratum with more than twice
as many distinct levels as free coefficients. The dossier grade remains
`unknown` for unconditional uniqueness. [Uniqueness proof](2026-11-30-nig-uniq-report.md)

## Held regimes and proof status

The general normal detector has a numerical grade. Its path is proved.
The proved positive equal-distance detector now has records at
`fixed: [mu]` and `fixed: [beta, mu]`. The latter includes mismatched
constant data and uses the constrained mean $\mu+\beta v$ at variance $v$.
With free tilt, the constant branch stops as unbounded first. The constrained
normal record omits the package-model link because unrestricted `mlnorm`
would fit a different problem. [Fitter normal routing](../../../univariateML-cpp/include/cppunivariate/distributions/nig/mle.hpp#L585) · [Written held-location result](2026-11-30-nig-math-report.md#holds-and-uniqueness)

The atlas grew from 521 to 523 regimes. Both held masks originate in the
`fixed` declarations, and `holds: []` still expresses the absence of
structural exceptions. The comparison of all 2,456 saved claims found one
indexed grade change of this kind. The all-free normal detector cell
previously carried written evidence for a claim about held location. The
two correctly scoped detector cells now carry that written proof, and the
all-free numerical comparison has no global proof. The all-free criterion,
failure and uniqueness grades and the positive-rate IG claim were
preserved. No proof-status exception was added.

The proposed review rows cover criterion, failure and uniqueness for both
new regimes. The production proof table has no new rows. Other held masks
without an applicable limit can be seeded by named origins on reviewed
proof rows. [Proposed rows](2026-11-30-nig-dossier-data/proofs.csv) · [Regime reader](../../tools/existence_atlas.py#L233)

## Open

The general normal and oriented IG decisions remain numerical. A signed
inward collar where needed, a uniform finite-region upper cover and
separation from competing boundary values are needed to certify individual
winners. Exact critical equality supplies a comparison value. Nonattainment
when a critical envelope wins still needs a certified global comparison and
a contact collar. These are fitter certification gaps already present in the
analysis. The dossier job changed no fitting code or fixtures. [Certificate
gaps](2026-11-30-nig-math-report.md#fitter-structure-and-certification)

## Checks

All final runs used the workstation.

- Two `python3 dev/tools/existence_atlas.py --overview` runs produced
  identical SHA-256 hashes for both atlases and both overviews.
  `python3 dev/tools/existence_atlas.py --check` passed. The evidence
  anchors for all six proposed rows also resolved.
- `just gen` passed and refreshed the derived NIG capability counts.
  `just site-check` passed, including the catalogue check, browser checks
  and all 87 generated C++ snippets. An initial site catalogue check read
  the dossier during an edit. The full rerun used the final dossier.
- `/tmp/umvl-cpu/run4 just test-changed --no-long-double` selected NIG.
  The native and double-only C++ runs each passed one CTest target with GCC
  15.2. The recipe used its R/BH fallback for Boost headers. R reported
  251 passes, eight empty-test skips, zero warnings and zero failures.
  The recipe's JS build passed, and the JS tests passed 240 of 240.
- `python3 dev/tools/check_links.py` reported the same diagnostics as
  HEAD, with 45 inherited findings, the beta-prime `P+Q` false positive
  and 18 findings in the trunc-est4 data directory. The checker returned
  exit 1 on both inputs. This change introduced zero link diagnostics.
- `git diff --check` passed.
