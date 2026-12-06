# Vendored analytic lemmas

The only vendored Lean file is `BinetReal.lean` (370 lines, including its
original license header). It was extracted from the following two source
files in Azurite by Mikhail
Hogrefe, at commit `c14fba0e7824c1e9547f701d84a09a82236e1c4e`,
Apache License 2.0 (the upstream license text is in `LICENSE-Azurite`).

| Upstream path | Upstream lines | Extracted declarations and changes |
|---|---:|---|
| `Azurite/Texts/DLMF/Chapter5/Section6.lean` | 578 | Log-gamma recurrence and its natural shift, Stirling remainder and recurrence, real Stirling limit via Mathlib's Bohr–Mollerup and Stirling sequences. Other bounds, digamma, complex inequalities and Kershaw/Gautschi results omitted. |
| `Azurite/Texts/DLMF/Chapter5/Section9Binet.lean` | 355 | Positive-real kernel, integral identity and bounds, real Laplace integral, integrability, recurrence via Fubini, convergence, periodic-difference identification and DLMF 5.9.10_2 real form. Replaced the complex Laplace/analyticity-based bound on the real integral by a direct real norm-integral bound. Omitted complex formula and all complex Laplace machinery. Qualified two ambiguous `Set.uIcc_of_le` uses and used narrow Mathlib imports only. |

The existing namespace `Azurite.DLMF` is retained to make source
comparison easy. Both upstream headers are identical; the file carries that
header and both paths/commit. The upstream sources were read, not edited.

No declarations from TauCeti are needed: the univariateML module
`../Special/Binet.lean` proves the analytic removable kernel, derivative
bounds, dominated differentiations, the two consumer seams and cubic
remainder estimates using Mathlib directly. No external repo or package
dependency is added to Lake.

## 2026-12-02 addition: Kolmogorov–Chentsov chaining

`KolmogorovChentsov.lean` is extracted from Rémy Degenne's
`brownian-motion` repository, commit
`8fd8dc52830cdd07cf9cc8eadd533e284425fa6f` (Lean v4.36.0-rc2).
The Apache-2.0 license is copied verbatim in `LICENSE-BrownianMotion`.
Source paths and commit are recorded at each extracted block; original
copyright/license headers are retained wherever provided upstream. The
single module replaces BrownianMotion imports by narrow Mathlib imports,
omits unrelated declarations, and reuses Mathlib's `HasCoveringExponent`,
`IsKolmogorovProcess` and `IsAEKolmogorovProcess`. Upstream source files
were read, not edited; no external Lake dependency is added.

| Upstream path (under `BrownianMotion/`) | Upstream lines | Extracted declarations and changes |
|---|---:|---|
| `Auxiliary/ENNReal.lean` | 55 | Lines 11–13, 49–55: geometric sum, division power and `gcongr` alias. |
| `Auxiliary/FiniteInf.lean` | 61 | Lines 12–61: finite infimum/supremum attainment lemmas. |
| `Auxiliary/MeanInequalities.lean` | 54 | Lines 24–38, 46–54: finite-sum Minkowski and subunit-power bound. |
| `Auxiliary/Metric.lean` | 51 | Lines 23–51: closed-ball separation and Minkowski addition. |
| `Auxiliary/MeasureTheory.lean` | 343 | Lines 219–254: Haar closed-ball center, volume and ratio only. |
| `Continuity/CoveringNumber.lean` | 320 | Lines 32–36, 162–205, 228–244, 269–289: bounded finite covers, packing/Haar upper bound, closed-ball covering number. Omit lower bounds and interval-specific results. |
| `Continuity/HasBoundedInternalCoveringNumber.lean` | 123 | Lines 21–44: `Metric.HasCoveringExponent.ediam_le` only. |
| `Continuity/Chaining.lean` | 316 | Nearest-point selection and cover distance (lines 20–84), chain construction and increment comparison (lines 117–316). Omit three unused nearest-point comparison lemmas. |
| `Continuity/IsKolmogorovProcess.lean` | 1042 | Lines 23–47, 72–1042: finite-set moment bounds, pair reduction and chains. Omit redundant pair-measurability helpers. |
| `Continuity/KolmogorovChentsovInequality.lean` | 399 | Lines 24–41, 70–399: ratio reduction, `constL`, its finiteness, `finite_kolmogorov_chentsov`, `countable_kolmogorov_chentsov`, a.e. finiteness. Omit two unused measure-of-sum inequalities. |

The covering-volume extraction uses the current Mathlib spelling
`eDist_eq_eNorm_sub`. The new applications and statistical arguments are
in `../Chaining/`, not vendored. Both the general upstream finite/countable
inequality and the new compact Euclidean corollary are checked on pinned
Lean v4.36.0.
