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
