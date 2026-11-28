# Binomial both-free profile: the cited unimodality proof has a gap

Found 2026-11-28 by the Lean job lean-misc2 (TASK-562,
[report](../research/evaluations/2026-11-28-lean-misc2-report.md#binomial-all-free)).

## What was found

The binomial fitter with size and probability both free, its dossier and the atlas uniqueness claim
all rely on unimodality of the integer size profile, citing
[DeRiggi (1983)](https://doi.org/10.1080/01621459.1983.10477949). Example 5.3.1 in Yining Wang's 1995
dissertation, the underdispersed sample $(4,4,4,1)$, has a positive score-series coefficient at order 20
followed by a negative one at order 21. That refutes the coefficient-sign step of DeRiggi's argument. Lean
checks both signs and the underdispersion exactly: `UnivariateML.MC2Binomial.score_coefficient_sign_reversal`
in `dev/lean/UnivariateML/Family/MC2Binomial.lean`. The example does not show that the profile fails to be
unimodal. It shows only that the cited proof does not establish it.

## Where unimodality is used

- `univariateML-cpp/include/cppunivariate/distributions/binom/mle.hpp` (comment before the size bracket)
  treats the single sign change of the profile increment as a certificate. Bisection then stops at the first
  size with a nonpositive increment. If the increment could change sign more than once, this search could
  return a local maximum with status `Ok`.
- `binom/README.md`: `fit.note` and `existence.reason` cite DeRiggi for unimodality.
- Atlas: `binom / all free / uniqueness` (written proof
  `2026-11-27-uniq-discrete-math-report.md#binom-held-all-free`) uses the neighbor rule, which needs
  strict middle of the integer profile.

## What is checked without unimodality

`MC2Binomial.all_free_finite_comparison` proves an exact finite scan. From a strict Poisson witness at
size $A$ it bounds every larger size, `ℓ(N) ≤ ℓ(Poisson) + nμ²/N`. That gives an explicit cutoff $C$, and
the maximizing set is exactly the argmax over the finitely many feasible sizes below $C$, co-winners
included. A fitter that scans up to that cutoff would not depend on unimodality.

## Open

1. Decide whether unimodality holds, either by a new proof or by searching for a counterexample. One
   route is an exact search over small underdispersed samples for a second sign change of the increment.
2. Until then, decide whether the fitter's `certified` claim should rest on the finite-scan bound instead of
   bisection, and whether the atlas status of the uniqueness claim should stay "written".
