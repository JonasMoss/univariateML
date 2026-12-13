# Held NIG and Feller–Pareto existence criteria

The [base atlas](../existence-atlas/overview.md) now has 522 of 523
existence criteria in Lean. The remaining written row is Feller–Pareto with
only the threshold held. These results use no transcendence conjecture.
They do not change fitting code or certify an algorithm for comparing
arbitrary samples.

## Normal inverse Gaussian

[Held criteria](../../lean/UnivariateML/Family/NIGHeldCriterion.lean)
proves both equivalences in the [NIG report](2026-11-30-nig-math-report.md#holds-and-uniqueness).
The scale and shape vary in the open cone. The location is $z$, with the
tilt either fixed at $b$ or free. Write $m$ for the number of observations
equal to $z$. Both results require a nonempty sample and exclude constants.

| Theorem | Mass requirements | Heights compared with a finite feasible likelihood |
| --- | --- | --- |
| `beta_mu_criterion` | $2m\le n$ | Normal of precision $\kappa>0$ and center $z+b/\kappa$, plus the half-mass envelope at equality with tilt $b$ |
| `mu_criterion` | $2m\le n$, also $3m\le n$ if all observations lie to one side of $z$ | All normals, both oriented positive-rate inverse Gaussians at $z$, and eligible half- or third-mass contact heights |

The comparison is weak and uses the supremum of ordinary joint likelihoods.
Each retained value is approached inside the held domain. At one-third
mass and held location, the offset is zero in both contact charts. This
rules out the large-chart alternative, whose limiting offset must be
positive. The remaining atom factor is $a^2 K_1(a)/\pi$, with $a>0$ the
limiting shape-scale product. Taking the supremum over $a$ suffices for
the existence criterion.

The inverse Gaussian trace now retains the location, divergent shape and
finite tilt gap. The latter two exclude a fixed tilt. A reflection identity
at $z\pm1$ fixes the normal center. Cauchy and skew-Cauchy improvements
preserve tilt and location, and the Lévy improvement preserves location.
For divergent shape and vanishing scale at fixed tilt, comparison to the
zero-tilt density handles the range $n/3 < m \le n/2$ even at an extreme.
A constant sample off the held location admits strict improvement by
approaching the optimizing normal at the current tilt.

## Feller–Pareto

[Component heights](../../lean/UnivariateML/Family/FellerParetoComponents.lean)
proves countability of the stationary heights, constancy on every connected
stationary component and the exact comparison with the greatest escaping
height. The [stationary-end proof](2026-12-13-fpareto-stationary-ends-math-report.md)
gives a written route to global finiteness without gamma o-minimality.
Its last section distinguishes the checked lemmas from the remaining
score, asymptotic and local zero-set arguments. The atlas keeps the full
claim as written.

## Verification

The targeted Lake check includes the new modules through their imports.
The two existing NIG consumers exercise the all-free results after the trace
change. The full project root was not rebuilt.

```sh
python3 dev/tools/cloud-lean-check.py \
  UnivariateML.Generic.HankelRootCount \
  UnivariateML.Family.FellerParetoComponents \
  UnivariateML.Family.NIGHeldCriterion \
  UnivariateML.Family.NIG3Failure \
  UnivariateML.Family.NIG3Counterexample
python3 dev/tools/existence_atlas.py --overview
python3 dev/tools/existence_atlas.py --check
```

The Lean axiom check on the two NIG equivalences, the three mapped
Feller–Pareto results, the local cover reduction and the analytic and
asymptotic root counts returned only `propext`, `Classical.choice` and
`Quot.sound`.
