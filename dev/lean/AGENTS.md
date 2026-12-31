# Lean project rules

Follow the [repository rules](../../AGENTS.md) for coordination, publication
and CPU limits. Use the [completion rules](../COMPLETION.md#lean-and-board-grades)
to report what a proof establishes and the [setup guide](README.md) for build commands.

## Scope

- Keep outcome definitions separate from generic likelihood lemmas, family
  proofs and soundness proofs for per-input certificates.
- Put reusable lemmas in `UnivariateML/Generic/` and family results in
  `UnivariateML/Family/`. Use the matching namespace and prefer Mathlib
  definitions such as `Real.log`, `Filter.Tendsto`, `StrictConcaveOn` and `IsMaxOn`.
- Edit the modules in scope and import new public modules in the appropriate
  root (`UnivariateML.lean` or `Asymptotics.lean`). Preserve the pinned
  toolchain, Lake configuration, manifest and [vendored sources](Vendor/README.md).

## Proofs

- Follow the family dossier's notation, parameterization, holds and sample
  domain. Use `Fin n → ℝ` with the required support hypotheses for real samples
  and the existing count types for discrete families.
- State conjectures as explicit hypotheses. In the module docstring under
  “Deviations” and in the report, disclose extra assumptions, weaker conclusions
  and special cases. Report a false source claim prominently.
- No `sorry`, `admit`, `axiom` or `native_decide` in finished results.
  If interrupted, isolate unfinished goals in named lemmas, mark the main
  theorem `/-- TARGET: ... -/` and list remaining obligations.
- Run with `LEAN_NUM_THREADS=1`. Check the changed modules with their imports
  and report the exact targets verified. For arithmetic results, distinguish
  unconditional theorems from conditional implications in the
  [coverage table](../research/transcendence/README.md).
- Check large interval certificates as separate `decide +kernel` cells and join
  adjacent closed cells in a short theorem. One check over a whole table exceeded
  6 GB. Fixed-point logarithm bounds with a common denominator and range reduction
  of the exponential keep the rationals small.
- A nonconstant analytic profile can have infinitely many stationary points
  accumulating at an excluded end, even when the objective has a limit there. For
  a finite list, prove a derivative sign near that end or confine all candidates
  to a compact set inside the domain.

## Shared dependencies

Never edit `.lake/` by hand. On the workstation, `.lake/packages` is
hard-linked to another project. Do not run `lake update`, `lake exe cache get`
or rebuild Mathlib there. Use the isolated cloud helper in a fresh cloud
checkout. It provisions private dependencies and lets Lake manage build outputs.
