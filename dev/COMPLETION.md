# What counts as finished?

[Mathematics](#mathematical-results) · [Board grades](#lean-and-board-grades) ·
[Package support](#package-support) · [Checks](#checks-for-a-change) · [Evidence](#keeping-evidence) ·
[Acceptance and release](#acceptance-and-release)

This is the authoritative definition of completion for univariateML. Change
the criteria here and record the reason in the [decision log](roadmap/decisions.md).
The [regime table](REGIMES.md) brings together the [board](BOARD.md) grades
and the package support declared in the family dossiers for each base hold set.
[GitHub Issues](https://github.com/JonasMoss/univariateML/issues)
tracks the work and its acceptance.

**Give two answers for the same scope.** What is proved? What can a user
actually do in the tested package? A proof job can finish with no fitter.
A numerical fitter can meet its contract with an explicitly uncertified
result. If the issue promises both, both must pass.

First name the family, free and held coefficients, relevant held values,
sample conditions, fitted domain (including endpoints) and any modifier.
For software, add the binding and revision. With everything held, the
package evaluates a supplied law. Count that separately from estimation.
For a family-wide claim, list the regimes covered and account for exclusions.
Report the narrower result if any promised regime is open, unsupported or
unverified. An unlisted regime has no grade from that inventory.

## Mathematical results

A claim is **settled** when a written proof, a precise citation or a checked
formal proof establishes it under the stated assumptions. Give the argument
or link to it. A counterexample settles a universal yes/no question, but may
leave a classification open. Mark weaker results **partial** and identify the
missing implication. A numerical search that finds no counterexample leaves
the question **open**.

For a complete finite-sample answer in a base regime, answer all three
questions about the **global** likelihood.

1. **Attainment.** Give a necessary and sufficient condition for a feasible
   maximizer. Include attainable boundaries. An exact comparison of candidate
   and limiting likelihoods can suffice even without a closed formula.
2. **Failure.** Classify all ways attainment can fail. Distinguish an
   unbounded likelihood from a finite unattained supremum, with or without a
   named limiting model. Prove which escape wins by comparing the joint
   likelihood along feasible paths against all competitors. A path to a law
   alone establishes only that the law is reachable.
3. **Uniqueness given attainment.** Apply the rules below. A proof that no
   sample in scope admits a maximum settles that regime without a uniqueness
   argument. Check conditional fits separately.

**Continuous samples.** Give an if-and-only-if criterion for behavior on
open sets of samples, including flat sets of maxima. For exceptional behavior,
it suffices to prove the exceptional set is Lebesgue-null in the distinct
values with their multiplicities fixed. An almost-everywhere result above
an explicit threshold of distinct values suffices. State the threshold and
which levels count. Smaller samples and the individual exceptional inputs
can remain unclassified. This gives no guarantee for a particular binary64 input.

**Counts.** First set aside simple samples such as constants and zero-one
data whose maximizing sets have been listed exactly. On the rest, either
prove uniqueness whenever a fit is attained, or give **both** an explicit
integer sample tying distinct global laws and a finite procedure finding
every maximizer. Label swaps of the same law do not count. A finite search
procedure alone leaves uniqueness open. Exact real comparisons are allowed.
See the [original decision](roadmap/decisions.md#2026-12-21).

### Coverage goal

The long-term goal is a settled answer to all three questions, the law closure
and the asymptotics for **every family, hold set and modifier**, including
zero modification and truncation with known or estimated bounds. A
modified regime gets its own verdict. It does not inherit one from the base
family, because conditioning on a window can add or remove limits. The
[modifier overview](research/existence-atlas/modifier-overview.md) tracks the
finite-sample questions. Modifier asymptotics have no
inventory yet, only [a first note](research/asymptotics-coverage/truncation.md). See
[#179](https://github.com/JonasMoss/univariateML/issues/179).

### Lean and board grades

Read the [atlas](research/existence-atlas/overview.md) for the precise claims
and the [uniqueness audit](research/evaluations/2026-12-21-uniqueness-audit/regimes.csv)
for the verdict by family and held set. The atlas grades the claim as worded.
A one-sided claim can have a separate almost-everywhere proof. An exact
procedure can still leave the count tie question open.

| Board grade | What it establishes for the listed question |
|---|---|
| ★☆☆ | The mathematical question is open. |
| ★★☆ | The mathematics is settled. Part or all of the required Lean proof is missing. |
| ★★★ | The mathematics is settled and Lean covers the required argument. For a count tie, Lean proves finite containment of every winner. The witness may be verified separately on paper or by exact computation. |

The family grade is the minimum over its **listed** regimes. “Fits settled”
includes two and three stars. The [written supplement](research/existence-atlas/README.md#supplement)
has no stars. Check [modifiers](research/existence-atlas/modifier-overview.md)
separately.

For a Lean claim, match the statement and hypotheses to the dossier, name
the declarations, disclose deviations and assumptions (including
[`RealSchanuel`](lean/UnivariateML/Generic/Schanuel.lean) where used), and
build the relevant modules with their imports under the [Lean rules](lean/AGENTS.md).
Finished results use no `sorry`, `admit`, `axiom` or `native_decide`.
Inventory checks cannot establish that a theorem compiles or implies a claim.

### Other mathematical questions

- For [law closure](research/law-closure/README.md), keep held values fixed
  and classify probability limits on the stated observation space.
- For [asymptotics](research/asymptotics-coverage/README.md), specify the
  truth, estimator and selection among maximizers. Establish the claimed
  law or explain nonexistence or incompatibility. A local expansion leaves
  global selection open. Identify any restriction to a face, quotient or
  fixed truth. Moving truths and uniform guarantees need their own argument.
- For [inference](research/geometry/README.md), give the target, procedure,
  assumptions and evidence for the coverage or calibration claimed. State
  where regularity fails or is unknown. An available covariance calculation
  alone establishes neither coverage nor regularity.

## Package support

A feature is **finished in the development package** for the stated scope
when all three conditions hold.

1. **The contract is explicit.** The [dossier](../univariateML-cpp/include/cppunivariate/distributions/README_SCHEMA.md)
   or shared design states the supported inputs, restrictions, algorithm,
   stopping rule, guarantees and exceptions. Record an unsupported hold as
   `not-implemented` with its reason. Reserve `no-mle` for a proof covering
   every admissible sample in that regime.
2. **The advertised interface delivers it.** Exercise the affected core
   code and each promised binding, including the assembled R package for
   an R feature. Keep generated documentation, examples and capability records
   consistent. A `stage: dpqr` family offers probability functions only.
   A prototype or a row in [capabilities.csv](validation/capabilities.csv)
   alone cannot establish support. Give the actual sample restriction if
   only part of a regime works.
3. **Evidence covers the promise.** Test ordinary cases and relevant
   boundaries, ties, holds, modifiers, invalid inputs and failure paths.
   For restricted support exercise both sides of the restriction. Check
   numerical claims against derivations or independent references, including
   tails and endpoints for probability functions. Keep a reproducible
   regression and run the [applicable checks](#checks-for-a-change).
   Preserve frozen samples. A golden detects drift. A multistart search
   can find a better candidate but cannot prove global optimality.

### What a call can claim

Every successful fit must justify the [accuracy contract](design/accuracy-contract.md)
for each free coefficient and `logLik`, even when uncertified. The error
bound is `tol * max(abs(theta_star), scale floor)`, where `theta_star`
is the coefficient at the reported local or global maximum. The default
`tol` is `1e-10`.
A small score alone is insufficient. [Correct rounding](correct-rounding/README.md)
is a separate claim. Read the flags on the result, since `fit.certified` in
the dossier describes the method's scope.

| `certified` | `unique` | Required interpretation of an estimate |
|---|---|---|
| TRUE | TRUE | A single global maximizer is established. |
| TRUE | NA | The global value is established. Cardinality is unknown. |
| TRUE | FALSE | Return the complete [maximizer set](design/maximizer-sets.md) and its documented representative. |
| FALSE | NA | Return an accurate search result with the global comparison unresolved. |

Never decide a tie by likelihood tolerance. Inference requires known
uniqueness. A certified **limit** requires excluding every finite winner.
A limit decided by a margin must say so and carry `certified = FALSE`.
Reserve **nonexistence** for proof. Exhausted search work without a usable
candidate gives a **budget** stop. If certification alone runs out of work,
return the accurate candidate uncertified. Report a **failure** with its
reason when inputs are invalid, computation fails or accuracy cannot be
met. An unsupported request makes no mathematical claim.
See the [core outcomes](design/consolidation.md) and [R conditions](../bindings/r/R/outcomes.R).

### No MLE or unsupported?

Validate the request first. Reject invalid data, holds or controls as
`invalid`. For a valid base fit, match the **exact** set of held
coefficients. In R, omitting a required coefficient triggers the missing-argument
diagnostic. Passing `NULL` explicitly frees it. In JavaScript, omission and `null`
both free a coefficient.

| Dossier declaration | Required evidence and core outcome | Public result in R and JavaScript |
|---|---|---|
| `no-mle` | A proof rules out a finite maximizer for every admissible sample and held value in the regime. The core reports `Nonexistence`. | `nomle` with the proved reason, such as `unbounded` |
| `not-implemented` | The fitter does not handle that hold set. The core reports `Failure` with reason `Unsupported`. | `unsupported` with reason `unsupported` |

The shared adapter carries the core decision to both bindings. R signals
`univariateML_<kind>`. JavaScript throws an error with the same `kind` and
`reason`. Never infer either from message text. For example, freeing all
three fatigue parameters gives an unbounded likelihood even at tied
minima. Holding `alpha` and freeing `beta` and `mu` is unsupported.

Within an implemented hold set, use the evidence for the actual sample
and held values. Preserve named limits, unsupported samples, work limits
and numerical failures as distinct outcomes. See the
[binding checks](validation/README.md#structural-hold-checks).

### Examples of the distinction

| Regime at `6ced8fe2a` | Mathematics | Package |
|---|---|---|
| [Birnbaum–Saunders](../univariateML-cpp/include/cppunivariate/distributions/fatigue/README.md) (`fatigue`), only `alpha` held | Three stars for the listed regime. | The dossier marks this `not-implemented`. The package cannot estimate the free threshold in this call. |
| [Beta-binomial](../univariateML-cpp/include/cppunivariate/distributions/bbinom/README.md), all free | The general tie question remains open. | `mlbbinom(c(0,0,0), size = NULL)` returns a certified set. The same call on `c(0,1,2)` is unsupported. |

## Checks for a change

Use the applicable rows together with the issue's acceptance checks. Run
commands from the repository root. The [validation guide](validation/README.md)
gives the recipes and their limits.

| Scope | Evidence before reporting completion |
|---|---|
| Documentation or proof | Check links with `python3 dev/tools/check_links.py`, review the argument or examples, regenerate affected summaries and check their diff. Use `just board --check` for the board and its inventories. For Lean, [build](lean/README.md) and report the exact targets. |
| Family implementation | Run `just test-changed origin/main --no-long-double`, the affected fitters' [snapshots](validation/README.md#fit-snapshot) and specific numerical checks. Inspect the selection. Run omitted relevant tests explicitly, especially for probability-only families. |
| Shared core, special functions, shared bindings, package code generation or test infrastructure | Run the full suites in the next row. The integrator runs full validation once per combined batch. |
| Integrated batch | Run `UMVL_TEST_TIER=full just cpp-test`, `just cpp-test-no-long-double`, `just test-full` (full R tier and prerequisites), `just js-build`, `just js-test` and `just site-check`. Generate base and modifier snapshots in native and double-only modes at that revision, then run `just strict` on all four. |

Check that the intended cases ran and snapshot inputs match. A targeted
pass supports only the tested change. Missing, empty or stale evidence
leaves the affected claim **unverified**.

### Keeping evidence

Put the conclusion where readers use it, in the dossier, atlas or topic
note. Keep the check and any inputs it cannot regenerate under the
[research retention rules](../AGENTS.md#working-rules). For numerical work,
[record](validation/README.md#recording-evidence-and-decisions) the revision,
local changes, commands, environment, cases, seeds and tolerances as applicable.
Separate passes, failures, permitted failures, skips and gaps.

When retiring evidence, follow the dependencies of any current proof or
check through to its inputs. Rerun affected checks from the retained files.
The [link checker](tools/check_links.py) accepts historical citations to
retired files. A passing link check alone cannot establish reproducibility.

## Acceptance and release

Keep the issue focused on scope, current state and what remains. Link each
acceptance criterion to its evidence and commit. A short summary can cover
these points where applicable.

- **Scope** — regime, binding, revision and exclusions.
- **Mathematics** — exact conclusion, assumptions, proof link and Lean coverage.
- **Package** — supported calls, restrictions, observed outcomes and verification record.
- **Decision** — criteria met, remaining gaps and follow-up issue numbers.

Close once the accepted scope is on GitHub. Pushing a work branch alone
establishes neither acceptance nor integration.
Follow the [repository workflow](../AGENTS.md#workflow).

Release readiness requires evidence for the actual candidate, including the
standalone tarball (`just check-standalone`), [platform checks](https://github.com/JonasMoss/univariateML/issues/127),
[reverse dependencies and naming](https://github.com/JonasMoss/univariateML/issues/128),
and [version and NEWS](https://github.com/JonasMoss/univariateML/issues/82).
Publication requires the author's explicit decision.
