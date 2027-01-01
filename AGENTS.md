# univariateML

## Purpose

univariateML studies **solid maximum likelihood** across univariate
families. Every fit must verify an estimate, flag an unverified one, or explain
precisely why there is no estimate. Study the model closure in this order.

1. **This sample.** Determine existence, uniqueness, and all possible escapes.
   See the [existence atlas](dev/research/existence-atlas/) and
   [exact-tie evidence](dev/research/transcendence/README.md).
2. **Fixed truth as the sample grows.** Use the [asymptotics map](dev/research/asymptotics-coverage/README.md)
   to interpret outcomes near faces. Escape to a face alone does not establish the true model.
3. **Inference.** Read the [inference plan](dev/roadmap/2026-10-30-inference-and-dqm.md)
   before working on intervals or tests near faces.

See the [paper plan](dev/roadmap/2026-11-02-ml-difficulties-paper.md).

## Completion

Use [What counts as finished?](dev/COMPLETION.md) as the single authority
for mathematical and package completion, including the
[checks by change type](dev/COMPLETION.md#checks-for-a-change).
Link the issue to the [evidence for each claim](dev/COMPLETION.md#keeping-evidence).

## Workflow

The commit rule applies everywhere. Cloud sessions replace the local-branch
and push rules below with [Cloud agents](#cloud-agents).

- Work on `main` by default. For parallel jobs and experiments, start
  temporary local branches or worktrees from `main`. Verify the changes
  and merge back locally, using a fast-forward when possible.
- **Always commit your work locally before finishing.** Include new files
  and check `git status --short` after committing. Leave no changes from
  your work uncommitted. Preserve unrelated changes by others.
- **Push only on explicit request.** Unless Jonas specifies another target,
  push `main` directly to `origin`. Check the remote first and verify the
  resulting commit on GitHub. Never force-push `main`.
- Reserve pull requests for external contributions or requested reviews.
  Publishing a separate branch (except a cloud agent's own), opening or merging
  a PR, and releasing to CRAN each require an explicit request.
- After merging, remove temporary worktrees only when `git status --short`
  is clean. Delete merged job branches with `git branch -d`. Keep unmerged work
  until Jonas decides.
- [GitHub Issues](https://github.com/JonasMoss/univariateML/issues) is the only
  tracker. Open work, known defects, decisions that wait for Jonas and later ideas
  each get an issue; label the ones not planned now `later`. Do not leave a `TODO`,
  checklist or open-items list in code or documents without its issue number.
  Check open issues and related pull requests for overlap before editing.
  Record scope, dependencies, acceptance criteria and evidence on the issue.
  Keep the body to scope, current state and what remains; it is not a work log.
  Reference the issue in commits. Close it once the accepted work is on GitHub.
  Longer background goes in a dated note in [dev/roadmap](dev/roadmap/) that the
  issue links to. Settled choices go in the [decision log](dev/roadmap/decisions.md).
  Historical `TASK-…` references identify the former local board.
- Start from the current `origin/main`: fetch and fast-forward before new work.

### Cloud agents

A cloud checkout can disappear without warning, along with every commit,
staged file and worktree that is not on GitHub. Only pushed work is saved.

- **Work on your own branch, never directly on `main`.** Use the branch the
  session assigns, or create `claude/<topic>` or `codex/<topic>` from the current
  `origin/main`. One agent per branch. Parallel jobs each push their own branch.
- **Publish the branch before substantial work** with `git push -u origin <branch>`.
  Pushing your own branch is always allowed and needs no request.
- **Commit and push after each coherent step**, before any long build or run,
  and before ending a turn. Never let more than about 30 minutes of work exist
  only in the container. Unfinished work is fine on the branch: start the
  subject with `WIP:` and say what is unverified.
- **Check that the push arrived.** `git status -sb` must show a clean tree with
  nothing ahead of the upstream. If a push fails, fix that before doing more
  work, or tell Jonas what is unsaved.
- **Do not rewrite pushed history.** To catch up, merge `origin/main` into the branch.
- **Land on `main` only when Jonas asks.** Fetch, merge `origin/main` into the
  branch and verify the result. Then push it to `main` as a fast-forward
  (`git push origin HEAD:main`), check the commit on GitHub and delete the branch.
  If `main` moved, repeat. Some cloud sessions cannot delete remote branches (403).
  List those for Jonas instead of working around it. Open a PR only when asked.
- End with the branch name, its last pushed commit and what remains unverified.

## Working rules

- Separate layout changes from numerical changes. Update the dossier and retain a
  [reproducible check](dev/validation/README.md#recording-evidence-and-decisions)
  for substantive algorithm changes. Record lasting mathematical results in
  `dev/research/`. For Lean work read [dev/lean/AGENTS.md](dev/lean/AGENTS.md).
- **Keep research lean.** Git history is the archive; the tree holds what is
  still used.
  - Commit the conclusion and the script that checks it, with any input the
    script cannot regenerate. Leave out logs, raw output and intermediate runs
    unless a test, a tool or a cited proof reads them.
  - Move lasting results to the dossier, atlas or topic folder and cite them
    there. Then delete the working report. Before removing an uncited
    evaluation, check whether a retained script or proof needs it indirectly.
  - One topic, one folder, named by its content rather than by work session.
    Extend an existing note before starting a new one.
  - When deleting evaluations, add their names to
    [retired-evaluations.txt](dev/validation/retired-evaluations.txt) so that
    old links to them stay explained.
- **Schanuel's conjecture has been proved**
  ([OpenAI, December 2026](https://github.com/openai/math/tree/main/preprints/Schanuels-conjecture-December-11-2026)).
  We have not tried to copy the enormous proof into this repo, so Lean theorems
  here take [`RealSchanuel`](dev/lean/UnivariateML/Generic/Schanuel.lean) as an
  explicit hypothesis. Name it as the source where a result uses it.
- Fit parallel work to the cores of the machine it runs on, counting all agents
  together. Pin BLAS/OpenMP to one thread per parallel worker.

## Principles

1. **No silent failures.** Apply the same [outcome rules](dev/COMPLETION.md#what-a-call-can-claim)
   to every family. A wrong answer with status `Ok` is the worst bug,
   followed by an unflagged uncertified answer.
2. **Fitters follow the likelihood's structure.** Use what is known about it:
   concavity, exponential-family form, monotone scores, escape analysis.
   Heuristic starts and ad hoc profiling are not a design.
3. **Legacy carries no weight.** Algorithms, starts and outputs inherited from
   the original CRAN univariateML have no standing. Goldens detect drift only;
   inspect any deliberate reference changes and keep frozen samples intact.
4. **Claims name their evidence.** Proof, rigorous or high-precision comparison,
   independent oracle and golden regression support different claims; say which
   one backs a claim. See the [validation guide](dev/validation/README.md).

## Layout

```
univariateML-cpp/include/cppunivariate/   C++ core
  core/            span, reductions, optimizers, work budgets
  special/         Boost.Math seam (special.hpp) and tail-accurate helpers
  distributions/<id>/  README.md (dossier), mle.hpp, dpqr.hpp, test.cpp,
                   golden.json, truth.py, truth.json
univariateML-cpp/tests/   shared doctest targets
bindings/r/               R package inputs: scripts, distributions/<id>/ adapters and tests
univariateML-r/           generated R package (gitignored; `just regen`)
site/                     catalogue website
dev/                      lean/, research/, roadmap/, design/, validation/, tools/
```

A family's `README.md` front matter is the single source for its R wrapper,
docs, validation harness and site page
([schema and new-family steps](univariateML-cpp/include/cppunivariate/distributions/README_SCHEMA.md)).
`lomax/` is the worked example.

## C++ rules

- C++17, header-only, depending only on the standard library and Boost.Math.
  Boost only through `special/special.hpp`, with its no-throw policy.
  Call `libm::pow`, `libm::lgamma` and `libm::fma` (`core/libm.hpp`), not
  `std::`, which is wrong on Windows; the header says when to use `libm::exp`.
- No exceptions, printing or logging. A fitter reports through its
  `<Id>Status` enum and an `outcome()` overload that maps the result to the
  shared `FitOutcome` (`core/outcome.hpp`); bindings and generic code read the
  outcome. `Rcpp::stop` belongs in R adapters only.
- No `using` declarations, no raw pointers (take `cppunivariate::span`), no
  Armadillo.
- Accuracy contract ([design](dev/design/accuracy-contract.md)): an `Ok`
  fit is within relative `tol` (default `1e-10`) of a maximizer in every free
  coefficient, and its stopping rule must justify that. Iterative fitters
  take `tol` and `iterlim` only (C++ `tol`, `maxit`), with per-family work
  budgets. Closed-form base fitters take no controls.
- The core must build, test, fit, evaluate and sample without R. R RNG state
  stays in the bindings.
- Failure handling, score gates and work caps:
  [diagnostics](dev/validation/diagnostics.md#wrapper-failure-handling-rule-r6)
  and [work budgets](dev/design/work-budgets.md). Parameter holds, defaults and
  restrictions: [parameter rules](dev/roadmap/2026-10-29-parameter-rules.md).
- Every `dpqr.hpp` is tail-accurate (`special/tails.hpp`) and checked against
  its mpmath truth table.

## R package and scope

R exports fitters, fitted-model d/p/q/r, the `ml_distributions` list of
distribution functions, model selection, bootstrap and plots.
Generate distribution wrappers from `dpqr.hpp` and the family dossier at assembly.
Edit the inputs under `bindings/r/`. Keep R dependencies to Rcpp and BH.

Bayesian inference, regression, MCMC and families with a user-chosen parameter
dimension (such as finite mixtures and categorical models) are out of scope.

## Commands

| command | what |
|---|---|
| `just cpp-test` | C++ ctest targets |
| `just test-changed [base]` | changed families and transitive header dependants (default base: main) |
| `just test` | default R tier (uses four workers) |
| `just test-full` | full R tier, truth-generator tests and R runner self-test |
| `just quality [id ...]` | fitter goldens against symbolic densities and a multistart oracle |
| `just dpqr-truth <id>` | regenerate a truth table |
| `just goldens` | create golden samples for new families (existing samples are frozen) |
| `just golden-reference [--write] <id>` | independent 50-digit reference MLE for a golden sample |
| `just regen` / `just gen` | assemble the R package / regenerate wrappers |
| `python3 dev/tools/check_links.py` | check local Markdown links |

For Lean commands see the [Lean setup guide](dev/lean/README.md).
See [project status](dev/STATUS.md), [platform precision](dev/validation/platforms.md)
and [decisions](dev/roadmap/decisions.md) for background.
