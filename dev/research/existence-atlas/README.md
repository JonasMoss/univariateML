# Existence atlas data

Use the [completion rules](../../COMPLETION.md#mathematical-results) to
assess a result. This page describes how to record the evidence.

The [base overview](overview.md) describes the unmodified regimes and their
proof inputs. The [modifier overview](modifier-overview.md) summarizes the
[modifier atlas](modifier-atlas.csv). Regenerate both atlases and overviews
with `python3 dev/tools/existence_atlas.py --overview`. Review the diff
of the base overview. Use `--check` for the atlas data and modifier overview.

The [Lean source check](../../tools/lean_sources.py) resolves each unmarked
base and modifier citation by its qualified name in the specified file.
Line numbers help locate a theorem and can drift. The uniqueness audit also
checks its additional names under `UnivariateML`. The scanner follows the
repository's explicit `theorem` and `lemma` declarations and namespace
conventions. It cannot check compilation, axioms, or whether a statement
proves the claim. See the [formal proof criteria](../../COMPLETION.md#lean-and-board-grades).
Run `python3 dev/tools/test_lean_sources.py` for citation regressions.

A family at `stage: dpqr` has no fitter. It enters the
[board](../../BOARD.md) once its dossier has an `existence` block.
The 15 [FKML](../evaluations/2026-12-30-fkml-geometry.md) cases
remain in the supplement after [package integration](../fkml/README.md).
Their mathematical results apply to global maxima. A fit with only a
local certificate does not establish that hypothesis.

## Supplement

The [graded atlas](atlas.csv) and [written supplement](supplement.csv)
partition the eligible families. The former contains the 523 reviewed
regimes from the formal audit. The latter covers all 175 nonempty free
subsets of the 17 later families. Its rows carry **no star or Lean
grade**. The [ten-family review](../evaluations/2026-12-29-family-coverage.md)
explains the distinction between likelihood escape and law closure.
The [seven-family review](../evaluations/2026-12-30-seven-families.md)
records the evidence and unresolved questions for the latest additions.

For a new family, enter one row per nonempty free subset, with the
remaining coefficients held. Use sorted names separated by `+` and
`all free` for the empty held set. Use `open` for an unanswered question
and `partial` for a restricted result. Cite the dated files under
[evaluations](../evaluations/) that give the hypotheses. A criterion
can involve comparisons against limits. A fixed-truth entry about local
information or DQM leaves global selection open. A named path describes
only that path. An eventual uniqueness result need not settle every
sample. For Ferguson there is now also a [finite-sample argument](../evaluations/2026-12-29-ferguson-uniqueness.md)
for almost every real data vector. The [GIG analysis](../evaluations/2026-12-29-gig-faces.md)
covers every choice of held coordinates. The
[variance-gamma analysis](../evaluations/2026-12-29-vg-location.md)
gives attainment criteria, law closure and local experiments for
every hold pattern and interior sampling laws for exact global fits.
Its [uniqueness follow-up](../evaluations/2026-12-29-vg-uniqueness.md)
handles the smooth fits, held location and the Laplace member.
The [generalized hyperbolic analysis](../evaluations/2026-12-29-gh-geometry.md)
includes two critical tie comparisons beyond ordinary density limits
and gives a selection law at skew t truths.
The [classical analysis](../evaluations/2026-12-29-hyperbolic-geometry.md)
specializes these results at index one. The
[q-Gaussian study](../evaluations/2026-12-29-qgauss-geometry.md)
allows a uniform location interval in its generic uniqueness result.
The [sinh–arcsinh study](../evaluations/2026-12-29-sas-geometry.md)
also includes generic uniqueness and selection at limiting laws.
In those rows $U$ is the inverse hyperbolic sine of a standard normal
variable. The one-sided laws are translated or reflected exponentials
of affine transforms of $U$. See
[#151](https://github.com/JonasMoss/univariateML/issues/151).

For [FKML](../evaluations/2026-12-30-fkml-geometry.md) $m$ counts
distinct levels with fixed multiplicities. Uniqueness is conditional
on positive attainment. The [Lean declaration map](../fkml/subsets.md)
covers existence and failure separately from generic uniqueness.
These results do not change the original formal grades.

The [original closure comparison](../law-closure/README.md) preserves
the historical PGW stage. In the current atlas PGW is a fitted family.
PGW paths 1 and 2 still mean power-transformed Gompertz and conditional
Weibull respectively. Path 3 records concentration. The
[scope table](limit-scopes.csv) lists the applicable held coefficients.
Run `python3 dev/tools/board.py --check` to check both inventories,
the closure index, the uniqueness audit and the generated page.

## Modifier regimes

Each row combines a base family and its existing held mask with one eligible
modifier. The four `truncate:*` modifiers apply to every family. The three
`zero:*` modifiers follow the integer-support, literal-zero and construction
rule, including the declared logseries exception. For each parent mask,
`zero:modified` includes a regime with `p0` free and one with `p0` held.
`zero:inflated` likewise includes both regimes for `pi`. Generic lemmas
can be cited by individual eligible regimes.
[Modifier design](../../design/modifiers.md)

`implemented` is true when the dossier declares the route implemented for
the mask. `implementation_status` retains the scoped status and
`implementation_domain` records any declared bounded domain. The same
truncation capability applies to all four bound patterns within its domain.
For example, zeta requires the resolved window to have the form `[1,N]`.
The table describes the general truncation capability. The `[1,Inf]` alias
uses the zero-truncated route, including for negative binomial with free
size. Implementation metadata carries no proof grade.

## Modifier proof input

[modifier-proofs.csv](modifier-proofs.csv) takes reviewed claims. Its columns
match [proofs.csv](proofs.csv) with `modifier` inserted after `held`:

```text
family,held,modifier,question,claim,direction,status,evidence,frontier,origin
```

Use an empty held field or `all free` for the all-free mask, and otherwise
join the sorted public held coefficient names with `+`, including `p0`
or `pi` where applicable. The modifier
keys are `truncate:known`, `truncate:lower-estimated`,
`truncate:upper-estimated`, `truncate:both-estimated`, `zero:truncated`,
`zero:modified`, and `zero:inflated`.

Each regime takes at most one row per question. The main questions are
`criterion` (attainment), `failure` (failure modes), and `uniqueness`
(cardinality). Use `case:<name>` for an additional scoped claim. Named
cases appear in the JSON `proved_cases` column and leave the main question
counts unchanged. Directions are `iff`, `exact`, `one-sided`, and
`open`. Statuses are `written`, `cited`, and `unproved`. A written
claim needs a repository-relative or atlas-relative `file.md#anchor`
reference, with multiple references separated by a semicolon and a space.
A cited claim needs a bibliographic reference. Record outstanding proof
obligations in `frontier` and regime provenance in `origin` when relevant.
An absent claim is `unproved` with direction `open`.

To validate a candidate file without changing the saved inputs or outputs,
run `python3 dev/tools/existence_atlas.py --check-modifier-proofs PATH`.

## Modifier Lean coverage

The [Lean map fragments](modifier-lean-map.d/) use the base Lean-map
columns with `modifier` inserted after `regime`. Use the modifier keys above.
For a concrete regime, `coverage` is a JSON object keyed by question or
`case:<name>`, for example `{"criterion": "partial"}`. A family-specific
`generic` regime prefixes each key with the held mask, for example
`{"all free/criterion": "partial"}`.

Review the declaration against the written claim in the exact family,
mask and modifier before assigning a grade. Use `full` when the statement
proves the whole written claim, and `partial` for a narrower result.
Leave helper coverage blank. The generator checks the qualified theorem
name and recorded Lean signature against the source and checks that
each graded key has a corresponding proof row. A full grade promotes
the written claim to `lean` and supplies its theorem names as evidence.
In `lean-trunc2.csv` and `lean-trunc4.csv` the failure grades are mostly partial for one
reason. The theorems classify nonattainment and give the limiting coefficients and law, but
do not state that the sample likelihood along the path converges to the supremum over the
joint candidate set, nor convergence in total variation. `regular_window_fit` is also
partial because it does not cover a lower bound of minus infinity.

Partial evidence is recorded in the `*_lean_partial` fields or the
`lean_partial` field of a named case. The overview counts full and
partial-only evidence for the three main questions.
