# Per-distribution `README.md`

Use the [completion rules](../../../../dev/COMPLETION.md) for the mathematical
and package requirements. This schema describes how to record them.

Each core folder `univariateML-cpp/include/cppunivariate/distributions/<id>/`
holds the canonical dossier (`README.md`), fitter (`mle.hpp`), d/p/q/r
(`dpqr.hpp`), C++ tests (`test.cpp`), golden data (`golden.json`) and truth
fixtures. Rcpp adapters (`adapter.cpp`), R tests (`test.R`) and other R
checks live separately in `bindings/r/distributions/<id>/`. The folder name
is the id in both layers. Design: `dev/roadmap/decisions.md` (Migration layout).

`README.md` is YAML front matter plus prose. It is read by
`bindings/r/scripts/load_distributions.R` (R metadata, wrappers and docs,
goldens), by the validation harness, and later by the Python shell.

## Front matter

A family implemented before its fitter declares `stage: dpqr` and omits
fitter controls, `fit`, `holds`, fitting examples and escape statuses. Its
internal R and JS d/p/q/r layer and truth consumers are generated; it is
excluded from fitter metadata, wrappers and the fitted-family site catalogue.
Minimal pending dossiers may omit presentation metadata entirely; a pending
presentation block requires the ordinary taxonomy fields except `fit`.
For `stage: dpqr` only, `limits` may contain descriptive `{name, when,
firmness}` records without a detector or status. These assert distributional
paths, not implemented fitter outcomes. A `closure_point` relation still
requires its proved non-reachability scope.

For a mixed detector, use `detect_firmness: proved` for the certified branch
and cite its proof. Describe the fallback and its returned outcome in
`detect`. The fallback must report an uncertified result or say that it
decided by a numerical margin. A named limit has to match the reachable
joint sample likelihood, including any endpoint density penalties. A
delegate evaluated at a closed endpoint can have a different likelihood.


| key | required | meaning |
|---|:-:|---|
| `id` | yes | must equal the folder name |
| `name` | yes | display name, e.g. `Lomax`; the R title is "<name> distribution maximum likelihood estimation" |
| `support` | yes | `{type: real\|integer, lower, upper, closed: [bool, bool]}`; bounds may be `inf` / `-inf` or coefficient expressions (see below) |
| `params` | yes | list of `{name, role, domain, simulate}`; names are the R coefficient names (see `bindings/r/CANONICAL_NAMES.md`), in output order; `domain` is an interval string such as `"(0, inf)"` |
| `r.density`, `r.sampler` | yes | d/r functions: `pkg::fn` for an external package, or a bare name such as `dgb2` or `core_dnorm` for package-defined functions; `p`/`q` replace the density prefix (`d` or `core_d`); sampling uses `r.sampler` |
| `r.args` | when the reference functions do not take the coefficient names | map from reference-function argument to an R expression in the coefficients, e.g. `{mean: mu, sd: sigma}` for a stats reference; a coefficient may feed several arguments; e.g. `"n": "N - m"`. Expressions must parse as one expression and use only coefficient variables. `rml` applies it; generated d/p/q take coefficient names directly |
| `r.control` | yes (may be `{}`) | `tol` and `iterlim` for an iterative fitter, each mapped to a one-line description. A closed-form base fitter declares neither control. Optional descriptions for coefficient holds may also appear here. Use `{}` when there are no entries. Declare the numeric defaults in the Rcpp adapter and shared fit signature. Codegen checks argument names and the JS generator checks that the defaults agree. |
| `fit_args` | when a parameter has kind `design` or `threshold` | map of arguments for the default fit `ml<id>(x, ...)` used by `just goldens` (recorded as `fit_args` in `golden.json` and replayed by the golden regression test); must name every required parameter (including explicit YAML `null` to estimate), and may add arguments the fitter needs, such as hyper's `N` |
| `inference_numeric` | yes | list of numeric-inference regime claims; see below |
| `log_density` | yes | log density or log pmf in the natural parameters, sympy syntax, variable `x`; a `spec.py` in the folder may replace it when a string is not enough |
| `limits` | when the family is not Hellinger-closed | list of `{model, name, when, detect, status}`: `model` is the id of a package model the error message points to ("use `mlX`"); when the package has no such model, omit `model` and give `name` (e.g. `reflected translated half-normal`). `when` is the parameter path (math in `$...$`), `detect` the data condition if there is a simple one, `status` the C++ status that reports it; optional `fixed: [name]` restricts a limit to fits holding those parameters fixed; optional `firmness: proved|numerical|argued|conjecture` grades the parameter path. A detector has its own `detect_firmness` on the same scale. It grades the claim that the detected boundary value is the supremum over all finite parameters and other boundaries. An absent grade is unassessed. Optional `proof` and `detect_proof` are lists of Lean declaration names, repository-relative Markdown links to proof sections, or published citations (use `cite: ` followed by the citation in a quoted string). See below. |
| `references` | no | one bibliographic string per item; verified DOIs may be appended; strings pass to R help unchanged |
| `summary` | no | one sentence for the catalog and page lead; does not replace the R description |
| `classification` | yes | `classical`, `specialist`, or `uncommon`; requires `classification_reason`, a one-line account of use or standardness, never a popularity score |
| `classification_reason` | with classification | qualitative reason for the classification |
| `group` | yes | primary catalog group; controlled vocabulary below |
| `construction` | yes | nonempty list of construction tags; vocabulary below |
| `relations` | yes | immediate identities and construction edges; `{}` if none declared |
| `fit` | yes | primary `method`, `certified` strength and scoped `note` |
| `areas` | yes | one to three application areas; vocabulary below |
| `aliases` | no | list of verified alternative names; an empty list is allowed |
| `key_references` | no | one to three distinct one-based indices into `references`; selects original, standard, or estimator sources without duplicating or changing reference strings |
| `examples` | yes | R example code; generation fails when absent. Use real data appropriate to the family or `rml(n, mlX())`. |

For a new iterative family, describe the relative coefficient accuracy
requested by `tol` and the work unit governed by `iterlim`. Use the accuracy
contract's default of `1e-10` and choose the work budget for the family's
search. The fitter derives any starting values from the data and held
coefficients.

## Aliases

An alias must name the same laws on the same observations, with the same free
parameters up to a bijection. Names for a shifted, reflected, restricted or extended
version do not qualify. Ambiguous names were settled as follows, and a name that
no source settles is left out.

- **Burr:** SciPy's `burr` is type III (Dagum), our `invburr`. Its `burr12` is our `burr`.
- **Pareto II:** belongs to `pareto2`, which has a free lower endpoint. `lomax` takes only
  names that say the threshold is zero.
- **Fréchet:** `frechet` has a free location. The two-parameter law is `invweibull`.
- **Zipf:** infinite support is `zeta`. The finite version is `zeta` truncated to `[1, N]`.
- **Generalized Pareto:** actuar uses the name for a beta-prime law. Ours is the
  extreme-value `gpd`.
- **Pearson VI:** belongs to `betapr`, not `gb2`, which has an extra power.
- **Gumbel:** ours is the law of maxima. Wolfram's `GumbelDistribution` is for minima.
- **Yule:** our `yulesimon` starts at 1. Wolfram's Waring-Yule law starts at 0.
- **Skew normal and t:** two-piece names belong to `snorm` and `sstd`, Azzalini's to `sn` and
  `st`. `std` and `sstd` need degrees of freedom above two, so they take no
  unrestricted Student name.

## Per-fit certification (`fit`)

The dossier's `fit.certified` describes the method's scope. A C++ result that
can return an uncertified search result carries `bool certified`; its common
binding emits `extra {"certified", 0/1}` on every such success. `FALSE` means
the search passed its convergence or score gate, but global comparison or
coefficient inclusion did not close. It withdraws only the global-optimality claim;
the accuracy contract still holds. A refuted candidate,
failed search, invalid input, proved nonexistence or strictly winning limit
still stops. A proved tie returns the full set and its representative under
the [outcome rules](../../../../dev/COMPLETION.md#what-a-call-can-claim).
Shared R `common_result` converts the
flag to a logical list element and `attr(estimates,"certified")`; JS retains
0/1. Routes that always certify may omit the flag. Family adapters must not
duplicate this conversion.

## Numerical inference eligibility

`inference_numeric` is a list of scopes with a unique `regime` string,
boolean `available`, nonempty `condition` and `classification` link, and a
nonempty `reason` whenever unavailable. `condition` identifies the free subset,
held design or threshold parameters and parameter-dependent regularity regime;
it does not by itself establish rank or estimator asymptotics. The
`classification` link points to the supporting classification section. An open
classification is unavailable and its reason states what is open. This field is
populated with at least an initial scope across the family dossiers; some held
subsets and boundary scopes remain open. `available` requires mathematical qualification and an implemented numerical
covariance path for the stated scope. Structural singular-information sets and
invalid ordinary observed Hessians are unavailable for both observed and
Hessian-based sandwich covariance. DQM alone does not enable a scope; missing
derivative or fitted-Hessian validation is recorded explicitly as unavailable.
Availability does not assert a successful fit, root-n estimator limit or coverage. The loader
permits omission for minimal fixtures without a presentation metadata block.

## Regularity

`regularity` lists the regimes where the standard conditions fail for an
actual fit: differentiability in quadratic mean, positive finite information,
continuous interior coordinates and a root-$n$ normal estimator. `confint()`
evaluates it and warns. It is separate from `inference_numeric`, whose
`available: false` also covers regular regimes without a covariance
implementation. Every fitted family needs the field. `regularity: []` claims
that every fit away from the listed limits is regular.

Each record has these keys:

- `regime`: a short name, shown in the warning;
- `when`: an R expression in the fitted coefficients, with `free(name)` true
  when that coefficient was estimated. Allowed operators are comparison,
  `&&`, `||`, parentheses and arithmetic. At runtime the value is the
  estimate, so an equality test catches only an exact boundary or singular fit;
- `affects` (optional): the coefficients whose estimates are irregular. Give it
  only when the source shows that the other free coefficients keep root-$n$
  normal limits. Without it every free coefficient is affected;
- `reason`: one clause, shown in the warning;
- `source`: repository path, with an anchor for Markdown, of the supporting result.

The same field can be given for each entry of `modifiers` (`zero`, `truncate`
with a known window, `censor`), where `p0` and `pi` are also coefficients. Its
records are added to those of the family. A modifier entry without the field is
unsettled, and `confint()` then says that regularity is not established.
Fits at a `fit_domain` bound and estimated truncation windows are detected
from the fit and need no record.

## Prose

Only what cannot be read off the code or the front matter:

- before the first `##` heading: one or two plain sentences on what the
  distribution is and what it is used for (the R `\description`);
- optional `## Details`: anything users need that the generated text does
  not say (interpretation, history, caveats);
- optional `## See also`: extra pointers beyond the density and the limit
  models, which are linked automatically.
- `## Details` also carries the fitting method where it is not obvious
  (adopted 2026-10-30, pilot: `exp`, `gamma`, `gb2`): what the fit
  establishes (closed form, unique root, proved stopping rule, or only a
  numerical search), the boundary and limit comparisons, the failure
  behaviour, and links to evidence. Depth follows the problem: a condition
  and a check for a closed form; objective, reduction, bracket and
  uniqueness for a scalar solve; starts, basins, faces, fallbacks and open
  guarantees for an involved search.
- optional `## Decision history`: dated material choices with commit and
  report links, including superseded approaches when they explain the
  present design; unknown rationale is stated as unknown. It stays in the
  dossier (and the future site): the R codegen does not render it in help.

YAML 1.1 reads bare `n`, `N`, `y`, `Y` (and `yes`, `no`, `on`, `off`) as
booleans, keys included: quote them (`name: "N"`, `"n": "N - m"`).

Write math as `$...$` / `$$...$$`; the R codegen turns it into
`\eqn{}` / `\deqn{}`. Use backticks for code. Do not restate the density,
parameter tables, moments or the algorithm.

## Parameter rules (P1)

Each parameter has `kind: design | threshold | endpoint | regular`, defaulting
to `regular`. Design quantities and thresholds are required: the adapter has
no default for them. All other coefficient arguments default to `NULL`.
A supplied value holds a coefficient; explicit `NULL` requests estimation
where supported. Missing required coefficients stop with the kind, both ways
out, and the optional nonempty scalar parameter `advice` text. `simulate`
is a required numeric scalar (infinity is accepted), a user-facing default for models built without data, and the simulation value for validation. With data it never selects a held fitting default.

The old parameter keys `default`, `fixable`, `fixed`, `required`, and
`required_reason` are rejected. `advice` replaces `required_reason`.
Every coefficient must be an exact adapter argument or be covered by a
`holds` entry with status `not-implemented`. Exact names are required;
a coefficient name cannot partially match a start-value argument.

`fit_domain` belongs to a parameter. It describes an R5 fitting restriction,
separate from the reference `domain`, e.g.:

```yaml
fit_domain:
  lower: 1
  restriction:
    mechanism: collapse
    exempt_when_held: [[mu]]
    reason: Free location allows scale collapse; held mu removes this path.
```

Use `upper` for an upper bound. Multiple restrictions on the same coefficient
are a list of these records (GEV and Tukey lambda). Mechanisms are `collapse`,
`spike`, `branch`, and `endpoint`. `exempt_when_held` lists sufficient held sets;
`[]` means no exemption. Exemptions use P0's almost-every-sample existence
results; exceptional ties still require diagnostics. The metadata records the
fitting bounds; adapters implement restrictions and endpoint closure.

Top-level `holds` lists structural exceptions only (A7). Follow the
[shared outcome rule](../../../../dev/COMPLETION.md#no-mle-or-unsupported)
for the meaning of each status.

```yaml
holds:
  - {held: [shape], status: not-implemented, reason: The adapter does not accept this hold.}
  - {held: [], status: no-mle, reason: The all-free likelihood is unbounded.}
```

An unsupported held coefficient covers supersets containing it. An exception
for estimating a required coefficient enumerates its exact held set. Adapter
arguments that reject a combination also need a structural entry. Sample-
dependent non-existence belongs in `limits` and prose, never `holds`.
`ml_distributions$<id>$can_fit(hold)` and the default candidates of
`model_select` read this table, so a missing entry offers a fit that cannot exist.
`limits` may additionally give `message`, a diagnostic substring for generic
conformance checks. `fixed` inside a limit still means that the limit applies
with those coefficients held; the removed key is the parameter-level `fixed`.

`r.shift` names a translation coefficient: evaluate densities and CDFs at
`x - shift`, and add the shift to quantiles and draws. Without `r.args`, the
shift coefficient is removed from the reference arguments. With `r.args`,
expressions explicitly determine the arguments. The translated
half families use internal generated functions taking `mu` directly; no shift map is needed.

README `fit_args` and golden JSON `fit_args` replay the same fit, preserving
explicit nulls. JSON represents infinite bounds as strings `"Inf"` and
`"-Inf"`; readers convert them to numeric bounds. No migration regenerates
the golden data, estimates, or log likelihoods.

Fitted objects retain `fixed` (held coefficients, used by degrees of freedom
and bootstrap replay), and carry `restricted` if returned by an adapter:
a named character vector from coefficient to `"lower"` or `"upper"`.
Print and summary display both.
`model_select` attaches `skipped`, a named character vector of families and
reasons for skipping missing required coefficients, to both return forms.

The conformance test checks adapter signatures, required diagnostics and each
holdable subset against the golden data or a declared reason. These checks
do not prove existence or global optimality on other samples.

## Support expressions and endpoint closure (R7a)

`support.lower` and `support.upper` accept numbers, `inf`/`-inf`, or quoted
R expressions in coefficient names. Supported operations are arithmetic,
comparisons, `if`, `min`, `max`, `floor`, `ceiling`, `log`, `sqrt`, `lgamma`,
`lbeta`, `dnorm` and `dt`; no assignment or arbitrary calls are accepted.
Examples: `lower: mu`, `upper: "if (xi < 0) mu - sigma/xi else Inf"`.
Expressions use original data coordinates, before `r.shift` is applied.

Coefficient-dependent continuous endpoints are closed (`closed: [true, true]`
when both depend on coefficients). Infinite bounds are never observations.
The density at a finite closed endpoint is the limit from inside. Optional
`endpoint_log_density: {lower: "expression", upper: "expression"}` declares
that log limit, allowing coefficient names and `x` (the endpoint), `pi`, and
`Inf`. Declare singular limits explicitly: a nearby density cannot distinguish
zero, a finite limit, and infinity reliably. Smooth undeclared limits use
linear extrapolation of two reference log densities just inside the endpoint.
CDFs and quantiles use the same resolved endpoints in both tails and log modes.
A constant `-Inf` declares zero density for every coefficient vector; the
strict layer then treats observations on that endpoint, when no free
coefficient moves it, as outside the support (`failure(invalid-input)`).

For discrete laws, declare the actual included lattice bounds. Truncated
Poisson retains the strict conditioning rule `a < x <= b`: its effective
closed lower endpoint is `max(0, floor(a)+1)` and upper is `floor(b)`. Closing
this lattice support does not add the excluded atom at `a`.

Generated metadata retains numeric envelope `bounds` for pre-fit validation
and backward-compatible object attributes, and `expressions`, `endpoint_closed`
and `endpoint_log_density` for evaluation at fitted coefficients. Internal
`univariateML_support(fit)` resolves the fitted support without changing the
construction of fit objects.

## Generated d/p/q/r

Assembly runs `bindings/r/scripts/codegen_dpqr.R` before Rcpp attribute
compilation. It writes R wrappers and Rcpp exports into `univariateML-r/`
for every family, using README coefficient names and order. The 14 families
with stats samplers use private `core_d<id>`, `core_p<id>` and `core_q<id>`
names to avoid masking R functions. Their `r.density` names `core_d<id>`;
`r.sampler` continues to name the stats sampler. `r.args` applies only to
sampling (hypergeometric maps `n` to `N - m`). The resolver applies `r.shift`
when declared. Random generators use R's
RNG through `src/rng_r.h`; an EMG R-host specialization in `src/rng_emg.h`
preserves its established normal/exponential primitive stream. Sample size
follows base R conventions. For a family
with a coefficient named `n`, sample size is named `nn`
to avoid duplicate R formals.

All generated d/p/q/r functions are internal, with required coefficients and no
coefficient defaults or roxygen topics. Use exported `dml`/`pml`/`qml`/`rml`
with a fitted or fixed object, or the exported list `ml_distributions` with
parameters. `bindings/r/R/ml_distributions.R` builds the list from the metadata;
a new family needs nothing extra. Family-specific evaluation facts belong in a short
`## d/p/q/r` prose section, rather than export metadata.

All-held fits and ordinary `dml` use the same generated internal C++ density.
`pml` and `qml` replace the density prefix; `rml` uses `r.sampler` explicitly.
No core sampler is generated for the 14 families retaining stats streams.
Their `core_` wrappers retain R math-function input checks and copy attributes
from the first longest numeric argument; factors, raw and complex inputs are
rejected before Rcpp coercion.

## Presentation metadata (TASK-101.6.4)

Each coefficient may have `symbol`, a single-quoted TeX symbol without math
fences, e.g. `symbol: '\mu'`. Symbols must be distinct within a family and
must not be `x` (the observation). They describe the declared parameterization,
not a change of coordinates. Related families use matching notation where their
parameterizations agree. API names and symbolic `log_density` remain unchanged.
The site substitutes symbols during TeX printing and in parameter tables/notices;
the numerical harness continues to use API names.

The optional catalog fields and symbols are accepted by the R loader but do not
enter R help. `references` remains a list of strings, including its order; the
key selection affects only the site. Bibliographic corrections and verified DOI
additions therefore reach R help through the existing reference pipeline.

A `limits` record may use `kind: nonexistence`, omit `model`, and name a
sample-dependent unbounded likelihood. Supply `when`, `detect`, `name`, and
`status` as usual. This records an R6 failure rather than inventing a limit law;
R help describes the non-existence directly. Use `when` and `detect` as clauses
without terminal punctuation. Existing records remain valid. `fixed` scopes
held coefficients; conditions must also state which coefficients remain free
when that determines non-existence. Numerical inability to certify a boundary
is not itself a proof of non-existence.

Optional `existence` states what is known about existence and uniqueness of
the MLE, for the site's "Existence and uniqueness" paragraph: `statement` (all
coefficients free first, then held cases), `reason` (the short argument, e.g.
strict concavity in natural parameters; cite where a proof is long), and
`uniqueness`: `proved`, `numerical` (only a search is available) or `unknown`.
Math in `$...$`, as in the prose. Limits and holds remain the machine-readable
record; `existence` does not replace them.

### Strict-layer keys under `existence`

Five optional keys, added after `reason`, record what the strict layer's
same-phenomenon rules (`dev/validation/fit-consistency.py`) need to know about
a family under its golden holds
([rule questions](../../../../dev/research/2026-11-14-strict-rule-questions.md),
adopted 2026-11-14). They are machine-readable; neither the site nor R help
shows them. `dev/validation/existence_keys.py` validates them (without
arguments it checks every dossier). Every value names its evidence: a proof
(say where), a high-precision computation or a numerical check (name the
script). A claim that has not been checked gets no value.

- `equivariance: {group, map, held, evidence}`. `group: affine` means that
  the law of $A + BX$ ($B > 0$) is again in the family; `power-scale` means
  the same for $AX^B$ ($A, B > 0$, positive support). `map` gives each moved
  coefficient of the image law as an expression in `A`, `B` and coefficient
  names (SymPy syntax, `**` for powers); unlisted coefficients are unchanged.
  Mapped coefficients must be free and carry no fit-domain restriction, so
  the map is a bijection of the fitting domain; `held` lists coefficients
  that must be held at the given values (`{min: 0}` for a power-scale map of
  a family with a threshold). `dev/validation/equivariance.py` checks the
  density identity symbolically where SymPy can, on the dossier's
  `log_density` at 35 digits and on `dpqr.hpp` in binary64 at 24 seeded
  points; `fit-consistency.py` repeats the binary64 check on every run.
- `collapse: {at, exponent, infimum, attained, evidence}`. Scale collapse at
  a value of multiplicity $k$ in a sample of size $n$ (`at: any`, or
  `at: minimum` for the sample minimum) gives a likelihood of order
  $\sigma^e$, with `exponent` $e$ an expression in `n`, `k` and coefficient
  names. `infimum` is $e^* = \inf e$ over the fitting domain, an expression in
  `n` and `k`; `attained` says whether a fitting-domain member attains it
  (`false`: only a limit does). On nonconstant data, $e^* < 0$ requires
  `nonexistence(unbounded)`, $e^* > 0$ forbids it, and $e^* = 0$ is critical:
  only refusals are forbidden.
- `two_point: {outcome, unique, evidence}` (requires `equivariance`): every
  sample of two distinct observations is an image of every other, so their
  outcome is a family constant. `unique` (estimates only) records whether the
  maximizer is unique.
- `min_n: {value, reason}`: samples with $2 \le n <$ `value` are not
  implemented and end in `failure(unsupported)`. A single observation is
  never below `min_n`; it ends like constant data. Declare it only where the
  outcome for the smaller sizes is open.
- `strict_exceptions: [{class, outcome, argument}]`: the outcome a dossier
  proves for a `fit-snapshot.py` class where the rules' default verdict does
  not decide it (a critical tie) or would wrongly forbid it (a maximizer with
  a public coefficient outside binary64). The fit must end in exactly this
  outcome.

Outcomes are written `estimate`, `limit`, `budget`, `nonexistence(<reason>)`
or `failure(<reason>)`, with the reasons of `core/outcome.hpp`.

### Site prose

The site shows `summary`, `existence`, the `when` and `detect` clauses of
`limits`, `holds` and `fit_domain` reasons, and the `## Details` prose to a
statistician who does not know the package (think of an MSc student). Write
those for that reader: full sentences, one idea per sentence, no chains of
colons and semicolons, coefficient symbols (`$\mu$`) rather than API names,
and no R or C++ idiom (`NULL`, `mlX(...)` calls, status names). State the
statistical fact instead: "with $\mu$ estimated, no MLE exists", not "NULL is
unsupported". `advice` is R-facing; the site shows it only under Usage.

## Family taxonomy (first version, 2026-10-31)

These presentation fields are required for the canonical catalog dossiers and
do not change R help or fitter behaviour. For compatibility, minimal codegen
clients may omit the entire taxonomy block; any supplied taxonomy requires
all five fields plus classification/reason and undergoes full validation.
Classification and its reason are populated for every family. Application and
prevalence assignments are editorial first-version judgements, not a usage survey.

- `group`: one value from `Pareto and Lomax`, `Poisson, binomial and negative binomial`, `beta and generalised beta`, `bounded continuous`, `discrete heavy-tailed`, `extreme value`, `finite sampling`, `gamma and Weibull`, `modified counts`, `normal and Student`, `normal convolutions`, `other positive`, `skewed and robust location-scale`, `counterexamples`.
- `construction`: a nonempty unique list from `base`, `compounding`, `discretisation`, `folding`, `generalisation`, `location-scale`, `modification`, `skewing`, `transformation`, `truncation`.
- `areas`: a nonempty unique list of at most three from `actuarial`, `counts and ecology`, `economics and income`, `extremes and environment`, `finance`, `measurement and errors`, `proportions`, `rank-frequency`, `reliability and survival`, `robust modelling`, `sampling and quality control`, `waiting times and queues`, `teaching`.
- `select: {default: false, reason: ...}` excludes a teaching example from the default R model selection list. It remains available by name. Do not use it for an unbounded likelihood: declare `holds`, which also covers the fits that do exist.
- `fit`: `{method, certified, note}`; method is `closed-form`, `scalar-solve`,
  `profile-search`, `multistart`, `integer-search`, `delegation`, or `convex-solve`.
  The last is a plan extension for the grouped-normal joint concave solve. This names
  the primary route; held subsets can use others. `certified` is a quoted string
  `yes`, `partial`, `no`, or `unknown`; YAML booleans are invalid. Use `unknown`
  only when the fitting evidence is genuinely absent. `note` states scope and evidence;
  certification is about fitting, not inference regularity or coverage.
  For sample-dependent restrictions within an implemented base fit, include
  `fit.sample_restrictions` with one `{held, condition}` per affected hold set.
  Use exact coefficient names (`[]` for all free) and state the supported
  or excluded samples in words. See [beta-binomial](bbinom/README.md).
  The [regime table](../../../../dev/REGIMES.md) displays these conditions.
  Use `holds` for a whole unsupported regime.
- `relations`: a map (empty `{}` allowed) with lists `special_case_of`, `transform_of`, `truncation_of` and/or
  `modification_of`, `convolution_of`, `mixture_of`, and/or `discretisation_of` (defined below). Ordinary one-parent edges have `family` (an existing different id) and `at`,
  mapping **every parent coefficient** to a numeric constant or pure arithmetic
  expression in child coefficient names. Neither display symbols nor undeclared
  variables are allowed. Example: exponential has
  `{family: gamma, at: {shape: 1, scale: 1/rate}}`.
  A transform additionally has `transform`: `log`, `logit`, `inverse`, `power`,
  `negate`, `abs`, `shift`, `exp`, `expit`, or `affine`. It means `T(X)` has the parent law. `power`
  requires a `power` expression (currently positive exponent and positive support);
  `shift` requires a `shift` expression and means `X - shift`. `abs` means
  the child is the absolute value of a full-real parent, summing both branches.
  Other transforms include the absolute Jacobian. Existing `limits` remain
  separate asymptotic claims; this check does not verify them.

A `closure_point` relation records an otherwise unnamed or external boundary law
that is not a reachable likelihood supremum: `{name, path, reachability: never,
reason}`. The reason must state the sample and held-parameter scope of the
non-reachability argument. This is distinct from a `limits` detection record.
The relation checker validates its structure, not its asymptotic claim.

`just relations` checks every declared density edge from `log_density`, including
mapped support bounds. Continuous endpoint inclusion is interpreted modulo
null sets; discrete endpoint inclusion must match exactly. Symbolic equality
is distinguished from numerical agreement (24 seeded interior samples, relative
log-density tolerance `2e-9`). Numerical checks are regression evidence, not proof.

Derived site tags: `support_tags` contains one of `real`, `positive`, `unit`,
`bounded`, `counts`, `finite-counts`, plus `dependent` when bounds reference
coefficients. Coefficient tags contain their count and distinct kinds.
Existence tags are additive: `escapes` for a named limit law, `restricted` for
any fit-domain restriction, `needs-held` for `no-mle` holds, `partial` for
`not-implemented` holds. `degenerate-only` applies when all nonexistence
records explicitly concern constant/all-zero/collapsed samples and none of the
other tags apply. `always` means no declared obstacle; it is a metadata
default, **not an existence theorem**. Unclassified unnamed failure records
are conservatively tagged `partial` rather than asserting `always`.

### Taxonomy round two (2026-10-31)

`normal convolutions` is an additional group for EMG and Bhattacharjee:
their independent-component construction is more informative than their
full-real support. Folding retains the parent family's primary group.
Groups are navigation choices and need not partition mathematical constructions.

Certification is assigned from the actual default and documented held fits:
`yes` requires closed forms or a unique solution with a monotone equation,
certified bracket, concavity argument or exhaustive bounded search for every
supported subset; `partial` identifies specific certified subsets or regions;
`no` means the nontrivial fitting routes remain numerical searches;
`unknown` is reserved for genuinely missing evidence. Unsupported subsets and
numerical precision limitations must be named. All-held density evaluation alone
does not justify `partial`. A converged local score is not a global certificate.
Each note cites a file and section; no tag establishes inference validity.

Additional density relations (the complete-map rule still applies):

- `truncation_of`: the child is the parent conditioned on the child's declared
  support. No extra bound fields are needed. Its density is the parent density
  divided by its mass on that support. Supports must have the same base measure;
  the conditioning support must be a nonempty subset. Integer bounds are the
  effective included lattice bounds, so strict lower truncation stays strict.
- `modification_of`: integer zero modification, with `type` equal to
  `zero-truncated`, `zero-modified`, or `zero-inflated`. If parent mass at zero
  is q, zero-truncated positive masses are f(k)/(1-q). Zero-modified additionally
  requires `mass`, an expression in child coefficients: zero has that mass p,
  positives have (1-p)f(k)/(1-q). Zero-inflated uses zero mass p+(1-p)q and
  positive masses (1-p)f(k). These formulas are checked at interior parameters;
  zero-denominator boundary extensions require separate family tests.
- An `abs` transform may have `shift`, meaning the child is shift + |parent|.
  Both inverse branches and the shifted support are checked. For example,
  hnorm maps to norm with mean=0, sd=sigma and shift=mu.

The checker integrates the mapped parent density on continuous truncation
supports and sums it on finite integer supports at 35-digit working precision.
Zero modifications use the mapped parent's zero mass and test both zero and
positive observations. The 24 seeded parameter neighbourhoods and `2e-9`
relative log-density tolerance provide regression evidence, not a global proof
or validated interval arithmetic. New edge types appear in both directions in
Related families and as declared-relation catalog facets.

### Construction edges and conditions (2026-10-31)

Any edge may have `when`, a scalar logical expression in child coefficients
using comparisons and `&&` / `||`. It restricts the identity, not the family
or fit domain. Verification accepts only valid child draws satisfying it;
24 accepted draws are required within 480 attempts. Empty or unreachable
conditions fail. The graph uses dotted lines and retains the condition in
its title. Maps admit pure `exp` and `expit` expressions as well as arithmetic.

- `convolution_of`: `components` contains exactly two `{family, at}` maps,
  `operation` is `sum` or `difference`, and optional `shift` defaults to zero.
  All components are independent: X = shift + A + B or shift + A - B.
  `family` repeats the first component id for compatibility with one-parent
  consumers; there is no top-level `at`. Both components must have the child's
  base measure. Every component coefficient must be mapped.
- `mixture_of`: `family` is the conditional parent, `at` its complete map,
  `mixed` names its one randomized coefficient, and `mixing` is a complete
  `{family, at}` map for a continuous mixing law. The reserved symbol `mix`
  may occur only in the `mixed` entry of the parent map. It is the random
  variate drawn from the mixing law, not necessarily the coefficient itself.
  Optional `shift` means X = shift + Y. For slash, Y given mix is
  Normal(mean=mu, sd=sigma/mix), with mix Uniform(0,1) and mixed=`sd`.
- `discretisation_of`: complete ordinary `family` and `at` map; X=floor(Y)
  for a continuous parent. The child's integer support must agree with the
  floor image. Its mass is the integral of the parent density over [k,k+1].
- `exp` and `expit` mean exp(X) and 1/(1+exp(-X)) have the parent law.
  `affine` requires `shift` and positive `scale`, meaning
  (X-shift)/scale has the parent law. Inverse images and absolute Jacobians
  are checked. Reverse log/exp and logit/expit arrows must not both be declared.

Construction checks use 35-digit mpmath direct quadrature or infinite discrete
summation, with 24 seeded accepted coefficient draws and relative log-density
tolerance `2e-8`. Existing edges retain `2e-9`. This is numerical regression
evidence, not a proof, tail-error certificate or interval integration. Domain,
map and support errors fail explicitly. Conditional parent maps are checked
at every mixing quadrature node. Graphs show each distinct component and
mixing family; repeated identical-family components remain one graph arrow
with both maps preserved in its title.

The immediate-edge check rejects special-case paths, a same-transform path
with special-case steps, and an analogous one-construction path for the three
new construction kinds. Conditional steps never establish an unconditional
redundancy. This conservative graph policy does not attempt symbolic implication
between conditions or general composition of multivariate constructions.

For mixtures, the checker additionally composes a child shift or special-case
map with one mixture and an optional parent special-case embedding. It compares
all composed parent coefficients, the mixing-family map and the total shift
symbolically. Thus Yule--Simon's shifted beta-geometric mixture is inherited
from its beta-negative-binomial relation, beta mixing of negative binomial,
and the geometric size-one member; no redundant direct mixture arrow is kept.

## Discrete quantile endpoints (TASK-134, 2026-10-31)

For an explicit finite design support, quantiles at lower-tail probability zero
and one return its nominal minimum and maximum, respectively, even when a
parameter makes one of those endpoints have zero mass. Upper-tail probabilities
reverse these endpoints; log probabilities use the identical rule. Interior
probabilities use the first computed crossing after a left-continuity fuzz: with
`e = 64 * DBL_EPSILON`, linear lower targets become `p*(1-e)` and upper targets
become `p*(1+e)` only when `1-p > 4*e`; log targets become `p*(1+e)` for lower
and `p*(1-e)` for upper (the lower multiplication is suppressed on overflow).
The adjustment acts on the supplied scale, as in R, and can cross multiple
atoms when their masses are smaller than its band; exact endpoints stay unchanged. Positive truncation has minimum one;
zero modification includes zero even at zero modification mass. An unbounded
law that collapses to finitely many atoms uses its actual last atom as maximum.

This keeps endpoint queries tied to the supplied design bounds and preserves
parameter continuity of those endpoint queries through collapse. It matches
R's `qbinom(c(0,1), 10, prob)` convention: both `prob = 0` and
`prob = 1` return the nominal endpoints zero and ten (checked in R 4.6.1). Interior
quantiles need not be continuous at an atomic probability jump. A nominal
endpoint is a quantile convention, not an assertion of positive endpoint mass.

An inclusive coefficient bound does not override the requirement that a
conditioning event have positive probability. The Poisson/binomial general-window kernels exclude
zero-probability conditioning events; their archived positive-truncation weak
limits are not public members. Their `zero="truncated"` routes separately include
those limits.

## Structured fit stops

The shared contract for adopting structured diagnostics in a fitter and its
bindings is [structured-stop-details.md](../../../../dev/design/structured-stop-details.md).
Status remains authoritative; candidate payloads never turn a stopped fit into
a successful estimate.

## Adding a distribution

The table describes a fitted family. For `stage: dpqr`, use the
[probability-only fields](#front-matter), `dpqr.hpp`, tests and truth
fixtures. The truth generator takes the simulation defaults until the
family has a golden sample. Skip the fitter and golden steps at this stage.

| file | what |
|---|---|
| `README.md` | front matter as above, plus prose |
| `mle.hpp` | `<id>_mle(span x, tol, maxit, ...)`, `<Id>Result`, `<Id>Status`; a `Cost` struct only when the fitter uses it |
| `dpqr.hpp` | d/p/q/r templates |
| `test.cpp` | doctest cases, globbed into `distribution_tests`; `#include "test_support.hpp"` for `load_distribution_golden(id)` and tolerances |
| `golden.json` | golden data and estimates, written by `just goldens` |
| `truth.py`, `truth.json` | high-precision d/p/q route and its table, written by `just dpqr-truth <id>`; checked by the truth `TEST_CASE` in `test.cpp` |
| `bindings/common/distributions/<id>/fit.hpp` | shared validation, core calls and outcome mapping for R and JavaScript |
| `bindings/r/distributions/<id>/adapter.cpp` | the Rcpp adapter `ml<id>_`, copied to `src/dist_<id>.cpp`; declare held coefficients and the controls in `r.control` (codegen checks) |
| `bindings/r/distributions/<id>/test.R` | testthat file, copied to `tests/testthat/test-dist-<id>.R` |

1. Create the folder (see [Lomax](lomax/README.md)). Include a new fitter's
   `distributions/<id>/mle.hpp` in `cppunivariate.hpp`.
2. For a new fitter, run `just goldens` to create the frozen sample, then
   `just golden-reference --write <id>` for the independent reference.
   Review the estimates and document any gaps in the reference.
3. Run `just dpqr-truth <id>` after the reference, since its estimates enter
   the truth fingerprint. Run `just quality <id>` for fitted families.
4. Update the [atlas or supplement](../../../../dev/research/existence-atlas/README.md)
   for eligible dossiers. Check the [diagnostic sweep](../../../../dev/validation/diagnostics.md)
   for the new fitter. Regenerate the package and capability records with
   `just regen` and refresh the R catalogue with `just readme-table`.
5. Run the [applicable checks](../../../../dev/COMPLETION.md#checks-for-a-change)
   and inspect the generated interfaces and test selections.

R metadata, wrappers and roxygen docs are generated from `README.md` (`just gen`).
Families that are not Hellinger-closed declare their `limits`. The full tier
of `test_conformance.R` checks adapter arguments, required diagnostics and
holdable subsets on golden data. Its evidence is limited to the tested samples.

## Modifiers

`modifiers` declares implementation coverage; it does not declare eligibility.
Zero eligibility follows integer support with literal lower bound zero and no
`truncation` or `modification` construction. `modifiers.zero_exception: true`
allows the declared lgser hurdle exception. Truncation is eligible everywhere.
An eligible absent configuration has status `not-implemented`.

```yaml
modifiers:
  zero:
    truncated: {status: implemented, certified: "yes", note: "conditional-mean bracket"}
    modified: {status: implemented, certified: "yes", note: "Bernoulli hurdle"}
    inflated: {status: implemented, certified: "partial", note: "mixture boundary comparison"}
  truncate:
    status: implemented
    certified: "yes"
    domain_bounded: "parent parameter domain"
    requires_held: [size]
  censor:
    right: {status: certified, requires_held: [b], requires_free: [a]}
```

Zero/truncate statuses are `implemented`, `not-implemented`, `no-mle`;
`certified` is a quoted `yes`, `partial`, `no`, or `unknown`. Censor schemes
`right`, `left`, `interval` have status `certified`, `local`, or
`not-implemented`. `requires_held` and `requires_free` constrain that capability;
other base holds carry through. `holds` may give structural exceptions and
`limits` uses the ordinary limit schema. `domain_bounded` states the allowed
coefficient domain after finite truncation. A declaration is an evidence claim,
not a substitute for the fitter's runtime status.

`modifier_replacement: true` identifies a base-tagged family whose declared
`relations.truncation_of` edge declares a modifier replacement. Retired families now use configured base-law endpoints. Other
retirements follow modification edges or truncation construction edges. General
identities such as geom as truncated discrete Laplace do not retire a base.
The generated configuration inventory and reduction map are
`dev/validation/capabilities.csv` and `family-reductions.csv`; regenerate with
`python3 dev/validation/modifier_capabilities.py` or `just gen`.

## Configured relation laws

An edge may declare `configuration` on its target and `source_configuration` on
its source. Each is a mapping with `zero` or a closed `truncate` window. The
private `kernel` key selects the retained symbolic law for relation validation;
it does not register a public family. `coefficient_map` preserves the full
coordinate map, including old endpoint coordinates, when `at` now contains only
base and atom coefficients. A self-edge requires at least one configuration.
The relation checker expands these laws only inside its symbolic validation
registry. In particular, size zero in positive-conditioned negative binomial
means the logarithmic boundary law; positive conditioning of geometric is its
unit shift; exponent zero in a finite zeta window is uniform; and a normal
window with infinite endpoints is the ordinary normal law.
