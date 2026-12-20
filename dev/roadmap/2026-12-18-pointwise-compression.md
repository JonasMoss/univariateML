# Compressing the pointwise asymptotics library

18 December 2026 · review of the Lean tree at `9d6ace19`

[Programme](2026-11-30-pointwise-asymptotics.md) · [Formalization plan](2026-12-14-pointwise-lean.md) ·
[Global map](../research/asymptotics-coverage/README.md) · [Common pointwise proofs](../research/asymptotics-coverage/pointwise-tools.md) ·
[Lean routes](../lean/Asymptotics/README.md)

**Status.** Four cleanup waves and a first layering move merged on 18
and 19 December 2026 (see [Progress](#progress)). The rest of the plan
is open.
Line counts marked *estimate* come from read-only sweeps of the tree
and are rough. Items marked *checked* were confirmed directly with
`diff`, `grep` or the import graph.

`dev/lean/Asymptotics` holds 2,611 files and about 556k lines. Of these,
`Families/` has 2,313 files and about 501k lines, and the general
directories about 55k. Families files import other Families files about
4,000 times and the general directories about 700 times. Much general
machinery has grown inside `Families/`.

## After the Tukey merge

The Tukey proofs merged at `001828eb` after this review. They add
19 modules to `Edge/`, `Convex/` and `Basic/`, and they changed what
remains. The [global map](../research/asymptotics-coverage/README.md)
now has 817 law rows with Lean-labelled evidence and 25 with written
evidence. Three changes bear on the plan below.

* [Edge/Joint](../lean/Asymptotics/Edge/Joint.lean) combines marginal
  weak limits of endpoint processes and a regular score into a product
  law when the one-observation mixed first moments decay. This is the
  product lemma of step 3. The older copies listed in section 2 can be
  rebased on it.
* [Edge/TwoEndpoint](../lean/Asymptotics/Edge/TwoEndpoint.lean) and
  [Convex/RandomDomain](../lean/Asymptotics/Convex/RandomDomain.lean)
  state a local experiment with constraints enforced in the chart before
  optimization. They are a first instance of step 5's "experiment before
  restriction".
* The dependency inversion got worse. Five of the new `Edge/` modules import
  `Endpoint/PowerBeta`: `FractionalLikelihood`, `FractionalLogTail`,
  `FractionalPair`, `PoissonContrast` and `RelativeClearance`.
  [Edge/WindowMarks](../lean/Asymptotics/Edge/WindowMarks.lean) does too.
  Step 1 is now the most urgent.

## 1. One shape for every pointwise result

Every estimator law in the [global map](../research/asymptotics-coverage/global.csv)
follows the same four steps.

$$
\text{confine (gap off a compact)}\;\Rightarrow\;\text{local experiment (rescaled log likelihood ratio process)}\;\Rightarrow\;\operatorname{argmax}\text{ over a cone or face}\;\Rightarrow\;\text{transfers}
$$

The transfers are held slices, reparametrization and reported coordinates.
The inventory uses five limit experiments. The row counts are regex
counts on `local_type` and `predicted_rate_and_limit` in
[coverage.csv](../research/asymptotics-coverage/coverage.csv) and serve
as orientation only.

| Limit experiment | Rows | Limit law | Exact selection |
|---|---:|---|---|
| Gaussian shift on $\mathbb R^d$ | ~400 | $N(0,J^{-1})$ | none |
| Gaussian shift on a cone $C$ | ~110 | $\Pi_C^J Z$, chi-bar-square likelihood ratio | Gaussian orthant probability |
| Poisson point process at an edge with exponent $\alpha$ | ~470 | order statistic, `poissonRoot`, or Gaussian at $\sqrt{n\log n}$ | contact probability |
| Gaussian process with nonquadratic drift (cusp, `Rateup`) | ~30 | argmax of fractional Brownian motion with drift at $n^{1/(1+2v)}$ | none |
| Lattice and leakage | ~35 | exact recovery, Poisson escape counts | none |

Mixed-rate laws are products of these: a fast endpoint coordinate
and a $\sqrt n$ nuisance.

## 2. Mathematical observations

**One exponent for both nonregular branches.** Let $\gamma$ be the
Hellinger exponent, $h^2(\theta,\theta+t)\asymp|t|^\gamma$. The rate is
$n^{1/\gamma}$ below two, $\sqrt{n\log n}$ at two and $\sqrt n$ above.
At an edge $\gamma=\alpha$. At a cusp of order $v$, $\gamma=1+2v$. Only the
type of limit experiment differs: support change gives a Poisson process
and a density singularity gives a Gaussian process. The edge critical
case $\alpha=2$ ([Edge/General](../lean/Asymptotics/Edge/General.lean) `critical_*`)
and the cusp critical case $v=\tfrac12$ (`Families/CuspCritical*`) are the
same $\gamma=2$ phenomenon with separate developments. Both probably reduce
to one Lindeberg theorem with a logarithmically growing truncated second
moment. *Not yet checked against the two proofs.*

**The edge regimes form the generalized central limit theorem.** The
inverse-distance score $\sum_i 1/D_i$ has tail index $\alpha$.

* For $\alpha<1$ the maximum dominates the sum, so the estimate is an order statistic.
* For $1<\alpha<2$ the score is in the $\alpha$-stable domain. `poissonRoot` is the root of its Poisson series representation.
* At $\alpha=2$ the limit is normal with $\sqrt{\log n}$ norming.
* For $\alpha>2$ the ordinary central limit theorem applies.

The library proves four regimes with four pipelines. One theorem with a
case split on $\alpha$ would cover them.

**Independence of fast and slow coordinates.** "Rare window independent
of the $\sqrt n$ score" is proved at least six times. "Zero cross-moment
implies a product limit" at $\alpha=2$ is proved three more times. All
of these instantiate one fact: the Gaussian and Poisson parts of an
infinitely divisible triangular-array limit are independent (Lévy–Itô).
Copies, *estimate*: `Threshold/JumpJoint.jump_score_joint`,
`GPDJointLimit.fixed_window_mixed_limit`, `Edge/General.window_mixed`,
`GEVOracle.endpoint_score_joint`, `TriangFaceMixed.face_window_mixed_limit`,
`TriangCharacteristic.joint_rowSum_of_cross`, `GPDCritical.critical_score_joint`
and `GEVCriticalMixed.critical_mixed_rows`. All of them reduce to
`RareWindowMixed.rare_window_mixed_bound` or a zero-covariance argument.

**Holds change the cone, not the experiment.** A hold restricts the limit
experiment to a slice before the argmax is taken. That is why rates and
face probabilities depend on the hold, as in EMG at normal truth. It also
explains the largest source of duplication. Each held, moving or free
regime re-runs its whole pipeline because the experiment is never stated
once before restriction. Examples, *checked by diff*:

* `ParetoScaleUnique` and `ParetoShapeUnique` shared about 83% of their lines.
* `ParetoScaleTransfer` and `ParetoShapeTransfer` also shared about 83%.
  Both pairs are now instances of `ParetoJointGlobal`.
* `Twopiece2HeldUniformRate` and `Twopiece2MovingUniformRate` differ by one quantifier and one constant.

**Exact selection always means the argmax lands on a face.** For a cone
this is a Gaussian orthant probability: $\tfrac12$ for one bound, and
$\tfrac14+\arctan(\sqrt3/2)/(2\pi)$ for the two-coordinate skew-t case.
The unit-edge contact probability tending to $\tfrac12$ is the half-space
case on a contact face. The three Face tracks (convex cone, one bound,
`ExactSelection`) state one theorem.

**The regular theory proves one theorem seven times.** Let $a_n$ near-maximize
$A_n$. Suppose that on a shrinking window
$$|A_n(h)-\langle S_n,h\rangle+\tfrac12h^\top Jh|\le\varepsilon(1+\lVert h\rVert^2),$$
and that the rescaled domain is locally a closed convex cone $C$. Then
$a_n-\Pi_C^J(J^{-1}S_n)\to0$ in probability. These are that statement with
a different remainder provider:

* `LocalLikelihood.mle_limit`
* `RegularConcaveLikelihood.mle_limit`
* `C1LocalLikelihood.mle_limit`
* `ShellLocalLikelihood.mle_limit`
* `MovingSupport.limit_of_local_comparison`
* `Face.tendsto_of_relative_growth`
* `score_bound_limit` and `OneBound`

`Chaining.relative_quadratic_comparison` (error $\varepsilon(\lVert a\rVert+\lVert a\rVert^2)$)
and `shell_quadratic_comparison` (error $\varepsilon(1+\lVert a\rVert^2)$)
are a literal pair. *Checked.* Both are now replaced by
`LocalLaw.comparison` in [Local/Law](../lean/Asymptotics/Local/Law.lean).

## 3. Duplication and misplacement

| Finding | Lines | Evidence |
|---|---:|---|
| Endpoint-plus-nuisance laws are proved by two designs (see the step 5 survey). The GEV critical files copy the fractional ones, and the GPD and GEV oracle machinery could give way to the GB2-clan design | ~1.5k copies; 5–8k for the migration | checked names; migration estimated |
| `Endpoint/PowerBeta` restates the window lemmas of `Edge/General` (`window_count_mass_limit`, `window_count_event_limit`, `bounded_window_sum_limit`, `fixed_window_crossing_limit`), and `Edge/General` imports `PowerBeta` | ~2.3k | checked names and import |
| Regime clones in Pareto, Twopiece, Sged, Gen and Tukey | 10–15% of those clusters | partly diffed |
| Poisson arrivals from exponential spacings are defined at least nine times, and the hard-edge versus positive-width winner argument is rebuilt about eight times | 5–10k | estimate |
| Chaining copies: `iid_normalized_{second,fourth,sixth}Moment_le`, `empiricalProcess_kolmogorov{_two,,_six}`, six shell and peeling local-likelihood structures | 3.5–4.5k | checked lemma names |
| Regular glue in families: `score_variance` is re-proved in 41 files although `ScoreMoments.of_projections` exists, and the information inverse is hand-rolled in 21 files although `Held/ProjectionCLT.op_inv_*` exists | 8–12k | estimate |
| General theory inside `Families/`: `FaceHessianCommon` (43 importers), `LocalRootDensityRatio`, `RelativeScoreLLN`, `Support*`, `LeftLayer*`, 30 files in namespace `Chaining` | 20–25k to move | estimate |
| `FiniteNear` (461 lines) and `NearLocalAnyDim` (484 lines) differ in 49 lines | ~0.45k | checked; merged into `Local/Near.lean` |
| `SupportEdgeSpacing` and `SupportEdgeSpacingAboveOne` differ in 54 lines, which split $\alpha\le1$ from $\alpha\ge1$ | ~0.3k | checked |
| Two argmax continuous-mapping developments that do not import each other: `Basic/{CompactWinner,WindowWinner,CompactLimit,...}` and `Families/Rateup*Argmax` | ~1.1k | checked imports |

**Inverted dependencies.** `Edge/General` imported `Endpoint/PowerBeta`
and `Endpoint/GPDJoint`. *Fixed:* the Poisson objects now live in
[Edge/Poisson](../lean/Asymptotics/Edge/Poisson.lean) and
[Edge/PoissonWindow](../lean/Asymptotics/Edge/PoissonWindow.lean), the rates
in [Edge/GaussianRates](../lean/Asymptotics/Edge/GaussianRates.lean), and
`Endpoint/PowerBeta` is an instance of `Edge/General`. No `Edge/` module
imports `Endpoint/PowerBeta` or a GPD file. As of 19 December 2026
(*checked*, `grep` of imports), no `Edge/` module imports `Endpoint/`
or `Families/`, and neither `Endpoint/UnitSpacing` nor `Confine/Slice`
imports a Families file.

**Unused modules.** `Geometry/MonotoneClosure`, `Monotone/JumpScale` and
`Basic/IIDMixingSum` are imported only by the root `Asymptotics.lean`
(*checked*). The [Lean README](../lean/Asymptotics/README.md) still
recommends `MonotoneClosure`. Per the sweep, `Endpoint/Complementarity`,
`BranchParity` and `ArrivalSums` have no importer either; `GEVTransfer`
had none and is deleted.

**The README routes do not match use.** The README lists the Concave,
WaldLocal and Reparam routes. The families mostly use
`LocalLikelihood` + `consistent_of_positive_excludes` + `Held`, in about
50 to 70 files (*estimate*), and that path is undocumented. `ReparametrizedLikelihood`
and `WaldCondition` each have one family user.

The sweep estimates that 20–30% of the tree, about 100–150k lines, is
removable glue or near copies. The irreducible family content is about
55–65% of the large clusters: density and score derivatives, information
formulas, KL gaps, signs of inward scores, and race and Poisson calculations.

## 4. Proposed order

1. **Layering.** Move the Poisson limit objects (`poissonLaw`, `poissonRoot`,
   `poisson_path_limit`) below `Edge/General`. Lift generic files out of
   `Families/` into `Local/`, `Face/`, `Edge/`, `Chaining/` and `Lattice/`.
   These are moves only, with no mathematical change.
2. **Delete duplicates.** Remove the PowerBeta window lemmas, merge the
   chaining copies into a moment-order parameter $p>d$, and merge
   `FiniteNear` with `NearLocalAnyDim`. Drop the unused modules or mark
   them as terminal.
3. **Add three shared theorems.** These are one argmax continuous mapping
   theorem with compact windows and report uniqueness, one Lévy–Itô product
   lemma for triangular arrays, and one Poisson arrival module with the
   hard-versus-soft winner theorem.
4. **Add one local-law theorem.** Use relative LAQ on a window, which gives
   the projected argmax. Keep three remainder providers: Hessian envelope,
   concavity and chaining. Add one restriction step that carries each
   certificate to an isometric slice.
5. **Add an `EndpointNuisanceModel`.** Revised after the
   [survey](#step-5-survey): delete the copies inside the GEV and GPD
   pipelines and move the shared critical toolkit to `Edge/`. A
   cross-family structure would close no open row.

### Step 5 survey

Read-only survey of 19 December 2026 of the GEV, GPD, PowerBeta, Unit and
triangular files and of the GB2 clan. Theorem names were checked by
`grep`.

**The original premise was wrong in three places.**

* PowerBeta has no nuisance. It is the scalar endpoint model and the
  instance of `Edge/General` that the others reuse.
* The triangular mode has no first-order condition: the likelihood is
  kinked in $c$ and the fitted mode is an observation. The proof
  replaces score and curvature by a CDF equation (`mode_count_bracket`,
  `mode_cdf_taylor`). The face regime, about 4.2k lines, is a
  two-dimensional Poisson argmax and not a product of an endpoint and a
  nuisance law. The triangular model is not an instance.
* The endpoint-plus-nuisance pipelines are GPD (4.4k lines), GEV (9.9k),
  their held variants (GEV held shape and chord 4.0k, GPD held scale and
  shape 6.8k) and the GB2 clan (Pareto, GenBeta, NSBeta, ParetoClan,
  about 16k).

**One log density.** In an endpoint chart, with $y=e-x$,

$$
\log f(x;e,\theta)=(\kappa(\theta)-1)\log y+c(\theta,e)+g(\theta,y).
$$

| Family | $\kappa$ | $c(\theta,e)$ | $g(\theta,y)$ |
|---|---|---|---|
| GPD | $\alpha$ | $\log\alpha-\alpha\log e$ | $0$ |
| GEV | $\alpha$ | $\log\alpha-\alpha\log a$ | $-(y/a)^\alpha$ |
| GB2 clan | $p_0p_1$ | | $-(p_1+q)\log(1+(y/s)^{p_0})$ |

The term $g$ is smooth in $y^\kappa$, not in $y$. For GEV
$\partial_y^2g\asymp y^{\alpha-2}$ is unbounded at the edge when
$\alpha<2$, with a favourable sign. So the model must assume a curvature
bound, not smoothness of $g$. When $\kappa$ depends on $\theta$, the cross
block carries $\kappa'(\theta)\sum_i y_i^{-1}$, which endpoint stationarity
controls.

**Two designs.**

* **A. Oracle plus hybrid localization (GPD, GEV).** An endpoint oracle
  with $\theta$ known and a nuisance oracle with $e$ known have a joint
  limit. A deterministic theorem (`GEV.hybrid_localization`,
  `GPDJoint.deterministic_mixed_endpoint_bound`) bounds the mixed-norm
  distance between the joint fit and the hybrid point. It uses box
  curvature $c(\sum_i y_i^{-2}p_1^2+n\lVert p_\theta\rVert^2)\le-\nabla^2\ell_n$,
  a hybrid score bound of order $\sqrt n/r_n$ and one near observation.
  It needs $\sqrt n/r_n\to0$ and so covers $1<\alpha\le2$ only, with a
  separate transfer per regime.
* **B. Concavity on a fixed ball plus a local root (GB2 clan).**
  `Edge/OneSidedCurvature` gives strict concavity on a deterministic ball
  with probability tending to one, because the endpoint curvature has
  mean $-\infty$. `Edge/CurvatureSelection.agreement` identifies the
  global fit with the local root, and `transfer` carries the local
  root's limit. The family supplies `ParetoJointGlobal.Inputs` (exterior
  box, envelope, sign of the nuisance curvature) and the local root
  limit. The global step is the same for every $\alpha>1$.

Design B is the template: the regime enters only through the local
experiment.

**Revised plan.**

1. *Done.* Delete what design A copies. The GEV critical lemmas
   (`*_below_three`, `*_above_one`, `critical_uniform_smooth_cross`) are
   gone: the originals now take the weaker shape bound $\beta\le3$, and
   `uniform_lineCurvature_mixed_of` and `hybrid_localization_of` hold the
   shared proofs with thin fractional and critical wrappers. The unused
   GPD Hessian lemmas, `GPDJoint.failure_tendsto_of_ae_eventually` (a copy
   of `Confine.nullEvent_failure`) and `Endpoint/GEVTransfer` are deleted.
   `critical_log_oracle_transfer` stays separate from
   `log_oracle_transfer`: the localization events differ (clearance plus a
   square law at a fixed radius, against a tight scaled minimum), and a
   shared statement would need about ten regime hypotheses.
2. *Done.* The $\alpha=2$ toolkit moved from `Endpoint/TriangFit` to
   [Edge/CriticalCurvature](../lean/Asymptotics/Edge/CriticalCurvature.lean)
   (namespace `Edge.Gaussian`): `fixed_curvature_cutoff`,
   `fixed_curvature_point`, `inverse_change`, `two_scale_inverse_change`,
   `secant_square_bound`, `inverse_linearization_point` and
   `remainder_sum_negligible`, the last now stated at `criticalRate`.
   `Triang.rowSum` is already an export of `Edge.Joint.rowSum`.
3. *Dropped.* A cross-family `EndpointNuisanceModel` in `Edge/` would
   close no row. All 88 `lean-local` rows of the
   [global map](../research/asymptotics-coverage/global.csv) have verdict
   `unbounded`: a free lower exponent permits a spike (54), a moving
   endpoint has its own shape free (27), and four more collapse. No global
   MLE exists there, and the local fit is the final statement. GPD and GEV
   avoid the spike by restricting $\xi\ge-1$. The global step of the GB2
   clan is already short (`ParetoJointGlobal.Inputs`, two instances), so
   lifting it compresses little.
4. *Optional.* Moving GPD and GEV from design A to design B would remove
   the oracle machinery (estimate 5–8k lines) but rewrites proved files.
   GEV already proves concavity on a fixed ball
   (`uniform_lineCurvature_mixed`), which is design B's input.

## Progress

Three waves of parallel jobs, each merged and built as one integration
pass. The full `lake build Asymptotics` passes after each wave. Net Lean
lines removed: about 9.4k in waves 1 and 2 (`f79eca93` to `def5b207`) and
3.7k in wave 3 (`def5b207` to `76eb5e8f`) and 3.1k in wave 4 (`ce342019`
onward). The Tukey proofs that merged in between are not counted.

* **Waves 1 and 2.** Chaining moment orders unified in `Chaining/Shell` and
  `Chaining/Moments`; `FiniteNear` and `NearLocalAnyDim` merged into
  `Local/Near`; the PowerBeta window lemmas deleted in favour of
  `Edge/General`; Pareto scale and shape clones made instances of
  `ParetoJointGlobal`; the Twopiece held and moving masks share
  `Twopiece2UniformPeel`; regular glue goes through
  `ScoreMoments.of_projections` and `Held/ProjectionCLT.op_inv_*`.
* **Wave 3.**
  * `Local/Law` holds one local-law theorem; the C1, peeling, shell,
    relative-score and moving-support routes are short instances.
  * `Face.ExactSelection.region_probability` is the one exact-selection
    theorem, and `Face.cone_law` is the cone local law; four `Face/Bound*`
    modules are gone.
  * `Argmax/Window` is the one argmax continuous mapping theorem;
    `Basic/CompactWinner` and `RateupCriticalLinearization` are gone.
  * One mixed-tail joint law and one rare-window limit
    (`RareWindowMixed.rare_window_mixed_limit`); `Edge/Joint` no longer
    imports an Endpoint module.
  * `Edge/Arrivals` is the canonical arrivals module.
  * Pareto threshold-only consistency and uniqueness, the GenBeta fits and
    the Sged kernel are instances of shared statements.

* **Wave 4.**
  * `MaximizesInProbability.near` in `Local/Near` replaces the inline
    exact-to-near and $1/n$-slack copies in the regular families.
  * `tendsto_of_relative_growth` is an instance of `LocalLaw`; the two
    one-bound score routes are one, in `Local/OneBound`.
  * `Edge/RareWindow` sits below `Threshold/JumpJoint`, so
    `jump_score_joint` is an instance; `Edge/WindowMixed` replaces the
    PowerBeta cut-error chain and the GEV oracle copy;
    `Endpoint/RareWindowMixed` and `Families/MovingSupportSlack` are gone.
  * `SmoothingWinner.Winner` covers six winner blocks; race laws share
    `arrivals_map` and `prefix_race_law`.
  * `Convex/BallGlobal` serves the GenBeta and Pareto-clan conditional fits;
    GED moments and identification are proved once in `Ged.lean`; the
    Rateup, cusp-shell and skew-normal pairs are merged.

The γ = 2 question in section 2 is settled: the edge and cusp critical
cases already share `bounded_row_scalar_clt`, so a common Lindeberg
theorem removes nothing. Only the window bound
$\int_a^\delta x^{-1}\,dx=\log(\delta/a)$ is shared, about 30–40 lines.

**Open follow-ups.** Each was found in a file outside the job that found it.

* Exact-to-near, $1/n$-slack and ball-exclusion copies remain in
  `SkewNormalInteriorLimit`, `TwoPieceNormal{Held,Limit}`, `C1Held`,
  `Ged/Sged{Regular,Shell,Cusp}Limit`; `zero_slack` is duplicated in
  `NSBetaBothGlobal`, `ParetoJointGlobal` and `GenBetaEndpointGlobal`.
* About 15 Families files repeat `consistent_of_positive_excludes (K:=D)`
  and can use `Held.consistent_of_separated`, which belongs in `Confine/Basic`.
* Race laws in `LeftGB2*`, `LeftPGWThresholdRaceJoint`, `LeftEW*` and
  `SgedThinLaw` can use `arrivals_map`, `prefix_race_law` and `split_joint`;
  `productSample` is copied in `SkewNormalJoint`, `SkewTHalfBulkLaw` and
  `SkellamJoint3`; `ThinEdge.clock` equals `OrderedArrivals.times`
  (about 200 users).
* `ParetoClanMixed`, `NSBetaMixedScores`, `GenBetaPoweredNuisance` and the
  fractional clearance files can call `Edge.Window`/`Edge.Joint` directly,
  after which the `SupportMixed` aliases can go.
* The comparison and `quadratic_growth` skeleton in `GPDLogMajorant`,
  `GPDSeamMajorant`, `GEVSeamComparison`, `GEVNegativeComparison`,
  `Frechet*`, `LocalRootConcave`, `DiscreteGammaLimit` and
  `NSBetaFractionalJoint` against `LocalLaw.comparison`.
* Near-clones: `GedShellLimit`/`SgedCuspLimit` (a bundled shell structure),
  `SgedPositiveReportedChart`/`SgedReportedChart`,
  `TukeyHeldJumpEndpoints`/`TukeyHeldLocationJump`,
  `StdAllFreeT2Support` (a fourth Student-t face), and the
  `LeftEMG*Confine` envelope against `EMGRegular`.
* Not mergeable as they stand: `Twopiece2HeldUniformLimit` and
  `Twopiece2MovingUniformLimit` (different deterministic cores), the
  convex-Gaussian route (sphere localization), and the score route of
  `Local/OneBound` (no near-minimality bound).
* Step 1 is done. On 19 December 2026, 39 generic files (about
  6k lines) moved out of `Families/` with no change to their content:
  chaining tools to `Chaining/`, the cusp experiment and rate tools to a
  new `Cusp/` (prefix dropped), `C1Held` and `RelativeScoreHeld` to
  `Held/C1` and `Held/RelativeScore`, `RelativeScoreLLN`,
  `C1RemainderCommon` and `LocalRootCommon` to `Local/`, and single files
  to `Lattice/`, `Face/` (`NIGIGAway` is now `Face/SignMargin`,
  `FacePeeling` is `Face/Peeling`) and `Confine/Concave`. Namespaces are
  unchanged. A second pass split the generic parts out of two family
  files: the uniform-LLN and Taylor lemmas of `GammaFaceGrowth` are now
  `Local/EmpiricalTaylor` (namespace `EmpiricalTaylor`), and
  `ExtendedMaximizes`, `ExtendedNearMaximizes` and `coe_sum_ereal` moved
  from the `Frechet` namespace to `Basic/ExtendedMaximizes` (namespace
  `Asymptotics`). That freed `FaceHessianCommon` (now `Face/Hessian`),
  `LeftFeasibleTaylor` (`Local/FeasibleTaylor`), `LocalRootExtended` and
  `LocalRootDensityRatio` (`Local/RootExtended`, `Local/RootDensityRatio`).
  `PairClosureInstances` stays: each theorem is one family's closure
  instance, and the generic part is already `Lattice/TwoPoint`. The
  Poisson limit objects were already in `Edge/Poisson`, below
  `Edge/General`. A third pass moved the real digamma `psi`,
  `analyticAt_Gamma`, `analyticAt_psi` and `logBeta_eq` from
  `TrGammaLocal` and `BetaPrimeLocal` to `Special/Digamma` (namespace
  `Special`), with a public `hasDerivAt_logGamma` replacing six private
  copies of $\frac{d}{da}\log\Gamma(a)=\psi(a)$. `pareto_eq` moved to
  `GB2LogLaw`, so `Edge/EndpointCurvature` no longer imports a family
  file. `OrderedArrivals` and `ArrivalSums` then moved from `Endpoint/`
  to `Edge/`, so no `Edge/` module imports `Endpoint/` or `Families/`
  (*checked*, `grep` of imports). The family-free support-edge files
  `SupportEdgeCommon`, `SupportEdgeSpacing` and
  `SupportFractionalInverseMoment` moved to `Edge/SupportCommon`,
  `Edge/SupportSpacing` and `Edge/InverseMoment` after dropping two
  unused `Endpoint/` imports, so `Endpoint/UnitSpacing` no longer imports
  a Families file. Last, seven general modules imported family files.
  `ExpFamily/{Gamma,Beta,InvGauss}` moved to `ExpFamily/Families/`,
  and `LogLocScale/LogLogistic` and `Lattice/PairExperiments3` to
  `Families/`; all five are single-family instances. Two files were
  split: the half-Cauchy, half-$t$ and Pareto II examples of
  `Threshold/JumpScaleLimits` are now `Families/JumpScaleExamples`, and
  the family instances of `ExpFamily/Held/Basic` (40 theorems) are now
  `ExpFamily/Families/Held`, leaving the affine-slice machinery in
  `Held/Basic`. The layering rule now holds: no module outside a
  `Families/` directory imports `Asymptotics.Families.*` (*checked*,
  `grep` of imports). Mathlib's `digamma` is complex-valued
  (`logDeriv Complex.Gamma`), so `Special.psi` stays.
* *Done:* the `SeamCompact` block of `BNBinomSeamLocal` (about 220
  lines) is gone. Its `mean_second_order_convex` was a verbatim copy of
  `Local/FeasibleTaylor.mean_second_order`, its `uniform_near_compact` is
  `FeasibleTaylor.uniform_near` at radius one, and its
  `profiled_lr_of_expansions` now lives in `Face/Hessian`, where
  `profiled_lr` is its corollary. `PrenticeNormalFace.local_joint_event`
  is now one application of `Face/Hessian.local_joint_event`.
* Step 5: the [survey](#step-5-survey) revised the plan. Items 1 and 2
  are done (`ebc90080` and the following commit), net about 1.3k lines;
  item 3 is dropped.
* Wave 5 (20 December 2026) scanned the 61k lines merged in `ce361964`
  for duplication and removed about 2.1k Lean lines (126 files, +2073
  -4164) in three commits:
  * Chaining and generic tools: order 10 rejoins the one moment-order
    chaining development (`TenthChaining`, `TenthMoment` and
    `PowerModulus` are gone), `normalized_mean_expansion` is the
    whole-space case of `normalized_mean_expansion_within`, `ReplaceLe`
    folds into `LindebergReplace`, `pair_small`/`pair_tight` live in
    `Basic/Limit`, `Face/SelectionChord.chord_bridge` is the $u=0$ case of
    `oblique_chord_bridge`, and `multivariateGaussian_map_inner` serves
    three vector-score files.
  * GB2 cubic and Huber windows: the Huber pipeline copied the GB2
    cube-root template. `CubicGaussian`, `CubicMovingKernel`,
    `nested_sections`, `drift_window` and `HuberHalfLine.window_law` are
    now shared by both.
  * GenBeta and density helpers: the approximate-maximizer chain lives in
    `LeftGammaJointFit` and `GenBetaSoftJoint` uses it, `Basic/Hellinger`
    holds the affinity lemmas, `Basic/DensityInterval` replaces 13 copies
    of the bounded-density interval bound, and
    `RateupCompactCusp.centered_functional_limit_of_fdd` serves Huber and
    Rateup.

  GB2Edge, GB2Normal, the GenBeta ridge and the Skew, Student and NSBeta
  files had no duplication worth removing. Remaining items, all layout only
  unless noted: 31 `Basic/` files (about 3k lines) are used only by
  `GenBetaRidge*` and several hold ridge constants, so they belong in
  `Families/`; generic `Huber*` files (`HuberTail{CLT,Functional,Vector}`,
  `HuberRare{Path,Score}`, `HuberProfileLimit`) and `HalfHolderModulus`
  belong in `Basic/` or `Chaining/`; small one-declaration files can be
  folded into their only importer; `strict_logGamma` is still copied in
  `Beta`, `Gamma` and `TrGamma` (a proof change). The
  `consistent_of_positive_excludes (K:=D)` follow-up above no longer
  matches any file.
* Hidden `sorry` (fixed in `c81aa0cd`). A `variable` line in
  `Local/RelativeScoreLLN` used the local notation `V`, and its `d`
  elaborated to `sorry` without an error. Five theorems
  (`LocalData.localExpansion`, `near_mle_limit`, and the
  `TwoPieceStudent` and `TukeyLambda` held limits) depended on `sorryAx`.
  Every full build since at least 18 December had printed 5 or 6
  "declaration uses `sorry`" warnings, while source greps found nothing.
  On 20 December the [audit](../lean/AsymptoticsAudit.lean) checked all
  57,504 theorems in 3,195 modules and found no axiom beyond `propext`,
  `Classical.choice` and `Quot.sound` (*checked*).

## Trigger to revisit

Start once the remaining pointwise proofs, Tukey included, have merged,
so that a refactor does not race open proof work. The Tukey proofs
merged at `001828eb`, so the trigger is met. Start with step 1, which
now also has to move the new `Edge/` imports of `Endpoint/PowerBeta`.

## Verification

* Every step keeps public theorem statements that the inventory cites,
  or updates the citations in [coverage.csv](../research/asymptotics-coverage/coverage.csv)
  and the written notes in the same commit.
* `python3 dev/research/asymptotics-coverage/global_map.py --check` and
  `python3 dev/tools/check_links.py` pass.
* The full Lean build passes with no "declaration uses `sorry`" warning
  in its log. The transitive axiom check
  ([`AsymptoticsAudit.lean`](../lean/AsymptoticsAudit.lean)) allows only
  `propext`, `Classical.choice` and `Quot.sound`, as in the
  [formalization plan](2026-12-14-pointwise-lean.md#common-proofs-after-the-first-transfer).
* Record the line and file counts before and after each step.
