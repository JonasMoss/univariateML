# TASK-639 — Held exponential-family slices and grouped laws

2026-12-02 · branch `codex/asymp-held` · ideal mathematical MLE sequences

## Results

- **22 previously uncovered interior rows are now Lean results.** The
  restricted model has its own information, and the limit is in the free
  user coordinate, not the corresponding component of the unrestricted MLE.
- The existing fixed-size negative-binomial result remains valid. Free size
  is not an affine natural slice of a fixed-statistic exponential family.
- Discretized normal and both discretized-gamma held models have conditional
  concave-route MLE theorems. Five coverage rows are marked
  `lean-conditional`, not `lean`. The grouped-law moment and remainder
  hypotheses are still open. Separate concavity suffices for the two
  discretized-gamma held regimes, not the joint regime.

## A. Generic result

All the new exponential-family statements are in
[`Asymptotics/ExpFamily/Held/Basic.lean`](../../lean/Asymptotics/ExpFamily/Held/Basic.lean).

Under the existing `Asymptotics.ExpFamily.Model` contract, let F have
statistic T, open convex natural domain D, log partition K, and base
measure ρ. For a linear map A: ℝᵉ → ℝᵈ and offset b ∈ ℝᵈ, define:

- D_A = {u : b + Au ∈ D}.
- dρ_b(x) = exp(T(x)ᵀb) dρ(x).
- T_A = AᵀT.
- K_A(u) = K(b + Au).

The Lean statements are:

| Theorem / definition, namespace `Asymptotics.ExpFamily.Model` | Statement |
|---|---|
| `affineSlice` | Constructs a normalized Model with the tilted base, projected statistic, open convex preimage domain, and composed partition. |
| `affineSlice_law` | Its observation law at u equals the original law at b + Au. |
| `affineSlice_information` | For every direction h, the slice information quadratic form is the original information form at Ah. This is I_A = Aᵀ Cov(T) A, expressed without rectangular matrix conversions. |
| `affineSlice_minimal` | If the full model is minimal at b + Au and A is injective, the slice is minimal at u. |
| `affineSlice_mle_limit` | Every measurable sequence maximizing the sliced likelihood with probability tending to one is consistent and efficient at the interior truth. |
| `affineSlice_logDensity`, `affineSlice_mle_limit_original` | Original log density on the affine chart differs by the parameter-independent carrier Tᵀb; the same limit holds for maximizers of the original restricted criterion. |
| `affineSlice_mle_limit_reparam`, `affineSlice_mle_limit_reparam_ae` | Apply the existing change-of-coordinate theorem to the sliced model, with inverse and likelihood matching (pointwise or almost surely on the observations). Reported information is B⁻ᵀ I_A B⁻¹ for the invertible derivative B of the reported chart. |

The proof of minimality uses the positive-definite full quadratic form:
for h ≠ 0, injectivity gives Ah ≠ 0, hence
hᵀ I_A h = (Ah)ᵀ I (Ah) > 0. The normalization and equality
of laws use multiplication of with-density measures. The moment identities,
partition expansion and argmax/CLT argument are inherited from the existing
generic Model theorem, not assumed anew per slice.

### Bijections and reported coordinates

In the table below u denotes the scalar free **natural-chart** coordinate.
The final column names the theorem in `Asymptotics.ExpFamily.Held`
unless otherwise specified. All rows with a theorem in that namespace
are proved, without additional model-specific moment or expansion
hypotheses. Information is represented as a one-dimensional matrix, with
the inverse derivative congruence. If the user coordinate is g(u),
the limiting variance is g′(u₀)² / I_A(u₀).

| Family | Held | Affine? and chart | Reported free coordinate | Lean result |
| --- | --- | --- | --- | --- |
| norm | mean c | Yes, centered statistic (x−c, −(x−c)²), (0,u) | sd = (2u)⁻¹/² | `normal_heldMean_mle_limit` |
| norm | sd s | Yes, (u,1/(2s²)), centered at true mean c | mean = c+s²u | `normal_heldSd_mle_limit` |
| lnorm | meanlog | Same normal chart on log observations | sdlog = (2u)⁻¹/² | `lognormal_heldMean_mle_limit` |
| lnorm | sdlog | Same normal chart on log observations | meanlog = c+s²u | `lognormal_heldSd_mle_limit` |
| logitnorm | mu | Same normal chart on logit observations | sigma = (2u)⁻¹/² | `logitnorm_heldMean_mle_limit` |
| logitnorm | sigma | Same normal chart on logit observations | mu = c+s²u | `logitnorm_heldSd_mle_limit` |
| gamma | scale s (equiv. rate r=1/s) | Yes, (u,r) in shape/rate chart | shape = u | `gamma_first_mle_limit` |
| gamma | shape a | Yes, (a,u) | scale = 1/u; rate = u | `gamma_heldShape_scale_mle_limit`; `gamma_second_mle_limit` for rate |
| invgamma | alpha a | Yes, (a,u) for reciprocal observation | beta = u | `invgamma_second_mle_limit` |
| invgamma | beta b | Yes, (u,b) for reciprocal observation | alpha = u | `invgamma_first_mle_limit` |
| invgauss | mean m | Yes, (u/m²,u) in (λ/μ²,λ) | shape = u | `invGauss_heldMean_mle_limit` |
| invgauss | shape a | Yes, (u,a) | mean = √(a/u) | `invGauss_heldShape_mle_limit` |
| beta | shape1 a | Yes, (a,u) (carrier absorbs −1 offsets) | shape2 = u | `beta_second_mle_limit` |
| beta | shape2 b | Yes, (u,b) | shape1 = u | `beta_first_mle_limit` |
| naka | scale Ω | Yes, (u,u/Ω) in shape/rate chart of squared observation | shape = u | `naka_heldScale_mle_limit` |
| naka | shape a | Yes, (a,u) | scale = a/u | `naka_heldShape_mle_limit` |
| lgamma | ratelog r | Yes, (u,r) for log observation | shapelog = u | `lgamma_first_mle_limit` |
| lgamma | shapelog a | Yes, (a,u) for log observation | ratelog = u | `lgamma_second_mle_limit` |
| cmp | lambda l | Yes, (log l,u) for statistics (k,−log k!) | nu = u | `cmp_heldLambda_mle_limit` |
| cmp | nu v | Yes, (u,v) | lambda = exp u | `cmp_heldNu_mle_limit` |
| cmb | prob p, size N ≥ 2 | Yes, (log(p/(1−p)),u) for statistics (k, log binomial(N,k)) | nu = u | `cmb_heldProbSize_mle_limit` |
| cmb | nu v, size N ≥ 2 | Yes, (u,v) | prob = logistic(u) | `cmb_heldNuSize_mle_limit` |
| nbinom | size r > 0 | Yes; one-statistic family with natural parameter log(1−p) | prob = 1−exp u | existing `Asymptotics.ExpFamily.Nbinom.mle_limit` |
| nbinom | prob | No: varying size is not an affine slice of a fixed finite-dimensional natural-statistic chart | size | outside Part A |
| nbinom | all free | No: same obstruction | prob, size | outside Part A |
| cmb | size free | Discrete design, not an affine continuous slice | integer size and any free continuous coordinates | outside Part A |

For the uncentered normal statistic (x,x²), holding a mean c
gives θ₁ = −2c θ₂. In the existing centered chart used in Lean,
(x−c,−(x−c)²), this is simply first coordinate zero.
The other normal hold keeps the second coordinate constant.
None of the listed continuous, genuinely exponential-family slices is
curved. Naka at fixed scale and IG at fixed mean are rays, not curved
surfaces. Their chart equations are checked by Lean
(`nakaScaleSlice_chart`, `invGaussMeanSlice_chart`).

For the negative binomial with free size r, the term
log Γ(k+r) − log Γ(r) = Σ(j=0,…,k−1) log(r+j)
is not an affine function of a fixed finite vector of natural parameters
with statistics independent of r: consecutive differences as functions of
r give arbitrarily many independent functions log(r+j) (differentiate
and use distinct poles). With probability held the size loss instead has
strict concavity of the log likelihood when any positive count is present
(the second derivative is −Σ(j=0,…,k−1) (r+j)⁻²).
That route still needs local expansion, score and information proofs.
With both free use block Wald plus local arguments. The existing size-held
result requires no change.

### Information and likelihood matching

For each axis slice the information is the corresponding diagonal of
the *full information*, not the reciprocal of the corresponding
diagonal of the full *inverse* information. For Nakagami at fixed
scale and inverse Gaussian at fixed mean use the line directions
(1,1/Ω) and (1/m²,1), respectively, in the full quadratic form.
The scalar-coordinate derivatives used in the transfers include:

- Gamma scale: −1/u²; Nakagami scale: −a/u².
- Normal mean: s²; normal SD: derivative of (2u)⁻¹/².
- IG mean with shape fixed: −a / (2u²√(a/u)).
- CMP lambda: exp(u); CMB probability: exp(u)/(1+exp(u))².

The observation-transform results use the existing measurable
equivalences for log, logit, reciprocal, square and exponential data
maps. The density Jacobian is independent of the parameter and is
removed by the existing argmax equivalence. The inverse Gaussian
likelihood comparison is restricted to the positive support almost
surely. The source sample laws are explicitly sliced (and mapped in
the transformed cases), not unrestricted MLE samples assumed to have
held-coordinate estimates. The slice-law identity in the generic
module connects these to the original natural-model laws.

## B. Grouped normal and gamma

### Discretized normal

Source: [`Asymptotics/Families/DiscreteNormal.lean`](../../lean/Asymptotics/Families/DiscreteNormal.lean).

For (τ,η) = (μ/σ,1/σ), η > 0, the cell probability is the integral
of exp(−z²/2) from kη−τ to (k+1)η−τ, divided by its integral over ℝ.

The existence namespace `UnivariateML.Discrete3DNorm` **already**
proves `workingCellLog_strictConcave`, by the positive endpoint
information identity, not an imported Prékopa theorem. This is stronger
than required concavity. New `cellLog_eq` identifies the normalized
cell log probability; `affine_cellLog_concave` inherits concavity under
every affine chart A. The three relevant charts are:

| Regime | Map to (τ,η) |
|---|---|
| All free | identity |
| Mean c held | u ↦ (cu,u), u > 0 |
| SD s held | u ↦ (u,1/s), u ∈ ℝ |

All three fit the new `Asymptotics.DiscreteNormal.affine_mle_limit`
conditional theorem, which applies the existing concave argmax route
to the grouped law. It proves the working-coordinate limit given the
other fields of `RegularConcaveLikelihood`; it does **not** discharge
those fields or give the final reported-coordinate theorem.

Written identification check: the cumulative probability below integer
j is Φ(jη−τ). Equality of the laws implies equality of these affine
arguments for j=0,1, so τ and η are equal. For a direction
(v_τ,v_η), the derivative of the cumulative probability is
φ(jη−τ)(j v_η−v_τ). If every cell derivative vanishes, both cumulative
derivatives vanish, implying the direction is zero. This is the rank
argument to formalize, including the justified termwise summation.
Writing a=kη−τ and b=(k+1)η−τ, the normalized cell score in direction v is

    s_k(v) = [φ(b)((k+1)v_η−v_τ) − φ(a)(kv_η−v_τ)] / [Φ(b)−Φ(a)].

The covariance information is the sum of p_k s_k s_kᵀ. Free-coordinate
information on either held line is its pullback to that line.
For the joint reported map (μ,σ)=(τ/η,1/η), the Jacobian is

    [1/η   −τ/η²]
    [  0   −1/η²].

For mean held, use the derivative of reciprocal η;
for sd held, multiply the scaled mean by the fixed sd.

**Remaining formal obligations.** Show normalization/probability of the
counting-measure law, score measurability, projected score square
integrability and centering, positive-definite variance identity
(`ScoreMoments`), and for every h the stochastic sample-scale
quadratic expansion in the statement of `affine_mle_limit`.
A possible proof is differentiation under the cell sum, using the
normal tail and polynomial bounds on the first three local
log-cell derivatives, then a Taylor remainder and LLN. It must
justify domination uniformly on a neighborhood of the interior truth.
Finally instantiate the three charts, their rank and the reported
Jacobian. The written identification argument is not a substitute for
those checks.

### Discretized gamma

Source: [`Asymptotics/Families/DiscreteGamma.lean`](../../lean/Asymptotics/Families/DiscreteGamma.lean).

A stronger held-shape route than the proposed ordinary-rate concavity
is available. In log latent observation t and log rate u, the integrand
apart from a shape constant is exp(a(t+u)−exp(t+u)), log concave for
**all** a>0. The k=0 cell has an unbounded lower log endpoint, which is
legitimate. The existing `UnivariateML.Discrete3DGamma.logRate_strictConcave`
proves strict log-rate cell concavity without Prékopa. Thus no separate
shape-less-than-one obstruction survives in this coordinate. The proposed
ordinary-rate concavity for shape at least one is mathematically valid
by Prékopa but is not separately formalized here. In the held-rate
slice the previously proved
`UnivariateML.Discrete3DGamma.log_cell_shape_strictConcave` is available
as well, using contraction of the log-gamma variance on an interval.
Both prior results are reused unchanged via `import all`.

| Regime | Result / route |
|---|---|
| Shape held, a ≥ 1 | `logRateLogDensity_concave`, `heldShape_mle_limit` conditional in log-rate |
| Shape held, 0 < a < 1 | Same theorem; log-rate concavity does not require ordinary gamma density log concavity |
| Rate held, any positive shape free | `shapeLogDensity_concave`, `heldRate_mle_limit` conditional in original shape |
| Both free | No joint concavity proof supplied; use block Wald + local, with global separation of the atom/adjacent-cell escape paths |

The cell probability is the existing `cellProb a r k`, the difference
of two gamma CDF values in the unit-rate chart. The new law is its
counting-measure density. For a known shape, the cumulative probability
below cell j=1 is strictly increasing with rate, giving identification
and a nonzero derivative in log-rate. With rate held, gamma shapes
are strictly stochastically ordered (convolution with a positive-shape
gamma); score rank still needs a derivative argument, not merely strict
monotonicity. The variable-shape cell derivatives involve conditional
log latent observations and the digamma/trigamma functions.
For both held models the exact open obligations are the score
moments and pointwise expansion hypotheses in the two conditional
theorems, normalization of the counting law, and the rate chart transfer
r=exp(u) for held shape. The all-free case additionally needs global
Wald separation and a two-coordinate stochastic local expansion.

## Coverage changes and limitations

The map credits the 22 affine held rows as `lean` and the five grouped
held/joint rows with conditional concave theorems as `lean-conditional`
(three normal, two gamma). The joint dgamma and the free-size nbinom
routes are corrected without promoting status. No other coverage rows
are changed. This is ideal MLE asymptotics, not a theorem about numerical
fitters' output or eventual algorithmic certification.

No `sorry`, `admit`, `axiom`, or `native_decide` in new sources.
The grouped-law conditions listed above are explicitly unfinished,
rather than hidden in a claimed complete result.

## Validation

All iteration checks used the requested CPU reservation, niceness,
and `LEAN_NUM_THREADS=1`, with a single Lean check at a time.

| Module | Final individual check, wall seconds | Peak RSS, KB |
|---|---:|---:|
| Held/Basic | 4.58 | 1,819,260 |
| Families/DiscreteNormal | 3.13 | 1,926,364 |
| Families/DiscreteGamma | 1.61 | 1,922,180 |

Held/Basic was the slowest successful final individual check;
DiscreteNormal used the most memory. The largest failed individual
iteration took 34.85 s (missing a measurable-space binder). The final
aggregate build with the three imports temporarily inserted in the
import section of Asymptotics.lean completed successfully (8418 jobs),
9.90 s, peak RSS 1,713,152 KB (time's measured command).
Existing library lint warnings were replayed. The first aggregate
attempt failed because imports were appended after the public section;
the second placed them in the import header. All temporary imports were
removed; `git diff --exit-code Asymptotics.lean` passed.

No Mathlib rebuild, cache update, non-Lean build, git write or board edit.
