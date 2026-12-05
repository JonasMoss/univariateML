module

public import PaperLib.Probability.EmpiricalProcess.Chaining
public import Mathlib.MeasureTheory.Function.LpSeminorm.Basic
public import Mathlib.MeasureTheory.Integral.Lebesgue.Basic
public import Mathlib.Topology.MetricSpace.CoveringNumbers

import PaperLib.Statistics.HighDimensional.SubgaussianProcess
import Mathlib.Analysis.Complex.ExponentialBounds
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic
import Mathlib.MeasureTheory.Integral.Layercake
import Mathlib.MeasureTheory.OuterMeasure.BorelCantelli

/-!
# Dudley's Metric Entropy Sample-Path Continuity and Sub-Gaussian Supremum Bounds

Extended-real metric entropy $\log N(\varepsilon, S, d) \in [0, \infty]$, extended Dudley entropy
integral $\int_{(0, R]} (\log N(\varepsilon, S, d))^{1/2}\,d\varepsilon$, Doob separability of
stochastic processes, and Dudley's sample-path uniform continuity theorem with uniform
sub-Gaussian tail, $L^p$ moment, and centered sub-Gaussian MGF supremum bounds on arbitrary
pseudometric spaces $(Z, d)$ (Dudley 1967, Buldygin--Kozachenko 1998, Ostrovsky 1999).

## Main declarations

- `ProbabilityTheory.metricEntropy`, `ProbabilityTheory.dudleyEntropyLinteg`,
  `ProbabilityTheory.coveringNumber_lt_top_of_dudleyEntropyLinteg_lt_top`,
  `ProbabilityTheory.totallyBounded_of_dudleyEntropyLinteg_lt_top`,
  `ProbabilityTheory.exists_finset_isCover_of_coveringNumber_lt_top`: junk-value-safe metric
  entropy, extended Dudley integral, total boundedness, and minimal finite internal nets.
- `ProbabilityTheory.IsSeparableProcess`, `ProbabilityTheory.isSeparableProcess_of_ae_continuous`,
  `ProbabilityTheory.IsSeparableProcess.ae_eq_forall_of_ae_eq_continuous`,
  `ProbabilityTheory.IsSeparableProcess.ae_continuous_of_ae_eq_continuous`: Doob separability and
  indistinguishability from continuous modifications.
- `ProbabilityTheory.dudleySupConst`, `ProbabilityTheory.dudleyLpConst`,
  `ProbabilityTheory.dudleyMGFConst`,
  `ProbabilityTheory.IsSubgaussianIncrementProcess.exists_continuous_modification_of_dudley`,
  `ProbabilityTheory.IsSubgaussianIncrementProcess.ae_continuous_and_bounds_of_isSeparableProcess`:
  uniformly continuous modification and uniform tail, $L^p$, and centered MGF supremum bounds.
- `ProbabilityTheory.dudleyEntropyLinteg_Icc_zero_one_lt_top`,
  `ProbabilityTheory.dudleyEntropyLinteg_nat_eq_top`,
  `ProbabilityTheory.exists_nontrivial_dudley_continuity_witness`: positive and negative witnesses.
-/

@[expose] public section
noncomputable section

open MeasureTheory Set Filter
open scoped BigOperators ENNReal NNReal ProbabilityTheory Topology

namespace ProbabilityTheory

/-! ### 1. Extended Metric Entropy and Dudley Entropy Integral -/

section MetricEntropy

variable {Z : Type*} [PseudoMetricSpace Z]

/-- Extended-real metric entropy $\log N(\varepsilon, S, d) \in [0, \infty]$, mapping infinite
covering numbers to `⊤` rather than truncating via `ENat.toNat`. -/
def metricEntropy (S : Set Z) (ε : ℝ) : ℝ≥0∞ :=
  match Metric.coveringNumber (Real.toNNReal ε) S with
  | ⊤ => ⊤
  | (n : ℕ) => ENNReal.ofReal (Real.log (n : ℝ))

/-- Definitional expansion of `metricEntropy`. -/
lemma metricEntropy_def (S : Set Z) (ε : ℝ) :
    metricEntropy S ε =
      match Metric.coveringNumber (Real.toNNReal ε) S with
      | ⊤ => ⊤
      | (n : ℕ) => ENNReal.ofReal (Real.log (n : ℝ)) := rfl

/-- `metricEntropy S ε` equals `⊤` if and only if the internal covering number is `⊤`. -/
@[simp, grind =]
theorem metricEntropy_eq_top_iff (S : Set Z) (ε : ℝ) :
    metricEntropy S ε = ⊤ ↔ Metric.coveringNumber (Real.toNNReal ε) S = ⊤ := by
  rw [metricEntropy_def]
  cases Metric.coveringNumber (Real.toNNReal ε) S with
  | top => exact ⟨fun _ ↦ rfl, fun _ ↦ rfl⟩
  | coe n => simp [ENNReal.ofReal_ne_top]

/-- Formula for `metricEntropy` when the internal covering number is finite. -/
theorem metricEntropy_eq_ofReal_log {S : Set Z} {ε : ℝ}
    (h : Metric.coveringNumber (Real.toNNReal ε) S ≠ ⊤) :
    metricEntropy S ε =
      ENNReal.ofReal (Real.log ((Metric.coveringNumber (Real.toNNReal ε) S).toNat : ℝ)) := by
  rw [metricEntropy_def]
  cases hc : Metric.coveringNumber (Real.toNNReal ε) S with
  | top => exact False.elim (h hc)
  | coe n => rfl

/-- `metricEntropy S` is antitone in the scale parameter $\varepsilon \in \mathbb{R}$. -/
theorem metricEntropy_antitone (S : Set Z) : Antitone (metricEntropy S) := by
  intro ε₁ ε₂ hle
  have hcov := Metric.coveringNumber_anti (A := S) (Real.toNNReal_mono hle)
  rw [metricEntropy_def, metricEntropy_def]
  cases h₁ : Metric.coveringNumber (Real.toNNReal ε₁) S with
  | top => exact le_top
  | coe n₁ =>
    cases h₂ : Metric.coveringNumber (Real.toNNReal ε₂) S with
    | top =>
      rw [h₁, h₂] at hcov; exact False.elim (ENat.natCast_ne_top n₁ (top_le_iff.mp hcov))
    | coe n₂ =>
      rw [h₁, h₂] at hcov
      have hn : n₂ ≤ n₁ := Nat.cast_le.mp hcov
      rcases Nat.eq_zero_or_pos n₂ with rfl | hn₂
      · simp
      · exact ENNReal.ofReal_le_ofReal
          (Real.log_le_log (by exact_mod_cast hn₂) (by exact_mod_cast hn))

/-- `metricEntropy S` is Borel measurable as an antitone function $\mathbb{R} \to [0, \infty]$. -/
theorem measurable_metricEntropy (S : Set Z) : Measurable (metricEntropy S) :=
  (metricEntropy_antitone S).measurable

/-- The metric entropy of the empty set vanishes at every scale. -/
@[simp, grind =]
theorem metricEntropy_empty (ε : ℝ) : metricEntropy (∅ : Set Z) ε = 0 := by
  rw [metricEntropy_def, Metric.coveringNumber_empty]
  change ENNReal.ofReal (Real.log ((0 : ℕ) : ℝ)) = 0; simp

/-- Extended Lebesgue Dudley metric entropy integral
$\int_{(0, R]} (\log N(\varepsilon, S, d))^{1/2} \, d\varepsilon \in [0, \infty]$. -/
def dudleyEntropyLinteg (S : Set Z) (R : ℝ) : ℝ≥0∞ :=
  ∫⁻ ε in Set.Ioc 0 R, (metricEntropy S ε) ^ (1 / 2 : ℝ)

/-- Definitional expansion of `dudleyEntropyLinteg`. -/
lemma dudleyEntropyLinteg_def (S : Set Z) (R : ℝ) :
    dudleyEntropyLinteg S R = ∫⁻ ε in Set.Ioc 0 R, (metricEntropy S ε) ^ (1 / 2 : ℝ) := rfl

/-- Monotonicity of `dudleyEntropyLinteg` in the upper integration limit $R$. -/
theorem dudleyEntropyLinteg_mono_right (S : Set Z) {R₁ R₂ : ℝ} (h : R₁ ≤ R₂) :
    dudleyEntropyLinteg S R₁ ≤ dudleyEntropyLinteg S R₂ :=
  lintegral_mono_set (Set.Ioc_subset_Ioc_right h)

/-- `dudleyEntropyLinteg` of the empty set is zero. -/
@[simp, grind =]
theorem dudleyEntropyLinteg_empty (R : ℝ) : dudleyEntropyLinteg (∅ : Set Z) R = 0 := by
  simp [dudleyEntropyLinteg_def]

/-- `dudleyEntropyLinteg S R` vanishes when $R \le 0$. -/
@[simp]
theorem dudleyEntropyLinteg_of_nonpos (S : Set Z) {R : ℝ} (hR : R ≤ 0) :
    dudleyEntropyLinteg S R = 0 := by
  rw [dudleyEntropyLinteg_def, Set.Ioc_eq_empty (not_lt.mpr hR), Measure.restrict_empty,
    lintegral_zero_measure]

/-- Finiteness of `dudleyEntropyLinteg S R` for some $R > 0$ forces finite internal covering
numbers at every strictly positive radius $\varepsilon > 0$. -/
theorem coveringNumber_lt_top_of_dudleyEntropyLinteg_lt_top {S : Set Z} {R : ℝ} (hR : 0 < R)
    (hE : dudleyEntropyLinteg S R < ⊤) :
    ∀ ε : ℝ≥0, 0 < ε → Metric.coveringNumber ε S < ⊤ := by
  intro ε hε; by_contra htop; rw [not_lt, top_le_iff] at htop
  let δ : ℝ := min (ε : ℝ) R
  have hδ : 0 < δ := lt_min (by exact_mod_cast hε) hR
  have hval : ∀ t ∈ Set.Ioc 0 δ, (metricEntropy S t) ^ (1 / 2 : ℝ) = ⊤ := fun t ht ↦ by
    have hle : Real.toNNReal t ≤ ε := by
      rw [← NNReal.coe_le_coe, Real.coe_toNNReal t ht.1.le]; exact ht.2.trans (min_le_left _ _)
    rw [(metricEntropy_eq_top_iff S t).mpr (top_le_iff.mp (htop ▸ Metric.coveringNumber_anti hle)),
      ENNReal.top_rpow_of_pos (by norm_num)]
  exact hE.not_ge <| calc
    (⊤ : ℝ≥0∞) = ⊤ * volume (Set.Ioc 0 δ) := by
      rw [Real.volume_Ioc, sub_zero, ENNReal.top_mul (ENNReal.ofReal_pos.mpr hδ).ne']
    _ = ∫⁻ _ in Set.Ioc 0 δ, (⊤ : ℝ≥0∞) := by rw [setLIntegral_const]
    _ = ∫⁻ t in Set.Ioc 0 δ, (metricEntropy S t) ^ (1 / 2 : ℝ) :=
      setLIntegral_congr_fun measurableSet_Ioc fun t ht ↦ (hval t ht).symm
    _ ≤ dudleyEntropyLinteg S R := lintegral_mono_set (Set.Ioc_subset_Ioc_right (min_le_right _ _))

/-- Finiteness of `dudleyEntropyLinteg S R` for some $R > 0$ implies that $S$ is totally bounded. -/
theorem totallyBounded_of_dudleyEntropyLinteg_lt_top {S : Set Z} {R : ℝ} (hR : 0 < R)
    (hE : dudleyEntropyLinteg S R < ⊤) : TotallyBounded S := by
  rw [Metric.totallyBounded_iff]; intro ε hε
  let r : ℝ≥0 := Real.toNNReal (ε / 2)
  have hcov : Metric.coveringNumber r S ≠ ⊤ :=
    (coveringNumber_lt_top_of_dudleyEntropyLinteg_lt_top hR hE r
      (Real.toNNReal_pos.mpr (half_pos hε))).ne
  refine ⟨Metric.minimalCover r S, Metric.finite_minimalCover, fun x hx ↦ ?_⟩
  obtain ⟨c, hc, hxc⟩ :=
    Set.mem_iUnion₂.mp ((Metric.isCover_minimalCover hcov).subset_iUnion_closedBall hx)
  refine Set.mem_iUnion₂.mpr ⟨c, hc, Metric.mem_ball.mpr ?_⟩
  have hdist : dist x c ≤ (r : ℝ) := Metric.mem_closedBall.mp hxc
  rw [Real.coe_toNNReal _ (half_pos hε).le] at hdist; linarith

/-- Extracts a minimal finite internal $\varepsilon$-net `T : Finset Z` of a nonempty set $S$
whenever `Metric.coveringNumber ε S < ⊤`. -/
theorem exists_finset_isCover_of_coveringNumber_lt_top {S : Set Z} (hS : S.Nonempty)
    {ε : ℝ≥0} (hcov : Metric.coveringNumber ε S < ⊤) :
    ∃ T : Finset Z, T.Nonempty ∧ (T : Set Z) ⊆ S ∧
      T.card = (Metric.coveringNumber ε S).toNat ∧
      S ⊆ ⋃ x ∈ T, Metric.closedBall x (ε : ℝ) := by
  classical
  let T : Finset Z := (Metric.finite_minimalCover (ε := ε) (A := S)).toFinset
  have hT_coe : (T : Set Z) = Metric.minimalCover ε S := Set.Finite.coe_toFinset _
  have hcover : Metric.IsCover ε S (T : Set Z) := hT_coe ▸ Metric.isCover_minimalCover hcov.ne
  have hT_card : T.card = (Metric.coveringNumber ε S).toNat := by
    have henc := Metric.encard_minimalCover hcov.ne
    rw [← hT_coe, Set.encard_coe_eq_coe_finsetCard] at henc
    exact (ENat.toNat_natCast T.card).symm.trans (congrArg ENat.toNat henc)
  refine ⟨T, Finset.coe_nonempty.mp (hcover.nonempty hS),
    hT_coe.trans_subset Metric.minimalCover_subset, hT_card, fun x hx ↦ ?_⟩
  obtain ⟨c, hc, hxc⟩ := Set.mem_iUnion₂.mp (hcover.subset_iUnion_closedBall hx)
  exact Set.mem_iUnion₂.mpr ⟨c, Finset.mem_coe.mp hc, hxc⟩

end MetricEntropy

/-! ### 2. Doob Separability of Stochastic Processes -/

section SeparableProcess

variable {Z Ω : Type*} [TopologicalSpace Z] [MeasurableSpace Ω]

/-- Doob separability of a real-valued stochastic process $(X_z)_{z \in Z}$ on $(\Omega, \mu)$:
there exists a countable dense subset $D \subseteq Z$ such that almost every sample path has
$X_z(\omega) \in \overline{X_\cdot(\omega)(D \cap U)}$ for every $z \in Z$ and every neighborhood
$U \in \mathcal{N}(z)$. -/
def IsSeparableProcess (X : Z → Ω → ℝ) (μ : Measure Ω) : Prop :=
  ∃ D : Set Z, D.Countable ∧ Dense D ∧
    ∀ᵐ ω ∂μ, ∀ z : Z, ∀ U ∈ 𝓝 z, X z ω ∈ closure ((fun y ↦ X y ω) '' (D ∩ U))

/-- Definitional expansion of `IsSeparableProcess`. -/
lemma isSeparableProcess_def (X : Z → Ω → ℝ) (μ : Measure Ω) :
    IsSeparableProcess X μ =
      (∃ D : Set Z, D.Countable ∧ Dense D ∧
        ∀ᵐ ω ∂μ, ∀ z : Z, ∀ U ∈ 𝓝 z, X z ω ∈ closure ((fun y ↦ X y ω) '' (D ∩ U))) := rfl

/-- Equivalence characterization of `IsSeparableProcess`. -/
@[simp, grind =]
theorem isSeparableProcess_iff {X : Z → Ω → ℝ} {μ : Measure Ω} :
    IsSeparableProcess X μ ↔
      ∃ D : Set Z, D.Countable ∧ Dense D ∧
        ∀ᵐ ω ∂μ, ∀ z : Z, ∀ U ∈ 𝓝 z, X z ω ∈ closure ((fun y ↦ X y ω) '' (D ∩ U)) := Iff.rfl

/-- Every almost-surely continuous process on a separable topological space is Doob separable. -/
theorem isSeparableProcess_of_ae_continuous [TopologicalSpace.SeparableSpace Z]
    {X : Z → Ω → ℝ} {μ : Measure Ω} (hcont : ∀ᵐ ω ∂μ, Continuous (fun z ↦ X z ω)) :
    IsSeparableProcess X μ := by
  obtain ⟨D, hD_count, hD_dense⟩ := TopologicalSpace.exists_countable_dense Z
  refine ⟨D, hD_count, hD_dense, ?_⟩
  filter_upwards [hcont] with ω hω z U hU
  rw [mem_closure_iff]; intro V hV hXzV
  obtain ⟨W, hW_sub, hW_open, hzW⟩ := mem_nhds_iff.mp
    (Filter.inter_mem hU (hω.continuousAt.preimage_mem_nhds (hV.mem_nhds hXzV)))
  obtain ⟨y, hyW, hyD⟩ := hD_dense.inter_open_nonempty W hW_open ⟨z, hzW⟩
  exact ⟨X y ω, (hW_sub hyW).2, ⟨y, ⟨hyD, (hW_sub hyW).1⟩, rfl⟩⟩

/-- Indistinguishability from a continuous modification: if `X` is Doob separable, `Y` is a
modification of `X`, and `Y` has almost surely continuous sample paths, then `X` and `Y` agree
simultaneously at all `z : Z` for almost every `ω`. -/
theorem IsSeparableProcess.ae_eq_forall_of_ae_eq_continuous {X Y : Z → Ω → ℝ} {μ : Measure Ω}
    (hX : IsSeparableProcess X μ) (hXY : ∀ z : Z, X z =ᵐ[μ] Y z)
    (hY : ∀ᵐ ω ∂μ, Continuous (fun z ↦ Y z ω)) :
    ∀ᵐ ω ∂μ, ∀ z : Z, X z ω = Y z ω := by
  obtain ⟨D, hD_count, _, hD_sep⟩ := hX
  have hae_D : ∀ᵐ ω ∂μ, ∀ y ∈ D, X y ω = Y y ω := (ae_ball_iff hD_count).mpr fun y _ ↦ hXY y
  filter_upwards [hD_sep, hae_D, hY] with ω hsep hEqD hcont z
  by_contra hne
  let r : ℝ := dist (X z ω) (Y z ω) / 2
  have hr : 0 < r := half_pos (dist_pos.mpr hne)
  have hU : (fun y ↦ Y y ω) ⁻¹' Metric.ball (Y z ω) r ∈ 𝓝 z :=
    hcont.continuousAt.preimage_mem_nhds (Metric.ball_mem_nhds _ hr)
  obtain ⟨_, hv_ball, y, ⟨hyD, hyU⟩, rfl⟩ :=
    mem_closure_iff.mp (hsep z _ hU) (Metric.ball (X z ω) r) Metric.isOpen_ball
      (Metric.mem_ball_self hr)
  have h1 : dist (X z ω) (X y ω) < r := by simpa [dist_comm] using Metric.mem_ball.mp hv_ball
  have h2 : dist (X y ω) (Y z ω) < r := by rw [hEqD y hyD]; exact Metric.mem_ball.mp hyU
  linarith [dist_triangle (X z ω) (X y ω) (Y z ω),
    show 2 * r = dist (X z ω) (Y z ω) by dsimp only [r]; ring]

/-- A Doob separable process admitting a continuous modification has almost surely continuous sample
paths itself. -/
theorem IsSeparableProcess.ae_continuous_of_ae_eq_continuous {X Y : Z → Ω → ℝ} {μ : Measure Ω}
    (hX : IsSeparableProcess X μ) (hXY : ∀ z : Z, X z =ᵐ[μ] Y z)
    (hY : ∀ᵐ ω ∂μ, Continuous (fun z ↦ Y z ω)) :
    ∀ᵐ ω ∂μ, Continuous (fun z ↦ X z ω) := by
  filter_upwards [hX.ae_eq_forall_of_ae_eq_continuous hXY hY, hY] with ω hEq hcont
  simpa [show (fun z ↦ X z ω) = (fun z ↦ Y z ω) from funext hEq] using hcont

end SeparableProcess

/-! ### 3. Sub-Gaussian Tail to $L^p$ and Centered MGF Conversion -/

section SubgaussianTailConversion

private lemma exp_le_one_add_add_sq_mul_exp_abs (x : ℝ) :
    Real.exp x ≤ 1 + x + 4 * x ^ 2 * Real.exp |x| := by
  rcases le_or_gt x (1 / 2) with hx | hx
  · have hmul : (1 - x) * Real.exp x ≤ 1 := by
      have h := mul_le_mul_of_nonneg_right (Real.add_one_le_exp (-x)) (Real.exp_pos x).le
      rw [Real.exp_neg, inv_mul_cancel₀ (Real.exp_pos x).ne'] at h; linarith
    have hpoly : Real.exp x ≤ 1 + x + 2 * x ^ 2 :=
      le_of_mul_le_mul_left (by nlinarith [sq_nonneg x]) (by linarith : 0 < 1 - x)
    linarith [show 2 * x ^ 2 ≤ 4 * x ^ 2 * Real.exp |x| by
      nlinarith [sq_nonneg x, Real.one_le_exp (abs_nonneg x)]]
  · rw [abs_of_pos (by linarith)]
    nlinarith [Real.exp_pos x, show (1 : ℝ) ≤ 4 * x ^ 2 by nlinarith]

private lemma sq_le_two_mul_exp {u : ℝ} (hu : 0 ≤ u) : u ^ 2 ≤ 2 * Real.exp u := by
  have h := Real.sum_le_exp_of_nonneg hu 3
  simp [Finset.sum_range_succ, Nat.factorial] at h; linarith

private lemma tail_max_sub_le {Ω : Type*} [MeasurableSpace Ω] {μ : Measure Ω}
    [IsProbabilityMeasure μ] {Y : Ω → ℝ} {K : ℝ} (hK : 0 < K)
    (htail : ∀ u : ℝ, 0 ≤ u → μ.real {ω | K * (1 + u) ≤ Y ω} ≤ 4 * Real.exp (-u ^ 2 / 2))
    {t : ℝ} (ht : 0 < t) :
    μ {ω | t ≤ max (Y ω - K) 0} ≤ ENNReal.ofReal (4 * Real.exp (-(t / K) ^ 2 / 2)) := by
  have heq : K * (1 + t / K) = K + t := by field_simp [hK.ne']
  have hset : {ω | t ≤ max (Y ω - K) 0} = {ω | K * (1 + t / K) ≤ Y ω} := by
    ext ω; simp only [Set.mem_ofPred_eq, le_max_iff]
    exact ⟨fun h ↦ h.elim (fun _ ↦ by linarith) (fun _ ↦ by linarith), fun _ ↦ Or.inl (by linarith)⟩
  rw [hset, ← ENNReal.ofReal_toReal (measure_ne_top μ _)]
  exact ENNReal.ofReal_le_ofReal (htail (t / K) (div_nonneg ht.le hK.le))

private lemma eLpNorm_le_of_subgaussian_tail {Ω : Type*} [MeasurableSpace Ω] {μ : Measure Ω}
    [IsProbabilityMeasure μ] {Y : Ω → ℝ} (hY_meas : Measurable Y) (hY_nn : ∀ ω, 0 ≤ Y ω)
    {K : ℝ} (hK : 0 < K)
    (htail : ∀ u : ℝ, 0 ≤ u → μ.real {ω | K * (1 + u) ≤ Y ω} ≤ 4 * Real.exp (-u ^ 2 / 2))
    {p : ℝ} (hp : 1 ≤ p) :
    eLpNorm Y (ENNReal.ofReal p) μ ≤ ENNReal.ofReal (17 * K * √p) := by
  have hp_pos : 0 < p := zero_lt_one.trans_le hp
  let W : Ω → ℝ := fun ω ↦ max (Y ω - K) 0
  have hW_meas : Measurable W := (hY_meas.sub measurable_const).max measurable_const
  have hW_nn : ∀ ω, 0 ≤ W ω := fun ω ↦ le_max_right _ _
  let g : ℝ → ℝ := fun t ↦ p * t ^ (p - 1)
  have hg_int : ∀ t : ℝ, 0 < t → IntervalIntegrable g volume 0 t := fun t _ ↦
    (intervalIntegral.intervalIntegrable_rpow' (by linarith : (-1 : ℝ) < p - 1)).const_mul p
  have hg_prim : ∀ x : ℝ, 0 ≤ x → ∫ t in (0 : ℝ)..x, g t = x ^ p := fun x _ ↦ by
    rw [intervalIntegral.integral_const_mul,
      integral_rpow (Or.inl (by linarith : (-1 : ℝ) < p - 1)), sub_add_cancel,
      Real.zero_rpow hp_pos.ne', sub_zero]; field_simp [hp_pos.ne']
  have hlayer := lintegral_comp_eq_lintegral_meas_le_mul_of_measurable μ hW_nn hW_meas hg_int
    (measurable_const.mul (measurable_id.pow_const (p - 1)))
    (fun t ht ↦ mul_nonneg hp_pos.le (Real.rpow_nonneg ht.le _))
  simp_rw [fun ω ↦ hg_prim (W ω) (hW_nn ω)] at hlayer
  let R : ℝ := 2 * K * √p; have hR : 0 < R := by positivity
  let a : ℝ := √p / (2 * K); have ha : 0 < a := by positivity
  have hpart1 : ∫⁻ t in Set.Ioc 0 R, μ {ω | t ≤ W ω} * ENNReal.ofReal (g t) ≤
      ENNReal.ofReal (4 * R ^ p) := by
    refine (setLIntegral_mono' measurableSet_Ioc fun t ht ↦ mul_le_mul_left
      ((tail_max_sub_le hK htail ht.1).trans (ENNReal.ofReal_le_ofReal (q := 4) <| by
        linarith [Real.exp_le_one_iff.mpr (by nlinarith [sq_nonneg (t / K)] :
          -(t / K) ^ 2 / 2 ≤ 0)])) (ENNReal.ofReal (g t))).trans_eq ?_
    rw [lintegral_const_mul' _ _ ENNReal.ofReal_ne_top, ← ofReal_integral_eq_lintegral_ofReal
        (hg_int R hR).1 ((ae_restrict_mem measurableSet_Ioc).mono fun t ht ↦
          mul_nonneg hp_pos.le (Real.rpow_nonneg ht.1.le _)),
      ← intervalIntegral.integral_of_le hR.le, hg_prim R hR.le, ← ENNReal.ofReal_mul (by norm_num)]
  have hpart2 : ∫⁻ t in Set.Ioi R, μ {ω | t ≤ W ω} * ENNReal.ofReal (g t) ≤
      ENNReal.ofReal (4 * R ^ p) := by
    have hpt : ∀ t ∈ Set.Ioi R, μ {ω | t ≤ W ω} * ENNReal.ofReal (g t) ≤
        ENNReal.ofReal (4 * R ^ p * a * Real.exp (-a * t)) := fun t ht ↦ by
      have htR : R < t := Set.mem_Ioi.mp ht; have ht0 : 0 < t := hR.trans htR
      have hRsq : R ^ 2 = 4 * K ^ 2 * p := by
        simp only [R]; rw [mul_pow, mul_pow, Real.sq_sqrt hp_pos.le]; ring
      have ht_pow : t ^ p ≤ R ^ p * Real.exp (t ^ 2 / (4 * K ^ 2)) := by
        have h1 : (t / R) ^ p ≤ Real.exp (p * (t / R) ^ 2) :=
          (Real.rpow_le_rpow (y := Real.exp ((t / R) ^ 2)) (by positivity)
            (by nlinarith [Real.add_one_le_exp ((t / R) ^ 2), (one_le_div hR).mpr htR.le])
            hp_pos.le).trans_eq (by rw [← Real.exp_mul, mul_comm])
        rw [show p * (t / R) ^ 2 = t ^ 2 / (4 * K ^ 2) by
          rw [div_pow, hRsq]; field_simp [hp_pos.ne', hK.ne'], Real.div_rpow ht0.le hR.le,
          div_le_iff₀ (Real.rpow_pos_of_pos hR p)] at h1; linarith
      have hg_le : g t ≤ a * t ^ p := by
        have h1 : t ^ p = t * t ^ (p - 1) := by
          rw [← Real.rpow_one_add' ht0.le (by linarith : 1 + (p - 1) ≠ 0), add_sub_cancel]
        have h2 : p / t ≤ a := (div_le_div_of_nonneg_left hp_pos.le hR htR.le).trans_eq <| by
          simp only [R, a]; have hsq := Real.mul_self_sqrt hp_pos.le
          field_simp [hK.ne', (Real.sqrt_pos.mpr hp_pos).ne']; nlinarith
        rw [show g t = (p / t) * t ^ p by dsimp only [g]; rw [h1]; field_simp [ht0.ne']]
        exact mul_le_mul_of_nonneg_right h2 (Real.rpow_nonneg ht0.le _)
      have hexp_le : Real.exp (-(t / K) ^ 2 / 2) * Real.exp (t ^ 2 / (4 * K ^ 2)) ≤
          Real.exp (-a * t) := by
        rw [← Real.exp_add]; refine Real.exp_le_exp.mpr ?_
        have h3 : -(t / K) ^ 2 / 2 + t ^ 2 / (4 * K ^ 2) = -(t ^ 2 / (4 * K ^ 2)) := by
          field_simp [hK.ne']; ring
        have h4 : a * t ≤ t ^ 2 / (4 * K ^ 2) := by
          simp only [a]; rw [div_mul_eq_mul_div, div_le_div_iff₀ (by positivity) (by positivity)]
          nlinarith [mul_le_mul_of_nonneg_left htR.le (by positivity : 0 ≤ 2 * K * t)]
        linarith
      refine (mul_le_mul_left (tail_max_sub_le hK htail ht0) _).trans ?_
      rw [← ENNReal.ofReal_mul (by positivity)]; refine ENNReal.ofReal_le_ofReal ?_
      have h := mul_le_mul_of_nonneg_left (hg_le.trans (mul_le_mul_of_nonneg_left ht_pow ha.le))
        (by positivity : 0 ≤ 4 * Real.exp (-(t / K) ^ 2 / 2))
      nlinarith [mul_le_mul_of_nonneg_left hexp_le (by positivity : 0 ≤ 4 * R ^ p * a)]
    refine (setLIntegral_mono' measurableSet_Ioi hpt).trans ?_
    rw [← ofReal_integral_eq_lintegral_ofReal
        ((integrableOn_exp_mul_Ioi (neg_lt_zero.mpr ha) R).const_mul _)
        (ae_of_all _ fun _ ↦ by positivity),
      integral_const_mul, integral_exp_mul_Ioi (neg_lt_zero.mpr ha) R]
    refine ENNReal.ofReal_le_ofReal ?_
    have hmul : 4 * R ^ p * a * (-Real.exp (-a * R) / -a) = 4 * R ^ p * Real.exp (-a * R) := by
      field_simp [ha.ne']
    nlinarith [Real.exp_le_one_iff.mpr (by nlinarith : -a * R ≤ 0), Real.rpow_pos_of_pos hR p]
  have hW_lint : ∫⁻ ω, ENNReal.ofReal (W ω ^ p) ∂μ ≤ ENNReal.ofReal (8 * R ^ p) := by
    rw [hlayer, ← Set.Ioc_union_Ioi_eq_Ioi hR.le]
    exact (lintegral_union_le _ _ _).trans <| (add_le_add hpart1 hpart2).trans_eq <| by
      rw [← ENNReal.ofReal_add (by positivity) (by positivity)]; ring_nf
  have hW_eLp : eLpNorm W (ENNReal.ofReal p) μ ≤ ENNReal.ofReal (16 * K * √p) := by
    rw [eLpNorm_eq_eLpNorm' (ENNReal.ofReal_pos.mpr hp_pos).ne' ENNReal.ofReal_ne_top
        hW_meas.aestronglyMeasurable, eLpNorm'_eq_lintegral_eNorm, ENNReal.toReal_ofReal hp_pos.le,
      lintegral_congr fun ω ↦ by
        rw [Real.eNorm_eq_ofReal (hW_nn ω), ENNReal.ofReal_rpow_of_nonneg (hW_nn ω) hp_pos.le]]
    refine (ENNReal.rpow_le_rpow hW_lint (by positivity)).trans ?_
    rw [ENNReal.ofReal_rpow_of_nonneg (by positivity) (by positivity)]
    refine ENNReal.ofReal_le_ofReal ?_
    rw [Real.mul_rpow (by norm_num) (Real.rpow_nonneg hR.le p), ← Real.rpow_mul hR.le,
      mul_one_div_cancel hp_pos.ne', Real.rpow_one]
    have h8 : (8 : ℝ) ^ (1 / p) ≤ 8 :=
      (Real.rpow_le_rpow_of_exponent_le (by norm_num) (div_le_one_of_le₀ hp hp_pos.le)).trans_eq
        (Real.rpow_one 8)
    simp only [R]; nlinarith
  have hY_le : eLpNorm Y (ENNReal.ofReal p) μ ≤
      ENNReal.ofReal K + eLpNorm W (ENNReal.ofReal p) μ := by
    have hp1 : (1 : ℝ≥0∞) ≤ ENNReal.ofReal p := ENNReal.ofReal_one ▸ ENNReal.ofReal_le_ofReal hp
    refine ((eLpNorm_mono_real (g := (fun _ ↦ K) + W) hY_meas.aestronglyMeasurable fun ω ↦ by
      rw [Real.norm_of_nonneg (hY_nn ω), Pi.add_apply]; linarith [le_max_left (Y ω - K) 0]).trans
      (eLpNorm_add_le hp1)).trans_eq ?_
    rw [eLpNorm_const K (ENNReal.ofReal_pos.mpr hp_pos).ne' (IsProbabilityMeasure.ne_zero μ),
      measure_univ, ENNReal.one_rpow, mul_one, Real.eNorm_eq_ofReal hK.le]
  refine (hY_le.trans (add_le_add le_rfl hW_eLp)).trans ?_
  rw [← ENNReal.ofReal_add hK.le (by positivity)]
  exact ENNReal.ofReal_le_ofReal <| by
    nlinarith [show (1 : ℝ) ≤ √p by simpa using Real.sqrt_le_sqrt hp]

private lemma lintegral_exp_mul_sub_le_of_subgaussian_tail {Ω : Type*} [MeasurableSpace Ω]
    {μ : Measure Ω} [IsProbabilityMeasure μ] {Y : Ω → ℝ} (hY_meas : Measurable Y)
    {K : ℝ} (hK : 0 < K)
    (htail : ∀ u : ℝ, 0 ≤ u → μ.real {ω | K * (1 + u) ≤ Y ω} ≤ 4 * Real.exp (-u ^ 2 / 2))
    {s : ℝ} (hs : 0 ≤ s) :
    ∫⁻ ω, ENNReal.ofReal (Real.exp (s * max (Y ω - K) 0)) ∂μ ≤
      ENNReal.ofReal (1 + 12 * (s * K) * Real.exp ((s * K) ^ 2)) := by
  let W : Ω → ℝ := fun ω ↦ max (Y ω - K) 0
  have hW_meas : Measurable W := (hY_meas.sub measurable_const).max measurable_const
  have hW_nn : ∀ ω, 0 ≤ W ω := fun ω ↦ le_max_right _ _
  rcases eq_or_lt_of_le hs with rfl | hs_pos
  · simp
  let g : ℝ → ℝ := fun t ↦ s * Real.exp (s * t)
  have hg_cont : Continuous g :=
    continuous_const.mul (Real.continuous_exp.comp (continuous_const.mul continuous_id))
  have hg_prim : ∀ x : ℝ, ∫ t in (0 : ℝ)..x, g t = Real.exp (s * x) - 1 := fun x ↦ by
    have hd : ∀ t ∈ Set.uIcc 0 x, HasDerivAt (fun u ↦ Real.exp (s * u)) (g t) t := fun t _ ↦ by
      simpa [g, mul_comm] using (((hasDerivAt_id t).const_mul s).exp)
    rw [intervalIntegral.integral_eq_sub_of_hasDerivAt hd (hg_cont.intervalIntegrable 0 x),
      mul_zero, Real.exp_zero]
  have hlayer := lintegral_comp_eq_lintegral_meas_le_mul_of_measurable μ hW_nn hW_meas
    (fun t _ ↦ hg_cont.intervalIntegrable 0 t) hg_cont.measurable
    (fun _ _ ↦ mul_nonneg hs_pos.le (Real.exp_pos _).le)
  simp_rw [hg_prim] at hlayer
  have hpt : ∀ t ∈ Set.Ioi (0 : ℝ), μ {ω | t ≤ W ω} * ENNReal.ofReal (g t) ≤
      ENNReal.ofReal (4 * s * Real.exp ((s * K) ^ 2 + 1) * Real.exp ((-K⁻¹) * t)) := fun t ht ↦ by
    have hexp : -(t / K) ^ 2 / 2 + s * t ≤ (s * K) ^ 2 + 1 + (-K⁻¹) * t := by
      have hdiff : ((s * K) ^ 2 + 1 + (-K⁻¹) * t) - (-(t / K) ^ 2 / 2 + s * t) =
          (s * K - t / (2 * K)) ^ 2 + (t / (2 * K) - 1) ^ 2 := by field_simp [hK.ne']; ring
      linarith [sq_nonneg (s * K - t / (2 * K)), sq_nonneg (t / (2 * K) - 1)]
    refine (mul_le_mul_left (tail_max_sub_le hK htail ht) _).trans ?_
    rw [← ENNReal.ofReal_mul (by positivity)]; refine ENNReal.ofReal_le_ofReal ?_
    rw [show 4 * Real.exp (-(t / K) ^ 2 / 2) * g t =
        4 * s * (Real.exp (-(t / K) ^ 2 / 2) * Real.exp (s * t)) by simp only [g]; ring,
      ← Real.exp_add, mul_assoc (4 * s), ← Real.exp_add]; gcongr
  have hsub_lint : ∫⁻ ω, ENNReal.ofReal (Real.exp (s * W ω) - 1) ∂μ ≤
      ENNReal.ofReal (12 * (s * K) * Real.exp ((s * K) ^ 2)) := by
    rw [hlayer]; refine (setLIntegral_mono' measurableSet_Ioi hpt).trans ?_
    rw [← ofReal_integral_eq_lintegral_ofReal
        ((integrableOn_exp_mul_Ioi (neg_lt_zero.mpr (inv_pos.mpr hK)) 0).const_mul _)
        (ae_of_all _ fun _ ↦ by positivity),
      integral_const_mul, integral_exp_mul_Ioi (neg_lt_zero.mpr (inv_pos.mpr hK)) 0,
      mul_zero, Real.exp_zero, Real.exp_add]
    refine ENNReal.ofReal_le_ofReal ?_
    have hmul : 4 * s * (Real.exp ((s * K) ^ 2) * Real.exp 1) * (-1 / -K⁻¹) =
        4 * (s * K) * Real.exp ((s * K) ^ 2) * Real.exp 1 := by field_simp [hK.ne']
    nlinarith [Real.exp_one_lt_d9, show 0 < 4 * (s * K) * Real.exp ((s * K) ^ 2) by positivity]
  rw [show (fun ω ↦ ENNReal.ofReal (Real.exp (s * max (Y ω - K) 0))) =
      fun ω ↦ 1 + ENNReal.ofReal (Real.exp (s * W ω) - 1) from funext fun ω ↦ by
        rw [← ENNReal.ofReal_one, ← ENNReal.ofReal_add zero_le_one
          (sub_nonneg.mpr (Real.one_le_exp (mul_nonneg hs_pos.le (hW_nn ω)))), add_sub_cancel],
    lintegral_add_left measurable_const, lintegral_one, measure_univ, ← ENNReal.ofReal_one]
  exact (add_le_add_right hsub_lint _).trans_eq
    (ENNReal.ofReal_add zero_le_one (by positivity)).symm

private lemma hasSubgaussianMGF_sub_integral_of_subgaussian_tail {Ω : Type*} [MeasurableSpace Ω]
    {μ : Measure Ω} [IsProbabilityMeasure μ] {Y : Ω → ℝ} (hY_meas : Measurable Y)
    (hY_nn : ∀ ω, 0 ≤ Y ω) {K : ℝ} (hK : 0 < K)
    (htail : ∀ u : ℝ, 0 ≤ u → μ.real {ω | K * (1 + u) ≤ Y ω} ≤ 4 * Real.exp (-u ^ 2 / 2)) :
    HasSubgaussianMGF (fun ω ↦ Y ω - ∫ ω', Y ω' ∂μ) (Real.toNNReal (240000 * K ^ 2)) μ := by
  let W : Ω → ℝ := fun ω ↦ max (Y ω - K) 0
  have hW_meas : Measurable W := (hY_meas.sub measurable_const).max measurable_const
  have hY_Lp1 : eLpNorm Y 1 μ ≤ ENNReal.ofReal (17 * K) := by
    simpa using eLpNorm_le_of_subgaussian_tail hY_meas hY_nn hK htail le_rfl
  have hY_int := memLp_one_iff_integrable.mp (hY_Lp1.trans_lt ENNReal.ofReal_lt_top)
  let M : ℝ := ∫ ω', Y ω' ∂μ
  have hM_nn : 0 ≤ M := integral_nonneg hY_nn
  have hM_le : M ≤ 17 * K := by
    have h1 : ENNReal.ofReal (∫ ω, ‖Y ω‖ ∂μ) = eLpNorm Y 1 μ := by
      rw [eLpNorm_one_eq_lintegral_eNorm hY_meas.aestronglyMeasurable,
        ofReal_integral_eq_lintegral_ofReal hY_int.norm (ae_of_all _ fun _ ↦ norm_nonneg _)]
      exact lintegral_congr fun ω ↦ ofReal_norm (Y ω)
    exact (integral_mono hY_int hY_int.norm fun ω ↦ by rw [Real.norm_of_nonneg (hY_nn ω)]).trans
      ((ENNReal.ofReal_le_ofReal_iff (by positivity)).mp (h1 ▸ hY_Lp1))
  let Z : Ω → ℝ := fun ω ↦ Y ω - M
  have hZ_int : Integrable Z μ := hY_int.sub (integrable_const M)
  have hZ_mean : ∫ ω, Z ω ∂μ = 0 := by
    rw [integral_sub hY_int (integrable_const M), integral_const, probReal_univ, smul_eq_mul,
      one_mul, sub_self]
  have hZ_abs_le : ∀ ω, |Z ω| ≤ 18 * K + W ω := fun ω ↦ abs_le.mpr
    ⟨by linarith [hY_nn ω, le_max_right (Y ω - K) 0], by linarith [le_max_left (Y ω - K) 0]⟩
  have hExpW_int : ∀ s : ℝ, 0 ≤ s → Integrable (fun ω ↦ Real.exp (s * W ω)) μ ∧
      ∫ ω, Real.exp (s * W ω) ∂μ ≤ 1 + 12 * (s * K) * Real.exp ((s * K) ^ 2) := fun s hs ↦ by
    have hlint := lintegral_exp_mul_sub_le_of_subgaussian_tail hY_meas hK htail hs
    have hint : Integrable (fun ω ↦ Real.exp (s * W ω)) μ :=
      ⟨(measurable_const.mul hW_meas).exp.aestronglyMeasurable,
        (hasFiniteIntegral_iff_ofReal (ae_of_all _ fun _ ↦ (Real.exp_pos _).le)).mpr
          (hlint.trans_lt ENNReal.ofReal_lt_top)⟩
    refine ⟨hint, (ENNReal.ofReal_le_ofReal_iff (by positivity)).mp ?_⟩
    rwa [ofReal_integral_eq_lintegral_ofReal hint (ae_of_all _ fun _ ↦ (Real.exp_pos _).le)]
  have hExp_int : ∀ t : ℝ, Integrable (fun ω ↦ Real.exp (t * Z ω)) μ := fun t ↦
    ((hExpW_int |t| (abs_nonneg t)).1.const_mul (Real.exp (|t| * (18 * K)))).mono'
      (measurable_const.mul (hY_meas.sub measurable_const)).exp.aestronglyMeasurable
      (ae_of_all _ fun ω ↦ by
        rw [Real.norm_of_nonneg (Real.exp_pos _).le, ← Real.exp_add, ← mul_add]
        exact Real.exp_le_exp.mpr (((le_abs_self _).trans_eq (abs_mul t (Z ω))).trans
          (mul_le_mul_of_nonneg_left (hZ_abs_le ω) (abs_nonneg t))))
  refine ⟨hExp_int, fun t ↦ ?_⟩
  rw [mgf, Real.coe_toNNReal _ (by positivity)]
  have he3 : Real.exp 1 < 3 := by linarith [Real.exp_one_lt_d9]
  by_cases ht : |t| * K ≤ 1 / 18
  · have hquad_le : ∀ ω, Z ω ^ 2 * Real.exp (|t| * |Z ω|) ≤
        648 * K ^ 2 * Real.exp 2 * Real.exp ((9 * K)⁻¹ * W ω) := fun ω ↦ by
      have hsq : Z ω ^ 2 ≤ 648 * K ^ 2 * Real.exp (|Z ω| / (18 * K)) := by
        have h1 := sq_le_two_mul_exp (div_nonneg (abs_nonneg (Z ω)) (by positivity : 0 ≤ 18 * K))
        rw [div_pow, sq_abs, div_le_iff₀ (by positivity)] at h1; linarith
      have hexp_le : |Z ω| / (18 * K) + |t| * |Z ω| ≤ 2 + (9 * K)⁻¹ * W ω := by
        have h18 : |t| ≤ (18 * K)⁻¹ := by rw [inv_eq_one_div, le_div_iff₀ (by positivity)]; linarith
        have hrate : |Z ω| / (18 * K) + |t| * |Z ω| ≤ (9 * K)⁻¹ * |Z ω| := by
          rw [show |Z ω| / (18 * K) + |t| * |Z ω| = ((18 * K)⁻¹ + |t|) * |Z ω| by
              rw [div_eq_inv_mul]; ring,
            show (9 * K)⁻¹ * |Z ω| = ((18 * K)⁻¹ + (18 * K)⁻¹) * |Z ω| by
              field_simp [hK.ne']; ring]; gcongr
        exact hrate.trans ((mul_le_mul_of_nonneg_left (hZ_abs_le ω) (by positivity)).trans_eq
          (by field_simp [hK.ne']; ring))
      refine (mul_le_mul_of_nonneg_right hsq (Real.exp_pos _).le).trans ?_
      rw [mul_assoc, ← Real.exp_add]
      refine (mul_le_mul_of_nonneg_left (Real.exp_le_exp.mpr hexp_le) (by positivity)).trans_eq ?_
      rw [Real.exp_add]; ring
    have hdom_int := (hExpW_int (9 * K)⁻¹ (by positivity)).1.const_mul (648 * K ^ 2 * Real.exp 2)
    have hW9 : ∫ ω, Real.exp ((9 * K)⁻¹ * W ω) ∂μ ≤ 5 := by
      have h1 := (hExpW_int (9 * K)⁻¹ (by positivity)).2
      rw [show (9 * K)⁻¹ * K = 1 / 9 by field_simp [hK.ne']] at h1
      linarith [Real.exp_le_exp.mpr (by norm_num : (1 / 9 : ℝ) ^ 2 ≤ 1)]
    have he2 : Real.exp 2 ≤ 9 := by
      rw [show (2 : ℝ) = 1 + 1 by norm_num, Real.exp_add]; nlinarith [Real.exp_pos 1]
    have hint1 : Integrable (fun ω ↦ 1 + t * Z ω) μ := (integrable_const 1).add (hZ_int.const_mul t)
    have hmono : ∫ ω, Real.exp (t * Z ω) ∂μ ≤
        ∫ ω, ((1 + t * Z ω) +
          4 * t ^ 2 * (648 * K ^ 2 * Real.exp 2 * Real.exp ((9 * K)⁻¹ * W ω))) ∂μ :=
      integral_mono (hExp_int t) (hint1.add (hdom_int.const_mul (4 * t ^ 2))) fun ω ↦
        (exp_le_one_add_add_sq_mul_exp_abs (t * Z ω)).trans <| by
          rw [mul_pow, abs_mul, show 4 * (t ^ 2 * Z ω ^ 2) * Real.exp (|t| * |Z ω|) =
            4 * t ^ 2 * (Z ω ^ 2 * Real.exp (|t| * |Z ω|)) by ring]
          exact add_le_add_right (mul_le_mul_of_nonneg_left (hquad_le ω) (by positivity)) _
    rw [integral_add hint1 (hdom_int.const_mul (4 * t ^ 2)), integral_const_mul,
      integral_const_mul, integral_add (integrable_const 1) (hZ_int.const_mul t), integral_const,
      probReal_univ, smul_eq_mul, mul_one, integral_const_mul, hZ_mean, mul_zero, add_zero] at hmono
    have h1 : Real.exp 2 * ∫ ω, Real.exp ((9 * K)⁻¹ * W ω) ∂μ ≤ 9 * 5 :=
      mul_le_mul he2 hW9 (integral_nonneg fun _ ↦ (Real.exp_pos _).le) (by norm_num)
    have h2 : 4 * t ^ 2 * (648 * K ^ 2 * Real.exp 2 * ∫ ω, Real.exp ((9 * K)⁻¹ * W ω) ∂μ) ≤
        116640 * K ^ 2 * t ^ 2 := by
      nlinarith [mul_le_mul_of_nonneg_left h1 (by positivity : 0 ≤ 4 * t ^ 2 * (648 * K ^ 2))]
    have hmain : ∫ ω, Real.exp (t * Z ω) ∂μ ≤ Real.exp (116640 * K ^ 2 * t ^ 2) := by
      linarith [Real.add_one_le_exp (116640 * K ^ 2 * t ^ 2)]
    exact hmain.trans (Real.exp_le_exp.mpr (by nlinarith [sq_nonneg K, sq_nonneg t]))
  · push Not at ht
    let x : ℝ := |t| * K
    have h12 : 1 + 12 * x * Real.exp (x ^ 2) ≤ 12 * Real.exp (x + x ^ 2) := by
      rw [Real.exp_add]
      nlinarith [Real.add_one_le_exp x, Real.one_le_exp (sq_nonneg x), Real.exp_pos (x ^ 2)]
    have h12_exp : (12 : ℝ) ≤ Real.exp 4 := by
      have h4 : (2 : ℝ) ^ 4 ≤ (Real.exp 1) ^ 4 :=
        pow_le_pow_left₀ zero_le_two (by linarith [Real.add_one_le_exp (1 : ℝ)]) 4
      rw [← Real.exp_nat_mul] at h4; norm_num at h4; linarith
    have hmono : ∫ ω, Real.exp (t * Z ω) ∂μ ≤ Real.exp (18 * x) * ∫ ω, Real.exp (|t| * W ω) ∂μ := by
      rw [← integral_const_mul]
      refine integral_mono (hExp_int t) ((hExpW_int |t| (abs_nonneg t)).1.const_mul _) fun ω ↦ ?_
      rw [← Real.exp_add]; refine Real.exp_le_exp.mpr ?_
      have h1 : t * Z ω ≤ |t| * (18 * K + W ω) :=
        ((le_abs_self _).trans_eq (abs_mul t (Z ω))).trans
          (mul_le_mul_of_nonneg_left (hZ_abs_le ω) (abs_nonneg t))
      nlinarith [show |t| * (18 * K + W ω) = 18 * x + |t| * W ω by dsimp only [x]; ring]
    have hbd := (hExpW_int |t| (abs_nonneg t)).2.trans
      (h12.trans (mul_le_mul_of_nonneg_right h12_exp (Real.exp_pos _).le))
    refine (hmono.trans (mul_le_mul_of_nonneg_left hbd (Real.exp_pos _).le)).trans ?_
    rw [← Real.exp_add, ← Real.exp_add]; refine Real.exp_le_exp.mpr ?_
    have hxsq : x ^ 2 = K ^ 2 * t ^ 2 := by dsimp only [x]; rw [mul_pow, sq_abs]; ring
    have h1 : 1 < 18 * x := by linarith [ht]
    nlinarith

end SubgaussianTailConversion

/-! ### 4. Dudley Sample-Path Continuity and Uniform Supremum Bounds -/

section DudleyConstants

/-- Uniform sub-Gaussian tail scale constant for Dudley's supremum theorem, depending solely on
the Dudley entropy integral `I`, diameter `D`, and pointwise sub-Gaussian parameter `σ`. -/
def dudleySupConst (I D σ : ℝ) : ℝ :=
  2 * max σ 0 + 2 * max D 0 * (1 + max I 0) + 12 * max I 0 + 25

/-- Definitional expansion of `dudleySupConst`. -/
lemma dudleySupConst_def (I D σ : ℝ) :
    dudleySupConst I D σ = 2 * max σ 0 + 2 * max D 0 * (1 + max I 0) + 12 * max I 0 + 25 := rfl

/-- `dudleySupConst I D σ` is strictly positive for all real parameters. -/
theorem dudleySupConst_pos (I D σ : ℝ) : 0 < dudleySupConst I D σ := by
  rw [dudleySupConst_def]; nlinarith [le_max_right σ 0, le_max_right D 0, le_max_right I 0]

/-- Uniform $L^p$ supremum moment constant for Dudley's theorem, depending solely on `(I, D, σ)`. -/
def dudleyLpConst (I D σ : ℝ) : ℝ := 17 * dudleySupConst I D σ

/-- Definitional expansion of `dudleyLpConst`. -/
lemma dudleyLpConst_def (I D σ : ℝ) : dudleyLpConst I D σ = 17 * dudleySupConst I D σ := rfl

/-- `dudleyLpConst I D σ` is strictly positive for all real parameters. -/
theorem dudleyLpConst_pos (I D σ : ℝ) : 0 < dudleyLpConst I D σ :=
  mul_pos (by norm_num) (dudleySupConst_pos I D σ)

/-- Uniform centered sub-Gaussian MGF variance proxy for the supremum in Dudley's theorem,
depending solely on `(I, D, σ)`. -/
def dudleyMGFConst (I D σ : ℝ) : ℝ≥0 := Real.toNNReal (240000 * dudleySupConst I D σ ^ 2)

/-- Definitional expansion of `dudleyMGFConst`. -/
lemma dudleyMGFConst_def (I D σ : ℝ) :
    dudleyMGFConst I D σ = Real.toNNReal (240000 * dudleySupConst I D σ ^ 2) := rfl

/-- `dudleyMGFConst I D σ` is strictly positive for all real parameters. -/
theorem dudleyMGFConst_pos (I D σ : ℝ) : 0 < dudleyMGFConst I D σ :=
  Real.toNNReal_pos.mpr (mul_pos (by norm_num) (sq_pos_of_pos (dudleySupConst_pos I D σ)))

end DudleyConstants

section DudleyMain

variable {Z Ω : Type*} [PseudoMetricSpace Z] [MeasurableSpace Ω]

private lemma metricEntropy_rpow_eq_ofReal_sqrt {S : Set Z} {ε : ℝ}
    (h : Metric.coveringNumber (Real.toNNReal ε) S ≠ ⊤) :
    (metricEntropy S ε) ^ (1 / 2 : ℝ) =
      ENNReal.ofReal (√(Real.log ((Metric.coveringNumber (Real.toNNReal ε) S).toNat : ℝ))) := by
  rw [metricEntropy_eq_ofReal_log h,
    ENNReal.ofReal_rpow_of_nonneg (Real.log_natCast_nonneg _) (by norm_num), Real.sqrt_eq_rpow]

private lemma sqrt_log_coveringNumber_one_le (hE : dudleyEntropyLinteg (Set.univ : Set Z) 1 < ⊤) :
    √(Real.log ((Metric.coveringNumber 1 (Set.univ : Set Z)).toNat : ℝ)) ≤
      (dudleyEntropyLinteg (Set.univ : Set Z) 1).toReal := by
  have h1 : (metricEntropy (Set.univ : Set Z) 1) ^ (1 / 2 : ℝ) =
      ENNReal.ofReal (√(Real.log ((Metric.coveringNumber 1 (Set.univ : Set Z)).toNat : ℝ))) := by
    simpa [Real.toNNReal_one] using metricEntropy_rpow_eq_ofReal_sqrt (S := (Set.univ : Set Z))
      (ε := 1) (by simpa [Real.toNNReal_one] using
        (coveringNumber_lt_top_of_dudleyEntropyLinteg_lt_top zero_lt_one hE 1 zero_lt_one).ne)
  refine (ENNReal.ofReal_le_iff_le_toReal hE.ne).mp ?_
  calc ENNReal.ofReal (√(Real.log ((Metric.coveringNumber 1 (Set.univ : Set Z)).toNat : ℝ)))
    _ = ∫⁻ _ in Set.Ioc (0 : ℝ) 1, (metricEntropy (Set.univ : Set Z) 1) ^ (1 / 2 : ℝ) := by
        rw [setLIntegral_const, h1, Real.volume_Ioc, sub_zero, ENNReal.ofReal_one, mul_one]
    _ ≤ dudleyEntropyLinteg (Set.univ : Set Z) 1 := setLIntegral_mono' measurableSet_Ioc fun _ hε ↦
        ENNReal.rpow_le_rpow (metricEntropy_antitone Set.univ hε.2) (by norm_num)

private lemma tsum_dyadic_sqrt_log_le (hE : dudleyEntropyLinteg (Set.univ : Set Z) 1 < ⊤) :
    let f : ℕ → ℝ := fun m ↦ (2 : ℝ)⁻¹ ^ (m + 1) *
      √(Real.log ((Metric.coveringNumber ((2 : ℝ≥0)⁻¹ ^ (m + 1)) (Set.univ : Set Z)).toNat : ℝ))
    Summable f ∧ ∑' m, f m ≤ 2 * (dudleyEntropyLinteg (Set.univ : Set Z) 1).toReal := by
  intro f; have hf_nn : ∀ m, 0 ≤ f m := fun _ ↦ by positivity
  have hpartial : ∀ K : ℕ, ∑ m ∈ Finset.range K, f m ≤
      2 * (dudleyEntropyLinteg (Set.univ : Set Z) 1).toReal := fun K ↦ by
    let J : ℕ → Set ℝ := fun m ↦ Set.Ioc ((2 : ℝ)⁻¹ ^ (m + 2)) ((2 : ℝ)⁻¹ ^ (m + 1))
    have hdisj : (Finset.range K : Set ℕ).PairwiseDisjoint J := fun a _ b _ hne ↦ by
      have h : ∀ i j : ℕ, i < j → Disjoint (J i) (J j) := fun i j hij ↦
        disjoint_left.mpr fun x hxi hxj ↦ by
          have : (2 : ℝ)⁻¹ ^ (j + 1) ≤ (2 : ℝ)⁻¹ ^ (i + 2) :=
            pow_le_pow_of_le_one (by positivity) (by norm_num) (by omega)
          linarith [hxi.1, hxj.2]
      exact (lt_or_gt_of_ne hne).elim (h a b) fun hba ↦ (h b a hba).symm
    have hterm : ∀ m, ENNReal.ofReal (f m) ≤
        2 * ∫⁻ ε in J m, (metricEntropy (Set.univ : Set Z) ε) ^ (1 / 2 : ℝ) := fun m ↦ by
      have hr_coe : Real.toNNReal ((2 : ℝ)⁻¹ ^ (m + 1)) = (2 : ℝ≥0)⁻¹ ^ (m + 1) := by
        ext; rw [Real.coe_toNNReal _ (by positivity)]; push_cast; rfl
      have hval : (metricEntropy (Set.univ : Set Z) ((2 : ℝ)⁻¹ ^ (m + 1))) ^ (1 / 2 : ℝ) =
          ENNReal.ofReal (√(Real.log
            ((Metric.coveringNumber ((2 : ℝ≥0)⁻¹ ^ (m + 1)) (Set.univ : Set Z)).toNat : ℝ))) := by
        have hcov := coveringNumber_lt_top_of_dudleyEntropyLinteg_lt_top
          zero_lt_one hE ((2 : ℝ≥0)⁻¹ ^ (m + 1)) (by positivity)
        have h' := metricEntropy_rpow_eq_ofReal_sqrt (S := (univ : Set Z))
          (ε := (2 : ℝ)⁻¹ ^ (m + 1)) (hr_coe.symm ▸ hcov.ne)
        rwa [hr_coe] at h'
      have hmul : ENNReal.ofReal (f m) =
          2 * ∫⁻ _ in J m, (metricEntropy (univ : Set Z) ((2 : ℝ)⁻¹ ^ (m + 1))) ^ (1 / 2 : ℝ) := by
        rw [setLIntegral_const, hval, Real.volume_Ioc,
          show (2 : ℝ)⁻¹ ^ (m + 1) - (2 : ℝ)⁻¹ ^ (m + 2) = (2 : ℝ)⁻¹ ^ (m + 2) by
            rw [pow_succ]; ring, ← ENNReal.ofReal_mul (Real.sqrt_nonneg _),
          show (2 : ℝ≥0∞) = ENNReal.ofReal 2 by norm_num, ← ENNReal.ofReal_mul zero_le_two]
        congr 1; simp only [f, pow_succ]; ring
      rw [hmul]
      exact mul_le_mul_right (setLIntegral_mono' measurableSet_Ioc fun ε hε ↦
        ENNReal.rpow_le_rpow (metricEntropy_antitone Set.univ hε.2) (by norm_num)) 2
    have hsum_le : ENNReal.ofReal (∑ m ∈ Finset.range K, f m) ≤
        2 * dudleyEntropyLinteg (Set.univ : Set Z) 1 := by
      rw [ENNReal.ofReal_sum_of_nonneg fun m _ ↦ hf_nn m]
      calc ∑ m ∈ Finset.range K, ENNReal.ofReal (f m)
        _ ≤ 2 * ∑ m ∈ Finset.range K,
              ∫⁻ ε in J m, (metricEntropy (Set.univ : Set Z) ε) ^ (1 / 2 : ℝ) :=
            (Finset.sum_le_sum fun m _ ↦ hterm m).trans_eq (Finset.mul_sum _ _ _).symm
        _ = 2 * ∫⁻ ε in ⋃ m ∈ Finset.range K, J m,
              (metricEntropy (Set.univ : Set Z) ε) ^ (1 / 2 : ℝ) := by
            rw [lintegral_biUnion_finset hdisj (fun _ _ ↦ measurableSet_Ioc)]
        _ ≤ 2 * dudleyEntropyLinteg (Set.univ : Set Z) 1 := by
            refine mul_le_mul_right (lintegral_mono_set ?_) 2
            exact iUnion₂_subset fun _ _ _ hε ↦
              ⟨lt_trans (by positivity) hε.1,
                hε.2.trans (pow_le_one₀ (by positivity) (by norm_num))⟩
    simpa [ENNReal.toReal_mul] using
      (ENNReal.ofReal_le_iff_le_toReal (ENNReal.mul_ne_top (by norm_num) hE.ne)).mp hsum_le
  exact ⟨summable_of_sum_range_le hf_nn hpartial, Real.tsum_le_of_sum_range_le hf_nn hpartial⟩

private lemma nat_add_one_le_two_mul_three_halves_pow (m : ℕ) :
    (m : ℝ) + 1 ≤ 2 * (3 / 2 : ℝ) ^ m := by
  induction m with
  | zero => norm_num
  | succ m ih =>
    push_cast; rw [pow_succ]; linarith [one_le_pow₀ (by norm_num : (1 : ℝ) ≤ 3 / 2) (n := m)]

private lemma sqrt_add_le {a b : ℝ} (ha : 0 ≤ a) (hb : 0 ≤ b) : √(a + b) ≤ √a + √b := by
  rw [Real.sqrt_le_left (add_nonneg (Real.sqrt_nonneg _) (Real.sqrt_nonneg _))]
  nlinarith [Real.sq_sqrt ha, Real.sq_sqrt hb, Real.sqrt_nonneg a, Real.sqrt_nonneg b]

private lemma sqrt_add_three_le {a b c : ℝ} (ha : 0 ≤ a) (hb : 0 ≤ b) (hc : 0 ≤ c) :
    √(a + b + c) ≤ √a + √b + √c :=
  (sqrt_add_le (add_nonneg ha hb) hc).trans (add_le_add_left (sqrt_add_le ha hb) _)

private lemma sqrt_four_eq_two : √(4 : ℝ) = 2 := by
  rw [show (4 : ℝ) = 2 ^ 2 by norm_num, Real.sqrt_sq zero_le_two]

private lemma tendsto_X_net_ae {μ : Measure Ω} [IsProbabilityMeasure μ] {X : Z → Ω → ℝ}
    (hX : IsSubgaussianIncrementProcess X 1 μ) (π : ℕ → Z → Z)
    (hπ_dist : ∀ k z, dist z (π k z) ≤ (2 : ℝ)⁻¹ ^ k) (z : Z) :
    ∀ᵐ ω ∂μ, Tendsto (fun k ↦ X (π k z) ω) atTop (𝓝 (X z ω)) := by
  let E : ℕ → Set Ω := fun k ↦ {ω | ((k : ℝ) + 1) * (2 : ℝ)⁻¹ ^ k ≤ |X z ω - X (π k z) ω|}
  have hE_meas : ∀ k, μ (E k) ≤ ENNReal.ofReal (2 * Real.exp (-((k : ℝ) + 1) ^ 2 / 2)) := fun k ↦ by
    let r : ℝ≥0 := (2 : ℝ≥0)⁻¹ ^ k
    have hsubg : HasSubgaussianMGF (fun ω ↦ X z ω - X (π k z) ω) (r ^ 2) μ :=
      (hX.hasSubgaussianMGF_sub z (π k z)).mono (pow_le_pow_left' (by
        rw [one_mul, ← NNReal.coe_le_coe, coe_nndist]; simpa [r] using hπ_dist k z) 2)
    have htail := hsubg.measure_abs_ge_le (pow_pos (by positivity : 0 < r) 2)
      (ε := ((k : ℝ) + 1) * (2 : ℝ)⁻¹ ^ k) (by positivity)
    rw [show -(((k : ℝ) + 1) * (2 : ℝ)⁻¹ ^ k) ^ 2 / (2 * ((r ^ 2 : ℝ≥0) : ℝ)) =
        -((k : ℝ) + 1) ^ 2 / 2 by
      rw [show ((r ^ 2 : ℝ≥0) : ℝ) = ((2 : ℝ)⁻¹ ^ k) ^ 2 by simp [r], mul_pow]
      field_simp [(pow_pos (by norm_num : (0 : ℝ) < 2⁻¹) k).ne']] at htail
    rw [← ENNReal.ofReal_toReal (measure_ne_top μ _)]; exact ENNReal.ofReal_le_ofReal htail
  have hgeom : Summable (fun k : ℕ ↦ 2 * (Real.exp (-1 / 2)) ^ k) :=
    (summable_geometric_of_lt_one (Real.exp_pos _).le
      (Real.exp_lt_one_iff.mpr (by norm_num))).mul_left 2
  have hsum_lt : ∑' k : ℕ, μ (E k) ≠ ⊤ := by
    have hne : ∑' k : ℕ, ENNReal.ofReal (2 * (Real.exp (-1 / 2)) ^ k) ≠ ⊤ := by
      rw [← ENNReal.ofReal_tsum_of_nonneg (fun _ ↦ by positivity) hgeom]
      exact ENNReal.ofReal_ne_top
    exact ((tsum_le_tsum fun k ↦ (hE_meas k).trans (ENNReal.ofReal_le_ofReal (by
      rw [← Real.exp_nat_mul]; gcongr
      nlinarith [Nat.cast_nonneg (α := ℝ) k]))).trans_lt hne.lt_top).ne
  have hbc : ∀ᵐ ω ∂μ, ∀ᶠ k in atTop, ω ∉ E k := by
    rw [ae_iff]
    exact measure_mono_null (fun ω hω ↦ Filter.mem_limsup_iff_frequently_mem.mpr
      ((Filter.not_eventually.mp hω).mono fun _ h ↦ not_not.mp h))
      (MeasureTheory.measure_limsup_atTop_eq_zero hsum_lt)
  filter_upwards [hbc] with ω hω
  rw [Metric.tendsto_atTop]; intro ε hε
  have hlim : Tendsto (fun k : ℕ ↦ ((k : ℝ) + 1) * (2 : ℝ)⁻¹ ^ k) atTop (𝓝 0) :=
    squeeze_zero (fun _ ↦ by positivity) (fun k ↦ by
      calc ((k : ℝ) + 1) * (2 : ℝ)⁻¹ ^ k
        _ ≤ 2 * (3 / 2 : ℝ) ^ k * (2 : ℝ)⁻¹ ^ k := by
            gcongr; exact nat_add_one_le_two_mul_three_halves_pow k
        _ = 2 * (3 / 4 : ℝ) ^ k := by rw [mul_assoc, ← mul_pow]; norm_num)
      (by simpa using (tendsto_pow_atTop_nhds_zero_of_lt_one (r := (3 / 4 : ℝ))
        (by norm_num) (by norm_num)).const_mul 2)
  obtain ⟨N₁, hN₁⟩ := Filter.eventually_atTop.mp hω
  obtain ⟨N₂, hN₂⟩ := (Metric.tendsto_atTop.mp hlim) ε hε
  refine ⟨max N₁ N₂, fun k hk ↦ ?_⟩
  have hlt2 := hN₂ k (le_of_max_le_right hk)
  rw [Real.dist_eq, sub_zero, abs_of_nonneg (by positivity)] at hlt2
  rw [Real.dist_eq, abs_sub_comm]; exact (not_le.mp (hN₁ k (le_of_max_le_left hk))).trans hlt2

private lemma ciSup_eq_ciSup_dense {f : Z → ℝ} (hf_cont : Continuous f)
    {D : Set Z} (hD_dense : Dense D) [Nonempty Z] (hbdd : BddAbove (Set.range f)) :
    (⨆ z : Z, f z) = ⨆ y : D, f y.1 := by
  have hD_ne : Nonempty D := let ⟨z₀⟩ := ‹Nonempty Z›
    let ⟨y, _, hyD⟩ := hD_dense.inter_open_nonempty Set.univ isOpen_univ ⟨z₀, Set.mem_univ z₀⟩
    ⟨⟨y, hyD⟩⟩
  have hbddD : BddAbove (Set.range (fun y : D ↦ f y.1)) :=
    let ⟨M, hM⟩ := hbdd; ⟨M, fun _ ⟨y, hy⟩ ↦ hy ▸ hM ⟨y.1, rfl⟩⟩
  refine le_antisymm (ciSup_le fun z ↦ isClosed_Iic.closure_subset_iff.mpr
    (by rintro _ ⟨y, hy, rfl⟩; exact le_ciSup hbddD ⟨y, hy⟩)
    (hf_cont.continuousOn.image_closure (Set.mem_image_of_mem f (hD_dense z))))
    (ciSup_le fun y ↦ le_ciSup hbdd y.1)

private lemma measurable_ciSup_of_countable_dense [Nonempty Z] {D : Set Z} (hD_count : D.Countable)
    (hD_dense : Dense D) {g : Z → Ω → ℝ} (hg_meas : ∀ z, Measurable (g z))
    (hg_nn : ∀ z ω, 0 ≤ g z ω) (hg_cont : ∀ ω, Continuous (fun z ↦ g z ω))
    (hg_bdd : ∀ ω, BddAbove (Set.range (fun z ↦ g z ω))) :
    Measurable (fun ω ↦ ⨆ z : Z, g z ω) := by
  have hD_ne : Nonempty D := let ⟨z₀⟩ := ‹Nonempty Z›
    let ⟨y, _, hyD⟩ := hD_dense.inter_open_nonempty Set.univ isOpen_univ ⟨z₀, Set.mem_univ z₀⟩
    ⟨⟨y, hyD⟩⟩
  have : Countable D := hD_count.to_subtype
  have heq : (fun ω ↦ ⨆ z : Z, g z ω) = fun ω ↦ (⨆ y : D, ENNReal.ofReal (g y.1 ω)).toReal := by
    funext ω; rw [ciSup_eq_ciSup_dense (hg_cont ω) hD_dense (hg_bdd ω)]
    obtain ⟨M, hM⟩ := hg_bdd ω
    have hbddD : BddAbove (range (fun y : D ↦ g y.1 ω)) := ⟨M, fun _ ⟨y, hy⟩ ↦ hy ▸ hM ⟨y.1, rfl⟩⟩
    have htop : (⨆ y : D, ENNReal.ofReal (g y.1 ω)) ≠ ⊤ :=
      ((iSup_le fun y : D ↦ ENNReal.ofReal_le_ofReal (hM ⟨y.1, rfl⟩)).trans_lt
        ENNReal.ofReal_lt_top).ne
    have hnn : 0 ≤ ⨆ y : D, g y.1 ω := let ⟨y₀⟩ := hD_ne; (hg_nn y₀.1 ω).trans (le_ciSup hbddD y₀)
    have hofReal : ENNReal.ofReal (⨆ y : D, g y.1 ω) = ⨆ y : D, ENNReal.ofReal (g y.1 ω) :=
      le_antisymm ((ENNReal.ofReal_le_iff_le_toReal htop).mpr <| ciSup_le fun y : D ↦
        (ENNReal.ofReal_le_iff_le_toReal htop).mp (le_iSup (fun y ↦ ENNReal.ofReal (g y.1 ω)) y))
        (iSup_le fun y : D ↦ ENNReal.ofReal_le_ofReal (le_ciSup hbddD y))
    rw [← hofReal, ENNReal.toReal_ofReal hnn]
  rw [heq]
  exact (Measurable.iSup fun y : D ↦ ENNReal.measurable_ofReal.comp (hg_meas y.1)).ennreal_toReal

section
omit [PseudoMetricSpace Z] in
private def dudleyTau (Z : Type*) [PseudoMetricSpace Z] (m : ℕ) (u : ℝ) : ℝ :=
  √(2 * ((Real.toNNReal (3 * (2 : ℝ)⁻¹ ^ (m + 1)) ^ 2 : ℝ≥0) : ℝ) *
    (Real.log (2 * ((Metric.coveringNumber ((2 : ℝ≥0)⁻¹ ^ (m + 1))
        (Set.univ : Set Z)).toNat : ℝ) ^ 2) + (u ^ 2 / 2 + ((m : ℝ) + 1) * Real.log 2)))
end

private lemma dudleyTau_summable_and_le [Nonempty Z]
    (hE : dudleyEntropyLinteg (Set.univ : Set Z) 1 < ⊤) {u : ℝ} (hu : 0 ≤ u) :
    Summable (fun m ↦ dudleyTau Z m u) ∧
      ∑' m, dudleyTau Z m u ≤ 24 + 12 * (dudleyEntropyLinteg (univ : Set Z) 1).toReal + 3 * u := by
  let N : ℕ → ℕ := fun m ↦ (Metric.coveringNumber ((2 : ℝ≥0)⁻¹ ^ (m + 1)) (Set.univ : Set Z)).toNat
  have hlog2_le : Real.log 2 ≤ 1 :=
    (Real.log_le_iff_le_exp zero_lt_two).mpr (by linarith [Real.add_one_le_exp (1 : ℝ)])
  obtain ⟨hdy_sum, hdy_le⟩ := tsum_dyadic_sqrt_log_le hE
  have hN_pos : ∀ m, 1 ≤ N m := fun m ↦ Nat.succ_le_of_lt (Nat.pos_of_ne_zero fun h0 ↦
    (Metric.coveringNumber_pos_iff.mpr Set.univ_nonempty).ne' <|
      (ENat.natCast_toNat (coveringNumber_lt_top_of_dudleyEntropyLinteg_lt_top zero_lt_one hE
        ((2 : ℝ≥0)⁻¹ ^ (m + 1)) (by positivity)).ne).symm.trans
          (by dsimp only [N] at h0; rw [h0]; rfl))
  have hle_term : ∀ m, dudleyTau Z m u ≤ 6 * (3 / 4 : ℝ) ^ m +
      6 * ((2 : ℝ)⁻¹ ^ (m + 1) * √(Real.log (N m : ℝ))) + 3 * u * (2 : ℝ)⁻¹ ^ (m + 1) := fun m ↦ by
    have hN1 : (0 : ℝ) < N m := by exact_mod_cast hN_pos m
    have hrad : 2 * ((Real.toNNReal (3 * (2 : ℝ)⁻¹ ^ (m + 1)) ^ 2 : ℝ≥0) : ℝ) *
        (Real.log (2 * (N m : ℝ) ^ 2) + (u ^ 2 / 2 + ((m : ℝ) + 1) * Real.log 2)) =
        (3 * (2 : ℝ)⁻¹ ^ (m + 1)) ^ 2 *
          (2 * ((m : ℝ) + 2) * Real.log 2 + 4 * Real.log (N m : ℝ) + u ^ 2) := by
      push_cast
      rw [Real.coe_toNNReal _ (by positivity), Real.log_mul two_ne_zero (pow_pos hN1 2).ne',
        Real.log_pow]; ring
    rw [dudleyTau, hrad, Real.sqrt_mul (sq_nonneg _), Real.sqrt_sq (by positivity)]
    have hsplit := sqrt_add_three_le (a := 2 * ((m : ℝ) + 2) * Real.log 2)
      (b := 4 * Real.log (N m : ℝ)) (c := u ^ 2)
      (mul_nonneg (by positivity) (Real.log_nonneg one_le_two))
      (mul_nonneg (by norm_num) (Real.log_natCast_nonneg (N m))) (sq_nonneg u)
    have h1 : √(2 * ((m : ℝ) + 2) * Real.log 2) ≤ 4 * (3 / 2 : ℝ) ^ m := by
      have ha3 : √((m : ℝ) + 1) ≤ (m : ℝ) + 1 :=
        (Real.sqrt_le_sqrt (by nlinarith [Nat.cast_nonneg (α := ℝ) m])).trans_eq
          (Real.sqrt_sq (by positivity))
      calc √(2 * ((m : ℝ) + 2) * Real.log 2)
        _ ≤ √(4 * ((m : ℝ) + 1)) := Real.sqrt_le_sqrt (by nlinarith [Nat.cast_nonneg (α := ℝ) m])
        _ = 2 * √((m : ℝ) + 1) := by rw [Real.sqrt_mul (by norm_num), sqrt_four_eq_two]
        _ ≤ 4 * (3 / 2 : ℝ) ^ m := by linarith [nat_add_one_le_two_mul_three_halves_pow m]
    have h2 : √(4 * Real.log (N m : ℝ)) = 2 * √(Real.log (N m : ℝ)) := by
      rw [Real.sqrt_mul (by norm_num), sqrt_four_eq_two]
    have hprod1 : 3 * (2 : ℝ)⁻¹ ^ (m + 1) * (4 * (3 / 2 : ℝ) ^ m) = 6 * (3 / 4 : ℝ) ^ m := by
      rw [pow_succ]; calc 3 * ((2 : ℝ)⁻¹ ^ m * 2⁻¹) * (4 * (3 / 2 : ℝ) ^ m)
        _ = 6 * ((2 : ℝ)⁻¹ * (3 / 2 : ℝ)) ^ m := by rw [mul_pow]; ring
        _ = 6 * (3 / 4 : ℝ) ^ m := by norm_num
    have hsq3 : 3 * (2 : ℝ)⁻¹ ^ (m + 1) *
        √(2 * ((m : ℝ) + 2) * Real.log 2 + 4 * Real.log (N m : ℝ) + u ^ 2) ≤
        3 * (2 : ℝ)⁻¹ ^ (m + 1) * (4 * (3 / 2 : ℝ) ^ m + 2 * √(Real.log (N m : ℝ)) + u) := by
      gcongr; linarith [hsplit, h1, h2, Real.sqrt_sq hu]
    linarith [hprod1]
  have hsum1 : Summable (fun m : ℕ ↦ 6 * (3 / 4 : ℝ) ^ m) :=
    (summable_geometric_of_lt_one (by norm_num) (by norm_num)).mul_left 6
  have hsum2 : Summable (fun m : ℕ ↦ 6 * ((2 : ℝ)⁻¹ ^ (m + 1) * √(Real.log (N m : ℝ)))) :=
    hdy_sum.mul_left 6
  have hsum3_eq : (fun m : ℕ ↦ 3 * u * (2 : ℝ)⁻¹ ^ (m + 1)) =
      fun m ↦ (3 * u * 2⁻¹) * (2 : ℝ)⁻¹ ^ m := funext fun m ↦ by rw [pow_succ]; ring
  have hsum3 : Summable (fun m : ℕ ↦ 3 * u * (2 : ℝ)⁻¹ ^ (m + 1)) :=
    hsum3_eq ▸ (summable_geometric_of_lt_one (by norm_num) (by norm_num)).mul_left _
  have hτ_s := Summable.of_nonneg_of_le (fun _ ↦ Real.sqrt_nonneg _) hle_term
    ((hsum1.add hsum2).add hsum3)
  refine ⟨hτ_s, (hτ_s.tsum_le_tsum hle_term ((hsum1.add hsum2).add hsum3)).trans ?_⟩
  rw [Summable.tsum_add (hsum1.add hsum2) hsum3, Summable.tsum_add hsum1 hsum2, hsum3_eq,
    tsum_mul_left, tsum_mul_left, tsum_mul_left,
    tsum_geometric_of_lt_one (by norm_num) (by norm_num),
    tsum_geometric_of_lt_one (by norm_num) (by norm_num)]
  have hdy_le' : ∑' m, (2 : ℝ)⁻¹ ^ (m + 1) * √(Real.log (N m : ℝ)) ≤
      2 * (dudleyEntropyLinteg (Set.univ : Set Z) 1).toReal := hdy_le
  have h6 : 6 * (1 - 3 / 4 : ℝ)⁻¹ = 24 := by norm_num
  have h3 : 3 * u * 2⁻¹ * (1 - 2⁻¹ : ℝ)⁻¹ = 3 * u := by ring
  linarith [hdy_le']

private lemma measureReal_iUnion_pair_bad_le {μ : Measure Ω} [IsProbabilityMeasure μ]
    {X : Z → Ω → ℝ} (hX : IsSubgaussianIncrementProcess X 1 μ)
    (P : ℕ → Finset (Z × Z)) (hP_ne : ∀ m, (P m).Nonempty)
    (hP_dist : ∀ m, ∀ p ∈ P m, dist p.1 p.2 ≤ 3 * (2 : ℝ)⁻¹ ^ (m + 1))
    (hP_card : ∀ m, ((P m).card : ℝ) ≤
      ((Metric.coveringNumber ((2 : ℝ≥0)⁻¹ ^ (m + 1)) (Set.univ : Set Z)).toNat : ℝ) ^ 2)
    {u : ℝ} (_hu : 0 ≤ u) :
    μ.real (⋃ m : ℕ, {ω | ∃ p ∈ P m, dudleyTau Z m u < |X p.1 ω - X p.2 ω|}) ≤
      Real.exp (-u ^ 2 / 2) := by
  have hterm : ∀ m, μ {ω | ∃ p ∈ P m, dudleyTau Z m u < |X p.1 ω - X p.2 ω|} ≤
      ENNReal.ofReal ((2 : ℝ)⁻¹ ^ (m + 1) * Real.exp (-u ^ 2 / 2)) := fun m ↦ by
    let c : ℝ≥0 := Real.toNNReal (3 * (2 : ℝ)⁻¹ ^ (m + 1)) ^ 2
    have hsubg : ∀ p ∈ P m, HasSubgaussianMGF (fun ω ↦ X p.1 ω - X p.2 ω) c μ := fun p hp ↦
      (hX.hasSubgaussianMGF_sub p.1 p.2).mono (pow_le_pow_left' (by
        rw [one_mul, ← NNReal.coe_le_coe, coe_nndist, Real.coe_toNNReal _ (by positivity)]
        exact hP_dist m p hp) 2)
    let δ : ℝ := u ^ 2 / 2 + ((m : ℝ) + 1) * Real.log 2
    have hδ : 0 ≤ δ :=
      add_nonneg (by positivity) (mul_nonneg (by positivity) (Real.log_nonneg one_le_two))
    have hle_τ : √(2 * (c : ℝ) * (Real.log (2 * ((P m).card : ℝ)) + δ)) ≤ dudleyTau Z m u :=
      Real.sqrt_le_sqrt (mul_le_mul_of_nonneg_left (add_le_add_left
        (Real.log_le_log (by have := (hP_ne m).card_pos; positivity)
          (mul_le_mul_of_nonneg_left (hP_card m) zero_le_two)) δ) (by positivity))
    have hsub : {ω | ∃ p ∈ P m, dudleyTau Z m u < |X p.1 ω - X p.2 ω|} ⊆
        {ω | √(2 * (c : ℝ) * (Real.log (2 * ((P m).card : ℝ)) + δ)) <
          (P m).sup' (hP_ne m) (fun p ↦ |X p.1 ω - X p.2 ω|)} := fun ω ⟨p, hp, hlt⟩ ↦
      (hle_τ.trans_lt hlt).trans_le (Finset.le_sup' (fun q : Z × Z ↦ |X q.1 ω - X q.2 ω|) hp)
    have hprob : μ.real {ω | ∃ p ∈ P m, dudleyTau Z m u < |X p.1 ω - X p.2 ω|} ≤
        (2 : ℝ)⁻¹ ^ (m + 1) * Real.exp (-u ^ 2 / 2) :=
      (measureReal_mono hsub).trans <|
        (measure_sup'_abs_gt_sqrt_le_of_hasSubgaussianMGF (hP_ne m) hsubg hδ).trans_eq <| by
          simp only [δ]
          rw [show -(u ^ 2 / 2 + ((m : ℝ) + 1) * Real.log 2) =
                -(((m + 1 : ℕ) : ℝ) * Real.log 2) + -u ^ 2 / 2 by push_cast; ring,
            Real.exp_add, Real.exp_neg, Real.exp_nat_mul, Real.exp_log zero_lt_two, inv_pow]
    rw [← ENNReal.ofReal_toReal (measure_ne_top μ _)]; exact ENNReal.ofReal_le_ofReal hprob
  have hgeom_eq : (fun m : ℕ ↦ (2 : ℝ)⁻¹ ^ (m + 1) * Real.exp (-u ^ 2 / 2)) =
      fun m ↦ (2⁻¹ * Real.exp (-u ^ 2 / 2)) * (2 : ℝ)⁻¹ ^ m := funext fun m ↦ by rw [pow_succ]; ring
  have hgeom : Summable (fun m : ℕ ↦ (2 : ℝ)⁻¹ ^ (m + 1) * Real.exp (-u ^ 2 / 2)) :=
    hgeom_eq ▸ (summable_geometric_of_lt_one (by norm_num) (by norm_num)).mul_left _
  have hval : ∑' m : ℕ, (2 : ℝ)⁻¹ ^ (m + 1) * Real.exp (-u ^ 2 / 2) = Real.exp (-u ^ 2 / 2) := by
    rw [hgeom_eq, tsum_mul_left, tsum_geometric_of_lt_one (by norm_num) (by norm_num)]; ring
  exact (ENNReal.le_ofReal_iff_toReal_le (measure_ne_top μ _) (Real.exp_pos _).le).mp <|
    (measure_iUnion_le _).trans <| (tsum_le_tsum hterm).trans_eq <| by
      rw [← ENNReal.ofReal_tsum_of_nonneg (fun _ ↦ by positivity) hgeom, hval]

private lemma measurableSet_iUnion_pair_bad {μ : Measure Ω} {X : Z → Ω → ℝ}
    (hX : IsSubgaussianIncrementProcess X 1 μ) (P : ℕ → Finset (Z × Z)) (u : ℝ) :
    MeasurableSet (⋃ m : ℕ, {ω | ∃ p ∈ P m, dudleyTau Z m u < |X p.1 ω - X p.2 ω|}) :=
  MeasurableSet.iUnion fun m ↦ by
    rw [show {ω | ∃ p ∈ P m, dudleyTau Z m u < |X p.1 ω - X p.2 ω|} =
        ⋃ p ∈ P m, {ω | dudleyTau Z m u < |X p.1 ω - X p.2 ω|} by ext; simp]
    exact MeasurableSet.biUnion (P m).countable_toSet fun p _ ↦
      ((hX.measurable p.1).sub (hX.measurable p.2)).norm measurableSet_Ioi

/-- **Dudley's Metric Entropy Sample-Path Continuity and Uniform Supremum Theorem**:
On any nonempty pseudometric space $(Z, d)$ with finite extended Dudley entropy integral
$I = \int_{(0, 1]} (\log N(\varepsilon, Z, d))^{1/2}\,d\varepsilon < \infty$ and diameter
$D = \mathrm{diam}(Z)$, every $1$-sub-Gaussian increment process $(X_z)_{z \in Z}$ whose marginals
are $\sigma^2$-sub-Gaussian admits a modification $(Y_z)_{z \in Z}$ with:
1. globally uniformly continuous sample paths $z \mapsto Y_z(\omega)$ for every $\omega$,
2. measurable supremum $\omega \mapsto \sup_{z \in Z} |Y_z(\omega)|$,
3. uniform sub-Gaussian tail decay with constant `dudleySupConst I D σ`,
4. uniform $L^p$ moment bounds for all $p \ge 1$ with constant `dudleyLpConst I D σ`, and
5. a centered sub-Gaussian MGF bound with variance proxy `dudleyMGFConst I D σ`.

All three constants depend exclusively on $(I, D, \sigma)$, never on $X$, $\Omega$, or $\mu$. -/
theorem IsSubgaussianIncrementProcess.exists_continuous_modification_of_dudley
    [Nonempty Z] {μ : Measure Ω} [IsProbabilityMeasure μ] {X : Z → Ω → ℝ} {σ : ℝ≥0}
    (hX_inc : IsSubgaussianIncrementProcess X 1 μ)
    (hE : dudleyEntropyLinteg (Set.univ : Set Z) 1 < ⊤)
    (hX_bdd : ∀ z : Z, HasSubgaussianMGF (X z) (σ ^ 2) μ) :
    ∃ Y : Z → Ω → ℝ,
      (∀ z : Z, Y z =ᵐ[μ] X z) ∧
      (∀ ω : Ω, UniformContinuous (fun z ↦ Y z ω)) ∧
      Measurable (fun ω ↦ ⨆ z : Z, |Y z ω|) ∧
      (∀ u : ℝ, 0 ≤ u →
        μ.real {ω | dudleySupConst (dudleyEntropyLinteg (Set.univ : Set Z) 1).toReal
            (Metric.diam (Set.univ : Set Z)) σ * (1 + u) ≤ ⨆ z : Z, |Y z ω|} ≤
          4 * Real.exp (-u ^ 2 / 2)) ∧
      (∀ p : ℝ, 1 ≤ p →
        eLpNorm (fun ω ↦ ⨆ z : Z, |Y z ω|) (ENNReal.ofReal p) μ ≤
          ENNReal.ofReal (dudleyLpConst (dudleyEntropyLinteg (Set.univ : Set Z) 1).toReal
            (Metric.diam (Set.univ : Set Z)) σ * √p)) ∧
      HasSubgaussianMGF
        (fun ω ↦ (⨆ z : Z, |Y z ω|) - ∫ ω', (⨆ z : Z, |Y z ω'|) ∂μ)
        (dudleyMGFConst (dudleyEntropyLinteg (Set.univ : Set Z) 1).toReal
          (Metric.diam (Set.univ : Set Z)) σ) μ := by
  classical
  set I : ℝ := (dudleyEntropyLinteg (Set.univ : Set Z) 1).toReal
  set D : ℝ := Metric.diam (Set.univ : Set Z)
  set K : ℝ := dudleySupConst I D σ
  have hD_nn : 0 ≤ D := Metric.diam_nonneg
  have hK_pos : 0 < K := dudleySupConst_pos I D σ
  have hbdd_univ : Bornology.IsBounded (Set.univ : Set Z) :=
    (totallyBounded_of_dudleyEntropyLinteg_lt_top zero_lt_one hE).isBounded
  obtain ⟨z₀⟩ := ‹Nonempty Z›
  let r : ℕ → ℝ≥0 := fun k ↦ (2 : ℝ≥0)⁻¹ ^ k
  have hcov_lt : ∀ k, Metric.coveringNumber (r k) (Set.univ : Set Z) < ⊤ := fun k ↦
    coveringNumber_lt_top_of_dudleyEntropyLinteg_lt_top zero_lt_one hE (r k) (by positivity)
  choose T hT_ne _ hT_card hT_cov using
    fun k ↦ exists_finset_isCover_of_coveringNumber_lt_top (Set.univ_nonempty (α := Z)) (hcov_lt k)
  have hπ_ex : ∀ k z, ∃ x ∈ T k, dist z x ≤ (2 : ℝ)⁻¹ ^ k := fun k z ↦ by
    obtain ⟨x, hx, hzx⟩ := Set.mem_iUnion₂.mp (hT_cov k (Set.mem_univ z))
    exact ⟨x, hx, by simpa [r] using Metric.mem_closedBall.mp hzx⟩
  choose π hπ_mem hπ_dist using hπ_ex
  let N : ℕ → ℕ := fun k ↦ (Metric.coveringNumber (r k) (Set.univ : Set Z)).toNat
  have hN_mono : ∀ k, N k ≤ N (k + 1) := fun k ↦
    ENat.toNat_le_toNat (Metric.coveringNumber_anti
      (pow_le_pow_of_le_one (by positivity) (by norm_num) (Nat.le_succ k))) (hcov_lt (k + 1)).ne
  let A : ℕ → Finset (Z × Z) := fun m ↦
    (T (m + 1) ×ˢ T m).filter (fun p ↦ dist p.1 p.2 ≤ 3 * (2 : ℝ)⁻¹ ^ (m + 1))
  let B : ℕ → Finset (Z × Z) := fun m ↦
    (T (m + 1) ×ˢ T (m + 1)).filter (fun p ↦ dist p.1 p.2 ≤ 3 * (2 : ℝ)⁻¹ ^ (m + 1))
  have hA_mem : ∀ m z, (π (m + 1) z, π m z) ∈ A m := fun m z ↦ by
    refine Finset.mem_filter.mpr ⟨Finset.mem_product.mpr ⟨hπ_mem (m + 1) z, hπ_mem m z⟩, ?_⟩
    have h2 := hπ_dist (m + 1) z; rw [pow_succ] at h2 ⊢
    linarith [dist_triangle_left (π (m + 1) z) (π m z) z, hπ_dist m z]
  have hA_card : ∀ m, ((A m).card : ℝ) ≤ (N (m + 1) : ℝ) ^ 2 := fun m ↦ by
    have h1 : (A m).card ≤ (T (m + 1)).card * (T m).card :=
      (Finset.card_filter_le _ _).trans_eq (Finset.card_product _ _)
    have h2 : (T (m + 1)).card * (T m).card ≤ N (m + 1) * N (m + 1) := by
      rw [hT_card (m + 1), hT_card m]; exact Nat.mul_le_mul_left _ (hN_mono m)
    exact_mod_cast (h1.trans h2).trans_eq (sq (N (m + 1))).symm
  have hB_card : ∀ m, ((B m).card : ℝ) ≤ (N (m + 1) : ℝ) ^ 2 := fun m ↦ by
    have h1 : (B m).card ≤ (T (m + 1)).card * (T (m + 1)).card :=
      (Finset.card_filter_le _ _).trans_eq (Finset.card_product _ _)
    rw [hT_card (m + 1), ← sq] at h1; exact_mod_cast h1
  let BadA : ℝ → Set Ω := fun u ↦ ⋃ m, {ω | ∃ p ∈ A m, dudleyTau Z m u < |X p.1 ω - X p.2 ω|}
  let BadB : ℝ → Set Ω := fun u ↦ ⋃ m, {ω | ∃ p ∈ B m, dudleyTau Z m u < |X p.1 ω - X p.2 ω|}
  have hBadA_prob : ∀ u, 0 ≤ u → μ.real (BadA u) ≤ Real.exp (-u ^ 2 / 2) := fun u hu ↦
    measureReal_iUnion_pair_bad_le hX_inc A (fun m ↦ ⟨_, hA_mem m z₀⟩)
      (fun m p hp ↦ (Finset.mem_filter.mp hp).2) hA_card hu
  have hBadB_prob : ∀ u, 0 ≤ u → μ.real (BadB u) ≤ Real.exp (-u ^ 2 / 2) := fun u hu ↦
    measureReal_iUnion_pair_bad_le hX_inc B (fun m ↦ ⟨(π (m + 1) z₀, π (m + 1) z₀),
      Finset.mem_filter.mpr ⟨Finset.mem_product.mpr ⟨hπ_mem (m + 1) z₀, hπ_mem (m + 1) z₀⟩, by
        rw [dist_self]; positivity⟩⟩)
      (fun m p hp ↦ (Finset.mem_filter.mp hp).2) hB_card hu
  let BadChain : ℕ → Set Ω := fun n ↦ BadA (n : ℝ) ∪ BadB (n : ℝ)
  let Ω₂ : Set Ω := ⋃ n : ℕ, (BadChain n)ᶜ
  have hΩ₂_meas : MeasurableSet Ω₂ := MeasurableSet.iUnion fun n ↦
    ((measurableSet_iUnion_pair_bad hX_inc A n).union
      (measurableSet_iUnion_pair_bad hX_inc B n)).compl
  have hΩ₂_ae : ∀ᵐ ω ∂μ, ω ∈ Ω₂ := by
    have hsum_ne : ∑' n : ℕ, μ (BadChain n) ≠ ⊤ := by
      have hterm : ∀ n : ℕ, μ (BadChain n) ≤
          ENNReal.ofReal (2 * Real.exp (1 / 2) * (Real.exp (-1 / 2)) ^ n) := fun n ↦ by
        rw [← ENNReal.ofReal_toReal (measure_ne_top μ _)]
        refine ENNReal.ofReal_le_ofReal ((measureReal_union_le _ _).trans ?_)
        have h1 : 2 * Real.exp (-(n : ℝ) ^ 2 / 2) ≤
            2 * Real.exp (1 / 2) * (Real.exp (-1 / 2)) ^ n := by
          rw [← Real.exp_nat_mul, mul_assoc, ← Real.exp_add]
          gcongr; nlinarith [sq_nonneg ((n : ℝ) - 1)]
        linarith [hBadA_prob n (Nat.cast_nonneg n), hBadB_prob n (Nat.cast_nonneg n)]
      have hgeom : Summable (fun n : ℕ ↦ 2 * Real.exp (1 / 2) * (Real.exp (-1 / 2)) ^ n) :=
        (summable_geometric_of_lt_one (Real.exp_pos _).le
          (Real.exp_lt_one_iff.mpr (by norm_num))).mul_left _
      have hne : ∑' n : ℕ, ENNReal.ofReal (2 * Real.exp (1 / 2) * (Real.exp (-1 / 2)) ^ n) ≠ ⊤ := by
        rw [← ENNReal.ofReal_tsum_of_nonneg (fun _ ↦ by positivity) hgeom]
        exact ENNReal.ofReal_ne_top
      exact ((tsum_le_tsum hterm).trans_lt hne.lt_top).ne
    rw [ae_iff]
    refine measure_mono_null (fun ω hω ↦ Filter.mem_limsup_iff_frequently_mem.mpr
      (Filter.frequently_atTop.mpr fun N ↦ ⟨N, le_rfl, by
        by_contra hnot; exact hω (Set.mem_iUnion.mpr ⟨N, hnot⟩)⟩))
      (MeasureTheory.measure_limsup_atTop_eq_zero hsum_ne)
  let Y : Z → Ω → ℝ := fun z ω ↦ if ω ∈ Ω₂ then limUnder atTop (fun k ↦ X (π k z) ω) else 0
  have hY_tendsto : ∀ ω ∈ Ω₂, ∀ z : Z, Tendsto (fun k ↦ X (π k z) ω) atTop (𝓝 (Y z ω)) := by
    intro ω hω z; obtain ⟨n, hn⟩ := Set.mem_iUnion.mp hω
    have hnotA : ∀ m, ∀ p ∈ A m, |X p.1 ω - X p.2 ω| ≤ dudleyTau Z m n := fun m p hp ↦
      not_lt.mp fun hlt ↦ hn (Or.inl (Set.mem_iUnion.mpr ⟨m, p, hp, hlt⟩))
    have hcauchy : CauchySeq (fun k ↦ X (π k z) ω) :=
      cauchySeq_of_dist_le_of_summable (fun m ↦ dudleyTau Z m n) (fun m ↦ by
        rw [Real.dist_eq, abs_sub_comm]; exact hnotA m (π (m + 1) z, π m z) (hA_mem m z))
        (dudleyTau_summable_and_le hE (Nat.cast_nonneg n)).1
    obtain ⟨L, hL⟩ := cauchySeq_tendsto_of_complete hcauchy
    have hY_eq : Y z ω = L := by dsimp only [Y]; split_ifs; exact hL.limUnder_eq
    simpa [hY_eq] using hL
  have hY_tail_est : ∀ ω, ∀ n : ℕ, ω ∉ BadChain n → ∀ m z,
      |Y z ω - X (π m z) ω| ≤ ∑' j : ℕ, dudleyTau Z (m + j) n := fun ω n hn m z ↦ by
    have hnotA : ∀ k, ∀ p ∈ A k, |X p.1 ω - X p.2 ω| ≤ dudleyTau Z k n := fun k p hp ↦
      not_lt.mp fun hlt ↦ hn (Or.inl (Set.mem_iUnion.mpr ⟨k, p, hp, hlt⟩))
    have hsum_shift :=
      (dudleyTau_summable_and_le hE (Nat.cast_nonneg n)).1.comp_injective (add_right_injective m)
    refine le_of_tendsto (((hY_tendsto ω (Set.mem_iUnion.mpr ⟨n, hn⟩) z).comp
      (tendsto_add_atTop_nat m)).sub_const _).abs (Eventually.of_forall fun L ↦ ?_)
    have htel : ((fun k ↦ X (π k z) ω) ∘ fun a ↦ a + m) L - X (π m z) ω =
        ∑ j ∈ Finset.range L, (X (π (m + j + 1) z) ω - X (π (m + j) z) ω) := by
      simp only [Function.comp_apply, add_comm L m]
      simpa [add_assoc] using (Finset.sum_range_sub (fun j ↦ X (π (m + j) z) ω) L).symm
    rw [htel]
    exact (Finset.abs_sum_le_sum_abs _ _).trans <|
      (Finset.sum_le_sum fun j _ ↦ hnotA (m + j) _ (hA_mem (m + j) z)).trans
        (hsum_shift.sum_le_tsum (Finset.range L) fun _ _ ↦ Real.sqrt_nonneg _)
  have hmod : ∀ z : Z, Y z =ᵐ[μ] X z := fun z ↦ by
    filter_upwards [hΩ₂_ae, tendsto_X_net_ae hX_inc π hπ_dist z] with ω hω htend
    exact tendsto_nhds_unique (hY_tendsto ω hω z) htend
  have huc : ∀ ω : Ω, UniformContinuous (fun z ↦ Y z ω) := fun ω ↦ by
    by_cases hω : ω ∈ Ω₂
    · obtain ⟨n, hn⟩ := Set.mem_iUnion.mp hω
      have hnotB : ∀ m, ∀ p ∈ B m, |X p.1 ω - X p.2 ω| ≤ dudleyTau Z m n := fun m p hp ↦
        not_lt.mp fun hlt ↦ hn (Or.inr (Set.mem_iUnion.mpr ⟨m, p, hp, hlt⟩))
      rw [Metric.uniformContinuous_iff]; intro ε hε
      have hτ_s := (dudleyTau_summable_and_le hE (Nat.cast_nonneg n)).1
      have htend_tail : Tendsto
          (fun m : ℕ ↦ dudleyTau Z m n + 2 * ∑' j : ℕ, dudleyTau Z (m + 1 + j) n) atTop (𝓝 0) := by
        have h2 : Tendsto (fun m : ℕ ↦ ∑' j : ℕ, dudleyTau Z (m + 1 + j) n) atTop (𝓝 0) := by
          have heq : ∀ m : ℕ, ∑' j : ℕ, dudleyTau Z (m + 1 + j) n =
              (∑' j : ℕ, dudleyTau Z j n) -
                ∑ j ∈ Finset.range (m + 1), dudleyTau Z j n := fun m ↦ by
            have h := hτ_s.sum_add_tsum_nat_add (m + 1)
            rw [show (fun j ↦ dudleyTau Z (j + (m + 1)) n) =
              fun j ↦ dudleyTau Z (m + 1 + j) n from funext fun j ↦ by rw [add_comm]] at h
            linarith
          simp_rw [heq]
          exact sub_self (∑' j : ℕ, dudleyTau Z j n) ▸ (tendsto_const_nhds.sub
            (hτ_s.tendsto_sum_tsum_nat.comp (tendsto_add_atTop_nat 1)))
        simpa using hτ_s.tendsto_atTop_zero.add (h2.const_mul 2)
      obtain ⟨m, hm⟩ := (Metric.tendsto_atTop.mp htend_tail) ε hε
      have hbound : dudleyTau Z m n + 2 * ∑' j : ℕ, dudleyTau Z (m + 1 + j) n < ε := by
        have h := hm m le_rfl
        have hnn : 0 ≤ dudleyTau Z m n + 2 * ∑' j : ℕ, dudleyTau Z (m + 1 + j) n :=
          add_nonneg (Real.sqrt_nonneg _)
            (mul_nonneg zero_le_two (tsum_nonneg fun _ ↦ Real.sqrt_nonneg _))
        rwa [Real.dist_eq, sub_zero, abs_of_nonneg hnn] at h
      refine ⟨(2 : ℝ)⁻¹ ^ (m + 1), by positivity, fun z w hzw ↦ ?_⟩
      have hBm : (π (m + 1) z, π (m + 1) w) ∈ B m := by
        refine Finset.mem_filter.mpr
          ⟨Finset.mem_product.mpr ⟨hπ_mem (m + 1) z, hπ_mem (m + 1) w⟩, ?_⟩
        have htri := (dist_triangle (π (m + 1) z) z (π (m + 1) w)).trans
          (add_le_add_right (dist_triangle z w (π (m + 1) w)) _)
        rw [dist_comm (π (m + 1) z) z] at htri; linarith [hπ_dist (m + 1) z, hπ_dist (m + 1) w, hzw]
      rw [Real.dist_eq]
      have hsplit : |Y z ω - Y w ω| ≤ |Y z ω - X (π (m + 1) z) ω| +
          |X (π (m + 1) z) ω - X (π (m + 1) w) ω| + |Y w ω - X (π (m + 1) w) ω| := by
        have heq : Y z ω - Y w ω = (Y z ω - X (π (m + 1) z) ω) +
            (X (π (m + 1) z) ω - X (π (m + 1) w) ω) - (Y w ω - X (π (m + 1) w) ω) := by ring
        rw [heq]; exact (abs_sub _ _).trans (add_le_add_left (abs_add_le _ _) _)
      linarith [hY_tail_est ω n hn (m + 1) z, hnotB m _ hBm, hY_tail_est ω n hn (m + 1) w]
    · rw [show (fun z ↦ Y z ω) = fun _ ↦ 0 from funext fun z ↦ by dsimp only [Y]; split_ifs; rfl]
      exact uniformContinuous_const
  have hY_meas : ∀ z : Z, Measurable (Y z) := fun z ↦
    measurable_of_tendsto_metrizable (f := fun k ω ↦ Ω₂.indicator (X (π k z)) ω)
      (fun k ↦ (hX_inc.measurable (π k z)).indicator hΩ₂_meas) (tendsto_pi_nhds.mpr fun ω ↦ by
        by_cases hω : ω ∈ Ω₂
        · simpa [Set.indicator_of_mem hω] using hY_tendsto ω hω z
        · have h0 : Y z ω = 0 := by dsimp only [Y]; split_ifs; rfl
          simp [Set.indicator_of_notMem hω, h0])
  have hY_bdd : ∀ ω : Ω, BddAbove (Set.range (fun z : Z ↦ |Y z ω|)) := fun ω ↦ by
    by_cases hω : ω ∈ Ω₂
    · obtain ⟨n, hn⟩ := Set.mem_iUnion.mp hω
      refine ⟨(T 0).sup' (hT_ne 0) (fun x ↦ |X x ω|) + ∑' j, dudleyTau Z j n, ?_⟩
      rintro _ ⟨z, rfl⟩
      have h1 := hY_tail_est ω n hn 0 z; simp only [zero_add] at h1
      have htri : |Y z ω| ≤ |Y z ω - X (π 0 z) ω| + |X (π 0 z) ω| := by
        simpa using abs_add_le (Y z ω - X (π 0 z) ω) (X (π 0 z) ω)
      linarith [Finset.le_sup' (fun x ↦ |X x ω|) (hπ_mem 0 z)]
    · exact ⟨0, by rintro _ ⟨z, rfl⟩; simp [Y, hω]⟩
  have hD_dense : Dense (⋃ k : ℕ, (T k : Set Z)) := by
    rw [Metric.dense_iff]; intro z ε hε
    obtain ⟨k, hk⟩ := exists_pow_lt_of_lt_one hε (by norm_num : (2 : ℝ)⁻¹ < 1)
    exact ⟨π k z, Metric.mem_ball.mpr (by rw [dist_comm]; exact (hπ_dist k z).trans_lt hk),
      Set.mem_iUnion.mpr ⟨k, Finset.mem_coe.mpr (hπ_mem k z)⟩⟩
  have hsup_meas : Measurable (fun ω ↦ ⨆ z : Z, |Y z ω|) :=
    measurable_ciSup_of_countable_dense (Set.countable_iUnion fun k ↦ (T k).countable_toSet)
      hD_dense (fun z ↦ (hY_meas z).norm) (fun _ _ ↦ abs_nonneg _)
      (fun ω ↦ (huc ω).continuous.abs) hY_bdd
  have hsup_tail : ∀ u : ℝ, 0 ≤ u →
      μ.real {ω | K * (1 + u) ≤ ⨆ z : Z, |Y z ω|} ≤ 4 * Real.exp (-u ^ 2 / 2) := fun u hu ↦ by
    let τA : ℝ := √(2 * ((σ ^ 2 : ℝ≥0) : ℝ) * (Real.log 2 + u ^ 2 / 2))
    let τ0 : ℝ := √(2 * ((Real.toNNReal D ^ 2 : ℝ≥0) : ℝ) *
      (Real.log (2 * (N 0 : ℝ)) + u ^ 2 / 2))
    have hlog2_le : Real.log 2 ≤ 1 :=
      (Real.log_le_iff_le_exp zero_lt_two).mpr (by linarith [Real.add_one_le_exp (1 : ℝ)])
    have hτA_le : τA ≤ 2 * (σ : ℝ) * (1 + u) := by
      have h1 : τA = (σ : ℝ) * √(2 * Real.log 2 + u ^ 2) := by
        dsimp only [τA]
        rw [show 2 * ((σ ^ 2 : ℝ≥0) : ℝ) * (Real.log 2 + u ^ 2 / 2) =
          (σ : ℝ) ^ 2 * (2 * Real.log 2 + u ^ 2) by push_cast; ring,
          Real.sqrt_mul (sq_nonneg _), Real.sqrt_sq σ.coe_nonneg]
      have h2 := sqrt_add_le (mul_nonneg zero_le_two (Real.log_nonneg one_le_two)) (sq_nonneg u)
      have h3 : √(2 * Real.log 2) ≤ 2 :=
        (Real.sqrt_le_sqrt (by linarith)).trans_eq sqrt_four_eq_two
      rw [Real.sqrt_sq hu] at h2
      have hmul : (σ : ℝ) * √(2 * Real.log 2 + u ^ 2) ≤ (σ : ℝ) * (2 * (1 + u)) :=
        mul_le_mul_of_nonneg_left (by linarith) σ.coe_nonneg
      linarith
    have hτ0_le : τ0 ≤ 2 * D * (1 + I) * (1 + u) := by
      have hN0_pos : (0 : ℝ) < N 0 := by exact_mod_cast (hT_card 0 ▸ (hT_ne 0).card_pos)
      have h1 : τ0 = D * √(2 * Real.log 2 + 2 * Real.log (N 0 : ℝ) + u ^ 2) := by
        dsimp only [τ0]
        rw [show 2 * ((Real.toNNReal D ^ 2 : ℝ≥0) : ℝ) * (Real.log (2 * (N 0 : ℝ)) + u ^ 2 / 2) =
          D ^ 2 * (2 * Real.log 2 + 2 * Real.log (N 0 : ℝ) + u ^ 2) by
            push_cast; rw [Real.coe_toNNReal D hD_nn, Real.log_mul two_ne_zero hN0_pos.ne']; ring,
          Real.sqrt_mul (sq_nonneg _), Real.sqrt_sq hD_nn]
      have h2 := sqrt_add_three_le (a := 2 * Real.log 2) (b := 2 * Real.log (N 0 : ℝ)) (c := u ^ 2)
        (mul_nonneg zero_le_two (Real.log_nonneg one_le_two))
        (mul_nonneg zero_le_two (Real.log_natCast_nonneg (N 0))) (sq_nonneg u)
      have h3 : √(2 * Real.log 2) ≤ 2 := (Real.sqrt_le_sqrt (by linarith)).trans_eq sqrt_four_eq_two
      have h4 : √(2 * Real.log (N 0 : ℝ)) ≤ 2 * I := by
        rw [Real.sqrt_mul zero_le_two]
        have hsq2 : √(2 : ℝ) ≤ 2 :=
          (Real.sqrt_le_sqrt (by norm_num : (2 : ℝ) ≤ 4)).trans_eq sqrt_four_eq_two
        have hI0 : √(Real.log (N 0 : ℝ)) ≤ I := by
          simpa [N, r, I] using sqrt_log_coveringNumber_one_le hE
        nlinarith [Real.sqrt_nonneg (Real.log (N 0 : ℝ))]
      rw [Real.sqrt_sq hu] at h2
      have hle_rad : √(2 * Real.log 2 + 2 * Real.log (N 0 : ℝ) + u ^ 2) ≤ 2 * (1 + I) * (1 + u) :=
        by nlinarith [show 0 ≤ I from ENNReal.toReal_nonneg]
      rw [h1]; exact (mul_le_mul_of_nonneg_left hle_rad hD_nn).trans_eq (by ring)
    have htotal_lt : τA + τ0 + ∑' m, dudleyTau Z m u < K * (1 + u) := by
      have hI_nn : 0 ≤ I := ENNReal.toReal_nonneg
      have hK_eq : K = 2 * (σ : ℝ) + 2 * D * (1 + I) + 12 * I + 25 := by
        simp only [K, dudleySupConst_def, max_eq_left σ.coe_nonneg, max_eq_left hD_nn,
          max_eq_left hI_nn]
      rw [hK_eq]; nlinarith [(dudleyTau_summable_and_le hE hu).2, σ.coe_nonneg]
    let BadSup : Set Ω := {ω | τA < |X z₀ ω|} ∪ {ω | ∃ x ∈ T 0, τ0 < |X x ω - X z₀ ω|} ∪ BadA u
    have hsub : {ω | K * (1 + u) ≤ ⨆ z : Z, |Y z ω|} ⊆ BadSup := fun ω hω_ge ↦ by
      by_contra hnot
      have h1 : |X z₀ ω| ≤ τA := not_lt.mp fun h ↦ hnot (Or.inl (Or.inl h))
      have h2 : ∀ x ∈ T 0, |X x ω - X z₀ ω| ≤ τ0 := fun x hx ↦
        not_lt.mp fun h ↦ hnot (Or.inl (Or.inr ⟨x, hx, h⟩))
      have h3 : ∀ m, ∀ p ∈ A m, |X p.1 ω - X p.2 ω| ≤ dudleyTau Z m u := fun m p hp ↦
        not_lt.mp fun h ↦ hnot (Or.inr (Set.mem_iUnion.mpr ⟨m, p, hp, h⟩))
      have hsup_le : ⨆ z : Z, |Y z ω| ≤ τA + τ0 + ∑' m, dudleyTau Z m u := ciSup_le fun z ↦ by
        by_cases hω2 : ω ∈ Ω₂
        · refine le_of_tendsto (hY_tendsto ω hω2 z).abs (Eventually.of_forall fun L ↦ ?_)
          have htel : X (π L z) ω = X z₀ ω + (X (π 0 z) ω - X z₀ ω) +
              ∑ m ∈ Finset.range L, (X (π (m + 1) z) ω - X (π m z) ω) := by
            rw [Finset.sum_range_sub (fun m ↦ X (π m z) ω) L]; ring
          rw [htel]
          exact (abs_add_le _ _).trans <|
            (add_le_add (abs_add_le _ _) (Finset.abs_sum_le_sum_abs _ _)).trans <|
              (add_le_add (add_le_add h1 (h2 _ (hπ_mem 0 z)))
                (Finset.sum_le_sum fun m _ ↦ h3 m _ (hA_mem m z))).trans <|
                add_le_add_right ((dudleyTau_summable_and_le hE hu).1.sum_le_tsum (Finset.range L)
                  fun _ _ ↦ Real.sqrt_nonneg _) _
        · have hY0 : Y z ω = 0 := by dsimp only [Y]; split_ifs; rfl
          rw [hY0, abs_zero]
          exact add_nonneg (add_nonneg (Real.sqrt_nonneg _) (Real.sqrt_nonneg _))
            (tsum_nonneg fun _ ↦ Real.sqrt_nonneg _)
      exact (lt_of_le_of_lt hsup_le htotal_lt).not_ge hω_ge
    have hT0_prob : μ.real {ω | ∃ x ∈ T 0, τ0 < |X x ω - X z₀ ω|} ≤ Real.exp (-u ^ 2 / 2) := by
      have hsubg : ∀ x ∈ T 0, HasSubgaussianMGF (fun ω ↦ X x ω - X z₀ ω) (Real.toNNReal D ^ 2) μ :=
        fun x _ ↦ (hX_inc.hasSubgaussianMGF_sub x z₀).mono <| pow_le_pow_left' (by
          rw [one_mul, ← NNReal.coe_le_coe, coe_nndist, Real.coe_toNNReal D hD_nn]
          exact Metric.dist_le_diam_of_mem hbdd_univ (Set.mem_univ x) (Set.mem_univ z₀)) 2
      have hsub0 : {ω | ∃ x ∈ T 0, τ0 < |X x ω - X z₀ ω|} ⊆
          {ω | √(2 * ((Real.toNNReal D ^ 2 : ℝ≥0) : ℝ) *
            (Real.log (2 * ((T 0).card : ℝ)) + u ^ 2 / 2)) <
            (T 0).sup' (hT_ne 0) (fun x ↦ |X x ω - X z₀ ω|)} := fun ω ⟨x, hx, hlt⟩ ↦ by
        rw [hT_card 0]; exact hlt.trans_le (Finset.le_sup' (fun y : Z ↦ |X y ω - X z₀ ω|) hx)
      exact (measureReal_mono hsub0).trans <|
        (measure_sup'_abs_gt_sqrt_le_of_hasSubgaussianMGF (hT_ne 0) hsubg (by positivity)).trans_eq
          (by ring_nf)
    have hAnchor : μ.real {ω | τA < |X z₀ ω|} ≤ Real.exp (-u ^ 2 / 2) := by
      simpa [τA, neg_div] using (hX_bdd z₀).measure_abs_gt_sqrt_le (δ := u ^ 2 / 2) (by positivity)
    calc μ.real {ω | K * (1 + u) ≤ ⨆ z : Z, |Y z ω|}
      _ ≤ μ.real ({ω | τA < |X z₀ ω|} ∪ {ω | ∃ x ∈ T 0, τ0 < |X x ω - X z₀ ω|} ∪ BadA u) :=
          measureReal_mono hsub
      _ ≤ μ.real {ω | τA < |X z₀ ω|} + μ.real {ω | ∃ x ∈ T 0, τ0 < |X x ω - X z₀ ω|} +
            μ.real (BadA u) :=
          (measureReal_union_le _ _).trans (add_le_add (measureReal_union_le _ _) le_rfl)
      _ ≤ 4 * Real.exp (-u ^ 2 / 2) := by
          linarith [hAnchor, hT0_prob, hBadA_prob u hu, Real.exp_pos (-u ^ 2 / 2)]
  have hsup_nn : ∀ ω, 0 ≤ ⨆ z : Z, |Y z ω| := fun ω ↦
    (abs_nonneg (Y z₀ ω)).trans (le_ciSup (hY_bdd ω) z₀)
  refine ⟨Y, hmod, huc, hsup_meas, hsup_tail,
    fun p hp ↦ eLpNorm_le_of_subgaussian_tail hsup_meas hsup_nn hK_pos hsup_tail hp,
    hasSubgaussianMGF_sub_integral_of_subgaussian_tail hsup_meas hsup_nn hK_pos hsup_tail⟩

/-- **Dudley Continuity and Uniform Supremum Bounds for Doob-Separable Processes**:
When the process `X` itself is Doob separable (`IsSeparableProcess X μ`), `X` has almost surely
continuous sample paths and its supremum $\sup_{z \in Z} |X_z|$ satisfies the exact same uniform
sub-Gaussian tail, $L^p$ moment, and centered sub-Gaussian MGF bounds. -/
theorem IsSubgaussianIncrementProcess.ae_continuous_and_bounds_of_isSeparableProcess
    [Nonempty Z] {μ : Measure Ω} [IsProbabilityMeasure μ] {X : Z → Ω → ℝ} {σ : ℝ≥0}
    (hX_inc : IsSubgaussianIncrementProcess X 1 μ)
    (hE : dudleyEntropyLinteg (Set.univ : Set Z) 1 < ⊤)
    (hX_bdd : ∀ z : Z, HasSubgaussianMGF (X z) (σ ^ 2) μ)
    (hX_sep : IsSeparableProcess X μ) :
    (∀ᵐ ω ∂μ, Continuous (fun z ↦ X z ω)) ∧
    (∀ u : ℝ, 0 ≤ u →
      μ.real {ω | dudleySupConst (dudleyEntropyLinteg (Set.univ : Set Z) 1).toReal
          (Metric.diam (Set.univ : Set Z)) σ * (1 + u) ≤ ⨆ z : Z, |X z ω|} ≤
        4 * Real.exp (-u ^ 2 / 2)) ∧
    (∀ p : ℝ, 1 ≤ p →
      eLpNorm (fun ω ↦ ⨆ z : Z, |X z ω|) (ENNReal.ofReal p) μ ≤
        ENNReal.ofReal (dudleyLpConst (dudleyEntropyLinteg (Set.univ : Set Z) 1).toReal
          (Metric.diam (Set.univ : Set Z)) σ * √p)) ∧
    HasSubgaussianMGF
      (fun ω ↦ (⨆ z : Z, |X z ω|) - ∫ ω', (⨆ z : Z, |X z ω'|) ∂μ)
      (dudleyMGFConst (dudleyEntropyLinteg (Set.univ : Set Z) 1).toReal
        (Metric.diam (Set.univ : Set Z)) σ) μ := by
  obtain ⟨Y, hmod, huc, _, htail, hlp, hmgf⟩ :=
    hX_inc.exists_continuous_modification_of_dudley hE hX_bdd
  have hY_cont : ∀ᵐ ω ∂μ, Continuous (fun z ↦ Y z ω) := ae_of_all _ fun ω ↦ (huc ω).continuous
  have hsup_ae : (fun ω ↦ ⨆ z : Z, |X z ω|) =ᵐ[μ] (fun ω ↦ ⨆ z : Z, |Y z ω|) :=
    (hX_sep.ae_eq_forall_of_ae_eq_continuous (fun z ↦ (hmod z).symm) hY_cont).mono fun ω hω ↦ by
      simp_rw [hω]
  refine ⟨hX_sep.ae_continuous_of_ae_eq_continuous (fun z ↦ (hmod z).symm) hY_cont,
    fun u hu ↦ ?_, fun p hp ↦ (eLpNorm_congr_ae hsup_ae).trans_le (hlp p hp), ?_⟩
  · let c := dudleySupConst (dudleyEntropyLinteg (Set.univ : Set Z) 1).toReal
      (Metric.diam (Set.univ : Set Z)) σ * (1 + u)
    have hset_ae : {ω | c ≤ ⨆ z : Z, |X z ω|} =ᵐ[μ] {ω | c ≤ ⨆ z : Z, |Y z ω|} :=
      hsup_ae.mono fun ω (hω : (⨆ z : Z, |X z ω|) = ⨆ z : Z, |Y z ω|) ↦ by
        simp only [Set.mem_ofPred_eq, hω]
    rw [measureReal_congr hset_ae]; exact htail u hu
  · rw [integral_congr_ae hsup_ae]; exact hmgf.congr (hsup_ae.mono fun ω hω ↦ by simp [hω])

end DudleyMain

/-! ### 5. Non-Vacuity and Sharpness Witnesses -/

section Witnesses

/-- Positive metric entropy witness: the unit interval `[0, 1]` has finite extended Dudley
entropy integral on `(0, 1]`. -/
theorem dudleyEntropyLinteg_Icc_zero_one_lt_top :
    dudleyEntropyLinteg (Set.univ : Set (Set.Icc (0 : ℝ) 1)) 1 < ⊤ := by
  have hcov : ∀ ε : ℝ, ε ∈ Set.Ioc (0 : ℝ) 1 →
      (metricEntropy (Set.univ : Set (Set.Icc (0 : ℝ) 1)) ε) ^ (1 / 2 : ℝ) ≤
        ENNReal.ofReal (√3 * ε ^ (-(1 / 2 : ℝ))) := fun ε hε ↦ by
    have hε0 : 0 < ε := hε.1
    let n : ℕ := Nat.floor (1 / ε) + 1
    have hn_pos : (0 : ℝ) < n := by positivity
    have hinv_le : (n : ℝ)⁻¹ ≤ ε := by
      have h1 : 1 < (n : ℝ) * ε :=
        (div_lt_iff₀ hε0).mp (by simpa [n] using Nat.lt_floor_add_one (1 / ε))
      rw [inv_le_iff_one_le_mul₀ hn_pos]; linarith
    have hn_le : (n : ℝ) + 1 ≤ 3 / ε := by
      have hfl : (Nat.floor (1 / ε) : ℝ) ≤ 1 / ε := Nat.floor_le (by positivity)
      have h1 : (1 : ℝ) ≤ 1 / ε := (one_le_div hε0).mpr hε.2
      simp only [n]; push_cast; linarith [show 3 / ε = 1 / ε + 1 / ε + 1 / ε by ring]
    let grid : Fin (n + 1) → Set.Icc (0 : ℝ) 1 := fun k ↦
      ⟨(k : ℝ) / (n : ℝ), div_nonneg (Nat.cast_nonneg _) hn_pos.le,
        (div_le_one hn_pos).mpr (by exact_mod_cast Nat.le_of_lt_succ k.isLt)⟩
    have hcover : Metric.IsCover (Real.toNNReal ε) Set.univ (Set.range grid) := fun x _ ↦ by
      let k : ℕ := min (Nat.floor ((n : ℝ) * (x : ℝ))) n
      have hk_lt : k < n + 1 := Nat.lt_succ_of_le (min_le_right _ _)
      refine ⟨grid ⟨k, hk_lt⟩, ⟨⟨k, hk_lt⟩, rfl⟩, ?_⟩
      change edist x (grid ⟨k, hk_lt⟩) ≤ (Real.toNNReal ε : ℝ≥0∞)
      rw [edist_dist, ← ENNReal.ofReal_coe_nnreal, Real.coe_toNNReal ε hε0.le]
      refine ENNReal.ofReal_le_ofReal ?_
      change |(x : ℝ) - (k : ℝ) / (n : ℝ)| ≤ ε
      have hk_le_nx : (k : ℝ) ≤ (n : ℝ) * (x : ℝ) := by
        rcases le_or_gt (Nat.floor ((n : ℝ) * (x : ℝ))) n with hle | hgt
        · simpa [k, min_eq_left hle] using Nat.floor_le (mul_nonneg hn_pos.le x.2.1)
        · have : (n : ℝ) < (Nat.floor ((n : ℝ) * (x : ℝ)) : ℝ) := by exact_mod_cast hgt
          simp only [k, min_eq_right hgt.le]; linarith [Nat.floor_le (mul_nonneg hn_pos.le x.2.1)]
      have hnx_le_k1 : (n : ℝ) * (x : ℝ) ≤ (k : ℝ) + 1 := by
        rcases le_or_gt (Nat.floor ((n : ℝ) * (x : ℝ))) n with hle | hgt
        · simp only [k, min_eq_left hle]; exact (Nat.lt_floor_add_one ((n : ℝ) * (x : ℝ))).le
        · simp only [k, min_eq_right hgt.le]; nlinarith [x.2.2]
      have hsub_nn : 0 ≤ (x : ℝ) - (k : ℝ) / (n : ℝ) := by
        rw [sub_nonneg, div_le_iff₀ hn_pos]; linarith
      have hsub_le : (x : ℝ) - (k : ℝ) / (n : ℝ) ≤ (n : ℝ)⁻¹ := by
        rw [inv_eq_one_div, sub_le_iff_le_add, ← add_div, le_div_iff₀ hn_pos]; linarith
      rw [abs_of_nonneg hsub_nn]; exact hsub_le.trans hinv_le
    have hcov_le : Metric.coveringNumber (Real.toNNReal ε) (Set.univ : Set (Set.Icc (0 : ℝ) 1)) ≤
        (n + 1 : ℕ) :=
      (hcover.coveringNumber_le_encard (Set.subset_univ _)).trans <| by
        rw [← Set.image_univ]; exact (Set.encard_image_le grid Set.univ).trans_eq (by simp)
    have hcov_ne : Metric.coveringNumber (Real.toNNReal ε) Set.univ ≠ ⊤ :=
      (hcov_le.trans_lt (ENat.natCast_lt_top (n + 1))).ne
    rw [metricEntropy_rpow_eq_ofReal_sqrt hcov_ne]
    refine ENNReal.ofReal_le_ofReal ?_
    have htoNat : ((Metric.coveringNumber (Real.toNNReal ε)
        (Set.univ : Set (Set.Icc (0 : ℝ) 1))).toNat : ℝ) ≤ 3 / ε :=
      (by exact_mod_cast ((ENat.toNat_le_toNat hcov_le (ENat.natCast_ne_top _)).trans_eq
        (ENat.toNat_natCast _)) : ((Metric.coveringNumber (Real.toNNReal ε)
          (Set.univ : Set (Set.Icc (0 : ℝ) 1))).toNat : ℝ) ≤ (n : ℝ) + 1).trans hn_le
    have hpos_cov : (0 : ℝ) < (Metric.coveringNumber (Real.toNNReal ε)
        (Set.univ : Set (Set.Icc (0 : ℝ) 1))).toNat :=
      Nat.cast_pos.mpr (Nat.pos_of_ne_zero fun h0 ↦
        (Metric.coveringNumber_pos_iff.mpr Set.univ_nonempty).ne'
          ((ENat.natCast_toNat hcov_ne).symm.trans (by simp [h0])))
    have hlog_le : Real.log ((Metric.coveringNumber (Real.toNNReal ε)
        (Set.univ : Set (Set.Icc (0 : ℝ) 1))).toNat : ℝ) ≤ 3 / ε :=
      (Real.log_le_log hpos_cov htoNat).trans
        ((Real.log_le_sub_one_of_pos (by positivity)).trans (by linarith))
    exact (Real.sqrt_le_sqrt hlog_le).trans_eq <| by
      rw [Real.sqrt_div (by norm_num), Real.rpow_neg hε0.le, ← Real.sqrt_eq_rpow, div_eq_mul_inv]
  have hint : IntegrableOn (fun ε : ℝ ↦ √3 * ε ^ (-(1 / 2 : ℝ))) (Set.Ioc 0 1) :=
    ((intervalIntegral.intervalIntegrable_rpow' (by norm_num : (-1 : ℝ) < -(1 / 2))).1).const_mul _
  refine (setLIntegral_mono' measurableSet_Ioc hcov).trans_lt ?_
  rw [← ofReal_integral_eq_lintegral_ofReal hint ((ae_restrict_mem measurableSet_Ioc).mono
    fun ε hε ↦ mul_nonneg (Real.sqrt_nonneg _) (Real.rpow_nonneg hε.1.le _))]
  exact ENNReal.ofReal_lt_top

/-- Negative metric entropy witness: the infinite discrete metric space `ℕ` has infinite extended
Dudley entropy integral on `(0, 1]`. -/
theorem dudleyEntropyLinteg_nat_eq_top :
    dudleyEntropyLinteg (Set.univ : Set ℕ) 1 = ⊤ := by
  have hcov_top : ∀ ε ∈ Set.Ioo (0 : ℝ) 1,
      Metric.coveringNumber (Real.toNNReal ε) (Set.univ : Set ℕ) = ⊤ := fun ε hε ↦ by
    simp only [Metric.coveringNumber, iInf_eq_top]; intro C _ hC_cov
    have hC_univ : C = Set.univ := Set.eq_univ_of_forall fun m ↦ by
      obtain ⟨n, hnC, hmn⟩ := Set.mem_iUnion₂.mp (hC_cov.subset_iUnion_closedBall (Set.mem_univ m))
      have hd : dist m n ≤ ε := by
        simpa [Real.coe_toNNReal ε hε.1.le] using Metric.mem_closedBall.mp hmn
      have heq : m = n := by
        by_contra hne
        have hpos : (1 : ℤ) ≤ |(m : ℤ) - n| :=
          Int.one_le_abs (sub_ne_zero.mpr (Int.ofNat_inj.not.mpr hne))
        have h1 : (1 : ℝ) ≤ dist m n := by
          rw [Nat.dist_eq]
          simpa [Int.cast_abs, Int.cast_sub] using
            (by exact_mod_cast hpos : (1 : ℝ) ≤ |(m : ℤ) - n|)
        linarith [hε.2]
      exact heq ▸ hnC
    rw [hC_univ, Set.encard_eq_top_iff]; exact Set.infinite_univ
  refine top_unique <| le_trans ?_ (lintegral_mono_set Set.Ioo_subset_Ioc_self)
  rw [← setLIntegral_congr_fun measurableSet_Ioo fun ε hε ↦ by
      rw [(metricEntropy_eq_top_iff Set.univ ε).mpr (hcov_top ε hε),
        ENNReal.top_rpow_of_pos (by norm_num)],
    setLIntegral_const, Real.volume_Ioo, sub_zero, ENNReal.ofReal_one, mul_one]

/-- Positive and negative non-vacuity / sharpness witness for Dudley's continuity theorem:
on the nontrivial space `[0, 1]` with `TauCeti.Probability.rademacherMeasure`, the process
`X t ω = (t : ℝ) * ω` satisfies all hypotheses (including finite Dudley entropy integral and
Doob separability) and therefore all conclusions of
`IsSubgaussianIncrementProcess.ae_continuous_and_bounds_of_isSeparableProcess`, whereas on `ℕ`
the extended Dudley entropy integral diverges to `⊤`. -/
theorem exists_nontrivial_dudley_continuity_witness :
    Nontrivial (Set.Icc (0 : ℝ) 1) ∧
    IsProbabilityMeasure TauCeti.Probability.rademacherMeasure ∧
    dudleyEntropyLinteg (Set.univ : Set (Set.Icc (0 : ℝ) 1)) 1 < ⊤ ∧
    dudleyEntropyLinteg (Set.univ : Set ℕ) 1 = ⊤ ∧
    (∃ X : Set.Icc (0 : ℝ) 1 → ℝ → ℝ,
      IsSubgaussianIncrementProcess X 1 TauCeti.Probability.rademacherMeasure ∧
      (∀ t, HasSubgaussianMGF (X t) (1 ^ 2) TauCeti.Probability.rademacherMeasure) ∧
      IsSeparableProcess X TauCeti.Probability.rademacherMeasure ∧
      (∀ᵐ ω ∂TauCeti.Probability.rademacherMeasure, Continuous (fun t ↦ X t ω)) ∧
      (∀ u : ℝ, 0 ≤ u →
        TauCeti.Probability.rademacherMeasure.real
            {ω | dudleySupConst (dudleyEntropyLinteg (Set.univ : Set (Set.Icc (0 : ℝ) 1)) 1).toReal
                (Metric.diam (Set.univ : Set (Set.Icc (0 : ℝ) 1))) (1 : ℝ≥0) * (1 + u) ≤
              ⨆ t : Set.Icc (0 : ℝ) 1, |X t ω|} ≤
          4 * Real.exp (-u ^ 2 / 2))) := by
  have hnt : Nontrivial (Set.Icc (0 : ℝ) 1) :=
    ⟨⟨⟨0, le_rfl, zero_le_one⟩, ⟨1, zero_le_one, le_rfl⟩,
      fun h ↦ by norm_num [Subtype.ext_iff] at h⟩⟩
  let X : Set.Icc (0 : ℝ) 1 → ℝ → ℝ := fun t ω ↦ (t : ℝ) * ω
  have hX_inc : IsSubgaussianIncrementProcess X 1 TauCeti.Probability.rademacherMeasure := by
    refine ⟨fun _ ↦ measurable_const.mul measurable_id, fun t s ↦ ?_⟩
    have hpar : NNReal.mk (((t : ℝ) - (s : ℝ)) ^ 2) (sq_nonneg _) * 1 = (1 * nndist t s) ^ 2 :=
      NNReal.coe_injective (by
        push_cast; rw [Subtype.dist_eq, Real.dist_eq, one_mul, mul_one, sq_abs])
    exact (hpar ▸ hasSubgaussianMGF_id_rademacherMeasure.const_mul ((t : ℝ) - (s : ℝ))).congr
      (ae_of_all _ fun ω ↦ by simp [X, sub_mul])
  have hX_bdd : ∀ t : Set.Icc (0 : ℝ) 1,
      HasSubgaussianMGF (X t) (1 ^ 2) TauCeti.Probability.rademacherMeasure := fun t ↦ by
    have hle : NNReal.mk ((t : ℝ) ^ 2) (sq_nonneg _) * 1 ≤ 1 ^ 2 := by
      rw [← NNReal.coe_le_coe]; push_cast; nlinarith [t.2.1, t.2.2]
    exact (hasSubgaussianMGF_id_rademacherMeasure.const_mul (t : ℝ)).mono hle
  have hX_sep : IsSeparableProcess X TauCeti.Probability.rademacherMeasure :=
    isSeparableProcess_of_ae_continuous (ae_of_all _ fun _ ↦
      continuous_subtype_val.mul continuous_const)
  have hmain := hX_inc.ae_continuous_and_bounds_of_isSeparableProcess
    dudleyEntropyLinteg_Icc_zero_one_lt_top hX_bdd hX_sep
  exact ⟨hnt, inferInstance, dudleyEntropyLinteg_Icc_zero_one_lt_top,
    dudleyEntropyLinteg_nat_eq_top, ⟨X, hX_inc, hX_bdd, hX_sep, hmain.1, hmain.2.1⟩⟩

end Witnesses

end ProbabilityTheory
