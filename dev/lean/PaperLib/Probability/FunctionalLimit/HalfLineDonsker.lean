module

public import PaperLib.Probability.FunctionalLimit.TimeChange
public import TauCeti.Probability.Distributions.Rademacher.Basic

import PaperLib.Probability.FunctionalLimit.MaximalInequality
import PaperLib.Probability.SkorokhodSpace.Convergence
import PaperLib.Probability.SkorokhodSpace.Cylindrical
import TauCeti.Probability.Independence.InfinitePi

/-!
# Half-Line Step Paths and the i.i.d. $L^2$ Donsker Functional Central Limit Theorem

This module builds half-line càdlàg partial-sum paths on $D([0, \infty), \mathbb{R})$
(`SkorokhodSpace ℝ`) and proves the half-line i.i.d. $L^2$ Donsker invariance principle together
with active non-vacuity and sharpness witnesses:

1. **Half-line step paths and i.i.d. $L^2$ Donsker FCLT**:
   `isCadlag_nat_of_monotone_isRightContinuous`, `cadlagStepPath`, `cadlagFloorSumPath`,
   `cadlagFloorLinearDriftPath`, their measurability and a.e.-measurability properties, and
   convergence in distribution to `SkorokhodSpace.ofContinuous ∘ gluedWienerPath` in both centered
   floor-sum and linear-drift forms.
2. **Active non-vacuity and sharpness witnesses**: i.i.d. Rademacher Donsker FCLT and deterministic
   discontinuous step-path / time-change witness (`exists_halfLine_iid_donsker_witness`), together
   with non-convergence sharpness counterexamples for non-centered drift (`μ ≠ P[X 0]`) and
   degenerate variance (`σ = 0`) (`exists_halfLine_donsker_nonconvergence_witness`).

## Main declarations

* `ProbabilityTheory.isCadlag_nat_of_monotone_isRightContinuous`,
  `ProbabilityTheory.isCadlag_cadlagStepPath`,
  `ProbabilityTheory.cadlagStepPath`,
  `ProbabilityTheory.measurable_cadlagStepPath_of_fun`,
  `ProbabilityTheory.measurable_cadlagStepPath`,
  `ProbabilityTheory.aemeasurable_cadlagStepPath`
* `ProbabilityTheory.cadlagFloorSumPath`, `ProbabilityTheory.cadlagFloorLinearDriftPath`,
  `ProbabilityTheory.tendstoInDistribution_cadlagFloorSumPath_of_iid`,
  `ProbabilityTheory.tendstoInDistribution_cadlagFloorLinearDriftPath_of_iid`
* `ProbabilityTheory.exists_halfLine_iid_donsker_witness`,
  `ProbabilityTheory.exists_halfLine_donsker_nonconvergence_witness`
-/

public section

noncomputable section

open Filter MeasureTheory Set TopologicalSpace
open scoped ENNReal NNReal Topology

namespace ProbabilityTheory

/-! ### 1. Half-Line Step Paths and i.i.d. $L^2$ Donsker FCLT -/

section HalfLineStepAndDonsker

/-- Any monotone right-continuous counting function `c : ℝ≥0 → ℕ` is càdlàg on `ℝ≥0`. -/
lemma isCadlag_nat_of_monotone_isRightContinuous {c : ℝ≥0 → ℕ} (hc_mono : Monotone c)
    (hc_rc : IsRightContinuous c) : IsCadlag c where
  isRightContinuous := hc_rc
  tendsto_nhdsLT t := by
    rcases eq_or_lt_of_le (zero_le : (0 : ℝ≥0) ≤ t) with rfl | ht
    · refine ⟨c 0, ?_⟩
      rw [show (𝓝[<] (0 : ℝ≥0)) = ⊥ by
        rw [show Set.Iio (0 : ℝ≥0) = ∅ by ext x; simp, nhdsWithin_empty]]
      exact tendsto_bot
    · have hne : (c '' Set.Iio t).Nonempty := ⟨c 0, 0, ht, rfl⟩
      have hbdd : BddAbove (c '' Set.Iio t) := ⟨c t, by rintro _ ⟨s, hs, rfl⟩; exact hc_mono hs.le⟩
      obtain ⟨s₀, hs₀_lt, hs₀_eq⟩ := Nat.sSup_mem hne hbdd
      refine ⟨sSup (c '' Set.Iio t), tendsto_const_nhds.congr' ?_⟩
      filter_upwards [Ioo_mem_nhdsLT hs₀_lt] with s hs
      exact (le_antisymm (le_csSup hbdd ⟨s, hs.2, rfl⟩) (hs₀_eq ▸ hc_mono hs.1.le)).symm

/-- A scaled partial-sum step function with linear drift driven by a monotone right-continuous
counting function `c : ℝ≥0 → ℕ` is càdlàg. -/
lemma isCadlag_cadlagStepPath {a b : ℝ} {c : ℝ≥0 → ℕ} (hc_mono : Monotone c)
    (hc_rc : IsRightContinuous c) (x : ℕ → ℝ) :
    IsCadlag (fun t : ℝ≥0 ↦ a * ((∑ j ∈ Finset.range (c t), x j) - b * (t : ℝ))) :=
  ((((isCadlag_nat_of_monotone_isRightContinuous hc_mono hc_rc).continuous_comp
    (continuous_of_discreteTopology (f := fun n ↦ ∑ j ∈ Finset.range n, x j))).sub
    ((continuous_const.mul NNReal.continuous_coe).isCadlag)).const_smul a)

/-- General step-plus-linear-drift path in `SkorokhodSpace ℝ`. -/
def cadlagStepPath (a b : ℝ) (c : ℝ≥0 → ℕ) (hc_mono : Monotone c)
    (hc_rc : IsRightContinuous c) (x : ℕ → ℝ) : SkorokhodSpace ℝ :=
  ⟨fun t ↦ a * ((∑ j ∈ Finset.range (c t), x j) - b * (t : ℝ)),
    isCadlag_cadlagStepPath hc_mono hc_rc x⟩

theorem cadlagStepPath_def (a b : ℝ) (c : ℝ≥0 → ℕ) (hc_mono : Monotone c)
    (hc_rc : IsRightContinuous c) (x : ℕ → ℝ) :
    cadlagStepPath a b c hc_mono hc_rc x =
      ⟨fun t ↦ a * ((∑ j ∈ Finset.range (c t), x j) - b * (t : ℝ)),
        isCadlag_cadlagStepPath hc_mono hc_rc x⟩ := by rfl

@[simp, grind =]
theorem cadlagStepPath_apply (a b : ℝ) (c : ℝ≥0 → ℕ) (hc_mono : Monotone c)
    (hc_rc : IsRightContinuous c) (x : ℕ → ℝ) (t : ℝ≥0) :
    cadlagStepPath a b c hc_mono hc_rc x t =
      a * ((∑ j ∈ Finset.range (c t), x j) - b * (t : ℝ)) := by rfl

/-- Measurability of a random `cadlagStepPath` driven by a random counting process `c` and
measurable summands `X`. -/
theorem measurable_cadlagStepPath_of_fun {Ω : Type*} [MeasurableSpace Ω] {a b : ℝ}
    {c : ℝ≥0 → Ω → ℕ} (hc_meas : ∀ t, Measurable (c t))
    (hc_mono : ∀ ω, Monotone (fun t ↦ c t ω)) (hc_rc : ∀ ω, IsRightContinuous (fun t ↦ c t ω))
    {X : ℕ → Ω → ℝ} (hX : ∀ j, Measurable (X j)) :
    Measurable (fun ω ↦ cadlagStepPath a b (fun t ↦ c t ω) (hc_mono ω) (hc_rc ω)
      (fun j ↦ X j ω)) := by
  rw [SkorokhodSpace.measurable_iff_eval]; intro t; simp only [cadlagStepPath_apply]
  have hsum : Measurable (fun ω ↦ ∑ j ∈ Finset.range (c t ω), X j ω) := by
    let F (k : ℕ) (ω : Ω) : ℝ := ∑ j ∈ Finset.range k, X j ω
    have hF (k : ℕ) : Measurable (F k) := Finset.measurable_fun_sum _ fun j _ ↦ hX j
    intro s hs
    rw [show (fun ω ↦ F (c t ω) ω) ⁻¹' s = ⋃ k : ℕ, ({ω | c t ω = k} ∩ F k ⁻¹' s) by
      ext ω; simp only [Set.mem_preimage, Set.mem_iUnion, Set.mem_inter_iff, Set.mem_ofPred_eq]
      exact ⟨fun h ↦ ⟨c t ω, rfl, h⟩, fun ⟨k, hk, h⟩ ↦ hk ▸ h⟩]
    exact MeasurableSet.iUnion fun k ↦ (hc_meas t (measurableSet_singleton k)).inter (hF k hs)
  exact measurable_const.mul (hsum.sub measurable_const)

/-- Measurability of `cadlagStepPath` with a deterministic counting clock `c` and measurable
summands `X`. -/
@[fun_prop]
theorem measurable_cadlagStepPath {Ω : Type*} [MeasurableSpace Ω] {a b : ℝ} {c : ℝ≥0 → ℕ}
    (hc_mono : Monotone c) (hc_rc : IsRightContinuous c)
    {X : ℕ → Ω → ℝ} (hX : ∀ j, Measurable (X j)) :
    Measurable (fun ω ↦ cadlagStepPath a b c hc_mono hc_rc (fun j ↦ X j ω)) :=
  measurable_cadlagStepPath_of_fun (fun _ ↦ measurable_const) (fun _ ↦ hc_mono) (fun _ ↦ hc_rc) hX

/-- `P`-a.e. measurability of `cadlagStepPath` with a deterministic counting clock `c` and `P`-a.e.
measurable summands `X`. -/
@[fun_prop]
theorem aemeasurable_cadlagStepPath {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {a b : ℝ}
    {c : ℝ≥0 → ℕ} (hc_mono : Monotone c) (hc_rc : IsRightContinuous c)
    {X : ℕ → Ω → ℝ} (hX : ∀ j, AEMeasurable (X j) P) :
    AEMeasurable (fun ω ↦ cadlagStepPath a b c hc_mono hc_rc (fun j ↦ X j ω)) P :=
  SkorokhodSpace.aemeasurable_iff_eval.mpr fun _ ↦
    ((Finset.aemeasurable_fun_sum _ fun j _ ↦ hX j).sub aemeasurable_const).const_mul a

/-- For `a ≥ 0`, the scaled floor clock `t ↦ ⌊a * t⌋₊` is nondecreasing on `ℝ≥0`. -/
lemma monotone_floor_mul {a : ℝ} (ha : 0 ≤ a) :
    Monotone (fun t : ℝ≥0 ↦ ⌊a * (t : ℝ)⌋₊) := fun _ _ hst ↦
  Nat.floor_mono (mul_le_mul_of_nonneg_left (NNReal.coe_le_coe.mpr hst) ha)

/-- For `a ≥ 0`, the scaled floor clock `t ↦ ⌊a * t⌋₊` is right-continuous on `ℝ≥0`. -/
lemma isRightContinuous_floor_mul {a : ℝ} (ha : 0 ≤ a) :
    IsRightContinuous (fun t : ℝ≥0 ↦ ⌊a * (t : ℝ)⌋₊) :=
  (isCadlag_floor_mul (id : ℕ → ℕ) ha).isRightContinuous

/-- Centered half-line floor partial-sum path `t ↦ s * ∑ j ∈ Finset.range ⌊a * t⌋₊, (x j - μ)`. -/
def cadlagFloorSumPath (a s μ : ℝ) (ha : 0 ≤ a) (x : ℕ → ℝ) : SkorokhodSpace ℝ :=
  cadlagStepPath s 0 (fun t ↦ ⌊a * (t : ℝ)⌋₊) (monotone_floor_mul ha)
    (isRightContinuous_floor_mul ha) (fun j ↦ x j - μ)

theorem cadlagFloorSumPath_def (a s μ : ℝ) (ha : 0 ≤ a) (x : ℕ → ℝ) :
    cadlagFloorSumPath a s μ ha x =
      cadlagStepPath s 0 (fun t ↦ ⌊a * (t : ℝ)⌋₊) (monotone_floor_mul ha)
        (isRightContinuous_floor_mul ha) (fun j ↦ x j - μ) := by rfl

@[simp, grind =]
theorem cadlagFloorSumPath_apply (a s μ : ℝ) (ha : 0 ≤ a) (x : ℕ → ℝ) (t : ℝ≥0) :
    cadlagFloorSumPath a s μ ha x t = s * ∑ j ∈ Finset.range ⌊a * (t : ℝ)⌋₊, (x j - μ) := by
  simp [cadlagFloorSumPath_def]

/-- Measurability of `cadlagFloorSumPath` for measurable summands `X`. -/
@[fun_prop]
theorem measurable_cadlagFloorSumPath {Ω : Type*} [MeasurableSpace Ω] (a s μ : ℝ) (ha : 0 ≤ a)
    {X : ℕ → Ω → ℝ} (hX : ∀ j, Measurable (X j)) :
    Measurable (fun ω ↦ cadlagFloorSumPath a s μ ha (fun j ↦ X j ω)) :=
  measurable_cadlagStepPath (monotone_floor_mul ha) (isRightContinuous_floor_mul ha)
    fun j ↦ (hX j).sub_const μ

/-- `P`-a.e. measurability of `cadlagFloorSumPath` for `P`-a.e. measurable summands `X`. -/
@[fun_prop]
theorem aemeasurable_cadlagFloorSumPath {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (a s μ : ℝ) (ha : 0 ≤ a) {X : ℕ → Ω → ℝ} (hX : ∀ j, AEMeasurable (X j) P) :
    AEMeasurable (fun ω ↦ cadlagFloorSumPath a s μ ha (fun j ↦ X j ω)) P :=
  aemeasurable_cadlagStepPath (monotone_floor_mul ha) (isRightContinuous_floor_mul ha)
    fun j ↦ (hX j).sub_const μ

/-- Linear-drift half-line floor partial-sum path
`t ↦ s * ((∑ j ∈ Finset.range ⌊a * t⌋₊, x j) - μ * a * t)`. -/
def cadlagFloorLinearDriftPath (a s μ : ℝ) (ha : 0 ≤ a) (x : ℕ → ℝ) : SkorokhodSpace ℝ :=
  cadlagStepPath s (μ * a) (fun t ↦ ⌊a * (t : ℝ)⌋₊) (monotone_floor_mul ha)
    (isRightContinuous_floor_mul ha) x

theorem cadlagFloorLinearDriftPath_def (a s μ : ℝ) (ha : 0 ≤ a) (x : ℕ → ℝ) :
    cadlagFloorLinearDriftPath a s μ ha x =
      cadlagStepPath s (μ * a) (fun t ↦ ⌊a * (t : ℝ)⌋₊) (monotone_floor_mul ha)
        (isRightContinuous_floor_mul ha) x := by rfl

@[simp, grind =]
theorem cadlagFloorLinearDriftPath_apply (a s μ : ℝ) (ha : 0 ≤ a) (x : ℕ → ℝ) (t : ℝ≥0) :
    cadlagFloorLinearDriftPath a s μ ha x t =
      s * ((∑ j ∈ Finset.range ⌊a * (t : ℝ)⌋₊, x j) - μ * a * (t : ℝ)) := by
  simp [cadlagFloorLinearDriftPath_def, mul_assoc]

/-- Measurability of `cadlagFloorLinearDriftPath` for measurable summands `X`. -/
@[fun_prop]
theorem measurable_cadlagFloorLinearDriftPath {Ω : Type*} [MeasurableSpace Ω] (a s μ : ℝ)
    (ha : 0 ≤ a) {X : ℕ → Ω → ℝ} (hX : ∀ j, Measurable (X j)) :
    Measurable (fun ω ↦ cadlagFloorLinearDriftPath a s μ ha (fun j ↦ X j ω)) :=
  measurable_cadlagStepPath (monotone_floor_mul ha) (isRightContinuous_floor_mul ha) hX

/-- `P`-a.e. measurability of `cadlagFloorLinearDriftPath` for `P`-a.e. measurable summands `X`. -/
@[fun_prop]
theorem aemeasurable_cadlagFloorLinearDriftPath {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (a s μ : ℝ) (ha : 0 ≤ a) {X : ℕ → Ω → ℝ} (hX : ∀ j, AEMeasurable (X j) P) :
    AEMeasurable (fun ω ↦ cadlagFloorLinearDriftPath a s μ ha (fun j ↦ X j ω)) P :=
  aemeasurable_cadlagStepPath (monotone_floor_mul ha) (isRightContinuous_floor_mul ha) hX

private lemma scaleUnitIntervalToRay_donskerWalk_sub_cadlagFloorSumPath_le
    {m : ℕ} (hm : 1 ≤ m) {a σ : ℝ} (ha : 0 < a) (hσ : 0 < σ) (μ : ℝ) (x : ℕ → ℝ)
    {t : ℝ≥0} (ht : t ≤ (m : ℝ≥0)) :
    let k : ℕ := ⌊(m : ℝ) * a⌋₊
    let γ : C(unitInterval, ℝ) := (σ * √((m : ℝ) * a))⁻¹ • brokenLine k (fun j ↦ x j - μ)
    |scaleUnitIntervalToRay (m : ℝ≥0) γ t -
        cadlagFloorSumPath a (σ * √a)⁻¹ μ ha.le x t| ≤
      (σ * √a)⁻¹ * (2 * (((Finset.range (k + 2)).sup fun j ↦ ‖x j - μ‖₊ : ℝ≥0) : ℝ)) := by
  intro k γ; have hm_pos : (0 : ℝ) < m := Nat.cast_pos.mpr hm
  let u : unitInterval := ⟨(t : ℝ) / (m : ℝ), div_nonneg t.coe_nonneg hm_pos.le,
    (div_le_one hm_pos).mpr (NNReal.coe_le_coe.mpr ht)⟩
  have hscale : scaleUnitIntervalToRay (m : ℝ≥0) γ t =
      (σ * √a)⁻¹ * brokenLine k (fun j ↦ x j - μ) u := by
    rw [scaleUnitIntervalToRay_apply_of_le (Nat.cast_ne_zero.mpr (by omega)) γ ht]
    change √(m : ℝ) * ((σ * √((m : ℝ) * a))⁻¹ * brokenLine k (fun j ↦ x j - μ) u) = _
    rw [← mul_assoc, Real.sqrt_mul hm_pos.le]
    field_simp [hσ.ne', (Real.sqrt_pos.mpr hm_pos).ne', (Real.sqrt_pos.mpr ha).ne']
  rw [hscale, cadlagFloorSumPath_apply, ← mul_sub, abs_mul,
    abs_of_pos (inv_pos.mpr (mul_pos hσ (Real.sqrt_pos.mpr ha)))]
  refine mul_le_mul_of_nonneg_left ?_ (inv_nonneg.mpr (mul_pos hσ (Real.sqrt_pos.mpr ha)).le)
  let q : ℕ := ⌊(k : ℝ) * (u : ℝ)⌋₊; let r : ℕ := ⌊a * (t : ℝ)⌋₊
  have hku_le : (k : ℝ) * (u : ℝ) ≤ a * (t : ℝ) := by
    calc (k : ℝ) * ((t : ℝ) / (m : ℝ)) ≤ ((m : ℝ) * a) * ((t : ℝ) / (m : ℝ)) :=
        mul_le_mul_of_nonneg_right (Nat.floor_le (by positivity))
          (div_nonneg t.coe_nonneg hm_pos.le)
      _ = a * (t : ℝ) := by field_simp [hm_pos.ne']
  have hku_gt : a * (t : ℝ) - 1 < (k : ℝ) * (u : ℝ) := by
    have hk_gt : (m : ℝ) * a - 1 < (k : ℝ) := sub_lt_iff_lt_add.mpr (Nat.lt_floor_add_one _)
    rcases eq_or_lt_of_le u.2.1 with hu0 | hu_pos
    · have ht0 : (t : ℝ) = 0 := (div_eq_zero_iff.mp hu0.symm).resolve_right hm_pos.ne'
      simp [ht0, ← hu0]
    · have h2 : a * (t : ℝ) - (u : ℝ) = ((m : ℝ) * a - 1) * (u : ℝ) := by
        change a * (t : ℝ) - (t : ℝ) / (m : ℝ) = ((m : ℝ) * a - 1) * ((t : ℝ) / (m : ℝ))
        field_simp [hm_pos.ne']
      linarith [u.2.2, mul_lt_mul_of_pos_right hk_gt hu_pos]
  have hq_le_r : q ≤ r := Nat.floor_mono hku_le
  have hr_le_q1 : r ≤ q + 1 := by
    by_contra! hgt
    have h1 : ((q + 2 : ℕ) : ℝ) ≤ (r : ℝ) := Nat.cast_le.mpr hgt
    have h2 : (r : ℝ) ≤ a * (t : ℝ) := Nat.floor_le (mul_nonneg ha.le t.coe_nonneg)
    have h3 : (k : ℝ) * (u : ℝ) < ((q + 1 : ℕ) : ℝ) := by
      simpa using Nat.lt_floor_add_one ((k : ℝ) * (u : ℝ))
    push_cast at h1 h3; linarith
  let supBd : ℝ := (((Finset.range (k + 2)).sup fun j ↦ ‖x j - μ‖₊ : ℝ≥0) : ℝ)
  have hq_lt : q < k + 2 :=
    (Nat.floor_le_of_le (mul_le_of_le_one_right (Nat.cast_nonneg k) u.2.2)).trans_lt (by omega)
  have hrem : |brokenLine k (fun j ↦ x j - μ) u - ∑ j ∈ Finset.range q, (x j - μ)| ≤ supBd := by
    have h0 := norm_brokenLine_sub_sum_range_le k (fun j ↦ x j - μ) u; rw [Real.norm_eq_abs] at h0
    exact h0.trans (NNReal.coe_le_coe.mpr (Finset.le_sup (f := fun j ↦ ‖x j - μ‖₊)
      (Finset.mem_range.mpr hq_lt)))
  have hstep : |∑ j ∈ Finset.range q, (x j - μ) - ∑ j ∈ Finset.range r, (x j - μ)| ≤ supBd := by
    rcases Nat.eq_or_lt_of_le hq_le_r with heq | hlt
    · rw [heq, sub_self, abs_zero]; exact NNReal.coe_nonneg _
    · have hqr : r = q + 1 := by omega
      rw [hqr, Finset.sum_range_succ, sub_add_eq_sub_sub, sub_self, zero_sub, abs_neg]
      exact NNReal.coe_le_coe.mpr (Finset.le_sup (f := fun j ↦ ‖x j - μ‖₊)
        (Finset.mem_range.mpr (by omega : q < k + 2)))
  calc |brokenLine k (fun j ↦ x j - μ) u - ∑ j ∈ Finset.range r, (x j - μ)|
    _ = dist (brokenLine k (fun j ↦ x j - μ) u) (∑ j ∈ Finset.range r, (x j - μ)) :=
      (Real.dist_eq _ _).symm
    _ ≤ dist (brokenLine k (fun j ↦ x j - μ) u) (∑ j ∈ Finset.range q, (x j - μ)) +
        dist (∑ j ∈ Finset.range q, (x j - μ)) (∑ j ∈ Finset.range r, (x j - μ)) :=
      dist_triangle _ _ _
    _ ≤ supBd + supBd := add_le_add hrem hstep
    _ = 2 * supBd := by ring

private lemma tendsto_scaled_brokenLine_wienerMeasure {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {X : ℕ → Ω → ℝ}
    (hindep : iIndepFun X P) (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    (hL2 : MemLp (X 0) 2 P) {σ : ℝ} (hσ : 0 < σ) (hvar : Var[X 0; P] = σ ^ 2)
    {a : ℕ → ℝ} (ha : Tendsto a atTop atTop) {m : ℕ} (hm : 1 ≤ m) :
    Tendsto (β := ProbabilityMeasure C(unitInterval, ℝ))
      (fun n ↦ (P.map (fun ω ↦ (σ * √((m : ℝ) * a n))⁻¹ •
        brokenLine ⌊(m : ℝ) * a n⌋₊ (fun j ↦ X j ω - P[X 0]))).toProbabilityMeasure)
      atTop (𝓝 stdWienerMeasure) := by
  let k (n : ℕ) : ℕ := ⌊(m : ℝ) * a n⌋₊
  let v : ℝ≥0 := ⟨σ ^ 2, sq_nonneg σ⟩
  have hma : Tendsto (fun n ↦ (m : ℝ) * a n) atTop atTop := ha.const_mul_atTop (Nat.cast_pos.mpr hm)
  have hk_tend : Tendsto k atTop atTop := tendsto_nat_floor_atTop.comp hma
  have hY_var : Var[X 0; P] = (v : ℝ) := by rw [hvar]; rfl
  have hdonsk := (tendsto_donskerWalk_sub_mean_of_variance hindep hident hL2 hY_var).comp hk_tend
  have hscaled : Tendsto (β := ProbabilityMeasure C(unitInterval, ℝ))
      (fun n ↦ (P.map (fun ω ↦ σ⁻¹ •
        donskerWalk (k n) (fun j ω' ↦ X j ω' - P[X 0]) ω)).toProbabilityMeasure)
      atTop (𝓝 stdWienerMeasure) := by
    have hsmul := ProbabilityMeasure.tendsto_map_of_tendsto_of_continuous _ _ hdonsk
      (continuous_const_smul σ⁻¹)
    have hv_smul : (wienerMeasure v).map (fun x : C(unitInterval, ℝ) ↦ σ⁻¹ • x) =
        stdWienerMeasure := by
      rw [map_smul_wienerMeasure]
      congr 1; ext; rw [NNReal.coe_mul, Real.coe_toNNReal _ (sq_nonneg _), NNReal.coe_one]
      change σ⁻¹ ^ 2 * σ ^ 2 = 1; field_simp [hσ.ne']
    rw [hv_smul] at hsmul
    refine hsmul.congr fun n ↦ ProbabilityMeasure.toMeasure_injective ?_
    rw [ProbabilityMeasure.toMeasure_map]
    change (P.map (donskerWalk (k n) fun j ω' ↦ X j ω' - P[X 0])).map (fun x ↦ σ⁻¹ • x) =
      P.map (fun ω ↦ σ⁻¹ • donskerWalk (k n) (fun j ω' ↦ X j ω' - P[X 0]) ω)
    exact AEMeasurable.map_map_of_aemeasurable (measurable_const_smul σ⁻¹).aemeasurable
      (aemeasurable_donskerWalk fun j ↦ (hident j).aemeasurable_fst.sub_const _)
  let W₀ (n : ℕ) (ω : Ω) : C(unitInterval, ℝ) :=
    σ⁻¹ • donskerWalk (k n) (fun j ω' ↦ X j ω' - P[X 0]) ω
  let c_seq (n : ℕ) (_ : Ω) : ℝ := √(k n : ℝ) / √((m : ℝ) * a n)
  have hc_tend : Tendsto (fun n ↦ √(k n : ℝ) / √((m : ℝ) * a n)) atTop (𝓝 1) := by
    have hratio : Tendsto (fun n ↦ (k n : ℝ) / ((m : ℝ) * a n)) atTop (𝓝 1) := by
      have hlo : Tendsto (fun n ↦ 1 - ((m : ℝ) * a n)⁻¹) atTop (𝓝 1) := by
        simpa [sub_zero] using (tendsto_const_nhds (x := (1 : ℝ))).sub hma.inv_tendsto_atTop
      refine tendsto_of_tendsto_of_tendsto_of_le_of_le' hlo tendsto_const_nhds ?_ ?_
      · filter_upwards [hma.eventually_gt_atTop 0] with n hn
        rw [le_div_iff₀ hn, sub_mul, one_mul, inv_mul_cancel₀ hn.ne']
        linarith [Nat.lt_floor_add_one ((m : ℝ) * a n)]
      · filter_upwards [hma.eventually_gt_atTop 0] with n hn
        exact (div_le_one hn).mpr (Nat.floor_le hn.le)
    have hsqrt : Tendsto (fun n ↦ √((k n : ℝ) / ((m : ℝ) * a n))) atTop (𝓝 1) := by
      simpa using hratio.sqrt
    refine hsqrt.congr' ?_
    filter_upwards [hma.eventually_gt_atTop 0] with n _
    exact Real.sqrt_div (Nat.cast_nonneg _) _
  have hsmul2 := ProbabilityMeasure.tendsto_smul_of_tendsto_measure_abs_sub_ge (W := W₀)
    (c_seq := c_seq) (c := (1 : ℝ)) (fun n ↦ (measurable_const_smul σ⁻¹).comp_aemeasurable
      (aemeasurable_donskerWalk (X := fun j ω' ↦ X j ω' - P[X 0])
        fun j ↦ (hident j).aemeasurable_fst.sub_const _))
    hscaled (fun _ ↦ aemeasurable_const) fun ε hε ↦ tendsto_const_nhds.congr' <| by
      filter_upwards [hc_tend.eventually (Metric.ball_mem_nhds 1 hε)] with n hn
      rw [Real.dist_eq] at hn
      rw [show {ω : Ω | ε ≤ |c_seq n ω - 1|} = ∅ from Set.eq_empty_of_subset_empty fun _ hω ↦
        absurd (hω.trans_lt hn) (lt_irrefl _), measure_empty]
  rw [show (stdWienerMeasure.map fun x : C(unitInterval, ℝ) ↦ (1 : ℝ) • x) = stdWienerMeasure by
    refine ProbabilityMeasure.toMeasure_injective ?_
    simp [one_smul, ProbabilityMeasure.toMeasure_map]] at hsmul2
  refine hsmul2.congr' ?_
  filter_upwards [hma.eventually_gt_atTop 0, hk_tend.eventually (Filter.Ici_mem_atTop 1)]
    with n hn hkn
  refine ProbabilityMeasure.toMeasure_injective ?_
  rw [Measure.coe_toProbabilityMeasure, Measure.coe_toProbabilityMeasure]
  refine congrArg (fun f ↦ P.map f) (funext fun ω ↦ ?_)
  dsimp only [c_seq, W₀]
  rw [donskerWalk_def]
  rw [smul_smul, smul_smul, show (√(k n : ℝ) / √((m : ℝ) * a n)) * σ⁻¹ * (√(k n : ℝ))⁻¹ =
      (σ * √((m : ℝ) * a n))⁻¹ by
    field_simp [hσ.ne', (Real.sqrt_pos.mpr (Nat.cast_pos.mpr hkn)).ne',
      (Real.sqrt_pos.mpr hn).ne']]

/-- **Half-line i.i.d. $L^2$ Donsker Functional CLT (centered floor-sum form)**: for i.i.d.
square-integrable random variables `X` with positive standard deviation `σ` and any scale sequence
`a n → ∞` (`a n ≥ 0`), the centered càdlàg floor partial-sum processes converge in distribution in
`SkorokhodSpace ℝ` to the half-line glued Brownian path. -/
theorem tendstoInDistribution_cadlagFloorSumPath_of_iid
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {X : ℕ → Ω → ℝ} (hindep : iIndepFun X P) (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    (hL2 : MemLp (X 0) 2 P) {σ : ℝ} (hσ : 0 < σ) (hvar : Var[X 0; P] = σ ^ 2)
    {a : ℕ → ℝ} (ha0 : ∀ n, 0 ≤ a n) (ha : Tendsto a atTop atTop) :
    TendstoInDistribution
      (fun n ω ↦ cadlagFloorSumPath (a n) (σ * √(a n))⁻¹ (P[X 0]) (ha0 n) (fun j ↦ X j ω))
      atTop (SkorokhodSpace.ofContinuous ∘ gluedWienerPath) (fun _ ↦ P) stdWienerInfinitePi := by
  let μ : ℝ := P[X 0]; let Y₀ : ℕ → Ω → ℝ := fun j ω ↦ X j ω - μ
  have hY_ident (j : ℕ) : IdentDistrib (Y₀ j) (Y₀ 0) P P := (hident j).comp (measurable_sub_const μ)
  have hY_L2 : MemLp (Y₀ 0) 2 P := hL2.sub (memLp_const μ)
  let W (m n : ℕ) (ω : Ω) : C(unitInterval, ℝ) :=
    (σ * √(((m + 1 : ℕ) : ℝ) * a n))⁻¹ • brokenLine ⌊((m + 1 : ℕ) : ℝ) * a n⌋₊ (fun j ↦ X j ω - μ)
  let Y (m n : ℕ) (ω : Ω) : C(ℝ≥0, ℝ) := scaleUnitIntervalToRay ((m + 1 : ℕ) : ℝ≥0) (W m n ω)
  let Zseq (m : ℕ) (ω : ℕ → C(unitInterval, ℝ)) : C(ℝ≥0, ℝ) :=
    clampRayPath ((m + 1 : ℕ) : ℝ≥0) (gluedWienerPath ω)
  have hW_meas (m n : ℕ) : AEMeasurable (W m n) P := (measurable_const_smul _).comp_aemeasurable
    (aemeasurable_brokenLine_of_lt fun j _ ↦ (hident j).aemeasurable_fst.sub_const μ)
  have hY_tend (m : ℕ) : TendstoInDistribution (Y m) atTop (Zseq m) (fun _ ↦ P)
      stdWienerInfinitePi := by
    refine ⟨fun n ↦ (continuous_scaleUnitIntervalToRay _).measurable.comp_aemeasurable
        (hW_meas m n),
      (continuous_clampRayPath _).measurable.comp_aemeasurable
        measurable_gluedWienerPath.aemeasurable, ?_⟩
    have hpush := ProbabilityMeasure.tendsto_map_of_tendsto_of_continuous _ _
      (tendsto_scaled_brokenLine_wienerMeasure hindep hident hL2 hσ hvar ha (Nat.succ_pos m))
      (continuous_scaleUnitIntervalToRay ((m + 1 : ℕ) : ℝ≥0))
    rw [show (stdWienerMeasure.map (scaleUnitIntervalToRay ((m + 1 : ℕ) : ℝ≥0))) =
        (stdWienerInfinitePi.map (fun ω ↦ clampRayPath ((m + 1 : ℕ) : ℝ≥0)
          (gluedWienerPath ω))).toProbabilityMeasure from
      ProbabilityMeasure.toMeasure_injective
        (map_clampRayPath_gluedWienerPath (Nat.succ_pos m)).symm] at hpush
    refine hpush.congr fun n ↦ ProbabilityMeasure.toMeasure_injective ?_
    rw [ProbabilityMeasure.toMeasure_map]
    change (P.map (W m n)).map (scaleUnitIntervalToRay ((m + 1 : ℕ) : ℝ≥0)) = P.map (Y m n)
    exact AEMeasurable.map_map_of_aemeasurable
      (continuous_scaleUnitIntervalToRay _).measurable.aemeasurable (hW_meas m n)
  have hZ_tend : TendstoInDistribution Zseq atTop gluedWienerPath
      (fun _ ↦ stdWienerInfinitePi) stdWienerInfinitePi :=
    ⟨fun _ ↦ (continuous_clampRayPath _).measurable.comp_aemeasurable
      measurable_gluedWienerPath.aemeasurable, measurable_gluedWienerPath.aemeasurable,
      tendstoInDistribution_clampRayPath_gluedWienerPath.tendsto.comp (tendsto_add_atTop_nat 1)⟩
  have happrox : ∀ (T : ℝ≥0) (ε : ℝ), 0 < ε → ∀ (η : ℝ≥0∞), 0 < η →
      ∃ m₀, ∀ m ≥ m₀, ∀ᶠ n in atTop,
        P {ω | ∃ t ≤ T, ε ≤ dist (cadlagFloorSumPath (a n) (σ * √(a n))⁻¹ μ (ha0 n)
          (fun j ↦ X j ω) t) (Y m n ω t)} < η := by
    intro T ε hε η hη; obtain ⟨m₀, hm₀⟩ := exists_nat_ge T
    refine ⟨m₀, fun m hm ↦ ?_⟩
    have hm1 : 1 ≤ m + 1 := Nat.succ_pos m
    have hTm : T ≤ ((m + 1 : ℕ) : ℝ≥0) := hm₀.trans (Nat.cast_le.mpr (hm.trans (Nat.le_succ m)))
    have hmax := tendstoInMeasure_maxNormDivSqrt hY_ident hY_L2
    rw [tendstoInMeasure_iff_norm] at hmax
    let c : ℝ := ε * σ / (2 * √(2 * ((m + 1 : ℕ) : ℝ) + 1)); have hc : 0 < c := by positivity
    have hk2_tend : Tendsto (fun n ↦ ⌊((m + 1 : ℕ) : ℝ) * a n⌋₊ + 2) atTop atTop :=
      tendsto_atTop_mono (fun n ↦ Nat.le_add_right _ 2)
        (tendsto_nat_floor_atTop.comp (ha.const_mul_atTop (Nat.cast_pos.mpr hm1)))
    filter_upwards [ha.eventually_ge_atTop (1 : ℝ),
      ((hmax c hc).comp hk2_tend).eventually (Iio_mem_nhds hη)] with n ha1 hmax_n
    refine lt_of_le_of_lt (measure_mono fun ω ⟨t, ht, hdist⟩ ↦ ?_) hmax_n
    have han : 0 < a n := zero_lt_one.trans_le ha1
    rw [dist_comm, Real.dist_eq] at hdist
    let k : ℕ := ⌊((m + 1 : ℕ) : ℝ) * a n⌋₊
    have hle_bd := scaleUnitIntervalToRay_donskerWalk_sub_cadlagFloorSumPath_le hm1 han hσ μ
      (fun j ↦ X j ω) (ht.trans hTm)
    have hk2_le : ((k + 2 : ℕ) : ℝ) ≤ (2 * ((m + 1 : ℕ) : ℝ) + 1) * a n := by
      have hk_le : (k : ℝ) ≤ ((m + 1 : ℕ) : ℝ) * a n := Nat.floor_le (by positivity)
      push_cast at hk_le ⊢; linarith [hk_le, ha1, show (0 : ℝ) ≤ (m : ℝ) * a n by positivity]
    rw [Set.mem_ofPred_eq, Pi.zero_apply, sub_zero, Real.norm_eq_abs,
      abs_of_nonneg (maxNormDivSqrt_nonneg Y₀ (k + 2) ω), maxNormDivSqrt_def]
    change c ≤ (√((k + 2 : ℕ) : ℝ))⁻¹ *
      (((Finset.range (k + 2)).sup fun j ↦ ‖X j ω - μ‖₊ : ℝ≥0) : ℝ)
    have hrt_a : 0 < √(a n) := Real.sqrt_pos.mpr han
    have hrt_k : 0 < √((k + 2 : ℕ) : ℝ) := Real.sqrt_pos.mpr (Nat.cast_pos.mpr (by omega))
    have hsup_ge : ε * σ * √(a n) / 2 ≤
        (((Finset.range (k + 2)).sup fun j ↦ ‖X j ω - μ‖₊ : ℝ≥0) : ℝ) := by
      have hmul := mul_le_mul_of_nonneg_left (hdist.trans hle_bd) (mul_pos hσ hrt_a).le
      rw [← mul_assoc, mul_inv_cancel₀ (mul_pos hσ hrt_a).ne', one_mul] at hmul; linarith
    calc c
      _ = (ε * σ * √(a n) / 2) / (√(2 * ((m + 1 : ℕ) : ℝ) + 1) * √(a n)) := by
        dsimp only [c]; field_simp [hrt_a.ne', hσ.ne']
      _ ≤ (((Finset.range (k + 2)).sup fun j ↦ ‖X j ω - μ‖₊ : ℝ≥0) : ℝ) / √((k + 2 : ℕ) : ℝ) := by
        rw [div_le_div_iff₀ (mul_pos (by positivity) hrt_a) hrt_k]
        exact mul_le_mul hsup_ge
          (by rw [← Real.sqrt_mul (by positivity)]; exact Real.sqrt_le_sqrt hk2_le)
          (by positivity) (NNReal.coe_nonneg _)
      _ = (√((k + 2 : ℕ) : ℝ))⁻¹ *
            (((Finset.range (k + 2)).sup fun j ↦ ‖X j ω - μ‖₊ : ℝ≥0) : ℝ) := div_eq_inv_mul _ _
  exact tendstoInDistribution_skorokhod_of_cutoff_approx
    (fun n ↦ aemeasurable_cadlagFloorSumPath _ _ _ (ha0 n) fun j ↦ (hident j).aemeasurable_fst)
    hY_tend hZ_tend happrox

private lemma tendsto_sqrt_comp_atTop {a : ℕ → ℝ} (ha : Tendsto a atTop atTop) :
    Tendsto (fun n ↦ √(a n)) atTop atTop := by
  rw [tendsto_atTop]; intro b
  obtain ⟨N, hN⟩ := eventually_atTop.mp (tendsto_atTop.mp ha ((max b 0) ^ 2))
  exact eventually_atTop.mpr ⟨N, fun n hn ↦ (le_max_left b 0).trans <| by
    rw [← Real.sqrt_sq (le_max_right b 0)]; exact Real.sqrt_le_sqrt (hN n hn)⟩

/-- **Half-line i.i.d. $L^2$ Donsker Functional CLT (linear-drift form)**: replacing the discrete
centering `⌊a n * t⌋₊ * P[X 0]` by the continuous linear drift `P[X 0] * a n * t` preserves weak
convergence in `SkorokhodSpace ℝ` to `SkorokhodSpace.ofContinuous ∘ gluedWienerPath`. -/
theorem tendstoInDistribution_cadlagFloorLinearDriftPath_of_iid
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {X : ℕ → Ω → ℝ} (hindep : iIndepFun X P) (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    (hL2 : MemLp (X 0) 2 P) {σ : ℝ} (hσ : 0 < σ) (hvar : Var[X 0; P] = σ ^ 2)
    {a : ℕ → ℝ} (ha0 : ∀ n, 0 ≤ a n) (ha : Tendsto a atTop atTop) :
    TendstoInDistribution
      (fun n ω ↦ cadlagFloorLinearDriftPath (a n) (σ * √(a n))⁻¹ (P[X 0]) (ha0 n)
        (fun j ↦ X j ω))
      atTop (SkorokhodSpace.ofContinuous ∘ gluedWienerPath) (fun _ ↦ P) stdWienerInfinitePi := by
  let μ : ℝ := P[X 0]
  refine SkorokhodSpace.tendstoInDistribution_of_uniform_approx_on_Iic
    (fun n ↦ aemeasurable_cadlagFloorLinearDriftPath _ _ _ (ha0 n)
      fun j ↦ (hident j).aemeasurable_fst)
    (tendstoInDistribution_cadlagFloorSumPath_of_iid hindep hident hL2 hσ hvar ha0 ha)
    fun T ε hε ↦ ?_
  have hlim0 : Tendsto (fun n ↦ (σ * √(a n))⁻¹ * |μ|) atTop (𝓝 0) := by
    simpa using (tendsto_inv_atTop_zero.comp ((tendsto_sqrt_comp_atTop ha).const_mul_atTop
      hσ)).mul_const |μ|
  obtain ⟨N, hN⟩ := eventually_atTop.mp (hlim0.eventually (Iio_mem_nhds hε))
  refine tendsto_atTop_of_eventually_const (i₀ := N) fun n hn ↦ ?_
  have hempty : {ω : Ω | ∃ t ≤ T, ε ≤ dist
      (cadlagFloorLinearDriftPath (a n) (σ * √(a n))⁻¹ μ (ha0 n) (fun j ↦ X j ω) t)
      (cadlagFloorSumPath (a n) (σ * √(a n))⁻¹ μ (ha0 n) (fun j ↦ X j ω) t)} = ∅ := by
    ext ω
    simp only [Set.mem_ofPred_eq, Set.mem_empty_iff_false, iff_false, not_exists, not_and, not_le]
    intro t _; rw [Real.dist_eq, cadlagFloorLinearDriftPath_apply, cadlagFloorSumPath_apply]
    have hsum_eq : (∑ j ∈ Finset.range ⌊a n * (t : ℝ)⌋₊, (X j ω - μ)) =
        (∑ j ∈ Finset.range ⌊a n * (t : ℝ)⌋₊, X j ω) - (⌊a n * (t : ℝ)⌋₊ : ℝ) * μ := by
      simp [Finset.sum_sub_distrib, Finset.sum_const, nsmul_eq_mul]
    rw [hsum_eq, show (σ * √(a n))⁻¹ * ((∑ j ∈ Finset.range ⌊a n * (t : ℝ)⌋₊, X j ω) -
          μ * a n * (t : ℝ)) -
        (σ * √(a n))⁻¹ * ((∑ j ∈ Finset.range ⌊a n * (t : ℝ)⌋₊, X j ω) -
          (⌊a n * (t : ℝ)⌋₊ : ℝ) * μ) =
        (σ * √(a n))⁻¹ * (((⌊a n * (t : ℝ)⌋₊ : ℝ) - a n * (t : ℝ)) * μ) from by ring]
    rw [abs_mul, abs_mul, abs_of_nonneg (inv_nonneg.mpr (mul_nonneg hσ.le (Real.sqrt_nonneg _)))]
    have hfl_le : |((⌊a n * (t : ℝ)⌋₊ : ℝ) - a n * (t : ℝ))| ≤ 1 := by
      rw [abs_of_nonpos (sub_nonpos.mpr (Nat.floor_le (mul_nonneg (ha0 n) t.coe_nonneg)))]
      linarith [Nat.lt_floor_add_one (a n * (t : ℝ))]
    exact (mul_le_mul_of_nonneg_left (mul_le_of_le_one_left (abs_nonneg μ) hfl_le)
      (inv_nonneg.mpr (mul_nonneg hσ.le (Real.sqrt_nonneg _)))).trans_lt (hN n hn)
  rw [hempty, measure_empty]

end HalfLineStepAndDonsker

/-! ### 2. Active Non-Vacuity and Sharpness Witnesses -/

section Witnesses

private lemma rademacherInfinitePi_coord_stats :
    let P_rad : Measure (ℕ → ℝ) :=
      Measure.infinitePi fun _ : ℕ ↦ TauCeti.Probability.rademacherMeasure
    let X_rad : ℕ → (ℕ → ℝ) → ℝ := fun j ω ↦ ω j
    IsProbabilityMeasure P_rad ∧ iIndepFun X_rad P_rad ∧
      (∀ k, IdentDistrib (X_rad k) (X_rad 0) P_rad P_rad) ∧
      (∀ k, MemLp (X_rad k) 2 P_rad) ∧ (∀ k, P_rad[X_rad k] = 0) ∧
      (∀ k, Var[X_rad k; P_rad] = 1) := by
  intro P_rad X_rad
  have hmp (k : ℕ) : MeasurePreserving (X_rad k) P_rad TauCeti.Probability.rademacherMeasure :=
    measurePreserving_eval_infinitePi _ k
  have hL2 (k : ℕ) : MemLp (X_rad k) 2 P_rad :=
    ((memLp_two_iff_integrable_sq measurable_id'.aestronglyMeasurable).mpr
      (TauCeti.Probability.integrable_pow_rademacherMeasure 2)).comp_measurePreserving (hmp k)
  have hmean (k : ℕ) : P_rad[X_rad k] = 0 := by
    rw [← (integral_map (measurable_pi_apply k).aemeasurable measurable_id'.aestronglyMeasurable
      (μ := P_rad)), (hmp k).map_eq]; simp
  have hvar (k : ℕ) : Var[X_rad k; P_rad] = 1 := by
    have hsq : ∫ ω, X_rad k ω ^ 2 ∂P_rad = 1 := by
      rw [← (integral_map (measurable_pi_apply k).aemeasurable
        (measurable_id'.pow_const 2).aestronglyMeasurable (μ := P_rad)), (hmp k).map_eq]; simp
    rw [variance_eq_sub (hL2 k), hmean k, zero_pow two_ne_zero, sub_zero]
    change ∫ ω, X_rad k ω ^ 2 ∂P_rad = 1; exact hsq
  exact ⟨inferInstance, TauCeti.Probability.iIndepFun_eval_infinitePi _,
    fun k ↦ TauCeti.Probability.rademacherMeasure.identDistrib_eval_infinitePi k 0,
    hL2, hmean, hvar⟩

/-- **Active non-vacuity witness**: i.i.d. Rademacher half-line Donsker FCLT (both centered
floor-sum and linear-drift forms) and a deterministic discontinuous step-path / time-change
witness. -/
theorem exists_halfLine_iid_donsker_witness :
    let P_rad : Measure (ℕ → ℝ) :=
      Measure.infinitePi fun _ : ℕ ↦ TauCeti.Probability.rademacherMeasure
    let X_rad : ℕ → (ℕ → ℝ) → ℝ := fun j ω ↦ ω j
    iIndepFun X_rad P_rad ∧ (∀ k, IdentDistrib (X_rad k) (X_rad 0) P_rad P_rad) ∧
      MemLp (X_rad 0) 2 P_rad ∧ P_rad[X_rad 0] = 0 ∧ Var[X_rad 0; P_rad] = (1 : ℝ) ^ 2 ∧
      TendstoInDistribution
        (fun (n : ℕ) ω ↦ cadlagFloorSumPath ((n : ℝ) + 1) (1 * √((n : ℝ) + 1))⁻¹ (P_rad[X_rad 0])
          (by positivity) (fun j ↦ X_rad j ω))
        atTop (SkorokhodSpace.ofContinuous ∘ gluedWienerPath) (fun _ ↦ P_rad) stdWienerInfinitePi ∧
      TendstoInDistribution
        (fun (n : ℕ) ω ↦ cadlagFloorLinearDriftPath ((n : ℝ) + 1) (1 * √((n : ℝ) + 1))⁻¹
          (P_rad[X_rad 0]) (by positivity) (fun j ↦ X_rad j ω))
        atTop (SkorokhodSpace.ofContinuous ∘ gluedWienerPath) (fun _ ↦ P_rad) stdWienerInfinitePi ∧
      (∃ x : SkorokhodSpace ℝ, ¬ Continuous (x : ℝ≥0 → ℝ) ∧
        (x.compTimeChange (fun t ↦ 2 * t) (fun _ _ h ↦ mul_le_mul_of_nonneg_left h bot_le)
          (continuous_const_mul 2).isRightContinuous) 1 = 2) := by
  obtain ⟨_, hindep, hident, hL2, hmean, hvar⟩ := rademacherInfinitePi_coord_stats
  have ha : Tendsto (fun n : ℕ ↦ (n : ℝ) + 1) atTop atTop :=
    tendsto_natCast_atTop_atTop.atTop_add tendsto_const_nhds
  let x : SkorokhodSpace ℝ := cadlagFloorSumPath 1 1 0 zero_le_one (fun _ ↦ 1)
  have hx_val (t : ℝ≥0) : x t = (⌊(t : ℝ)⌋₊ : ℝ) := by simp [x, Finset.sum_const]
  have hx_nc : ¬ Continuous (x : ℝ≥0 → ℝ) := fun hc ↦ by
    let seq (n : ℕ) : ℝ≥0 := Real.toNNReal (1 - 1 / ((n : ℝ) + 2))
    have hlt (n : ℕ) : seq n < 1 := by
      rw [← Real.toNNReal_one, Real.toNNReal_lt_toNNReal_iff zero_lt_one]
      linarith [show (0 : ℝ) < 1 / ((n : ℝ) + 2) by positivity]
    have h0 : Tendsto (fun n : ℕ ↦ 1 / ((n : ℝ) + 2)) atTop (𝓝 0) := by
      rw [show (fun n : ℕ ↦ 1 / ((n : ℝ) + 2)) = (fun m : ℕ ↦ 1 / ((m : ℝ) + 1)) ∘ (· + 1) by
        ext n; simp; ring]
      exact (tendsto_one_div_add_atTop_nhds_zero_nat (𝕜 := ℝ)).comp (tendsto_add_atTop_nat 1)
    have hseq : Tendsto seq atTop (𝓝 (1 : ℝ≥0)) := by
      simpa [seq, Function.comp_def] using continuous_real_toNNReal.continuousAt.tendsto.comp
        (show Tendsto (fun n : ℕ ↦ 1 - 1 / ((n : ℝ) + 2)) atTop (𝓝 1) by
          simpa using tendsto_const_nhds.sub h0)
    have hlim := (hc.continuousAt (x := 1)).tendsto.comp hseq
    have hval : (fun n ↦ x (seq n)) = fun _ ↦ 0 := funext fun n ↦ by
      rw [hx_val, Nat.floor_eq_zero.mpr (by exact_mod_cast hlt n)]; simp
    rw [Function.comp_def, hval, hx_val] at hlim
    simp only [NNReal.coe_one, Nat.floor_one, Nat.cast_one] at hlim
    exact one_ne_zero (tendsto_nhds_unique hlim tendsto_const_nhds)
  exact ⟨hindep, hident, hL2 0, hmean 0, by rw [hvar 0, one_pow],
    tendstoInDistribution_cadlagFloorSumPath_of_iid hindep hident (hL2 0) one_pos
      (by rw [hvar 0, one_pow]) (fun n ↦ by positivity) ha,
    tendstoInDistribution_cadlagFloorLinearDriftPath_of_iid hindep hident (hL2 0) one_pos
      (by rw [hvar 0, one_pow]) (fun n ↦ by positivity) ha,
    ⟨x, hx_nc, (SkorokhodSpace.compTimeChange_apply x _ _ _ 1).trans (by rw [hx_val]; norm_num)⟩⟩

/-- **Sharpness counterexamples** for non-centered drift (`μ ≠ P[X 0]`) and degenerate variance
(`σ = 0`). -/
theorem exists_halfLine_donsker_nonconvergence_witness :
    let P_rad : Measure (ℕ → ℝ) :=
      Measure.infinitePi fun _ : ℕ ↦ TauCeti.Probability.rademacherMeasure
    let X_shift : ℕ → (ℕ → ℝ) → ℝ := fun j ω ↦ ω j + 1
    let X_zero : ℕ → (ℕ → ℝ) → ℝ := fun _ _ ↦ 0
    (P_rad[X_shift 0] = 1 ∧ Var[X_shift 0; P_rad] = 1 ∧
      ¬ TendstoInDistribution
        (fun (n : ℕ) ω ↦ cadlagFloorSumPath ((n : ℝ) + 1) (1 * √((n : ℝ) + 1))⁻¹ 0
          (by positivity) (fun j ↦ X_shift j ω))
        atTop (SkorokhodSpace.ofContinuous ∘ gluedWienerPath) (fun _ ↦ P_rad) stdWienerInfinitePi) ∧
    (Var[X_zero 0; P_rad] = 0 ∧
      ¬ TendstoInDistribution
        (fun (n : ℕ) ω ↦ cadlagFloorSumPath ((n : ℝ) + 1) (1 * √((n : ℝ) + 1))⁻¹ 0
          (by positivity) (fun j ↦ X_zero j ω))
        atTop (SkorokhodSpace.ofContinuous ∘ gluedWienerPath)
          (fun _ ↦ P_rad) stdWienerInfinitePi) := by
  let P_rad : Measure (ℕ → ℝ) :=
    Measure.infinitePi fun _ : ℕ ↦ TauCeti.Probability.rademacherMeasure
  let X_shift : ℕ → (ℕ → ℝ) → ℝ := fun j ω ↦ ω j + 1
  let X_zero : ℕ → (ℕ → ℝ) → ℝ := fun _ _ ↦ 0
  obtain ⟨_, hindep, _, hL2, hmean, hvar⟩ := rademacherInfinitePi_coord_stats
  have hmean_sh : P_rad[X_shift 0] = 1 := by
    dsimp only [X_shift]
    rw [integral_add ((hL2 0).integrable one_le_two) (integrable_const 1), hmean 0, integral_const,
      probReal_univ, smul_eq_mul, mul_one, zero_add]
  have hvar_sh : Var[X_shift 0; P_rad] = 1 := by
    dsimp only [X_shift]; rw [variance_add_const (hL2 0).aestronglyMeasurable, hvar 0]
  have hgauss_pos : 0 < gaussianReal 0 1 (Set.Iio 1) := by
    have hsym : gaussianReal 0 1 (Set.Iic 0) = gaussianReal 0 1 (Set.Ici 0) := by
      have hmap : (gaussianReal 0 1).map ((-1 : ℝ) * ·) = gaussianReal 0 1 := by
        simpa using gaussianReal_map_const_mul (μ := 0) (v := 1) (-1 : ℝ)
      conv_lhs => rw [← hmap, Measure.map_apply (measurable_const_mul _) measurableSet_Iic]
      congr 1; ext x; simp
    have h2 : (1 : ℝ≥0∞) ≤ 2 * gaussianReal 0 1 (Set.Iic 0) := by
      calc (1 : ℝ≥0∞) = gaussianReal 0 1 Set.univ := (measure_univ).symm
        _ ≤ gaussianReal 0 1 (Set.Iic 0) + gaussianReal 0 1 (Set.Ici 0) := by
          rw [show (Set.univ : Set ℝ) = Set.Iic 0 ∪ Set.Ici 0 from (Set.Iic_union_Ici).symm]
          exact measure_union_le _ _
        _ = 2 * gaussianReal 0 1 (Set.Iic 0) := by rw [← hsym, two_mul]
    have hpos_iic : 0 < gaussianReal 0 1 (Set.Iic 0) := by
      by_contra! hle; rw [le_zero_iff.mp hle, mul_zero] at h2; exact one_ne_zero (le_zero_iff.mp h2)
    exact hpos_iic.trans_le (measure_mono (Set.Iic_subset_Iio.mpr zero_lt_one))
  have hB1_law :
      stdWienerInfinitePi.map (fun ω ↦ (SkorokhodSpace.ofContinuous ∘ gluedWienerPath) ω 1) =
        gaussianReal 0 1 := by
    simpa using (isPreBrownianReal_gluedWienerProcess.hasLaw_eval 1).map_eq
  refine ⟨⟨hmean_sh, hvar_sh, fun hdist ↦ ?_⟩,
    ⟨by change Var[0; P_rad] = 0; exact variance_zero P_rad, fun hdist ↦ ?_⟩⟩
  · have heval := hdist.comp_seq_eval (Φn := fun _ (x : SkorokhodSpace ℝ) ↦ x 1)
      (Φ := fun x : SkorokhodSpace ℝ ↦ x 1) (fun _ ↦ SkorokhodSpace.measurable_eval 1)
      (SkorokhodSpace.measurable_eval 1) SkorokhodSpace.measurableSet_continuous
      (Eventually.of_forall fun ω ↦ by
        rw [Set.mem_ofPred_eq, Function.comp_apply, SkorokhodSpace.coe_ofContinuous]
        exact (gluedWienerPath ω).continuous)
      (fun f hf _ hu ↦
        (SkorokhodSpace.continuousAt_eval_of_continuousAt hf.continuousAt).tendsto.comp hu)
    have hliminf := ProbabilityMeasure.le_liminf_measure_open_of_tendsto heval.tendsto
      (isOpen_Iio : IsOpen (Set.Iio (1 : ℝ)))
    have hP_zero : Tendsto (fun n : ℕ ↦ P_rad {ω | (cadlagFloorSumPath ((n : ℝ) + 1)
        (1 * √((n : ℝ) + 1))⁻¹ 0 (by positivity) (fun j ↦ X_shift j ω)) 1 < 1}) atTop (𝓝 0) := by
      have hsub (n : ℕ) : {ω | (cadlagFloorSumPath ((n : ℝ) + 1)
          (1 * √((n : ℝ) + 1))⁻¹ 0 (by positivity) (fun j ↦ X_shift j ω)) 1 < 1} ⊆
          {ω | √((n : ℝ) + 1) - 1 ≤ |∑ j ∈ Finset.range (n + 1), ω j / √((n : ℝ) + 1)|} := by
        intro ω hω
        simp only [Set.mem_ofPred_eq, cadlagFloorSumPath_apply, NNReal.coe_one, mul_one,
          one_mul, sub_zero, X_shift, Finset.sum_add_distrib, Finset.sum_const,
          Finset.card_range, nsmul_eq_mul] at hω
        have hfl : ⌊(n : ℝ) + 1⌋₊ = n + 1 := by
          rw [show (n : ℝ) + 1 = ((n + 1 : ℕ) : ℝ) by push_cast; rfl, Nat.floor_natCast]
        rw [hfl] at hω
        have hsq : ((n + 1 : ℕ) : ℝ) / √((n : ℝ) + 1) = √((n : ℝ) + 1) := by
          push_cast; exact Real.div_sqrt
        have hsum_eq :
            (√((n : ℝ) + 1))⁻¹ * ((∑ j ∈ Finset.range (n + 1), ω j) + ((n + 1 : ℕ) : ℝ)) =
              (∑ j ∈ Finset.range (n + 1), ω j / √((n : ℝ) + 1)) + √((n : ℝ) + 1) := by
          rw [mul_add, ← Finset.sum_div, inv_mul_eq_div, inv_mul_eq_div, hsq]
        rw [hsum_eq] at hω
        exact (by linarith : √((n : ℝ) + 1) - 1 ≤
          -(∑ j ∈ Finset.range (n + 1), ω j / √((n : ℝ) + 1))).trans (neg_le_abs _)
      have hcheb (n : ℕ) (hn : 4 ≤ n) :
          P_rad {ω | √((n : ℝ) + 1) - 1 ≤ |∑ j ∈ Finset.range (n + 1), ω j / √((n : ℝ) + 1)|} ≤
            ENNReal.ofReal (1 / (√((n : ℝ) + 1) - 1) ^ 2) := by
        have hc : 0 < √((n : ℝ) + 1) - 1 := by
          have : (2 : ℝ) ≤ √((n : ℝ) + 1) := by
            rw [← Real.sqrt_sq (by norm_num : (0 : ℝ) ≤ 2)]
            exact Real.sqrt_le_sqrt (by linarith [show (4 : ℝ) ≤ n from by exact_mod_cast hn])
          linarith
        let g (j : ℕ) (ω : ℕ → ℝ) : ℝ := ω j / √((n : ℝ) + 1)
        let S : (ℕ → ℝ) → ℝ := fun ω ↦ ∑ j ∈ Finset.range (n + 1), g j ω
        have hL2_j (j : ℕ) : MemLp (g j) 2 P_rad := by
          simpa [g, div_eq_inv_mul] using (hL2 j).const_mul (√((n : ℝ) + 1))⁻¹
        have hS_L2 : MemLp S 2 P_rad := by
          have hgen (s : Finset ℕ) : MemLp (fun ω : ℕ → ℝ ↦ ∑ j ∈ s, g j ω) 2 P_rad :=
            Finset.induction (by simp) (fun j s hj ih ↦ by
              have hstep : (fun ω : ℕ → ℝ ↦ ∑ i ∈ insert j s, g i ω) =
                  g j + (fun ω : ℕ → ℝ ↦ ∑ i ∈ s, g i ω) := by
                ext ω; simp [Finset.sum_insert hj]
              rw [hstep]; exact (hL2_j j).add ih) s
          exact hgen (Finset.range (n + 1))
        have hS_int : Integrable (fun ω ↦ S ω ^ 2) P_rad := hS_L2.integrable_sq
        have hS_sq : ∫ ω, S ω ^ 2 ∂P_rad = 1 := by
          have hmean_j (j : ℕ) : ∫ ω : ℕ → ℝ, g j ω ∂P_rad = 0 := by
            rw [integral_div]; exact div_eq_zero_iff.mpr (Or.inl (hmean j))
          have hg_indep : iIndepFun g P_rad :=
            hindep.comp (fun _ x ↦ x / √((n : ℝ) + 1)) fun _ ↦ measurable_div_const _
          have hvar_S : Var[S; P_rad] = ∑ j ∈ Finset.range (n + 1), Var[g j; P_rad] := by
            have hsum_fn : S = ∑ j ∈ Finset.range (n + 1), g j := by ext ω; simp [S]
            rw [hsum_fn, variance_sum' (fun j _ ↦ hL2_j j)]
            refine Finset.sum_congr rfl fun j hj ↦ ?_
            rw [Finset.sum_eq_single j (fun k _ hkj ↦
                (hg_indep.indepFun hkj.symm).covariance_eq_zero (hL2_j j) (hL2_j k))
                (fun h ↦ absurd hj h),
              covariance_self (hL2_j j).aemeasurable]
          have hmean_S : ∫ ω, S ω ∂P_rad = 0 := by
            have hgen (s : Finset ℕ) : ∫ ω : ℕ → ℝ, (∑ j ∈ s, g j ω) ∂P_rad = 0 :=
              Finset.induction (by simp) (fun j s hj ih ↦ by
                have hint_s : Integrable (fun ω : ℕ → ℝ ↦ ∑ i ∈ s, g i ω) P_rad :=
                  Finset.induction (by simp) (fun a t ha iht ↦ by
                    have hstep : (fun ω : ℕ → ℝ ↦ ∑ i ∈ insert a t, g i ω) =
                        fun ω ↦ g a ω + ∑ i ∈ t, g i ω := by
                      ext ω; simp [Finset.sum_insert ha]
                    rw [hstep]; exact ((hL2_j a).integrable one_le_two).add iht) s
                simp_rw [Finset.sum_insert hj]
                rw [integral_add ((hL2_j j).integrable one_le_two) hint_s, hmean_j j, ih,
                  add_zero]) s
            exact hgen (Finset.range (n + 1))
          rw [variance_eq_sub hS_L2, hmean_S, zero_pow two_ne_zero, sub_zero] at hvar_S
          change ∫ ω, (S ^ 2) ω ∂P_rad = 1
          rw [hvar_S]
          have hterm (j : ℕ) : Var[g j; P_rad] = ((n : ℝ) + 1)⁻¹ := by
            have hsqj : ∫ ω : ℕ → ℝ, g j ω ^ 2 ∂P_rad = ((n : ℝ) + 1)⁻¹ := by
              have h1 : ∫ ω : ℕ → ℝ, ω j ^ 2 ∂P_rad = 1 := by
                have := hvar j; rw [variance_eq_sub (hL2 j), hmean j, zero_pow two_ne_zero,
                  sub_zero] at this
                exact this
              simp only [g, div_pow, Real.sq_sqrt (by positivity : (0 : ℝ) ≤ (n : ℝ) + 1)]
              rw [integral_div, h1, one_div]
            rw [variance_eq_sub (hL2_j j), hmean_j, zero_pow two_ne_zero, sub_zero]
            exact hsqj
          simp_rw [hterm, Finset.sum_const, Finset.card_range, nsmul_eq_mul]
          push_cast; field_simp
        have hmk : P_rad {ω | (√((n : ℝ) + 1) - 1) ^ 2 ≤ S ω ^ 2} ≤
            ENNReal.ofReal (1 / (√((n : ℝ) + 1) - 1) ^ 2) := by
          have hmul := mul_meas_ge_le_integral_of_nonneg (ae_of_all _ fun ω ↦ sq_nonneg (S ω))
            hS_int ((√((n : ℝ) + 1) - 1) ^ 2)
          rw [hS_sq, measureReal_def] at hmul
          rw [← ENNReal.toReal_le_toReal (by finiteness) ENNReal.ofReal_ne_top,
            ENNReal.toReal_ofReal (by positivity), le_div_iff₀' (sq_pos_of_pos hc)]
          exact hmul
        exact (measure_mono fun ω hω ↦ by
          rw [Set.mem_ofPred_eq, ← sq_abs (S ω)]
          exact pow_le_pow_left₀ hc.le hω 2).trans hmk
      have htend_bd : Tendsto (fun n : ℕ ↦ ENNReal.ofReal (1 / (√((n : ℝ) + 1) - 1) ^ 2))
          atTop (𝓝 0) := by
        have h1 : Tendsto (fun n : ℕ ↦ √((n : ℝ) + 1) - 1) atTop atTop :=
          (tendsto_sqrt_comp_atTop (tendsto_natCast_atTop_atTop.atTop_add
            tendsto_const_nhds)).atTop_add tendsto_const_nhds
        have h2 : Tendsto (fun n : ℕ ↦ 1 / (√((n : ℝ) + 1) - 1) ^ 2) atTop (𝓝 0) := by
          simpa [one_div, Function.comp_def] using
            tendsto_inv_atTop_zero.comp ((tendsto_pow_atTop two_ne_zero).comp h1)
        simpa [ENNReal.ofReal_zero, Function.comp_def] using
          ENNReal.continuous_ofReal.continuousAt.tendsto.comp h2
      refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds htend_bd
        (.of_forall fun _ ↦ bot_le) ?_
      filter_upwards [eventually_ge_atTop 4] with n hn
      exact (measure_mono (hsub n)).trans (hcheb n hn)
    have hlim_eq : Tendsto (fun n : ℕ ↦
        (P_rad.map ((fun x : SkorokhodSpace ℝ ↦ x 1) ∘
          fun ω ↦ cadlagFloorSumPath ((n : ℝ) + 1) (1 * √((n : ℝ) + 1))⁻¹ 0
            (by positivity) (fun j ↦ X_shift j ω))) (Set.Iio 1)) atTop (𝓝 0) :=
      hP_zero.congr fun n ↦ by
        rw [Measure.map_apply ((SkorokhodSpace.measurable_eval 1).comp
          (measurable_cadlagFloorSumPath _ _ _ _ fun j ↦ (measurable_pi_apply j).add_const 1))
          measurableSet_Iio]
        rfl
    have h0 : (stdWienerInfinitePi.map (fun ω ↦
        (SkorokhodSpace.ofContinuous ∘ gluedWienerPath) ω 1)) (Set.Iio 1) = 0 := by
      have hle : (stdWienerInfinitePi.map (fun ω ↦
          (SkorokhodSpace.ofContinuous ∘ gluedWienerPath) ω 1)) (Set.Iio 1) ≤ 0 := by
        calc _ ≤ liminf (fun n : ℕ ↦
              (P_rad.map ((fun x : SkorokhodSpace ℝ ↦ x 1) ∘
                fun ω ↦ cadlagFloorSumPath ((n : ℝ) + 1) (1 * √((n : ℝ) + 1))⁻¹ 0
                  (by positivity) (fun j ↦ X_shift j ω))) (Set.Iio 1)) atTop := hliminf
          _ = 0 := hlim_eq.liminf_eq
      exact le_antisymm hle bot_le
    rw [hB1_law] at h0; exact hgauss_pos.ne' h0
  · have heval := hdist.comp_seq_eval (Φn := fun _ (x : SkorokhodSpace ℝ) ↦ x 1)
      (Φ := fun x : SkorokhodSpace ℝ ↦ x 1) (fun _ ↦ SkorokhodSpace.measurable_eval 1)
      (SkorokhodSpace.measurable_eval 1) SkorokhodSpace.measurableSet_continuous
      (Eventually.of_forall fun ω ↦ by
        rw [Set.mem_ofPred_eq, Function.comp_apply, SkorokhodSpace.coe_ofContinuous]
        exact (gluedWienerPath ω).continuous)
      (fun f hf _ hu ↦
        (SkorokhodSpace.continuousAt_eval_of_continuousAt hf.continuousAt).tendsto.comp hu)
    have heq0 (n : ℕ) : ((P_rad.map (fun ω ↦ cadlagFloorSumPath ((n : ℝ) + 1)
        (1 * √((n : ℝ) + 1))⁻¹ 0 (by positivity) (fun j ↦ X_zero j ω) 1)).toProbabilityMeasure :
        ProbabilityMeasure ℝ) = (Measure.dirac (0 : ℝ)).toProbabilityMeasure := by
      refine ProbabilityMeasure.toMeasure_injective ?_
      rw [Measure.coe_toProbabilityMeasure, Measure.coe_toProbabilityMeasure,
        show (fun ω : ℕ → ℝ ↦ cadlagFloorSumPath ((n : ℝ) + 1) (1 * √((n : ℝ) + 1))⁻¹ 0
          (by positivity) (fun j ↦ X_zero j ω) 1) = fun _ ↦ 0 from funext fun ω ↦ by
          simp [X_zero],
        Measure.map_const, measure_univ, one_smul]
    have hlim := tendsto_nhds_unique (heval.tendsto.congr fun n ↦ heq0 n) tendsto_const_nhds
    have hdir : (stdWienerInfinitePi.map (fun ω ↦
        (SkorokhodSpace.ofContinuous ∘ gluedWienerPath) ω 1)) {0} = (Measure.dirac (0 : ℝ)) {0} :=
      congrArg (fun (μ : ProbabilityMeasure ℝ) ↦ (μ : Measure ℝ) {0}) hlim
    rw [hB1_law, Measure.dirac_apply' _ (measurableSet_singleton 0),
      Set.indicator_of_mem (Set.mem_singleton 0),
      gaussianReal_absolutelyContinuous 0 one_ne_zero (measure_singleton 0)] at hdir
    exact zero_ne_one hdir

end Witnesses

end ProbabilityTheory
