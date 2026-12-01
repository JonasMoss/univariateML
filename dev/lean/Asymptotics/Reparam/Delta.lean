module

public import Asymptotics.Basic.Model
public import Mathlib.Analysis.Calculus.FDeriv.Basic
import Mathlib.MeasureTheory.Measure.Portmanteau
import Mathlib.Probability.Distributions.Gaussian.Fernique
public import Mathlib.Probability.Moments.Variance

set_option linter.style.header false
/-! # Optimizer, delta-method, and information transfer between coordinates -/

public section

open Set Filter Topology MeasureTheory
open scoped ENNReal RealInnerProductSpace

namespace Asymptotics.Reparam

theorem isMaxOn_iff {E F : Type*} {s : Set E} {t : Set F} {φ : E → F}
    (hmap : MapsTo φ s t) (hφ : SurjOn φ s t) {L : F → ℝ} {x : E} :
    IsMaxOn (L ∘ φ) s x ↔ IsMaxOn L t (φ x) := by
  constructor
  · intro h y hy
    obtain ⟨z, hz, rfl⟩ := hφ hy
    exact h hz
  · intro h y hy
    exact h (hmap hy)

/-- Transfer constrained attainment through a surjection and a criterion
identity on the source parameter set. -/
theorem isMaxOn_iff_of_eqOn {E F : Type*} {s : Set E} {t : Set F} {φ : E → F}
    (hmap : MapsTo φ s t) (hφ : SurjOn φ s t) {L : F → ℝ} {K : E → ℝ}
    (hK : EqOn K (L ∘ φ) s) {x : E} (hx : x ∈ s) :
    IsMaxOn K s x ↔ IsMaxOn L t (φ x) := by
  rw [← isMaxOn_iff hmap hφ]
  constructor
  · intro h y hy
    change (L ∘ φ) y ≤ (L ∘ φ) x
    rw [← hK hx, ← hK hy]
    exact h hy
  · intro h y hy
    change K y ≤ K x
    rw [hK hx, hK hy]
    exact h hy

variable {Ω Ω' E F : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
  [NormedAddCommGroup E] [NormedSpace ℝ E] [MeasurableSpace E] [BorelSpace E]
  [NormedAddCommGroup F] [NormedSpace ℝ F] [MeasurableSpace F] [BorelSpace F]
  {P : Measure Ω} [IsProbabilityMeasure P] {Q : Measure Ω'} [IsProbabilityMeasure Q]

omit [NormedSpace ℝ E] in
private theorem eventually_tail {X : ℕ → Ω → E} {Z : Ω' → E}
    (h : TendstoInDistribution X atTop Z (fun _ ↦ P) Q) {η : ℝ≥0∞} (hη : 0 < η) :
    ∃ r : ℝ, 0 ≤ r ∧ ∀ᶠ n in atTop, P {ω | r < ‖X n ω‖} < η := by
  let C (n : ℕ) : Set E := {x | (n : ℝ) ≤ ‖x‖}
  have hc (n : ℕ) : IsClosed (C n) := isClosed_le continuous_const continuous_norm
  have hi : (⋂ n, C n) = ∅ := by
    ext x
    simp only [mem_iInter, mem_empty_iff_false, iff_false]
    obtain ⟨n, hn⟩ := exists_nat_gt ‖x‖
    exact fun hx ↦ (not_le_of_gt hn) (hx n)
  have ht : Tendsto (fun n ↦ (Q.map Z) (C n)) atTop (𝓝 0) := by
    have ht := tendsto_measure_iInter_atTop (μ := Q.map Z)
      (fun n ↦ (hc n).measurableSet.nullMeasurableSet)
      (show Antitone C from fun n m hnm x hx ↦
        show (n : ℝ) ≤ ‖x‖ from (Nat.cast_le.mpr hnm).trans hx)
      ⟨0, measure_ne_top _ _⟩
    simpa [hi, Function.comp_def] using ht
  obtain ⟨r, hr⟩ := (ht.eventually (Iio_mem_nhds hη)).exists
  have hlim := ProbabilityMeasure.limsup_measure_closed_le_of_tendsto h.tendsto (hc r)
  refine ⟨r, Nat.cast_nonneg _, ?_⟩
  have he := eventually_lt_of_limsup_lt (hlim.trans_lt hr)
    (show atTop.IsBoundedUnder (· ≤ ·) (fun n ↦ (P.map (X n)) (C r)) from
      ⟨⊤, Eventually.of_forall fun _ ↦ le_top⟩)
  filter_upwards [he] with n hn
  change (P.map (X n)) (C r) < η at hn
  rw [Measure.map_apply_of_aemeasurable (h.forall_aemeasurable n) (hc r).measurableSet] at hn
  exact (measure_mono (show {ω | (r : ℝ) < ‖X n ω‖} ⊆ X n ⁻¹' C r from
    fun _ hw ↦ (show (r : ℝ) < ‖X n _‖ from hw).le)).trans_lt hn

theorem consistent_of_rootN_limit {m : EstimatorSequence Ω E} {x : E} {Z : Ω' → E}
    (h : TendstoInDistribution (rootNError m.estimate x) atTop Z (fun _ ↦ P) Q) :
    Consistent P m.estimate x := by
  rw [Consistent, tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le, ?_⟩
  intro η hη
  obtain ⟨r, _, hr⟩ := eventually_tail h hη
  have hs : Tendsto (fun n : ℕ ↦ Real.sqrt (n : ℝ)) atTop atTop :=
    Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hr, hs.eventually (eventually_gt_atTop (r / ε))] with n hn hs
  refine (measure_mono ?_).trans_lt hn
  intro ω hw
  change ε ≤ ‖m.estimate n ω - x‖ at hw
  change r < ‖rootNError m.estimate x n ω‖
  rw [rootNError, norm_smul, Real.norm_of_nonneg (Real.sqrt_nonneg _)]
  exact ((div_lt_iff₀ hε).mp hs).trans_le
    (mul_le_mul_of_nonneg_left hw (Real.sqrt_nonneg _))

omit [MeasurableSpace F] [BorelSpace F] in
theorem delta_remainder {m : EstimatorSequence Ω E} {x : E} {Z : Ω' → E}
    {φ : E → F} {D : E →L[ℝ] F} (hφ : HasFDerivAt φ D x)
    (h : TendstoInDistribution (rootNError m.estimate x) atTop Z (fun _ ↦ P) Q) :
    TendstoInMeasure P
      (fun n ω ↦ rootNError (fun k u ↦ φ (m.estimate k u)) (φ x) n ω -
        D (rootNError m.estimate x n ω)) atTop (fun _ ↦ 0) := by
  have hc := consistent_of_rootN_limit h
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le, ?_⟩
  intro η hη
  have hhalf : 0 < η / 2 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
  obtain ⟨r, hr, ht⟩ := eventually_tail h hhalf
  have hc' : 0 < ε / (r + 1) := by positivity
  have he := (Asymptotics.isLittleO_iff.mp hφ.isLittleO) hc'
  obtain ⟨δ, hδ, hδ'⟩ := Metric.mem_nhds_iff.mp he
  have hs := ((tendstoInMeasure_iff_norm.mp hc) δ hδ).eventually (Iio_mem_nhds hhalf)
  filter_upwards [ht, hs] with n ht hs
  let B := {ω | r < ‖rootNError m.estimate x n ω‖}
  let C := {ω | δ ≤ ‖m.estimate n ω - x‖}
  have hsub : {ω | ε ≤ ‖(rootNError (fun k u ↦ φ (m.estimate k u)) (φ x) n ω -
      D (rootNError m.estimate x n ω)) - 0‖} ⊆ B ∪ C := by
    intro ω hw
    by_contra hnot
    have hr' : ‖rootNError m.estimate x n ω‖ ≤ r :=
      le_of_not_gt fun hb ↦ hnot (Or.inl hb)
    have hd' : ‖m.estimate n ω - x‖ < δ :=
      lt_of_not_ge fun hb ↦ hnot (Or.inr hb)
    have hb := hδ' (show m.estimate n ω ∈ Metric.ball x δ from by
      simpa [Metric.mem_ball, dist_eq_norm] using hd')
    change ‖φ (m.estimate n ω) - φ x - D (m.estimate n ω - x)‖ ≤
      (ε / (r + 1)) * ‖m.estimate n ω - x‖ at hb
    rw [rootNError, norm_smul, Real.norm_of_nonneg (Real.sqrt_nonneg _)] at hr'
    -- Work with the unscaled derivative remainder.
    simp only [Set.mem_ofPred_eq, sub_zero, rootNError, map_smul, ← smul_sub, norm_smul,
      Real.norm_of_nonneg (Real.sqrt_nonneg _)] at hw
    have hle := mul_le_mul_of_nonneg_left hb (Real.sqrt_nonneg (n : ℝ))
    have hlt : ε / (r + 1) * r < ε := by
      calc
        ε / (r + 1) * r < ε / (r + 1) * (r + 1) :=
          mul_lt_mul_of_pos_left (by linarith) (by positivity)
        _ = ε := div_mul_cancel₀ _ (by positivity)
    have hbound := mul_le_mul_of_nonneg_left hr' hc'.le
    nlinarith only [hw, hle, hbound, hlt]
  calc
    _ ≤ P (B ∪ C) := measure_mono hsub
    _ ≤ P B + P C := measure_union_le _ _
    _ < η := by simpa [B, C, ENNReal.add_halves] using ENNReal.add_lt_add ht hs

theorem delta_method [SecondCountableTopology F] {m : EstimatorSequence Ω E} {x : E}
    {Z : Ω' → E} {φ : E → F} {D : E →L[ℝ] F} (hφ : HasFDerivAt φ D x)
    (hm : Measurable φ)
    (h : TendstoInDistribution (rootNError m.estimate x) atTop Z (fun _ ↦ P) Q) :
    TendstoInDistribution (rootNError (fun n ↦ φ ∘ m.estimate n) (φ x))
      atTop (D ∘ Z) (fun _ ↦ P) Q := by
  apply tendstoInDistribution_of_tendstoInMeasure_sub _ _ (h.continuous_comp D.continuous)
  · exact delta_remainder hφ h
  · intro n
    have hmn := hm.comp (m.measurable_estimate n)
    exact (measurable_const.smul (hmn.sub measurable_const)).aemeasurable

section Gaussian

open Matrix ProbabilityTheory

variable {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

theorem map_centeredGaussian {S : Matrix (Fin d) (Fin d) ℝ} (hS : S.PosSemidef)
    (A : Matrix (Fin d) (Fin d) ℝ) :
    (multivariateGaussian (0 : V) S).map (op A) =
      multivariateGaussian 0 (A * S * Aᵀ) := by
  have hA : Aᴴ = Aᵀ := rfl
  have hp : (A * S * Aᵀ).PosSemidef := hA ▸ hS.mul_mul_conjTranspose_same A
  apply IsGaussian.ext
  · change (∫ x, x ∂(multivariateGaussian (0 : V) S).map (op A)) = _
    rw [ContinuousLinearMap.integral_id_map IsGaussian.integrable_id (op A),
      integral_id_multivariateGaussian, integral_id_multivariateGaussian', map_zero]
  ext x y
  rw [covarianceBilin_map IsGaussian.memLp_two_id, covarianceBilin_multivariateGaussian hS,
    covarianceBilin_multivariateGaussian hp, ← inner_toEuclideanCLM, ← inner_toEuclideanCLM]
  have ha : (op A).adjoint = op Aᵀ := by
    rw [← hA]
    exact (map_star (op : Matrix (Fin d) (Fin d) ℝ ≃⋆ₐ[ℝ] (V →L[ℝ] V)) A).symm
  simp only [map_mul, mul_apply_eq_comp]
  rw [← ContinuousLinearMap.adjoint_inner_left (op A), ha]

theorem delta_normal {m : EstimatorSequence Ω V} {x : V} {φ : V → V}
    {A S : Matrix (Fin d) (Fin d) ℝ} (hφ : HasFDerivAt φ (op A) x)
    (hm : Measurable φ) (hS : S.PosSemidef) (h : AsymptoticallyNormal P m.estimate x S) :
    AsymptoticallyNormal P (fun n ↦ φ ∘ m.estimate n) (φ x) (A * S * Aᵀ) := by
  rw [AsymptoticallyNormal] at h ⊢
  have hd := delta_method hφ hm h
  refine ⟨hd.forall_aemeasurable, measurable_id.aemeasurable, ?_⟩
  convert hd.tendsto using 2
  simp [map_centeredGaussian hS A]

/-- Information in the target coordinates for a derivative with matrix A. -/
@[expose] noncomputable def targetInformation (A I : Matrix (Fin d) (Fin d) ℝ) :
    Matrix (Fin d) (Fin d) ℝ := (A⁻¹)ᵀ * I * A⁻¹

/-- The inverse derivative pulls back the score, and the resulting
directional variances give the congruence formula for Fisher information. -/
theorem fisher_chain_rule {X : Type*} [MeasurableSpace X] {ν : Measure X}
    {L : X → V → ℝ} {score : X → V} {ψ : V → V} {y : V}
    {A I : Matrix (Fin d) (Fin d) ℝ}
    (hψ : HasFDerivAt ψ (op A⁻¹) y)
    (hL : ∀ x, HasFDerivAt (L x) (innerSL ℝ (score x)) (ψ y))
    (hvar : ∀ h, Var[fun x ↦ ⟪score x, h⟫; ν] = ⟪h, op I h⟫) :
    (∀ x, HasFDerivAt (L x ∘ ψ) (innerSL ℝ ((op A⁻¹).adjoint (score x))) y) ∧
      ∀ h, Var[fun x ↦ ⟪(op A⁻¹).adjoint (score x), h⟫; ν] =
        ⟪h, op (targetInformation A I) h⟫ := by
  constructor
  · intro x
    convert (hL x).comp y hψ using 1
    apply ContinuousLinearMap.ext
    intro z
    exact (op A⁻¹).adjoint_inner_left z (score x)
  · intro h
    simp_rw [ContinuousLinearMap.adjoint_inner_left, hvar]
    have ha : (op A⁻¹).adjoint = op (A⁻¹)ᵀ :=
      (map_star (op : Matrix (Fin d) (Fin d) ℝ ≃⋆ₐ[ℝ] (V →L[ℝ] V)) A⁻¹).symm
    simp only [targetInformation, map_mul, mul_apply_eq_comp, ← ha]
    exact (op A⁻¹).adjoint_inner_right _ _ |>.symm

theorem efficient_map {m : EstimatorSequence Ω V} {x : V} {φ : V → V}
    {A I : Matrix (Fin d) (Fin d) ℝ} (hφ : HasFDerivAt φ (op A) x)
    (hm : Measurable φ) (hA : IsUnit A) (h : Efficient P m.estimate x I) :
    Efficient P (fun n ↦ φ ∘ m.estimate n) (φ x) (targetInformation A I) := by
  have hd : IsUnit A.det := (Matrix.isUnit_iff_isUnit_det _).mp hA
  have hi : IsUnit A⁻¹ := (Matrix.isUnit_nonsing_inv_iff).mpr hA
  refine ⟨?_, ?_⟩
  · exact (Matrix.IsUnit.posDef_star_left_conjugate_iff hi).mpr h.1
  have hinv : (targetInformation A I)⁻¹ = A * I⁻¹ * Aᵀ := by
    rw [targetInformation, Matrix.mul_inv_rev, Matrix.mul_inv_rev,
      ← Matrix.transpose_nonsing_inv, Matrix.nonsing_inv_nonsing_inv _ hd, mul_assoc]
  rw [hinv]
  exact delta_normal hφ hm (Matrix.posDef_inv_iff.mpr h.1).posSemidef h.2

end Gaussian

end Asymptotics.Reparam

end
