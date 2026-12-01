module

public import Asymptotics.Threshold.Joint
import Mathlib.Analysis.SpecialFunctions.Complex.LogBounds
import Mathlib.MeasureTheory.Measure.Lebesgue.Basic
import all UnivariateML.Family.Endpoint

set_option linter.style.header false

/-! # Uniform maximum likelihood with two free endpoints -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.Threshold

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν]

/-- Uniform probability law on a finite interval. -/
noncomputable def uniformLaw (a b : ℝ) : Measure ℝ :=
  (ENNReal.ofReal (b - a))⁻¹ • volume.restrict (Ioo a b)

theorem uniformLaw_probability {a b : ℝ} (hab : a < b) :
    IsProbabilityMeasure (uniformLaw a b) := by
  constructor
  rw [uniformLaw, smul_apply, Measure.restrict_apply_univ, Real.volume_Ioo, smul_eq_mul,
    ENNReal.inv_mul_cancel (by simp [hab]) ENNReal.ofReal_ne_top]

private theorem uniform_mass {a b x y : ℝ} (hab : a < b) (hx : a ≤ x) (hy : y ≤ b)
    (hxy : x ≤ y) : (uniformLaw a b).real (Ioo x y) = (y - x) / (b - a) := by
  rw [uniformLaw, measureReal_ennreal_smul_apply, measureReal_def,
    Measure.restrict_apply measurableSet_Ioo,
    inter_eq_self_of_subset_left (Ioo_subset_Ioo hx hy), Real.volume_Ioo,
    ENNReal.toReal_inv, ENNReal.toReal_ofReal (sub_nonneg.mpr hab.le),
    ENNReal.toReal_ofReal (sub_nonneg.mpr hxy), div_eq_mul_inv, mul_comm]

/-- The joint limit of the two inward uniform endpoint errors is a product of exponentials. -/
theorem uniform_joint_limit {a b : ℝ} (hab : a < b) (sample : IIDSample P (uniformLaw a b)) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (sub_pos.mpr hab))
    TendstoInDistribution
      (fun (n : ℕ) ω ↦ ((n : ℝ) * (sampleMin sample n ω - a),
        (n : ℝ) * (b - sampleMax sample n ω))) atTop id (fun _ ↦ P)
      ((expMeasure (1 / (b - a))).prod (expMeasure (1 / (b - a)))) := by
  have hwidth := sub_pos.mpr hab
  let := uniformLaw_probability hab
  let := isProbabilityMeasure_expMeasure (one_div_pos.mpr hwidth)
  apply distribution_of_joint_tails
  · intro n
    exact (((aemeasurable_sampleMin sample n).sub_const a).const_mul _).prodMk
      ((aemeasurable_const.sub (aemeasurable_sampleMin (reflectedSample sample) n).neg).const_mul _)
  intro s t
  rw [measureReal_prod_prod, exp_tail (one_div_pos.mpr hwidth), exp_tail (one_div_pos.mpr hwidth)]
  have htgt (v : ℝ) : (if 0 ≤ v then Real.exp (-(1 / (b - a) * v)) else 1) =
      Real.exp (-(1 / (b - a) * max v 0)) := by
    by_cases hv : 0 ≤ v
    · simp [hv]
    · simp [hv, max_eq_right (le_of_lt (lt_of_not_ge hv))]
  rw [htgt, htgt, ← Real.exp_add]
  have he : -(1 / (b - a) * max s 0) + -(1 / (b - a) * max t 0) =
      -((max s 0 + max t 0) / (b - a)) := by ring
  rw [he]
  apply (Real.tendsto_one_add_div_pow_exp (-((max s 0 + max t 0) / (b - a)))).congr'
  obtain ⟨N, hN⟩ := exists_nat_gt ((max s 0 + max t 0) / (b - a))
  filter_upwards [eventually_gt_atTop (0 : ℕ), eventually_ge_atTop N] with n hn hnN
  have hn' : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  have hlarge : max s 0 + max t 0 < (n : ℝ) * (b - a) :=
    (div_lt_iff₀ hwidth).mp (hN.trans_le (Nat.cast_le.mpr hnN))
  let l := a + max s 0 / (n : ℝ)
  let u := b - max t 0 / (n : ℝ)
  have hl : a ≤ l := le_add_of_nonneg_right (div_nonneg (le_max_right _ _) hn'.le)
  have hu : u ≤ b := sub_le_self _ (div_nonneg (le_max_right _ _) hn'.le)
  have hlu : l ≤ u := by
    dsimp [l, u]
    have hh := (div_lt_iff₀ hn').mpr (show max s 0 + max t 0 < (b - a) * (n : ℝ) by
      rwa [mul_comm])
    rw [add_div] at hh
    linarith
  have hsupp : ∀ᵐ ω ∂P, ∀ i, sample.obs i ω ∈ Ioo a b := by
    apply ae_all_iff.mpr
    intro i
    have hz : (uniformLaw a b) (Ioo a b)ᶜ = 0 := by
      rw [uniformLaw, smul_apply, Measure.restrict_apply measurableSet_Ioo.compl,
        compl_inter_self, measure_empty, smul_zero]
    change P {ω | sample.obs i ω ∉ Ioo a b} = 0
    have hmap := (sample.law i).map_eq
    rw [← hmap, Measure.map_apply_of_aemeasurable (sample.law i).aemeasurable
      measurableSet_Ioo.compl] at hz
    exact hz
  have hcongr : (fun ω ↦ ((n : ℝ) * (sampleMin sample n ω - a),
      (n : ℝ) * (b - sampleMax sample n ω))) ⁻¹' (Ioi s ×ˢ Ioi t)
      =ᵐ[P] {ω | ∀ i < n, sample.obs i ω ∈ Ioo l u} := by
    filter_upwards [hsupp] with ω hw
    simp only [mem_preimage, mem_prod, mem_Ioi, mem_Ioo]
    rw [← div_lt_iff₀' hn', lt_sub_iff_add_lt, lt_sampleMin_iff _ hn,
      ← div_lt_iff₀' hn', lt_sub_iff_add_lt, add_comm (t / (n : ℝ)),
      ← lt_sub_iff_add_lt, sampleMax_lt_iff _ hn]
    constructor
    · rintro ⟨h₁, h₂⟩ i hi
      obtain ⟨ha, hb⟩ := hw i
      constructor
      · rcases le_total 0 s with hs | hs
        · simpa [l, max_eq_left hs, add_comm] using h₁ i hi
        · simpa [l, max_eq_right hs] using ha
      · rcases le_total 0 t with ht | ht
        · simpa [u, max_eq_left ht] using h₂ i hi
        · simpa [u, max_eq_right ht] using hb
    · intro h
      constructor
      · intro i hi
        have hh := (h i hi).1
        dsimp [l] at hh
        linarith [div_le_div_of_nonneg_right (le_max_left s 0) hn'.le]
      · intro i hi
        have hh := (h i hi).2
        dsimp [u] at hh
        linarith [div_le_div_of_nonneg_right (le_max_left t 0) hn'.le]
  rw [measureReal_def, measure_congr hcongr, ← measureReal_def,
    all_mem_prob sample n measurableSet_Ioo, uniform_mass hab hl hu hlu]
  congr 1
  dsimp [l, u]
  field_simp
  ring

open UnivariateML.Endpoint

/-- The uniform closed form is almost surely the unique maximizer for every fixed `n ≥ 2`. -/
theorem uniform_fit_unique_ae {a b : ℝ} (_hab : a < b) (s : IIDSample P (uniformLaw a b))
    {n : ℕ} (hn : 2 ≤ n) :
    ∀ᵐ ω ∂P, ∀ p : ℝ × ℝ,
      (p ∈ Uniform.domain none none ∧ IsMaxOn
        (Uniform.likelihood (fun i : Fin n ↦ s.obs i ω)) (Uniform.domain none none) p) ↔
      p = (sampleMin s n ω, sampleMax s n ω) := by
  let : NullSingletonClass (uniformLaw a b) := by
    constructor
    intro x
    rw [uniformLaw, smul_apply, Measure.restrict_apply (measurableSet_singleton x)]
    rw [measure_mono_null inter_subset_left (measure_singleton x), smul_zero]
  filter_upwards [ae_nonconstant s hn] with ω hne
  intro p
  have hn' : 0 < n := by omega
  let x : Fin n → ℝ := fun i ↦ s.obs i ω
  let q := Uniform.fit hn' x none none
  have hw : q.1 < q.2 := (extrema_lt_iff hn' x).mpr hne
  have hs : q ∈ Uniform.support x :=
    fun i ↦ ⟨(min_spec hn' x).1 i, (max_spec hn' x).1 i⟩
  obtain ⟨hq, ⟨r, hr, hu⟩⟩ := Uniform.mle hn' hw hs
  have he : (sampleMin s n ω, sampleMax s n ω) = q := by
    exact Prod.ext (sampleMin_eq_fin s hn' ω) (sampleMax_eq_fin s hn' ω)
  rw [he]
  exact ⟨fun hp ↦ (hu p hp).trans (hu q hq).symm, fun hp ↦ hp.symm ▸ hq⟩

end Asymptotics.Threshold

end
