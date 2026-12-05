module

public import Asymptotics.Families.SupportExtremePlugIn
public import Asymptotics.Families.SupportFractionalInverseMoment
public import Asymptotics.Families.SupportDeletedExtreme
import all UnivariateML.Family.Endpoint

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.SupportConditionalFar

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν] {c α : ℝ}

/-- Fractional moment choice strictly between half the edge exponent and
the edge exponent. The random minimum to this power vanishes at root-n
scale, even when its ordinary inverse moment does not exist. -/
theorem minimum_power_negligible (he : Edge.EdgeLaw ν c α) {q : ℝ}
    (hq : α/2<q) (s : IIDSample P ν) :
    TendstoInMeasure P (fun (n : ℕ) w ↦ sqrt (n:ℝ)*(Threshold.sampleMin s n w)^q)
      atTop (fun _ ↦ 0) := by
  have hq0 : 0<q := by linarith [he.exponent_pos]
  let := Threshold.weibullExtremeLaw_probability (α:=α) he.coefficient_pos
  have H := (SupportEdge.minimum_limit he s).continuous_comp
    (Real.continuous_rpow_const hq0.le)
  have ht := boundedInProbability_of_limit H
  have he' : 0<q/α-1/2 := by
    apply sub_pos.mpr
    apply (lt_div_iff₀ he.exponent_pos).mpr
    linarith
  have hpow : Tendsto (fun n : ℕ ↦ (n:ℝ)^((1/2:ℝ)-q/α)) atTop (𝓝 0) := by
    simpa only [neg_sub,Function.comp_def] using
      (tendsto_rpow_neg_atTop he').comp tendsto_natCast_atTop_atTop
  have H' := SupportExtremePlugIn.mul_vanishing ht hpow
  apply H'.congr' _ EventuallyEq.rfl
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hpos : ∀ᵐ w ∂P,∀ i,0<s.obs i w := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0<x) by fun_prop)).mpr he.distance_pos
  filter_upwards [hpos] with w hw
  have hn' : (0:ℝ)<n := Nat.cast_pos.mpr hn
  have hm : 0≤Threshold.sampleMin s n w := by
    rw [Threshold.sampleMin_eq_fin s hn w]
    obtain ⟨i,hi⟩ := (UnivariateML.Endpoint.min_spec hn (fun i : Fin n ↦ s.obs i w)).2
    linarith [hw i]
  change (n:ℝ)^((1/2:ℝ)-q/α)*((n:ℝ)^α⁻¹*Threshold.sampleMin s n w)^q =
    sqrt (n:ℝ)*(Threshold.sampleMin s n w)^q
  rw [Real.mul_rpow (Real.rpow_nonneg hn'.le _) hm,← Real.rpow_mul hn'.le,← mul_assoc,
    ← Real.rpow_add hn',Real.sqrt_eq_rpow]
  congr 2
  ring

/-- The far component in the deleted-extreme bound, with no first inverse
moment assumption. -/
theorem far_component_negligible (he : Edge.EdgeLaw ν c α) {p : ℝ→ℝ}
    (hp : Edge.EdgeDensity ν c α p) {q : ℝ} (hq : α/2<q) (hqα : q<α)
    (s : IIDSample P ν) :
    TendstoInMeasure P (fun (n : ℕ) w ↦
      (sqrt (n:ℝ)*(Threshold.sampleMin s n w)^q) *
      empiricalMean s (fun x ↦ x^(-q)) n w) atTop (fun _ ↦ 0) := by
  have hq0 : 0≤q := by linarith [he.exponent_pos]
  have hmin := minimum_power_negligible he hq s
  let f : ℝ→ℝ := fun x ↦ x^(-q)
  let C := ∫ x,f x ∂ν
  let V := empiricalMean s f
  have hm : Measurable f := by unfold f; fun_prop
  have hi := SupportFractionalInverseMoment.integrable_rpow_neg he hp hq0 hqα
  have hV : TendstoInMeasure P V atTop (fun _ ↦ C) := by
    apply tendstoInMeasure_of_tendsto_ae
    · intro n
      exact ((Finset.aemeasurable_fun_sum _ (fun i _ ↦ hm.comp_aemeasurable
        (s.law i).aemeasurable)).const_smul (n:ℝ)⁻¹).aestronglyMeasurable
    · exact s.empiricalMean_tendsto_ae hm hi
  rw [tendstoInMeasure_iff_norm] at hV hmin ⊢
  intro ε hε
  let D := |C|+1
  have hD : 0<D := by dsimp [D]; positivity
  have ht := (hmin (ε/D) (div_pos hε hD)).add (hV 1 one_pos)
  rw [zero_add] at ht
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds ht (fun _ ↦ bot_le)
  intro n
  apply (measure_mono ?_).trans (measure_union_le _ _)
  intro w hw
  by_contra h
  have hA : |sqrt (n:ℝ)*(Threshold.sampleMin s n w)^q| < ε/D := by
    rw [← not_le]
    intro hA
    apply h
    left
    simpa [Real.norm_eq_abs] using hA
  have hB : |V n w-C| < 1 := by
    rw [← not_le]
    intro hB
    apply h
    right
    simpa [Real.norm_eq_abs] using hB
  have hB' : |V n w|≤D := by
    calc
      _ = |V n w-C+C| := by ring_nf
      _ ≤ |V n w-C|+|C| := abs_add_le _ _
      _ ≤ _ := by dsimp [D]; linarith
  change ε≤‖sqrt (n:ℝ)*(Threshold.sampleMin s n w)^q*V n w-0‖ at hw
  rw [sub_zero,Real.norm_eq_abs,abs_mul] at hw
  have H := mul_lt_mul_of_pos_right hA hD
  rw [div_mul_cancel₀ _ hD.ne'] at H
  exact H.not_ge (hw.trans (mul_le_mul_of_nonneg_left hB' (abs_nonneg _)))

end Asymptotics.SupportConditionalFar
