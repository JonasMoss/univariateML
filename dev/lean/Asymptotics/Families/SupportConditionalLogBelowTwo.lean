module

public import Asymptotics.Families.SupportConditionalLog
public import Asymptotics.Families.SupportEdgeSpacingAboveOne
public import Asymptotics.Families.SupportEdgeSpacing
public import Asymptotics.Families.NSBetaMixedUniform
import all UnivariateML.Family.Endpoint

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.SupportConditionalLogBelowTwo

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν] {c α : ℝ}

/-- The singular moving-edge log statistic is unchanged at root-n scale
after deleting the minimum and shifting the remaining gaps. This covers
all positive exponents at most one; the inverse first moment may be
infinite. -/
theorem deleted_change_negligible (he : Edge.EdgeLaw ν c α) {p : ℝ→ℝ}
    (hp : Edge.EdgeDensity ν c α p) (hα : α<2) (s : IIDSample P ν)
    (hties : ∀ᵐ w ∂P,Function.Injective (fun i ↦ s.obs i w))
    (ε : ℝ) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
      ε≤|(sqrt (n:ℝ))⁻¹*(∑ i ∈ Finset.univ.erase j,
        (log (s.obs i w-Threshold.sampleMin s n w)-log (s.obs i w)))|})
      atTop (𝓝 0) := by
  by_cases hα1 : α≤1
  · exact SupportConditionalLog.deleted_change_negligible he hp hα1 s hties ε hε
  let q := (α/2+1)/2
  have hq : α/2<q := by dsimp [q]; linarith
  have hqα : q<α := by dsimp [q]; linarith
  have hq0 : 0<q := by dsimp [q]; positivity [he.exponent_pos]
  have hq1 : q≤1 := by dsimp [q]; linarith
  have H := SupportConditionalFar.far_component_negligible he hp hq hqα s
  rw [tendsto_order]
  refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨η',hη',hη''⟩ : ∃ η' : ℝ,0<η' ∧ ENNReal.ofReal η'+ENNReal.ofReal η'<η := by
    by_cases h : η=⊤
    · exact ⟨1,one_pos,by simp [h]⟩
    · refine ⟨η.toReal/3,by positivity [ENNReal.toReal_pos hη.ne' h],?_⟩
      rw [← ENNReal.ofReal_add (by positivity) (by positivity)]
      calc
        _ < ENNReal.ofReal η.toReal := (ENNReal.ofReal_lt_ofReal_iff (ENNReal.toReal_pos hη.ne' h)).mpr (by linarith [ENNReal.toReal_pos hη.ne' h])
        _ = η := ENNReal.ofReal_toReal h
  obtain ⟨W,hW,hclear⟩ := SupportEdgeSpacingAboveOne.relative_clearance he hp (le_of_not_ge hα1) s hties η' hη'
  have hW0 : 0<W := by linarith
  have hprob := (tendstoInMeasure_iff_norm.mp H (ε/W) (div_pos hε hW0)).eventually
    (Iio_mem_nhds (ENNReal.ofReal_pos.mpr hη'))
  have hpos : ∀ᵐ w ∂P,∀ i,0<s.obs i w := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0<x) by fun_prop)).mpr he.distance_pos
  filter_upwards [hclear,hprob,eventually_gt_atTop (0:ℕ)] with n hC hP hn
  let A := {w | ¬∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
    ∀ i : Fin n,i≠j → s.obs i w/W≤s.obs i w-Threshold.sampleMin s n w}
  let B := {w | ε/W≤‖sqrt (n:ℝ)*(Threshold.sampleMin s n w)^q*
    empiricalMean s (fun x ↦ x^(-q)) n w-0‖}
  have hA : P A<ENNReal.ofReal η' := by
    have ht : (ENNReal.ofReal η').toReal=η' := ENNReal.toReal_ofReal hη'.le
    exact (ENNReal.toReal_lt_toReal (measure_ne_top _ _) ENNReal.ofReal_ne_top).mp
      (by rw [ht]; exact hC)
  have hB : P B<ENNReal.ofReal η' := hP
  have hsub : {w | ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
      ε≤|(sqrt (n:ℝ))⁻¹*(∑ i ∈ Finset.univ.erase j,
        (log (s.obs i w-Threshold.sampleMin s n w)-log (s.obs i w)))|} ≤ᵐ[P] A∪B := by
    filter_upwards [hpos,hties] with w hw ht
    rintro ⟨j,hj,herr⟩
    by_cases hAw : w∈A
    · exact Or.inl hAw
    right
    obtain ⟨k,hk,hgap⟩ : ∃ k : Fin n,s.obs k w=Threshold.sampleMin s n w ∧
      ∀ i : Fin n,i≠k → s.obs i w/W≤s.obs i w-Threshold.sampleMin s n w := by
        exact not_not.mp hAw
    have hkj : k=j := Fin.ext (ht (hk.trans hj.symm))
    subst k
    let m := Threshold.sampleMin s n w
    have hm : 0<m := by dsimp [m]; rw [← hj]; exact hw j
    have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
    have hbound (i : Fin n) (hi : i∈Finset.univ.erase j) :
        |log (s.obs i w-m)-log (s.obs i w)|≤W*(m^q*(s.obs i w)^(-q)) := by
      have hd := hw i
      have hg := hgap i (Finset.mem_erase.mp hi).1
      have hg' : 0<s.obs i w-m := (div_pos hd hW0).trans_le hg
      have h := NSBetaMixedUniform.log_shift_ratio hd (B:=W) (u:=-m)
        (by linarith) (by simpa only [← sub_eq_add_neg] using hg)
      rw [← sub_eq_add_neg,abs_neg,abs_of_pos hm] at h
      have hx : 0<m/s.obs i w := div_pos hm hd
      have hx1 : m/s.obs i w≤1 := (div_le_iff₀ hd).mpr (by linarith)
      have hpow : m/s.obs i w≤(m/s.obs i w)^q := by
        calc
          _ = (m/s.obs i w)^(1:ℝ) := (Real.rpow_one _).symm
          _ ≤ _ := Real.rpow_le_rpow_of_exponent_ge hx hx1 hq1
      apply h.trans
      rw [Real.div_rpow hm.le hd.le,show m^q/(s.obs i w)^q=m^q*(s.obs i w)^(-q) by rw [Real.rpow_neg hd.le,div_eq_mul_inv]] at hpow
      rw [mul_div_assoc]
      exact mul_le_mul_of_nonneg_left hpow hW0.le
    have hsum := (Finset.abs_sum_le_sum_abs (fun i : Fin n ↦ log (s.obs i w-m)-log (s.obs i w))
      (Finset.univ.erase j)).trans
      (Finset.sum_le_sum hbound)
    have hnonneg (i : Fin n) : 0≤W*(m^q*(s.obs i w)^(-q)) :=
      mul_nonneg hW0.le (mul_nonneg (Real.rpow_nonneg hm.le _) (Real.rpow_nonneg (hw i).le _))
    have hsum' := hsum.trans (Finset.sum_le_sum_of_subset_of_nonneg (Finset.erase_subset _ _)
      (fun i _ _ ↦ hnonneg i))
    rw [← Finset.mul_sum,← Finset.mul_sum] at hsum'
    rw [abs_mul,abs_of_pos (inv_pos.mpr hs)] at herr
    have hE := herr.trans (mul_le_mul_of_nonneg_left hsum' (inv_nonneg.mpr hs.le))
    have hEq : (sqrt (n:ℝ))⁻¹*(W*(m^q*∑ i : Fin n,(s.obs i w)^(-q))) =
        W*(sqrt (n:ℝ)*m^q*empiricalMean s (fun x ↦ x^(-q)) n w) := by
      unfold empiricalMean
      rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (s.obs i w)^(-q))]
      simp only [smul_eq_mul]
      have hn' : (n:ℝ)≠0 := Nat.cast_ne_zero.mpr hn.ne'
      field_simp [hs.ne',hn']
      ring_nf
      rw [sq_sqrt (Nat.cast_nonneg n)]
    rw [hEq] at hE
    change ε/W≤‖sqrt (n:ℝ)*m^q*empiricalMean s (fun x ↦ x^(-q)) n w-0‖
    rw [sub_zero,Real.norm_eq_abs]
    apply (div_le_iff₀ hW0).mpr
    exact hE.trans (by simpa [mul_comm] using
      mul_le_mul_of_nonneg_left (le_abs_self (sqrt (n:ℝ)*m^q*empiricalMean s (fun x ↦ x^(-q)) n w)) hW0.le)
  exact ((measure_mono_ae hsub).trans (measure_union_le _ _)).trans_lt
    ((add_le_add hA.le hB.le).trans_lt hη'')



end Asymptotics.SupportConditionalLogBelowTwo
