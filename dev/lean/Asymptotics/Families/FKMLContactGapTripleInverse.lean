module

public import Asymptotics.Families.FKMLContactGapFastTriple
import Mathlib.Tactic

set_option linter.style.header false

/-! # Mean inverse fitted gap from FKML scale stationarity, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {b p t σ : ℝ} {Q : ℕ → Ω → Chart}

private theorem contribution_lower (hb : b ∈ Ioo (0:ℝ) 1) (hp : p ∈ Ioc (0:ℝ) 1) :
    (1-b)/4 ≤ contribution b 1 p * gap b 1 p := by
  have hp0 := hp.1
  have hb0 := hb.1
  have hb1 := sub_pos.mpr hb.2
  have h : p ≤ p^b := by simpa using rpow_le_rpow_of_exponent_ge hp0 hp.2 hb.2.le
  have he : contribution b 1 p = (1-b)*p^b/(p^b+p)^2 := by
    rw [contribution,sub_self,rpow_zero,show b-2 = b-1-1 by ring,
      rpow_sub_one hp0.ne' (b-1),rpow_sub_one hp0.ne' b]
    field_simp
  rw [he,opposite_contact_gap,div_mul_eq_mul_div,le_div_iff₀ (by positivity)]
  have hs : (p^b+p)^2 ≤ (2*p^b)^2 := by gcongr; linarith
  apply (mul_le_mul_of_nonneg_left hs (by positivity : 0 ≤ (1-b)/4)).trans
  nlinarith [show 0 ≤ (1-b)*p^b*(b*p) by positivity]

private theorem inverse_bound (ht : t ∈ Ico (1/2:ℝ) 1)
    (hb : b ∈ Ioo (0:ℝ) 1) (hp : p ∈ Ioc (0:ℝ) 1)
    (hb' : b < (1+t)/2) (hs : 1/2 < σ) :
    (t*σ/b * gap b 1 p)⁻¹ ≤ 4 * (1+8/(1-t)*(anchoredScore b (1-p)+1)) := by
  have hp0 := hp.1
  have hb0 := hb.1
  have ht1 := sub_pos.mpr ht.2
  have hg : 0 < gap b 1 p := by rw [opposite_contact_gap]; positivity
  have hx : 0 ≤ gap 1 b (1-p) := by
    rw [contact_gap_eq,sub_sub_cancel,tail,ite_eq_right hb0.ne']
    exact add_nonneg (sub_nonneg.mpr hp.2)
      (div_nonneg (sub_nonneg.mpr (rpow_le_one hp0.le hp.2 hb0.le)) hb0.le)
  have hc : (1-t)/8 ≤ contribution b 1 p * gap b 1 p :=
    le_trans (by linarith) (contribution_lower hb hp)
  have he : anchoredScore b (1-p)+1 = gap 1 b (1-p)*contribution b 1 p := by
    rw [anchoredScore_eq,contact_gap_eq,sub_sub_cancel,sub_add_cancel]
  have hd : 1/4 ≤ t*σ/b := by
    rw [le_div_iff₀ hb0]
    nlinarith [ht.1,hb.2]
  rw [mul_inv,he]
  apply (mul_le_mul_of_nonneg_right (show (t*σ/b)⁻¹ ≤ 4 by
    rw [inv_le_iff_one_le_mul₀ (by linarith : 0 < t*σ/b)]; linarith)
    (inv_nonneg.mpr hg.le)).trans
  apply mul_le_mul_of_nonneg_left _ (by norm_num)
  rw [inv_le_iff_one_le_mul₀ hg]
  have h : 1 ≤ gap b 1 p + gap 1 b (1-p) := by
    nlinarith [contact_gap_complement hb0 p,hb.2]
  apply h.trans
  rw [add_mul,one_mul]
  apply add_le_add_right
  rw [div_mul_eq_mul_div,div_mul_eq_mul_div,le_div_iff₀ ht1]
  nlinarith [mul_le_mul_of_nonneg_left hc hx]

theorem triple_inverse (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t locScaleOpposite Q) :
    ∃ C > (0:ℝ), ∀ᶠ i in highProbability P, ∑ j ∈ Finset.range i.1,
      ((rightGaps s 1 t).obs j i.2 + tripleShift s t Q i.1 i.2)⁻¹ ≤ C*i.1 := by
  have ht1 := sub_pos.mpr ht.2
  refine ⟨4*(1+8/(1-t)),by positivity,?_⟩
  have ht' : t ∈ Icc (-1:ℝ) 1 := ⟨by linarith [ht.1],ht.2.le⟩
  have hb : Consistent P (fun n w ↦ (Q n w).2.2) t := by
    apply tendstoInMeasure_of_tendsto_ae (fun n ↦ (hm n).snd.snd.aestronglyMeasurable)
    filter_upwards [fit_tendsto s ht' h] with w hw
    exact hw.snd_nhds.snd_nhds
  have hσ : Consistent P (fun n w ↦ (Q n w).1.2) 1 := by
    apply tendstoInMeasure_of_tendsto_ae (fun n ↦ (hm n).fst.snd.aestronglyMeasurable)
    filter_upwards [fit_tendsto s ht' h] with w hw
    exact hw.fst_nhds.snd_nhds
  filter_upwards [triple_sample s ht hm h,
    (highProbability_tendsto hb).eventually_lt_const (by linarith : t < (1+t)/2),
    (highProbability_tendsto hσ).eventually_const_lt (by norm_num : (1:ℝ)/2 < 1)]
    with i hi hb' hs
  obtain ⟨_,_,hb₀,_,_,hg,_,v,hv,_,hz,_⟩ := hi
  let b := (Q i.1 i.2).2.2
  calc
    _ ≤ ∑ j ∈ Finset.range i.1, 4 * (1+8/(1-t)*(anchoredScore b (1-v j)+1)) := by
      apply Finset.sum_le_sum
      intro j hj
      have h' := hv j (Finset.mem_range.mp hj)
      rw [hg j,h'.2]
      exact inverse_bound ht hb₀ h'.1 hb' hs
    _ = _ := by
      rw [← Finset.mul_sum,Finset.sum_add_distrib,← Finset.mul_sum,Finset.sum_add_distrib]
      rw [show (∑ j ∈ Finset.range i.1, anchoredScore b (1-v j)) = 0 from hz]
      simp
      ring

end Asymptotics.FKMLContact
