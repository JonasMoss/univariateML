module

public import Asymptotics.Families.FKMLContactScaleSlope
public import Asymptotics.Families.FKMLContactScaleWindow
public import Asymptotics.Families.FKMLContactScale
public import Asymptotics.Families.FKMLContactLocationGain
import all Asymptotics.Families.FKMLContactLocationGain
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The pinned scale gain equals half the scaled minimum to first order

Compare the actual optimized gain to a statistic of the same sample.
The location and scale fits can then be compared without an independence
assumption.

## Deviations
Location and both shapes are held. The left shape is one and the
right shape strictly less than one. Pinning and the approximation
hold with high probability at each fixed truth.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact

private theorem log_error {m n S R η : ℝ}
    (hn : 0 ≤ n) (hm : 0 ≤ m) (hm' : m ≤ 1 / 2) (he : 0 < η) (hsmall : m ≤ η)
    (hR : n * m ≤ R) (hS : |S + n / 2| ≤ n * η) :
    |log (1 - m) * S - n * m / 2| ≤ 3 * R * η := by
  have hp : 0 < 1-m := by linarith
  have hl : log (1-m) ≤ -m := by linarith [log_le_sub_one_of_pos hp]
  have hu : -log (1-m) ≤ m + 2*m*m := by
    have hh := log_le_sub_one_of_pos (inv_pos.mpr hp)
    rw [log_inv] at hh
    have hh' : (1-m)⁻¹ ≤ 1+m+2*m*m := by
      rw [inv_le_iff_one_le_mul₀ hp]
      nlinarith [mul_le_mul_of_nonneg_left hm' (sq_nonneg m)]
    linarith
  have hu' : |log (1-m)| ≤ 2*m := by
    rw [abs_of_nonpos (hl.trans (neg_nonpos.mpr hm))]
    nlinarith
  have hx := mul_le_mul hu' hS (abs_nonneg _) (by positivity)
  rw [← abs_mul,abs_le] at hx
  rw [abs_le]
  constructor <;> linarith only [hx,mul_le_mul_of_nonneg_left hu hn,
    mul_le_mul_of_nonneg_left hl hn,mul_le_mul_of_nonneg_left hsmall (mul_nonneg hn hm),
    mul_le_mul_of_nonneg_right hR he.le]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart}

theorem scale_gain_error (ht : t ∈ Ico (-1 : ℝ) 1)
    (hQ : ∀ n, AEMeasurable (Q n) P) (hf : GlobalFit s t scaleOnly Q)
    {G : ℕ → Ω → ℝ} (hm : ∀ n, AEMeasurable (G n) P)
    (he : ∀ᵐ w ∂P, ∀ᶠ n in atTop, G n w = gapGain s t Q n w) :
    TendstoInMeasure P (fun n w ↦ G n w - (n : ℝ) * sampleMin (leftGaps s 1 t) n w / 2)
      atTop (fun _ ↦ 0) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  have hg := gap_limit s ⟨ht.1,ht.2.le⟩
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  suffices h : ∀ᶠ i in highProbability P,
      ‖G i.1 i.2 - (i.1 : ℝ) * sampleMin (leftGaps s 1 t) i.1 i.2 / 2‖ < ε by
    simpa only [not_lt,sub_zero] using highProbability_iff.mp h
  apply highProbability_of_bounded (boundedInProbability_of_limit hg)
  intro R hR
  let η := ε / (4 * R)
  have hη : 0 < η := by unfold η; positivity
  have hη' : 3 * R * η < ε := by unfold η; field_simp; linarith
  obtain ⟨δ,hδ,hw⟩ := scale_mean_window s ht hη
  have htend := (tendsto_const_nhds (x:=R)).div_atTop (tendsto_natCast_atTop_atTop (R:=ℝ))
  have hs := scale_support s ht hf
  have hpin := scale_pinned s ht hQ hf
  refine highProbability_of_ae_imp (hpin.and (hs.and hw)) ?_ ?_
  · intro n
    have hx := hg.forall_aemeasurable n
    simp only [imp_iff_not_or,ofPred_or]
    exact (nullMeasurableSet_le hx.norm aemeasurable_const).compl.union
      (nullMeasurableSet_lt ((hm n).sub (hx.div_const 2)).norm aemeasurable_const)
  filter_upwards [hf,he,sample_interior s] with w hfit hG hp
  filter_upwards [eventually_ge_atTop 3,hG,htend.eventually_lt_const
      (lt_min hδ (lt_min hη (by norm_num : (0:ℝ)<1/2)))] with n hn hG' hn' haux hwin
  have hn₀ : 0 < (n:ℝ) := by positivity
  let m := sampleMin (leftGaps s 1 t) n w
  have hm₀ : 0 ≤ m := loc_scale_min_nonneg s ht (by omega : 0 < n)
  have hmR : (n:ℝ)*m ≤ R := (le_abs_self _).trans hwin
  have hb := ((le_div_iff₀ hn₀).mpr (show m*n ≤ R by rwa [mul_comm])).trans hn'.le
  obtain ⟨hmd,hmη,hmh⟩ := show m ≤ δ ∧ m ≤ η ∧ m ≤ 1/2 by simpa [le_min_iff] using hb
  have hm' : 0 < 1-m := by linarith
  obtain ⟨hq,hmax⟩ := hfit n hn
  have hscale : (Q n w).1.2 = 1-m := by
    have ha : 1-(Q n w).1.2 = m := haux.1
    linarith
  have hx : Q n w = ((1,1-m),1,t) :=
    Prod.ext (Prod.ext (hq.2.1 rfl) hscale) (Prod.ext (hq.2.2.2.1 rfl) (hq.2.2.2.2 rfl))
  have hpos (j : ℕ) (hj : j < n) : 0 < density (gap 1 t (s.obs j w)) ((1,1-m),1,t) := by
    have hl := fit_positive s ⟨ht.1,ht.2.le⟩ hq hmax j hj
    change 0 < density (gap 1 t (inside (s.obs j w))) (Q n w) at hl
    rwa [inside,ite_eq_left (hp j),hx] at hl
  have hs' (j : ℕ) (hj : j < n) (v : ℝ) (hv : v ∈ Ioo (0:ℝ) 1)
      (hy : physical ((1,1-m),1,t) v = gap 1 t (s.obs j w)) :
      1/2*(1-s.obs j w) ≤ 1-v := by
    apply haux.2.1 j hj v hv
    rwa [hx,true_gap one_pos]
  choose! u hu hu' hv heq using fun j hj ↦
    scale_increment ht (hp j) hm' hm₀ (hpos j hj) (hs' j hj)
  have hmean := haux.2.2 u (fun j hj ↦ by
    obtain ⟨σ,hσ,hx⟩ := hv j hj
    exact ⟨hp j,hu j hj,hu' j hj,σ,⟨(sub_le_sub_left hmd 1).trans hσ.1,hσ.2⟩,hx⟩)
  have heq' : G n w = log (1-m) * ∑ j ∈ Finset.range n, scaleScore 1 t (u j) := by
    rw [hG',gapGain,hx,Finset.mul_sum]
    exact Finset.sum_congr rfl fun j hj ↦ heq j (Finset.mem_range.mp hj)
  rw [heq',norm_eq_abs]
  exact (log_error hn₀.le hm₀ hmh hη hmη hmR hmean).trans_lt hη'

end Asymptotics.FKMLContact
