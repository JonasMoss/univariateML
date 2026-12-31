module

public import Asymptotics.Families.FKMLContactPin
public import Asymptotics.Families.FKMLRegularWindow
public import Asymptotics.Basic.RelativeArgmax
import all Asymptotics.Families.FKMLGlobalUSC
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-! # Opposite support for the scale-only FKML contact fit

Issue #142. The contact bounds shrinkage by the sample minimum. On
the far side the tail divided by its power is the reflected-shape tail,
integrable throughout the open upper shape range.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw)
variable {r u v σ : ℝ} (hr : r ∈ Ico (-1:ℝ) 1)

include hr in
theorem reflected_integrable : Integrable (tail (-r)) unitLaw := by
  by_cases hz : r = 0
  · subst r
    exact (reflected_tail_memLp (by norm_num : (0:ℝ) < 1/2)).integrable (by norm_num)
  have hi : Integrable (fun p : ℝ ↦ p ^ (-r)) unitLaw :=
    (intervalIntegral.integrableOn_Ioo_rpow_iff one_pos).mpr (by linarith [hr.2])
  unfold tail
  simpa [tail,hz] using ((integrable_const (1:ℝ)).sub hi).div_const (-r)

theorem reflected_mul (hu : 0 < u) (r : ℝ) :
    tail (-r) u * u ^ r = tail r u := by
  by_cases hz : r = 0
  · simp [hz]
  simp only [tail,ite_eq_right hz,ite_eq_right (neg_ne_zero.mpr hz),Real.rpow_neg hu.le]
  have hn := (rpow_pos_of_pos hu r).ne'
  field_simp
  ring

include hr in
private theorem quantile_growth (hu : u ∈ Ioo (0:ℝ) 1) (hv : v ∈ Ioo (0:ℝ) 1)
    (h : 1-v < (1/2)*(1-u)) :
    (1-u)^r / 2 < quantile 1 r v - quantile 1 r u := by
  have huv : u < v := by linarith [hu.2]
  have hm {x : ℝ} (hx : x ∈ Icc u v) : x ∈ Ioo (0:ℝ) 1 :=
    ⟨hu.1.trans_le hx.1,hx.2.trans_lt hv.2⟩
  obtain ⟨z,hz,he⟩ := exists_hasDerivAt_eq_slope (quantile 1 r)
    (fun p ↦ p ^ ((1:ℝ)-1) + (1-p) ^ (r-1)) huv
    (fun p hp ↦ (quantile_deriv (hm hp)).continuousAt.continuousWithinAt)
    (fun p hp ↦ quantile_deriv (hm (Ioo_subset_Icc_self hp)))
  rw [eq_div_iff (sub_pos.mpr huv).ne',sub_self,rpow_zero] at he
  have hy := sub_pos.mpr hu.2
  have hz' := sub_pos.mpr (hz.2.trans hv.2)
  have hd := Real.rpow_le_rpow_of_nonpos hz' (sub_le_sub_left hz.1.le 1) (sub_nonpos.mpr hr.2.le)
  calc
    _ = (1-u)^(r-1)*((1-u)/2) := by rw [rpow_sub_one hy.ne']; field_simp
    _ < (1 + (1-z)^(r-1)) * (v-u) :=
      mul_lt_mul_of_le_of_lt_of_nonneg_of_pos (by linarith) (by linarith) (by positivity)
        (by positivity)
    _ = _ := he

include hr in
private theorem scale_half (hu : u ∈ Ioo (0:ℝ) 1) (hv : v ∈ Ioo (0:ℝ) 1)
    (hs : 0 < σ) (he : σ * quantile 1 r v = quantile 1 r u)
    (hs' : 1-σ < 1/2) (hb : (1-σ) * tail (-r) (1-u) ≤ 1/4) :
    (1/2:ℝ)*(1-u) ≤ 1-v := by
  by_contra! h
  have hg := quantile_growth hr hu hv h
  have hv' : 0 < quantile 1 r v := by
    have ht : v ≤ tail r (1-v) := (FKMLWindows.opposite_bounds hr.1 hr.2.le hv.1.le hv.2).1
    rw [quantile,tail_linear]
    linarith [hu.1]
  have hy := sub_pos.mpr hu.2
  have hp := rpow_pos_of_pos hy r
  have hs0 : 0 < 1-σ := by
    apply pos_of_mul_pos_left _ hv'.le
    rw [sub_mul,one_mul,he]
    exact (half_pos hp).trans hg
  have ht : quantile 1 r u ≤ tail r (1-u) := by rw [quantile,tail_linear]; linarith [hu.2]
  have h₁ := mul_le_mul_of_nonneg_right hb hp.le
  rw [mul_assoc,reflected_mul hy] at h₁
  have h₂ := (mul_le_mul_of_nonneg_left ht hs0.le).trans h₁
  have h₃ := mul_lt_mul_of_pos_left hg hs
  nlinarith only [h₂,h₃,he,mul_pos (show 0 < σ-1/2 by linarith) hp]

variable {n : ℕ} {w : Ω} {q : Chart}

include hr in
theorem scale_shrink (hn : 0 < n) (hq : q ∈ holds r ⟨false,true,false,false⟩)
    (hm : IsMaxOn (logTotal s r n w) (holds r ⟨false,true,false,false⟩) q) :
    1-q.1.2 ≤ sampleMin (leftGaps s 1 r) n w := by
  have ha := hq.2.1 rfl
  have hb := hq.2.2.2.1 rfl
  have hc := hq.2.2.2.2 rfl
  have he : anchored r q.1.2 (1-q.1.2) = q := by
    simp [anchored,Prod.ext_iff,ha,hb,hc]
  have hp := fit_positive s ⟨hr.1,hr.2.le⟩ hq hm
  rw [sampleMin,dite_eq_left (Finset.nonempty_range_iff.mpr hn.ne'),Finset.le_inf'_iff]
  intro i hi
  apply anchored_support hr hq.1.1
  rw [he]
  exact hp i (Finset.mem_range.mp hi)

variable [IsProbabilityMeasure P] {Q : ℕ → Ω → Chart}

include hr in
private theorem reflected_maximum (ε : ℝ) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, ∀ j < i.1,
      |tail (-r) (1-s.obs j i.2)| ≤ ε * (i.1:ℝ) := by
  have hm : Measurable (tail (-r)) := by unfold tail; fun_prop
  let f := fun u ↦ √|tail (-r) u|
  have hmf : Measurable f := by unfold f; fun_prop
  have hi : MemLp f 2 unitLaw := by
    apply (memLp_two_iff_integrable_sq hmf.aestronglyMeasurable).mpr
    simpa only [f,sq_sqrt (abs_nonneg _)] using (reflected_integrable hr).abs
  refine highProbability_of_ae_imp (Eventually.of_forall (fun _ ↦ True.intro)) ?_ ?_
  · intro n
    simp only [ofPred_forall]
    simp only [← Real.norm_eq_abs]
    exact NullMeasurableSet.iInter fun j ↦ NullMeasurableSet.iInter fun _ ↦
      nullMeasurableSet_le (hm.comp_aemeasurable
        (aemeasurable_const.sub (s.law j).aemeasurable)).norm aemeasurable_const
  filter_upwards [maximum_small (orientedRight s) hmf hi (sqrt_pos.mpr hε), sample_interior s]
    with w hw hu
  filter_upwards [hw] with n hn _ j hj
  have h := pow_le_pow_left₀ (abs_nonneg _) (hn j hj).le 2
  simpa only [f,orientedRight,inside,ite_eq_left (hu j),sq_abs,sq_sqrt (abs_nonneg _),
    mul_pow,sq_sqrt hε.le,sq_sqrt (Nat.cast_nonneg _)] using h

include hr in
theorem scale_support (h : GlobalFit s r ⟨false,true,false,false⟩ Q) :
    ∀ᶠ i in highProbability P, ∀ j < i.1, ∀ v ∈ Ioo (0:ℝ) 1,
      physical (Q i.1 i.2) v = physical (trueParam 1 r) (s.obs j i.2) →
      (1/2:ℝ)*(1-s.obs j i.2) ≤ 1-v := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  apply highProbability_of_bounded (boundedInProbability_of_limit (gap_limit s ⟨hr.1,hr.2.le⟩))
  intro R hR
  have hfit : ∀ᶠ i in highProbability P, Q i.1 i.2 ∈ holds r ⟨false,true,false,false⟩ ∧
      1-(Q i.1 i.2).1.2 ≤ sampleMin (leftGaps s 1 r) i.1 i.2 ∧
      ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [h,sample_interior s] with w hw hu
    exact ⟨(hw n hn).1,scale_shrink s hr (n := n) (by omega) (hw n hn).1 (hw n hn).2,hu⟩
  filter_upwards [hfit,reflected_maximum s hr (1/(4*R)) (by positivity),
    highProbability_atTop P (tendsto_natCast_atTop_atTop.eventually (eventually_gt_atTop (2*R)))]
    with i hf hmax hn hmin j hj v hv he
  obtain ⟨hq,hs,hu⟩ := hf
  have hn' : 0 < (i.1:ℝ) := lt_trans (by positivity : (0:ℝ) < 2*R) hn
  rw [norm_eq_abs] at hmin
  have hm := (mul_le_mul_of_nonneg_left hs hn'.le).trans ((le_abs_self _).trans hmin)
  apply scale_half hr (hu j) hv hq.1.1
  · simp only [physical,trueParam,hq.2.1 rfl,hq.2.2.2.1 rfl,hq.2.2.2.2 rfl,one_mul,
      add_right_inj] at he
    exact he
  · apply (mul_lt_mul_iff_right₀ hn').mp
    linarith
  apply (mul_le_mul_iff_right₀ hn').mp
  rw [← mul_assoc]
  have hp : 0 ≤ tail (-r) (1-s.obs j i.2) :=
    (hu j).1.le.trans (FKMLWindows.opposite_bounds (r := -r) (by linarith [hr.2])
      (by linarith [hr.1]) (hu j).1.le (hu j).2).1
  apply (mul_le_mul hm ((le_abs_self _).trans (hmax j hj)) hp hR.le).trans
  exact le_of_eq (by field_simp)

end Asymptotics.FKMLContact
