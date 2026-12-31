module

public import Asymptotics.Families.FKMLContactGapTrialLimit
public import Asymptotics.Families.FKMLContactRegularLocScaleInfo
import Mathlib.Tactic

set_option linter.style.header false

/-! # Integrable bound for the anchored FKML score difference

Issue #142. Cauchy's mean value theorem in probability coordinates also
handles a trial clipped at the contact, where the gap CDF is zero.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {r u v t R : ℝ} (hr : r ∈ Ico (-1:ℝ) (1/2))

private theorem anchored_mvt (r : ℝ) (hu : 0 ≤ u) (hv : v < 1) (huv : u < v) :
    ∃ z ∈ Ioo u v, anchoredScore r v - anchoredScore r u =
      (gap 1 r v - gap 1 r u) * anchoredSlope r z := by
  have hm {p : ℝ} (hp : p ∈ Ioo u v) : p ∈ Ioo (0:ℝ) 1 :=
    ⟨hu.trans_lt hp.1,hp.2.trans hv⟩
  have hc : ContinuousOn (anchoredScore r) (Icc u v) := by
    intro p hp
    rw [show anchoredScore r = fun u ↦ (u+tail r (1-u))*contribution r 1 (1-u)-1 from
      funext (anchoredScore_eq r)]
    have hy : 0 < 1-p := sub_pos.mpr (hp.2.trans_lt hv)
    have h : ContinuousAt (fun x : ℝ ↦ 1-x) p := by fun_prop
    have hw (a : ℝ) := h.rpow_const (p := a) (Or.inl hy.ne')
    simp only [contribution,sub_self,rpow_zero]
    refine ContinuousAt.continuousWithinAt ?_
    refine ContinuousAt.sub (ContinuousAt.mul (ContinuousAt.add continuousAt_id ?_) ?_) continuousAt_const
    · exact (tail_deriv r hy).continuousAt.comp h
    · exact (continuousAt_const.mul (hw (r-2))).div (((hw (r-1)).add continuousAt_const).pow 2)
        (by positivity)
  obtain ⟨z,hz,he⟩ := exists_ratio_hasDerivAt_eq_ratio_slope (anchoredScore r)
    (fun p ↦ anchoredSlope r p * jac 1 r p) huv hc
    (fun p hp ↦ by rw [anchored_eq]; exact FKMLMixed.derivS one_pos (hm hp))
    (gap 1 r) (jac 1 r) ((contact_gap_cont r hv).mono (Icc_subset_Icc hu le_rfl))
    (fun p hp ↦ gap_deriv one_pos (hm hp))
  rw [← mul_assoc] at he
  exact ⟨z,hz,mul_right_cancel₀ (jac_pos one_pos (hm hz)).ne' he.symm⟩

include hr in
private theorem contact_cdf (hv : v ∈ Ico (0:ℝ) 1) : cdfGap 1 r (gap 1 r v) = v := by
  rcases hv.1.eq_or_lt with h | h
  · rw [← h,contact_gap_zero]
    refine le_antisymm ?_ measureReal_nonneg
    simpa [cdfGap] using gap_cdf_le one_pos (show r ∈ Icc (-1:ℝ) 1 from ⟨hr.1,by linarith [hr.2]⟩)
      (le_refl (0:ℝ))
  exact gap_cdf_eq one_pos r ⟨h,hv.2⟩

include hr in
private theorem trial_mvt (hu : u ∈ Ioo (0:ℝ) 1) (hv : v ∈ Icc (0:ℝ) ((1+u)/2))
    (hs : gap 1 r u ≤ 2*(1+gap 1 r v)) :
    ∃ z ∈ Ioo (0:ℝ) 1, (1/2)*(1-u) ≤ 1-z ∧ gap 1 r u ≤ 2*(1+gap 1 r z) ∧
      anchoredScore r v - anchoredScore r u =
      (gap 1 r v - gap 1 r u) * anchoredSlope r z := by
  have hv' : v < 1 := hv.2.trans_lt (by linarith [hu.2])
  rcases lt_trichotomy u v with h|h|h
  · obtain ⟨z,hz,he⟩ := anchored_mvt r hu.1.le hv' h
    have hz' : z ∈ Ioo (0:ℝ) 1 := ⟨hu.1.trans hz.1,hz.2.trans hv'⟩
    have hg := gap_strictMonoOn one_pos r hu hz' hz.1
    exact ⟨z,hz',by linarith [hz.2,hv.2],by linarith [contact_gap_pos hr hu],he⟩
  · subst v
    exact ⟨u,hu,by linarith [hu.2],hs,by simp⟩
  obtain ⟨z,hz,he⟩ := anchored_mvt r hv.1 hu.2 h
  have hz' : z ∈ Ioo (0:ℝ) 1 := ⟨hv.1.trans_lt hz.1,hz.2.trans hu.2⟩
  have hg : gap 1 r v < gap 1 r z := by
    rcases hv.1.eq_or_lt with h₀|h₀
    · rw [← h₀,contact_gap_zero]; exact contact_gap_pos hr hz'
    exact gap_strictMonoOn one_pos r ⟨h₀,hv'⟩ hz' hz.1
  exact ⟨z,hz',by linarith [hu.2,hz.2],by linarith,by linarith⟩

private theorem increment_bound {x : ℝ} (hx : 0 < x) {n : ℕ} (hn : 0 < n)
    (hR : 0 ≤ R) (hσ : 1/2 < 1+t/√(n:ℝ)) :
    √(n:ℝ) * |max 0 ((x-R/(n:ℝ))/(1+t/√(n:ℝ))) - x| ≤ 2*(R+|t|)*(1+x) := by
  have hσ' : 0 < 1+t/√(n:ℝ) := by linarith
  have hp (y : ℝ) : |max 0 y - x| ≤ |y-x| := by
    rcases le_total 0 y with h|h
    · rw [max_eq_right h]
    rw [max_eq_left h,zero_sub,abs_neg,abs_of_pos hx,abs_of_nonpos (by linarith : y-x ≤ 0)]
    linarith
  refine (mul_le_mul_of_nonneg_left (hp _) (sqrt_nonneg _)).trans ?_
  nth_rw 1 [← abs_of_nonneg (sqrt_nonneg (n:ℝ))]
  rw [← abs_mul,trial_increment t R x hn hσ',
    abs_div,abs_of_pos hσ',div_le_iff₀ hσ']
  apply (abs_sub _ _).trans
  rw [abs_mul,abs_neg,abs_of_pos hx,abs_of_nonneg (show 0 ≤ R/√(n:ℝ) by positivity)]
  have hn1 : 1 ≤ √(n:ℝ) := Real.one_le_sqrt.mpr (by exact_mod_cast Nat.succ_le_of_lt hn)
  have hR' : R/√(n:ℝ) ≤ R := div_le_self hR hn1
  have ha : 0 ≤ 2*(R+|t|)*(1+x) := by positivity
  nlinarith [mul_le_mul_of_nonneg_left hσ.le ha,abs_nonneg t,mul_nonneg hR hx.le]

include hr in
theorem trial_envelope (t : ℝ) (hR : 0 ≤ R) :
    ∃ H : ℝ → ℝ, Measurable H ∧ Integrable H unitLaw ∧
      ∀ᶠ i in highProbability P, ∀ j < i.1, |trialDifference r t R i.1 (s.obs j i.2)| ≤ H (s.obs j i.2) := by
  obtain ⟨H,hm,hi,h⟩ := anchored_envelope hr
  refine ⟨fun u ↦ 2*(R+|t|)*H u,measurable_const.mul hm,hi.const_mul _,?_⟩
  have hs := trial_scale t
  have hd := (tendsto_const_nhds (x:=R)).div_atTop (tendsto_natCast_atTop_atTop (R:=ℝ))
  filter_upwards [trial_guard s hr t hR,highProbability_atTop P (eventually_gt_atTop 0),
    highProbability_atTop P (hs.eventually (Ioo_mem_nhds (by norm_num : (1:ℝ)/2<1)
      (by norm_num : (1:ℝ)<2))),highProbability_atTop P (hd.eventually_lt_const zero_lt_one)]
    with i hi hn hσ hd' j hj
  let u := s.obs j i.2
  obtain ⟨hu,hg⟩ := hi j hj
  change u ∈ Ioo (0:ℝ) 1 at hu
  have hw : (1+u)/2 ∈ Ico (0:ℝ) 1 := ⟨by linarith [hu.1],by linarith [hu.2]⟩
  obtain ⟨v,hv,he⟩ := contact_gap_image r hw (show trialGap r t R i.1 u ∈ _ from
    ⟨le_max_left _ _,hg⟩)
  have hσ' : 0 < 1+t/√(i.1:ℝ) := by linarith [hσ.1]
  have hy : gap 1 r u ≤ 2*(1+gap 1 r v) := by
    have h₁ := (div_le_iff₀ hσ').mp (show (gap 1 r u-R/(i.1:ℝ))/(1+t/√(i.1:ℝ))
      ≤ gap 1 r v from he ▸ le_max_right _ _)
    have h₂ : 0 ≤ gap 1 r v := he.symm ▸ le_max_left _ _
    nlinarith only [h₁,hd',mul_le_mul_of_nonneg_left hσ.2.le h₂]
  obtain ⟨z,hz,hz₁,hz₂,hz₃⟩ := trial_mvt hr hu hv hy
  have hc : cdfGap 1 r (trialGap r t R i.1 u) = v := by
    rw [← he,contact_cdf hr ⟨hv.1,hv.2.trans_lt hw.2⟩]
  have hx := increment_bound (contact_gap_pos hr hu) hn hR hσ.1
  change √(i.1:ℝ)*|trialGap r t R i.1 u - gap 1 r u| ≤ _ at hx
  change |√(i.1:ℝ) * (anchoredScore r (cdfGap 1 r (trialGap r t R i.1 u)) -
    anchoredScore r u)| ≤ _
  rw [hc,hz₃,he,abs_mul,abs_of_nonneg (sqrt_nonneg _),abs_mul,← mul_assoc]
  apply (mul_le_mul_of_nonneg_right hx (abs_nonneg _)).trans
  rw [mul_assoc]
  exact mul_le_mul_of_nonneg_left (h u hu z hz hz₁ hz₂) (by positivity)

omit [IsProbabilityMeasure P] in
private theorem trial_mean_eq (r t R : ℝ) (n : ℕ) (w : Ω) :
    empiricalMean s (trialDifference r t R n) n w =
      normalizedScore s (anchoredTrial r t R n) n w - normalizedScore s (anchoredScore r) n w := by
  simp only [empiricalMean,normalizedScore,trialDifference,smul_eq_mul,← Finset.mul_sum,
    Finset.sum_sub_distrib,← mul_sub,← mul_assoc]
  have he : (n:ℝ)⁻¹ * √(n:ℝ) = (√(n:ℝ))⁻¹ := by
    by_cases hn : n = 0
    · simp [hn]
    field_simp
    exact Real.sq_sqrt (Nat.cast_nonneg _)
  rw [he]

include hr in
theorem anchored_trial_limit (t : ℝ) (hR : 0 ≤ R) :
    TendstoInMeasure P (fun n w ↦ normalizedScore s (anchoredTrial r t R n) n w -
      normalizedScore s (anchoredScore r) n w) atTop (fun _ ↦ -t * anchoredInfo r) := by
  obtain ⟨H,hm,hi,hb⟩ := trial_envelope s hr t hR
  let g (u : ℝ) := -t * (gap 1 r u * anchoredSlope r u)
  have hg : Measurable g := measurable_const.mul
    ((measurable_gap 1 r).mul (FKMLMixed.measurable_slopeS 1 r))
  have ht : ∀ᵐ u ∂unitLaw, Tendsto (fun n ↦ trialDifference r t R n u) atTop (𝓝 (g u)) := by
    unfold unitLaw
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
    exact trialDifference_pointwise hr hu t R
  have h := sample_envelope_limit s (trialDifference_measurable r t R) hg
    ((anchored_curv_integrable hr).const_mul (-t)) hm hi ht hb
  have he : (∫ u, g u ∂unitLaw) = -t * anchoredInfo r := by
    unfold g
    rw [integral_const_mul,anchored_information hr]
  simp_rw [he,trial_mean_eq] at h
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  have hl := Metric.tendsto_nhds.mp h ε hε
  rw [highProbability_iff] at hl
  simpa only [not_lt] using hl

end Asymptotics.FKMLContact
