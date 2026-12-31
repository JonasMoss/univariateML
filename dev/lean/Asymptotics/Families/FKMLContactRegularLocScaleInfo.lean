module

public import Asymptotics.Families.FKMLContactRegularLocScaleSlope
public import Asymptotics.Families.FKMLContactRegularScale
import all Asymptotics.Families.FKMLContactRegularLocScaleScore
import all Asymptotics.Families.FKMLMixedScaleInfo
import Mathlib.Tactic

set_option linter.style.header false

/-! # Anchored score envelope and Fisher identity at a contact

Issue #142. The envelope accounts for a relative gap change on the
unbounded side, including the shape minus one.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

variable {r p v : ℝ} (hr : r ∈ Ico (-1:ℝ) (1/2))

include hr in
private theorem gap_pos (hp : p ∈ Ioo (0:ℝ) 1) : 0 < gap 1 r p :=
  (rpow_pos_of_pos hp.1 _).trans_le
    (power_le_gap one_pos ⟨hr.1,by linarith [hr.2]⟩ ⟨hp.1.le,hp.2⟩)

include hr in
theorem anchored_envelope :
    ∃ H : ℝ → ℝ, Measurable H ∧ Integrable H unitLaw ∧
      ∀ p ∈ Ioo (0:ℝ) 1, ∀ v ∈ Ioo (0:ℝ) 1, (1/2)*(1-p) ≤ 1-v →
        gap 1 r p ≤ 2*(1+gap 1 r v) → (1+gap 1 r p)*|anchoredSlope r v| ≤ H p := by
  have hr' : r ∈ Ico (-1:ℝ) 1 := ⟨hr.1,by linarith [hr.2]⟩
  rcases lt_or_ge r 0 with h|h
  · refine ⟨fun _ ↦ 72*(2+1/(-r)),measurable_const,integrable_const _,?_⟩
    intro p hp v hv _ hg
    have hp' := gap_pos hr hp
    have hv' := gap_pos hr hv
    have hy := sub_pos.mpr hv.2
    have hr0 := neg_pos.mpr h
    have ha := rpow_le_one hy.le (sub_le_self _ hv.1.le) hr0.le
    have hb : tail (-r) (1-v) ≤ 1/(-r) := by
      rw [tail,ite_eq_right hr0.ne']
      exact div_le_div_of_nonneg_right (sub_le_self _ (rpow_nonneg hy.le _)) hr0.le
    have hc : (1+gap 1 r v)*(1-v)^(-r) ≤ 2+1/(-r) := by
      rw [contact_gap_eq,← add_assoc,add_mul]
      have he : tail r (1-v)*(1-v)^(-r) = tail (-r) (1-v) := by
        simpa using reflected_mul hy (-r)
      rw [he]
      exact add_le_add ((mul_le_of_le_one_right (by linarith [hv.1]) ha).trans
        (by linarith [hv.2])) hb
    have hs := anchored_slope_bound hr' hv
    rw [abs_of_pos hs.1]
    apply (mul_le_mul (show 1+gap 1 r p ≤ 3*(1+gap 1 r v) by linarith) hs.2
      hs.1.le (by positivity)).trans
    have hd := (mul_le_of_le_one_right (by positivity : 0 ≤ (1+gap 1 r v)*(1-v)^(-r)) ha).trans hc
    linarith only [hd]
  let f := fun p : ℝ ↦ 2*(1-p)^(-r) + |tail (-r) (1-p)|
  have h2 : MemLp f 2 unitLaw :=
    (((power_memLp hr.2).const_mul 2).add (reflected_tail_memLp hr.2).abs).comp_measurePreserving
      reflection
  have hm : Measurable f := by unfold f tail; fun_prop
  let C := (1/2:ℝ)^(-r)
  refine ⟨fun p ↦ 24*C^2*f p^2, measurable_const.mul (hm.pow_const 2),
    h2.integrable_sq.const_mul _,?_⟩
  intro p hp v hv hgap _
  have hy := sub_pos.mpr hp.2
  have hp' := gap_pos hr hp
  have hc : 0 < C := by unfold C; positivity
  have ha := rpow_pos_of_pos hy (-r)
  have hb : (1-v)^(-r) ≤ C*(1-p)^(-r) := by
    unfold C
    rw [← mul_rpow (by norm_num : (0:ℝ)≤1/2) hy.le]
    exact rpow_le_rpow_of_nonpos (by positivity) hgap (neg_nonpos.mpr h)
  have hd : (1+gap 1 r p)*(1-p)^(-r) ≤ f p := by
    rw [contact_gap_eq,← add_assoc,add_mul]
    have he : tail r (1-p)*(1-p)^(-r) = tail (-r) (1-p) := by
      simpa using reflected_mul hy (-r)
    rw [he]
    exact add_le_add (mul_le_mul_of_nonneg_right (by linarith [hp.2]) ha.le) (le_abs_self _)
  have he : (1-p)^(-r) ≤ f p :=
    (le_mul_of_one_le_left ha.le (by linarith : 1 ≤ 1+gap 1 r p)).trans hd
  have hs := anchored_slope_bound hr' hv
  rw [abs_of_pos hs.1]
  apply (mul_le_mul_of_nonneg_left (hs.2.trans (mul_le_mul_of_nonneg_left
    (pow_le_pow_left₀ (rpow_nonneg (sub_pos.mpr hv.2).le _) hb 2) (by norm_num))) (by positivity :
      0 ≤ 1+gap 1 r p)).trans
  have hh := mul_le_mul hd he ha.le (ha.le.trans he)
  linarith only [mul_le_mul_of_nonneg_left hh (sq_nonneg C)]

include hr in
theorem anchored_curv_integrable :
    Integrable (fun p ↦ gap 1 r p * anchoredSlope r p) unitLaw := by
  obtain ⟨H,_,hi,h⟩ := anchored_envelope hr
  apply hi.mono' (((measurable_gap 1 r).mul (FKMLMixed.measurable_slopeS 1 r)).aestronglyMeasurable)
  unfold unitLaw
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
  have hg := gap_pos hr hp
  apply le_trans _ (h p hp p hp (by linarith [hp.2]) (by linarith))
  change ‖gap 1 r p * anchoredSlope r p‖ ≤ _
  simp only [norm_eq_abs,abs_mul,abs_of_pos hg]
  exact mul_le_mul_of_nonneg_right (le_add_of_nonneg_left one_pos.le) (abs_nonneg _)

open FKMLMixed (truncS truncD criterionD criterion_bound criterion_measurable trunc_end trunc_deriv
  S scaleCurv derivS slopeS)

include hr in
private theorem domination :
    Integrable (fun p ↦ S 1 r p ^ 2 + |scaleCurv 1 r p|) unitLaw := by
  have h := anchored_memLp hr
  rw [anchored_eq] at h
  exact h.integrable_sq.add (anchored_curv_integrable hr).abs

include hr in
private theorem integrated {c : ℝ} (hc : 0 < c) :
    ∫ p, criterionD 1 r c p ∂unitLaw = 0 := by
  have hder (p) (hp : p ∈ Ioo (0:ℝ) 1) :
      HasDerivAt (fun v ↦ flux r v * truncS c (S 1 r v)) (criterionD 1 r c p) p := by
    have hf := flux_deriv (r := r) hp
    rw [anchored_eq] at hf
    have hg : flux r p * jac 1 r p = -gap 1 r p := by
      have hy := sub_pos.mpr hp.2
      rw [contact_gap_eq]
      simp only [flux,scaleFlux,quantile,displacement,jac,sub_self,rpow_zero,one_mul,
        show tail 1 p = 1-p by simp [tail]]
      field_simp
      ring
    convert hf.mul ((trunc_deriv hc _).comp _ (derivS (r := r) one_pos hp)) using 1
    · rfl
    simp only [criterionD,scaleCurv,Function.comp_apply]
    linear_combination -(truncD c (S 1 r p)*slopeS 1 r p)*hg
  have hi : IntervalIntegrable (criterionD 1 r c) volume 0 1 := by
    rw [intervalIntegrable_iff_integrableOn_Ioo_of_le zero_le_one]
    exact (domination hr).mono' (criterion_measurable (t := 1) (r := r) c).aestronglyMeasurable
      (Eventually.of_forall (criterion_bound (t := 1) (r := r) hc.le))
  have hright : Tendsto (flux r) (𝓝[<] 1) (𝓝 0) := by
    have hf : Tendsto (fun x : ℝ ↦ 1-x) (𝓝[<] 1) (𝓝[>] 0) := by
      rw [tendsto_nhdsWithin_iff]; constructor
      · simpa using ((show Continuous (fun x : ℝ ↦ 1-x) by fun_prop).continuousAt
          (x := 1)).continuousWithinAt (s := Iio 1) |>.tendsto
      · filter_upwards [self_mem_nhdsWithin] with x hx using sub_pos.mpr hx
    have hd : Tendsto (displacement 1 r) (𝓝[<] 1) (𝓝 0) := by
      unfold displacement
      simpa [Function.comp_def,displacement,add_comm] using
        (left_limit (a := r) (b := 1) (by linarith [hr.2])).comp hf
    unfold flux
    simpa only [zero_add] using hd.add (contact_flux_right ⟨hr.1,by linarith [hr.2]⟩)
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto zero_lt_one hder hi
    (trunc_end hc (flux_left_zero r)) (trunc_end hc hright)
  rwa [intervalIntegral.integral_of_le zero_le_one, integral_Ioc_eq_integral_Ioo, sub_zero] at h

include hr in
theorem anchored_information :
    (∫ p, gap 1 r p * anchoredSlope r p ∂unitLaw) = anchoredInfo r := by
  obtain ⟨c,_,hc,hl⟩ := exists_seq_strictAnti_tendsto (0 : ℝ)
  have h : Tendsto (fun n ↦ ∫ p, criterionD 1 r (c n) p ∂unitLaw) atTop
      (𝓝 (∫ p, criterionD 1 r 0 p ∂unitLaw)) := by
    apply tendsto_integral_of_dominated_convergence _ _ (domination hr)
    · intro n
      exact Eventually.of_forall (criterion_bound (t := 1) (r := r) (hc n).le)
    · filter_upwards with p
      have h : ContinuousAt (fun x ↦ criterionD 1 r x p) 0 := by
        unfold criterionD truncS truncD
        fun_prop (disch := norm_num)
      exact h.tendsto.comp hl
    · intro n
      exact (criterion_measurable (t := 1) (r := r) _).aestronglyMeasurable
  simp_rw [integrated hr (hc _)] at h
  have hz := tendsto_nhds_unique h tendsto_const_nhds
  have he : criterionD 1 r 0 = fun p ↦ anchoredScore r p ^ 2 - gap 1 r p * anchoredSlope r p := by
    ext
    simp [anchored_eq,criterionD,truncS,truncD,sq,scaleCurv,anchoredSlope]
  rw [he,integral_sub (anchored_memLp hr).integrable_sq (anchored_curv_integrable hr)] at hz
  exact (sub_eq_zero.mp hz).symm

end Asymptotics.FKMLContact
