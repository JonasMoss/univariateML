module

public import Asymptotics.Families.FKMLHeldSelection
public import Asymptotics.Families.FKMLJointJacobian
import all Asymptotics.Families.FKMLJointDerivative
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A first bound on the shape score at a competitive fit

Both fractional exponents stay away from one near truth. The logarithm
of the fitted quantile slope therefore controls the two log probabilities
in the shape score. Summation uses competitiveness and a law of large
numbers at truth, without any bound on individual fitted clearances.

## Deviations
The resulting bound is of order sample size. It does not establish the
root-sample-size rate of the shape score.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology Asymptotics.Face
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLJoint
namespace Asymptotics.FKMLHeld

variable {t r a b L d p η : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  [IsProbabilityMeasure P] {S : Set Chart} {Q : ℕ → Ω → Chart}

private theorem log_control (ha : a ∈ Frac) (hb : b ∈ Frac)
    (hp : p ∈ Ioo (0 : ℝ) 1) (he : η ≤ 1 - a) (hη : 0 < η) :
    η * |component a b p| ≤
      10 * η + 7 * log (p ^ (a-1) + (1-p) ^ (b-1)) := by
  have hx := log_le_log (rpow_pos_of_pos hp.1 (a-1))
    (le_add_of_nonneg_right (rpow_nonneg (sub_pos.mpr hp.2).le (b-1)))
  rw [log_rpow hp.1] at hx
  have hy := mul_le_mul_of_nonneg_right he (abs_nonneg (log p))
  have hz := mul_le_mul_of_nonneg_left (component_bound ha hb hp) hη.le
  rw [abs_of_neg (log_neg hp.1 hp.2)] at hy hz
  linarith only [hx,hy,hz]

private theorem fitted_bound (ha : a ∈ Frac) (hb : b ∈ Frac)
    (he : η ≤ 1 - a) (hf : η ≤ 1 - b) (hη : 0 < η) (hL : 1 ≤ L) (hd : d ∈ Ioo 0 L) :
    η * ‖score a b (trialProb L d a b)‖ ≤
      10 * η + 7 * |log (1/4)| - 7 * endpointLog a b L d 0 := by
  have ha0 : 0 < a := by linarith [ha.1]
  have hb0 : 0 < b := by linarith [hb.1]
  let u := trialProb L d a b
  have hu : u ∈ Ioo (0:ℝ) 1 := (trial_eq ha0 hb0 (by linarith) hd).1
  have hu' : 1-u ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hu.2,sub_lt_self _ hu.1⟩
  have h₁ := log_control ha hb hu he hη
  have h₂ := log_control hb ha hu' hf hη
  rw [sub_sub_cancel,add_comm ((1-u) ^ (b-1))] at h₂
  have h₃ : 1/4 ≤ L / (1/a+1/b) := by
    rw [le_div_iff₀ (by positivity)]
    linarith [(div_le_iff₀ ha0).mpr (by linarith [ha.1] : 1 ≤ 2*a),
      (div_le_iff₀ hb0).mpr (by linarith [hb.1] : 1 ≤ 2*b)]
  have h₄ := (neg_abs_le (log (1/4))).trans (log_le_log (by norm_num) h₃)
  simp only [score,Prod.norm_def,Real.norm_eq_abs,mul_max_of_nonneg _ _ hη.le,
    endpointLog,add_zero,FKMLFractionalDensity.logDensity]
  unfold u trialProb at h₁ h₂
  unfold trialProb
  exact max_le (by linarith only [h₁,h₄]) (by linarith only [h₂,h₄])

omit [IsProbabilityMeasure P] in
private theorem truth_sum (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (n : ℕ) (w : Ω) :
    likelihood s t r n w (truth t r) =
      ↑(∑ j ∈ Finset.range n, log (density ((leftGaps s t r).obs j w) (trueParam t r))) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have he : fromChart t r (truth t r) = trueParam t r := by
    rw [← toChart_true ht0 hr0]
    exact fromChart_toChart ht0 hr0 ht0 hr0
  have hm : truth t r ∈ localSet t r := mem_of_mem_nhds (localSet_mem ht hr)
  unfold likelihood extendedTotal
  refine Eq.trans ?_ (map_sum Real.toERealAddHom _ _).symm
  apply Finset.sum_congr rfl
  intro i _
  have hd := density_fromChart hm (s.obs i w)
  rw [he] at hd
  simp only [leftGaps, hd, AffinityWindow.logL, ite_eq_right (truth_pos ht0 hr0 _).ne']
  rfl

theorem coarse (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hc : trueParam t r ∈ S) (h : Held s t r S Q) :
    ∃ D : ℝ, 0 < D ∧ ∀ᶠ i in highProbability P,
      ‖∑ j ∈ Finset.range i.1, fittedScore t r (toChart t r (Q i.1 i.2)) (s.obs j i.2)‖ ≤
        D * (i.1 : ℝ) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  let η := min (1-t) (1-r) / 2
  have hη : 0 < η := half_pos (lt_min (sub_pos.mpr ht.2) (sub_pos.mpr hr.2))
  have hlim := chart_limit s ht hr hc h
  have hnear : ∀ᶠ q in 𝓝 (truth t r),
      q.2.1 ∈ Ioo (1/2:ℝ) (1-η) ∧ q.2.2 ∈ Ioo (1/2:ℝ) (1-η) ∧ 1 < spanUnits t r q := by
    have ha : Continuous (fun q : Chart ↦ q.2.1) := by fun_prop
    have hb : Continuous (fun q : Chart ↦ q.2.2) := by fun_prop
    have hL : Continuous (spanUnits t r) := by unfold spanUnits; fun_prop
    refine (ha.continuousAt.eventually (isOpen_Ioo.mem_nhds
      (show t ∈ Ioo (1/2:ℝ) (1-η) from ⟨ht.1,?_⟩))).and
      ((hb.continuousAt.eventually (isOpen_Ioo.mem_nhds
        (show r ∈ Ioo (1/2:ℝ) (1-η) from ⟨hr.1,?_⟩))).and
        (hL.continuousAt.eventually (lt_mem_nhds ?_)))
    · unfold η; linarith [min_le_left (1-t) (1-r),ht.2]
    · unfold η; linarith [min_le_right (1-t) (1-r),hr.2]
    · simp [spanUnits,truth,div_pos ht0 hr0]
  let T := fun x ↦ log (density x (trueParam t r))
  let m := ∫ x, T x ∂gapLaw t r
  have hm := density_measurable (true_mem ht hr)
  have hw := (leftGaps s t r).empiricalMean_highProbability (Real.measurable_log.comp hm)
    (true_log_integrable ht hr hm) one_pos
  let A := 10 * η + 7 * |log (1/4)|
  refine ⟨(A + 7 * (1+|m|)) / η, by unfold A; positivity, ?_⟩
  filter_upwards [competitive s ht hr hc h,hlim.eventually hnear,hw,
    highProbability_atTop P (eventually_gt_atTop 0)] with i hi hq hmean hn
  let q := toChart t r (Q i.1 i.2)
  let l := fun j ↦ endpointLog q.2.1 q.2.2 (spanUnits t r q) (distance t r (s.obs j i.2) q) 0
  have hf := supported ht0 hr0 s hi
  have he := (local_log s (fun _ ↦ q) continuousAt_const hf).self_of_nhds
  rw [truth_sum s ht hr, he, EReal.coe_le_coe_iff] at hi
  have hn' : 0 < (i.1 : ℝ) := Nat.cast_pos.mpr hn
  have hlow : -(1 + |m|) * (i.1:ℝ) ≤ ∑ j ∈ Finset.range i.1, l j := by
    apply le_trans _ hi
    change |(i.1:ℝ)⁻¹ • (∑ j ∈ Finset.range i.1, T ((leftGaps s t r).obs j i.2)) - m| < 1 at hmean
    rw [smul_eq_mul,← div_eq_inv_mul] at hmean
    apply (le_div_iff₀ hn').mp
    linarith [(abs_lt.mp hmean).1,neg_abs_le m]
  obtain ⟨ha,hb,hL⟩ := hq
  have hbnd (j : ℕ) (hj : j ∈ Finset.range i.1) :
      η * ‖fittedScore t r q (s.obs j i.2)‖ ≤ A - 7 * l j :=
    fitted_bound ⟨ha.1,by linarith [ha.2]⟩ ⟨hb.1,by linarith [hb.2]⟩
      (by linarith [ha.2]) (by linarith [hb.2]) hη hL.le (hf j (Finset.mem_range.mp hj))
  have hu := Finset.sum_le_sum hbnd
  rw [← Finset.mul_sum,Finset.sum_sub_distrib,← Finset.mul_sum,
    Finset.sum_const,Finset.card_range,nsmul_eq_mul] at hu
  apply (norm_sum_le _ _).trans
  rw [div_mul_eq_mul_div,le_div_iff₀ hη]
  linarith only [hlow,hu]

end Asymptotics.FKMLHeld
