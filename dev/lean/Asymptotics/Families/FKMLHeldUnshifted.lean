module

public import Asymptotics.Families.FKMLHeldWindow
import all Asymptotics.Families.FKMLJointAssembly
import all Asymptotics.Families.FKMLJointMixed
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The shape score at the true endpoints

The empirical Jacobian controls movement in the affinity window.

## Deviations
The score uses estimated shapes and true endpoints.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology Asymptotics.Face
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLJoint
open Asymptotics.FKMLJoint.Assembly
namespace Asymptotics.FKMLHeld

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {t r a : ℝ} {S : Set Chart} {Q : ℕ → Ω → Chart}
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

theorem unshifted (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hc : trueParam t r ∈ S) (h : Held s t r S Q) (ha : 1 / 2 < a) :
    Tendsto (fun i ↦ ‖∑ j ∈ Finset.range i.1,
      fittedScore t r ((0,0),(Q i.1 i.2).2) (s.obs j i.2)‖ / (i.1:ℝ)^a)
      (highProbability P) (𝓝 0) := by
  obtain ⟨K,hK,hwin⟩ := window s ht hr hc h
  have hH := hessian_control s ht hr (fun ha hb hp _ hv ↦ bounds.H_le ha hb hp hv) (mean_info ht hr)
  have hlim := chart_limit s ht hr hc h
  obtain ⟨δ,hδ,hcontrol⟩ := hH 1 one_pos
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have hf : (Frac ×ˢ Frac : Set Pair) ∈ 𝓝 (t,r) :=
    (isOpen_Ioo.prod isOpen_Ioo).mem_nhds ⟨ht,hr⟩
  obtain ⟨d,hd,hsub⟩ := Metric.mem_nhds_iff.mp hf
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 := by
    apply highProbability_of_ae
    filter_upwards with n
    apply ae_all_iff.mpr
    intro j
    exact ((s.law j).ae_iff (measurableSet_Ioo.mem : Measurable (fun x : ℝ ↦ x ∈ Ioo (0:ℝ) 1))).mpr
      (ae_restrict_mem measurableSet_Ioo)
  let A := op (info t r)
  rw [Metric.tendsto_nhds]
  intro ε hε
  apply highProbability_of_bounded (boundedInProbability_of_limit
    ((influence_clt s ht hr).continuous_comp A.continuous))
  intro R hR
  let C := R + (1 + ‖A‖) * (‖embed‖ * K)
  have hz := (Mixed.rate_zero ha 1 1).const_mul C
  rw [mul_zero] at hz
  filter_upwards [hwin,hcontrol,hp,highProbability_atTop P (eventually_gt_atTop 0),
    highProbability_atTop P (hz.eventually (gt_mem_nhds hε)),
    hlim.eventually (Metric.ball_mem_nhds _ (lt_min hd hδ))] with i hw hH' hp' hn he hq hR'
  let q := toChart t r (Q i.1 i.2)
  let v := q.2 - (t,r)
  have hc' (y : ℝ) (hy : y ∈ Icc (0:ℝ) 1) :
      (line t r v y).1 ∈ Frac ∧ (line t r v y).2 ∈ Frac ∧ ∀ u : Pair, ‖u‖ ≤ 1 →
        ‖variation s t r (line t r v y).1 (line t r v y).2 i.1 i.2 u‖ ≤ 1 := by
    have hh := (Mixed.path_dist t r q hy).trans_lt (Metric.mem_ball.mp hq)
    rw [Prod.dist_eq] at hh
    have he : dist (line t r v y) (t,r) < min d δ := (le_max_right _ _).trans_lt hh
    have hz := hsub (Metric.mem_ball.mpr (lt_min_iff.mp he).1)
    exact ⟨hz.1,hz.2,hH' _ _ (lt_min_iff.mp he).2⟩
  have hu := Assembly.path_bound s ht0 hr0 (Nat.cast_pos.mpr hn) one_pos hp' hc'
    (right_mem_Icc.mpr zero_le_one)
  simp only [term,line,one_smul,one_mul,v,add_sub_cancel] at hu
  let N := (i.1 : ℝ)
  have hn' : 0 < N := Nat.cast_pos.mpr hn
  have hv : ‖v‖ ≤ K * logWindow i.1 := (norm_snd_le (q - truth t r)).trans hw
  let W := √N • vec v
  let F := Mixed.factor 1 1 i.1
  have hf1 : 1 ≤ F := by
    unfold F Mixed.factor Mixed.logCap
    linarith [abs_nonneg (log N),abs_nonneg (log 1)]
  have hw' : ‖W‖ ≤ ‖embed‖ * K * F := by
    rw [show W = √N • embed v from rfl,norm_smul,Real.norm_of_nonneg (sqrt_nonneg _)]
    have hh := (embed.le_opNorm v).trans (mul_le_mul_of_nonneg_left hv (norm_nonneg _))
    apply (mul_le_mul_of_nonneg_left hh (sqrt_nonneg N)).trans
    rw [mul_comm (√N), ← mul_assoc, mul_assoc _ (logWindow i.1)]
    apply mul_le_mul_of_nonneg_left _ (by positivity)
    change √(log N / N) * √N ≤ F
    rw [sqrt_div (log_nonneg (by unfold N; exact_mod_cast Nat.succ_le_of_lt hn)),
      div_mul_cancel₀ _ (by positivity)]
    have hu' : |log N| ≤ F := by
      unfold F Mixed.factor Mixed.logCap N
      linarith [abs_nonneg (log (i.1:ℝ)),abs_nonneg (log 1)]
    exact sqrt_le_iff.mpr ⟨by linarith,by nlinarith [le_abs_self (log N)]⟩
  change ‖A (normalizedScore s (influence t r) i.1 i.2)‖ ≤ R at hR'
  unfold A at hR'
  rw [influence_eq,FKMLProfile.info_inverse ht hr] at hR'
  let U := ∑ j ∈ Finset.range i.1, fittedScore t r ((0,0),q.2) (s.obs j i.2)
  have hb : ‖(√N)⁻¹ • vec U‖ ≤ C * F := by
    refine (norm_le_norm_sub_add _ _).trans (add_le_add hu
      ((norm_sub_le _ _).trans (add_le_add hR' (A.le_opNorm W))) |>.trans ?_)
    change ‖W‖ + (R + ‖A‖ * ‖W‖) ≤ C * F
    unfold C
    nlinarith [mul_le_mul_of_nonneg_left hw' (norm_nonneg A)]
  rw [norm_smul,norm_inv,Real.norm_of_nonneg (sqrt_nonneg _),inv_mul_le_iff₀ (by positivity)] at hb
  rw [Real.dist_eq,sub_zero,abs_of_nonneg (by positivity)]
  refine lt_of_le_of_lt (div_le_div_of_nonneg_right ((embed_le U).trans hb) (by positivity)) ?_
  change √N * (C * F) / N ^ a < ε
  change C * (F / N ^ (a - 1 / 2)) < ε at he
  rw [rpow_sub hn',← sqrt_eq_rpow] at he
  convert he using 1
  field_simp

end Asymptotics.FKMLHeld
