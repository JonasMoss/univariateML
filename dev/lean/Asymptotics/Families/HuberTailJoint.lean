module

public import Asymptotics.Families.HuberTailFit
public import Asymptotics.Families.HuberFaceScore
public import Asymptotics.Families.HuberRarePath

set_option linter.style.header false

/-! # Independent limits of normal Huber gains and ordinary scores

Each fixed observation leaves the moving tails eventually. The
log normalizer also disappears on the single observation score
scale, even though its sum over a row need not vanish.

## Deviations

The observations are standardized at truth. The cutoff search is
restricted to a fixed compact window in the transformed coordinate.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.HuberTail
noncomputable section

open HuberFaceScore
open GB2Cubic (Window Paths lo hi width width_bounds width_lo width_hi width_continuous)
variable {T : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

open LeftHuberNormalMoments LeftHuberNormalNoise LeftHuberNormalExperiment
local notation "N" => gaussianReal 0 1
variable {b : ℕ → ℝ} {K : ℝ}

private theorem offset_limit (hb : Base b) (hT : 0 < T) (hk : Active b T K) (s : Window) :
    Tendsto (fun n : ℕ ↦ sqrt (n:ℝ) * log (mass b T K n s)) atTop (𝓝 0) := by
  rcases (width_bounds hT s).1.eq_or_lt with hz|hs
  · simp [mass,row_zero hz.symm]
  let c := fun n ↦ level b n (shift (width T s))
  have hp (n) : 0 < c n := level_pos _ _ _
  have hc : Tendsto c atTop atTop := level_limit hb _
  have h := level_scale hb (shift (width T s))
  have hm := (scaled_mean_square c hc h).sqrt
  rw [sqrt_zero] at hm
  have hd := (drift_limit c hp hc h).div_atTop
    (tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ)))
  have H := hm.sub hd
  rw [sub_zero] at H
  apply H.congr'
  filter_upwards [hk,eventually_gt_atTop 0] with n hg hn
  let m := ∫ z,bump (c n) z ∂N
  have hm0 : 0 ≤ m := integral_nonneg fun _ ↦ by unfold bump; positivity
  rw [mass,row_eq hT hg hs]
  change sqrt ((n:ℝ) * m^2) - (n:ℝ) * (m - log (Z (c n))) / sqrt (n:ℝ) =
    sqrt (n:ℝ) * log (Z (c n))
  rw [sqrt_mul (Nat.cast_nonneg _),sqrt_sq hm0]
  have hpos : 0 < sqrt (n:ℝ) := by positivity
  field_simp
  rw [sq_sqrt (Nat.cast_nonneg _)]
  ring

theorem rare (hb : Base b) (hT : 0 < T) (hk : Active b T K) (s : Window) :
    RareScore.Rare N (fun n z ↦ row b T K n s z - log (mass b T K n s)) := by
  have hr : RareScore.Rare N (fun n ↦ row b T K n s) := by
    refine RareScore.of_second (fun n ↦ row_meas b T K n s)
      (fun n ↦ row_two hT b K n s) ?_ (second_limit hb hT hk s)
    filter_upwards with z
    rcases (width_bounds hT s).1.eq_or_lt with hz|hs
    · simp [row_zero hz.symm]
    apply tendsto_const_nhds.congr'
    filter_upwards [hk,(level_limit hb (shift (width T s))).eventually
      (eventually_ge_atTop |z|)] with n hg hn
    rw [row_eq hT hg hs]
    simp [bump,max_eq_right (sub_nonpos.mpr hn)]
  have ho := offset_limit hb hT hk s
  have hc : RareScore.Rare N (fun n (_ : ℝ) ↦ log (mass b T K n s)) := by
    refine RareScore.of_second (fun _ ↦ measurable_const) (fun _ ↦ memLp_const _)
      (ae_of_all _ fun _ ↦ ho) (J := 0) ?_
    simpa only [mul_pow,sq_sqrt (Nat.cast_nonneg _),integral_const,probReal_univ,one_smul,
      zero_pow (by decide : 2 ≠ 0)] using ho.pow 2
  let F (i : Fin 2) := ![(fun n ↦ row b T K n s),(fun n (_ : ℝ) ↦ log (mass b T K n s))] i
  have hF : ∀ i, RareScore.Rare N (F i) := by
    intro i
    fin_cases i
    · exact hr
    · exact hc
  simpa [F,Fin.sum_univ_two,sub_eq_add_neg] using RareScore.Rare.linear hF ![1,-1]

theorem joint_limit (hb : Base b) (hT : 0 < T) (s : IIDSample P N) :
    ∃ Q : ProbabilityMeasure Paths, CubicGaussian.Marginals (covariance T) Q ∧
      TendstoInDistribution (fun n ω ↦
        (likelihood hb hT s n ω,normalizedScore s normalScore n ω)) atTop
        (Prod.map (fun f : Paths ↦ f + CubicGaussian.penalty T 12) id)
        (fun _ ↦ P) ((Q : Measure Paths).prod (multivariateGaussian 0 normalInfo)) := by
  obtain ⟨Q,hm,h⟩ := likelihood_limit hb hT s
  exact ⟨Q,hm,RareScore.vector_path s (rare hb hT (good_eventually hb T).choose_spec.2)
    (fun _ _ _ ↦ rfl) normalMoments (continuous_id.add continuous_const).measurable h⟩

end
end Asymptotics.HuberTail
end
