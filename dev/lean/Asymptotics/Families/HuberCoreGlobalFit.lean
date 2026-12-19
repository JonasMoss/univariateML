module

public import Asymptotics.Families.HuberCoreMatch
public import Asymptotics.Families.HuberHalfStability

set_option linter.style.header false

/-! # Joint global Huber width and gain at Laplace truth

The score accompanies every compact profile on the same probability
space as the half-line limit. On the event of localization the global
report occurs among the window winners. The corresponding population
reports eventually stabilize, so the window error can be made
arbitrarily small.

## Deviations

Standardized Laplace truth. The gain is relative to the unrestricted
fitted Laplace face. The score is in location and effective scale
coordinates.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.HuberCore
noncomputable section

open scoped ENNReal
open LeftHuberLaplaceMoments HuberLaplaceWindow LeftHuberLaplaceExperiment HuberFaceScore
attribute [local instance] LeftHuberLaplaceMoments.probability
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

open GB2Cubic (Field Window Paths cap cap_pos sectionPath section_continuous Solved
  width width_bounds width_surj step_cube step_pos step_nonneg step_limit outcome)

open HuberRegular (cut shape chartDomain chartLog)
open Face
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "Y" => EuclideanSpace ℝ (Fin 2)
variable {s : IIDSample P law} {T M : ℝ} {n : ℕ} {ω : Ω}

variable {q : ℕ → Ω → V} {v : ℕ → Ω → ℝ} {H : ProbabilityMeasure Field}

def Benchmark (s : IIDSample P law) (v : ℕ → Ω → ℝ) :=
  (∀ n, AEMeasurable (v n) P) ∧ ∀ᶠ i in highProbability P, FaceValue s i.1 i.2 (v i.1 i.2)

theorem exists_benchmark (s : IIDSample P law) : ∃ v, Benchmark s v := exists_face_value s

def marked (s : IIDSample P law) (q : ℕ → Ω → V) (v : ℕ → Ω → ℝ) (n : ℕ) (ω : Ω) :=
  ((scaled n (q n ω),score s n ω (q n ω) - v n ω),normalizedScore s laplaceScore n ω)

theorem marked_meas (hq : Choice s q) (hv : Benchmark s v) (n : ℕ) :
    AEMeasurable (marked s q v n) P := by
  have hu : Measurable (scaled n) := by unfold scaled cut; fun_prop
  exact ((hu.comp_aemeasurable (hq.1 n)).prodMk
    ((score_meas s hq.1 n).sub (hv.1 n))).prodMk
      ((laplaceMoments.clt s).forall_aemeasurable n)

theorem caught (hq : Choice s q) {η : ℝ≥0∞} (hη : 0 < η) :
    ∀ᶠ j in atTop, ∀ᶠ n in atTop,
      P {ω | ¬ Within n (cap j) (q n ω)} < η := by
  have he := ENNReal.half_pos hη.ne'
  obtain ⟨M,_,hm⟩ := global_rates s 0 he
  filter_upwards [RateupGlobalWindows.radius_tendsto.eventually (eventually_ge_atTop M)]
    with j hj
  filter_upwards [hm,(highProbability_iff.mp hq.2).eventually (gt_mem_nhds he)] with n hn hw
  have hb := ENNReal.add_lt_add hn hw
  rw [ENNReal.add_halves] at hb
  refine lt_of_le_of_lt ((measure_mono ?_).trans (measure_union_le _ _)) hb
  intro ω hω
  by_contra h
  obtain ⟨h₁,h₂⟩ := not_or.mp h
  have hg : Wins s n ω (q n ω) := not_not.mp h₂
  have hc : Competes s 0 n ω (q n ω) := ⟨hg.1,by rw [add_zero]; exact hg.2 _ truth_mem⟩
  obtain ⟨ha,hb,hc,hd,he⟩ := not_not.mp h₁ _ hc
  have ht : M / sqrt n ≤ cap j / sqrt n := div_le_div_of_nonneg_right hj (by positivity)
  exact hω ⟨ha,hb,hc.trans ht,hd.trans ht,
    he.trans (mul_le_mul_of_nonneg_left hj (step_nonneg _))⟩

theorem bounded_window (j : ℕ) :
    ∀ᶠ n in atTop, GB2Cubic.step n * cap j ≤ 1 := by
  have ht : Tendsto (fun n ↦ GB2Cubic.step n * cap j) atTop (𝓝 0) := by
    simpa using (tendsto_nhdsWithin_iff.mp step_limit).1.mul_const (cap j)
  exact ht.eventually (ge_mem_nhds one_pos)

theorem section_profile (hw : Sections s (H : Measure Field)) (j : ℕ) :
    TendstoInDistribution
      (fun n ω ↦ (prof s (cap_pos j) n ω, normalizedScore s laplaceScore n ω)) atTop
      (Prod.map (sectionPath j) id) (fun _ ↦ P)
      ((H : Measure Field).prod (multivariateGaussian 0 laplaceInfo)) := by
  obtain ⟨Q,_,h⟩ := joint_limit (cap_pos j) s
  have hl := HuberHalfLine.section_joint j (hw j) h
  have he := HuberWindow.curve_error (fun n ↦ joint_cont (cap_pos j) n _)
    (unrestricted_refits (cap_pos j) s) (by intros; simp [likelihood,D])
  refine limit_of_sub_tendstoInMeasure hl (fun n ↦
    (HuberWindow.curve_meas s (L := jointLog (cap j))
      (fun n ↦ joint_cont (cap_pos j) n _) n).prodMk
      (measurable_snd.comp_aemeasurable (hl.forall_aemeasurable n))) ?_
  apply tendstoInMeasure_iff_dist.mpr
  intro ε hε
  simpa only [prof,dist_zero_right,Prod.norm_def,Prod.fst_sub,Prod.snd_sub,
    sub_self,norm_zero,max_eq_left (norm_nonneg _)] using
    tendstoInMeasure_iff_dist.mp he ε hε

theorem global_marked (hh : Limit (H : Measure Field)) (hw : Sections s H)
    (hq : Choice s q) (hv : Benchmark s v) :
    TendstoInDistribution (marked s q v) atTop (Prod.map GB2Cubic.report id)
      (fun _ ↦ P) ((H : Measure Field).prod (multivariateGaussian 0 laplaceInfo)) := by
  refine winner_of_windows (marked_meas hq hv)
    (GB2Cubic.report_meas.prodMap measurable_id).aemeasurable ?_
  intro η hη F hF
  have hη' := ENNReal.half_pos hη.ne'
  obtain ⟨j,hstab,hj⟩ := ((HuberHalfLine.window_stability H
    (multivariateGaussian 0 laplaceInfo) hh.1 hh.2.2 hη).and (caught hq hη')).exists
  have h := section_profile hw j
  have hd := h.continuous_comp (g := fun z : Paths × Y ↦ (z,z.1)) (by fun_prop)
  let R (z : (Paths × Y) × Window) := (outcome (cap j) z.1.1 z.2,z.1.2)
  have hc : Continuous R := ((GB2Cubic.outcome_continuous _).comp
    (continuous_fst.fst.prodMk continuous_snd)).prodMk continuous_fst.snd
  refine compact_winner_bound (a := marked s q v) (b := Prod.map GB2Cubic.report id)
    hc hd ?_ hstab F hF
  have he := HuberWindow.exact_curve (fun n ↦ joint_cont (cap_pos j) n _)
    (unrestricted_refits (cap_pos j) s)
  have hg := hq.2.and (hv.2.and he)
  filter_upwards [hj,(highProbability_iff.mp hg).eventually (gt_mem_nhds hη'),
    bounded_window j,eventually_gt_atTop 0] with n hn hn' hs hp
  have hb := ENNReal.add_lt_add hn hn'
  rw [ENNReal.add_halves] at hb
  refine ((measure_mono ?_).trans (measure_union_le _ _)).trans hb.le
  intro ω hω
  by_contra hbad
  obtain ⟨hi,hg'⟩ := not_or.mp hbad
  obtain ⟨hw',hv',he'⟩ := not_not.mp hg'
  obtain ⟨t,ht,ht'⟩ := match_gain hw' (not_not.mp hi) hp (cap_pos j) le_rfl hs hv' he'
  exact hω ⟨t,ht,Prod.ext ht' rfl⟩

end
end Asymptotics.HuberCore
end
