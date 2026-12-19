module

public import Asymptotics.Families.HuberTailMatch
public import Asymptotics.Families.HuberTailHalfLine
public import Asymptotics.Families.HuberHalfStability

set_option linter.style.header false

/-! # Global Huber tail width and gain at normal truth

On each fixed window the score is independent of the limiting profile.
The lower shift bound confines every global maximizing choice to a large
window with arbitrarily high probability. Coherence and stability
therefore transfer its width, fitted gain and score together.

## Deviations

Standardized normal truth. Width zero represents the normal face and
the reported gain uses the fitted normal benchmark.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.HuberTail
noncomputable section

open scoped ENNReal
open HuberFaceScore Face
open HuberRegular (shape cut chartDomain)
open GB2Cubic (Window Paths lo width width_bounds width_lo width_surj cap cap_pos
  Field sectionPath outcome)
local notation "N" => gaussianReal 0 1
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "Y" => EuclideanSpace ℝ (Fin 2)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {b : ℕ → ℝ} {T : ℝ} {n : ℕ} {s : IIDSample P N} {ω : Ω}
variable {q : ℕ → Ω → V} {v : ℕ → Ω → ℝ} {H : ProbabilityMeasure Field}

def Benchmark (s : IIDSample P N) (v : ℕ → Ω → ℝ) :=
  (∀ n, AEMeasurable (v n) P) ∧ ∀ᶠ i in highProbability P, FaceValue s i.1 i.2 (v i.1 i.2)

theorem exists_benchmark (s : IIDSample P N) : ∃ v, Benchmark s v := exists_face_value s

def marked (b : ℕ → ℝ) (s : IIDSample P N) (q : ℕ → Ω → V) (v : ℕ → Ω → ℝ) (n : ℕ) (ω : Ω) :=
  ((scaled b n (q n ω),score s n ω (q n ω) - v n ω),normalizedScore s normalScore n ω)

theorem marked_meas (hq : Choice s q) (hv : Benchmark s v) (n : ℕ) :
    AEMeasurable (marked b s q v n) P := by
  have hu : Measurable (scaled b n) := by
    unfold scaled cut
    apply Measurable.ite (measurableSet_eq_fun (by fun_prop) measurable_const)
    · exact measurable_const
    fun_prop
  exact ((hu.comp_aemeasurable (hq.1 n)).prodMk
    ((score_meas s hq.1 n).sub (hv.1 n))).prodMk
      ((normalMoments.clt s).forall_aemeasurable n)

theorem caught (base : Base b) (hq : Choice s q) {η : ℝ≥0∞} (hη : 0 < η) :
    ∀ᶠ j in atTop, ∀ᶠ n in atTop,
      P {ω | ¬ Within b n (shift (cap j)) (q n ω)} < η := by
  have he := ENNReal.half_pos hη.ne'
  obtain ⟨A,hm⟩ := global_rates base s 0 he
  filter_upwards [RateupGlobalWindows.radius_tendsto.eventually (eventually_ge_atTop (exp (-A/3)))]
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
  have hs : shift (cap j) ≤ A := by
    have h := (le_log_iff_exp_le (cap_pos j)).mpr hj
    unfold shift
    linarith
  rcases (show Within b n A (q n ω) from not_not.mp h₁ _ hc) with h|⟨h,h',h''⟩
  · exact hω (Or.inl h)
  exact hω (Or.inr ⟨h,h',hs.trans h''⟩)

variable {base : Base b}

theorem section_profile (hw : Sections base s (H : Measure Field)) (j : ℕ) :
    TendstoInDistribution
      (fun n ω ↦ (prof base (cap_pos j) s n ω, normalizedScore s normalScore n ω)) atTop
      (Prod.map (sectionPath j) id) (fun _ ↦ P)
      ((H : Measure Field).prod (multivariateGaussian 0 normalInfo)) := by
  obtain ⟨Q,_,h⟩ := joint_limit base (cap_pos j) s
  have hl := HuberHalfLine.section_joint j (hw j) h
  have he := HuberWindow.curve_error (fun n ↦ joint_cont base (cap_pos j) n _)
    (unrestricted_refits base (cap_pos j) s)
    (fun n ω ↦ likelihood_zero base (cap_pos j) s n ω (width_lo _))
  refine limit_of_sub_tendstoInMeasure hl (fun n ↦
    (HuberWindow.curve_meas s (L := jointLog base (cap_pos j))
      (fun n ↦ joint_cont base (cap_pos j) n _) n).prodMk
      (measurable_snd.comp_aemeasurable (hl.forall_aemeasurable n))) ?_
  apply tendstoInMeasure_iff_dist.mpr
  intro ε hε
  simpa only [prof,dist_zero_right,Prod.norm_def,Prod.fst_sub,Prod.snd_sub,
    sub_self,norm_zero,max_eq_left (norm_nonneg _)] using
    tendstoInMeasure_iff_dist.mp he ε hε

theorem global_marked (hh : Limit (H : Measure Field)) (hw : Sections base s H)
    (hq : Choice s q) (hv : Benchmark s v) :
    TendstoInDistribution (marked b s q v) atTop (Prod.map GB2Cubic.report id)
      (fun _ ↦ P) ((H : Measure Field).prod (multivariateGaussian 0 normalInfo)) := by
  refine winner_of_windows (marked_meas hq hv)
    (GB2Cubic.report_meas.prodMap measurable_id).aemeasurable ?_
  intro η hη F hF
  have hη' := ENNReal.half_pos hη.ne'
  obtain ⟨j,hstab,hj⟩ := ((HuberHalfLine.window_stability H
    (multivariateGaussian 0 normalInfo) hh.1 hh.2.2 hη).and (caught base hq hη')).exists
  have h := section_profile hw j
  have hd := h.continuous_comp (g := fun z : Paths × Y ↦ (z,z.1)) (by fun_prop)
  let R (z : (Paths × Y) × Window) := (outcome (cap j) z.1.1 z.2,z.1.2)
  have hc : Continuous R := ((GB2Cubic.outcome_continuous _).comp
    (continuous_fst.fst.prodMk continuous_snd)).prodMk continuous_fst.snd
  refine compact_winner_bound (a := marked b s q v) (b := Prod.map GB2Cubic.report id)
    hc hd ?_ hstab F hF
  have he := HuberWindow.exact_curve (fun n ↦ joint_cont base (cap_pos j) n _)
    (unrestricted_refits base (cap_pos j) s)
  have hg := hq.2.and (hv.2.and he)
  filter_upwards [hj,(highProbability_iff.mp hg).eventually (gt_mem_nhds hη'),
    ready base (cap_pos j) s] with n hn hn' hs
  have hb := ENNReal.add_lt_add hn hn'
  rw [ENNReal.add_halves] at hb
  refine ((measure_mono ?_).trans (measure_union_le _ _)).trans hb.le
  intro ω hω
  by_contra hbad
  obtain ⟨hi,hg'⟩ := not_or.mp hbad
  obtain ⟨hw',hv',he'⟩ := not_not.mp hg'
  obtain ⟨t,ht,ht'⟩ := match_gain hw' (not_not.mp hi) hs hv' he'
  exact hω ⟨t,ht,Prod.ext ht' rfl⟩

end
end Asymptotics.HuberTail
end
