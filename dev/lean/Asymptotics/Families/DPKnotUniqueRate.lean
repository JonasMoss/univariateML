module

public import Asymptotics.Families.DPKnotJoint
import PaperLib.Probability.CentralLimitTheorem.PolyaSlutsky
import PaperLib.Probability.FunctionalLimit.ContinuousMapping

set_option linter.style.header false

/-!
# Double Pareto, recovering the surviving rate

Let N = n + 1. At the selected free knot the denominator R + √(LR)
in the surviving rate estimate equals the raw sample sum minus N times
the fitted threshold plus N times the inverse escaping rate. Thus the
same joint law of the reports and the bulk score also gives the rate.

## Deviations

Input observations are the signed log excesses standardized to rate one.
The rate ratio is set to one on the opposite face, where R vanishes.
-/

@[expose] public section
open Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.DPKnot

/-- A finite fallback of one when the denominator vanishes. -/
noncomputable def fitRatio (n : ℕ) (D : ℝ) :=
  if D = 0 then 1 else (n + 1 : ℝ) / D

/-- The surviving rate ratio at the winning knot of the free fit. -/
noncomputable def fittedRate (n : ℕ) (w : ℕ → ℝ) :=
  let e := spacings w
  let k := finitePick freeScore n e
  let L := left e (n + 1) k
  let R := mass e n - mass e k
  fitRatio n (R + sqrt (L * R))

/-- Reconstruct the same ratio from the negative bulk score z and the
reported threshold and width. -/
noncomputable def surviving (n : ℕ) (z : ℝ) (r : Report) :=
  fitRatio n ((n + 1 : ℝ) - sqrt (n + 1 : ℝ) * z - r.2.1 + r.2.2.1)

theorem fittedRate_eq (n : ℕ) (w : ℕ → ℝ) :
    fittedRate n w = surviving n (-LeftGammaJointRace.bulk (n + 1) w)
      (sampleReports n w).1 := by
  have hb : (n + 1 : ℝ) - sqrt (n + 1 : ℝ) * (-LeftGammaJointRace.bulk (n + 1) w) =
      w 0 + mass (spacings w) n := by
    unfold LeftGammaJointRace.bulk
    rw [spacing_sum, Nat.cast_add, Nat.cast_one, mul_neg, ← mul_assoc,
      mul_inv_cancel₀ (show sqrt (n + 1 : ℝ) ≠ 0 by positivity)]
    ring
  unfold surviving
  rw [hb]
  unfold fittedRate sampleReports trialReports report freeWidth
  dsimp only
  congr 1
  ring

abbrev JointReport := (Report × Report) × ℝ

/-- Continuous at t=0 for every possible rank and real report. -/
noncomputable def correct (p : JointReport × ℝ) : JointReport :=
  let t := p.2
  let r := p.1.1.1
  let a := p.1.2 + t * (r.2.1 - r.2.2.1)
  (p.1.1, a / (1 - t * a))

theorem correct_measurable : Measurable correct := by
  unfold correct
  dsimp
  fun_prop

theorem correct_continuousAt (p : JointReport) : ContinuousAt correct (p,0) := by
  let a (q : JointReport × ℝ) := q.1.2 + q.2 * (q.1.1.1.2.1 - q.1.1.1.2.2.1)
  have ha : Continuous a := by unfold a; fun_prop
  exact continuous_fst.fst.continuousAt.prodMk
    (ha.continuousAt.div (continuous_const.sub (continuous_snd.mul ha)).continuousAt
      (by simp))

@[simp] theorem correct_zero (p : JointReport) : correct (p,0) = p := by simp [correct]

private theorem ratio_identity {s : ℝ} (hs : 0 < s) (z a b : ℝ) :
    let D := s ^ 2 - s * z - a + b
    (z + s⁻¹ * (a - b)) / (1 - s⁻¹ * (z + s⁻¹ * (a - b))) =
      s * ((if D = 0 then 1 else s ^ 2 / D) - 1) := by
  intro D
  have h : 1 - s⁻¹ * (z + s⁻¹ * (a - b)) = D / s ^ 2 := by
    unfold D
    field_simp
    ring
  rw [h]
  by_cases hd : D = 0
  · rw [ite_eq_left hd,hd]; simp
  · rw [ite_eq_right hd]
    rw [div_div_eq_mul_div]
    field_simp
    unfold D
    ring

theorem correct_report (n : ℕ) (p : JointReport) :
    correct (p,(sqrt (n + 1 : ℝ))⁻¹) =
      (p.1, sqrt (n + 1 : ℝ) * (surviving n p.2 p.1.1 - 1)) := by
  have hr := ratio_identity (show 0 < sqrt (n + 1 : ℝ) by positivity)
    p.2 p.1.1.2.1 p.1.1.2.2.1
  rw [sq_sqrt (by positivity)] at hr
  exact Prod.ext rfl hr

theorem rate_parameter_limit :
    Tendsto (fun n : ℕ ↦ (sqrt (n + 1 : ℝ))⁻¹) atTop (𝓝 0) :=
  tendsto_inv_atTop_zero.comp (tendsto_sqrt_atTop.comp
    (tendsto_atTop_mono (fun _ ↦ le_add_of_nonneg_right zero_le_one)
      tendsto_natCast_atTop_atTop))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The actual rate ratio replaces the Gaussian score in the joint law.
Both masks use the same sample, and the limiting Gaussian is independent
of their shared knot report. -/
theorem iid_rate_law (s : IIDSample P (expMeasure 1)) :
    TendstoInDistribution
      (fun n ω ↦ (orderedReports s n ω,
        sqrt (n + 1 : ℝ) * (fittedRate n (samplePath s n ω) - 1)))
      atTop (fun p : (ℕ → ℝ) × ℝ ↦ ((limitReport p.1,limitReport p.1),p.2))
      (fun _ ↦ P) (stdExpSpace.prod (gaussianReal 0 1)) := by
  have hh := (joint_iid_law s).prodMk_of_tendsto_measure_dist_ge
    (W := fun (n : ℕ) (_ : Ω) ↦ (sqrt (n + 1 : ℝ))⁻¹) (c := (0 : ℝ))
    (fun _ ↦ aemeasurable_const) (by
      intro ε hε
      apply (tendsto_const_nhds (x := (0 : ℝ))).congr'
      filter_upwards [rate_parameter_limit.eventually (Metric.ball_mem_nhds 0 hε)] with n hn
      have hne : ¬ ε ≤ dist (sqrt (n + 1 : ℝ))⁻¹ 0 := not_le.mpr hn
      simp only [hne, Set.ofPred_false, measureReal_empty])
  apply (hh.comp_of_ae_continuousAt_eval correct_measurable
    (ae_of_all _ fun _ ↦ correct_continuousAt _)).congr
  · intro n
    apply ae_of_all
    intro ω
    simp only [Function.comp_apply,correct_report,fittedRate_eq,orderedReports]
  · exact ae_of_all _ fun _ ↦ correct_zero _

#print axioms iid_rate_law

omit [IsProbabilityMeasure P] in
/-- The free criterion minimizes Q over all observed knots. The held score
is exactly its profiled gain over the first knot. Both widths are the
sample size times the fitted inverse leaking rate. -/
theorem sample_profiles (s : IIDSample P (expMeasure 1)) (ω : Ω)
    {n : ℕ} (k : Fin (n + 1)) :
    let x := fun i : Fin (n + 1) ↦ s.obs i ω
    let t := TauCeti.orderStatistic k x
    let L := ∑ i, max (t - x i) 0
    let R := ∑ i, max (x i - t) 0
    let e := spacings (samplePath s n ω)
    let a := L / 2 + sqrt ((L / 2) ^ 2 + (n + 1 : ℝ) * L)
    let b := a / (n + 1 : ℝ)
    freeScore e n k = mass e n - (sqrt L + sqrt R) ^ 2 ∧
    freeWidth e n k = L + sqrt (L * R) ∧ heldWidth e n k = a ∧
    heldScore e n k = mass e n - R - (n + 1 : ℝ) * (log (1 + b) + b / (1 + b)) := by
  intro x t L R e a b
  obtain ⟨_, hl, hr⟩ := sample_identities s ω k
  change left e (n + 1) k = L at hl
  change mass e n - mass e k = R at hr
  have hL : 0 ≤ L := Finset.sum_nonneg fun _ _ ↦ le_max_right _ _
  have hR : 0 ≤ R := Finset.sum_nonneg fun _ _ ↦ le_max_right _ _
  have ha : heldWidth e n k = a := by unfold heldWidth; rw [hl]
  refine ⟨?_,?_,ha,?_⟩
  · rw [freeScore,hl,hr,sqrt_mul hL]
    nlinarith [sq_sqrt hL,sq_sqrt hR]
  · rw [freeWidth,hl,hr]
  · unfold heldScore b
    rw [ha,show mass e k = mass e n - R by linarith]

omit [IsProbabilityMeasure P] in
/-- In the original observations the reported surviving ratio is the
closed-form profile estimate (4), apart from its explicit fallback. -/
theorem sample_rate (s : IIDSample P (expMeasure 1)) (ω : Ω) (n : ℕ) :
    let x := fun i : Fin (n + 1) ↦ s.obs i ω
    let w := samplePath s n ω
    let e := spacings w
    let k : Fin (n + 1) := ⟨finitePick freeScore n e,
      Nat.lt_succ_iff.mpr (finite_pick_wins freeScore n e).1⟩
    let t := TauCeti.orderStatistic k x
    let L := ∑ i, max (t - x i) 0
    let R := ∑ i, max (x i - t) 0
    fittedRate n w = fitRatio n (R + sqrt (L * R)) := by
  intro x w e k t L R
  obtain ⟨_,hl,hr⟩ := sample_identities s ω k
  change left e (n + 1) k = L at hl
  change mass e n - mass e k = R at hr
  rw [← hl, ← hr]
  rfl

#print axioms sample_profiles
#print axioms sample_rate

end Asymptotics.DPKnot
