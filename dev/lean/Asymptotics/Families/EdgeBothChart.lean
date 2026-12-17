module

public import Asymptotics.Families.EdgeBothFit
public import Asymptotics.Families.EdgeBothImplicit
public import Asymptotics.Families.EdgeBothRatio
import Mathlib.Analysis.Calculus.ContDiff.WithLp

set_option linter.style.header false

/-! # Local log width and shape graph with both moments held

The derivative of the standardized half-law mean is positive for
the two families. After solving the SD constraint, the join equation
therefore has a unique local solution for shape. Substitution recovers
log broad width on the same neighborhood.

## Deviations

The moment graph does not impose the lower fitting bound on shape.
At GED shape one the bound can remove some points of this graph.
Student requires finite variance at truth and in every trial.
-/

public section

open MeasureTheory Real Filter Topology
namespace Asymptotics.ThinEdge

variable {μ : ℝ → Measure ℝ} {v m : ℝ}

theorem power_bothJoin_neg (hv : 0 < v) :
    deriv (fun u ↦ bothJoin powerHalf v (0, u)) v < 0 :=
  bothJoin_neg (power_variance_pos hv)
    ((power_halfSecond_smooth hv).sub ((power_halfMean_smooth hv).pow 2)).continuousAt
    (power_both_ratio_deriv hv)

theorem student_bothJoin_neg (hv : 2 < v) :
    deriv (fun u ↦ bothJoin studentHalf v (0, u)) v < 0 :=
  bothJoin_neg (student_variance_pos hv)
    ((student_halfSecond_smooth hv).sub
      ((student_halfMean_smooth (one_lt_two.trans hv)).pow 2)).continuousAt
    (student_both_ratio_deriv hv)

theorem both_chart (hs : LineChart v (lineSD μ m v) (sdGraph μ v))
    (hh : ContDiffAt ℝ 2 (halfMean μ) v)
    (hd : deriv (fun u ↦ bothJoin μ v (0, u)) v < 0) :
    ∃ G, BothChart v (bothSet μ m v) G := by
  obtain ⟨U, hu, hc, he⟩ := join_implicit (bothJoin_zero hs) (bothJoin_smooth hs hh) hd.ne
  let G := fun p : ℝ × ℝ ↦ lineParam (sdGraph μ v) (p, U p)
  refine ⟨G, ?_, ?_, ?_⟩
  · simp [G, lineParam, hu, hs.1, jointPoint]
  · have hF : ContDiffAt ℝ 2 (sdGraph μ v) ((0, 0), U (0, 0)) := by
      rw [hu]
      exact hs.2.1
    have hG : ContDiffAt ℝ 2 G (0, 0) := by
      apply contDiffAt_piLp' 2
      intro i
      fin_cases i
      · exact hF.comp (0, 0) (contDiffAt_id.prodMk hc)
      exact hc
    exact hG.of_le (by norm_num)
  have ht : Tendsto (fun p : (ℝ × ℝ) × JointParam ↦ (p.1, p.2 1))
      (𝓝 ((0, 0), (jointPoint v).truth)) (𝓝 ((0, 0), v)) :=
    (show Continuous (fun p : (ℝ × ℝ) × JointParam ↦ (p.1, p.2 1)) by fun_prop).continuousAt
  filter_upwards [hs.2.2, ht.eventually he] with p hsd hj
  intro ha
  change p.1.1 = bothJoin μ v (p.1.2, p.2 1) ↔ p.2 1 = U p.1 at hj
  rw [bothSet, hsd ha]
  constructor
  · rintro ⟨hm, hz⟩
    have h₁ : p.2 1 = U p.1 := by
      apply hj.mp
      unfold lineMean at hm
      rw [hz] at hm
      exact eq_sub_of_add_eq hm
    ext i
    fin_cases i
    · change p.2 0 = sdGraph μ v (p.1, U p.1)
      rwa [← h₁]
    exact h₁
  · intro hz
    have h₁ : p.2 1 = U p.1 := congrArg (fun z : JointParam ↦ z 1) hz
    have h₀ : p.2 0 = sdGraph μ v (p.1, p.2 1) := by
      rw [h₁]
      exact congrArg (fun z : JointParam ↦ z 0) hz
    refine ⟨?_, h₀⟩
    unfold lineMean
    rw [h₀]
    exact (eq_sub_iff_add_eq.mp (hj.mpr h₁))

theorem power_both_chart (hv : 0 < v) :
    ∃ G, BothChart v (bothSet powerHalf 0 v) G :=
  both_chart (power_sd_line_chart hv) (power_halfMean_smooth hv) (power_bothJoin_neg hv)

theorem student_both_chart (hv : 2 < v) :
    ∃ G, BothChart v (bothSet studentHalf 2 v) G :=
  both_chart (student_sd_line_chart hv) (student_halfMean_smooth (one_lt_two.trans hv))
    (student_bothJoin_neg hv)

end Asymptotics.ThinEdge
