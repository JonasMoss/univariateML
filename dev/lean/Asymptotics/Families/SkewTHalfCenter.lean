module

public import Asymptotics.Families.SkewTHalfMoments
import all Asymptotics.Families.HalfTNormalInformation
import all Asymptotics.Threshold.JumpReduction

set_option linter.style.header false

/-! # Centering the skew-t nuisance score at the sample minimum

The minimum moves by order 1/n at every half-Student truth. A feasible
shift of the score has a constant envelope at every finite shape and a
quartic envelope at the normal face. Thus replacing the true location
by the sample minimum is negligible after root-n normalization, including
at the Cauchy face where the observations have no finite mean.

## Deviations

The coordinates have true location zero and true scale one. This result
concerns the score at the true nuisance parameters, before projection.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.SkewTHalfCenter
open Threshold HalfTMin SkewTHalfMoments
open HalfStudentFiniteTruth (Q H H_cont H_pos probability support)
open HalfTNormalInformation (scaleScore shapeScore)

local notation "E" => EuclideanSpace ℝ (Fin 2)
variable {t : ℝ}

noncomputable def centered (t : ℝ) (n : ℕ) (x : ℕ → ℝ) (m : ℝ) : E :=
  (sqrt n)⁻¹ • ∑ i ∈ Finset.range n, score 1 t (x i - m)

private theorem envelope (ht : t ∈ Icc (0 : ℝ) 1) :
    ∃ L : ℝ → ℝ, Measurable L ∧ Integrable L (Q 1 t) ∧ (∀ x, 0 ≤ L x) ∧
      ∀ x m, 0 ≤ m → m ≤ x → ‖score 1 t (x - m) - score 1 t x‖ ≤ |m - 0| * L x := by
  let _ := probability one_pos ht
  rcases ht.1.eq_or_lt with ht0 | ht0
  · subst t
    let _ : IsProbabilityMeasure (Q 1 0) := probability one_pos ht
    let a : E := WithLp.toLp 2 ![1, -1 / 2]
    let b : E := WithLp.toLp 2 ![0, 1 / 4]
    let k : E := WithLp.toLp 2 ![-1, -1 / 4]
    have he (m x : ℝ) : normalScore a b k m x = score 1 0 (x - m) := by
      ext i
      fin_cases i <;>
        simp [normalScore, a, b, k, score, standardScore, scaleScore, shapeScore] <;> ring
    have hI : Integrable (fun x : ℝ ↦ ((x - 0)^2)^2) (Q 1 0) := by
      rw [Q_normal one_pos]
      let _ : IsProbabilityMeasure (jumpLaw 0 (hnormDensity 0 1)) := by
        rw [← Q_normal one_pos]
        exact probability one_pos ht
      exact (hnorm_squared_moments (μ := 0) one_pos).1.integrable_sq
    refine ⟨fun x ↦ (1 + ((x - 0)^2)^2) * (2 * ‖a‖ + 4 * ‖b‖), by fun_prop,
      ((integrable_const (μ := Q 1 0) (1 : ℝ)).fun_add hI).mul_const (2 * ‖a‖ + 4 * ‖b‖),
      fun x ↦ by positivity, ?_⟩
    intro x m hm hx
    simpa only [he, sub_zero] using normal_bound a b k 0 x m hm hx
  · have hν : 1 ≤ t⁻¹ := (one_le_inv₀ ht0).mpr ht.2
    refine ⟨fun _ ↦ (‖weightVector t⁻¹‖ + ‖logVector t⁻¹‖) / 1,
      measurable_const, integrable_const _, fun _ ↦ by positivity, ?_⟩
    intro x m _ _
    simpa only [score, ite_eq_right ht0.ne', nuisanceScore, finiteScore, sub_zero] using
      finite_lipschitz hν one_pos (weightVector t⁻¹) (logVector t⁻¹) (constantVector t⁻¹)
        0 x m

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem close (ht : t ∈ Icc (0 : ℝ) 1) (s : IIDSample P (Q 1 t)) :
    TendstoInMeasure P (fun n ω ↦
      centered t n (fun i ↦ s.obs i ω) (sampleMin s n ω) - normalizedScore s (score 1 t) n ω)
      atTop (fun _ ↦ 0) := by
  let _ := probability one_pos ht
  let _ : IsProbabilityMeasure (jumpLaw 0 (H 1 t)) := probability one_pos ht
  let _ := isProbabilityMeasure_expMeasure (H_pos one_pos t 0)
  have hs := jump_density_slope (θ := 0) (H_cont (b := 1) ht) (fun x ↦ (H_pos one_pos t x).le)
  have hmin := boundedInProbability_of_limit (lower_endpoint_limit s (H_pos one_pos t 0) hs)
  obtain ⟨L, hL, hi, h₀, hlip⟩ := envelope ht
  let g (m x : ℝ) := if 0 ≤ m ∧ m ≤ x then score 1 t (x - m) else score 1 t x
  have hg (x : ℝ) : g 0 x = score 1 t x := by simp [g]
  have hG (x m : ℝ) : ‖g m x - g 0 x‖ ≤ |m - 0| * L x := by
    rw [hg]
    unfold g
    split
    · exact hlip x m ‹_ ∧ _›.1 ‹_ ∧ _›.2
    · rw [sub_self, norm_zero]
      exact mul_nonneg (abs_nonneg _) (h₀ _)
  have h := jump_score_perturbation s g 0 (sampleMin s) L hL hi h₀ hG hmin
  refine h.congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  have hx : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (p := fun x ↦ 0 < x) (by fun_prop)).mpr (support 1 t)
  filter_upwards [hx] with ω hω
  unfold centered normalizedScore
  rw [← smul_sub, ← Finset.sum_sub_distrib]
  apply congrArg
  apply Finset.sum_congr rfl
  intro i hi'
  have hn := Nat.zero_lt_of_lt (Finset.mem_range.mp hi')
  have hμ := (lt_sampleMin_iff s hn ω 0).mpr (fun j _ ↦ hω j)
  have hm : sampleMin s n ω ≤ s.obs i ω := by
    by_contra! h'
    exact lt_irrefl _ ((lt_sampleMin_iff s hn ω _).mp h' i (Finset.mem_range.mp hi'))
  rw [hg]
  unfold g
  rw [ite_eq_left ⟨hμ.le, hm⟩]

end Asymptotics.SkewTHalfCenter
end
