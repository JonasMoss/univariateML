module

public import Asymptotics.Families.GenBetaRidgeMoments
public import Asymptotics.Families.GenBetaRidgeFourth

set_option linter.style.header false

/-! # Uniform fourth moments of the generalized beta scan

For powers up to the sample size, the fourth moment of a single observation
contributes at most a constant after normalization. The other terms in the
independent sum are controlled by the squared variance.

## Deviations

The bound is uniform in the choice of a single power. Controlling the
supremum of the scan requires separate bounds on its increments.
-/

public section
open Real Set MeasureTheory ProbabilityTheory TauCeti.Probability

namespace Asymptotics.GenBetaRidge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

omit [IsProbabilityMeasure P] in
theorem scan_memLp_four (s : IIDSample P (expMeasure 1)) (n : ℕ) {a : ℝ} (ha : 0 < a) :
    MemLp (fun ω ↦ scan (fun i : Fin n ↦ s.obs i ω) a) 4 P := by
  have hsum : MemLp (fun ω ↦ shapeSum (fun i : Fin n ↦ s.obs i ω) a) 4 P :=
    memLp_finsetSum _ fun i _ ↦ (s.law i).memLp_comp (kernel_memLp_four ha)
  simp only [scan, div_eq_mul_inv]
  exact hsum.mul_const _

theorem kernel_second_le {a : ℝ} (ha : 1 ≤ a) :
    (∫ y, (kernel (a*y) + center (1/a)) ^ 2 ∂expMeasure 1) ≤ 3 * info / a := by
  have hp := one_pos.trans_le ha
  have hi := info_pos
  have hle : 3 * info / (2 * a) ≤ 2 * info := by
    rw [div_le_iff₀ (by positivity)]
    nlinarith [mul_le_mul_of_nonneg_right ha hi.le]
  rw [le_div_iff₀ hp, mul_comm]
  linarith [le_trans (le_abs_self _) ((kernel_variance_bound hp).trans hle)]

theorem scan_fourth (s : IIDSample P (expMeasure 1)) :
    ∃ C : ℝ, 0 < C ∧ ∀ n : ℕ, ∀ a : ℝ, 1 ≤ a → a ≤ (n:ℝ) →
      (∫ ω, scan (fun i : Fin n ↦ s.obs i ω) a ^ 4 ∂P) ≤ C := by
  obtain ⟨K, hK, h4⟩ := kernel_fourth
  have hi := info_pos
  refine ⟨K / info^2 + 27, by positivity, ?_⟩
  intro n a ha han
  have hp := one_pos.trans_le ha
  have hn := hp.trans_le han
  let f (y : ℝ) := kernel (a*y) + center (1/a)
  have hf : Measurable f := by unfold f kernel; fun_prop
  have h := iid_fourth_le s hf (kernel_memLp_four hp) (kernel_centered hp) n
  have h2 : 0 ≤ (∫ y, f y ^ 2 ∂expMeasure 1) := integral_nonneg fun _ ↦ sq_nonneg _
  have hs : √(n * info / a)^4 = (n * info / a)^2 := by
    rw [show 4 = 2 * 2 from rfl, pow_mul, Real.sq_sqrt (by positivity)]
  simp only [scan, div_pow, integral_div]
  rw [hs, div_le_iff₀ (by positivity)]
  refine h.trans ?_
  calc
    _ ≤ n * (K/a) + 3 * (n:ℝ)^2 * (3 * info / a)^2 :=
      add_le_add (mul_le_mul_of_nonneg_left (h4 a ha) hn.le)
        (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ h2 (kernel_second_le ha) 2) (by positivity))
    _ = (a / n * (K/info^2) + 27) * (n * info / a)^2 := by field_simp; ring
    _ ≤ _ := by
      exact mul_le_mul_of_nonneg_right (add_le_add
        (mul_le_of_le_one_left (by positivity) ((div_le_one hn).mpr han)) le_rfl) (sq_nonneg _)

end Asymptotics.GenBetaRidge
end
