module

public import Asymptotics.Families.PowbendStableDecay
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The stable rank law has no point masses

Average the characteristic function against a rescaled Gaussian.
The average vanishes by dominated convergence, but after exchanging
integrals it bounds the mass at any chosen point from above.

## Deviations

This argument establishes null singletons, sufficient for continuity
of the comparison probabilities. It does not compute the density.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Stable

noncomputable section

open Boundary Heavy

variable {n : ℕ}

variable {s : ℝ} {Q : Measure ℝ} [IsProbabilityMeasure Q]

private abbrev G := gaussianReal 0 1

private def wave (n : ℕ) (a x y : ℝ) := phase (n * x) (y - a)

private theorem wave_int (n : ℕ) (a : ℝ) :
    Integrable (Function.uncurry (wave n a)) (G.prod Q) := by
  apply (integrable_const (1 : ℝ)).mono'
  · apply Measurable.aestronglyMeasurable
    unfold Function.uncurry wave phase
    fun_prop
  exact ae_of_all _ fun p ↦ (phase_norm _ _).le

private theorem average_eq (Q : Measure ℝ) (n : ℕ) (a x : ℝ) :
    (∫ y, wave n a x y ∂Q) = phase (n * x) (-a) * charFun Q (n * x) := by
  simp_rw [wave,phase_sub]
  rw [integral_const_mul,charFun_apply_real]
  simp [phase]

private theorem average_vanishes (hs : 1 < s) (hu : s < 3)
    (hQ : charFun Q = characteristic s) (a : ℝ) :
    Tendsto (fun n ↦ ∫ x, ∫ y, wave n a x y ∂Q ∂G) atTop (𝓝 0) := by
  have h : (0 : ℂ) = ∫ _ : ℝ, (0 : ℂ) ∂G := by simp
  rw [h]
  refine tendsto_integral_of_dominated_convergence (fun _ ↦ 1)
    (fun n ↦ (wave_int (Q := Q) n a).integral_prod_left.aestronglyMeasurable)
    (integrable_const _) ?_ ?_
  · intro n
    refine ae_of_all _ fun x ↦ ?_
    rw [average_eq,norm_mul,phase_norm,one_mul]
    exact norm_charFun_le_one _
  let _ := nullSingletonClass_gaussianReal (μ := 0) (one_ne_zero)
  filter_upwards [show ∀ᵐ x : ℝ ∂G, x ≠ 0 by simp [ae_iff,G]] with x hx
  rw [tendsto_zero_iff_norm_tendsto_zero]
  apply (char_decay hs hu hx).congr
  intro n
  rw [average_eq,norm_mul,phase_norm,one_mul,hQ]

private theorem wave_gaussian (n : ℕ) (a y : ℝ) :
    (∫ x, wave n a x y ∂G) = ↑(exp (-(((n : ℝ) * (y - a)) ^ 2) / 2)) := by
  have he : (∫ x, wave n a x y ∂G) = charFun G ((n : ℝ) * (y - a)) := by
    rw [charFun_apply_real]
    congr 1
    funext x
    unfold wave phase
    congr 1
    push_cast
    ring
  rw [he,charFun_gaussianReal,Complex.ofReal_exp]
  push_cast
  congr 1
  ring

private theorem singleton_bound (n : ℕ) (a : ℝ) :
    Q.real {a} ≤ (∫ x, ∫ y, wave n a x y ∂Q ∂G).re := by
  let f := fun y : ℝ ↦ exp (-(((n : ℝ) * (y - a)) ^ 2) / 2)
  have hf : Integrable f Q := by
    refine (integrable_const (1 : ℝ)).mono' (by unfold f; fun_prop) (ae_of_all _ fun y ↦ ?_)
    rw [Real.norm_of_nonneg (exp_pos _).le]
    exact exp_le_one_iff.mpr (div_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr (sq_nonneg _))
      zero_le_two)
  have h := setIntegral_le_integral (s := {a}) hf
    (ae_of_all _ fun y ↦ (exp_pos _).le)
  have he : (∫ y in ({a} : Set ℝ), f y ∂Q) = Q.real {a} := by
    have h' : (∫ y in ({a} : Set ℝ), f y ∂Q) = ∫ _ in ({a} : Set ℝ), (1 : ℝ) ∂Q := by
      apply setIntegral_congr_fun (measurableSet_singleton _)
      intro x hx
      rw [mem_singleton_iff.mp hx]
      simp [f]
    rw [h',setIntegral_const,smul_eq_mul,mul_one]
  rw [he] at h
  rw [integral_integral_swap (wave_int n a)]
  simp_rw [wave_gaussian]
  rw [integral_complex_ofReal,Complex.ofReal_re]
  exact h

theorem atomless (hs : 1 < s) (hu : s < 3)
    (hQ : charFun Q = characteristic s) : NullSingletonClass Q := by
  constructor
  intro a
  have h := Complex.continuous_re.continuousAt.tendsto.comp (average_vanishes hs hu hQ a)
  have hz : Q.real {a} ≤ 0 := le_of_tendsto_of_tendsto tendsto_const_nhds h
    (.of_forall fun n ↦ singleton_bound n a)
  exact (ENNReal.toReal_eq_zero_iff _).mp (le_antisymm hz ENNReal.toReal_nonneg) |>.resolve_right
    (measure_ne_top _ _)

end
end Asymptotics.Powbend.Stable
end
