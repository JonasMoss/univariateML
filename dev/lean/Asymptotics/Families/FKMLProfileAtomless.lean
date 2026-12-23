module

public import Asymptotics.Inference.Wilks
import Mathlib.Tactic

set_option linter.style.header false

/-!
# No atoms in the positive-dimensional Wilks law

After fixing all but one standard Gaussian coordinate, each squared-norm
level contains at most two values of the remaining coordinate.

## Deviations
Dimension zero is excluded because the squared norm is then constant.
-/

public section
open Set MeasureTheory ProbabilityTheory WithLp
namespace Asymptotics.FKMLProfile

theorem chi_atomless {k : ℕ} (hk : 0 < k) (x : ℝ) : chiSquareLaw k {x} = 0 := by
  obtain ⟨n,rfl⟩ := Nat.exists_eq_succ_of_ne_zero hk.ne'
  let μ := gaussianReal 0 1
  have : NullSingletonClass μ := nullSingletonClass_gaussianReal one_ne_zero
  let e := (MeasurableEquiv.piFinSuccAbove (fun _ : Fin (n+1) ↦ ℝ) 0).symm
  have he : MeasurePreserving e (μ.prod (Measure.pi fun _ : Fin n ↦ μ))
      (Measure.pi fun _ : Fin (n+1) ↦ μ) :=
    (measurePreserving_piFinSuccAbove (α := fun _ : Fin (n+1) ↦ ℝ) (fun _ ↦ μ) 0).symm
  have hm : Measurable (toLp 2 : (Fin (n+1) → ℝ) → EuclideanSpace ℝ (Fin (n+1))) :=
    (PiLp.continuous_toLp 2 _).measurable
  have hs := (measurableSet_singleton x).preimage
    (show Measurable (fun z : EuclideanSpace ℝ (Fin (n+1)) ↦ ‖z‖ ^ 2) by fun_prop)
  rw [chiSquareLaw, ← map_pi_eq_stdGaussian, Measure.map_apply (by fun_prop)
    (measurableSet_singleton x), Measure.map_apply hm hs, ← he.map_eq,
    Measure.map_apply he.measurable (hs.preimage hm),
    Measure.prod_apply_symm ((hs.preimage hm).preimage he.measurable)]
  rw [← lintegral_zero (μ := Measure.pi fun _ : Fin n ↦ μ)]
  apply lintegral_congr_ae
  filter_upwards with y
  let a := Real.sqrt (x - ∑ i, y i ^ 2)
  refine measure_mono_null (t := ({a,-a} : Set ℝ)) ?_
    (((finite_singleton (-a)).insert a).measure_zero μ)
  intro z hz
  change ‖(toLp 2 (e (z,y)) : EuclideanSpace ℝ (Fin (n+1)))‖ ^ 2 = x at hz
  rw [EuclideanSpace.real_norm_sq_eq, Fin.sum_univ_succAbove _ 0] at hz
  simp only [e, Fin.insertNthEquiv, Equiv.coe_fn_mk, MeasurableEquiv.piFinSuccAbove_symm_apply,
    Fin.insertNth_apply_same, Fin.insertNth_apply_succAbove] at hz
  have ha : a = |z| := by
    unfold a
    rw [show x - ∑ i, y i ^ 2 = z ^ 2 by linarith, Real.sqrt_sq_eq_abs]
  rw [ha]
  rcases le_total 0 z with h|h
  · exact Or.inl (abs_of_nonneg h).symm
  · exact Or.inr (by simp [abs_of_nonpos h])

end Asymptotics.FKMLProfile
