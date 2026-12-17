module

public import Asymptotics.Families.ScoreTailJoint
public import Asymptotics.Families.NIGLevyStable
public import Asymptotics.Families.NIGLevyScoreHeld
import Mathlib.Tactic

set_option linter.style.header false

/-! # The Lévy sum and the Gaussian NIG score are asymptotically independent

The sum of oriented distances divided by n² has exactly the original
law for positive n. Its negative Laplace transform controls the
one-observation characteristic factors. This works for both masks
and requires no independence between the two statistics at finite n.

## Deviations

The threshold in the distance sum is the true one. These are the
inputs to the limiting optimization problem.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.NIGLevyJoint
open NIGContinuationIGLaw NIGLevyScore HalfFaceJointLaw

variable {h : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def mark (n : ℕ) (x : ℝ) := ((n:ℝ)^2)⁻¹ * x

theorem factor_bound (hh : 0 < h) (a : ℝ) :
    ∃ C : ℝ, ∀ᶠ n : ℕ in atTop,
      n * (∫ x, ‖Complex.exp ((↑(a*mark n x):ℂ)*Complex.I) - 1‖ ∂law h 0) ≤ C := by
  let _ := NIGLevyLaw.probability hh
  refine ⟨(2+|a|) * √(2*h),?_⟩
  filter_upwards [eventually_gt_atTop 0] with n hn
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  have he : Integrable (fun x ↦ exp (-mark n x)) (law h 0) := by
    refine ⟨by unfold mark; fun_prop,HasFiniteIntegral.of_bounded (C := 1) ?_⟩
    filter_upwards [NIGLevyLaw.positive_side h] with x hx
    rw [Real.norm_of_nonneg (exp_pos _).le,exp_le_one_iff]
    unfold mark
    exact neg_nonpos.mpr (by positivity)
  have hm : (∫ x, exp (-mark n x) ∂law h 0) = exp (-(√(2*h)/n)) := by
    have hl := NIGSecondLevyLaplace.levy_mgf hh (show -((n:ℝ)^2)⁻¹ < 0 by
      exact neg_neg_of_pos (by positivity))
    rw [mgf,neg_neg,← div_eq_mul_inv,sqrt_div (by positivity),sqrt_sq hn'.le] at hl
    simpa only [mark,neg_mul,id_eq] using hl
  have hi := ((integrable_const (1:ℝ)).sub he).const_mul (2+|a|)
  have hu := integral_mono_of_nonneg (μ := law h 0)
    (f := fun x ↦ ‖Complex.exp ((↑(a*mark n x):ℂ)*Complex.I) - 1‖)
    (ae_of_all _ fun _ ↦ norm_nonneg _) hi (by
      filter_upwards [NIGLevyLaw.positive_side h] with x hx
      exact ScoreTailJoint.laplace_bound a (show 0 ≤ mark n x by unfold mark; positivity))
  simp only [Pi.sub_apply] at hu
  rw [integral_const_mul,integral_sub (integrable_const _) he,hm,integral_const,
    probReal_univ,one_smul] at hu
  refine (mul_le_mul_of_nonneg_left hu hn'.le).trans ?_
  rw [mul_left_comm]
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  rw [mul_comm,← le_div_iff₀ hn']
  linarith only [add_one_le_exp (-(√(2*h)/n))]

noncomputable def total (s : IIDSample P (law h 0)) (n : ℕ) (ω : Ω) :=
  ((n:ℝ)^2)⁻¹ * ∑ i ∈ Finset.range n, s.obs i ω

theorem sum_limit (hh : 0 < h) (s : IIDSample P (law h 0)) :
    letI := NIGLevyLaw.probability hh
    TendstoInDistribution (total s) atTop id (fun _ ↦ P) (law h 0) := by
  let _ := NIGLevyLaw.probability hh
  refine ⟨fun n ↦ ?_,measurable_id.aemeasurable,tendsto_const_nhds.congr' ?_⟩
  · exact ((Finset.range n).aemeasurable_fun_sum
      (f := s.obs) (fun i _ ↦ (s.law i).aemeasurable)).const_mul _
  filter_upwards [eventually_gt_atTop 0] with n hn
  apply Subtype.ext
  exact (Measure.map_id (μ := law h 0)).trans
    (NIGLevyStable.normalized_sum_law hh s hn).map_eq.symm

theorem joint (hh : 0 < h) (s : IIDSample P (law h 0))
    {d : ℕ} {S : ℝ → EuclideanSpace ℝ (Fin d)} {J : Matrix (Fin d) (Fin d) ℝ}
    (mom : ScoreMoments (law h 0) S J) :
    letI := NIGLevyLaw.probability hh
    TendstoInDistribution (fun n ω ↦ (total s n ω,normalizedScore s S n ω)) atTop
      id (fun _ ↦ P) ((law h 0).prod (multivariateGaussian 0 J)) := by
  let _ := NIGLevyLaw.probability hh
  have ht : total s = markedSum s mark := by
    funext n ω
    rw [total,markedSum,← Fin.sum_univ_eq_sum_range,Finset.mul_sum]
    rfl
  rw [ht]
  refine ScoreTailJoint.joint s mark (fun n ↦ by unfold mark; fun_prop)
    (factor_bound hh) mom.measurable_score mom.square_integrable ?_ (mom.clt s)
  rw [← ht]
  exact sum_limit hh s

end Asymptotics.NIGLevyJoint
