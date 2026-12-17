module

public import Asymptotics.Families.NIGContinuationIGHessianMean
public import Asymptotics.Local.Uniform
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform empirical curvature in the inverse Gaussian chart

The sum of the second derivative and the squared score is a finite
Laurent polynomial. Its coefficients are bounded on compact sets of
directions. This gives a uniform strong law with the information
matrix of the oriented positive-rate experiment.

## Deviations

The law is evaluated at the true point. Derivative control at fitted
parameters requires a separate argument.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.NIGIGExpansion
open NIGContinuationIGScoreMoments NIGContinuationIGLaw NIGContinuationIGHessianMean
open NIGContinuationIGQuadratic

variable {h t : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

noncomputable def curvature (h t x : ℝ) (v : V) :=
  (∑ i, coeff h t (v 0) (v 1) (v 2) (v 3) i * basis x i) - ⟪score h t x,v⟫^2

theorem curvature_eq (hh : 0 < h) (ht : 0 < t) {x : ℝ} (hx : 0 < x) (v : V) :
    curvature h t x v = second h t (v 0) (v 1) (v 2) (v 3) x := by
  rw [curvature,← laurent_expansion hh ht hx,projection_eq,add_sub_cancel_left]

private theorem coeff_cont (h t : ℝ) (i : Fin 9) :
    Continuous (fun v : V ↦ coeff h t (v 0) (v 1) (v 2) (v 3) i) := by
  fin_cases i <;> simp only [coeff] <;> fun_prop

private theorem envelope {K : Set V} (hk : IsCompact K)
    {μ : Measure ℝ} {S : ℝ → V} (hs : MemLp S 2 μ)
    {A : Fin 9 → V → ℝ} (ha : ∀ i, Continuous (A i))
    {B : Fin 9 → ℝ → ℝ} (hb : ∀ i, Integrable (B i) μ) :
    ∃ F : ℝ → ℝ, Integrable F μ ∧ ∀ x v, v ∈ K →
      ‖(∑ i, A i v * B i x) - ⟪S x, v⟫^2‖ ≤ F x := by
  choose C hC using fun i ↦ hk.exists_bound_of_continuousOn (ha i).continuousOn
  obtain ⟨M,hM⟩ := hk.exists_bound_of_continuousOn (continuous_id (X := V)).continuousOn
  have hi : Integrable (fun x ↦ ‖S x‖^2) μ :=
    hs.integrable_norm_pow (by decide : (2 : ℕ) ≠ 0)
  have hj : Integrable (fun x ↦ ∑ i, C i * ‖B i x‖) μ :=
    integrable_finsetSum _ fun i _ ↦ (hb i).norm.const_mul _
  refine ⟨fun x ↦ (∑ i, C i * ‖B i x‖) + ‖S x‖^2 * M^2, hj.add (hi.mul_const _),?_⟩
  intro x v hv
  refine (norm_sub_le _ _).trans (add_le_add ?_ ?_)
  · refine (norm_sum_le _ _).trans (Finset.sum_le_sum fun i _ ↦ ?_)
    rw [norm_mul]
    exact mul_le_mul_of_nonneg_right (hC i v hv) (norm_nonneg _)
  · rw [norm_pow,← mul_pow]
    exact pow_le_pow_left₀ (norm_nonneg _)
      ((norm_inner_le_norm _ _).trans (mul_le_mul_of_nonneg_left (hM v hv) (norm_nonneg _))) _

theorem curvature_envelope (hh : 0 < h) (ht : 0 < t) {K : Set V} (hk : IsCompact K) :
    ∃ F : ℝ → ℝ, Integrable F (law h t) ∧ ∀ x v, v ∈ K → ‖curvature h t x v‖ ≤ F x :=
  envelope hk (S := score h t) (memLp_piLp_iff.mpr (coord_memLp hh ht))
    (A := fun i v ↦ coeff h t (v 0) (v 1) (v 2) (v 3) i) (coeff_cont h t)
    (B := fun i x ↦ basis x i) (basis_integrable hh ht)

noncomputable def info (h t : ℝ) (v : V) :=
  ⟪(Matrix.toEuclideanCLM (n := Fin 4) (𝕜 := ℝ)) (information h t) v,v⟫

theorem curvature_mean (hh : 0 < h) (ht : 0 < t) (v : V) :
    (∫ x, curvature h t x v ∂law h t) = -info h t v := by
  let _ : IsProbabilityMeasure (law h t) :=
    ⟨by rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,density_mass hh ht]⟩
  have hv := score_variance hh ht v
  rw [variance_eq_integral (projected_memLp hh ht v).aemeasurable,projected_mean hh ht v] at hv
  simp only [sub_zero] at hv
  have hz := mean_second_plus_score_sq hh ht (v 0) (v 1) (v 2) (v 3)
  have he : (fun x ↦ (NIGContinuationIGConfinement.projection h t (v 0) (v 1) (v 2) (v 3) x)^2 +
      second h t (v 0) (v 1) (v 2) (v 3) x) =ᵐ[law h t]
      fun x ↦ ∑ i, coeff h t (v 0) (v 1) (v 2) (v 3) i * basis x i := by
    filter_upwards [positive_side hh ht] with x hx
    exact laurent_expansion hh ht hx
  rw [integral_congr_ae he] at hz
  unfold curvature info
  rw [integral_sub (integrable_finsetSum _ fun i _ ↦
    (basis_integrable hh ht i).const_mul _) (projected_memLp hh ht v).integrable_sq,
    hz,hv,zero_sub]

theorem curvature_uniform (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t))
    {K : Set V} (hk : IsCompact K) (hne : K.Nonempty) :
    ∀ᵐ ω ∂P, ∀ ε > (0 : ℝ), ∀ᶠ n : ℕ in atTop, ∀ v ∈ K,
      |empiricalMean s (fun x ↦ curvature h t x v) n ω + info h t v| < ε := by
  let _ : CompactSpace K := isCompact_iff_compactSpace.mp hk
  let _ : Nonempty K := hne.to_subtype
  obtain ⟨F,hi,hF⟩ := curvature_envelope hh ht hk
  have hc (x : ℝ) : Continuous (fun v : K ↦ curvature h t x v) := by
    unfold curvature
    refine Continuous.sub (continuous_finsetSum _ fun i _ ↦ ?_) (by fun_prop)
    exact ((coeff_cont h t i).comp continuous_subtype_val).mul continuous_const
  have hm (v : K) : Measurable (fun x ↦ curvature h t x v) := by
    unfold curvature
    have hs := score_measurable h t
    refine Measurable.sub (Finset.measurable_fun_sum _ fun i _ ↦ ?_) (by fun_prop)
    apply Measurable.const_mul
    fin_cases i <;> simp only [basis] <;> fun_prop
  have hu := s.uniform_strong_law hc hm hi (fun x v ↦ hF x _ v.property)
  filter_upwards [hu] with ω hω ε hε
  filter_upwards [hω ε hε] with n hn v hv
  simpa only [curvature_mean hh ht,sub_neg_eq_add,Real.norm_eq_abs] using hn ⟨v,hv⟩

end Asymptotics.NIGIGExpansion
