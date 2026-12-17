module

public import Asymptotics.Families.NIGContinuationIGHessianMean
public import Asymptotics.Families.NIGLevyScore
public import Asymptotics.Local.Uniform
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform empirical curvature at Lévy truth

Deleting the tempering direction removes both positive powers of distance
from the Laurent expansion of the second derivative plus squared score.
The first six reciprocal moments suffice for the information identity
and a uniform strong law on compact sets of directions.

## Deviations

Only shape, threshold and noise vary. The rate is fixed at zero here.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.NIGLevyExpansion
open NIGLevyScore NIGContinuationIGLaw NIGContinuationIGHessianMean
open NIGContinuationIGQuadratic

variable {h : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

noncomputable def curvature (h x : ℝ) (v : V) :=
  second h 0 (v 0) 0 (v 1) (v 2) x

noncomputable def info (h : ℝ) (v : V) :=
  ⟪(Matrix.toEuclideanCLM (n := Fin 3) (𝕜 := ℝ)) (information h) v,v⟫

private noncomputable def C (h : ℝ) (v : V) (i : Fin 7) : ℝ :=
  coeff h 0 (v 0) 0 (v 1) (v 2) i.succ.succ

private theorem coeff_cont (h : ℝ) (i : Fin 7) :
    Continuous (fun v : V ↦ C h v i) := by
  fin_cases i <;> simp only [C,coeff] <;> fun_prop

private theorem curvature_poly (hh : 0 < h) (x : ℝ) (v : V) :
    curvature h x v = (∑ i : Fin 7, C h v i * (x⁻¹)^i.val) - ⟪score h x,v⟫^2 := by
  rw [projection_poly]
  simp only [curvature,second,C,coeff,Fin.sum_univ_succ,Fin.sum_univ_zero,
    Matrix.cons_val_zero,Matrix.cons_val_succ,Fin.val_succ,Fin.val_zero]
  norm_num
  by_cases hx : x = 0
  · subst x
    norm_num
    field_simp
  field_simp
  ring

private theorem sum_zero (hh : 0 < h) (v : V) :
    (∫ x, ∑ i : Fin 7, C h v i * (x⁻¹)^i.val ∂law h 0) = 0 := by
  rw [integral_finsetSum _ (fun i _ ↦ (inverse_integrable hh i.val).const_mul _)]
  simp only [integral_const_mul,inverse_moment hh]
  simp only [Fin.sum_univ_succ,Fin.sum_univ_zero,C,coeff,Matrix.cons_val_zero,
    Matrix.cons_val_succ,Fin.val_succ,Fin.val_zero]
  norm_num [NIGContinuationIGMgf.momentPoly]
  field_simp
  ring

theorem curvature_mean (hh : 0 < h) (v : V) :
    (∫ x, curvature h x v ∂law h 0) = -info h v := by
  let _ := NIGLevyLaw.probability hh
  have hv := (scoreMoments hh).variance v
  rw [variance_eq_integral (projected_memLp hh v).aemeasurable, projected_mean hh v] at hv
  simp only [sub_zero] at hv
  simp_rw [curvature_poly hh]
  rw [integral_sub (integrable_finsetSum _ fun i _ ↦
    (inverse_integrable hh i.val).const_mul _) (projected_memLp hh v).integrable_sq,
    sum_zero hh,hv,zero_sub]
  rfl

private theorem envelope {K : Set V} (hk : IsCompact K)
    {μ : Measure ℝ} {S : ℝ → V} (hs : MemLp S 2 μ)
    {A : Fin 7 → V → ℝ} (ha : ∀ i, Continuous (A i))
    {B : Fin 7 → ℝ → ℝ} (hb : ∀ i, Integrable (B i) μ) :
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

theorem curvature_envelope (hh : 0 < h) {K : Set V} (hk : IsCompact K) :
    ∃ F : ℝ → ℝ, Integrable F (law h 0) ∧ ∀ x v, v ∈ K → ‖curvature h x v‖ ≤ F x := by
  have hs : MemLp (score h) 2 (law h 0) := by
    refine memLp_piLp_iff.mpr fun i ↦ ?_
    simpa [EuclideanSpace.inner_single_right] using projected_memLp hh (EuclideanSpace.single i 1)
  simp_rw [curvature_poly hh]
  exact envelope hk hs (A := fun i v ↦ C h v i) (coeff_cont h)
    (B := fun i x ↦ (x⁻¹)^i.val) (fun i ↦ inverse_integrable hh i.val)

theorem curvature_uniform (hh : 0 < h) (s : IIDSample P (law h 0))
    {K : Set V} (hk : IsCompact K) (hne : K.Nonempty) :
    ∀ᵐ ω ∂P, ∀ ε > (0 : ℝ), ∀ᶠ n : ℕ in atTop, ∀ v ∈ K,
      |empiricalMean s (fun x ↦ curvature h x v) n ω + info h v| < ε := by
  let _ : CompactSpace K := isCompact_iff_compactSpace.mp hk
  let _ : Nonempty K := hne.to_subtype
  obtain ⟨F,hi,hF⟩ := curvature_envelope hh hk
  have hc (x : ℝ) : Continuous (fun v : K ↦ curvature h x v) := by
    simp_rw [curvature_poly hh]
    refine Continuous.sub (continuous_finsetSum _ fun i _ ↦ ?_) (by fun_prop)
    exact ((coeff_cont h i).comp continuous_subtype_val).mul continuous_const
  have hm (v : K) : Measurable (fun x ↦ curvature h x v) := by
    unfold curvature second
    fun_prop
  have hu := s.uniform_strong_law hc hm hi (fun x v ↦ hF x _ v.property)
  filter_upwards [hu] with ω hω ε hε
  filter_upwards [hω ε hε] with n hn v hv
  simpa only [curvature_mean hh,sub_neg_eq_add,Real.norm_eq_abs] using hn ⟨v,hv⟩

end Asymptotics.NIGLevyExpansion
