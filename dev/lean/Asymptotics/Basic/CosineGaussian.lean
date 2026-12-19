module

public import Asymptotics.Basic.GaussianArc
public import Mathlib.Probability.Distributions.Gaussian.Basic

set_option linter.style.header false

/-! # The Gaussian comparison process on a finite arc

The vector of projections of two independent standard Gaussian coordinates
onto a finite set of directions is centered Gaussian, with the cosine of
each angular difference as its covariance. The finite-grid exceedance
probability therefore reduces to the planar arc probability.

## Deviations

There is no spacing assumption. No assertion about infinite grids or
sample continuity is needed for this finite-dimensional law.
-/

@[expose] public section
open Real Set MeasureTheory ProbabilityTheory
namespace Asymptotics.GaussianPolar
noncomputable section

variable {J : Type*} [Finite J]

def directions (t : J → ℝ) : (ℝ × ℝ) →L[ℝ] (J → ℝ) where
  toFun p j := projection p (t j)
  map_add' p q := by ext j; simp only [Pi.add_apply, projection, Prod.fst_add, Prod.snd_add]; ring
  map_smul' b p := by
    ext j
    simp only [Pi.smul_apply, projection, Prod.smul_fst, Prod.smul_snd, RingHom.id_apply,
      smul_eq_mul]
    ring
  cont := continuous_pi fun j ↦ by unfold projection; fun_prop

def cosineLaw (t : J → ℝ) : Measure (J → ℝ) := law.map (directions t)

instance (t : J → ℝ) : IsGaussian (cosineLaw t) := by
  let := Fintype.ofFinite J
  unfold cosineLaw law
  infer_instance

private theorem law_fst : HasLaw Prod.fst (gaussianReal 0 1) law := by
  exact ⟨measurable_fst.aemeasurable, by simp [law, Measure.map_fst_prod]⟩

private theorem law_snd : HasLaw Prod.snd (gaussianReal 0 1) law := by
  exact ⟨measurable_snd.aemeasurable, by simp [law, Measure.map_snd_prod]⟩

private theorem second_one {X : ℝ × ℝ → ℝ} (hx : HasLaw X (gaussianReal 0 1) law) :
    (∫ x, X x * X x ∂law) = 1 := by
  have hs := variance_id_gaussianReal (μ := 0) (v := 1)
  rw [variance_eq_integral aemeasurable_id] at hs
  simp only [id_eq, integral_id_gaussianReal, sub_zero, sq, NNReal.coe_one] at hs
  exact (hx.integral_comp (f := fun t ↦ t * t) (by fun_prop)).trans hs

private theorem fst_lp : MemLp Prod.fst 2 law :=
  law_fst.memLp (memLp_id_gaussianReal' _ (by norm_num))

private theorem snd_lp : MemLp Prod.snd 2 law :=
  law_snd.memLp (memLp_id_gaussianReal' _ (by norm_num))

theorem cosine_mean (t : J → ℝ) (i : J) :
    (∫ x, x i ∂cosineLaw t) = 0 := by
  let := Fintype.ofFinite J
  rw [cosineLaw, integral_map (directions t).measurable.aemeasurable
    (measurable_pi_apply i).aestronglyMeasurable]
  change (∫ p, p.1 * cos (t i) + p.2 * sin (t i) ∂law) = 0
  rw [integral_add ((fst_lp.integrable (by norm_num)).mul_const _)
    ((snd_lp.integrable (by norm_num)).mul_const _), integral_mul_const, integral_mul_const,
    law_fst.integral_eq, law_snd.integral_eq, integral_id_gaussianReal]
  ring

private theorem projection_second (a b : ℝ) :
    (∫ p, projection p a * projection p b ∂law) = cos (b - a) := by
  have he (p : ℝ × ℝ) : projection p a * projection p b =
      (p.1 * p.1 * (cos a * cos b) + p.2 * p.2 * (sin a * sin b)) +
        p.1 * p.2 * (cos a * sin b + sin a * cos b) := by
    unfold projection
    ring
  have hcross : (∫ p, p.1 * p.2 ∂law) = 0 := by
    rw [law, integral_prod_mul (fun x : ℝ ↦ x) (fun x : ℝ ↦ x), integral_id_gaussianReal, zero_mul]
  have h₁ : Integrable (fun p ↦ p.1 * p.1 * (cos a * cos b)) law :=
    (fst_lp.integrable_mul fst_lp).mul_const _
  have h₂ : Integrable (fun p ↦ p.2 * p.2 * (sin a * sin b)) law :=
    (snd_lp.integrable_mul snd_lp).mul_const _
  have h₃ : Integrable (fun p ↦ p.1 * p.2 * (cos a * sin b + sin a * cos b)) law :=
    (fst_lp.integrable_mul snd_lp).mul_const _
  have hh : Integrable (fun p ↦ p.1 * p.1 * (cos a * cos b) + p.2 * p.2 * (sin a * sin b)) law :=
    h₁.add h₂
  simp_rw [he]
  rw [integral_add hh h₃,
    integral_add h₁ h₂, integral_mul_const, integral_mul_const, integral_mul_const,
    second_one law_fst, second_one law_snd, hcross, cos_sub]
  ring

theorem cosine_second (t : J → ℝ) (i j : J) :
    (∫ x, x i * x j ∂cosineLaw t) = cos (t j - t i) := by
  let := Fintype.ofFinite J
  rw [cosineLaw, integral_map (directions t).measurable.aemeasurable (by fun_prop)]
  exact projection_second (t i) (t j)

theorem cosine_excursion (t : J → ℝ) (u : ℝ) :
    (cosineLaw t).real {x | ∃ i, u < x i} = law.real (excursion (range t) u) := by
  let := Fintype.ofFinite J
  have hm : MeasurableSet {x : J → ℝ | ∃ i, u < x i} := by
    rw [ofPred_exists]
    exact MeasurableSet.iUnion fun i ↦ measurableSet_lt measurable_const (measurable_pi_apply i)
  have he : (directions t) ⁻¹' {x | ∃ i, u < x i} = excursion (range t) u := by
    ext p
    change (∃ i, u < projection p (t i)) ↔ ∃ s ∈ range t, u < projection p s
    simp
  rw [cosineLaw, measureReal_def, Measure.map_apply (directions t).measurable hm, he]
  rfl

end
end Asymptotics.GaussianPolar
end
