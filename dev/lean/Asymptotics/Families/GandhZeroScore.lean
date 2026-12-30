module

public import Asymptotics.Families.GandhZeroMoments
public import Asymptotics.Families.GandhZeroConsistency
import all Asymptotics.Families.GandhZeroModel
public import Mathlib.Analysis.InnerProductSpace.Adjoint

/-!
# Score and information in free coordinates

The Gaussian coordinate has its exact standard law at the truth. A linear
isometry embeds the fitted coordinates in the ambient location-scale plane.

## Deviations

Fixed nonzero skew, h = 0, true held coordinates.
-/

@[expose] public section

open Set Real MeasureTheory ProbabilityTheory RealInnerProductSpace UnivariateML
open Asymptotics.GQuantileTransport Asymptotics.GQuantileWald Asymptotics.GandhZeroModel
open Asymptotics.GandhZeroMoments Asymptotics.GandhZeroExpansion

namespace Asymptotics.GandhZeroScore

noncomputable section

variable {d : ℕ} {g : ℝ} {p : V}
local notation "E" => EuclideanSpace ℝ (Fin d)

def Z (g : ℝ) (p : V) (x : ℝ) := log (1 + g * ((x - p 0) / p 1)) / g

abbrev μ (g : ℝ) (p : V) := law (Gandh.shape g) 0 p

theorem meas (g : ℝ) (p : V) : Measurable (Z g p) := by
  unfold Z
  fun_prop

theorem normal (hg : g ≠ 0) (hp : p ∈ D) : HasLaw (Z g p) N (μ g p) := by
  refine ⟨(meas _ _).aemeasurable,?_⟩
  have hs : 0 < p 1 := hp
  have he : Z g p ∘ tform (Gandh.shape g) 0 p = id := by
    funext z
    have hi : 1 + g * ((tform (Gandh.shape g) 0 p z - p 0) / p 1) = exp (g*z) := by
      simp only [tform,GQuantile.forward,Gandh.shape,Gandh.base,hg,↓reduceIte,
        zero_mul,exp_zero,mul_one]
      field_simp
      ring
    simp only [Function.comp_apply,Z,hi,log_exp,mul_div_cancel_left₀ _ hg,id_eq]
  rw [μ,law,Measure.map_map (meas _ _) (contT g p).measurable,he,Measure.map_id]

def U (g : ℝ) (p : V) (e : E →L[ℝ] V) := e.adjoint !₂[-g/p 1,1/p 1]
def V₁ (p : V) (e : E →L[ℝ] V) := e.adjoint !₂[0,1/p 1]

variable {e : EuclideanSpace ℝ (Fin d) →L[ℝ] V}

theorem dir₁ (g : ℝ) (p : V) (e : E →L[ℝ] V) (a : E) :
    ⟪U g p e, a⟫ = (e a 1 - g * e a 0)/p 1 := by
  rw [U,ContinuousLinearMap.adjoint_inner_left]
  simp [PiLp.inner_apply,Fin.sum_univ_two]
  ring

theorem dir₂ (p : V) (e : E →L[ℝ] V) (a : E) : ⟪V₁ p e, a⟫ = e a 1/p 1 := by
  rw [V₁,ContinuousLinearMap.adjoint_inner_left]
  simp [PiLp.inner_apply,Fin.sum_univ_two]
  ring

def score (g : ℝ) (p : V) (e : E →L[ℝ] V) (x : ℝ) :=
  let z := Z g p x
  (-(1 + z/g)*W g z) • U g p e + (z/g) • V₁ p e

theorem project (g : ℝ) (p : V) (e : E →L[ℝ] V) (x : ℝ) (a : E) :
    ⟪score g p e x, a⟫ =
      linear g (Z g p x) (W g (Z g p x) * ⟪U g p e, a⟫) ⟪V₁ p e, a⟫ := by
  simp only [score,inner_add_left,real_inner_smul_left,linear]
  ring

def information (g : ℝ) (p : V) (e : E →L[ℝ] V) :=
  scoreCovariance (μ g p) (score g p e)

theorem projected (hg : g ≠ 0) (hp : p ∈ D) (e : E →L[ℝ] V) (a : E) :
    let r := fun x ↦ ⟪score g p e x, a⟫
    MemLp r 2 (μ g p) ∧ (∫ x, r x ∂μ g p) = 0 ∧
      (∫ x, (r x)^2 ∂μ g p) = info g ⟪U g p e, a⟫ ⟪V₁ p e, a⟫ := by
  let u := ⟪U g p e, a⟫
  let v := ⟪V₁ p e, a⟫
  let f := fun z ↦ linear g z (W g z*u) v
  have hm : Measurable f := by unfold f linear W; fun_prop
  have he : (fun x ↦ ⟪score g p e x, a⟫) = f ∘ Z g p := funext fun x ↦ project _ _ _ _ _
  have h := normal hg hp
  have hc := center hg u v
  have hs := square hg u v
  dsimp only
  rw [he]
  refine ⟨(memLp_two_iff_integrable_sq (hm.comp (meas g p)).aestronglyMeasurable).mpr
    (h.integrable_comp hs.1), (h.integral_comp hc.1.aestronglyMeasurable).trans hc.2,?_⟩
  simp_rw [project]
  exact (h.integral_comp hs.1.aestronglyMeasurable).trans hs.2

private theorem rank (hg : g ≠ 0) (hp : p ∈ D) (he : Isometry e)
    (a : E) (ha : ∀ᵐ x ∂μ g p, ⟪score g p e x, a⟫ = 0) : a = 0 := by
  let u := ⟪U g p e, a⟫
  let v := ⟪V₁ p e, a⟫
  let f := fun z ↦ linear g z (W g z*u) v
  have hc : Continuous f := by unfold f linear W; fun_prop
  have hb : ∀ᵐ z ∂N, f z = 0 := by
    rw [← (normal hg hp).map_eq,ae_map_iff (meas _ _).aemeasurable
      (measurableSet_eq_fun hc.measurable measurable_const)]
    filter_upwards [ha] with x hx
    exact (project g p e x a).symm.trans hx
  have h0 : f = (fun _ ↦ 0) :=
    Measure.eq_of_ae_eq ((gaussianReal_absolutelyContinuous' 0 one_ne_zero).ae_eq hb)
      hc continuous_const
  have hu : u = 0 := by simpa [f,linear,W] using congrFun h0 0
  have hv : v = 0 := by simpa [f,linear,hu,hg] using congrFun h0 g
  have hs : 0 < p 1 := hp
  have ht : e a 1 = 0 := by simpa [v,dir₂,div_eq_zero_iff,hs.ne'] using hv
  have hm : e a 0 = 0 := by
    simpa [u,dir₁,div_eq_zero_iff,hs.ne',ht,hg] using hu
  apply he.injective
  rw [map_zero]
  ext i
  fin_cases i
  · exact hm
  · exact ht

theorem moments (hg : g ≠ 0) (hp : p ∈ D) (he : Isometry e) :
    ScoreMoments (μ g p) (score g p e) (information g p e) := by
  let := (normal hg hp).isProbabilityMeasure
  apply ScoreMoments.of_projections
  · have hz := meas g p
    unfold score W
    fun_prop
  · exact fun a ↦ (projected hg hp e a).1
  · exact fun a ↦ (projected hg hp e a).2.1
  · exact rank hg hp he

theorem quad (hg : g ≠ 0) (hp : p ∈ D) (he : Isometry e) (a : E) :
    ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) (information g p e) a, a⟫ =
      info g ⟪U g p e, a⟫ ⟪V₁ p e, a⟫ := by
  let := (normal hg hp).isProbabilityMeasure
  have h := moments hg hp he
  rw [← h.variance a,variance_eq_integral (h.square_integrable a).aemeasurable,h.centered a]
  simpa using (projected hg hp e a).2.2

end
end Asymptotics.GandhZeroScore
end
