module

public import Asymptotics.Families.CountTiltPoisson
public import Asymptotics.Families.CountTiltNatural
public import Asymptotics.Families.Poilog
import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral
import Mathlib.Tactic.FinCases

set_option linter.style.header false

/-! # Lognormal mixtures as natural tilts

Integrate in the log intensity instead of a standard normal coordinate.
Even after weighting by an arbitrary fixed shifted factorial moment, the
latent exponential envelope has a Gaussian tail.

## Deviations

The Gaussian density representation requires strictly positive scale.
Its exponential bound depends on the truth and the chosen moment order.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory InnerProductSpace RealInnerProductSpace
open UnivariateML.Poilog
open scoped NNReal ENNReal InnerProductSpace

namespace Asymptotics.PoilogRegular

noncomputable section

abbrev E := EuclideanSpace ℝ (Fin 2)
def coeff (p : E) : Parameter := (p 0,p 1)
def vector (x : Parameter) : E := !₂[x.1,x.2]
def admissible := coeff ⁻¹' domain
def interiorSet : Set E := {p | 0 < p 1}
def natural (p : E) : E := !₂[p 0 / (p 1)^2,-1/(2*(p 1)^2)]
def radius (p : E) := -(natural p 1)/8
def stat (z : ℝ) : E := !₂[z,z^2]
def latent (p : E) (z : ℝ) :=
  CountTilt.tilt (natural p) (radius p) 0 (stat z)
def cell (p : E) := CountTilt.cells volume Real.exp (latent p)
def Z (q : E) := Real.sqrt (2 * Real.pi * (q 1)^2) * Real.exp ((q 0)^2 / (2*(q 1)^2))
def factorialRatio (j k : ℕ) := ((k+j).factorial : ℝ) / k.factorial

variable {p q : E}

theorem interior_open : IsOpen interiorSet :=
  isOpen_lt continuous_const (EuclideanSpace.proj (𝕜 := ℝ) (ι := Fin 2) 1).continuous

theorem radius_pos (hp : p ∈ interiorSet) : 0 < radius p := by
  change 0 < p 1 at hp
  change 0 < -(-1/(2*(p 1)^2))/8
  rw [neg_div (2*(p 1)^2),neg_neg]
  positivity

theorem Z_pos (hq : q ∈ interiorSet) : 0 < Z q := by
  change 0 < q 1 at hq
  unfold Z
  positivity

theorem stat_measurable : Measurable stat := by
  change Measurable (WithLp.toLp 2 ∘ (fun z : ℝ ↦ ![z,z^2]))
  apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i
  · exact measurable_id
  · exact measurable_id.pow_const 2

private theorem norm_stat (z : ℝ) : ‖stat z‖ ≤ 1 + 2*z^2 := by
  rw [EuclideanSpace.norm_eq,Real.sqrt_le_iff]
  refine ⟨by positivity,?_⟩
  simp [stat,Fin.sum_univ_two,Real.norm_eq_abs,sq_abs]
  nlinarith only [sq_nonneg z,sq_nonneg (z^2)]

theorem weight_eq (hq : q ∈ interiorSet) (z : ℝ) :
    CountTilt.weight 0 (stat z) (natural q) =
      Z q * gaussianPDFReal (q 0) (NNReal.mk ((q 1)^2) (sq_nonneg _)) z := by
  change 0 < q 1 at hq
  have h : 0 < Real.sqrt (2 * Real.pi * (q 1)^2) := by positivity
  have he : ⟪stat z,natural q⟫_ℝ =
      (q 0)^2/(2*(q 1)^2) + (-(z-q 0)^2/(2*(q 1)^2)) := by
    simp [stat,natural,PiLp.inner_apply,Fin.sum_univ_two]
    field_simp
    ring
  rw [CountTilt.weight,zero_add,he,Real.exp_add,Z,gaussianPDFReal_def]
  simp only [NNReal.coe_mk]
  field_simp

theorem cell_value (p : E) (hq : q ∈ interiorSet) (k : ℕ) :
    (cell p k).val (natural q) = mass (coeff q) k * Z q := by
  let s : ℝ≥0 := (NNReal.mk ((q 1)^2) (sq_nonneg _))
  let g (z : ℝ) := UnivariateML.MixedPoisson.pmf (Real.exp z) k
  let b (z : ℝ) := q 0 + q 1 * z
  have hm : (gaussianReal 0 1).map b = gaussianReal (q 0) s := by
    change (gaussianReal 0 1).map ((q 0 + ·) ∘ (q 1 * ·)) = _
    rw [← Measure.map_map (by fun_prop) (by fun_prop),gaussianReal_map_const_mul,
      gaussianReal_map_const_add,mul_zero,mul_one,zero_add]
  have hs : s ≠ 0 := by
    have h : 0 < q 1 := hq
    exact ne_of_gt (show 0 < s from (show 0 < (q 1)^2 by positivity))
  have hg : Measurable g := (UnivariateML.MixedPoisson.continuous_pmf k).measurable.comp
    Real.measurable_exp
  have he : mass (coeff q) k = ∫ z, g z ∂(gaussianReal (q 0) s) := by
    rw [← hm,integral_map (by unfold b; fun_prop) hg.aestronglyMeasurable]
    rfl
  rw [he,integral_gaussianReal_eq_integral_smul hs,← integral_mul_const]
  apply integral_congr_ae
  refine ae_of_all _ fun z ↦ ?_
  change g z * CountTilt.weight 0 (stat z) (natural q) =
    gaussianPDFReal (q 0) s z * g z * Z q
  rw [weight_eq hq]
  dsimp [s]
  ring

private theorem latent_integrable (hp : p ∈ interiorSet) (c : ℝ) :
    Integrable (fun z ↦ Real.exp (c*z) *
      (CountTilt.weight 0 (stat z) (natural p) * Real.exp (2 * radius p * ‖stat z‖))) := by
  let r := radius p
  let b := c + natural p 0
  have hr : 0 < r := radius_pos hp
  have he : natural p 1 = -8*r := by dsimp [r,radius]; ring
  have hm := stat_measurable
  apply ((integrable_exp_neg_mul_sq hr).const_mul (Real.exp (b^2/(4*r) + 2*r))).mono'
    (by unfold CountTilt.weight; fun_prop)
  refine ae_of_all _ fun z ↦ ?_
  have hinner : ⟪stat z,natural p⟫_ℝ = natural p 0*z + natural p 1*z^2 := by
    simp [stat,PiLp.inner_apply,Fin.sum_univ_two]
  have hle : b*z ≤ b^2/(4*r) + r*z^2 := by
    rw [← sub_le_iff_le_add,le_div_iff₀ (by positivity : 0 < 4*r)]
    nlinarith only [sq_nonneg (2*r*z-b)]
  rw [CountTilt.weight,hinner,zero_add,Real.norm_of_nonneg (by positivity),
    ← Real.exp_add,← Real.exp_add,← Real.exp_add,Real.exp_le_exp]
  dsimp [b] at *
  change c*z + (natural p 0*z + natural p 1*z^2 + 2*r*‖stat z‖) ≤ _
  rw [he]
  linarith [mul_le_mul_of_nonneg_left (norm_stat z) hr.le,mul_nonneg hr.le (sq_nonneg z)]

theorem latent_family (hp : p ∈ interiorSet) :
    CountTilt.Family volume (natural p) (Metric.ball (natural p) (radius p)) (latent p) := by
  apply CountTilt.tilt_family (radius_pos hp) measurable_const stat_measurable
  simpa only [zero_mul,Real.exp_zero,one_mul] using latent_integrable hp 0

theorem rate_pos : ∀ᵐ z ∂(volume : Measure ℝ), 0 < Real.exp z :=
  ae_of_all _ Real.exp_pos

theorem cell_valid (hp : p ∈ interiorSet) (k : ℕ) :
    CountTilt.Valid (natural p) (Metric.ball (natural p) (radius p)) (cell p k) := by
  have hm := Metric.mem_ball_self (x := natural p) (radius_pos hp)
  have h := (latent_family hp).poisson hm Real.measurable_exp rate_pos k
  apply h.marginal_valid Metric.isOpen_ball hm
  intro q hq
  have h0 (z : ℝ) : 0 < ((latent p z).scale
      (UnivariateML.MixedPoisson.pmf (Real.exp z) k)).val q :=
    mul_pos (UnivariateML.MixedPoisson.pmf_pos (Real.exp_pos z) k)
      (CountTilt.weight_pos _ _ _)
  apply (integral_pos_iff_support_of_nonneg (fun z ↦ (h0 z).le) (h.val_i hq)).mpr
  have hs : Function.support (fun z ↦ ((latent p z).scale
      (UnivariateML.MixedPoisson.pmf (Real.exp z) k)).val q) = Set.univ :=
    Set.eq_univ_of_forall fun z ↦ (h0 z).ne'
  rw [hs]
  simp

theorem cell_summable (hp : p ∈ interiorSet) (j : ℕ) :
    Summable (fun k ↦ factorialRatio j k * (cell p (k+j)).bound) := by
  let L := fun z ↦ (latent p z).scale (Real.exp ((j:ℝ)*z))
  have hm := Metric.mem_ball_self (x := natural p) (radius_pos hp)
  have h := latent_family hp
  have hL : CountTilt.Family volume (natural p) (Metric.ball (natural p) (radius p)) L := by
    have hg : AEStronglyMeasurable (fun z : ℝ ↦ Real.exp ((j:ℝ)*z)) volume := by fun_prop
    refine ⟨h.valid.mono fun _ hx ↦ hx.scale (Real.exp_pos _).le,?_,
      fun q hq ↦ hg.mul (h.val_m q hq),fun q hq ↦ hg.smul (h.grad_m q hq),
      fun q hq ↦ hg.smul (h.hess_m q hq),fun q hq ↦ hg.mul (h.mom_m q hq)⟩
    apply ((latent_integrable hp j).const_mul (1+24/(radius p)^4)).congr
    refine ae_of_all _ fun z ↦ ?_
    simp only [L,latent,CountTilt.tilt,CountTilt.Jet.scale,CountTilt.majorant]
    ring
  apply (hL.summable hm Real.measurable_exp rate_pos).congr
  intro k
  change (∫ z, UnivariateML.MixedPoisson.pmf (Real.exp z) k *
    (Real.exp ((j:ℝ)*z) * (latent p z).bound)) =
    factorialRatio j k * ∫ z, UnivariateML.MixedPoisson.pmf (Real.exp z) (k+j) * (latent p z).bound
  rw [← integral_const_mul]
  apply integral_congr_ae
  refine ae_of_all _ fun z ↦ ?_
  dsimp only
  rw [Real.exp_nat_mul,factorialRatio,UnivariateML.MixedPoisson.pmf,UnivariateML.MixedPoisson.pmf,
    pow_add]
  have hn : 0 < ((k+j).factorial : ℝ) := by positivity
  field_simp

end
end Asymptotics.PoilogRegular
end
