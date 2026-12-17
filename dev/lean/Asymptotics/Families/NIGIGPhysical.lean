module

public import Asymptotics.Families.NIGIGConditional
import PaperLib.Probability.FunctionalLimit.ContinuousMapping
import Mathlib.Tactic

set_option linter.style.header false

/-! # NIG coefficients conditional on an ordinary fit at IG truth

Write q for the reciprocal square root of sample size. In the chart
the scaled noise is r/q. Its reciprocal gives q times alpha, so the
coefficient transformation is singular at zero noise. Retaining the
decision indicator lets us set the first three outputs to zero on
the face and still obtain almost sure continuity at the limit.
Rationalizing the square root gives the exponent error on both branches.

## Deviations

The hypothesis is a joint estimator and decision limit at positive
rate. The multiplier ε is the orientation sign when transforming back
to physical location and tilt. The identities for finite coefficients
use the chart with the matching tilt orientation.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGIGSelect
open NIGContinuationIGLaw NIGContinuationIGScoreMoments
open NIGNoiseDecision (inward fit)

variable {h t : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {s : IIDSample P (law h t)} {A : ℕ → Ω → Prop} {X : ℕ → Ω → V}

local notation "Out" => ℝ × ℝ × ℝ × ℝ × ℝ
local notation "Input" => (V × ℝ) × ℝ

noncomputable def exponentError (h t q : ℝ) (x : V) :=
  let H := h + q * x 0
  let T := t + q * x 1
  (2 * (t * x 0 + H * x 1) - H * T^2 * x 3) /
    (√(H * (2*T - q*x 3*T^2)) + √(2*h*t))

theorem exponentError_eq (hh : 0 < h) (ht : 0 < t) {q : ℝ} (hq : 0 < q) (x : V)
    (hr : 0 ≤ (h + q * x 0) * (2 * (t + q * x 1) - q * x 3 * (t + q * x 1) ^ 2)) :
    exponentError h t q x =
      (√((h + q*x 0) * (2*(t + q*x 1) - q*x 3*(t + q*x 1)^2)) - √(2*h*t)) / q := by
  unfold exponentError
  dsimp only
  rw [div_eq_div_iff (by positivity) hq.ne',mul_comm (_ - _) (_ + _),← sq_sub_sq,
    sq_sqrt hr, sq_sqrt (by positivity)]
  ring

theorem exponentError_zero (h t : ℝ) (x : V) :
    exponentError h t 0 x = (t*x 0 + h*x 1 - h*t^2*x 3/2) / √(2*h*t) := by
  simp only [exponentError,zero_mul,add_zero,sub_zero,show h*(2*t) = 2*h*t by ring]
  rw [← two_mul,div_mul_eq_div_div]
  ring

/-- The first three coordinates are scaled delta, alpha and beta on
the finite branch. Location and exponent errors apply on both branches. -/
noncomputable def physical (h t ε q : ℝ) (x : V) (b : ℝ) : Out :=
  if 1/2 < b then
    (√((h+q*x 0)*x 3),(x 3)⁻¹,ε*((x 3)⁻¹ - q*(t+q*x 1)),ε*x 2,exponentError h t q x)
  else (0,0,0,ε*x 2,exponentError h t q x)

theorem physical_finite (h t ε : ℝ) {q : ℝ} (hq : 0 < q) (x : V) :
    physical h t ε q x 1 =
      (√((h+q*x 0)*(q*x 3))/√q,q*(q*x 3)⁻¹,q*(ε*((q*x 3)⁻¹-(t+q*x 1))),
        ε*(q*x 2)/q,exponentError h t q x) := by
  have hs : √((h+q*x 0)*(q*x 3))/√q = √((h+q*x 0)*x 3) := by
    rw [show (h+q*x 0)*(q*x 3) = q*((h+q*x 0)*x 3) by ring,sqrt_mul hq.le]
    field_simp
  simp only [physical,ite_eq_left (by norm_num : (1:ℝ)/2 < 1),hs,mul_inv_rev,Prod.mk.injEq]
  refine ⟨trivial,?_,?_,?_,trivial⟩ <;> field_simp

theorem physical_zero (h t ε : ℝ) (x : V) :
    physical h t ε 0 x 1 =
      (√(h * x 3), (x 3)⁻¹, ε * (x 3)⁻¹, ε * x 2,
        (t * x 0 + h * x 1 - h * t ^ 2 * x 3 / 2) / √(2 * h * t)) := by
  simp only [physical,ite_eq_left (by norm_num : (1:ℝ)/2 < 1),zero_mul,add_zero,sub_zero,
    exponentError_zero]

private noncomputable def transport (h t ε : ℝ) (w : Input) : Out × ℝ :=
  (physical h t ε w.2 w.1.1 w.1.2,w.1.2)

private theorem transport_measurable (h t ε : ℝ) : Measurable (transport h t ε) := by
  unfold transport physical exponentError
  apply Measurable.prodMk _ measurable_fst.snd
  apply Measurable.ite (measurableSet_lt measurable_const measurable_fst.snd) <;> fun_prop

private theorem transport_continuous (hh : 0 < h) (ht : 0 < t) (ε : ℝ) (x : V) (b : ℝ)
    (hb : b = 0 ∨ b = 1 ∧ 0 < x 3) : ContinuousAt (transport h t ε) ((x,b),0) := by
  have he : ContinuousAt (fun w : Input ↦ exponentError h t w.2 w.1.1) ((x,b),0) := by
    unfold exponentError
    dsimp only
    fun_prop (disch := positivity)
  have hB : ContinuousAt (fun w : Input ↦ w.1.2) ((x,b),0) := continuousAt_fst.snd
  unfold transport physical
  apply ContinuousAt.prodMk _ hB
  rcases hb with rfl | ⟨rfl,hx⟩
  · have hc : ContinuousAt (fun w : Input ↦ ((0 : ℝ),(0 : ℝ),(0 : ℝ),ε*w.1.1 2,
        exponentError h t w.2 w.1.1)) ((x,0),0) := by fun_prop
    apply hc.congr
    filter_upwards [hB.eventually (gt_mem_nhds (by norm_num : (0:ℝ) < 1/2))] with w hw
    exact (ite_eq_right hw.not_gt).symm
  · have hc : ContinuousAt (fun w : Input ↦ (√((h+w.2*w.1.1 0)*w.1.1 3),(w.1.1 3)⁻¹,
        ε*((w.1.1 3)⁻¹-w.2*(t+w.2*w.1.1 1)),ε*w.1.1 2,exponentError h t w.2 w.1.1))
        ((x,1),0) := by fun_prop (disch := exact hx.ne')
    apply hc.congr
    filter_upwards [hB.eventually (lt_mem_nhds (by norm_num : (1:ℝ)/2 < 1))] with w hw
    exact (ite_eq_left hw).symm

open Classical in
def PhysicalLimit (_s : IIDSample P (law h t)) (A : ℕ → Ω → Prop) (X : ℕ → Ω → V)
    (ε : ℝ) : Prop :=
  TendstoInDistribution (fun n ω ↦ let b := if A n ω then (1 : ℝ) else 0
    (physical h t ε (√(n:ℝ))⁻¹ (X n ω) b,b)) atTop
    (fun z ↦ let b := if 0 < inward (information h t) 3 z then (1 : ℝ) else 0
      (physical h t ε 0 (fit (information h t) 3 z) b,b))
    (fun _ ↦ P) (multivariateGaussian 0 (information h t))

theorem Limit.coefficients (hl : Limit s A X) (hh : 0 < h) (ht : 0 < t) (ε : ℝ) :
    PhysicalLimit s A X ε := by
  have hs : Tendsto (fun n : ℕ ↦ (√(n:ℝ))⁻¹) atTop (𝓝 0) :=
    (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  have hq : TendstoInMeasure P (fun n : ℕ ↦ fun _ ↦ (√(n:ℝ))⁻¹) atTop (fun _ ↦ 0) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦ hs)
  unfold Limit at hl
  have hj := hl.continuous_comp (continuous_snd.fst.prodMk continuous_snd.snd.snd)
  have hp := hj.prodMk_of_tendstoInMeasure_const _ _ _ hq (fun _ ↦ aemeasurable_const)
  apply hp.comp_of_ae_continuousAt_eval (transport_measurable h t ε)
  apply ae_of_all
  intro z
  refine transport_continuous hh ht ε (fit (information h t) 3 z)
    (if 0 < inward (information h t) 3 z then 1 else 0) ?_
  split
  · exact Or.inr ⟨rfl,(NIGNoiseDecision.finite_iff (scoreMoments hh ht).posDef 3 z).mpr
      (by assumption)⟩
  · exact Or.inl rfl

theorem Limit.ordinary_coefficients (hl : Limit s A X) (hh : 0 < h) (ht : 0 < t) (ε : ℝ)
    (f : BoundedContinuousFunction (ℝ × ℝ × ℝ × ℝ × ℝ) ℝ) :
    let J := information h t
    let Q := multivariateGaussian 0 J
    let B := {z | 0 < inward J 3 z}
    Tendsto (fun n ↦ (∫ ω in {ω | A n ω}, f (physical h t ε (√(n:ℝ))⁻¹ (X n ω) 1) ∂P)
      / P.real {ω | A n ω}) atTop
      (𝓝 ((∫ z in B, f (physical h t ε 0 (fit J 3 z) 1) ∂Q) / Q.real B)) := by
  classical
  intro J Q B
  have hlim := hl.coefficients hh ht ε
  unfold PhysicalLimit at hlim
  have hb : MeasurableSet B :=
    measurableSet_lt measurable_const (NIGNoiseDecision.continuous_inward J 3).measurable
  have hp : Q B = 1/2 := (NIGNoiseDecision.signs s (scoreMoments hh ht) 3).2
  let k : BoundedContinuousFunction (Out × ℝ) ℝ := f.compContinuous ⟨Prod.fst,continuous_fst⟩
  have hc := BinaryDecision.conditional₀ hlim (fun n ↦ {ω | A n ω}) B Prod.snd continuous_snd
    (by intro n ω; by_cases h : A n ω <;> simp [h])
    (by intro z; by_cases h : 0 < inward J 3 z <;> simp [B,J] at h ⊢ <;> simp [h])
    hl.nullMeasurable hb.nullMeasurableSet
    (by rw [hp]; exact ENNReal.div_pos_iff.mpr ⟨one_ne_zero, by simp⟩) k
  have he (n : ℕ) :
      (∫ ω in {ω | A n ω}, k (physical h t ε (√(n:ℝ))⁻¹ (X n ω) (if A n ω then 1 else 0),
        if A n ω then 1 else 0) ∂P) =
      (∫ ω in {ω | A n ω}, f (physical h t ε (√(n:ℝ))⁻¹ (X n ω) 1) ∂P) := by
    apply integral_congr_ae
    filter_upwards [ae_restrict_mem₀ (hl.nullMeasurable n)] with ω hω
    rw [ite_eq_left (show A n ω from hω)]
    rfl
  have hz :
      (∫ z in B, k (physical h t ε 0 (fit J 3 z) (if 0 < inward J 3 z then 1 else 0),
        if 0 < inward J 3 z then 1 else 0) ∂Q) =
      (∫ z in B, f (physical h t ε 0 (fit J 3 z) 1) ∂Q) := by
    apply setIntegral_congr_fun hb
    intro z hz
    dsimp only
    rw [ite_eq_left (show 0 < inward J 3 z from hz)]
    rfl
  rw [← hz]
  exact hc.congr fun n ↦ congrArg (· / P.real {ω | A n ω}) (he n)

end Asymptotics.NIGIGSelect
