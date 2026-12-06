module

public import Asymptotics.Families.NIGContinuationIGLaw
public import Asymptotics.Families.NIGContinuationSupportConfine
public import Asymptotics.Families.NIGContinuationIGInformation

set_option linter.style.header false

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
open scoped ENNReal
open Asymptotics.NIGDistinctEscape Asymptotics.NIGBoundaryConfinement
open Asymptotics.NIGContinuationIGLaw Asymptotics.NIGContinuationIGInformation
open UnivariateML.NIGFaces UnivariateML.NIG2Escape

namespace Asymptotics.NIGContinuationIGConfinement

/-- Actual positive-rate IG truth has block-Wald exclusion even though
its support is only a half-line. -/
theorem ig_exclusion {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {h t : ℝ} (hh : 0<h) (ht : 0<t)
    (sample : IIDSample P (law h t)) {A : Set TraceSpace} (hA : IsCompact A)
    (hsep : ∀ z∈A, ∃ r : ℚ, z.2 r ≠ (igDensity h t r : EReal)) :
    ∃ δ>0, Excludes P (meanGap sample (boundaryLog (igDensity h t)) none)
      {q : Option Param | ∃ p∈feasible, q=some p ∧ traceEmbed p∈A} δ := by
  obtain ⟨K,hK⟩ := density_bounded hh ht
  exact Asymptotics.NIGContinuationSupportConfine.support_compact_exclusion
    (igDensity_continuous hh ht.le) (density_nonneg h t)
    (density_mass hh ht) hK (log_integrable hh ht) sample hA hsep

noncomputable def projection (h t a b c d x : ℝ) :=
  a*shapeScore h t x+b*rateScore h t x+c*locationScore h t x+d*noiseScore h t x

theorem projection_memLp {h t : ℝ} (hh : 0<h) (ht : 0<t) (a b c d : ℝ) :
    MemLp (projection h t a b c d) 2 (law h t) := by
  letI : IsProbabilityMeasure (law h t) :=
    ⟨by rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,density_mass hh ht]⟩
  have hp (k : ℕ) : MemLp (fun x : ℝ ↦ x^k) 2 (law h t) := by
    apply (memLp_two_iff_integrable_sq (by fun_prop)).2
    simpa only [←pow_mul] using power_integrable hh ht (k*2)
  have hi (k : ℕ) : MemLp (fun x : ℝ ↦ (x⁻¹)^k) 2 (law h t) := by
    apply (memLp_two_iff_integrable_sq (by fun_prop)).2
    simpa only [←pow_mul] using inverse_power_integrable hh ht (k*2)
  let A := a*(1/(2*h)+t/sqrt (2*h*t))+b*(h/sqrt (2*h*t))+c*t-
    d*(h*t^2/(2*sqrt (2*h*t)))
  have hA : MemLp (fun _ : ℝ ↦ A) 2 (law h t) := memLp_const A
  have H := MemLp.add (MemLp.add (MemLp.add (MemLp.add hA ((hp 1).const_mul (-b)))
    ((hi 1).const_mul (-a/2+3*c/2+3*d/8)))
    ((hi 2).const_mul (-c*h/2-3*d*h/4))) ((hi 3).const_mul (d*h^2/8))
  refine (memLp_congr_ae ?_).mp H
  filter_upwards with x
  unfold projection shapeScore rateScore locationScore noiseScore
  dsimp [A]
  ring

/-- Positive definite covariance in the genuine four IG-face score
directions, without assuming that score means vanish. -/
theorem projection_variance_pos {h t : ℝ} (hh : 0<h) (ht : 0<t) (a b c d : ℝ)
    (hne : ¬ (a=0 ∧ b=0 ∧ c=0 ∧ d=0)) :
    0<variance (projection h t a b c d) (law h t) := by
  letI : IsProbabilityMeasure (law h t) :=
    ⟨by rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,density_mass hh ht]⟩
  let f := projection h t a b c d
  have hm := projection_memLp hh ht a b c d
  have hnt : evariance f (law h t)≠∞ := hm.evariance_ne_top
  change 0<(evariance f (law h t)).toReal
  apply ENNReal.toReal_pos (fun hzero ↦ ?_) hnt
  have hae := (evariance_eq_zero_iff hm.aemeasurable).mp hzero
  change ∀ᵐ x ∂law h t, f x=(∫ x,f x ∂law h t) at hae
  unfold law at hae
  rw [ae_withDensity_iff (igDensity_continuous hh ht.le).measurable.ennreal_ofReal] at hae
  have hvol : f =ᵐ[volume.restrict (Ioi (0:ℝ))] fun _ ↦ ∫ x,f x ∂law h t := by
    rw [Filter.EventuallyEq,ae_restrict_iff' measurableSet_Ioi]
    filter_upwards [hae] with x hx hxpos
    apply hx
    have hxpos' : 0<x := hxpos
    rw [igDensity,ite_eq_left hxpos',ENNReal.ofReal_ne_zero_iff]
    positivity
  have hc : ContinuousOn f (Ioi 0) := by
    intro x hx
    have hx' : 0<x := hx
    apply ContinuousAt.continuousWithinAt
    unfold f projection shapeScore rateScore locationScore noiseScore
    fun_prop (disch := positivity)
  have he := Measure.eqOn_open_of_ae_eq hvol isOpen_Ioi hc continuous_const.continuousOn
  apply hne
  exact score_independent_mod_constant hh (fun y hy ↦ he hy)

#print axioms projection_variance_pos
#print axioms ig_exclusion
#print axioms projection_memLp
end Asymptotics.NIGContinuationIGConfinement
end
