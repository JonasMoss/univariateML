module

public import Asymptotics.Families.NIGLevyScoreInverse
public import Asymptotics.Basic.ScoreCovariance
import Mathlib.Tactic

set_option linter.style.header false

/-! # Gaussian scores for the Lévy corner of NIG

With distance measured in the true orientation, the regular score
has three coordinates, shape, threshold and inward noise. Every
projection is a cubic in the reciprocal observation. The first three
reciprocal moments center it and the sixth gives square integrability.
Independence of the Laurent monomials gives positive information.

## Deviations

The tempering coordinate has a different scale and is excluded from
this score. This result concerns the score law, before maximization.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped InnerProductSpace ENNReal

namespace Asymptotics.NIGLevyScore
open NIGContinuationIGLaw NIGContinuationIGInformation NIGContinuationIGMgf
open UnivariateML.NIGFaces

abbrev V := EuclideanSpace ℝ (Fin 3)

noncomputable def score (h x : ℝ) : V :=
  WithLp.toLp 2 ![shapeScore h 0 x, locationScore h 0 x, noiseScore h 0 x]

noncomputable def information (h : ℝ) := scoreCovariance (law h 0) (score h)

theorem score_measurable (h : ℝ) : Measurable (score h) := by
  unfold score
  apply (WithLp.measurable_toLp 2 (Fin 3 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i <;> dsimp [shapeScore,locationScore,noiseScore] <;> fun_prop

theorem projection_eq (h x : ℝ) (v : V) :
    ⟪score h x, v⟫_ℝ =
      v 0*shapeScore h 0 x + v 1*locationScore h 0 x + v 2*noiseScore h 0 x := by
  simp [score,PiLp.inner_apply,Fin.sum_univ_three]

theorem projection_poly (h x : ℝ) (v : V) :
    ⟪score h x, v⟫_ℝ = v 0/(2*h) + (-v 0/2+3*v 1/2+3*v 2/8)*x⁻¹ +
      (-v 1*h/2-3*v 2*h/4)*(x⁻¹)^2 + (v 2*h^2/8)*(x⁻¹)^3 := by
  rw [projection_eq]
  simp only [shapeScore,locationScore,noiseScore,zero_pow (by decide : 2 ≠ 0),
    mul_zero,zero_div,add_zero,sub_zero]
  ring

variable {h : ℝ}

theorem projected_memLp (hh : 0 < h) (v : V) :
    MemLp (fun x ↦ ⟪score h x, v⟫_ℝ) 2 (law h 0) := by
  let _ := NIGLevyLaw.probability hh
  have hi (n : ℕ) : MemLp (fun x : ℝ ↦ (x⁻¹)^n) 2 (law h 0) := by
    apply (memLp_two_iff_integrable_sq (by fun_prop)).2
    simpa only [←pow_mul] using inverse_integrable hh (n*2)
  have h1 : MemLp (fun x : ℝ ↦ x⁻¹) 2 (law h 0) := by simpa using hi 1
  simp_rw [projection_poly]
  exact (((memLp_const _).add (h1.const_mul _)).add ((hi 2).const_mul _)).add ((hi 3).const_mul _)

theorem projected_mean (hh : 0 < h) (v : V) :
    (∫ x, ⟪score h x, v⟫_ℝ ∂law h 0) = 0 := by
  let _ := NIGLevyLaw.probability hh
  let A := v 0/(2*h)
  let B := -v 0/2+3*v 1/2+3*v 2/8
  let C := -v 1*h/2-3*v 2*h/4
  let D := v 2*h^2/8
  have i1 : Integrable (fun x : ℝ ↦ x⁻¹) (law h 0) := by simpa using inverse_integrable hh 1
  have e1 := inverse_moment hh 1
  have e2 := inverse_moment hh 2
  have e3 := inverse_moment hh 3
  norm_num [momentPoly] at e1 e2 e3
  simp only [←inv_pow] at e2 e3
  have i0 : Integrable (fun _ : ℝ ↦ A) (law h 0) := integrable_const _
  have e := integral_add ((i0.add (i1.const_mul B)).add ((inverse_integrable hh 2).const_mul C))
    ((inverse_integrable hh 3).const_mul D)
  have e' := integral_add (i0.add (i1.const_mul B)) ((inverse_integrable hh 2).const_mul C)
  simp only [Pi.add_apply] at e e'
  simp_rw [projection_poly]
  rw [e,e',integral_add i0 (i1.const_mul B),integral_const_mul,integral_const_mul,
    integral_const_mul,integral_const,e1,e2,e3]
  simp only [probReal_univ,one_smul,A,B,C,D]
  field_simp
  ring

theorem projected_rank (hh : 0 < h) (v : V)
    (hae : ∀ᵐ x ∂law h 0, ⟪score h x, v⟫_ℝ = 0) : v = 0 := by
  let f (x : ℝ) := ⟪score h x, v⟫_ℝ
  unfold law at hae
  have hd := (NIGDistinctEscape.igDensity_continuous hh le_rfl).measurable
  rw [ae_withDensity_iff hd.ennreal_ofReal] at hae
  have hvol : f =ᵐ[volume.restrict (Ioi (0 : ℝ))] fun _ ↦ 0 := by
    rw [Filter.EventuallyEq,ae_restrict_iff' measurableSet_Ioi]
    filter_upwards [hae] with x hx hxpos
    apply hx
    have hxpos' : 0 < x := hxpos
    rw [igDensity,ite_eq_left hxpos',ENNReal.ofReal_ne_zero_iff]
    positivity
  have hc : ContinuousOn f (Ioi 0) := by
    intro x hx
    have hx' : 0 < x := hx
    apply ContinuousAt.continuousWithinAt
    unfold f
    simp_rw [projection_poly]
    fun_prop (disch := positivity)
  have he := Measure.eqOn_open_of_ae_eq hvol isOpen_Ioi hc continuous_const.continuousOn
  obtain ⟨ha,_,hb,hc⟩ := score_independent_mod_constant (a := v 0) (b := 0) (c := v 1)
    (d := v 2) (t := 0) (C := 0) hh (fun x hx ↦ by
      simpa only [f,projection_eq,zero_mul,add_zero] using he hx)
  ext i
  fin_cases i <;> assumption

theorem scoreMoments (hh : 0 < h) : ScoreMoments (law h 0) (score h) (information h) := by
  let _ := NIGLevyLaw.probability hh
  exact ScoreMoments.of_projections (score_measurable h) (projected_memLp hh)
    (projected_mean hh) (projected_rank hh)

end Asymptotics.NIGLevyScore
