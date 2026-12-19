module

public import Asymptotics.ExpFamily.Families.Gamma
public import Asymptotics.ExpFamily.Coordinates
public import Asymptotics.ExpFamily.DataTransform
import all Asymptotics.ExpFamily.Families.Gamma
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false

/-! # Nakagami maximum likelihood in shape and mean-square scale -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped Matrix

namespace Asymptotics.ExpFamily.Naka

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

private noncomputable def signedSquare (x : ℝ) : ℝ := x * |x|

private noncomputable def signedSqrt (x : ℝ) : ℝ :=
  if 0 ≤ x then Real.sqrt x else -Real.sqrt (-x)

/-- Signed square root extends the square-root data change to a Borel equivalence. -/
noncomputable def observationEquiv : ℝ ≃ᵐ ℝ where
  toFun := signedSqrt
  invFun := signedSquare
  left_inv x := by
    rcases le_or_gt 0 x with h | h
    · rw [signedSquare, signedSqrt, ite_eq_left h, abs_of_nonneg (Real.sqrt_nonneg _),
        ← pow_two, Real.sq_sqrt h]
    · rw [signedSquare, signedSqrt, ite_eq_right h.not_ge, abs_neg,
        abs_of_nonneg (Real.sqrt_nonneg _), neg_mul, ← pow_two,
        Real.sq_sqrt (neg_nonneg.mpr h.le), neg_neg]
  right_inv x := by
    unfold signedSquare
    rcases le_or_gt 0 x with h | h
    · rw [abs_of_nonneg h, signedSqrt, ite_eq_left (mul_nonneg h h), ← pow_two, Real.sqrt_sq h]
    · have hn := not_le.mpr (mul_neg_of_neg_of_pos h (neg_pos.mpr h))
      rw [abs_of_neg h, signedSqrt, ite_eq_right hn,
        show -(x * -x) = (-x)^2 by ring, Real.sqrt_sq (neg_nonneg.mpr h.le), neg_neg]
  measurable_toFun := by
    change Measurable signedSqrt
    unfold signedSqrt
    exact Measurable.ite (measurableSet_le measurable_const measurable_id)
      (by fun_prop) (by fun_prop)
  measurable_invFun := by
    change Measurable signedSquare
    unfold signedSquare
    fun_prop

@[expose] def domain : Set V := {q | 0 < q 0 ∧ 0 < q 1}

/-- Interchanges the gamma rate and the Nakagami mean square. -/
noncomputable def convertRateScale (q : V) : V := !₂[q 0, q 0 / q 1]

private theorem map_mem {q : V} (hq : q ∈ domain) : convertRateScale q ∈ domain :=
  ⟨hq.1, div_pos hq.1 hq.2⟩

private theorem rightInverse {q : V} (hq : q ∈ domain) :
    convertRateScale (convertRateScale q) = q := by
  ext i
  fin_cases i
  · rfl
  · change q 0 / (q 0 / q 1) = q 1
    have ha := hq.1.ne'
    have hb := hq.2.ne'
    field_simp

private theorem measurable_convert : Measurable convertRateScale := by
  apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i
  · exact (EuclideanSpace.proj 0).continuous.measurable
  · exact (EuclideanSpace.proj 0).continuous.measurable.div
      (EuclideanSpace.proj 1).continuous.measurable

noncomputable def jacobian (q : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![1, 0; (q 1)⁻¹, -(q 0) / (q 1)^2]

private theorem derivative {q : V} (hq : q ∈ domain) :
    HasFDerivAt convertRateScale (op (jacobian q)) q := by
  let pr := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
  rw [← hasFDerivWithinAt_univ, hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    convert (pr 0).hasFDerivAt (x := q) using 1
    · rfl
    ext z : 1
    change (op (jacobian q) z) 0 = _
    rw [show (op (jacobian q) z) 0 =
      (jacobian q *ᵥ z.ofLp) 0 from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [jacobian, pr, Matrix.mulVec, dotProduct, Fin.sum_univ_two]
  · apply HasFDerivAt.hasFDerivWithinAt
    have h := ((pr 0).hasFDerivAt (x := q)).mul
      ((hasDerivAt_inv hq.2.ne').comp_hasFDerivAt q (pr 1).hasFDerivAt)
    change HasFDerivAt (fun z : V ↦ z 0 / z 1) ((pr 1).comp (op (jacobian q))) q
    simp_rw [div_eq_mul_inv]
    convert h using 1
    · rfl
    ext z : 1
    change (op (jacobian q) z) 1 = _
    rw [show (op (jacobian q) z) 1 =
      (jacobian q *ᵥ z.ofLp) 1 from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [jacobian, pr, Matrix.mulVec, dotProduct, Fin.sum_univ_two]
    field_simp [hq.2.ne']
    ring

private theorem jacobian_unit {q : V} (hq : q ∈ domain) : IsUnit (jacobian q) := by
  rw [jacobian, Matrix.isUnit_iff_isUnit_det, Matrix.det_fin_two]
  simp [hq.1.ne', hq.2.ne']

noncomputable def information (r : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  Matrix.diagonal ![deriv UnivariateML.Gamma.digamma (r 0) - (r 0)⁻¹, r 0 / (r 1)^2]

theorem information_eq {q : V} (hq : q ∈ domain) :
    Reparam.targetInformation (jacobian q) (Gamma.model.information q) =
      information (convertRateScale q) := by
  let B : Matrix (Fin 2) (Fin 2) ℝ := !![1, 0; q 1 / q 0, -(q 1)^2 / q 0]
  have ha := hq.1.ne'
  have hb := hq.2.ne'
  have hinv : (jacobian q)⁻¹ = B := by
    apply Matrix.inv_eq_left_inv
    ext i j
    fin_cases i <;> fin_cases j <;>
      simp [B, jacobian, Matrix.mul_apply, Fin.sum_univ_two]
    all_goals field_simp
    ring
  rw [Reparam.targetInformation, hinv, Gamma.information_eq hq, information]
  ext i j
  fin_cases i <;> fin_cases j <;>
    simp [B, Asymptotics.Gamma.information, Matrix.mul_apply, Fin.sum_univ_two,
      show convertRateScale q 0 = q 0 from rfl,
      show convertRateScale q 1 = q 0 / q 1 from rfl]
  all_goals field_simp
  all_goals try solve | simp
  ring

noncomputable def law (r : V) : Measure ℝ :=
  (Gamma.model.law (convertRateScale r)).map observationEquiv

@[expose] noncomputable def logDensity (x : ℝ) (r : V) : ℝ :=
  Asymptotics.Gamma.logDensity (observationEquiv.symm x) (convertRateScale r) +
    (Real.log 2 + Real.log x)

/-- Both shape m and mean-square scale Omega are free. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ domain) (sample : IIDSample P (law r)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (information r) := by
  have hK (x : ℝ) (t : V) (_ : t ∈ domain) :
      Asymptotics.Gamma.logDensity (observationEquiv.symm x) (convertRateScale t) =
        logDensity x t + -(Real.log 2 + Real.log (observationEquiv (observationEquiv.symm x))) := by
    rw [observationEquiv.apply_symm_apply, logDensity, add_neg_cancel_right]
  have hmaxG := (sample.maximizesInProbability_mapObservations_iff observationEquiv.symm
    (K := fun x t ↦ Asymptotics.Gamma.logDensity x (convertRateScale t))
    (c := fun x ↦ -(Real.log 2 + Real.log (observationEquiv x))) hK m).mpr hmax
  let q := convertRateScale r
  have hq : q ∈ domain := map_mem hr
  have hν : (law r).map observationEquiv.symm = Gamma.model.law q := by
    rw [law, Measure.map_map observationEquiv.symm.measurable observationEquiv.measurable]
    simp [q]
  have hlimit {ν : Measure ℝ} (h : ν = Gamma.model.law q)
      (s : IIDSample P ν)
      (hm : MaximizesInProbability s (fun x t ↦
        Asymptotics.Gamma.logDensity x (convertRateScale t)) domain m) :
      Consistent P m.estimate r ∧ Efficient P m.estimate r (information r) := by
    subst ν
    have hn : Gamma.model.MinimalAt q := by
      change (Gamma.model.information q).PosDef
      rw [Gamma.information_eq hq]
      exact Asymptotics.Gamma.information_posDef hq
    have hl (n : ℕ) : ∀ᵐ ω ∂P, ∃ c : ℝ, EqOn
        (sampleLogLikelihood s (fun x t ↦ Asymptotics.Gamma.logDensity x (convertRateScale t))
          n ω ∘ convertRateScale)
        (fun p ↦ sampleLogLikelihood s Gamma.model.logDensity n ω p + c) Gamma.model.domain := by
      apply ae_of_all
      intro ω
      refine ⟨∑ i ∈ Finset.range n, -Real.log (s.obs i ω), ?_⟩
      intro p hp
      change (∑ i ∈ Finset.range n,
        Asymptotics.Gamma.logDensity (s.obs i ω) (convertRateScale (convertRateScale p))) = _
      rw [rightInverse hp]
      simp only [sampleLogLikelihood]
      rw [← Finset.sum_add_distrib]
      exact Finset.sum_congr rfl fun i _ ↦ Gamma.logDensity_eq (s.obs i ω) p
    have he := Gamma.model.mle_limit_reparam (p := q) hq hn s
      (fun _ hp ↦ map_mem hp) (fun _ hp ↦ map_mem hp) (fun _ hp ↦ rightInverse hp)
      measurable_convert measurable_convert (jacobian_unit hq) (derivative hq) hl m hm
    rw [information_eq hq, rightInverse hr] at he
    exact he
  exact hlimit hν _ hmaxG

end Asymptotics.ExpFamily.Naka

end
