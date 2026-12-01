module

public import Asymptotics.LocScale.Model
public import Asymptotics.ExpFamily.DataTransform
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.LinearAlgebra.Matrix.Notation
import Mathlib.Tactic.FinCases

set_option linter.style.header false

/-! # Log-location-scale likelihoods -/

public section

open Set MeasureTheory Filter Topology
open scoped ENNReal Matrix

namespace Asymptotics.LogLocScale

local notation "V" => EuclideanSpace ℝ (Fin 2)

/-- The positive observation space. -/
@[expose] def Positive := Ioi (0 : ℝ)

/-- Reflection on the log scale exchanges maximum and minimum base families. -/
@[expose] def sign (reflected : Bool) : ℝ := if reflected then -1 else 1

theorem sign_sq (reflected : Bool) : sign reflected * sign reflected = 1 := by
  cases reflected <;> norm_num [sign]

/-- The exponential observation map, optionally preceded by reflection. -/
@[expose] noncomputable def dataEquiv (reflected : Bool) : ℝ ≃ᵐ Positive :=
  if reflected then (Homeomorph.neg ℝ).toMeasurableEquiv.trans
    Real.expOrderIso.toHomeomorph.toMeasurableEquiv
  else Real.expOrderIso.toHomeomorph.toMeasurableEquiv

theorem coe_dataEquiv (reflected : Bool) (x : ℝ) :
    (dataEquiv reflected x : ℝ) = Real.exp (sign reflected * x) := by
  cases reflected <;> simp [dataEquiv, sign] <;> rfl

theorem symm_dataEquiv (reflected : Bool) (y : Positive) :
    (dataEquiv reflected).symm y = sign reflected * Real.log (y : ℝ) := by
  have h := coe_dataEquiv reflected ((dataEquiv reflected).symm y)
  rw [MeasurableEquiv.apply_symm_apply] at h
  rw [h, Real.log_exp, ← mul_assoc, sign_sq, one_mul]

/-- The law induced by exponentiating a location-scale observation. -/
@[expose] noncomputable def law (g : ℝ → ℝ) (reflected : Bool) (p : V) : Measure Positive :=
  (LocScale.law g p).map (dataEquiv reflected)

/-- The Jacobian of the inverse observation map contributes `-log y`. -/
@[expose] noncomputable def logDensity (g : ℝ → ℝ) (reflected : Bool) (y : Positive) (p : V) : ℝ :=
  LocScale.logDensity g ((dataEquiv reflected).symm y) p - Real.log (y : ℝ)

/-- The transformed law has the induced density against restricted Lebesgue measure. -/
theorem law_map_coe_eq_withDensity (g : ℝ → ℝ) (reflected : Bool) (p : V) :
    (law g reflected p).map (fun y : Positive ↦ (y : ℝ)) =
      (volume.restrict (Ioi (0 : ℝ))).withDensity
        (fun y ↦ ENNReal.ofReal (Real.exp
          (LocScale.logDensity g (sign reflected * Real.log y) p - Real.log y))) := by
  let e (x : ℝ) := Real.exp (sign reflected * x)
  have he : e = (fun y : Positive ↦ (y : ℝ)) ∘ dataEquiv reflected :=
    funext fun x ↦ (coe_dataEquiv reflected x).symm
  rw [law, Measure.map_map measurable_subtype_coe (dataEquiv reflected).measurable, ← he]
  have hed (x : ℝ) : HasDerivAt e (sign reflected * e x) x := by
    have h : HasDerivAt e (e x * sign reflected) x := by
      simpa only [e, id_eq, mul_one] using ((hasDerivAt_id x).const_mul (sign reflected)).exp
    rwa [mul_comm] at h
  have hem : Measurable e := Real.measurable_exp.comp (measurable_const.mul measurable_id)
  have her : range e = Ioi (0 : ℝ) := by
    ext y
    constructor
    · rintro ⟨x, rfl⟩
      exact Real.exp_pos _
    · intro hy
      exact ⟨(dataEquiv reflected).symm ⟨y, hy⟩, by
        rw [he, Function.comp_apply, MeasurableEquiv.apply_symm_apply]⟩
  have hei : Function.Injective e := by
    intro x y h
    rw [he] at h
    exact (dataEquiv reflected).injective (Subtype.ext h)
  apply Measure.ext
  intro s hs
  let t := e ⁻¹' s
  have ht : MeasurableSet t := hem hs
  rw [Measure.map_apply hem hs, LocScale.law, withDensity_apply _ ht, withDensity_apply _ hs,
    Measure.restrict_restrict hs]
  have hset : e '' t = s ∩ Ioi (0 : ℝ) := by
    rw [image_preimage_eq_inter_range, her]
  rw [← hset, lintegral_image_eq_lintegral_abs_deriv_mul ht
    (fun x _ ↦ (hed x).hasDerivWithinAt) hei.injOn]
  apply lintegral_congr
  intro x
  have habs : |sign reflected| = 1 := by cases reflected <;> norm_num [sign]
  have hp : 0 < e x := Real.exp_pos _
  rw [abs_mul, habs, abs_of_pos hp, one_mul, ← ENNReal.ofReal_mul hp.le, ← Real.exp_add]
  dsimp only [e]
  rw [Real.log_exp, ← mul_assoc, sign_sq, one_mul]
  congr 2
  ring

/-- Changing the observations adds a parameter-independent likelihood term.
The limit in the latent location and scale is preserved. -/
theorem mle_limit_of_source {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {g : ℝ → ℝ} {p : V} (reflected : Bool)
    (hsource : ∀ (s : IIDSample P (LocScale.law g p)) (m : EstimatorSequence Ω V),
      MaximizesInProbability s (LocScale.logDensity g) LocScale.domain m →
      Consistent P m.estimate p ∧ Efficient P m.estimate p (LocScale.information g p))
    (sample : IIDSample P (law g reflected p)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample (logDensity g reflected) LocScale.domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (LocScale.information g p) := by
  let e := dataEquiv reflected
  have hK (y : Positive) (θ : V) (_ : θ ∈ LocScale.domain) :
      LocScale.logDensity g (e.symm y) θ =
        logDensity g reflected y θ + Real.log (y : ℝ) := by
    exact (sub_add_cancel _ _).symm
  have hmaxL := (sample.maximizesInProbability_mapObservations_iff e.symm
    (K := LocScale.logDensity g) (c := fun x ↦ Real.log (e x : ℝ)) (by
      intro y θ hθ
      rw [MeasurableEquiv.apply_symm_apply]
      exact hK y θ hθ) m).mpr hmax
  have hν : (law g reflected p).map e.symm = LocScale.law g p := by
    rw [law, Measure.map_map e.symm.measurable e.measurable]
    simp [e]
  have hlimit {ν : Measure ℝ} (h : ν = LocScale.law g p) (s : IIDSample P ν)
      (hm : MaximizesInProbability s (LocScale.logDensity g) LocScale.domain m) :
      Consistent P m.estimate p ∧ Efficient P m.estimate p (LocScale.information g p) := by
    subst ν
    exact hsource s m hm
  exact hlimit hν _ hmaxL

/-! ## Shape and physical scale -/

local notation "coord" => PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

/-- Shape and physical scale are both strictly positive. -/
@[expose] def shapeScaleDomain : Set V := {r | 0 < r 0 ∧ 0 < r 1}

private noncomputable def reportInterior (reflected : Bool) (p : V) : V :=
  !₂[(p 1)⁻¹, Real.exp (sign reflected * p 0)]

/-- The total extension gives the chart a right inverse on failed fits as well. -/
noncomputable def toReported (reflected : Bool) (p : V) : V :=
  if 0 < p 1 then reportInterior reflected p
  else if 0 < p 0 then !₂[p 1, Real.log (p 0)] else !₂[-p 0, p 1]

/-- Convert shape and physical scale to latent location and scale. -/
@[expose] noncomputable def toLatent (reflected : Bool) (r : V) : V :=
  if 0 < r 0 then
    if 0 < r 1 then !₂[sign reflected * Real.log (r 1), (r 0)⁻¹] else !₂[-r 0, r 1]
  else !₂[Real.exp (r 1), r 0]

theorem toLatent_mem (reflected : Bool) (r : V) :
    toLatent reflected r ∈ LocScale.domain ↔ r ∈ shapeScaleDomain := by
  by_cases h₀ : 0 < r 0
  · by_cases h₁ : 0 < r 1 <;> simp [toLatent, h₀, h₁, LocScale.domain, shapeScaleDomain]
  · simp [toLatent, h₀, LocScale.domain, shapeScaleDomain]

theorem toReported_toLatent (reflected : Bool) (r : V) :
    toReported reflected (toLatent reflected r) = r := by
  by_cases h₀ : 0 < r 0
  · by_cases h₁ : 0 < r 1
    · ext i
      fin_cases i
      · simp [toLatent, toReported, h₀, h₁, reportInterior]
      · simp [toLatent, toReported, h₀, h₁, reportInterior, ← mul_assoc, sign_sq, Real.exp_log h₁]
    · ext i; fin_cases i <;> simp [toLatent, toReported, h₀, h₁, not_lt.mpr h₀.le]
  · ext i; fin_cases i <;> simp [toLatent, toReported, h₀, Real.exp_pos]

private theorem toLatent_toReported {p : V} (hp : p ∈ LocScale.domain) (reflected : Bool) :
    toLatent reflected (toReported reflected p) = p := by
  have hs : 0 < p 1 := hp
  ext i
  fin_cases i <;>
    simp [toLatent, toReported, hs, reportInterior, Real.exp_pos, Real.log_exp,
      ← mul_assoc, sign_sq]

private theorem measurable_toReported (reflected : Bool) : Measurable (toReported reflected) := by
  apply Measurable.ite (measurableSet_lt measurable_const (coord 1).measurable)
  · apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
    apply Measurable.of_eval
    intro i
    fin_cases i
    · exact (coord 1).measurable.inv
    · exact Real.measurable_exp.comp ((coord 0).measurable.const_mul _)
  · apply Measurable.ite (measurableSet_lt measurable_const (coord 0).measurable)
    · apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
      apply Measurable.of_eval
      intro i
      fin_cases i
      · exact (coord 1).measurable
      · exact Real.measurable_log.comp (coord 0).measurable
    · apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
      apply Measurable.of_eval
      intro i
      fin_cases i
      · exact (coord 0).measurable.neg
      · exact (coord 1).measurable

private theorem measurable_toLatent (reflected : Bool) : Measurable (toLatent reflected) := by
  apply Measurable.ite (measurableSet_lt measurable_const (coord 0).measurable)
  · apply Measurable.ite (measurableSet_lt measurable_const (coord 1).measurable)
    · apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
      apply Measurable.of_eval
      intro i
      fin_cases i
      · exact (Real.measurable_log.comp (coord 1).measurable).const_mul _
      · exact (coord 0).measurable.inv
    · apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
      apply Measurable.of_eval
      intro i
      fin_cases i
      · exact (coord 0).measurable.neg
      · exact (coord 1).measurable
  · apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
    apply Measurable.of_eval
    intro i
    fin_cases i
    · exact Real.measurable_exp.comp (coord 1).measurable
    · exact (coord 0).measurable

@[expose] noncomputable def jacobian (reflected : Bool) (p : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![0, -(p 1 ^ 2)⁻¹; sign reflected * Real.exp (sign reflected * p 0), 0]

private theorem jacobian_isUnit (reflected : Bool) {p : V} (hp : p ∈ LocScale.domain) :
    IsUnit (jacobian reflected p) := by
  have hs : 0 < p 1 := hp
  have hsign : sign reflected ≠ 0 := by cases reflected <;> norm_num [sign]
  rw [Matrix.isUnit_iff_isUnit_det, jacobian, Matrix.det_fin_two_of, zero_mul, zero_sub,
    isUnit_iff_ne_zero]
  exact neg_ne_zero.mpr (mul_ne_zero (neg_ne_zero.mpr (inv_ne_zero (pow_ne_zero _ hs.ne')))
    (mul_ne_zero hsign (Real.exp_pos _).ne'))

private theorem hasFDerivAt_toReported (reflected : Bool) {p : V} (hp : p ∈ LocScale.domain) :
    HasFDerivAt (toReported reflected) (op (jacobian reflected p)) p := by
  have hs : 0 < p 1 := hp
  have h : HasFDerivAt (reportInterior reflected) (op (jacobian reflected p)) p := by
    rw [← hasFDerivWithinAt_univ, hasFDerivWithinAt_piLp]
    intro i
    fin_cases i
    · apply HasFDerivAt.hasFDerivWithinAt
      change HasFDerivAt (fun z : V ↦ (z 1)⁻¹) ((pr 0).comp (op (jacobian reflected p))) p
      have hd := (hasDerivAt_inv hs.ne').comp_hasFDerivAt p ((pr 1).hasFDerivAt (x := p))
      convert hd using 1
      · rfl
      ext z
      rw [ContinuousLinearMap.comp_apply]
      change (op (jacobian reflected p) z) 0 = _
      rw [show (op (jacobian reflected p) z) 0 = (jacobian reflected p *ᵥ z.ofLp) 0 from
        congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
      simp [Matrix.mulVec, dotProduct, Fin.sum_univ_two, jacobian]
    · apply HasFDerivAt.hasFDerivWithinAt
      change HasFDerivAt (fun z : V ↦ Real.exp (sign reflected * z 0))
        ((pr 1).comp (op (jacobian reflected p))) p
      have hd := (((pr 0).hasFDerivAt (x := p)).const_mul (sign reflected)).exp
      convert hd using 1
      · rfl
      ext z
      rw [ContinuousLinearMap.comp_apply]
      change (op (jacobian reflected p) z) 1 = _
      rw [show (op (jacobian reflected p) z) 1 = (jacobian reflected p *ᵥ z.ofLp) 1 from
        congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
      simp [Matrix.mulVec, dotProduct, Fin.sum_univ_two, jacobian]
      ring
  apply h.congr_of_eventuallyEq
  filter_upwards [(isOpen_lt continuous_const (coord 1)).mem_nhds hs] with z hz
  exact ite_eq_left hz

@[expose] noncomputable def shapeScaleLaw (g : ℝ → ℝ) (reflected : Bool) (r : V) :
    Measure Positive := law g reflected (toLatent reflected r)

@[expose] noncomputable def shapeScaleLogDensity (g : ℝ → ℝ) (reflected : Bool)
    (y : Positive) (r : V) : ℝ := logDensity g reflected y (toLatent reflected r)

theorem shapeScaleLogDensity_eq (g : ℝ → ℝ) (reflected : Bool) (y : Positive)
    {r : V} (hr : r ∈ shapeScaleDomain) :
    shapeScaleLogDensity g reflected y r = Real.log (r 0) -
      g (sign reflected * (r 0 * Real.log ((y : ℝ) / r 1))) - Real.log (y : ℝ) := by
  have h : 0 < r 0 ∧ 0 < r 1 := hr
  rw [shapeScaleLogDensity, logDensity, symm_dataEquiv, LocScale.logDensity, toLatent,
    ite_eq_left h.1, ite_eq_left h.2]
  simp only [Fin.isValue, Matrix.cons_val_zero, Matrix.cons_val_one,
    Real.log_inv, neg_neg, div_inv_eq_mul]
  rw [Real.log_div y.property.ne' h.2.ne']
  congr 3
  ring

@[expose] noncomputable def shapeScaleInformation (g : ℝ → ℝ) (reflected : Bool) (r : V) :
    Matrix (Fin 2) (Fin 2) ℝ :=
  Reparam.targetInformation (jacobian reflected (toLatent reflected r))
    (LocScale.information g (toLatent reflected r))

/-- The latent limit transported to shape and physical scale. -/
theorem mle_limit_shapeScale {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {g : ℝ → ℝ} (reflected : Bool)
    {r : V} (hr : r ∈ shapeScaleDomain)
    (hsource : ∀ (s : IIDSample P (LocScale.law g (toLatent reflected r)))
        (m : EstimatorSequence Ω V),
      MaximizesInProbability s (LocScale.logDensity g) LocScale.domain m →
      Consistent P m.estimate (toLatent reflected r) ∧
        Efficient P m.estimate (toLatent reflected r)
          (LocScale.information g (toLatent reflected r)))
    (sample : IIDSample P (shapeScaleLaw g reflected r)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample (shapeScaleLogDensity g reflected) shapeScaleDomain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (shapeScaleInformation g reflected r) := by
  let p := toLatent reflected r
  have hp : p ∈ LocScale.domain := (toLatent_mem reflected r).mpr hr
  let ml : EstimatorSequence Ω V := ⟨fun n ↦ toLatent reflected ∘ m.estimate n,
    fun n ↦ (measurable_toLatent reflected).comp (m.measurable_estimate n)⟩
  have hmaxL : MaximizesInProbability sample (logDensity g reflected) LocScale.domain ml := by
    apply hmax.congr
    intro n
    congr 1
    ext ω
    change (¬ (m.estimate n ω ∈ shapeScaleDomain ∧ IsMaxOn _ _ (m.estimate n ω))) ↔
      ¬ (toLatent reflected (m.estimate n ω) ∈ LocScale.domain ∧
        IsMaxOn _ _ (toLatent reflected (m.estimate n ω)))
    rw [toLatent_mem]
    apply not_congr
    apply and_congr_right
    intro _
    rw [isMaxOn_iff, isMaxOn_iff]
    constructor
    · intro hm z hz
      have hz' : toReported reflected z ∈ shapeScaleDomain :=
        (toLatent_mem reflected _).mp (by rwa [toLatent_toReported hz reflected])
      have h := hm (toReported reflected z) hz'
      change sampleLogLikelihood sample (logDensity g reflected) n ω
          (toLatent reflected (toReported reflected z)) ≤ _ at h
      rwa [toLatent_toReported hz reflected] at h
    · intro hm z hz
      exact hm (toLatent reflected z) ((toLatent_mem reflected z).mpr hz)
  have hl := mle_limit_of_source reflected hsource sample ml hmaxL
  have he := Reparam.efficient_map (m := ml) (hasFDerivAt_toReported reflected hp)
    (measurable_toReported reflected) (jacobian_isUnit reflected hp) hl.2
  have hfun : (fun n ↦ toReported reflected ∘ ml.estimate n) = m.estimate :=
    funext fun n ↦ funext fun ω ↦ toReported_toLatent reflected (m.estimate n ω)
  rw [hfun, show toReported reflected p = r from toReported_toLatent reflected r] at he
  exact ⟨consistent_of_rootN_limit (m := m) he.2, he⟩

end Asymptotics.LogLocScale

end
