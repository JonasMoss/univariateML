module

public import Asymptotics.Families.BurrRegular
public import Asymptotics.LogLocScale.Model
public import Asymptotics.Reparam.Delta
public import UnivariateML.Family.ShapeFacesInverseBurr

import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Tactic.FinCases
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Positivity

set_option linter.style.header false

public section

open Set MeasureTheory ProbabilityTheory Filter Topology RealInnerProductSpace Matrix
open scoped ENNReal

namespace Asymptotics.BurrTransfer

open LogLocScale

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin d)

/-- Parameter-independent log or reflected-log data transformation. -/
theorem transfer_data {ν : Measure ℝ} {L : ℝ → V → ℝ} {D : Set V}
    {p : V} {I : Matrix (Fin d) (Fin d) ℝ}
    (reflected : Bool)
    (hsource : ∀ (s : IIDSample P ν) (m : EstimatorSequence Ω V),
      MaximizesInProbability s L D m → Consistent P m.estimate p ∧ Efficient P m.estimate p I)
    (s : IIDSample P (ν.map (dataEquiv reflected))) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s
      (fun y z ↦ L ((dataEquiv reflected).symm y) z-Real.log (y:ℝ)) D m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p I := by
  let e := dataEquiv reflected
  have hmaxL := (s.maximizesInProbability_mapObservations_iff e.symm
    (L := fun y z ↦ L (e.symm y) z-Real.log (y:ℝ)) (K := L) (D := D)
    (c := fun x ↦ Real.log (e x:ℝ)) (by
      intro y θ hθ
      rw [MeasurableEquiv.apply_symm_apply,sub_add_cancel]) m).mpr hm
  have hν : (ν.map e).map e.symm = ν := by
    rw [Measure.map_map e.symm.measurable e.measurable]
    simp
  have hlimit {ν' : Measure ℝ} (h : ν' = ν) (s' : IIDSample P ν')
      (hm' : MaximizesInProbability s' L D m) :
      Consistent P m.estimate p ∧ Efficient P m.estimate p I := by
    subst ν'
    exact hsource s' m hm'
  exact hlimit hν _ hmaxL

/-- Coordinatewise inversion, with the non-inverted coefficients unchanged. -/
@[expose] noncomputable def invert (b : Fin d → Bool) (q : V) : V :=
  WithLp.toLp 2 (fun i ↦ if b i then (q i)⁻¹ else q i)

theorem invert_apply (b : Fin d → Bool) (q : V) (i : Fin d) :
    invert b q i = if b i then (q i)⁻¹ else q i := rfl

theorem invert_involutive (b : Fin d → Bool) : Function.Involutive (invert b) := by
  intro q
  ext i
  rw [invert_apply,invert_apply]
  cases h : b i <;> simp [h]

theorem invert_measurable (b : Fin d → Bool) : Measurable (invert b) := by
  apply (WithLp.measurable_toLp 2 (Fin d → ℝ)).comp
  apply Measurable.of_eval
  intro i
  change Measurable (fun q : V ↦ if b i then (q i)⁻¹ else q i)
  by_cases hi : b i = true
  · simp only [hi,ite_true]
    exact (PiLp.continuous_apply 2 (fun _ : Fin d ↦ ℝ) i).measurable.inv
  · simp only [hi,ite_false]
    exact (PiLp.continuous_apply 2 (fun _ : Fin d ↦ ℝ) i).measurable

@[expose] noncomputable def inversionJacobian (b : Fin d → Bool) (q : V) :
    Matrix (Fin d) (Fin d) ℝ :=
  Matrix.diagonal (fun i ↦ if b i then -(q i)⁻¹^2 else 1)

theorem inversionJacobian_isUnit (b : Fin d → Bool) (q : V)
    (hq : ∀ i, b i = true → q i ≠ 0) : IsUnit (inversionJacobian b q) := by
  rw [inversionJacobian,Matrix.isUnit_diagonal,Pi.isUnit_iff]
  intro i
  cases hi : b i
  · simp [hi]
  · simp only [hi,ite_true]
    exact isUnit_iff_ne_zero.mpr (neg_ne_zero.mpr (pow_ne_zero _ (inv_ne_zero (hq i hi))))

theorem invert_deriv (b : Fin d → Bool) (q : V) (hq : ∀ i, b i = true → q i ≠ 0) :
    HasFDerivAt (invert b) (op (inversionJacobian b q)) q := by
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  have hApp (v : V) : (op (inversionJacobian b q) v) i =
      (if b i then -(q i)⁻¹^2 else 1)*v i := by
    rw [show (op (inversionJacobian b q) v) i = (inversionJacobian b q *ᵥ v.ofLp) i
      from congrFun (Matrix.ofLp_toEuclideanCLM _ _) i, inversionJacobian,Matrix.mulVec_diagonal]
  cases hi : b i
  · apply HasFDerivAt.hasFDerivWithinAt
    have h := (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin d ↦ ℝ) i).hasFDerivAt (x := q)
    change HasFDerivAt (fun v : V ↦ if b i then (v i)⁻¹ else v i) _ q
    simp only [hi,Bool.false_eq_true,ite_false]
    refine h.congr_fderiv ?_
    ext v
    change v i = (op (inversionJacobian b q) v) i
    rw [hApp,hi]
    simp
  · apply HasFDerivAt.hasFDerivWithinAt
    have h := (hasDerivAt_inv (hq i hi)).comp_hasFDerivAt q
      ((PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin d ↦ ℝ) i).hasFDerivAt (x := q))
    change HasFDerivAt (fun v : V ↦ if b i then (v i)⁻¹ else v i) _ q
    simp only [hi,ite_true]
    refine h.congr_fderiv ?_
    ext v
    change _ = (op (inversionJacobian b q) v) i
    rw [hApp,hi]
    simp [smul_apply,inv_pow]

/-- Invert any chosen coordinates, including a held-slice free scale.
The map is an involution so failed fits do not require a separate
extension argument. -/
theorem transfer_inversion {X : Type*} [MeasurableSpace X] {ν : Measure X}
    {L : X → V → ℝ} {D : Set V} {p : V} {I : Matrix (Fin d) (Fin d) ℝ}
    (s : IIDSample P ν) (b : Fin d → Bool) (hp : ∀ i, b i = true → p i ≠ 0)
    (hsource : ∀ (m : EstimatorSequence Ω V), MaximizesInProbability s L D m →
      Consistent P m.estimate p ∧ Efficient P m.estimate p I)
    (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s (fun y z ↦ L y (invert b z)) (invert b ⁻¹' D) m) :
    Consistent P m.estimate (invert b p) ∧ Efficient P m.estimate (invert b p)
      (Reparam.targetInformation (inversionJacobian b p) I) := by
  let m' : EstimatorSequence Ω V := ⟨fun n w ↦ invert b (m.estimate n w),
    fun n ↦ (invert_measurable b).comp (m.measurable_estimate n)⟩
  have hmax : MaximizesInProbability s L D m' := by
    unfold MaximizesInProbability at hm ⊢
    convert hm using 2 with n
    congr 1
    ext w
    change (¬ (invert b (m.estimate n w) ∈ D ∧
      IsMaxOn (sampleLogLikelihood s L n w) D (invert b (m.estimate n w)))) ↔ _
    apply not_congr
    apply and_congr_right
    intro hD
    rw [isMaxOn_iff,isMaxOn_iff]
    constructor
    · intro h z hz
      exact h (invert b z) hz
    · intro h z hz
      have h' : invert b z ∈ invert b ⁻¹' D := by
        change invert b (invert b z) ∈ D
        rwa [invert_involutive b z]
      have hh := h (invert b z) h'
      change sampleLogLikelihood s L n w (invert b (invert b z)) ≤ _ at hh
      rwa [invert_involutive b z] at hh
  have h := hsource m' hmax
  have he := Reparam.efficient_map (m := m') (invert_deriv b p hp)
    (invert_measurable b) (inversionJacobian_isUnit b p hp) h.2
  have hef : (fun n ↦ invert b ∘ m'.estimate n) = m.estimate := by
    funext n w
    exact invert_involutive b (m.estimate n w)
  rw [hef] at he
  exact ⟨consistent_of_rootN_limit (m := m) he.2,he⟩

theorem invert_freeTruth {k : ℕ} (b : Fin d → Bool) (e : Fin k ↪ Fin d) (p : V) :
    invert (b ∘ e) (Held.freeTruth e p) = Held.freeTruth e (invert b p) := by
  ext j
  rw [invert_apply]
  change (if b (e j) then (p (e j))⁻¹ else p (e j)) = invert b p (e j)
  rw [invert_apply]

theorem invert_chart {k : ℕ} (b : Fin d → Bool) (e : Fin k ↪ Fin d) (p : V)
    (z : EuclideanSpace ℝ (Fin k)) :
    invert b (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z) =
      Held.chart (Held.includeCoordinates e) (invert b p) (Held.freeTruth e (invert b p))
        (invert (b ∘ e) z) := by
  ext i
  by_cases hi : i ∈ range e
  · obtain ⟨j,rfl⟩ := hi
    rw [invert_apply,Held.chart_free,Held.chart_free,invert_apply]
    rfl
  · rw [invert_apply,Held.chart_held e p z hi,Held.chart_held e (invert b p) _ hi,invert_apply]

private theorem inverse_diagonal_explicit {n : ℕ} (a : Fin n → ℝ) (ha : ∀ i, a i ≠ 0) :
    (Matrix.diagonal a)⁻¹ = Matrix.diagonal (fun i ↦ (a i)⁻¹) := by
  apply Matrix.inv_eq_left_inv
  rw [Matrix.diagonal_mul_diagonal,← Matrix.diagonal_one]
  congr 1
  funext i
  simp [ha i]

theorem targetInformation_submatrix {k : ℕ} (b : Fin d → Bool) (e : Fin k ↪ Fin d)
    (p : V) (J : Matrix (Fin d) (Fin d) ℝ)
    (hp : ∀ i, b i = true → p i ≠ 0) :
    Reparam.targetInformation (inversionJacobian (b ∘ e) (Held.freeTruth e p)) (J.submatrix e e) =
      (Reparam.targetInformation (inversionJacobian b p) J).submatrix e e := by
  let a : Fin d → ℝ := fun i ↦ if b i then -(p i)⁻¹^2 else 1
  have ha (i : Fin d) : a i ≠ 0 := by
    unfold a
    by_cases hi : b i = true
    · simp [hi,hp i hi]
    · simp [hi]
  have he : inversionJacobian (b ∘ e) (Held.freeTruth e p) = Matrix.diagonal (a ∘ e) := rfl
  change Reparam.targetInformation _ _ = (Reparam.targetInformation (Matrix.diagonal a) J).submatrix e e
  rw [he,Reparam.targetInformation,Reparam.targetInformation,
    inverse_diagonal_explicit a ha,inverse_diagonal_explicit (a ∘ e) (fun i ↦ ha (e i))]
  ext i j
  simp [Matrix.diagonal_mul,Matrix.mul_diagonal,Matrix.submatrix,Function.comp_apply]

end Asymptotics.BurrTransfer

namespace Asymptotics.Burr

open LogLocScale BurrTransfer

@[expose] noncomputable def physicalLaw (p : Parameter) : Measure Positive :=
  (reportedLaw p).map (dataEquiv false)

@[expose] noncomputable def physicalLogDensity (x : Positive) (p : Parameter) : ℝ :=
  reportedLogDensity ((dataEquiv false).symm x) p-Real.log (x:ℝ)

theorem physicalLogDensity_eq (x : Positive) {p : Parameter} (hp : p ∈ reportedDomain) :
    physicalLogDensity x p = UnivariateML.BurrHeld.logDensity (p 0) (p 1) (p 2) x := by
  unfold physicalLogDensity reportedLogDensity
  rw [symm_dataEquiv]
  norm_num [sign]
  have h := physical_logDensity_eq (toChart_mem hp) (Real.log (x:ℝ))
  change UnivariateML.BurrHeld.logDensity (p 0) (p 1) (Real.exp (Real.log (p 2)))
    (Real.exp (Real.log (x:ℝ))) = _ at h
  rw [Real.exp_log hp.2.2,Real.exp_log x.property] at h
  exact h.symm

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {p : Parameter}

theorem mle_limit (hp : p ∈ reportedDomain) (s : IIDSample P (physicalLaw p))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability s physicalLogDensity reportedDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) :=
  transfer_data false (fun s m hm ↦ mle_limit_log hp s m hm) s m hm

theorem mle_limit_held {k : ℕ} (e : Fin k ↪ Fin 3) (hp : p ∈ reportedDomain)
    (s : IIDSample P (physicalLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability s
      (fun x z ↦ physicalLogDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.point (Held.includeCoordinates e) (reportedInterior p hp) (Held.freeTruth e p)).domain m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) :=
  transfer_data false (fun s m hm ↦ mle_limit_held_log e hp s m hm) s m hm

end Asymptotics.Burr

namespace Asymptotics.InvBurr

open LogLocScale BurrTransfer

abbrev Parameter := Burr.Parameter
abbrev domain := Burr.reportedDomain

@[expose] def invertScale : Fin 3 → Bool := fun i ↦ decide (i=2)

theorem invert_mem (p : Parameter) : invert invertScale p ∈ domain ↔ p ∈ domain := by
  change (0 < invert invertScale p 0 ∧ 0 < invert invertScale p 1 ∧ 0 < invert invertScale p 2) ↔ _
  simp only [invert_apply,invertScale]
  norm_num [Burr.reportedDomain,inv_pos]

@[expose] noncomputable def law (p : Parameter) : Measure Positive :=
  (Burr.reportedLaw (invert invertScale p)).map (dataEquiv true)

@[expose] noncomputable def logDensity (x : Positive) (p : Parameter) : ℝ :=
  Burr.reportedLogDensity ((dataEquiv true).symm x) (invert invertScale p)-Real.log (x:ℝ)

@[expose] noncomputable def information (p : Parameter) : Matrix (Fin 3) (Fin 3) ℝ :=
  Reparam.targetInformation (inversionJacobian invertScale (invert invertScale p))
    (Burr.information (invert invertScale p))

theorem logDensity_eq (x : Positive) {p : Parameter} (hp : p ∈ domain) :
    logDensity x p = UnivariateML.ShapeFacesInverseBurr.logDensity (p 0) (p 1) (p 2) x := by
  unfold logDensity Burr.reportedLogDensity Burr.logDensity Burr.z Burr.toChart
    UnivariateML.BurrHeld.softplus UnivariateML.ShapeFacesInverseBurr.logDensity
  rw [symm_dataEquiv]
  simp only [sign,if_true,invert_apply,invertScale]
  norm_num
  rw [Real.rpow_def_of_pos (div_pos hp.2.2 x.property),
    Real.log_div hp.2.2.ne' x.property.ne']
  simp only [Real.log_div hp.2.2.ne' x.property.ne']
  ring_nf

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {p : Parameter}

theorem mle_limit (hp : p ∈ domain) (s : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability s logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  let q := invert invertScale p
  have hq := (invert_mem p).mpr hp
  have hD : invert invertScale ⁻¹' domain = domain := by ext z; exact invert_mem z
  have hsource (s : IIDSample P (Burr.reportedLaw q)) (m : EstimatorSequence Ω Parameter)
      (hm : MaximizesInProbability s (fun y z ↦ Burr.reportedLogDensity y (invert invertScale z)) domain m) :
      Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
    have h := transfer_inversion s invertScale
      (p := q) (fun i _ ↦ (show 0 < q i from by fin_cases i <;> first | exact hq.1 | exact hq.2.1 | exact hq.2.2).ne')
      (fun m hm ↦ Burr.mle_limit_log hq s m hm) m (by simpa only [hD] using hm)
    change Consistent P m.estimate (invert invertScale q) ∧ Efficient P m.estimate (invert invertScale q) (information p) at h
    rw [show invert invertScale q = p from invert_involutive invertScale p] at h
    exact h
  exact transfer_data true hsource s m hm

theorem mle_limit_held {k : ℕ} (e : Fin k ↪ Fin 3) (hp : p ∈ domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability s
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.point (Held.includeCoordinates e) (Burr.reportedInterior p hp) (Held.freeTruth e p)).domain m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  let q := invert invertScale p
  have hq := (invert_mem p).mpr hp
  let b := invertScale ∘ e
  let F := EuclideanSpace ℝ (Fin k)
  let ct := Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)
  let cs := Held.chart (Held.includeCoordinates e) q (Held.freeTruth e q)
  let Dt := (Held.point (Held.includeCoordinates e) (Burr.reportedInterior p hp) (Held.freeTruth e p)).domain
  let Ds := (Held.point (Held.includeCoordinates e) (Burr.reportedInterior q hq) (Held.freeTruth e q)).domain
  have hD : invert b ⁻¹' Ds = Dt := by
    ext z
    change cs (invert b z) ∈ domain ↔ ct z ∈ domain
    have h : invert invertScale (ct z) = cs (invert b z) := invert_chart invertScale e p z
    rw [← h,invert_mem]
  have hL (y : ℝ) (z : F) :
      Burr.reportedLogDensity y (invert invertScale (ct z)) =
        Burr.reportedLogDensity y (cs (invert b z)) := by
    rw [show invert invertScale (ct z) = cs (invert b z) from invert_chart invertScale e p z]
  have ht : invert b (Held.freeTruth e q) = Held.freeTruth e p := by
    rw [invert_freeTruth,show invert invertScale q = p from invert_involutive invertScale p]
  have hsource (s : IIDSample P (Burr.reportedLaw q)) (m : EstimatorSequence Ω F)
      (hm : MaximizesInProbability s
        (fun y z ↦ Burr.reportedLogDensity y (invert invertScale (ct z))) Dt m) :
      Consistent P m.estimate (Held.freeTruth e p) ∧
        Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
    have hn (j : Fin k) (_ : b j = true) : Held.freeTruth e q j ≠ 0 := by
      change q (e j) ≠ 0
      have hpos (i : Fin 3) : 0 < q i := by
        fin_cases i <;> first | exact hq.1 | exact hq.2.1 | exact hq.2.2
      exact (hpos _).ne'
    have hmax : MaximizesInProbability s (fun y z ↦ Burr.reportedLogDensity y (cs (invert b z)))
        (invert b ⁻¹' Ds) m := by
      rw [hD]
      simpa only [← hL] using hm
    have h := transfer_inversion (D := Ds) (L := fun y z ↦ Burr.reportedLogDensity y (cs z)) s b hn
      (fun m hm ↦ Burr.mle_limit_held_log e hq s m hm) m hmax
    have hnFull (i : Fin 3) (_ : invertScale i = true) : q i ≠ 0 :=
      (show 0 < q i from by fin_cases i <;> first | exact hq.1 | exact hq.2.1 | exact hq.2.2).ne'
    rw [ht,targetInformation_submatrix invertScale e q (Burr.information q) hnFull] at h
    exact h
  exact transfer_data true hsource s m hm

end Asymptotics.InvBurr

end
