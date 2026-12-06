module

public import Asymptotics.Families.BurrAffine
public import Asymptotics.Families.BurrTransfer

import Mathlib.Tactic.FinCases
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Linarith

set_option linter.style.header false

public section

open Set MeasureTheory ProbabilityTheory Filter Topology RealInnerProductSpace Matrix
open scoped ENNReal

namespace Asymptotics.Paralogis

open BurrTransfer LogLocScale

abbrev Parameter := EuclideanSpace ℝ (Fin 2)

@[expose] def domain : Set Parameter := {p | 0 < p 0 ∧ 0 < p 1}

theorem domain_open : IsOpen domain :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 0)).inter
    (isOpen_lt continuous_const (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1))

@[expose] def interior (p : Parameter) (hp : p ∈ domain) : InteriorPoint Parameter :=
  ⟨domain,domain_open,p,hp⟩

/-- Tied shapes in their ordinary reported coordinates, without scaling
the common shape by sqrt(2). -/
@[expose] noncomputable def tie : Parameter →L[ℝ] Burr.Parameter :=
  (show Parameter →ₗ[ℝ] Burr.Parameter from
    { toFun := fun p ↦ WithLp.toLp 2 ![p 0,p 0,p 1]
      map_add' := by intro p q;ext i;fin_cases i <;> rfl
      map_smul' := by intro a p;ext i;fin_cases i <;> rfl }).toContinuousLinearMap

theorem tie_apply (p : Parameter) : tie p = WithLp.toLp 2 ![p 0,p 0,p 1] := rfl

@[expose] def untie (p : Burr.Parameter) : Parameter := WithLp.toLp 2 ![p 0,p 2]

theorem untie_tie (p : Parameter) : untie (tie p) = p := by
  ext i
  fin_cases i <;> rfl

theorem tie_injective : Function.Injective tie :=
  fun p q h ↦ by rw [← untie_tie p,← untie_tie q,h]

theorem continuous_untie : Continuous untie := by
  apply (PiLp.continuous_toLp (p := 2) (β := fun _ : Fin 2 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i
  · exact PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0
  · exact PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2

theorem tie_mem (p : Parameter) : tie p ∈ Burr.reportedDomain ↔ p ∈ domain := by
  change (0 < p 0 ∧ 0 < p 0 ∧ 0 < p 1) ↔ (0 < p 0 ∧ 0 < p 1)
  tauto

@[expose] noncomputable def logLaw (p : Parameter) : Measure ℝ := Burr.reportedLaw (tie p)
@[expose] noncomputable def logCriterion (y : ℝ) (p : Parameter) := Burr.reportedLogDensity y (tie p)
@[expose] noncomputable def information (p : Parameter) : Matrix (Fin 2) (Fin 2) ℝ :=
  Held.information tie (Burr.information (tie p))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {p : Parameter}

theorem mle_limit_log (hp : p ∈ domain) (s : IIDSample P (logLaw p))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability s logCriterion domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  have htp := (tie_mem p).mpr hp
  have hc (z : Parameter) : Held.chart tie (tie p) p z = tie z := by
    rw [Held.chart,map_sub]
    abel
  have hD : (Held.point tie (Burr.reportedInterior (tie p) htp) p).domain = domain := by
    ext z
    change Held.chart tie (tie p) p z ∈ Burr.reportedDomain ↔ _
    rw [hc,tie_mem]
  apply Burr.mle_limit_affine_log htp s tie tie_injective p untie continuous_untie
    (fun z ↦ by rw [hc,untie_tie]) m
  rw [hD]
  simp_rw [hc]
  exact hm

private theorem information_comp {k : ℕ} (A : EuclideanSpace ℝ (Fin k) →L[ℝ] Parameter)
    (J : Matrix (Fin 3) (Fin 3) ℝ) :
    Held.information (tie.comp A) J = Held.information A (Held.information tie J) := by
  apply (Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin k)).injective
  change Matrix.toEuclideanCLM (𝕜 := ℝ) (Held.information (tie.comp A) J) =
    Matrix.toEuclideanCLM (𝕜 := ℝ) (Held.information A (Held.information tie J))
  rw [Held.information_operator,Held.information_operator,Held.information_operator,
    ContinuousLinearMap.adjoint_comp]
  ext v j
  rfl

theorem mle_limit_held_log {k : ℕ} (e : Fin k ↪ Fin 2) (hp : p ∈ domain)
    (s : IIDSample P (logLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability s
      (fun y z ↦ logCriterion y (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.point (Held.includeCoordinates e) (interior p hp) (Held.freeTruth e p)).domain m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  let F := EuclideanSpace ℝ (Fin k)
  let A := Held.includeCoordinates e
  let t := Held.freeTruth e p
  let B := Held.freeTruth e ∘ untie
  have htp := (tie_mem p).mpr hp
  have hB : Continuous B := by
    apply Continuous.comp _ continuous_untie
    apply (PiLp.continuous_toLp (p := 2) (β := fun _ : Fin k ↦ ℝ)).comp
    apply continuous_pi
    intro i
    exact PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) (e i)
  have hc (z : F) : Held.chart (tie.comp A) (tie p) t z = tie (Held.chart A p t z) := by
    simp [Held.chart,map_add]
  have hleft (z : F) : B (Held.chart (tie.comp A) (tie p) t z) = z := by
    rw [hc]
    unfold B
    rw [Function.comp_apply,untie_tie]
    ext j
    exact Held.chart_free e p z j
  have hD : (Held.point (tie.comp A) (Burr.reportedInterior (tie p) htp) t).domain =
      (Held.point A (interior p hp) t).domain := by
    ext z
    change Held.chart (tie.comp A) (tie p) t z ∈ Burr.reportedDomain ↔
      Held.chart A p t z ∈ domain
    rw [hc,tie_mem]
  have h := Burr.mle_limit_affine_log htp s (tie.comp A)
    (tie_injective.comp (Held.includeCoordinates_isometry e).injective) t B hB hleft m
    (by simpa only [hc,hD,logCriterion,logLaw] using hm)
  rw [information_comp,Held.includeCoordinates_information] at h
  exact h

@[expose] noncomputable def law (p : Parameter) : Measure Positive :=
  (logLaw p).map (dataEquiv false)
@[expose] noncomputable def logDensity (x : Positive) (p : Parameter) :=
  logCriterion ((dataEquiv false).symm x) p-Real.log (x:ℝ)

theorem logDensity_eq (x : Positive) {p : Parameter} (hp : p ∈ domain) :
    logDensity x p = UnivariateML.BurrHeld.logDensity (p 0) (p 0) (p 1) x :=
  Burr.physicalLogDensity_eq x ((tie_mem p).mpr hp)

theorem mle_limit (hp : p ∈ domain) (s : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability s logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) :=
  transfer_data false (fun s m hm ↦ mle_limit_log hp s m hm) s m hm

theorem mle_limit_held {k : ℕ} (e : Fin k ↪ Fin 2) (hp : p ∈ domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability s
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.point (Held.includeCoordinates e) (interior p hp) (Held.freeTruth e p)).domain m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) :=
  transfer_data false (fun s m hm ↦ mle_limit_held_log e hp s m hm) s m hm

end Asymptotics.Paralogis

namespace Asymptotics.InvParalogis

open LogLocScale BurrTransfer

abbrev Parameter := Paralogis.Parameter
abbrev domain := Paralogis.domain

@[expose] def invertScale : Fin 2 → Bool := fun i ↦ decide (i=1)

theorem invert_mem (p : Parameter) : invert invertScale p ∈ domain ↔ p ∈ domain := by
  change (0 < invert invertScale p 0 ∧ 0 < invert invertScale p 1) ↔ _
  simp only [invert_apply,invertScale]
  norm_num [Paralogis.domain,inv_pos]

@[expose] noncomputable def law (p : Parameter) : Measure Positive :=
  (Paralogis.logLaw (invert invertScale p)).map (dataEquiv true)

@[expose] noncomputable def logDensity (x : Positive) (p : Parameter) : ℝ :=
  Paralogis.logCriterion ((dataEquiv true).symm x) (invert invertScale p)-Real.log (x:ℝ)

@[expose] noncomputable def information (p : Parameter) : Matrix (Fin 2) (Fin 2) ℝ :=
  Reparam.targetInformation (inversionJacobian invertScale (invert invertScale p))
    (Paralogis.information (invert invertScale p))

theorem logDensity_eq (x : Positive) {p : Parameter} (hp : p ∈ domain) :
    logDensity x p = UnivariateML.ShapeFacesInverseBurr.logDensity (p 0) (p 0) (p 1) x := by
  have h : Paralogis.tie (invert invertScale p) = invert InvBurr.invertScale (Paralogis.tie p) := by
    ext i
    fin_cases i <;> simp [Paralogis.tie_apply,invert_apply,invertScale,InvBurr.invertScale]
  have he : logDensity x p = InvBurr.logDensity x (Paralogis.tie p) := by
    unfold logDensity Paralogis.logCriterion InvBurr.logDensity
    rw [h]
  rw [he]
  exact InvBurr.logDensity_eq x ((Paralogis.tie_mem p).mpr hp)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {p : Parameter}

theorem mle_limit (hp : p ∈ domain) (s : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability s logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  let q := invert invertScale p
  have hq := (invert_mem p).mpr hp
  have hD : invert invertScale ⁻¹' domain = domain := by ext z; exact invert_mem z
  have hsource (s : IIDSample P (Paralogis.logLaw q)) (m : EstimatorSequence Ω Parameter)
      (hm : MaximizesInProbability s (fun y z ↦ Paralogis.logCriterion y (invert invertScale z)) domain m) :
      Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
    have h := transfer_inversion s invertScale
      (p := q) (fun i _ ↦ (show 0 < q i from by fin_cases i <;> first | exact hq.1 | exact hq.2).ne')
      (fun m hm ↦ Paralogis.mle_limit_log hq s m hm) m (by simpa only [hD] using hm)
    change Consistent P m.estimate (invert invertScale q) ∧ Efficient P m.estimate (invert invertScale q) (information p) at h
    rw [show invert invertScale q = p from invert_involutive invertScale p] at h
    exact h
  exact transfer_data true hsource s m hm

theorem mle_limit_held {k : ℕ} (e : Fin k ↪ Fin 2) (hp : p ∈ domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability s
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.point (Held.includeCoordinates e) (Paralogis.interior p hp) (Held.freeTruth e p)).domain m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  let q := invert invertScale p
  have hq := (invert_mem p).mpr hp
  let b := invertScale ∘ e
  let F := EuclideanSpace ℝ (Fin k)
  let ct := Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)
  let cs := Held.chart (Held.includeCoordinates e) q (Held.freeTruth e q)
  let Dt := (Held.point (Held.includeCoordinates e) (Paralogis.interior p hp) (Held.freeTruth e p)).domain
  let Ds := (Held.point (Held.includeCoordinates e) (Paralogis.interior q hq) (Held.freeTruth e q)).domain
  have hD : invert b ⁻¹' Ds = Dt := by
    ext z
    change cs (invert b z) ∈ domain ↔ ct z ∈ domain
    have h : invert invertScale (ct z) = cs (invert b z) := invert_chart invertScale e p z
    rw [← h,invert_mem]
  have hL (y : ℝ) (z : F) :
      Paralogis.logCriterion y (invert invertScale (ct z)) =
        Paralogis.logCriterion y (cs (invert b z)) := by
    rw [show invert invertScale (ct z) = cs (invert b z) from invert_chart invertScale e p z]
  have ht : invert b (Held.freeTruth e q) = Held.freeTruth e p := by
    rw [invert_freeTruth,show invert invertScale q = p from invert_involutive invertScale p]
  have hsource (s : IIDSample P (Paralogis.logLaw q)) (m : EstimatorSequence Ω F)
      (hm : MaximizesInProbability s
        (fun y z ↦ Paralogis.logCriterion y (invert invertScale (ct z))) Dt m) :
      Consistent P m.estimate (Held.freeTruth e p) ∧
        Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
    have hn (j : Fin k) (_ : b j = true) : Held.freeTruth e q j ≠ 0 := by
      change q (e j) ≠ 0
      have hpos (i : Fin 2) : 0 < q i := by
        fin_cases i <;> first | exact hq.1 | exact hq.2
      exact (hpos _).ne'
    have hmax : MaximizesInProbability s (fun y z ↦ Paralogis.logCriterion y (cs (invert b z)))
        (invert b ⁻¹' Ds) m := by
      rw [hD]
      simpa only [← hL] using hm
    have h := transfer_inversion (D := Ds) (L := fun y z ↦ Paralogis.logCriterion y (cs z)) s b hn
      (fun m hm ↦ Paralogis.mle_limit_held_log e hq s m hm) m hmax
    have hnFull (i : Fin 2) (_ : invertScale i = true) : q i ≠ 0 :=
      (show 0 < q i from by fin_cases i <;> first | exact hq.1 | exact hq.2).ne'
    rw [ht,targetInformation_submatrix invertScale e q (Paralogis.information q) hnFull] at h
    exact h
  exact transfer_data true hsource s m hm

end Asymptotics.InvParalogis

end
