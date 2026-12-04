module

public import Asymptotics.Families.ThresholdHeldCommon
public import Asymptotics.Families.LomaxHeld
public import Asymptotics.Families.BurrTransfer
public import UnivariateML.Family.Transfers

import Mathlib.Tactic.FinCases

set_option linter.style.header false

public section

open Set MeasureTheory ProbabilityTheory
open Asymptotics.ThresholdHeld Asymptotics.BurrTransfer

namespace Asymptotics.ParetoII

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

abbrev Parameter := Lomax.Parameter

def invertScale : Fin 2 → Bool := fun i ↦ i == 1

noncomputable def rate (q : Parameter) : Parameter := invert invertScale q

@[expose] noncomputable def law (a : ℝ) (p : Parameter) :=
  (Lomax.reportedLaw (rate p)).map (realShift a)

@[expose] noncomputable def logDensity (a x : ℝ) (p : Parameter) :=
  Lomax.reportedLogDensity (x-a) (rate p)

@[expose] noncomputable def information (p : Parameter) :=
  Reparam.targetInformation (inversionJacobian invertScale (rate p))
    (Lomax.information (rate p))

theorem domain_rate (p : Parameter) : rate p ∈ Lomax.reportedDomain ↔ p ∈ Lomax.reportedDomain := by
  change (0 < rate p 0 ∧ 0 < rate p 1) ↔ (0 < p 0 ∧ 0 < p 1)
  simp [rate, invert_apply, invertScale, inv_pos]

theorem logDensity_eq (a x : ℝ) (hx : a < x) {p : Parameter} (hp : p ∈ Lomax.reportedDomain) :
    logDensity a x p = UnivariateML.Transfer.ParetoII.logDensity a (p 0) (p 1) x := by
  unfold logDensity Lomax.reportedLogDensity Lomax.safeLogDensity Lomax.positiveObs
  rw [if_pos (sub_pos.mpr hx)]
  unfold Lomax.logDensity Lomax.toPair UnivariateML.Lomax.logDensity
    UnivariateML.Transfer.ParetoII.logDensity
  simp [rate, invert_apply, invertScale, Real.log_inv, div_eq_mul_inv, mul_comm, sub_eq_add_neg]

/-- Uniform exclusion over the whole threshold-held fit domain. The source
compact set is carried into physical scale units by the reciprocal chart. -/
theorem confines (a : ℝ) {p : Parameter} (hp : p ∈ Lomax.reportedDomain)
    (s : IIDSample P (law a p)) :
    ∃ K : Set Parameter, IsCompact K ∧ K ⊆ Lomax.reportedDomain ∧ ∃ δ > 0,
      Excludes P (meanGap s (logDensity a) p) (Lomax.reportedDomain \ K) δ := by
  let t := pullbackSample (realShift a) s
  have hq := (domain_rate p).mpr hp
  obtain ⟨K,hK,hKd,d,hd,hE⟩ := Lomax.confines (p := Lomax.toPair (rate p)) hq t
  have hsafe := (Lomax.excludes_safe_iff t).mpr hE
  let A := Lomax.report '' K
  have hAc : IsCompact A := hK.image Lomax.continuous_report
  have hAd : A ⊆ Lomax.reportedDomain := by
    rintro _ ⟨z,hz,rfl⟩
    exact hKd hz
  have hC : ContinuousOn rate A := by
    intro q hqa
    have hn (i : Fin 2) (hi : invertScale i = true) : q i ≠ 0 := by
      have he : i = 1 := by simpa [invertScale] using hi
      subst i
      exact (hAd hqa).2.ne'
    exact (invert_deriv invertScale q hn).continuousAt.continuousWithinAt
  refine ⟨rate '' A, hAc.image_of_continuousOn hC, ?_, d,hd, ?_⟩
  · rintro _ ⟨q,hq,rfl⟩
    exact (domain_rate q).mpr (hAd hq)
  · have he : Excludes P (meanGap t (fun x q ↦ Lomax.reportedLogDensity x (rate q)) p)
        (Lomax.reportedDomain \ (rate '' A)) d := by
      obtain ⟨G,hG,hb⟩ := hsafe
      refine ⟨G,hG,?_⟩
      intro n w hw q hq'
      apply hb n w hw (Lomax.toPair (rate q))
      refine ⟨(domain_rate q).mpr hq'.1,?_⟩
      intro hmem
      apply hq'.2
      exact ⟨rate q,⟨Lomax.toPair (rate q),hmem,Lomax.report_toPair _⟩,
        invert_involutive invertScale q⟩
    exact excludes_pullback (realShift a) s he

/-- Both free coefficients, in shape and physical scale (not Lomax rate). -/
theorem mle_limit (a : ℝ) {p : Parameter} (hp : p ∈ Lomax.reportedDomain)
    (s : IIDSample P (law a p)) (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability s (logDensity a) Lomax.reportedDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  let q := rate p
  have hq := (domain_rate p).mpr hp
  have hD : rate ⁻¹' Lomax.reportedDomain = Lomax.reportedDomain := by
    ext z
    exact domain_rate z
  have hsource (s' : IIDSample P (Lomax.reportedLaw q)) (m' : EstimatorSequence Ω Parameter)
      (hm' : MaximizesInProbability s' (fun x z ↦ Lomax.reportedLogDensity x (rate z))
        Lomax.reportedDomain m') :
      Consistent P m'.estimate p ∧ Efficient P m'.estimate p (information p) := by
    have h := transfer_inversion s' invertScale (p := q)
      (fun i hi ↦ by
        have he : i = 1 := by simpa [invertScale] using hi
        subst i
        exact (show 0 < q 1 from hq.2).ne')
      (fun m hm ↦ Lomax.mle_limit hq s' m hm) m' (by
        change MaximizesInProbability s' _ (rate ⁻¹' Lomax.reportedDomain) m'
        rw [hD]
        exact hm')
    have he : rate q = p := invert_involutive invertScale p
    change Consistent P m'.estimate (rate q) ∧ Efficient P m'.estimate (rate q) (information p) at h
    rwa [he] at h
  apply transfer (realShift a) (c := fun _ ↦ 0) hsource s m
  have he : (fun x z ↦ Lomax.reportedLogDensity ((realShift a).symm x) (rate z) + 0) =
      logDensity a := by
    funext x z
    change Lomax.reportedLogDensity (x-a) (rate z) + 0 = _
    simp [logDensity]
  rw [he]
  exact hm

open Asymptotics.Held

local notation "U" => EuclideanSpace ℝ (Fin 1)

private theorem include_eq_coordinate (e : Fin 1 ↪ Fin 2) :
    includeCoordinates e = coordinate (e 0) := by
  ext x i
  rw [includeCoordinates_apply, coordinate, line_apply]
  by_cases hi : i = e 0
  · subst i
    simp
  · simp [Fin.sum_univ_one, hi, Ne.symm hi, EuclideanSpace.single]

/-- Single holds in the physical shape-scale chart, using the projected
Lomax score before inversion rather than a marginal full-model limit. -/
theorem mle_limit_held (a : ℝ) (e : Fin 1 ↪ Fin 2) {p : Parameter}
    (hp : p ∈ Lomax.reportedDomain) (s : IIDSample P (law a p))
    (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s
      (fun x z ↦ logDensity a x (chart (includeCoordinates e) p (freeTruth e p) z))
      (point (includeCoordinates e) (Lomax.Held.sliceInterior p hp) (freeTruth e p)).domain m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((information p).submatrix e e) := by
  let q := rate p
  have hq := (domain_rate p).mpr hp
  let b := invertScale ∘ e
  let ct := chart (includeCoordinates e) p (freeTruth e p)
  let cs := chart (includeCoordinates e) q (freeTruth e q)
  let Dt := (point (includeCoordinates e) (Lomax.Held.sliceInterior p hp) (freeTruth e p)).domain
  let Ds := (point (includeCoordinates e) (Lomax.Held.sliceInterior q hq) (freeTruth e q)).domain
  have hD : invert b ⁻¹' Ds = Dt := by
    ext z
    change cs (invert b z) ∈ Lomax.reportedDomain ↔ ct z ∈ Lomax.reportedDomain
    have he : rate (ct z) = cs (invert b z) := invert_chart invertScale e p z
    rw [← he]
    exact domain_rate _
  have ht : invert b (freeTruth e q) = freeTruth e p := by
    rw [invert_freeTruth, show invert invertScale q = p from invert_involutive invertScale p]
  have hsource (s' : IIDSample P (Lomax.reportedLaw q)) (m' : EstimatorSequence Ω U)
      (hm' : MaximizesInProbability s'
        (fun y z ↦ Lomax.reportedLogDensity y (rate (ct z))) Dt m') :
      Consistent P m'.estimate (freeTruth e p) ∧
        Efficient P m'.estimate (freeTruth e p) ((information p).submatrix e e) := by
    have hn (j : Fin 1) (_ : b j = true) : freeTruth e q j ≠ 0 := by
      change q (e j) ≠ 0
      have hpos (i : Fin 2) : 0 < q i := by
        fin_cases i
        · exact hq.1
        · exact hq.2
      exact (hpos _).ne'
    have hmax : MaximizesInProbability s'
        (fun y z ↦ Lomax.reportedLogDensity y (cs (invert b z))) (invert b ⁻¹' Ds) m' := by
      rw [hD]
      have he (z : U) : rate (ct z) = cs (invert b z) := invert_chart invertScale e p z
      simpa only [← he] using hm'
    have hs (m₀ : EstimatorSequence Ω U)
        (hm₀ : MaximizesInProbability s' (fun y z ↦ Lomax.reportedLogDensity y (cs z)) Ds m₀) :
        Consistent P m₀.estimate (freeTruth e q) ∧
          Efficient P m₀.estimate (freeTruth e q) ((Lomax.information q).submatrix e e) := by
      have htq : freeTruth e q = scalar (q (e 0)) := by
        ext i
        fin_cases i
        rfl
      have h := Lomax.Held.mle_limit (e 0) hq s' m₀
        (by simpa only [cs, Ds, include_eq_coordinate e, htq] using hm₀)
      have he : (Lomax.information q).submatrix e e =
          (Lomax.information q).submatrix (fun _ : Fin 1 ↦ e 0) (fun _ : Fin 1 ↦ e 0) := by
        ext i j
        fin_cases i
        fin_cases j
        rfl
      rw [htq, he]
      exact h
    have h := transfer_inversion s' b hn hs m' hmax
    have hnFull (i : Fin 2) (_ : invertScale i = true) : q i ≠ 0 := by
      fin_cases i
      · exact hq.1.ne'
      · exact hq.2.ne'
    rw [ht, targetInformation_submatrix invertScale e q (Lomax.information q) hnFull] at h
    exact h
  apply transfer (realShift a) (c := fun _ ↦ 0) hsource s m
  have he : (fun x z ↦ Lomax.reportedLogDensity ((realShift a).symm x) (rate (ct z)) + 0) =
      (fun x z ↦ logDensity a x (ct z)) := by
    funext x z
    rw [add_zero]
    rfl
  rw [he]
  exact hm

end Asymptotics.ParetoII

end
