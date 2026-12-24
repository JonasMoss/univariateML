module

public import Asymptotics.Confine.Pullback
public import Asymptotics.Families.Paralogis
import Mathlib.Tactic.FinCases
import Mathlib.Tactic.Linarith

set_option linter.style.header false

public section

open Set MeasureTheory ProbabilityTheory
namespace Asymptotics.BurrTransfer

open LogLocScale
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Use the same sampling events before and after changing the data coordinate. -/
@[expose] noncomputable def logSample {ν : Measure ℝ} (b : Bool)
    (s : IIDSample P (ν.map (dataEquiv b))) : IIDSample P ν where
  obs i := (dataEquiv b).symm ∘ s.obs i
  independent := (s.mapObservations (dataEquiv b).symm.measurable).independent
  law i := by
    have h := (s.mapObservations (dataEquiv b).symm.measurable).law i
    have he : (ν.map (dataEquiv b)).map (dataEquiv b).symm = ν := by
      rw [Measure.map_map (dataEquiv b).symm.measurable (dataEquiv b).measurable]
      simp
    change HasLaw ((dataEquiv b).symm ∘ s.obs i) ((ν.map (dataEquiv b)).map (dataEquiv b).symm) P at h
    rwa [he] at h

theorem excludes_data {ν : Measure ℝ} (b : Bool)
    (s : IIDSample P (ν.map (dataEquiv b))) {Θ : Type*}
    {L : ℝ → Θ → ℝ} {p : Θ} {S : Set Θ} {δ : ℝ}
    (h : Excludes P (meanGap (logSample b s) L p) S δ) :
    Excludes P (meanGap s (fun y q ↦ L ((dataEquiv b).symm y) q - Real.log (y:ℝ)) p)
      S δ := by
  refine h.pullback id (fun _ hq ↦ hq) ?_
  intro n w q _
  unfold meanGap empiricalMean
  simp only [logSample,Function.comp_apply,Finset.sum_sub_distrib,smul_eq_mul,id_eq]
  exact le_of_eq (by ring)

theorem excludes_map {X Θ Ψ : Type*} [MeasurableSpace X] {ν : Measure X}
    (s : IIDSample P ν) (f : Ψ → Θ) {L : X → Θ → ℝ} {p : Ψ} {S : Set Θ} {δ : ℝ}
    (h : Excludes P (meanGap s L (f p)) S δ) :
    Excludes P (meanGap s (fun x q ↦ L x (f q)) p) (f ⁻¹' S) δ := by
  exact h.pullback f (fun _ hq ↦ hq) (fun _ _ _ _ ↦ le_rfl)

end Asymptotics.BurrTransfer

namespace Asymptotics.Burr

open BurrTransfer LogLocScale
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {p : Parameter}

theorem physical_confines (hp : p ∈ reportedDomain) (s : IIDSample P (physicalLaw p)) :
    ∃ K : Set Parameter, IsCompact K ∧ K ⊆ reportedDomain ∧ ∃ δ > 0,
      Excludes P (meanGap s physicalLogDensity p) (reportedDomain \ K) δ := by
  obtain ⟨K,hK,hKd,δ,hδ,hE⟩ := reported_confines hp (logSample false s)
  exact ⟨K,hK,hKd,δ,hδ,excludes_data false s hE⟩

end Asymptotics.Burr

namespace Asymptotics.Paralogis

open BurrTransfer LogLocScale
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {p : Parameter}

theorem log_confines (hp : p ∈ domain) (s : IIDSample P (logLaw p)) :
    ∃ K : Set Parameter, IsCompact K ∧ K ⊆ domain ∧ ∃ δ > 0,
      Excludes P (meanGap s logCriterion p) (domain \ K) δ := by
  exact compact_confinement_of_leftInvOn tie untie (fun q h ↦ (tie_mem q).mpr h)
    (fun _ h ↦ ⟨h.1,h.2.2⟩) continuous_untie.continuousOn (fun q _ ↦ untie_tie q)
    (fun _ _ _ _ ↦ le_rfl) (Burr.reported_confines ((tie_mem p).mpr hp) s)

theorem confines (hp : p ∈ domain) (s : IIDSample P (law p)) :
    ∃ K : Set Parameter, IsCompact K ∧ K ⊆ domain ∧ ∃ δ > 0,
      Excludes P (meanGap s logDensity p) (domain \ K) δ := by
  obtain ⟨K,hK,hKd,δ,hδ,hE⟩ := log_confines hp (logSample false s)
  exact ⟨K,hK,hKd,δ,hδ,excludes_data false s hE⟩

end Asymptotics.Paralogis

namespace Asymptotics.InvBurr

open BurrTransfer LogLocScale
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {p : Parameter}

theorem confines (hp : p ∈ domain) (s : IIDSample P (law p)) :
    ∃ K : Set Parameter, IsCompact K ∧ K ⊆ domain ∧ ∃ δ > 0,
      Excludes P (meanGap s logDensity p) (domain \ K) δ := by
  obtain ⟨K,hK,hKd,d,hd,hE⟩ := Burr.reported_confines ((invert_mem p).mpr hp) (logSample true s)
  have hm : MapsTo (invert invertScale) domain domain := fun q h ↦ (invert_mem q).mpr h
  refine compact_confinement_of_leftInvOn _ _ hm hm ?_ (fun q _ ↦ invert_involutive invertScale q)
    (fun _ _ _ _ ↦ le_rfl) ⟨K,hK,hKd,d,hd,excludes_data true s hE⟩
  intro q hq
  apply (invert_deriv invertScale q ?_).continuousAt.continuousWithinAt
  intro i _
  fin_cases i <;> first | exact hq.1.ne' | exact hq.2.1.ne' | exact hq.2.2.ne'

end Asymptotics.InvBurr

namespace Asymptotics.InvParalogis

open BurrTransfer LogLocScale
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {p : Parameter}

theorem confines (hp : p ∈ domain) (s : IIDSample P (law p)) :
    ∃ K : Set Parameter, IsCompact K ∧ K ⊆ domain ∧ ∃ δ > 0,
      Excludes P (meanGap s logDensity p) (domain \ K) δ := by
  obtain ⟨K,hK,hKd,d,hd,hE⟩ := Paralogis.log_confines ((invert_mem p).mpr hp) (logSample true s)
  have hm : MapsTo (invert invertScale) domain domain := fun q h ↦ (invert_mem q).mpr h
  refine compact_confinement_of_leftInvOn _ _ hm hm ?_ (fun q _ ↦ invert_involutive invertScale q)
    (fun _ _ _ _ ↦ le_rfl) ⟨K,hK,hKd,d,hd,excludes_data true s hE⟩
  intro q hq
  apply (invert_deriv invertScale q ?_).continuousAt.continuousWithinAt
  intro i _
  fin_cases i <;> first | exact hq.1.ne' | exact hq.2.ne'

end Asymptotics.InvParalogis

end
