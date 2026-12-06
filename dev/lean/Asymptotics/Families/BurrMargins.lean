module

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
  obtain ⟨G,hG,hb⟩ := h
  refine ⟨G,hG,?_⟩
  intro n w hw q hq
  have hh := hb n w hw q hq
  unfold meanGap empiricalMean at hh ⊢
  simp only [logSample, Function.comp_apply, Finset.sum_sub_distrib,smul_eq_mul] at hh ⊢
  linarith only [hh]

theorem excludes_map {X Θ Ψ : Type*} [MeasurableSpace X] {ν : Measure X}
    (s : IIDSample P ν) (f : Ψ → Θ) {L : X → Θ → ℝ} {p : Ψ} {S : Set Θ} {δ : ℝ}
    (h : Excludes P (meanGap s L (f p)) S δ) :
    Excludes P (meanGap s (fun x q ↦ L x (f q)) p) (f ⁻¹' S) δ := by
  obtain ⟨G,hG,hb⟩ := h
  exact ⟨G,hG,fun n w hw q hq ↦ hb n w hw (f q) hq⟩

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
  obtain ⟨K,hK,hKd,δ,hδ,hE⟩ := Burr.reported_confines ((tie_mem p).mpr hp) s
  refine ⟨untie '' K,hK.image continuous_untie,?_,δ,hδ,
    (excludes_map s tie hE).mono ?_ le_rfl⟩
  · rintro q ⟨a,ha,rfl⟩
    exact ⟨(hKd ha).1,(hKd ha).2.2⟩
  · intro q hq
    refine ⟨(tie_mem q).mpr hq.1,?_⟩
    intro h
    exact hq.2 ⟨tie q,h,untie_tie q⟩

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
  let t := logSample true s
  obtain ⟨K,hK,hKd,δ,hδ,hE⟩ := Burr.reported_confines ((invert_mem p).mpr hp) t
  have hC : ContinuousOn (invert invertScale) K := by
    intro q hq
    have hn (i : Fin 3) (_ : invertScale i = true) : q i ≠ 0 := by
      have h := hKd hq
      fin_cases i <;> first | exact h.1.ne' | exact h.2.1.ne' | exact h.2.2.ne' | exact h.2.ne'
    exact (invert_deriv invertScale q hn).continuousAt.continuousWithinAt
  refine ⟨invert invertScale '' K,hK.image_of_continuousOn hC,?_,δ,hδ,?_⟩
  · rintro q ⟨a,ha,rfl⟩
    exact (invert_mem a).mpr (hKd ha)
  · apply (excludes_data true s (excludes_map t (invert invertScale) hE)).mono _ le_rfl
    intro q hq
    refine ⟨(invert_mem q).mpr hq.1,?_⟩
    intro h
    exact hq.2 ⟨invert invertScale q,h,invert_involutive invertScale q⟩

end Asymptotics.InvBurr

namespace Asymptotics.InvParalogis

open BurrTransfer LogLocScale
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {p : Parameter}

theorem confines (hp : p ∈ domain) (s : IIDSample P (law p)) :
    ∃ K : Set Parameter, IsCompact K ∧ K ⊆ domain ∧ ∃ δ > 0,
      Excludes P (meanGap s logDensity p) (domain \ K) δ := by
  let t := logSample true s
  obtain ⟨K,hK,hKd,δ,hδ,hE⟩ := Paralogis.log_confines ((invert_mem p).mpr hp) t
  have hC : ContinuousOn (invert invertScale) K := by
    intro q hq
    have hn (i : Fin 2) (_ : invertScale i = true) : q i ≠ 0 := by
      have h := hKd hq
      fin_cases i <;> first | exact h.1.ne' | exact h.2.1.ne' | exact h.2.2.ne' | exact h.2.ne'
    exact (invert_deriv invertScale q hn).continuousAt.continuousWithinAt
  refine ⟨invert invertScale '' K,hK.image_of_continuousOn hC,?_,δ,hδ,?_⟩
  · rintro q ⟨a,ha,rfl⟩
    exact (invert_mem a).mpr (hKd ha)
  · apply (excludes_data true s (excludes_map t (invert invertScale) hE)).mono _ le_rfl
    intro q hq
    refine ⟨(invert_mem q).mpr hq.1,?_⟩
    intro h
    exact hq.2 ⟨invert invertScale q,h,invert_involutive invertScale q⟩

end Asymptotics.InvParalogis

end
