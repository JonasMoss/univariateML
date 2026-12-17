module

public import Asymptotics.Families.NIGNormalExact
public import Asymptotics.Families.NIGNormalReport
public import Asymptotics.Basic.SelectionPriority
import Mathlib.Tactic

set_option linter.style.header false

/-! # Exact attainment probabilities for NIG at normal truth

All four component events agree simultaneously with the score decision
with probability tending to one. In particular their limiting probabilities
are independent of tie breaking. Every measurable maximizing rule has the
same first-order coordinates and log gain.

## Deviations

The data are standardized. Within-component uniqueness is not required.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGNormalFit
open NIGNormalDecision NIGBoundaryNormalInformation
open Face (highProbability)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (m : Mask) (s : IIDSample P (gaussianReal 0 1))

private theorem eq_flags {c j : Component} : flags c = flags j ↔ c = j := by
  constructor
  · intro h
    by_contra hn
    have := congrFun h j
    simp [flags,hn] at this
  · exact fun h ↦ congrArg flags h

theorem exact_decision :
    ∀ᶠ i in highProbability P, ∀ c, WinBranch m (data s i.1 i.2) c ↔
      winner m (normalizedScore s score i.1 i.2) = c := by
  rw [Filter.eventually_all]
  intro c
  apply of_exact m s one_pos
  · intro n
    have hA := (measurable_data s n).nullMeasurable (measurable_branch m n c)
    have hZ := (measurable_result m).comp_aemeasurable ((scoreMoments.clt s).forall_aemeasurable n)
    have hB : NullMeasurableSet {ω | winner m (normalizedScore s score n ω) = c} P := by
      simp_rw [← eq_flags]
      exact nullMeasurableSet_eq_fun hZ.snd.snd.snd aemeasurable_const
    convert (hA.compl.union hB).inter (hB.compl.union hA) using 1
    ext ω
    simp only [mem_ofPred_eq,mem_inter_iff,mem_union,mem_compl_iff,mem_preimage]
    tauto
  intro n ω h
  constructor
  · rintro ⟨u,hu,rfl⟩
    exact (h.2 u hu).1.symm
  · intro hwin
    obtain ⟨u,hu⟩ := h.1
    exact ⟨u,hu,(h.2 u hu).1.trans hwin⟩

theorem probability_limit (c : Component) :
    Tendsto (fun n ↦ P {ω | WinBranch m (data s n ω) c}) atTop (𝓝 (probability m c)) :=
  SelectionPriority.transfer (G := fun n ↦
    {ω | ∀ j, WinBranch m (data s n ω) j ↔ winner m (normalizedScore s score n ω) = j})
    (exact_decision m s) (fun _ _ h ↦ h c) (score_probability m s c)

variable {m}

theorem Rule.approximation (r : Rule m) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P,
      let y := data s i.1 i.2
      let u := r.fit i.1 y
      let z := normalizedScore s score i.1 i.2
      component u = winner m z ∧ ‖√(i.1:ℝ) • u - NIGNormalDecision.fit m z‖ < ε ∧
      |contrast y u - objective z (NIGNormalDecision.fit m z)| < ε := by
  apply of_exact m s he
  · intro n
    have hy := measurable_data s n
    have hu := (r.meas n).comp_aemeasurable hy
    have hf := measurable_component.comp_aemeasurable hu
    have hr := (measurable_result m).comp_aemeasurable ((scoreMoments.clt s).forall_aemeasurable n)
    have hl := (measurable_contrast n).comp_aemeasurable (hy.prodMk hu)
    have ho := objective_cont.measurable.comp_aemeasurable
      (((scoreMoments.clt s).forall_aemeasurable n).prodMk hr.fst)
    simp only [← eq_flags,ofPred_and]
    refine (nullMeasurableSet_eq_fun hf hr.snd.snd.snd).inter (NullMeasurableSet.inter ?_ ?_)
    · exact nullMeasurableSet_lt (((hu.const_smul (√(n:ℝ))).sub hr.fst).norm) aemeasurable_const
    · exact nullMeasurableSet_lt (hl.sub ho).norm aemeasurable_const
  intro n ω h
  exact h.2 _ (r.spec n _ h.1)

end Asymptotics.NIGNormalFit
