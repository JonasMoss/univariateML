module

public import Asymptotics.Families.FKMLGlobalUSC
public import Asymptotics.Basic.Limit
public import Asymptotics.Basic.ExtendedArgmax
import all Asymptotics.Confine.AffinityWindow
import Mathlib.Tactic

set_option linter.style.header false

/-! # Completing eventual FKML maximizers under measurable restrictions

Issue #142. Compare with a measurable maximizer only on the admissible
domain. The input may leave the domain before it starts maximizing.

## Deviations
The selection used to fill in a finite initial segment is an input here.
For closed physical holds it comes from `FKMLGlobal.Strong.selection`.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLUnits

def Eventual {Ω : Type*} [MeasurableSpace Ω] (P : Measure Ω)
    (L : ℕ → Ω → Chart → EReal) (S : Set Chart) (Q : ℕ → Ω → Chart) :=
  ∀ᵐ w ∂P, ∀ᶠ n in atTop, Q n w ∈ S ∧ IsMaxOn (L n w) S (Q n w)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {Q : ℕ → Ω → Chart}
    {ν : Measure ℝ} (X : IIDSample P ν)

def Completion (P : Measure Ω) (F : (ℕ → Ω → Chart) → Prop) (Q : ℕ → Ω → Chart) :=
  ∃ M : ℕ → Ω → Chart, (∀ n, AEMeasurable (M n) P) ∧ F M ∧
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, M n w = Q n w

theorem measurable_domain : MeasurableSet domain := by
  unfold domain
  simp only [Set.ofPred_and]
  exact (measurableSet_lt measurable_const measurable_fst.snd).inter
    ((measurable_snd.fst measurableSet_Icc).inter (measurable_snd.snd measurableSet_Icc))

private theorem value_version (n : ℕ) {g : Ω → Chart} (hg : AEMeasurable g P) :
    ∃ v : Ω → EReal, Measurable v ∧
      ∀ᵐ w ∂P, g w ∈ domain → v w = extendedTotal X logE n w (g w) := by
  classical
  let D := (univ : Set ℝ) ×ˢ domain
  have hD : MeasurableSet D := MeasurableSet.univ.prod measurable_domain
  have hρ : Measurable (fun x : D ↦ density x.val.1 x.val.2) :=
    (upperSemicontinuousOn_univ_iff.mp (density_usc.comp (g := fun x : D ↦ x.val)
      (by fun_prop) (fun x _ ↦ x.property))).measurable
  have hL : Measurable (fun x : D ↦ logE x.val.1 x.val.2) := by
    unfold logE AffinityWindow.logL
    exact Measurable.ite (measurableSet_eq_fun hρ measurable_const) measurable_const
      hρ.log.coe_real_ereal
  have H := hL.dite (g := fun _ : ↥(Dᶜ) ↦ (0:EReal)) measurable_const hD
  have hm := Finset.aemeasurable_fun_sum (Finset.range n) (fun j _ ↦
    H.comp_aemeasurable ((X.law j).aemeasurable.prodMk hg))
  refine ⟨_,hm.measurable_mk,?_⟩
  filter_upwards [hm.ae_eq_mk] with w hw hd
  rw [← hw]
  unfold extendedTotal
  apply Finset.sum_congr rfl
  intro j _
  exact dite_eq_left (show (X.obs j w,g w) ∈ D from ⟨mem_univ _,hd⟩)

theorem complete {S : Set Chart} (hs : MeasurableSet S) (hd : S ⊆ domain)
    (m : EstimatorSequence Ω Chart)
    (hfit : ∀ᵐ w ∂P, ∀ n ≥ 3, m.estimate n w ∈ S ∧
      IsMaxOn (extendedTotal X logE n w) S (m.estimate n w))
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Eventual P (extendedTotal X logE) S Q) :
    Completion P (fun M ↦ ∀ᵐ w ∂P, ∀ n ≥ 3, M n w ∈ S ∧
      IsMaxOn (extendedTotal X logE n w) S (M n w)) Q := by
  classical
  choose u hu eu using fun n ↦ value_version X n (hm n)
  choose v hv ev using fun n ↦ value_version X n (m.measurable_estimate n).aemeasurable
  let A := fun n ↦ {w | (hm n).mk (Q n) w ∈ S ∧ v n w ≤ u n w}
  have ha (n) : MeasurableSet (A n) :=
    ((hm n).measurable_mk hs).inter (measurableSet_le (hv n) (hu n))
  let M := fun n ↦ (A n).piecewise (Q n) (m.estimate n)
  have he : ∀ᵐ w ∂P, ∀ n ≥ 3, w ∈ A n ↔ Q n w ∈ S ∧
      IsMaxOn (extendedTotal X logE n w) S (Q n w) := by
    filter_upwards [hfit,ae_all_iff.mpr eu,ae_all_iff.mpr ev,
      ae_all_iff.mpr (fun n ↦ (hm n).ae_eq_mk)] with w hw e₁ e₂ e₃ n hn
    obtain ⟨h₁,h₂⟩ := hw n hn
    simp only [A,mem_ofPred_eq,← e₃ n,e₂ n (hd h₁)]
    refine and_congr_right fun hx ↦ ?_
    rw [e₁ n (hd hx)]
    exact ⟨fun h _ hy ↦ (h₂ hy).trans h,fun h ↦ h h₁⟩
  refine ⟨M,?_,?_,?_⟩
  · intro n
    have hz : Measurable ((A n).piecewise ((hm n).mk (Q n)) (m.estimate n)) :=
      Measurable.piecewise (ha n) (hm n).measurable_mk (m.measurable_estimate n)
    refine hz.aemeasurable.congr ?_
    filter_upwards [(hm n).ae_eq_mk] with w hw
    simp only [M,Set.piecewise,hw]
  · filter_upwards [he,hfit] with w hw hf n hn
    by_cases ha : w ∈ A n
    · rw [show M n w = Q n w from piecewise_eq_of_mem _ _ _ ha]
      exact (hw n hn).mp ha
    rw [show M n w = m.estimate n w from piecewise_eq_of_notMem _ _ _ ha]
    exact hf n hn
  filter_upwards [he,h] with w hw hf
  filter_upwards [eventually_ge_atTop 3,hf] with n hn hf'
  exact piecewise_eq_of_mem _ _ _ ((hw n hn).mpr hf')

variable [IsProbabilityMeasure P] {Ω' E : Type*} [MeasurableSpace Ω']
  {μ : Measure Ω'} [IsProbabilityMeasure μ]
  [NormedAddCommGroup E] [MeasurableSpace E] [BorelSpace E] [SecondCountableTopology E]
  {Y : Ω' → E} (T : ℕ → Ω → Chart → E)

/-- A statistic may also use the observations, provided its dependence on
the fit at `(n,w)` is through that single fitted value. -/
theorem Completion.law {F : (ℕ → Ω → Chart) → Prop}
    (hc : Completion P F Q) {A : (ℕ → Ω → Chart) → ℕ → Ω → E}
    (hl : ∀ M, (∀ n, AEMeasurable (M n) P) → F M →
      TendstoInDistribution (A M) atTop Y (fun _ ↦ P) μ)
    (hm : ∀ n, AEMeasurable (A Q n) P)
    (he : ∀ M n w, M n w = Q n w → A M n w = A Q n w) :
    TendstoInDistribution (A Q) atTop Y (fun _ ↦ P) μ := by
  obtain ⟨M,hM,hf,heq⟩ := hc
  have h := hl M hM hf
  refine limit_of_sub_tendstoInMeasure h hm ?_
  apply tendstoInMeasure_of_tendsto_ae
  · intro n
    exact ((hm n).sub (h.forall_aemeasurable n)).aestronglyMeasurable
  filter_upwards [heq] with w hw
  apply tendsto_const_nhds.congr'
  filter_upwards [hw] with n hn
  simp only [he M n w hn,sub_self]

/-- Transfer any joint report, including statistics of the original observations. -/
theorem Completion.limit {F : (ℕ → Ω → Chart) → Prop}
    (hc : Completion P F Q)
    (hm : ∀ n, AEMeasurable (fun w ↦ T n w (Q n w)) P)
    (hl : ∀ M, (∀ n, AEMeasurable (M n) P) → F M →
      TendstoInDistribution (fun n w ↦ T n w (M n w)) atTop Y (fun _ ↦ P) μ) :
    TendstoInDistribution (fun n w ↦ T n w (Q n w)) atTop Y (fun _ ↦ P) μ :=
  hc.law (A := fun M n w ↦ T n w (M n w)) hl hm fun _ n w h ↦ congrArg (T n w) h

end Asymptotics.FKMLUnits
