module

public import Asymptotics.Families.FKMLContactReflect
import all Asymptotics.Confine.AffinityWindow
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Eventual maximizing selections for the FKML contact models

Issue #142. Complete a sequence at sample sizes where it fails to maximize
by comparing its likelihood with a measurable maximizing selection.
The eventual identity holds along each sample path outside one null set.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact

def Eventual {Ω : Type*} [MeasurableSpace Ω] (P : Measure Ω)
    (L : ℕ → Ω → Chart → EReal) (S : Set Chart) (Q : ℕ → Ω → Chart) :=
  ∀ᵐ w ∂P, ∀ᶠ n in atTop, Q n w ∈ S ∧ IsMaxOn (L n w) S (Q n w)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw)
  {r : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

theorem measurable_holds (r : ℝ) (f : Free) : MeasurableSet (holds r f) := by
  have hd : MeasurableSet domain :=
    (measurableSet_lt measurable_const measurable_fst.snd).inter
      ((measurable_snd.fst measurableSet_Icc).inter (measurable_snd.snd measurableSet_Icc))
  unfold holds
  simp only [Set.ofPred_and]
  apply hd.inter
  repeat' apply MeasurableSet.inter
  · cases f.loc <;> simp; fun_prop
  · cases f.scale <;> simp; fun_prop
  · cases f.fast <;> simp; fun_prop
  · cases f.slow <;> simp; fun_prop

private theorem value_version (r : ℝ) (n : ℕ) {g : Ω → Chart} (hg : AEMeasurable g P) :
    ∃ v : Ω → EReal, Measurable v ∧ ∀ᵐ w ∂P, g w ∈ domain → v w = logTotal s r n w (g w) := by
  classical
  let D := (univ : Set ℝ) ×ˢ domain
  have hD : MeasurableSet D := by
    apply MeasurableSet.prod MeasurableSet.univ
    exact (measurableSet_lt measurable_const measurable_fst.snd).inter
      ((measurable_snd.fst measurableSet_Icc).inter (measurable_snd.snd measurableSet_Icc))
  have hρ : Measurable (fun x : D ↦ density x.val.1 x.val.2) :=
    (upperSemicontinuousOn_univ_iff.mp (density_usc.comp (g := fun x : D ↦ x.val)
      (by fun_prop) (fun x _ ↦ x.property))).measurable
  have hL : Measurable (fun x : D ↦ logE x.val.1 x.val.2) := by
    unfold logE AffinityWindow.logL
    exact Measurable.ite (measurableSet_eq_fun hρ measurable_const) measurable_const
      hρ.log.coe_real_ereal
  have H := hL.dite (g := fun _ : ↥(Dᶜ) ↦ (0:EReal)) measurable_const hD
  let X := leftGaps s 1 r
  have hm := Finset.aemeasurable_fun_sum (Finset.range n) (fun j _ ↦
    H.comp_aemeasurable ((X.law j).aemeasurable.prodMk hg))
  refine ⟨_,hm.measurable_mk,?_⟩
  filter_upwards [hm.ae_eq_mk] with w hw hd
  rw [← hw]
  unfold logTotal extendedTotal
  apply Finset.sum_congr rfl
  intro j _
  exact dite_eq_left (show (X.obs j w,g w) ∈ D from ⟨mem_univ _,hd⟩)

variable [IsProbabilityMeasure P] (hr : r ∈ Icc (-1:ℝ) 1)

include hr in
theorem complete_fit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : Eventual P (logTotal s r) (holds r f) Q) :
    ∃ M : ℕ → Ω → Chart, (∀ n, AEMeasurable (M n) P) ∧ GlobalFit s r f M ∧
      ∀ᵐ w ∂P, ∀ᶠ n in atTop, M n w = Q n w := by
  classical
  obtain ⟨m,hfit,_⟩ := exists_fit s hr f
  choose u hu eu using fun n ↦ value_version s r n (hm n)
  choose v hv ev using fun n ↦ value_version s r n (m.measurable_estimate n).aemeasurable
  let A := fun n ↦ {w | (hm n).mk (Q n) w ∈ holds r f ∧ v n w ≤ u n w}
  have ha (n) : MeasurableSet (A n) :=
    ((hm n).measurable_mk (measurable_holds r f)).inter (measurableSet_le (hv n) (hu n))
  let M := fun n ↦ (A n).piecewise (Q n) (m.estimate n)
  have he : ∀ᵐ w ∂P, ∀ n ≥ 3, w ∈ A n ↔ Q n w ∈ holds r f ∧
      IsMaxOn (logTotal s r n w) (holds r f) (Q n w) := by
    filter_upwards [hfit,ae_all_iff.mpr eu,ae_all_iff.mpr ev,
      ae_all_iff.mpr (fun n ↦ (hm n).ae_eq_mk)] with w hw e₁ e₂ e₃ n hn
    obtain ⟨h₁,h₂⟩ := hw n hn
    simp only [A,mem_ofPred_eq,← e₃ n,e₂ n h₁.1]
    refine and_congr_right fun hx ↦ ?_
    rw [e₁ n hx.1]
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

open Asymptotics.FKMLTransition (reflectChart reflected mirror_twice reflected_measurable)

include hr in
theorem complete_right (hm : ∀ n, AEMeasurable (Q n) P)
    (h : Eventual P (rightTotal s r) (rightHolds r f) Q) :
    ∃ M : ℕ → Ω → Chart, (∀ n, AEMeasurable (M n) P) ∧ RightFit s r f M ∧
      ∀ᵐ w ∂P, ∀ᶠ n in atTop, M n w = Q n w := by
  have he : Eventual P (logTotal (orientedRight s) r) (holds r f) (reflected Q) := by
    filter_upwards [h] with w hw
    filter_upwards [hw] with n hn
    refine ⟨mirror_holds.mpr hn.1,?_⟩
    intro q hq
    have hy : reflectChart q ∈ rightHolds r f :=
      mirror_holds.mp (by rw [mirror_twice]; exact hq)
    change logTotal _ r n w q ≤ logTotal _ r n w (reflectChart (Q n w))
    have hu := mirror_total s hy.1 r n w
    rw [mirror_twice] at hu
    rw [hu,mirror_total s hn.1.1]
    exact hn.2 hy
  obtain ⟨M,hM,hf,heq⟩ := complete_fit (orientedRight s) hr (reflected_measurable hm) he
  refine ⟨reflected M,reflected_measurable hM,(right_iff s).mpr ?_,?_⟩
  · rw [show reflected (reflected M) = M by funext n w; exact mirror_twice _]
    exact hf
  filter_upwards [heq] with w hw
  filter_upwards [hw] with n hn
  exact (congrArg reflectChart hn).trans (mirror_twice _)

variable {Ω' E : Type*} [MeasurableSpace Ω'] {ν : Measure Ω'} [IsProbabilityMeasure ν]
  [NormedAddCommGroup E] [MeasurableSpace E] [BorelSpace E] [SecondCountableTopology E]
  {Y : Ω' → E} (T : ℕ → Ω → Chart → E)

/-- Transfer any joint report, including statistics of the original observations. -/
theorem transfer_eventual {F : (ℕ → Ω → Chart) → Prop}
    (hc : ∃ M : ℕ → Ω → Chart, (∀ n, AEMeasurable (M n) P) ∧ F M ∧
      ∀ᵐ w ∂P, ∀ᶠ n in atTop, M n w = Q n w)
    (hm : ∀ n, AEMeasurable (fun w ↦ T n w (Q n w)) P)
    (hl : ∀ M, (∀ n, AEMeasurable (M n) P) → F M →
      TendstoInDistribution (fun n w ↦ T n w (M n w)) atTop Y (fun _ ↦ P) ν) :
    TendstoInDistribution (fun n w ↦ T n w (Q n w)) atTop Y (fun _ ↦ P) ν := by
  obtain ⟨M,hM,hf,heq⟩ := hc
  have h := hl M hM hf
  refine limit_of_sub_tendstoInMeasure h hm ?_
  apply tendstoInMeasure_of_tendsto_ae
  · intro n
    exact ((hm n).sub (h.forall_aemeasurable n)).aestronglyMeasurable
  filter_upwards [heq] with w hw
  apply tendsto_const_nhds.congr'
  filter_upwards [hw] with n hn
  simp only [hn,sub_self]

end Asymptotics.FKMLContact
