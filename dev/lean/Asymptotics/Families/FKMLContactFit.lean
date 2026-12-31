module

public import Asymptotics.Families.FKMLTransitionRight
import Asymptotics.Families.FKMLRegularWindow
import Asymptotics.Families.FKMLStrongSelection
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Global fits with a contact endpoint

Issue #142. Work in units of true scale, with the contact endpoint first.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
open Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

abbrev Free := FKMLMixed.Free

def holds (r : ℝ) (f : Free) : Set Chart :=
  {q | q ∈ domain ∧ (f.loc = false → q.1.1 = 1) ∧ (f.scale = false → q.1.2 = 1) ∧
    (f.fast = false → q.2.1 = 1) ∧ (f.slow = false → q.2.2 = r)}

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) {r : ℝ} {f : Free} (hr : r ∈ Icc (-1:ℝ) 1) {w : Ω}

def logTotal (r : ℝ) (n : ℕ) (w : Ω) := extendedTotal (leftGaps s 1 r) logE n w

def GlobalFit (r : ℝ) (f : Free) (Q : ℕ → Ω → Chart) :=
  ∀ᵐ w ∂P, ∀ n ≥ 3, Q n w ∈ holds r f ∧ IsMaxOn (logTotal s r n w) (holds r f) (Q n w)

include hr in
theorem truth_mem (f : Free) : trueParam 1 r ∈ holds r f :=
  ⟨⟨by norm_num [trueParam],⟨by norm_num [trueParam],le_rfl⟩,hr⟩,
    fun _ ↦ rfl,fun _ ↦ rfl,fun _ ↦ rfl,fun _ ↦ rfl⟩

variable [IsProbabilityMeasure P] {Q : ℕ → Ω → Chart}

omit [IsProbabilityMeasure P] in
theorem observed_eq (hd : trueParam 1 r ∈ domain)
    (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1) (n : ℕ) :
    extendedTotal (FKMLRegular.observed s hd) logE n w = logTotal s r n w := by
  funext z
  unfold logTotal extendedTotal
  refine Finset.sum_congr rfl fun j _ ↦ ?_
  change logE (physical (trueParam 1 r) (s.obs j w)) z =
    logE (gap 1 r (inside (s.obs j w))) z
  rw [true_gap (by norm_num),inside,ite_eq_left (hp j)]

include hr in
theorem exists_fit (f : Free) :
    ∃ m : EstimatorSequence Ω Chart, GlobalFit s r f m.estimate ∧
      ∀ᵐ w ∂P, Tendsto (fun n ↦ m.estimate n w) atTop (𝓝 (trueParam 1 r)) := by
  let S : Set Chart := {q | (f.loc = false → q.1.1 = 1) ∧ (f.scale = false → q.1.2 = 1) ∧
    (f.fast = false → q.2.1 = 1) ∧ (f.slow = false → q.2.2 = r)}
  have hc : IsClosed S := by
    unfold S
    simp only [Set.ofPred_and]
    repeat' apply IsClosed.inter
    case h₁ => cases f.loc <;> simp; apply isClosed_eq <;> fun_prop
    · cases f.scale <;> simp; apply isClosed_eq <;> fun_prop
    · cases f.fast <;> simp; apply isClosed_eq <;> fun_prop
    · cases f.slow <;> simp; apply isClosed_eq <;> fun_prop
  have htS : trueParam 1 r ∈ S := ⟨fun _ ↦ rfl,fun _ ↦ rfl,fun _ ↦ rfl,fun _ ↦ rfl⟩
  have hd := (truth_mem hr f).1
  obtain ⟨m,h⟩ := Strong.selection hd (FKMLRegular.observed s hd) hc htS
  refine ⟨m,?_,h.mono fun _ hw ↦ hw.2⟩
  filter_upwards [h,FKMLRegular.sample_interior s] with w hw hp n hn
  have hm := hw.1 n hn
  rw [observed_eq s hd hp n] at hm
  exact hm

include hr in
theorem fit_tendsto (h : GlobalFit s r f Q) :
    ∀ᵐ w ∂P, Tendsto (fun n ↦ Q n w) atTop (𝓝 (trueParam 1 r)) := by
  have hq := truth_mem hr f
  let X := FKMLRegular.observed s hq.1
  filter_upwards [Strong.consistent hq.1 X,h,FKMLRegular.sample_interior s] with w hw hfit hp
  apply hw _ (fun _ ↦ 0) tendsto_const_nhds
  filter_upwards [eventually_ge_atTop 3] with n hn
  have he := observed_eq s hq.1 hp n
  rw [he,mul_zero,EReal.coe_zero,add_zero]
  exact ⟨(hfit n hn).1.1,(hfit n hn).2 hq⟩

end Asymptotics.FKMLContact
