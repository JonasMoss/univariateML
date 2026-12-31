module

public import Asymptotics.Families.FKMLTransitionOneGain
import all Asymptotics.Families.FKMLTransitionCompetitive
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Tracking the single active endpoint and the actual likelihood ratio, issue #142 -/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ioo c 1)
    {Q : ℕ → Ω → Chart}

namespace Single
variable (k : Single)

/-- Fill the unused endpoint with its optimum to apply joint separation. -/
def fill (p : Coordinates) (x : ℝ) : Coordinates :=
  if k.slow then ((x,p.1.2),p.2) else ((p.1.1,x),p.2)

omit [IsProbabilityMeasure P] in
theorem fill_mem {p : Coordinates} {n : ℕ} {w : Ω} {x : ℝ}
    (hp : p ∈ feasible s (shapes t k.pair) t n w) (hx : k.admissible s t n w x) :
    k.fill p x ∈ feasible s (shapes t k.pair) t n w := by
  unfold fill
  unfold admissible at hx
  split at hx <;> rename_i h <;> simp only [h,Bool.false_eq_true,↓reduceIte]
  · exact ⟨⟨hx,hp.1.2⟩,hp.2⟩
  exact ⟨⟨hp.1.1,hx⟩,hp.2⟩

omit [IsProbabilityMeasure P] in
theorem fill_gap (n : ℕ) (w : Ω) (x : ℝ) :
    let p := optimum s ht (shapes t k.pair) n w
    value s t n w p - value s t n w (k.fill p x) =
      k.scoreAt s t n w (k.root s ht n w) - k.scoreAt s t n w x := by
  dsimp only [value,fill,root,peakData,scoreAt,optimum,project]
  split <;> dsimp only <;> ring

def observedRoot (t : ℝ) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  k.active (physicalCoords t n (Q n w)).1

theorem compare_one (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t k.mask Q)
    {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P,
      let p := optimum s ht (shapes t k.pair) i.1 i.2
      let u := k.fill p (k.observedRoot t Q i.1 i.2)
      u ∈ feasible s (shapes t k.pair) t i.1 i.2 ∧
      value s t i.1 i.2 p - value s t i.1 i.2 u < ε ∧
      |(totalRatio s t Q i.1 i.2).2 - 2*(k.peakData (both s ht i.1 i.2)).2| < ε := by
  apply bounded_data s ht
  intro R hR
  obtain ⟨B,hB,hRB,hu⟩ := bounded_fit_of_subset s ht k.two k.subset hm h hR
  have ha : ∀ᶠ i in highProbability P, Q i.1 i.2 ∈ holds t k.mask := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [h] with w hw using (hw n hn).1
  filter_upwards [hu,ha,fit_event_of_subset s ht k.two k.subset hm h,
    highProbability_atTop P (trial_window ht k.two B one_pos),
    project_max s ht (shapes t k.pair),k.trial_gain s ht hB (show 0 < ε/4 by positivity),
    highProbability_atTop P (eventually_ge_atTop 3)] with i hb hq hi hw hp hg hn hd
  let q := Q i.1 i.2
  let z := coords ht k.two i.1 q
  let x := k.active z.1
  let y := k.root s ht i.1 i.2
  obtain ⟨hz,hc⟩ := hb hd
  have hd' : DataBound s ht B i.1 i.2 :=
    ⟨hd.1.trans hRB,hd.2.1.trans hRB,hd.2.2.1.trans hRB,hd.2.2.2.trans hRB⟩
  obtain ⟨hr,hp',hchart,_⟩ := hw z hi.1.2 hz
  have het : trial ht k.two i.1 z = q := hi.2.1
  have heq : k.point t i.1 x = z := k.recover (by omega) z (k.zero_shape ht hi.1.2)
    ((k.trial_line ht hr hp' hchart).mp (het.symm ▸ hq))
  have hx : |x| ≤ B := by
    unfold x active
    split
    · exact (norm_fst_le _).trans ((norm_fst_le z).trans hz)
    exact (norm_snd_le _).trans ((norm_fst_le z).trans hz)
  have hx' : k.admissible s t i.1 i.2 x := k.active_mem s hi.1
  have hfit := (hg hd' x hx hx').2
  rw [heq,het] at hfit
  obtain ⟨L,hL,herr⟩ := hfit (Or.inl hc)
  have hy := k.root_bound s ht hd'
  obtain ⟨hmem,htest⟩ := hg hd' y hy.1 (k.root_mem s ht hp.1)
  obtain ⟨M,hM,herr'⟩ := htest (Or.inr hy.2)
  have hle : logTotal s t i.1 i.2 _ ≤ logTotal s t i.1 i.2 q := hi.2.2.2 hmem
  rw [hL,hM,EReal.coe_le_coe_iff] at hle
  have hf' := k.fill_mem s hp.1 hx'
  have hmax : k.scoreAt s t i.1 i.2 x ≤ k.scoreAt s t i.1 i.2 y := by
    rw [← sub_nonneg,← k.fill_gap s ht]
    exact sub_nonneg.mpr (hp.2.1 hf')
  refine ⟨hf',?_,?_⟩
  · rw [k.fill_gap s ht]
    change k.scoreAt s t i.1 i.2 y - k.scoreAt s t i.1 i.2 x < ε
    linarith only [hle,abs_lt.mp herr,abs_lt.mp herr',he]
  rw [← k.root_gain s ht]
  change |(totalRatio s t Q i.1 i.2).2 - 2*k.scoreAt s t i.1 i.2 y| < ε
  unfold q at hL
  simp only [totalRatio,ite_eq_left hn,hL,truth_total s ht,EReal.toReal_coe,add_sub_cancel_left]
  rw [abs_lt]
  constructor <;> linarith only [hle,abs_lt.mp herr,abs_lt.mp herr',hmax,he]

theorem track_one (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t k.mask Q)
    {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P, |k.observedRoot t Q i.1 i.2 - k.root s ht i.1 i.2| < ε := by
  let A := fun n w ↦ ({(k.fill (optimum s ht (shapes t k.pair) n w)
    (k.observedRoot t Q n w))} : Set Coordinates)
  have hs := separation s ht (shapes t k.pair) (A := A) (by
    intro δ hd
    filter_upwards [k.compare_one s ht hm h hd] with i hi p hp
    rw [show p = _ from Set.mem_singleton_iff.mp hp]
    exact ⟨hi.1,hi.2.1⟩) he
  filter_upwards [hs] with i hi
  have hu := hi _ rfl
  rw [Prod.norm_def,Prod.fst_sub,Prod.norm_def,Prod.fst_sub,Prod.snd_sub,
    max_lt_iff,max_lt_iff] at hu
  unfold root peakData
  unfold fill at hu
  split at hu <;> rename_i H <;> simp only [H,Bool.false_eq_true,↓reduceIte]
  · exact hu.1.1
  exact hu.1.2

end Single
end Asymptotics.FKMLTransition
