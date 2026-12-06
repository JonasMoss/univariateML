module
public import Asymptotics.Families.LeftGB2SharpRecovery
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftGB2CompactSelection
open LeftGB2SharpRecovery LeftGB2CompactExperiment LeftGB2SharpCorner
open Twopiece4GedRaceConvergence Twopiece4GedPathLaw Twopiece4UniformSoftmin

/-- Admissible coordinates for the completed local experiment. -/
def admissible (L D T : ℝ) : Prop := 0≤L ∧ 0≤D ∧ (0<L∨0<D∨T≤0)

/-- Every convergent sequence of approximate global optimizers in the
fixed bulk-rate edge experiment selects a maximizer of the *entire*
completed experiment, not merely the smooth fixed-q subfamily. The
convergence of the three fitted coordinates is an explicit hypothesis
(the global collar is not hidden in this theorem). -/
theorem convergent_selection {x : ℕ→ℝ} (hx : ∀ i,0<x i) (hg : (headTail x).1∈goodTail)
    (ell q T err : ℕ→ℝ) {L D t : ℝ}
    (he0 : ∀ᶠ n in atTop,0<ell n) (hq0 : ∀ᶠ n in atTop,0<q n)
    (he : Tendsto ell atTop (𝓝 L)) (hd : Tendsto (fun n ↦ ell n/q n) atTop (𝓝 D))
    (ht : Tendsto T atTop (𝓝 t)) (herr : Tendsto err atTop (𝓝 0))
    (hmax : ∀ᶠ n in atTop,∀ l>0,∀ q'>0,∀ t',
      adjRace n x l t' q'≤adjRace n x (ell n) (T n) (q n)+err n) :
    admissible L D t ∧
      Tendsto (fun n ↦ adjRace n x (ell n) (T n) (q n)) atTop (𝓝 (localGain x L D t)) ∧
      ∀ l d t',admissible l d t' → localGain x l d t'≤localGain x L D t := by
  have hL : 0≤L := le_of_tendsto_of_tendsto tendsto_const_nhds he (he0.mono fun _ h ↦ h.le)
  have hD : 0≤D := le_of_tendsto_of_tendsto tendsto_const_nhds hd ((he0.and hq0).mono fun _ h ↦ (div_pos h.1 h.2).le)
  have hSharp : localGain x 0 0 0=0 := by simp [localGain]
  obtain ⟨e',q',t',hpos,_,_,_,hr⟩ := recover hx hg (L:=0) (D:=0) (t:=0) le_rfl le_rfl (Or.inr (Or.inr le_rfl))
  rw [hSharp] at hr
  have hcomp : ∀ᶠ n in atTop,
      adjRace n x (e' n) (t' n) (q' n)≤adjRace n x (ell n) (T n) (q n)+err n :=
    hmax.mono fun n h ↦ h _ (hpos n).1 _ (hpos n).2 _
  have hLower : ∀ ε>0,∀ᶠ n in atTop,-ε≤adjRace n x (ell n) (T n) (q n) := by
    intro ε hε
    have hR := hr.sub herr
    rw [sub_zero] at hR
    filter_upwards [hcomp,hR.eventually (Ioi_mem_nhds (neg_lt_zero.mpr hε))] with n hn hn'
    linarith only [hn,show -ε<adjRace n x (e' n) (t' n) (q' n)-err n from hn']
  have hAd : admissible L D t := by
    refine ⟨hL,hD,?_⟩
    by_cases h : 0<L∨0<D
    · rcases h with h|h
      · exact Or.inl h
      · exact Or.inr (Or.inl h)
    · have hL0 : L=0 := le_antisymm (not_lt.mp fun h' ↦ h (Or.inl h')) hL
      have hD0 : D=0 := le_antisymm (not_lt.mp fun h' ↦ h (Or.inr h')) hD
      refine Or.inr (Or.inr ?_)
      by_contra! ht0
      have H := sharp_positive_contact_excluded ht0 (hL0 ▸ he) (hD0 ▸ hd) ht he0 hq0 x
      obtain ⟨n,hn,hN⟩ := ((hLower 1 one_pos).and (H.eventually_le_atBot (-2))).exists
      linarith
  have hGain : Tendsto (fun n ↦ adjRace n x (ell n) (T n) (q n)) atTop (𝓝 (localGain x L D t)) := by
    by_cases h : 0<L∨0<D
    · exact finite_coordinates hx hg hL hD h he hd ht he0 hq0
    · have hL0 : L=0 := le_antisymm (not_lt.mp fun h' ↦ h (Or.inl h')) hL
      have hD0 : D=0 := le_antisymm (not_lt.mp fun h' ↦ h (Or.inr h')) hD
      have ht0 : t≤0 := hAd.2.2.resolve_left (fun h' ↦ h (Or.inl h')) |>.resolve_left (fun h' ↦ h (Or.inr h'))
      have hU := sharp_upper (hL0 ▸ he) (hD0 ▸ hd) ht he0 hq0 x
      have ht' : 0≤t := by
        by_contra! hneg
        obtain ⟨n,hn,hN⟩ := ((hLower (-t/3) (by linarith)).and (hU (-t/3) (by linarith))).exists
        linarith
      have htEq : t=0 := le_antisymm ht0 ht'
      rw [hL0,hD0,htEq,hSharp]
      rw [htEq] at hU
      rw [Metric.tendsto_nhds]
      intro ε hε
      filter_upwards [hLower (ε/2) (by positivity),hU (ε/2) (by positivity)] with n hn hN
      rw [Real.dist_eq,sub_zero,abs_lt]
      constructor <;> linarith
  refine ⟨hAd,hGain,?_⟩
  intro l d t' had
  obtain ⟨e',q',T',hpos,_,_,_,hr⟩ := recover hx hg had.1 had.2.1 had.2.2
  have H := hGain.add herr
  rw [add_zero] at H
  exact le_of_tendsto_of_tendsto hr H (hmax.mono fun n h ↦ h _ (hpos n).1 _ (hpos n).2 _)

#print axioms convergent_selection
end Asymptotics.LeftGB2CompactSelection
