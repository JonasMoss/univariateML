module

public import Asymptotics.Families.FKMLContactRegularCompare
public import Asymptotics.Families.FKMLTransitionCritical
import all Asymptotics.Families.FKMLTransitionCritical
import all Asymptotics.Families.FKMLMixedHeldFast
import all Asymptotics.Families.FKMLMixedStationary
import all Asymptotics.Families.FKMLRegularGlobal
import Mathlib.Tactic

set_option linter.style.header false

/-! # Opposite shape score at a held contact

Issue #142. Fixing the left contact, location and scale keeps the left
support endpoint at zero. Every observation is strictly above that endpoint.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLMixed
open Asymptotics.FKMLRegular Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart}

omit [IsProbabilityMeasure P] in
theorem asHeld (ht : t ∈ Icc (-1:ℝ) 1) (hf : GlobalFit s t oppositeOnly Q) :
    HeldFit s (truth_mem ht oppositeOnly).1 1 (some 1) (some 1) none Q := by
  have he : holds t oppositeOnly =
      domain ∩ FKMLGlobal.holds (some 1) (some 1) (some 1) none := by
    ext ⟨⟨m,σ⟩,a,b⟩
    simp [holds,oppositeOnly,FKMLGlobal.holds,allowed,and_assoc]
    tauto
  filter_upwards [hf,sample_interior s] with w hw hp
  filter_upwards [eventually_ge_atTop 3] with n hn
  rw [observed_eq s _ hp,← he]
  exact hw n hn

private theorem stationary (ht : t ∈ Ico (1/2:ℝ) 1) (hf : GlobalFit s t oppositeOnly Q) :
    FastStationary s true (trueParam 1 t) Q := by
  have ht' : t ∈ Icc (-1:ℝ) 1 := ⟨by linarith [ht.1],ht.2.le⟩
  have hq := (truth_mem ht' oppositeOnly).1
  have ht0 : 0 < t := by linarith [ht.1]
  filter_upwards [fit_tendsto s ht' hf, asHeld s ht' hf, sample_interior s] with w hc hw hu
  filter_upwards [hw,hc.snd_nhds.snd_nhds.eventually (Ioo_mem_nhds ht0 ht.2)] with n hn hz
  have htrue (i : ℕ) (_ : i < n) : 0 < density ((observed s hq).obs i w) (trueParam 1 t) := by
    change 0 < density (physical (trueParam 1 t) (s.obs i w)) (trueParam 1 t)
    rw [density_on hq (hu i)]
    exact weight_pos hq (hu i)
  have h := isMaxOn_iff.mp hn.2 (trueParam 1 t) ⟨hq, ⟨rfl,rfl⟩, rfl, mem_univ _⟩
  rw [total_real _ _ _ _ htrue] at h
  have hp := total_positive (observed s hq) n w hn.1.1
    (ne_bot_of_gt (lt_of_lt_of_le (EReal.bot_lt_coe _) h))
  let u := fun i ↦ fittedProb (Q n w) (physical (trueParam 1 t) (s.obs i w))
  have hfit (i : ℕ) (hi : i < n) :
      u i ∈ Ioo (0:ℝ) 1 ∧ physical (Q n w) (u i) = physical (trueParam 1 t) (s.obs i w) := by
    have hx : 0 < density (physical (trueParam 1 t) (s.obs i w)) (Q n w) := hp i hi
    unfold u fittedProb
    split
    · rename_i he
      exact he.choose_spec
    rename_i he
    rw [density, dite_eq_right he] at hx
    have ha : (Q n w).1.1 = 1 := hn.1.2.1.1
    have hb : (Q n w).1.2 = 1 := hn.1.2.1.2
    have hg : 0 < gap 1 t (s.obs i w) := (rpow_pos_of_pos (hu i).1 _).trans_le
      (power_le_gap one_pos ht' ⟨(hu i).1.le,(hu i).2⟩)
    simp [contact,ha,hb,hz.2.ne,true_gap one_pos,hg.ne'] at hx
  exact ⟨hz,hfit,fast_stationary _ true rfl hn.1 hz hn.2 hfit⟩

theorem opposite_control (ht : t ∈ Ico (1/2:ℝ) 1) (hf : GlobalFit s t oppositeOnly Q)
    {k : ℝ} (hk : 0 < k) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let g := rightGaps s 1 t
      let v := scaledShift true (trueParam 1 t) Q n w
      v ∈ FKMLJoint.region t 1 g n w ∧
      |residualAt g n w v + scaledSum (fromSide s true)
        (fun p ↦ remainder t 1 p - t * score t 1 p 1) t n w| ≤
        k * |residualAt g n w v - residualAt g n w 0| := by
  have ht' : t ∈ Icc (-1:ℝ) 1 := ⟨by linarith [ht.1],ht.2.le⟩
  exact FKMLCritical.control (a := some 1) (b := none) s true (truth_mem ht' oppositeOnly).1 ht
    (stationary s ht hf) ⟨⟨rfl,rfl⟩,rfl,mem_univ _⟩ rfl (asHeld s ht' hf) hk

end Asymptotics.FKMLContact
