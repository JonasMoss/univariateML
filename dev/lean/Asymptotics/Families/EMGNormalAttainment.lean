module

public import Asymptotics.Families.EMGNormalCompact
public import Asymptotics.Face.BoundProbability

set_option linter.style.header false

/-! # Existence of a finite EMG maximum at normal truth

On the normal branch every finite fit is strictly worse and the fitted
normal gives the exact supremum. On the improving branch compactness
above an improving trial guarantees a finite maximum.

## Deviations

Use standardized observations and adjusted average log likelihood.
This concerns existence, with no uniqueness assertion.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.EMGNormalDecision
open Face NormalFaceFit EMGNormalChart EMGNormalSample EMGRegular
open EMGNormalMoments (Controls controls third cubic_half cubic_clt)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "N" => gaussianReal 0 1

def Attained {n : ℕ} (x : Fin n → ℝ) : Prop :=
  ∃ p ∈ domain, IsMaxOn (finite x) domain p

private theorem bounded (s : IIDSample P N) :
    ∀ᶠ w in highProbability P, ∃ r : ℝ, 2 * r ≤ 1 / 16 ∧ Controls (data s w.1 w.2) 13 8 r := by
  rw [highProbability_iff]
  refine tendsto_order.mpr ⟨fun _ h => .of_forall fun _ => h.trans_le bot_le, ?_⟩
  intro η hη
  obtain ⟨R,_,hR⟩ := controls s 13 8 hη
  have ht : Tendsto (fun n : ℕ => 2 * (R / √(n:ℝ))) atTop (𝓝 0) := by
    simpa using (tendsto_const_nhds (x := (2:ℝ))).mul
      ((tendsto_const_nhds (x := R)).div_atTop
        (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop))
  filter_upwards [hR,ht.eventually (gt_mem_nhds (by norm_num : (0:ℝ) < 1 / 16))]
    with n h₁ h₂
  refine (measure_mono ?_).trans_lt h₁
  exact fun _ h hc => h ⟨_,h₂.le,hc⟩

/-- The sign also determines the existence of an ordinary global MLE. -/
theorem outcome (s : IIDSample P N) :
    ∀ᶠ w in highProbability P, let x := data s w.1 w.2;
      (Attained x ↔ 0 < √(w.1 : ℝ) * score x) ∧
      (Attained x ↔ ¬ third x < 0) ∧
      (¬ Attained x → IsLUB (values x) (best x (first x))) := by
  obtain ⟨C,_,hC⟩ := comparison
  obtain ⟨G,hG,hg⟩ := chart s (1 / 16) (by norm_num) le_rfl
  have ha : ∀ᶠ w in highProbability P, let x := data s w.1 w.2;
      Decision x (first x) (values x) (√(w.1 : ℝ) * score x) := agreement s
  have hs : ∀ᶠ w in highProbability P, let x := data s w.1 w.2;
      Wins x (first x) (values x) ↔ third x < 0 := skewness s
  have hc : ∀ᶠ w in highProbability P, w.2 ∈ G w.1 := hG
  filter_upwards [ha,hs,hc,bounded s,highProbability_atTop P (eventually_gt_atTop 0)]
    with w hd hsign hw hr hn
  let x := data s w.1 w.2
  obtain ⟨r,hr,hM⟩ := hr
  have H := hC x hn hM hr le_rfl
  have K := hg _ _ hw hn
  have hi : Attained x ↔ 0 < √(w.1 : ℝ) * score x := by
    constructor
    · rintro ⟨p,hp,hp'⟩
      by_contra! hn'
      have hwin := hd.1 hn'
      have hlu := H.approach K (by decide) (by norm_num) hwin
      apply (hwin _ ⟨p,hp,rfl⟩).not_ge
      apply hlu.2
      rintro _ ⟨q,hq,rfl⟩
      exact hp' hq
    · intro hpos
      obtain ⟨_,⟨p,hp,rfl⟩,hmax⟩ := H.attain K (by decide) (by norm_num)
        (compact hn x) (hd.2 hpos)
      exact ⟨p,hp,fun q hq => hmax ⟨q,hq,rfl⟩⟩
  exact ⟨hi, hi.trans (not_le.symm.trans (hd.iff.symm.trans hsign).not),
    fun h => H.approach K (by decide) (by norm_num) (hd.1 (le_of_not_gt (mt hi.mpr h)))⟩

theorem finite_probability (s : IIDSample P N) :
    Tendsto (fun n => P {ω | Attained (data s n ω)}) atTop (𝓝 (1 / 2)) := by
  let Z (n : ℕ) (ω : Ω) := √(n : ℝ) * score (data s n ω)
  let G (n : ℕ) := {ω | Attained (data s n ω) ↔ 0 < Z n ω}
  have hG : Tendsto (fun n => P (G n)ᶜ) atTop (𝓝 0) := by
    have h : ∀ᶠ w in highProbability P, w.2 ∈ G w.1 := (outcome s).mono fun _ h => h.1
    exact h
  refine SelectionPriority.transfer (A := fun n => {ω | 0 < Z n ω}) hG (fun _ _ h => h) ?_
  have hm (n : ℕ) : P {ω | 0 < Z n ω} = 1 - P {ω | Z n ω ≤ 0} := by
    have h : AEMeasurable (Z n) P := (cubic_clt s).forall_aemeasurable n
    change P (Z n ⁻¹' Set.Ioi 0) = 1 - P (Z n ⁻¹' Set.Iic 0)
    rw [← Measure.map_apply_of_aemeasurable h measurableSet_Ioi,
      ← Measure.map_apply_of_aemeasurable h measurableSet_Iic, ← Set.compl_Iic]
    let := (Measure.isProbabilityMeasure_map_iff h).mpr inferInstance
    exact prob_compl_eq_one_sub measurableSet_Iic
  simp_rw [hm]
  have h : Tendsto (fun n => P {ω | Z n ω ≤ 0}) atTop (𝓝 (1 / 2)) := cubic_half s
  simpa only [ENNReal.sub_half ENNReal.one_ne_top] using
    (ENNReal.Tendsto.sub (tendsto_const_nhds (x := (1 : ℝ≥0∞))) h (Or.inr (by simp)))

end Asymptotics.EMGNormalDecision
