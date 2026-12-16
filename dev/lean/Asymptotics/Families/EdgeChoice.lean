module

public import Asymptotics.Families.EdgeWinner
public import Asymptotics.Families.EdgeFamily
import Asymptotics.Basic.ExtendedArgmax
import Mathlib.Topology.Instances.EReal.Lemmas

set_option linter.style.header false

/-!
# A measurable winner on the Poisson arrival space

Positive widths encode soft trials. Negative widths encode copies of the
same hard trial. Removing width zero gives an open domain on which each
finite prefix of the gain is continuous. Taking their infimum produces
an upper semicontinuous extension to arbitrary spacing sequences.

## Deviations

The extension agrees with the infinite criterion on diverging clocks.
The rule is measurable on all sequences and selects a winner almost
surely under the assumed attainment. It makes no claim about finite data.
-/

public section

open Set Filter Topology MeasureTheory

namespace Asymptotics.ThinEdge

/-- The disjoint union of the Borel plane and an isolated hard trial. -/
scoped instance trialMeasurableSpace : MeasurableSpace (Option (ℝ × ℝ)) :=
  MeasurableSpace.map some inferInstance

theorem measurable_trial_iff {X : Type*} [MeasurableSpace X] {f : Option (ℝ × ℝ) → X} :
    Measurable f ↔ Measurable (fun x ↦ f (some x)) :=
  Iff.rfl

private noncomputable def decode (p : ℝ × ℝ) : Option (ℝ × ℝ) :=
  if 0 < p.2 then some p else none

private theorem measurable_decode : Measurable decode :=
  Measurable.ite (measurableSet_lt measurable_const measurable_snd)
    (show Measurable (some : ℝ × ℝ → Option (ℝ × ℝ)) from fun _ h ↦ h) measurable_const

private theorem decode_mem (p : ℝ × ℝ) : decode p ∈ feasible := by
  rintro q he
  unfold decode at he
  split at he
  · cases he
    assumption
  · contradiction

private theorem decode_surj {i : Option (ℝ × ℝ)} (hi : i ∈ feasible) :
    ∃ p : ℝ × ℝ, p.2 ≠ 0 ∧ decode p = i := by
  cases i with
  | none => exact ⟨(0, -1), by norm_num, by norm_num [decode]⟩
  | some x => exact ⟨x, (hi x rfl).ne', ite_eq_left (hi x rfl)⟩

private noncomputable def partialGain (loss : ℝ → ℝ) (n : ℕ)
    (w : ℕ → ℝ) (p : ℝ × ℝ) : ℝ :=
  if 0 < p.2 then
    p.1 - p.2 - ∑ i ∈ Finset.range n, loss (max ((p.1 - clock w i) / p.2) 0)
  else clock w 0

private noncomputable def gain (loss : ℝ → ℝ) (w : ℕ → ℝ) (p : ℝ × ℝ) : EReal :=
  ⨅ n, (partialGain loss n w p : EReal)

private theorem prefix_cont {loss : ℝ → ℝ} (hc : Continuous loss) (n : ℕ)
    (z : (ℕ → ℝ) × ℝ × ℝ) (hz : z.2.2 ≠ 0) :
    ContinuousAt (fun y : (ℕ → ℝ) × ℝ × ℝ ↦ partialGain loss n y.1 y.2) z := by
  have hclock (i : ℕ) : Continuous (fun y : (ℕ → ℝ) × ℝ × ℝ ↦ clock y.1 i) :=
    continuous_finsetSum _ fun j _ ↦ (continuous_apply j).comp continuous_fst
  have hw : Continuous (fun y : (ℕ → ℝ) × ℝ × ℝ ↦ y.2.2) :=
    continuous_snd.comp continuous_snd
  have hd : Continuous (fun y : (ℕ → ℝ) × ℝ × ℝ ↦ y.2.1) :=
    continuous_fst.comp continuous_snd
  rcases lt_or_gt_of_ne hz with h | h
  · apply (hclock 0).continuousAt.congr_of_eventuallyEq
    filter_upwards [hw.continuousAt.eventually (gt_mem_nhds h)] with y hy
    simp [partialGain, not_lt.mpr hy.le]
  · have H : ContinuousAt (fun y : (ℕ → ℝ) × ℝ × ℝ ↦ y.2.1 - y.2.2 -
        ∑ i ∈ Finset.range n, loss (max ((y.2.1 - clock y.1 i) / y.2.2) 0)) z := by
      refine (hd.sub hw).continuousAt.sub ?_
      apply tendsto_finsetSum
      intro i _
      exact hc.continuousAt.comp
        (((hd.sub (hclock i)).continuousAt.div hw.continuousAt hz).max continuousAt_const)
    apply H.congr_of_eventuallyEq
    filter_upwards [hw.continuousAt.eventually (lt_mem_nhds h)] with y hy
    simp [partialGain, hy]

private theorem gain_usc {loss : ℝ → ℝ} (hc : Continuous loss) {K : Set (ℝ × ℝ)}
    (hk : K ⊆ {p : ℝ × ℝ | p.2 ≠ 0}) :
    UpperSemicontinuousOn (Function.uncurry (gain loss)) (univ ×ˢ K) := by
  apply upperSemicontinuousOn_iInf
    (f := fun n (z : (ℕ → ℝ) × ℝ × ℝ) ↦ (partialGain loss n z.1 z.2 : EReal))
  intro n
  apply ContinuousOn.upperSemicontinuousOn
  intro z hz
  exact (continuous_coe_real_ereal.continuousAt.comp
    (prefix_cont hc n z (hk hz.2))).continuousWithinAt

variable {L : ℝ → ℝ → ℝ} {c v : ℝ}

private theorem gain_eq (h : Family L c v) {w : ℕ → ℝ}
    (hw : Tendsto (clock w) atTop atTop) (p : ℝ × ℝ) :
    gain (L v) w p = (criterion (L v) (clock w) (decode p) : EReal) := by
  obtain ⟨D, A⟩ := p
  by_cases ha : 0 < A
  · let f (i : ℕ) := L v (max ((D - clock w i) / A) 0)
    have h0 := h.zero v h.shape
    have hn (i) : 0 ≤ f i :=
      h0.ge.trans (h.mono v h.shape le_rfl (le_max_right _ _) (le_max_right _ _))
    simp only [gain, partialGain, decode, ite_eq_left ha, criterion]
    apply le_antisymm
    · obtain ⟨k, hk⟩ := eventually_atTop.mp (hw.eventually (eventually_ge_atTop D))
      refine (iInf_le _ k).trans_eq ?_
      rw [tsum_eq_sum (s := Finset.range k)]
      intro i hi
      have hle := hk i (le_of_not_gt (mt Finset.mem_range.mpr hi))
      rw [max_eq_right (div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr hle) ha.le), h0]
    · exact le_iInf fun n ↦ EReal.coe_le_coe_iff.mpr (sub_le_sub_left
        ((penalty_summable hw h0 D ha).sum_le_tsum (Finset.range n) (fun i _ ↦ hn i)) _)
  · simp [gain, partialGain, decode, ha, criterion]

/-- A measurable choice of the limiting trial, including exact hard contact. -/
theorem Family.choice (h : Family L c v)
    (hw : ∀ᵐ w ∂spacingLaw, ∃! i, i ∈ winners (L v) (clock w)) :
    ∃ a : (ℕ → ℝ) → Option (ℝ × ℝ), Measurable a ∧
      ∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w) := by
  let S := {p : ℝ × ℝ | p.2 ≠ 0}
  have ho : IsOpen S := isOpen_ne_fun continuous_snd continuous_const
  have hs : IsSigmaCompact S := by
    let := ho.locallyCompactSpace
    exact isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  obtain ⟨a, ha, hsel⟩ := exists_measurable_argmax_when_attained (F := gain (L v))
    hs ⟨(0, 1), one_ne_zero⟩ (fun _ hk _ _ ↦ gain_usc h.cont hk)
  refine ⟨decode ∘ a, measurable_decode.comp ha, ?_⟩
  filter_upwards [clock_rate, hw] with w hr hw'
  obtain ⟨i, hi, _⟩ := hw'
  obtain ⟨p, hp, rfl⟩ := decode_surj hi.1
  have hm : IsMaxOn (gain (L v) w) S p := by
    refine isMaxOn_iff.mpr fun q _ ↦ ?_
    rw [gain_eq h hr.diverges, gain_eq h hr.diverges, EReal.coe_le_coe_iff]
    exact hi.2 (decode_mem q)
  have hmax := (hsel w).2 ⟨p, hp, hm⟩
  refine ⟨decode_mem _, isMaxOn_iff.mpr fun j hj ↦ ?_⟩
  obtain ⟨q, hq, rfl⟩ := decode_surj hj
  have he := isMaxOn_iff.mp hmax q hq
  rwa [gain_eq h hr.diverges, gain_eq h hr.diverges, EReal.coe_le_coe_iff] at he

end Asymptotics.ThinEdge
end
