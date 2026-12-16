module

public import Asymptotics.Families.EdgeSampleWindow
public import Asymptotics.Basic.ExtendedArgmax

set_option linter.style.header false

/-! # Upper semicontinuity of the full held-shape sample gain

An infeasible sample receives negative infinity. At a feasible hard
contact the crossing penalties are zero and cannot increase the gain.
At an infeasible contact a positive residual forces a diverging penalty
as the width decreases to zero.

## Deviations

The broad scale is positive in this chart. Attainment is separate from
measurable selection when a maximizer exists.
-/

@[expose] public section

open Filter Topology Set Real MeasureTheory
namespace Asymptotics.ThinEdge

variable {L : ℝ → ℝ → ℝ} {φ : ℝ → ℝ} {c v : ℝ} {n : ℕ}

open Classical in
noncomputable def exactGain (l φ : ℝ → ℝ) (c : ℝ) {n : ℕ} (x : Fin n → ℝ)
    (z : ℝ × ℝ × ℝ) : EReal :=
  if Admissible (fun i ↦ c * n * x i) z.1 z.2.1 then
    (heldGain l φ c x z.1 z.2.1 z.2.2 : EReal) else ⊥

theorem exactGain_eq {l : ℝ → ℝ} {x : Fin n → ℝ} {z : ℝ × ℝ × ℝ}
    (ha : Admissible (fun i ↦ c * n * x i) z.1 z.2.1) :
    exactGain l φ c x z = (heldGain l φ c x z.1 z.2.1 z.2.2 : EReal) := by
  simp [exactGain, ha]

theorem exactGain_bot {l : ℝ → ℝ} {x : Fin n → ℝ} {z : ℝ × ℝ × ℝ}
    (ha : ¬ Admissible (fun i ↦ c * n * x i) z.1 z.2.1) :
    exactGain l φ c x z = ⊥ := by
  simp [exactGain, ha]

local notation "DataTrial" n => (Fin n → ℝ) × ℝ × ℝ × ℝ

private noncomputable def broadSum (φ : ℝ → ℝ) (c : ℝ) {n : ℕ} (p : DataTrial n) :=
  ∑ i : Fin n, broadGain φ (p.1 i) (p.2.1 / (n * c)) (p.2.2.2 / sqrt n)

private theorem continuous_broadSum (hφ : Continuous φ) (c : ℝ) (n : ℕ) :
    Continuous (broadSum φ c (n := n)) := by
  unfold broadSum broadGain
  fun_prop (disch := intros; positivity)

private noncomputable def crossCost (l : ℝ → ℝ) (c : ℝ) {n : ℕ}
    (p : DataTrial n) (i : Fin n) :=
  l (max ((p.2.1 - c * n * p.1 i) / p.2.2.1) 0)

private theorem Family.cost_nonnegative (h : Family L c v) (p : DataTrial n) (i : Fin n) :
    0 ≤ crossCost (L v) c p i :=
  (h.zero _ h.shape).ge.trans (h.mono _ h.shape le_rfl (le_max_right _ _) (le_max_right _ _))

private theorem gain_le_broad (l φ : ℝ → ℝ) (c : ℝ) (p : DataTrial n) (ha : 0 ≤ p.2.2.1) :
    heldGain l φ c p.1 p.2.1 p.2.2.1 p.2.2.2 ≤
      broadSum φ c p - ∑ i, crossCost l c p i := by
  unfold heldGain sampleGain
  apply sub_le_sub_right
  apply sub_le_self
  exact mul_nonneg (Nat.cast_nonneg _) (log_nonneg (le_add_of_nonneg_right (by positivity)))

private theorem Family.escape_cost (h : Family L c v) (p : DataTrial n)
    (ha : p.2.2.1 = 0) (i : Fin n) (hi : c * n * p.1 i < p.2.1) (M : ℝ) :
    ∀ᶠ q in 𝓝 p, Admissible (fun j ↦ c * n * q.1 j) q.2.1 q.2.2.1 →
      M < ∑ j, crossCost (L v) c q j := by
  obtain ⟨B, hB⟩ := eventually_atTop.mp (h.growth.eventually (eventually_gt_atTop M))
  have hnear : ∀ᶠ q in 𝓝 p, max B 0 * q.2.2.1 < q.2.1 - c * n * q.1 i :=
    (isOpen_lt (f := fun q : DataTrial n ↦ max B 0 * q.2.2.1)
      (g := fun q ↦ q.2.1 - c * n * q.1 i) (by fun_prop) (by fun_prop)).mem_nhds
      (by simpa [ha] using sub_pos.mpr hi)
  filter_upwards [hnear] with q hq hf
  have hpos : 0 < q.2.2.1 := hf.1.lt_of_ne (fun he ↦
    hq.not_ge (by rw [he.symm, mul_zero]; exact sub_nonpos.mpr (hf.2 he.symm i)))
  have hb : B ≤ (q.2.1 - c * n * q.1 i) / q.2.2.1 :=
    (le_max_left _ _).trans (le_div_iff₀ hpos |>.mpr hq.le)
  exact (hB _ (hb.trans (le_max_left _ 0))).trans_le
    (Finset.single_le_sum (f := crossCost (L v) c q)
      (fun j _ ↦ h.cost_nonnegative q j) (Finset.mem_univ i))

private theorem Family.continuousAt_gain (h : Family L c v) (hφ : Continuous φ)
    (p : DataTrial n) (ha : 0 < p.2.2.1) :
    ContinuousAt (fun q : DataTrial n ↦ heldGain (L v) φ c q.1 q.2.1 q.2.2.1 q.2.2.2) p := by
  by_cases hn : n = 0
  · subst n
    simp only [heldGain, sampleGain, Nat.cast_zero, zero_mul, Finset.univ_eq_empty,
      Finset.sum_empty, sub_zero]
    exact continuousAt_const
  have hn' : 0 < (n : ℝ) := by positivity
  have hl := h.cont
  unfold heldGain sampleGain broadGain
  fun_prop (disch := positivity)

private theorem Family.gain_eventually_lt (h : Family L c v) (hφ : Continuous φ)
    (p : DataTrial n) {y : ℝ} (hy : exactGain (L v) φ c p.1 p.2 < (y : EReal)) :
    ∀ᶠ q in 𝓝 p, Admissible (fun i ↦ c * n * q.1 i) q.2.1 q.2.2.1 →
      heldGain (L v) φ c q.1 q.2.1 q.2.2.1 q.2.2.2 < y := by
  have hb := (continuous_broadSum hφ c n).tendsto p
  rcases lt_trichotomy p.2.2.1 0 with ha | ha | ha
  · filter_upwards [continuous_snd.snd.fst.continuousAt.eventually (gt_mem_nhds ha)]
      with q hq hf
    exact (hq.not_ge hf.1).elim
  · by_cases hf : ∀ i, p.2.1 ≤ c * n * p.1 i
    · rw [exactGain_eq ⟨ha.ge, fun _ ↦ hf⟩, EReal.coe_lt_coe_iff] at hy
      have hby : broadSum φ c p < y := by
        simpa [heldGain, sampleGain, ha, h.zero _ h.shape, broadSum] using hy
      filter_upwards [hb.eventually (gt_mem_nhds hby)] with q hq hqf
      have hsum := Finset.sum_nonneg (s := Finset.univ) (fun i _ ↦ h.cost_nonnegative q i)
      exact (gain_le_broad _ _ _ q hqf.1).trans_lt ((sub_le_self _ hsum).trans_lt hq)
    push Not at hf
    obtain ⟨i, hi⟩ := hf
    filter_upwards [hb.eventually (gt_mem_nhds (lt_add_one (broadSum φ c p))),
      h.escape_cost p ha i hi (broadSum φ c p + 1 - y)] with q hq hes hqf
    apply lt_of_le_of_lt (gain_le_broad _ _ _ q hqf.1)
    linarith only [hq, hes hqf]
  · rw [exactGain_eq ⟨ha.le, fun he ↦ (ha.ne' he).elim⟩, EReal.coe_lt_coe_iff] at hy
    exact ((h.continuousAt_gain hφ p ha).eventually (gt_mem_nhds hy)).mono fun _ ht _ ↦ ht

theorem Family.exactGain_usc (h : Family L c v) (hφ : Continuous φ) (n : ℕ) :
    UpperSemicontinuous (Function.uncurry (exactGain (L v) φ c (n := n))) := by
  intro p e he
  obtain ⟨y, hy, hye⟩ := EReal.exists_between_coe_real he
  filter_upwards [h.gain_eventually_lt hφ p hy] with q hq
  apply lt_trans _ hye
  change exactGain (L v) φ c q.1 q.2 < (y : EReal)
  by_cases hf : Admissible (fun i ↦ c * n * q.1 i) q.2.1 q.2.2.1
  · rw [exactGain_eq hf, EReal.coe_lt_coe_iff]
    exact hq hf
  rw [exactGain_bot hf]
  exact EReal.bot_lt_coe y

end Asymptotics.ThinEdge
