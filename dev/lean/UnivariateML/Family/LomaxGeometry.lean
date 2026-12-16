module

public import UnivariateML.Family.LomaxChart
public import UnivariateML.Family.LomaxScaleSmooth

set_option linter.style.header false

/-! # Keeping the Lomax rates and their separating witnesses ordered -/

public section

namespace UnivariateML.LomaxScale

open Real Lomax LomaxTwoPoint Filter Topology

variable {n k : ℕ}

/-- A fixed new witness to the right of every old rate, below the face. -/
private theorem Chart.tail_witness (a : Chart n k) :
    ∃ M : ℝ, 0 < M ∧ (∀ i, a.r 0 i < M) ∧ F (a.x 0) M < 0 := by
  have hm := avg_pos a.hn a.pos
  have ht : ∀ᶠ u in atTop, ∀ i, a.r 0 i * avg (a.x 0) < u :=
    eventually_all.mpr fun i ↦ eventually_gt_atTop _
  obtain ⟨u, hu, h⟩ := ((eventually_ge_atTop (uBar (a.x 0))).and ht).exists
  have hu0 := (uBar_pos a.hn a.pos).trans_le hu
  have hq : u ≤ qOf u := le_mul_of_one_le_right hu0.le (one_le_exp_iff.mpr hu0.le)
  refine ⟨qOf u / avg (a.x 0), div_pos (hu0.trans_le hq) hm, ?_, ?_⟩
  · exact fun i ↦ (lt_div_iff₀ hm).mpr ((h i).trans_le hq)
  · rw [F_eq_gap a.hn a.pos, div_mul_cancel₀ _ hm.ne']
    exact gap_tail_neg a.hn a.pos hu

/-- At all nearby parameter values, the new rate lies beyond a fixed witness
whenever its reciprocal is positive. The old witnesses and this new one
remain strictly below the exponential height and interleave the rates. -/
theorem Chart.geometry (a : Chart n k) (h0 : ℝ) :
    ∃ M : ℝ, 0 < M ∧ ∀ᶠ z in 𝓝 ((0, 0, h0, 1) : Params × Target k × ℝ × ℝ),
      let p := z.1
      let y := z.2.1
      let h := z.2.2.1
      let b := z.2.2.2
      0 < b ∧ p.1 < c p h ∧ (∀ i, tiny p h < a.x y i) ∧ w p h b * M < 1 ∧
      (∀ i, a.r y i < M) ∧ (∀ i, a.v i < a.r y i) ∧ (∀ i j, i < j → a.r y j < a.v i) ∧
      (old p (a.x y) h M).1 < 0 ∧ (∀ i, (old p (a.x y) h (a.v i)).1 < 0) := by
  obtain ⟨M, hM, hMr, hMl⟩ := a.tail_witness
  refine ⟨M, hM, ?_⟩
  let z₀ : Params × Target k × ℝ × ℝ := (0, 0, h0, 1)
  have hp : ContDiffAt ℝ 1 Prod.fst z₀ := contDiffAt_fst
  have hy : ContDiffAt ℝ 1 (fun z ↦ z.2.1) z₀ := contDiffAt_snd.fst
  have hh : ContDiffAt ℝ 1 (fun z ↦ z.2.2.1) z₀ := contDiffAt_snd.snd.fst
  have hb : ContDiffAt ℝ 1 (fun z ↦ z.2.2.2) z₀ := contDiffAt_snd.snd.snd
  have hx := a.xs.comp (f := fun z ↦ z.2.1) z₀ hy
  have hr := contDiffAt_pi.mp (a.rs.comp (f := fun z ↦ z.2.1) z₀ hy)
  have ht := (tiny_smooth hp hh rfl).continuousAt
  have hc : ContinuousAt (fun z ↦ c z.1 z.2.2.1) z₀ :=
    (continuousAt_const.add hp.continuousAt.snd.snd).add
      (hp.continuousAt.snd.fst.mul hh.continuousAt)
  have hw : ContinuousAt (fun z ↦ w z.1 z.2.2.1 z.2.2.2) z₀ :=
    ((ht.mul hp.continuousAt.snd.fst).mul hb.continuousAt).div hc (by simp [z₀, c])
  have low (r : ℝ) (hr0 : 0 < r) (hl : F (a.x 0) r < 0) :
      ∀ᶠ z in 𝓝 z₀, (old z.1 (a.x z.2.1) z.2.2.1 r).1 < 0 :=
    (old_smooth a.hn hp hx hh contDiffAt_const rfl a.pos hr0).continuousAt.fst.eventually_lt
      continuousAt_const (by simpa [z₀, residual] using hl)
  simp only [eventually_and, eventually_all]
  refine ⟨continuousAt_const.eventually_lt hb.continuousAt zero_lt_one,
    hp.continuousAt.fst.eventually_lt hc (by simp [z₀, c]), ?_, ?_, ?_, ?_, ?_,
    low M hM hMl, fun i ↦ low (a.v i) (a.sep i).1 (a.low i)⟩
  · exact fun i ↦ ht.eventually_lt (contDiffAt_pi.mp hx i).continuousAt
      (by simpa [z₀, tiny] using a.pos i)
  · exact (hw.mul continuousAt_const).eventually_lt continuousAt_const (by simp [z₀, w])
  · exact fun i ↦ (hr i).continuousAt.eventually_lt continuousAt_const (hMr i)
  · exact fun i ↦ continuousAt_const.eventually_lt (hr i).continuousAt (a.sep i).2
  · exact fun i j hij ↦ (hr j).continuousAt.eventually_lt continuousAt_const (a.ord i j hij)

end UnivariateML.LomaxScale
