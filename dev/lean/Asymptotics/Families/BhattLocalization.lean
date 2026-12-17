module

public import Asymptotics.Families.BhattMoving
public import Asymptotics.Families.BhattBlocks
public import Asymptotics.Families.BhattWindow

set_option linter.style.header false

/-! # A compact window for both uniform Bhattacharjee experiments

On each good marked path, a smooth fit competing with the shortest hard
interval pays for every prefix of the near-edge losses on both sides.
The paired bound then confines its displacements and separates its width
from zero. With a held centre the common displacement allows either side
to supply the first, binding mark.

## Deviations

The comparison is made inside the local chart. The result does not
assume existence or uniqueness of a global maximizer.
-/

public section

open Real Set Filter Topology

namespace Asymptotics.BhattLocalization

open BhattRace (Path)
open BhattSigns BhattDepth BhattExperiment BhattBlocks BhattMoving
open LeftEMGEdgeRace (loss loss_nonneg)
open Finset (range)

variable {w : Path} {held : Bool} {p : Point} {n : ℕ}

private theorem binding (w : Path) (n : ℕ) (hp : p ∈ smooth held) :
    (p.1.2 ≤ p.1.1 ∧ y held w n true 0 = 0) ∨
      (p.1.1 ≤ p.1.2 ∧ y held w n false 0 = 0) := by
  cases held
  · rcases le_total p.1.2 p.1.1 with h | h
    · exact Or.inl ⟨h, by simp [y, start, anchor, first]⟩
    · exact Or.inr ⟨h, by simp [y, start, anchor, first]⟩
  · have h := hp.2 rfl
    have hzero : idx w.1 (w.1 0) 0 = 0 := Nat.eq_zero_of_le_zero (first_le rfl)
    cases he : w.1 0 with
    | false =>
      rw [he] at hzero
      exact Or.inr ⟨h.le, by simp [y, start, anchor, hzero]⟩
    | true =>
      rw [he] at hzero
      exact Or.inl ⟨h.ge, by simp [y, start, anchor, hzero]⟩

private theorem drift_bound {b d : ℝ} (hn : 0 < (n : ℝ)) (hb : b < (n : ℝ))
    (hd : b + d ≤ (n : ℝ) / 4096) (hg : 0 ≤ drift n b d) :
    drift n b d ≤ 11 / 10 * d := by
  have he : 0 < (n : ℝ) - b - d := by linarith
  have h := drift_le hb (by linarith only [he] : b + d < (n : ℝ))
  have hmul := (le_div_iff₀ he).mp (hg.trans h)
  rw [zero_mul] at hmul
  have hd' := nonneg_of_mul_nonneg_right hmul hn
  refine h.trans ((div_le_iff₀ he).mpr ?_)
  have h' : (n : ℝ) ≤ 11 / 10 * (n - b - d) := by linarith
  linarith only [mul_le_mul_of_nonneg_right h' hd']

private theorem prefix_bound (hw : Good w) (hn : 0 < (n : ℝ)) (hb : hard held w n < n)
    (hp : p ∈ chart held w n) (hs : 0 ≤ sample held w n p)
    {m : ℕ} (hi : ∀ b i, i < m → idx w.1 b i < n) :
    (∑ i ∈ range m, loss ((y held w n true i - p.1.1) / p.2)) +
      (∑ i ∈ range m, loss ((y held w n false i - p.1.2) / p.2)) ≤
      11 / 10 * (p.1.1 + p.1.2) := by
  let f (i : ℕ) := loss ((depth n i w.2 - offset held w n p (w.1 i)) / p.2)
  have hf (i : ℕ) : 0 ≤ f i := loss_nonneg _
  have htotal : ∑ i ∈ range n, f i ≤ drift n (hard held w n) (total p.1) := by
    rw [sample, ite_eq_left hp.1.1] at hs
    refine le_trans ?_ (neg_le_iff_add_nonneg.mpr hs)
    rw [← Finset.sum_neg_distrib]
    refine Finset.sum_le_sum fun i _ ↦ ?_
    have h : offset held w n p (w.1 i) + offset held w n p (!w.1 i) < (n : ℝ) := by
      have h' : hard held w n + total p.1 < (n : ℝ) := by linarith only [hp.2, hn]
      unfold hard total at h'
      cases w.1 i <;> simp [offset, side] <;> linarith only [h']
    exact neg_le_neg (BhattMass.log_le hp.1.1 h)
  have hprefix := prefix_le hw.1 (f := f) (fun i _ ↦ hf i) hi
  have hrow (b : Bool) (i : ℕ) :
      f (idx w.1 b i) = loss ((y held w n b i - side p.1 b) / p.2) := by
    unfold f y offset
    rw [idx_sign hw.1, sub_add_eq_sub_sub]
  simp only [hrow, side, Bool.false_eq_true, ↓reduceIte] at hprefix
  exact (hprefix.trans htotal).trans
    (drift_bound hn hb hp.2 ((Finset.sum_nonneg fun i _ ↦ hf i).trans htotal))

private theorem room (hw : Good w) (held : Bool) (D : ℝ) :
    ∀ᶠ n : ℕ in atTop, hard held w n + D ≤ (n : ℝ) / 4096 := by
  let B := base held w true + base held w false + 1
  have h : Tendsto (hard held w) atTop (𝓝 (base held w true + base held w false)) :=
    (start_limit hw held true).add (start_limit hw held false)
  filter_upwards [h.eventually (gt_mem_nhds (show base held w true + base held w false < B
    from lt_add_one _)), tendsto_natCast_atTop_atTop.eventually
      (eventually_ge_atTop (4096 * (B + D)))] with n hn hD
  linarith only [hn, hD]

/-- The same compact-window criterion holds with either a fixed or a free centre. -/
theorem localization (hw : Good w) (held : Bool) :
    ∃ K : Set Point, SmoothingWinner.Window (0 : Point) (chart held w) (sample held w)
      (smooth held) (limit held w) K ∧
      ∀ᶠ n in atTop, K ⊆ chart held w n ∧ ContinuousOn (sample held w n) K := by
  obtain ⟨A, hA, hupper⟩ := BhattBlocks.upper hw held
  obtain ⟨J, M, ε, _, hε, hwin⟩ := BhattWindow.window hA
  let K : Set Point := ((Icc (-M) M ×ˢ Icc (-M) M) ×ˢ Icc ε M) ∩
    {p | held = true → p.1.1 = p.1.2}
  have hK : IsCompact K := by
    apply ((isCompact_Icc.prod isCompact_Icc).prod isCompact_Icc).inter_right
    cases held
    · simp
    · simp only [true_implies]
      exact isClosed_eq (by fun_prop) (by fun_prop)
  have hS : K ⊆ smooth held := fun _ hp ↦ ⟨hε.trans_le hp.1.2.1, hp.2⟩
  have hhard : ∀ᶠ n : ℕ in atTop, 0 < hard held w n ∧ hard held w n < n := by
    filter_upwards [room hw held 0, eventually_gt_atTop (anchor held w.1 true),
      eventually_gt_atTop (anchor held w.1 false)] with n hn hl hr
    have h : 0 < hard held w n := add_pos (depth_pos hw.2 hl) (depth_pos hw.2 hr)
    exact ⟨h, by linarith only [hn, h]⟩
  refine ⟨K, ⟨hK, hS, by simp [smooth], by simp [limit], ?_, ?_, ?_⟩, ?_⟩
  · filter_upwards [hupper, hhard, eventually_ge_atTop (256 * (J + 1))] with n hu hb hn
    refine ⟨by simp [sample], ?_⟩
    intro p hp hs
    have hcut : (p.1.1 + p.1.2) / 2 ≤ ((n / 256 : ℕ) : ℝ) / 4 := by
      have h : (n : ℝ) ≤ 512 * ((n / 256 : ℕ) : ℝ) := by
        exact_mod_cast (show n ≤ 512 * (n / 256) by omega)
      have ht := hp.2
      unfold total at ht
      linarith only [h, ht, hb.1, Nat.cast_nonneg (α := ℝ) n]
    obtain ⟨hl, hr, ht⟩ := hwin (n / 256) p.1.1 p.1.2 p.2
      (y held w n true) (y held w n false) (by omega) hp.1.1
      (fun i hi ↦ (hu true i hi).2) (fun i hi ↦ (hu false i hi).2)
      (binding w n hp.1) (fun m hm ↦ prefix_bound hw (hb.1.trans hb.2) hb.2 hp hs
        (fun b i hi ↦ (hu b i (hi.trans_le hm)).1)) hcut
    exact ⟨⟨⟨abs_le.mp hl, abs_le.mp hr⟩, ht⟩, hp.1.2⟩
  · intro p hp
    exact ⟨(room hw held (total p.1)).mono fun _ h ↦ ⟨hp, h⟩,
      moving hw held tendsto_id hp.1 (tendsto_const_nhds (x := p))⟩
  · intro u hu z p hp hz
    exact moving hw held hu (hS hp).1 hz
  · filter_upwards [room hw held (M + M), hhard] with n hn hb
    have hsub : K ⊆ chart held w n := fun p hp ↦ ⟨hS hp,
      (add_le_add le_rfl (add_le_add hp.1.1.1.2 hp.1.1.2.2)).trans hn⟩
    exact ⟨hsub, (continuousOn_chart held (Nat.cast_pos.mp (hb.1.trans hb.2)) hb.2).mono hsub⟩

end Asymptotics.BhattLocalization

end
