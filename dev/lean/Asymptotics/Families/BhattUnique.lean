module

public import Asymptotics.Families.BhattExperiment

set_option linter.style.header false

/-! # Identifying a shared width from labelled arrivals

Conditional on the signs, move a single arrival past the first two
marks of its own sign. Neither hard endpoint moves. The resulting
Gaussian scores identify the common width and both displacements.

## Deviations

This theorem takes the measurable optimal value as input. Attainment
and construction of the selector are separate.
-/

@[expose] public section
open Set MeasureTheory ProbabilityTheory Filter Topology

namespace Asymptotics.BhattUnique
open BhattRace BhattDepth BhattSigns BhattExperiment SmoothingUnique

noncomputable def rank (s : ℕ → Bool) (b : Bool) (i : ℕ) := idx s b (i + 2)

noncomputable def L (s : ℕ → Bool) (b : Bool) (i : ℕ) :=
  LeftEMGEdgeUnique.line LeftEMGEdgeWindow.gap_upper_ae (rank s b i - 2)

noncomputable def line (b : Bool) (i : ℕ) : Line law where
  shift w t := (w.1, (L w.1 b i).shift w.2 t)
  measurable_shift t := by
    have hm : Measurable fun z : (ℕ → ℝ) × ℕ ↦
        (LeftEMGEdgeUnique.line LeftEMGEdgeWindow.gap_upper_ae (z.2 - 2)).shift z.1 t :=
      measurable_from_prod_countable_left fun k ↦
        (LeftEMGEdgeUnique.line LeftEMGEdgeWindow.gap_upper_ae (k - 2)).measurable_shift t
    exact measurable_fst.prodMk (hm.comp (measurable_snd.prodMk
      ((idx_measurable b (i + 2)).comp measurable_fst)))
  zero_shift w := Prod.ext rfl ((L w.1 b i).zero_shift _)
  add_shift w u t := Prod.ext rfl ((L w.1 b i).add_shift _ u t)
  good := {w | Good w}
  open_fiber w hw := by
    change IsOpen {t | BhattSigns.good w.1 ∧ (L w.1 b i).shift w.2 t ∈ LeftEMGEdgeUnique.good}
    simp only [hw.1, true_and]
    exact (L w.1 b i).open_fiber w.2 hw.2
  transfer S hS h := by
    apply (Measure.ae_prod_iff_ae_ae hS).mpr
    filter_upwards [BhattSigns.good_ae] with s hs
    apply (L s b i).transfer ((fun x ↦ (s,x)) ⁻¹' S)
      (hS.preimage (measurable_const.prodMk measurable_id))
    intro x hx
    filter_upwards [h (s,x) ⟨hs,hx⟩] with t ht using fun hg ↦ ht ⟨hs,hg⟩

private theorem shifted {w : Path} (hw : Good w) (b : Bool) (i : ℕ) (u : ℝ) (k : ℕ) :
    arrival ((line b i).shift w u).2 k =
      arrival w.2 k + (if rank w.1 b i = k then u else 0) / 2 := by
  have hr : i + 2 ≤ rank w.1 b i := (idx_strictMono hw.1 b).id_le _
  let r := rank w.1 b i
  change arrival (move (r - 2 + 2) (r - 2 + 3) w.2 u) k = _
  rw [show r - 2 + 2 = r by unfold r; omega, show r - 2 + 3 = r + 1 by unfold r; omega]
  unfold arrival
  rw [arrival_move, add_div]

theorem gap_move {w : Path} (hw : Good w) (held b : Bool) (i : ℕ) (u : ℝ) (k : ℕ) :
    gap held ((line b i).shift w u) k =
      gap held w k + (if rank w.1 b i = k then u else 0) / 2 := by
  have hne : rank w.1 b i ≠ anchor held w.1 (w.1 k) := by
    cases held
    · change idx w.1 b (i + 2) ≠ idx w.1 (w.1 k) 0
      intro he
      have hb : b = w.1 k := (idx_sign hw.1 b _).symm.trans
        ((congrArg w.1 he).trans (idx_sign hw.1 _ _))
      rw [← hb] at he
      have := (idx_strictMono hw.1 b).injective he
      omega
    · have hr : i + 2 ≤ rank w.1 b i := (idx_strictMono hw.1 b).id_le _
      change rank w.1 b i ≠ 0
      omega
  unfold gap base
  change arrival ((line b i).shift w u).2 k -
    arrival ((line b i).shift w u).2 (anchor held w.1 (w.1 k)) = _
  rw [shifted hw, shifted hw, ite_eq_right hne]
  ring

theorem diverges {w : Path} (hw : Good w) (held b : Bool) :
    Tendsto (fun i ↦ 2 * gap held w (rank w.1 b i)) atTop atTop := by
  obtain ⟨C,_,_,hC⟩ := lower hw.2
  apply tendsto_atTop.2
  intro a
  obtain ⟨N,hN⟩ := exists_nat_gt (10 * (a / 2 + C + base held w b))
  filter_upwards [eventually_ge_atTop N] with i hi
  have hr : i + 2 ≤ rank w.1 b i := (idx_strictMono hw.1 b).id_le _
  have hle : (N : ℝ) ≤ rank w.1 b i := Nat.cast_le.mpr (by omega)
  unfold gap
  rw [show w.1 (rank w.1 b i) = b from idx_sign hw.1 _ _]
  linarith [hC (rank w.1 b i)]

noncomputable def experiment (held : Bool) {V : Path → ℝ} (hm : Measurable V)
    (hopt : ∀ w, Good w → IsLUB (limit held w '' insert (0 : Point) (smooth held)) (V w)) :
    Experiment law Bool (0 : Point) (smooth held) (limit held) V where
  line i := line i.1 i.2
  mark w b i := 2 * gap held w (rank w.1 b i)
  diverges := BhattExperiment.good_ae.mono fun _ hw ↦ diverges hw held
  admissible := BhattExperiment.good_ae.mono fun _ hw _ ↦ hw
  kernel _ := LeftEMGEdgeKernel.gaussian
  r _ := 1
  r_pos _ := one_pos
  d p b := 2 * side p.1 b
  t p := 2 * p.2
  t_pos _ hp := mul_pos two_pos hp.1
  separate h := lt_irrefl _ h.1
  injective p _ q _ hd ht := by
    have hl : 2 * p.1.1 = 2 * q.1.1 := congrFun hd true
    have hr : 2 * p.1.2 = 2 * q.1.2 := congrFun hd false
    exact Prod.ext (Prod.ext (by linarith) (by linarith)) (by linarith)
  measurable := hm
  optimum _ w hw := hopt w hw
  hard _ _ _ := by simp [limit]
  change b i w hw p hp u hy := by
    change Good w at hw
    let k := rank w.1 b i
    have h := gain_change (total p.1) k (summable hw held hp.1) (summable hy held hp.1)
      (fun j hj ↦ by
        unfold penalty
        rw [gap_move hw, ite_eq_right (Ne.symm hj), zero_div, add_zero]
        rfl)
    rw [limit, limit, ite_eq_left hp.1, ite_eq_left hp.1, h]
    have hs : w.1 k = b := idx_sign hw.1 _ _
    unfold penalty
    rw [gap_move hw, ite_eq_left (show rank w.1 b i = k from rfl), hs,
      show ((line b i).shift w u).1 k = b from hs]
    simp only [LeftEMGEdgeKernel.gaussian, one_mul, k]
    congr 2
    · congr 1; ring
    · ring

end Asymptotics.BhattUnique
