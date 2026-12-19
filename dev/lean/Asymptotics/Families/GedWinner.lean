module

public import Asymptotics.Families.BhattSelector
public import Asymptotics.Families.BhattBlocks
public import Mathlib.NumberTheory.Harmonic.EulerMascheroni

set_option linter.style.header false

/-! # Exponential penalties for the two edges of a uniform GED fit

Use the same marked Poisson arrivals and hard anchors as for Gaussian
smoothing. The displacement on each side is measured inward from its
hard anchor in the mean chart. Each penalty is the exponential of a
linear function of the arrival gap, with the width multiplied by that
side's fixed fraction of the total width.

## Deviations

The side weights must be strictly positive. They need not sum to one.
The hard trial is represented by zero. The result concerns the limiting
criterion. This file gives uniqueness conditional on attainment.
-/

@[expose] public section
open Real Set MeasureTheory Filter Topology

namespace Asymptotics.GedWinner
open BhattRace BhattDepth BhattSigns SmoothingUnique
open BhattExperiment (Good Point smooth gap total side)

noncomputable def loss (x : ℝ) := exp (-eulerMascheroniConstant - x)

theorem loss_pos (x : ℝ) : 0 < loss x := exp_pos _

theorem identifies {d e a b : ℝ} (ha : 0 < a) (hb : 0 < b)
    (u : ℕ → ℝ) (hu : Tendsto u atTop atTop)
    (he : ∀ᶠ n in atTop, loss ((u n - d) / a) / a = loss ((u n - e) / b) / b) :
    d = e ∧ a = b := by
  have h (n : ℕ) (hn : loss ((u n - d) / a) / a = loss ((u n - e) / b) / b) :
      -eulerMascheroniConstant - (u n - d) / a - log a =
        -eulerMascheroniConstant - (u n - e) / b - log b := by
    have H := congrArg log hn
    rwa [log_div (loss_pos _).ne' ha.ne', log_div (loss_pos _).ne' hb.ne',
      loss, loss, log_exp, log_exp] at H
  obtain ⟨n,hn⟩ := he.exists
  obtain ⟨m,hm,hmn⟩ := (he.and (hu.eventually (eventually_gt_atTop (u n)))).exists
  have hs := h n hn
  have ht := h m hm
  have hx : (u m - u n) / a = (u m - u n) / b := by
    rw [sub_div, sub_div]
    simp only [sub_div] at hs ht
    linarith
  have hab : a = b := (mul_left_cancel₀ (sub_pos.mpr hmn).ne'
    ((div_eq_div_iff ha.ne' hb.ne').mp hx)).symm
  subst b
  exact ⟨sub_right_injective ((div_left_inj₀ ha.ne').mp
    (sub_right_injective (sub_left_inj.mp hs))), rfl⟩

noncomputable def kernel : Penalty where
  loss := loss
  score := loss
  derivative z := by
    unfold loss
    simpa using ((hasDerivAt_id' z).const_sub (-eulerMascheroniConstant)).exp
  positive := loss_pos
  decreasing _ _ h := exp_le_exp.mpr (sub_le_sub_left h _)
  identifies := identifies

variable (a : Bool → ℝ) (held : Bool)

noncomputable def penalty (w : Path) (p : Point) (i : ℕ) :=
  loss ((gap held w i - side p.1 (w.1 i)) / (a (w.1 i) * p.2))

noncomputable def limit (w : Path) (p : Point) :=
  if 0 < p.2 then total p.1 - ∑' i, penalty a held w p i else 0

theorem summable (ha : ∀ b, 0 < a b) {w : Path} (hw : Good w) {p : Point} (hp : 0 < p.2) :
    Summable (penalty a held w p) := by
  obtain ⟨C,_,_,hC⟩ := lower hw.2
  let f (b : Bool) (i : ℕ) :=
    loss ((arrival w.2 i - BhattExperiment.base held w b - side p.1 b) / (a b * p.2))
  have hs (b : Bool) : Summable (f b) := by
    let t := a b * p.2
    let A := C + BhattExperiment.base held w b + side p.1 b
    have ht := mul_pos (ha b) hp
    have hr : exp (-(1/10 : ℝ) / t) < 1 :=
      exp_lt_one_iff.mpr (div_neg_of_neg_of_pos (by norm_num) ht)
    refine Summable.of_nonneg_of_le (fun _ ↦ (loss_pos _).le) ?_
      ((summable_geometric_of_lt_one (exp_pos _).le hr).mul_left (loss (-A / t)))
    intro i
    dsimp only [f, loss]
    rw [← exp_nat_mul, ← exp_add, exp_le_exp]
    change -_ - _ / t ≤ _
    dsimp only [A]
    have htp : 0 < t := ht
    field_simp
    linarith only [hC i]
  refine Summable.of_nonneg_of_le (fun _ ↦ (loss_pos _).le) ?_ ((hs true).add (hs false))
  intro i
  change f (w.1 i) i ≤ f true i + f false i
  cases w.1 i
  · exact le_add_of_nonneg_left (loss_pos _).le
  · exact le_add_of_nonneg_right (loss_pos _).le

noncomputable def experiment (ha : ∀ b, 0 < a b) {V : Path → ℝ} (hm : Measurable V)
    (hopt : ∀ w, Good w → IsLUB (limit a held w '' insert (0 : Point) (smooth held)) (V w)) :
    Experiment law Bool (0 : Point) (smooth held) (limit a held) V where
  line i := BhattUnique.line i.1 i.2
  mark w b i := 2 * gap held w (BhattUnique.rank w.1 b i)
  diverges := BhattExperiment.good_ae.mono fun _ hw ↦ BhattUnique.diverges hw held
  admissible := BhattExperiment.good_ae.mono fun _ hw _ ↦ hw
  kernel _ := kernel
  r := a
  r_pos := ha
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
    let k := BhattUnique.rank w.1 b i
    have h := gain_change (total p.1) k (summable a held ha hw hp.1) (summable a held ha hy hp.1)
      (fun j hj ↦ by
        unfold penalty
        rw [BhattUnique.gap_move hw, ite_eq_right (Ne.symm hj), zero_div, add_zero]
        rfl)
    rw [limit, limit, ite_eq_left hp.1, ite_eq_left hp.1, h]
    have hs : w.1 k = b := idx_sign hw.1 _ _
    unfold penalty
    rw [BhattUnique.gap_move hw, ite_eq_left (show BhattUnique.rank w.1 b i = k from rfl), hs,
      show ((BhattUnique.line b i).shift w u).1 k = b from hs]
    simp only [kernel, k]
    congr 2
    · congr 1; ring
    · ring


open BhattSelector (encode encode_measurable)

theorem loss_continuous : Continuous loss := by unfold loss; fun_prop

theorem term_eq (w : Path) (p : Point) :
    BhattSelector.term loss a (encode held w) p = penalty a held w p := by
  funext i
  unfold BhattSelector.term encode penalty side
  cases w.1 i <;> simp [div_eq_mul_inv] <;> congr 1 <;> ring

theorem F_eq (w : Path) : BhattSelector.F loss a (encode held w) = limit a held w := by
  funext p
  simp only [BhattSelector.F, term_eq, limit]

theorem limit_usc (ha : ∀ b, 0 < a b) {w : Path} (hw : Good w) :
    UpperSemicontinuousOn (limit a held w) (smooth held) :=
  BhattSelector.limit_usc loss_continuous (fun _ ↦ (loss_pos _).le) held (F_eq a held)
    fun p hp ↦ by rw [term_eq]; exact summable a held ha hw hp.1

noncomputable def choice (ha : ∀ b, 0 < a b) :=
  (BhattSelector.exists_winner loss_continuous (fun _ ↦ (loss_pos _).le) held (F_eq a held)
    fun _ hw p hp ↦ by rw [term_eq]; exact summable a held ha hw hp.1).some

noncomputable def winner (ha : ∀ b, 0 < a b) := (choice a held ha).pick

theorem measurable_winner (ha : ∀ b, 0 < a b) : Measurable (winner a held ha) :=
  (choice a held ha).measurable

noncomputable def value (ha : ∀ b, 0 < a b) (w : Path) := limit a held w (winner a held ha w)

theorem measurable_value (ha : ∀ b, 0 < a b) : Measurable (value a held ha) := by
  change Measurable (fun w ↦ limit a held w (winner a held ha w))
  simp only [← F_eq]
  exact (BhattSelector.measurable_F _ _ loss_continuous).comp
    ((encode_measurable held).prodMk (measurable_winner a held ha))

end Asymptotics.GedWinner
