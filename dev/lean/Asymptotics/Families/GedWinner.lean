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


open BhattSelector (Data encode encode_measurable smooth_sigma)

noncomputable def term (x : Data) (p : Point) (i : ℕ) :=
  loss (((x i).1 - ((x i).2 * p.1.1 + (1 - (x i).2) * p.1.2)) *
    ((x i).2 * (a true)⁻¹ + (1 - (x i).2) * (a false)⁻¹) / p.2)

theorem term_eq (w : Path) (p : Point) :
    term a (encode held w) p = penalty a held w p := by
  funext i
  unfold term encode penalty side
  cases w.1 i <;> simp [div_eq_mul_inv] <;> congr 1 <;> ring

noncomputable def F (x : Data) (p : Point) :=
  if 0 < p.2 then total p.1 - ∑' i, term a x p i else 0

theorem F_eq (w : Path) : F a (encode held w) = limit a held w := by
  funext p
  simp only [F, term_eq, limit]

theorem measurable_F : Measurable (Function.uncurry (F a)) := by
  unfold Function.uncurry F total
  refine Measurable.ite (measurableSet_lt measurable_const measurable_snd.snd)
    (Measurable.sub (by fun_prop) (Measurable.tsum fun i ↦ ?_)) measurable_const
  unfold term loss
  fun_prop

noncomputable def envelope (x : Data) (p : Point) : EReal :=
  ⨅ n : ℕ, ((total p.1 - ∑ i ∈ Finset.range n, term a x p i : ℝ) : EReal)

theorem usc :
    UpperSemicontinuousOn (Function.uncurry (envelope a)) (univ ×ˢ smooth held) := by
  apply upperSemicontinuousOn_iInf (f := fun n (z : Data × Point) ↦
    ((total z.2.1 - ∑ i ∈ Finset.range n, term a z.1 z.2 i : ℝ) : EReal))
  intro n
  apply ContinuousOn.upperSemicontinuousOn
  apply continuous_coe_real_ereal.comp_continuousOn
  intro z hz
  have hp : 0 < z.2.2 := hz.2.1
  apply ContinuousAt.continuousWithinAt
  unfold total term loss
  fun_prop (disch := exact hp.ne')

theorem envelope_eq (ha : ∀ b, 0 < a b) {w : Path} (hw : Good w)
    (p : Point) (hp : p ∈ smooth held) :
    envelope a (encode held w) p = F a (encode held w) p := by
  simp only [envelope, F, term_eq, ite_eq_left hp.1]
  apply iInf_eq_of_tendsto
  · intro j k hjk
    apply EReal.coe_le_coe
    apply sub_le_sub_left
    exact Finset.sum_le_sum_of_subset_of_nonneg (Finset.range_subset_range.mpr hjk)
      (fun _ _ _ ↦ (loss_pos _).le)
  · exact (continuous_coe_real_ereal.tendsto _).comp
      ((summable a held ha hw hp.1).hasSum.tendsto_sum_nat.const_sub _)

theorem choose (ha : ∀ b, 0 < a b) :
    ∃ g : Path → Point, Measurable g ∧ ∀ w, g w ∈ insert 0 (smooth held) ∧
      (Good w → (∃ p ∈ insert 0 (smooth held),
        IsMaxOn (limit a held w) (insert 0 (smooth held)) p) →
        IsMaxOn (limit a held w) (insert 0 (smooth held)) (g w)) := by
  obtain ⟨g, hg, hw⟩ := SmoothingWinner.selector (0 : Point) (smooth_sigma held)
    ⟨((0,0),1), one_pos, fun _ ↦ rfl⟩ (measurable_F a) (usc a held)
  refine ⟨g ∘ encode held, hg.comp (encode_measurable held), fun w ↦ ⟨(hw _).1, ?_⟩⟩
  rw [← F_eq]
  exact fun h he ↦ ((hw _).2 (envelope_eq a held ha h) he).1

noncomputable def winner (ha : ∀ b, 0 < a b) := (choose a held ha).choose

theorem measurable_winner (ha : ∀ b, 0 < a b) : Measurable (winner a held ha) :=
  (choose a held ha).choose_spec.1

noncomputable def value (ha : ∀ b, 0 < a b) (w : Path) := limit a held w (winner a held ha w)

theorem measurable_value (ha : ∀ b, 0 < a b) : Measurable (value a held ha) := by
  change Measurable (fun w ↦ limit a held w (winner a held ha w))
  simp only [← F_eq]
  exact (measurable_F a).comp ((encode_measurable held).prodMk (measurable_winner a held ha))

end Asymptotics.GedWinner
