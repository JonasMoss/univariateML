module
public import Asymptotics.Families.BhattUnique

set_option linter.style.header false

/-! # A measurable two-edge decision

Encode each arrival by its gap above the hard fit and a zero-one
coordinate selecting the relevant displacement. This keeps the
partial sums continuous even though finding the first mark of each
sign need only be measurable.

## Deviations

The rule is optimal on good paths when a maximizer exists. Attainment
will follow from the finite-sample window.
-/

@[expose] public section
open Real Set MeasureTheory Filter Topology

namespace Asymptotics.BhattSelector
open BhattRace BhattDepth BhattSigns BhattExperiment LeftEMGEdgeRace

theorem base_measurable (held b : Bool) : Measurable fun w ↦ base held w b := by
  have ha : Measurable (fun z : (ℕ → ℝ) × ℕ ↦ arrival z.1 z.2) :=
    measurable_from_prod_countable_left fun k ↦ by simp only [arrival]; fun_prop
  apply ha.comp (f := fun w : Path ↦ (w.2, anchor held w.1 b))
  refine measurable_snd.prodMk ?_
  cases held
  · exact (first_measurable b).comp measurable_fst
  · exact measurable_const

abbrev Data := ℕ → ℝ × ℝ

noncomputable def encode (held : Bool) (w : Path) : Data :=
  fun i ↦ (gap held w i, if w.1 i then 1 else 0)

theorem encode_measurable (held : Bool) : Measurable (encode held) := by
  apply Measurable.of_eval
  intro i
  have hm : MeasurableSet {w : Path | w.1 i = true} :=
    measurableSet_eq_fun ((measurable_pi_apply i).comp measurable_fst) measurable_const
  unfold encode gap
  refine Measurable.prodMk (Measurable.sub (by unfold arrival; fun_prop) ?_)
    (Measurable.ite hm measurable_const measurable_const)
  have he : (fun w : Path ↦ base held w (w.1 i)) =
      fun w ↦ if w.1 i then base held w true else base held w false := by
    ext w
    cases w.1 i <;> rfl
  rw [he]
  exact Measurable.ite hm (base_measurable held _) (base_measurable held _)

noncomputable def term (x : Data) (p : Point) (i : ℕ) :=
  loss (((x i).1 - ((x i).2 * p.1.1 + (1 - (x i).2) * p.1.2)) / p.2)

theorem term_eq (held : Bool) (w : Path) (p : Point) :
    term (encode held w) p = penalty held w p := by
  ext i
  unfold term encode penalty side
  cases w.1 i <;> simp

noncomputable def F (x : Data) (p : Point) :=
  if 0 < p.2 then total p.1 - ∑' i, term x p i else 0

theorem F_eq (held : Bool) (w : Path) : F (encode held w) = limit held w := by
  funext p
  simp only [F, term_eq, limit]

theorem measurable_F : Measurable (Function.uncurry F) := by
  unfold Function.uncurry F total
  refine Measurable.ite (measurableSet_lt measurable_const measurable_snd.snd)
    (Measurable.sub (by fun_prop) (Measurable.tsum fun i ↦ ?_)) measurable_const
  unfold term
  exact loss_continuous.measurable.comp (by fun_prop)

noncomputable def envelope (x : Data) (p : Point) : EReal :=
  ⨅ n : ℕ, ((total p.1 - ∑ i ∈ Finset.range n, term x p i : ℝ) : EReal)

theorem usc (held : Bool) :
    UpperSemicontinuousOn (Function.uncurry envelope) (univ ×ˢ smooth held) := by
  apply upperSemicontinuousOn_iInf (f := fun n (z : Data × Point) ↦
    ((total z.2.1 - ∑ i ∈ Finset.range n, term z.1 z.2 i : ℝ) : EReal))
  intro n
  apply ContinuousOn.upperSemicontinuousOn
  apply continuous_coe_real_ereal.comp_continuousOn
  intro z hz
  have hp : 0 < z.2.2 := hz.2.1
  have hl := loss_continuous
  apply ContinuousAt.continuousWithinAt
  unfold total term
  fun_prop (disch := exact hp.ne')

theorem envelope_eq {w : Path} (hw : Good w) (held : Bool) (p : Point) (hp : p ∈ smooth held) :
    envelope (encode held w) p = F (encode held w) p := by
  simp only [envelope, F, term_eq, ite_eq_left hp.1]
  apply iInf_eq_of_tendsto
  · intro a b hab
    apply EReal.coe_le_coe
    apply sub_le_sub_left
    exact Finset.sum_le_sum_of_subset_of_nonneg (Finset.range_subset_range.mpr hab)
      (fun _ _ _ ↦ loss_nonneg _)
  · exact (continuous_coe_real_ereal.tendsto _).comp
      ((summable hw held hp.1).hasSum.tendsto_sum_nat.const_sub _)

theorem smooth_sigma (held : Bool) : IsSigmaCompact (smooth held) := by
  let f (p : Point) : Point := ((p.1.1, if held then p.1.1 else p.1.2), exp p.2)
  have he : smooth held = range f := by
    ext p
    constructor
    · intro hp
      refine ⟨(p.1, log p.2), Prod.ext (Prod.ext rfl ?_) (exp_log hp.1)⟩
      change (if held then p.1.1 else p.1.2) = p.1.2
      split
      · exact hp.2 ‹_›
      · rfl
    · rintro ⟨q,rfl⟩
      exact ⟨exp_pos _, fun h ↦ (ite_eq_left h).symm⟩
  rw [he]
  apply isSigmaCompact_range
  unfold f
  cases held <;> simp only [Bool.false_eq_true, ↓reduceIte] <;> fun_prop

theorem choose (held : Bool) :
    ∃ a : Path → Point, Measurable a ∧ ∀ w, a w ∈ insert 0 (smooth held) ∧
      (Good w → (∃ p ∈ insert 0 (smooth held), IsMaxOn (limit held w) (insert 0 (smooth held)) p) →
        IsMaxOn (limit held w) (insert 0 (smooth held)) (a w)) := by
  obtain ⟨a, ha, hw⟩ := SmoothingWinner.selector (0 : Point) (smooth_sigma held)
    ⟨((0,0),1), one_pos, fun _ ↦ rfl⟩ measurable_F (usc held)
  refine ⟨a ∘ encode held, ha.comp (encode_measurable held), fun w ↦ ⟨(hw _).1, ?_⟩⟩
  rw [← F_eq]
  exact fun hg he ↦ ((hw _).2 (envelope_eq hg held) he).1

noncomputable def winner (held : Bool) := (choose held).choose

theorem measurable_winner (held : Bool) : Measurable (winner held) := (choose held).choose_spec.1

noncomputable def value (held : Bool) (w : Path) := limit held w (winner held w)

theorem measurable_value (held : Bool) : Measurable (value held) := by
  change Measurable (fun w ↦ limit held w (winner held w))
  simp only [← F_eq]
  exact measurable_F.comp ((encode_measurable held).prodMk (measurable_winner held))

end Asymptotics.BhattSelector
