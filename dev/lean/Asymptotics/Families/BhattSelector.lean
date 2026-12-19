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

/-! ### Two-edge series criteria

The penalty of an arrival uses the displacement of its side and that
side's width weight `a`. Gaussian smoothing has unit weights. -/

variable (ψ : ℝ → ℝ) (a : Bool → ℝ)

noncomputable def term (x : Data) (p : Point) (i : ℕ) :=
  ψ (((x i).1 - ((x i).2 * p.1.1 + (1 - (x i).2) * p.1.2)) *
    ((x i).2 * (a true)⁻¹ + (1 - (x i).2) * (a false)⁻¹) / p.2)

noncomputable def F (x : Data) (p : Point) :=
  if 0 < p.2 then total p.1 - ∑' i, term ψ a x p i else 0

theorem measurable_F (hψ : Continuous ψ) : Measurable (Function.uncurry (F ψ a)) := by
  unfold Function.uncurry F total
  refine Measurable.ite (measurableSet_lt measurable_const measurable_snd.snd)
    (Measurable.sub (by fun_prop) (Measurable.tsum fun i ↦ ?_)) measurable_const
  unfold term
  exact hψ.measurable.comp (by fun_prop)

theorem term_continuousOn (hψ : Continuous ψ) (held : Bool) (i : ℕ) :
    ContinuousOn (fun z : Data × Point ↦ term ψ a z.1 z.2 i) (univ ×ˢ smooth held) := by
  intro z hz
  have hp : 0 < z.2.2 := hz.2.1
  apply ContinuousAt.continuousWithinAt
  unfold term
  fun_prop (disch := exact hp.ne')

variable {ψ a}

/-- A two-edge series criterion with a continuous nonnegative loss has a
measurable winner on good paths where its maximum is attained. -/
theorem exists_winner (hψ : Continuous ψ) (h0 : ∀ z, 0 ≤ ψ z) (held : Bool)
    {L : Path → Point → ℝ} (hL : ∀ w, F ψ a (encode held w) = L w)
    (hs : ∀ w, Good w → ∀ p ∈ smooth held, Summable (term ψ a (encode held w) p)) :
    Nonempty (SmoothingWinner.Winner (fun _ ↦ insert (0 : Point) (smooth held))
      {w | Good w ∧ ∃ p ∈ insert 0 (smooth held), IsMaxOn (L w) (insert 0 (smooth held)) p} L) := by
  obtain ⟨W⟩ := SmoothingWinner.series_winner (0 : Point) (smooth_sigma held)
    ⟨((0,0),1), one_pos, fun _ ↦ rfl⟩ (measurable_F ψ a hψ) (b := fun p ↦ total p.1)
    (by unfold total; fun_prop : Continuous fun p : Point ↦ total p.1).continuousOn
    (term_continuousOn ψ a hψ held) (fun _ _ _ ↦ h0 _) (G := {x | _ ∧ _}) fun _ hx ↦ hx
  exact ⟨W.comp (encode_measurable held) fun w ⟨hw, hex⟩ ↦
    ⟨⟨fun p hp ↦ ⟨hs w hw p hp, by rw [F, if_pos hp.1]⟩, by rwa [hL]⟩, hL w⟩⟩

/-- On a good path the criterion is upper semicontinuous on the positive widths. -/
theorem limit_usc (hψ : Continuous ψ) (h0 : ∀ z, 0 ≤ ψ z) (held : Bool)
    {L : Path → Point → ℝ} (hL : ∀ w, F ψ a (encode held w) = L w) {w : Path}
    (hs : ∀ p ∈ smooth held, Summable (term ψ a (encode held w) p)) :
    UpperSemicontinuousOn (L w) (smooth held) :=
  SmoothingWinner.series_usc (b := fun p ↦ total p.1)
    (by unfold total; fun_prop : Continuous fun p : Point ↦ total p.1).continuousOn
    (term_continuousOn ψ a hψ held) (fun _ _ ↦ h0 _)
    fun p hp ↦ ⟨hs p hp, by rw [← hL, F, if_pos hp.1]⟩

theorem term_eq (held : Bool) (w : Path) (p : Point) :
    term loss (fun _ ↦ 1) (encode held w) p = penalty held w p := by
  ext i
  unfold term encode penalty side
  cases w.1 i <;> simp

theorem F_eq (held : Bool) (w : Path) : F loss (fun _ ↦ 1) (encode held w) = limit held w := by
  funext p
  simp only [F, term_eq, limit]

noncomputable def choice (held : Bool) :=
  (exists_winner loss_continuous loss_nonneg held (F_eq held) fun _ hw p hp ↦ by
    rw [term_eq]; exact summable hw held hp.1).some

noncomputable def winner (held : Bool) := (choice held).pick

theorem measurable_winner (held : Bool) : Measurable (winner held) := (choice held).measurable

noncomputable def value (held : Bool) (w : Path) := limit held w (winner held w)

theorem measurable_value (held : Bool) : Measurable (value held) := by
  change Measurable (fun w ↦ limit held w (winner held w))
  simp only [← F_eq]
  exact (measurable_F _ _ loss_continuous).comp
    ((encode_measurable held).prodMk (measurable_winner held))

end Asymptotics.BhattSelector
