module

public import Asymptotics.Families.LeftEMGEdgeDiameter
public import Asymptotics.Families.SkewNormalChart
import TauCeti.Data.Fin.Tuple.OrderStatistic

set_option linter.style.header false

/-! # Measurable selection and comparison of skew-normal chart maximizers

Sorting the data makes the reference choice symmetric. At exact ties it
prefers the hard fit. Measuring the diameter including the hard decision
allows comparisons with other choices, even ones that depend on the
order of the observations.

## Deviations

The selector maximizes the localized objective when its maximum exists.
The true scale enters the chart and its variance floor. The unrestricted
global fit is connected to this chart separately.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory

namespace Asymptotics.SkewNormalSelection
open SkewNormalChart LeftEMGEdgeWindow

variable {b : ℝ} {n : ℕ}

private theorem chart_nonempty (n : ℕ) : (chart n).Nonempty :=
  ⟨(0, 1), zero_lt_one, by change (0 : ℝ) ≤ n / 40; positivity⟩

theorem exists_fit (hb : 0 < b) (n : ℕ) :
    ∃ f : (Fin n → ℝ) → Point, Measurable f ∧ ∀ y, f y ∈ insert 0 (chart n) ∧
      ((∃ p ∈ insert (0 : Point) (chart n), IsMaxOn (objective b n y) (insert 0 (chart n)) p) →
        IsMaxOn (objective b n y) (insert 0 (chart n)) (f y) ∧
        (f y = 0 ↔ IsMaxOn (objective b n y) (insert 0 (chart n)) 0)) := by
  have hc : ContinuousOn (Function.uncurry (objective b n)) (univ ×ˢ chart n) :=
    (joint_cont hb n).mono (prod_mono Subset.rfl fun _ hp ↦ hp.1)
  have hg : UpperSemicontinuousOn
      (Function.uncurry (fun y p ↦ (objective b n y p : EReal))) (univ ×ˢ chart n) :=
    (continuous_coe_real_ereal.comp_continuousOn hc).upperSemicontinuousOn
  obtain ⟨f, hf, hs⟩ := SmoothingWinner.selector (0 : Point) (LeftEMGEdgeSample.chart_sigma n)
    (chart_nonempty n) (objective_measurable b n) hg
  exact ⟨f, hf, fun y ↦ ⟨(hs y).1, (hs y).2 (fun _ _ ↦ rfl)⟩⟩

noncomputable def fit (b : ℝ) (n : ℕ) (y : Fin n → ℝ) : Point :=
  if hb : 0 < b then (exists_fit hb n).choose (y ∘ Tuple.sort y) else 0

theorem fit_measurable (hb : 0 < b) (n : ℕ) : Measurable (fit b n) := by
  unfold fit
  simp only [dite_eq_left hb]
  exact (exists_fit hb n).choose_spec.1.comp
    (Measurable.of_eval (fun i ↦ by
      rw [show (fun y : Fin n → ℝ ↦ (y ∘ Tuple.sort y) i) = TauCeti.orderStatistic i from
        funext fun y ↦ (TauCeti.orderStatistic_def i y).symm]
      exact TauCeti.measurable_orderStatistic i)
      (f := fun y : Fin n → ℝ ↦ y ∘ Tuple.sort y))

theorem fit_perm (hb : 0 < b) (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) :
    fit b n (y ∘ σ) = fit b n y := by
  simp only [fit, dite_eq_left hb, Tuple.comp_perm_comp_sort_eq_comp_sort]

theorem fit_spec (hb : 0 < b) (n : ℕ) (y : Fin n → ℝ) :
    fit b n y ∈ insert 0 (chart n) ∧
      ((∃ p ∈ insert (0 : Point) (chart n), IsMaxOn (objective b n y) (insert 0 (chart n)) p) →
        IsMaxOn (objective b n y) (insert 0 (chart n)) (fit b n y) ∧
        (fit b n y = 0 ↔ IsMaxOn (objective b n y) (insert 0 (chart n)) 0)) := by
  have h := (exists_fit hb n).choose_spec.2 (y ∘ Tuple.sort y)
  rw [objective_perm] at h
  rwa [fit, dite_eq_left hb]

/-- A disagreement of size ε in the trial or its hard-face indicator. -/
def bad (b ε : ℝ) (n : ℕ) : Set (Fin n → ℝ) :=
  {y | ∃ p ∈ insert 0 (chart n), IsMaxOn (objective b n y) (insert 0 (chart n)) p ∧
    ∃ q ∈ insert 0 (chart n), IsMaxOn (objective b n y) (insert 0 (chart n)) q ∧
      ε ≤ dist (p, if p = 0 then (1 : ℝ) else 0) (q, if q = 0 then (1 : ℝ) else 0)}

theorem bad_perm (_hb : 0 < b) (ε : ℝ) (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) :
    y ∘ σ ∈ bad b ε n ↔ y ∈ bad b ε n := by
  simp only [bad, mem_ofPred_eq, objective_perm]

theorem bad_measurable (hb : 0 < b) (ε : ℝ) (n : ℕ) : MeasurableSet (bad b ε n) := by
  let _ : SigmaCompactSpace (chart n) :=
    isSigmaCompact_iff_sigmaCompactSpace.mp (LeftEMGEdgeSample.chart_sigma n)
  let u (i : Bool) (t : chart n) : Point := if i then 0 else t.val
  refine LeftEMGEdgeDiameter.separation_measurable u (S := insert 0 (chart n)) ?_ ?_
    (f := objective b n) (g := fun _ p ↦ (p, if p = 0 then (1 : ℝ) else 0)) ?_ ?_ ε
  · intro i t
    cases i
    · exact mem_insert_of_mem _ t.property
    · exact mem_insert _ _
  · intro p hp
    rcases hp with rfl | hp
    · obtain ⟨q,hq⟩ := chart_nonempty n
      exact ⟨true, ⟨q,hq⟩, rfl⟩
    · exact ⟨false, ⟨_, hp⟩, rfl⟩
  · rintro (_ | _)
    · exact (joint_cont hb n).comp_continuous
        (f := fun z : (Fin n → ℝ) × chart n ↦ (z.1,z.2.val))
        (continuous_fst.prodMk (continuous_subtype_val.comp continuous_snd))
        (fun z ↦ ⟨mem_univ _, z.2.property.1⟩)
    · simp only [u, ite_true, objective, Prod.snd_zero, lt_self_iff_false, ite_false]
      exact continuous_const
  · rintro (_ | _)
    · have h (t : chart n) : t.val ≠ 0 := fun he ↦ t.property.1.ne' (congrArg Prod.snd he)
      simp only [u, Bool.false_eq_true, ite_false, h]
      exact (continuous_subtype_val.comp continuous_snd).prodMk continuous_const
    · simp only [u, ite_true]
      exact continuous_const

end Asymptotics.SkewNormalSelection
