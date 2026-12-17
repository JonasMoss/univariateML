module

public import Asymptotics.Families.SgedMean
public import Asymptotics.Families.BhattSelector
public import Asymptotics.Basic.ExtendedArgmax
import Mathlib.Topology.Instances.EReal.Lemmas

set_option linter.style.header false

/-! # The upper semicontinuous envelope for the mean-held SGED limit

A soft side pays a nonnegative sum. Dropping that entire sum on a
hard side preserves upper semicontinuity of the objective, including
at contact. The first arrivals are recorded separately to impose the
hard support constraints in the selection chart.

## Deviations

The extended objective ignores support constraints. Its agreement with
the real objective requires a good path and nonnegative temperatures.
-/

@[expose] public section
open Set Real Filter Topology
namespace Asymptotics.SgedMean
open BhattRace BhattExperiment BhattDepth

namespace Selector

abbrev Data := (Bool → ℝ) × (Bool → ℕ → ℝ × ℝ)

noncomputable def encode (w : Path) : Data :=
  (base false w, fun b i ↦ (arrival w.2 i, if w.1 i = b then 1 else 0))

theorem encode_measurable : Measurable encode := by
  apply Measurable.prodMk
  · exact Measurable.of_eval (BhattSelector.base_measurable false)
  apply Measurable.of_eval
  intro b
  apply Measurable.of_eval
  intro i
  have hm : MeasurableSet {w : Path | w.1 i = b} :=
    measurableSet_eq_fun ((measurable_pi_apply i).comp measurable_fst) measurable_const
  exact Measurable.prodMk (by unfold arrival; fun_prop)
    (Measurable.ite hm measurable_const measurable_const)

noncomputable def term (s : ℝ × ℝ) (z t : ℝ) : ℝ :=
  if 0 < t then |s.2| * exp (-(s.1 + (z + eulerMascheroniConstant * t)) / t) else 0

theorem term_nonneg (s z t) : 0 ≤ term s z t := by
  unfold term
  split <;> positivity

theorem term_lsc {X : Type*} [TopologicalSpace X] {s : X → ℝ × ℝ} {z t : X → ℝ}
    (hs : Continuous s) (hz : Continuous z) (ht : Continuous t) :
    LowerSemicontinuous fun x ↦ term (s x) (z x) (t x) := by
  intro x
  by_cases h : 0 < t x
  · apply ContinuousAt.lowerSemicontinuousAt
    have hc : ContinuousAt (fun y ↦ |(s y).2| *
        exp (-((s y).1 + (z y + eulerMascheroniConstant * t y)) / t y)) x := by
      fun_prop (disch := exact h.ne')
    exact hc.congr_of_eventuallyEq ((ht.continuousAt.eventually (lt_mem_nhds h)).mono
      fun _ hy ↦ ite_eq_left hy)
  · intro a ha
    change a < term (s x) (z x) (t x) at ha
    rw [term, ite_eq_right h] at ha
    exact Eventually.of_forall fun _ ↦ ha.trans_le (term_nonneg _ _ _)

theorem term_sum {w : Path} (hw : Good w) (b : Bool) (z : ℝ) {t : ℝ} (ht : 0 ≤ t) :
    HasSum (fun i ↦ term ((encode w).2 b i) z t)
      (SgedFree.penalty w b (z + eulerMascheroniConstant * t) t) := by
  rcases ht.eq_or_lt with h | h
  · subst t
    simp [term, SgedFree.penalty]
  have he : (fun i ↦ term ((encode w).2 b i) z t) =
      GedMoving.term w b (z + eulerMascheroniConstant * t) t := by
    funext i
    by_cases hi : w.1 i = b <;> simp [term, encode, GedMoving.term, hi, h]
  rw [he, SgedFree.penalty, ite_eq_right h.ne']
  exact (GedMoving.summable hw b _ h).hasSum

noncomputable def loss (i : ℕ) (d : Data × Pt) :=
  term (d.1.2 true i) d.2.1 d.2.2.1 + term (d.1.2 false i) d.2.1 d.2.2.2

noncomputable def envelope (d : Data × Pt) : EReal :=
  ⨅ n : ℕ, ((-(2 * d.2.1) - ∑ i ∈ Finset.range n, loss i d : ℝ) : EReal)

theorem envelope_usc : UpperSemicontinuous envelope := by
  apply upperSemicontinuous_iInf (f := fun n (d : Data × Pt) ↦
    ((-(2 * d.2.1) - ∑ i ∈ Finset.range n, loss i d : ℝ) : EReal))
  intro n
  have hl (i : ℕ) : LowerSemicontinuous (loss i) :=
    (term_lsc (by fun_prop) (by fun_prop) (by fun_prop)).add
      (term_lsc (by fun_prop) (by fun_prop) (by fun_prop))
  have hb : UpperSemicontinuous (fun d : Data × Pt ↦ -(2 * d.2.1)) :=
    Continuous.upperSemicontinuous (by fun_prop)
  simp only [sub_eq_add_neg]
  exact continuous_coe_real_ereal.comp_upperSemicontinuous
    (hb.add (lowerSemicontinuous_sum (a := Finset.range n) fun i _ ↦ hl i).neg)
    (fun _ _ h ↦ EReal.coe_le_coe h)

theorem envelope_eq {w : Path} (hw : Good w) {x : Pt} (hx : x ∈ space w) :
    envelope (encode w,x) = criterion w x := by
  apply iInf_eq_of_tendsto
  · intro j k hjk
    apply EReal.coe_le_coe
    apply sub_le_sub_left
    exact Finset.sum_le_sum_of_subset_of_nonneg (Finset.range_subset_range.mpr hjk)
      (fun _ _ _ ↦ add_nonneg (term_nonneg _ _ _) (term_nonneg _ _ _))
  · exact (continuous_coe_real_ereal.tendsto _).comp
      (((term_sum hw true x.1 hx.1).add
        (term_sum hw false x.1 hx.2.1)).tendsto_sum_nat.const_sub _)

end Selector

open Selector

theorem usc {w : Path} (hw : Good w) : UpperSemicontinuousOn (criterion w) (space w) := by
  intro x hx a ha
  have hu := envelope_usc (encode w,x) (a : EReal) (by
    change envelope (encode w,x) < (a : EReal)
    rw [envelope_eq hw hx]
    exact EReal.coe_lt_coe ha)
  have hc : ContinuousWithinAt (fun y : Pt ↦ (encode w,y)) (space w) x := by fun_prop
  filter_upwards [hc.eventually hu, self_mem_nhdsWithin] with y hy h
  change envelope (encode w,y) < (a : EReal) at hy
  rw [envelope_eq hw h] at hy
  exact EReal.coe_lt_coe_iff.mp hy

end Asymptotics.SgedMean
