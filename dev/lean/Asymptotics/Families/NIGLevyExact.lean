module

public import Asymptotics.Families.NIGLevyComparison
public import Asymptotics.Families.NIGLevyUniform
public import Asymptotics.Families.NIGLevyWins
public import Asymptotics.Families.NIGIGDecision
public import Asymptotics.Basic.SelectionPriority
import Mathlib.Tactic

set_option linter.style.header false

/-! # Exact NIG selection at Lévy truth on raw observations

Every winning fit lies in a shrinking window about the same projected
score. The sign of the unrestricted noise coordinate determines which
branch attains the supremum, up to a set of vanishing probability.

## Deviations

The two branches are ordinary NIG and supported positive-rate IG.
There may be ties within a branch. A held threshold is fixed at truth.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGLevySelect
open NIGContinuationIGLaw NIGLevyExpansion Face NIGSecondIGTrace
open NIGIGOrientation (sample orient)
open NIGIGSelect (data data_measurable)

structure Exact (held : Bool) (μ ε h : ℝ) {n : ℕ} (y : Fin n → ℝ) (z : ℝ) (b : V)
    (δ : ℝ) : Prop where
  finite : Finite held μ y ↔ 0 < z
  ig : IGWin held μ y ↔ z < 0
  nz : z ≠ 0
  ordinary : ∀ p, RawFinite held μ y p → 0 ≤ ε * p.2.1 ∧
    ‖√(n:ℝ) • shift h (chart (orient ε μ p)) - b‖ < δ
  face : ∀ σ H T u, (σ = 1 ∨ σ = -1) → RawIG held μ y σ H T u → σ = ε ∧
    ‖√(n:ℝ) • shift h (H,T,ε*(u-μ),0) - b‖ < δ

theorem Exact.win {held : Bool} {μ ε h z δ : ℝ} {n : ℕ} {y : Fin n → ℝ} {b : V}
    (hw : Exact held μ ε h y z b δ) : Finite held μ y ∨ IGWin held μ y := by
  rw [hw.finite,hw.ig]
  exact hw.nz.symm.lt_or_gt

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} {h ε μ : ℝ} {held : Bool} {d : ℕ}
  (he : ε = 1 ∨ ε = -1) (hh : 0 < h) (g : Geometry held h d)
  (hl : HasLaw (fun x : ℝ ↦ ε * (x - μ)) (law h 0) ν) (s : IIDSample P ν)
include he hh hl

theorem exact_decision {δ : ℝ} (hd : 0 < δ) : ∀ᶠ i in highProbability P,
    Exact held μ ε h (data s i.1 i.2) (g.signal (sample hl s) i.1 i.2)
      (g.projected (sample hl s) i.1 i.2) δ := by
  let x := sample hl s
  have hu := fun (r : ℝ) (hr : 0 < r) ↦
    uniform hh g x (approximation hh g x) hr
  filter_upwards [decision hh g x hu,hu _ (half_pos hd),
    highProbability_atTop P (eventually_gt_atTop 0)] with i hw hu hn
  let y := data s i.1 i.2
  refine ⟨(finite_iff he held μ y).symm.trans hw.1,
    (ig_iff he held μ y).symm.trans hw.2.1,hw.2.2,?_,?_⟩
  · intro p hp
    have ht := hu _ (top_close x ((rawFinite_iff he held μ y p).mpr hp))
    exact ⟨ht.1,ht.2.trans (half_lt_self hd)⟩
  intro σ H T u hs hw
  have hs' : ε * σ = 1 ∨ ε * σ = -1 := by
    rcases he with rfl | rfl <;> rcases hs with rfl | rfl <;> norm_num
  obtain ⟨heq,hb⟩ := face_close x hn hs' ((rawIG_iff he held μ y σ H T u).mpr hw) hu
  exact ⟨by rcases he with rfl | rfl <;> linarith only [heq],hb.trans_lt (half_lt_self hd)⟩

include g in
theorem finite_probability :
    Tendsto (fun n ↦ P {ω | Finite held μ (data s n ω)}) atTop (𝓝 (1/2)) :=
  SelectionPriority.transfer (G := fun n ↦
    {ω | Exact held μ ε h (data s n ω) (g.signal (sample hl s) n ω)
      (g.projected (sample hl s) n ω) 1})
    (exact_decision he hh g hl s one_pos) (fun _ _ hw ↦ hw.finite)
    (NIGNoiseDecision.probability (sample hl s) g.mom g.i)

include g in
theorem ig_probability :
    Tendsto (fun n ↦ P {ω | IGWin held μ (data s n ω)}) atTop (𝓝 (1/2)) := by
  have hn : Tendsto (fun n ↦ P {ω | Finite held μ (data s n ω)}ᶜ) atTop (𝓝 (1/2)) := by
    have hm (n : ℕ) : NullMeasurableSet {ω | Finite held μ (data s n ω)} P :=
      (data_measurable s n).nullMeasurable (measurable_finite held μ n)
    simp_rw [prob_compl_eq_one_sub₀ (hm _)]
    simpa only [ENNReal.sub_half ENNReal.one_ne_top] using
      (ENNReal.Tendsto.sub (tendsto_const_nhds (x := (1 : ENNReal)))
        (finite_probability he hh g hl s) (Or.inr (by simp)))
  refine SelectionPriority.transfer (G := fun n ↦
    {ω | Exact held μ ε h (data s n ω) (g.signal (sample hl s) n ω)
      (g.projected (sample hl s) n ω) 1})
    (exact_decision he hh g hl s one_pos) ?_ hn
  intro n ω hw
  change IGWin _ _ _ ↔ ¬Finite _ _ _
  rw [hw.finite,hw.ig,not_lt]
  exact ⟨le_of_lt,fun hz ↦ lt_of_le_of_ne hz hw.nz⟩

end Asymptotics.NIGLevySelect
