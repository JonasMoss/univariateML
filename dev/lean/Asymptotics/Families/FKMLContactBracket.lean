module

public import Asymptotics.Families.FKMLContactRegularLocScaleScore
public import Asymptotics.Basic.RelativeArgmax
import Mathlib.Tactic

set_option linter.style.header false

/-! # Passing from fixed trials to the FKML scale estimate

Issue #142. A finite cover of the tight target suffices to compare
the estimated scale with the random root of the limiting equation.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem trial_bracket {X Y : ℕ → Ω → ℝ} (hy : BoundedInProbability P Y)
    (h : ∀ t : ℝ, ∀ δ > (0:ℝ), ∀ᶠ i in highProbability P,
      (t + δ < Y i.1 i.2 → t < X i.1 i.2) ∧ (Y i.1 i.2 < t - δ → X i.1 i.2 < t)) :
    TendstoInMeasure P (fun n w ↦ X n w - Y n w) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  suffices ∀ᶠ i in highProbability P, ‖X i.1 i.2 - Y i.1 i.2‖ < ε by
    simpa only [sub_zero,not_lt] using highProbability_iff.mp this
  apply highProbability_of_bounded hy
  intro R _
  have he : 0 < ε/4 := by positivity
  obtain ⟨F,hF⟩ := (isCompact_closedBall (0:ℝ) R).elim_finite_subcover
    (fun x : ℝ ↦ Metric.ball x (ε/4)) (fun _ ↦ Metric.isOpen_ball)
    (fun x _ ↦ mem_iUnion.mpr ⟨x, Metric.mem_ball_self he⟩)
  have hb (x : ℝ) : ∀ᶠ i in highProbability P,
      Y i.1 i.2 ∈ Metric.ball x (ε/4) → ‖X i.1 i.2 - Y i.1 i.2‖ < ε := by
    filter_upwards [h (x-ε/2) _ he,h (x+ε/2) _ he] with i hl hu
    intro hball
    rw [Metric.mem_ball,Real.dist_eq,abs_lt] at hball
    rw [Real.norm_eq_abs,abs_lt]
    constructor <;> linarith [hl.1 (by linarith),hu.2 (by linarith)]
  filter_upwards [(eventually_all_finset F).mpr fun x _ ↦ hb x] with i hi hR
  obtain ⟨x,hx⟩ := mem_iUnion.mp (hF (Metric.mem_closedBall.mpr (by simpa using hR :
    dist (Y i.1 i.2) 0 ≤ R)))
  obtain ⟨hx',hb'⟩ := mem_iUnion.mp hx
  exact hi x hx' hb'

variable [IsProbabilityMeasure P] {Ω' : Type*} [MeasurableSpace Ω'] {ν : Measure Ω'}
  [IsProbabilityMeasure ν] {E X S : ℕ → Ω → ℝ} {I : ℝ} {Z : Ω' → ℝ × ℝ}

theorem trial_error (hI : 0 < I)
    (hl : TendstoInDistribution (fun n w ↦ (E n w,S n w)) atTop Z (fun _ ↦ P) ν)
    (h : ∀ R > (0:ℝ), ∀ t : ℝ, ∀ δ > (0:ℝ), ∀ᶠ i in highProbability P,
      E i.1 i.2 ≤ R →
      (t*I + δ < S i.1 i.2 → t < X i.1 i.2) ∧ (S i.1 i.2 < t*I - δ → X i.1 i.2 < t)) :
    TendstoInMeasure P (fun n w ↦ X n w - S n w/I) atTop (fun _ ↦ 0) := by
  have hb : BoundedInProbability P E :=
    boundedInProbability_of_limit (hl.continuous_comp continuous_fst)
  have hs : BoundedInProbability P (fun n w ↦ S n w/I) :=
    boundedInProbability_of_limit (hl.continuous_comp
      (show Continuous (fun z : ℝ × ℝ ↦ z.2/I) by fun_prop))
  apply trial_bracket hs
  intro t δ hδ
  apply highProbability_of_bounded hb
  intro R hR
  filter_upwards [h R hR t _ (mul_pos hδ hI)] with i hi hE
  have hh := hi ((le_abs_self _).trans hE)
  constructor
  · intro hu
    exact hh.1 (by linarith [(lt_div_iff₀ hI).mp hu])
  · intro hu
    exact hh.2 (by linarith [(div_lt_iff₀ hI).mp hu])

theorem trial_joint (hI : 0 < I)
    (hl : TendstoInDistribution (fun n w ↦ (E n w,S n w)) atTop Z (fun _ ↦ P) ν)
    (hm : ∀ n, AEMeasurable (X n) P)
    (h : ∀ R > (0:ℝ), ∀ t : ℝ, ∀ δ > (0:ℝ), ∀ᶠ i in highProbability P,
      E i.1 i.2 ≤ R →
      (t*I + δ < S i.1 i.2 → t < X i.1 i.2) ∧ (S i.1 i.2 < t*I - δ → X i.1 i.2 < t)) :
    TendstoInDistribution (fun n w ↦ (E n w,X n w)) atTop
      (fun z ↦ ((Z z).1,(Z z).2/I)) (fun _ ↦ P) ν := by
  have he := trial_error hI hl h
  have hc := hl.continuous_comp_prodMk_of_tendstoInMeasure_const
    (show Continuous (fun z : (ℝ × ℝ) × ℝ ↦ (z.1.1,z.1.2/I + z.2)) by fun_prop)
    he (fun n ↦ (hm n).sub ((hl.forall_aemeasurable n).snd.div_const _))
  exact hc.congr (fun _ ↦ ae_of_all _ fun _ ↦ by simp) (ae_of_all _ fun _ ↦ by simp)

end Asymptotics.FKMLContact
