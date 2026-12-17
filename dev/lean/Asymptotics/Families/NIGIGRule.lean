module

public import Asymptotics.Families.NIGIGExact
public import Asymptotics.Families.NIGIGPhysical
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint law of a measurable global NIG fit at IG truth

The rule takes raw data. It chooses a maximizing ordinary parameter
if available, then a winning IG in either orientation when available.
The IG parameters are sign, shape, rate and threshold. Truth enters
only the scaling of the estimation errors and the reference likelihood.

## Deviations

The positive-rate IG truth can have either orientation. All ordinary
parameters are free. The fallback when neither family wins is arbitrary
and has probability tending to zero. No uniqueness within a branch is
assumed or asserted.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGIGSelect
open NIGContinuationIGLaw NIGContinuationIGScoreMoments Face
open NIGIGApprox NIGDistinctEscape NIGSecondIGTrace
open NIGIGOrientation (sample orient)

/-- Two measurable searches, independent of the sampling law. -/
structure Rule where
  ordinary : ∀ n : ℕ, (Fin n → ℝ) → Param
  face : ∀ n : ℕ, (Fin n → ℝ) → Param
  measurable_ordinary : ∀ n, Measurable (ordinary n)
  measurable_face : ∀ n, Measurable (face n)
  ordinary_spec : ∀ n y, Finite y → RawFinite y (ordinary n y)
  face_spec : ∀ n y, IGWin y →
    let p := face n y
    (p.1 = 1 ∨ p.1 = -1) ∧ RawIG y p.1 p.2.1 p.2.2.1 p.2.2.2

theorem exists_rule : Nonempty Rule := by
  choose f hf hw using finite_rule
  choose g hg hv using ig_rule
  exact ⟨⟨f,g,hf,hg,hw,hv⟩⟩

open Classical in
noncomputable def Rule.error (m : Rule) (ε μ h t : ℝ) (n : ℕ) (y : Fin n → ℝ) : V :=
  √(n:ℝ) • shift h t (if Finite y then chart (orient ε μ (m.ordinary n y)) else
    let p := m.face n y
    (p.2.1,p.2.2.1,ε*(p.2.2.2-μ),0))

theorem Rule.measurable_error (m : Rule) (ε μ h t : ℝ) (n : ℕ) :
    Measurable (m.error ε μ h t n) := by
  have hf := m.measurable_ordinary n
  have hg := m.measurable_face n
  have hf' : Measurable (fun y ↦ chart (orient ε μ (m.ordinary n y))) := by
    unfold chart orient
    fun_prop
  have hg' : Measurable (fun y ↦ let p := m.face n y
      (p.2.1,p.2.2.1,ε*(p.2.2.2-μ),(0:ℝ))) := by
    dsimp only
    fun_prop
  exact ((shift_continuous h t).measurable.comp
    (Measurable.ite (measurable_finite n) hf' hg')).const_smul (√(n:ℝ))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} {h t ε μ : ℝ}
  (he : ε = 1 ∨ ε = -1) (hh : 0 < h) (ht : 0 < t)
  (hl : HasLaw (fun x : ℝ ↦ ε * (x - μ)) (law h t) ν) (s : IIDSample P ν) (m : Rule)
include he hh ht hl

theorem Rule.approximation :
    TendstoInMeasure P (fun n ω ↦ m.error ε μ h t n (data s n ω) -
      projected (sample hl s) n ω) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro δ hδ
  let x := sample hl s
  have hu : ∀ᶠ i in highProbability P,
      ‖m.error ε μ h t i.1 (data s i.1 i.2) - projected x i.1 i.2‖ < δ := by
    filter_upwards [exact_decision he hh ht hl s,uniform hh ht x (half_pos hδ),
      highProbability_atTop P (eventually_gt_atTop 0)] with i hd hu hn
    let y := data s i.1 i.2
    by_cases hf : Finite y
    · have hp : RawFinite (data x i.1 i.2) (orient ε μ (m.ordinary i.1 y)) :=
        (rawFinite_iff he μ y _).mpr (m.ordinary_spec _ y hf)
      have hw : TopFinite x i.1 i.2 (orient ε μ (m.ordinary i.1 y)) := by
        simpa only [RawFinite,data_ll,TopFinite] using hp
      simp only [Rule.error,ite_eq_left (show Finite (data s i.1 i.2) from hf)]
      exact (hu _ (top_close hw)).2.trans (half_lt_self hδ)
    have hi : IGWin y := hd.2.1.mpr (lt_of_le_of_ne (not_lt.mp (mt hd.1.mpr hf)) hd.2.2.1)
    let p := m.face i.1 y
    obtain ⟨hs,hw⟩ := m.face_spec _ y hi
    have hσ : p.1 = ε := hd.2.2.2 _ _ _ _ hs hw
    have hIG : RawIG (data x i.1 i.2) (ε*p.1) p.2.1 p.2.2.1 (ε*(p.2.2.2-μ)) :=
      (rawIG_iff he μ y _ _ _ _).mpr hw
    rw [show ε*p.1 = 1 by rw [hσ]; rcases he with rfl | rfl <;> norm_num] at hIG
    obtain ⟨hH,hT,hx,hb⟩ := (right_data x _ _ _ _ _).mp hIG
    simp only [Rule.error,ite_eq_right (show ¬Finite (data s i.1 i.2) from hf)]
    exact (face_close x hn hH hT hx hb hu).trans_lt (half_lt_self hδ)
  simpa only [sub_zero,not_lt] using highProbability_iff.mp hu

theorem Rule.global :
    Limit (sample hl s) (fun n ω ↦ Finite (data s n ω))
      (fun n ω ↦ m.error ε μ h t n (data s n ω)) :=
  joint hh ht (sample hl s) _ (fun n ↦
    (data_measurable s n).nullMeasurable (measurable_finite n))
    ((exact_decision he hh ht hl s).mono fun _ h ↦ h.1)
    _ (fun n ↦ (m.measurable_error ε μ h t n).comp_aemeasurable (data_measurable s n))
    (Rule.approximation he hh ht hl s m)

end Asymptotics.NIGIGSelect
