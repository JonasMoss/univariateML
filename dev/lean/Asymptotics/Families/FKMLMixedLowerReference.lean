module

public import Asymptotics.Families.FKMLMixedLowerPath
public import Asymptotics.Families.FKMLMixedGainPower
import all Asymptotics.Families.FKMLCriticalMulti
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Removing the auxiliary FKML location reference

A location-only maximizer supplies an exact empirical stationarity
equation. If no coefficient moves the fast endpoint, set its reference
shift to zero instead.

## Deviations
The reference still needs its rate and a relative gap bound. The
two regimes supply these separately.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
open RealInnerProductSpace
namespace Asymptotics.FKMLMixed.Lower

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {q z : Chart} {f : Free} {Q : ℕ → Ω → Chart}
  {n : ℕ} {w : Ω} {t r ε R : ℝ}

open FKMLCritical (projectClosed)
variable {B : ℕ → Ω → Chart} {d : Bool}

theorem reference (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (he : (orient d q).2.2 = -1)
    (hf : f.slow = true) (hfit : MultiFit s hq d f Q) (hB : PivotBase s hq false B)
    (hR : 0 < R) (hε : 0 < ε) :
    ∃ η > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop,
      let z := orient d q
      let b := shift z (orient d (B n w))
      let Z := central s d q n w
      |(n : ℝ)^z.2.1*b| ≤ R → √(n : ℝ) * |b| ≤ η → ‖Z‖ ≤ R → ‖projectClosed ht hr f Z‖ ≤ R →
      Clear z (fun i ↦ (fromSide s d).obs i w) n R b →
      Decision ht hr f ε Z (orient d (Q n w)).2.2 := by
  obtain ⟨η,hη,h⟩ := path s d hq ht hr he hf hfit hR hε
  refine ⟨η,hη,?_⟩
  filter_upwards [h,pivot_stationary_closed s d false hq ht hr hB,sample_interior (fromSide s d)]
    with w hw hs hp
  filter_upwards [hw,hs] with n hn hs' z b Z hb hbn hZ hY hclear
  cases hact : f.active with
  | true => exact hn b hb hbn hZ hY hclear (by simp [hact]) (fun _ ↦ hs')
  | false =>
    refine hn 0 (by simpa using hR.le) (by simpa using hη.le) hZ hY ?_ (by simp) (by simp [hact])
    intro i _
    have ht₀ : 0 < z.2.1 := by linarith [ht.1]
    have h₀ := (rpow_pos_of_pos (hp i).1 z.2.1).trans_le
      (power_le_gap ht₀ (orient_domain d hq).2.2 ⟨(hp i).1.le,(hp i).2⟩)
    rw [add_zero]
    exact mul_le_of_le_one_left h₀.le (inv_le_one_of_one_le₀ (by linarith))

omit [IsProbabilityMeasure P] in
theorem measurable_decision (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2))
    {Z : Ω → V} {y : Ω → ℝ} (hZ : AEMeasurable Z P) (hy : AEMeasurable y P) :
    NullMeasurableSet {w | Decision ht hr f ε (Z w) (y w)} P := by
  have h₀ := nullMeasurableSet_eq_fun hy (aemeasurable_const (b:=(-1 : ℝ)))
  have hY := (cont ht hr f).measurable.comp_aemeasurable hZ
  simp only [Decision,imp_iff_not_or,ofPred_and,ofPred_or,ne_eq,not_not]
  exact (h₀.compl.union (nullMeasurableSet_le (by fun_prop) aemeasurable_const)).inter
    (h₀.union (nullMeasurableSet_le aemeasurable_const (by fun_prop)))

theorem sizes (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hR : 0 < R) {η : ℝ} (hη : 0 < η) :
    ∀ᶠ n : ℕ in atTop, ∀ b : ℝ,
      |(if t = 1 / 2 then criticalRate n else (n : ℝ)^t)*b| ≤ R →
      |(n : ℝ)^t*b| ≤ R ∧ √(n : ℝ)*|b| ≤ η := by
  have h : ∀ᶠ n : ℕ in atTop, ∀ b : ℝ,
      |(if t = 1 / 2 then criticalRate n else (n : ℝ)^t)*b| ≤ R →
      |(n : ℝ)^t*b| ≤ R ∧ 1 * n * b^2 ≤ 2*η^2/2 := by
    rcases ht.1.eq_or_lt with eq|hlt
    · subst t
      filter_upwards [FKMLCritical.reference_rates (R:=R) one_pos
        (by positivity : 0 < 2*η^2) one_pos] with n hn b hb
      obtain ⟨ha,_,_,hd⟩ := hn b (by simpa using hb)
      exact ⟨ha,hd⟩
    filter_upwards [fast_rates ⟨hlt,ht.2⟩ hR one_pos (by positivity : 0 < 2*η^2) one_pos]
      with n hn b hb
    rw [ite_eq_right hlt.ne'] at hb
    exact ⟨hb,(hn b hb).2.2⟩
  filter_upwards [h] with n hn b hb
  obtain ⟨hh,hh'⟩ := hn b hb
  refine ⟨hh,le_of_sq_le_sq ?_ hη.le⟩
  rw [mul_pow,sq_abs,sq_sqrt (by positivity)]
  linarith only [hh']

end Asymptotics.FKMLMixed.Lower
