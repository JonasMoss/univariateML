module

public import Asymptotics.Families.FKMLDoubleGlobal
import all Asymptotics.Families.FKMLDoubleLocalization
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint FKML gains at two critical endpoints

Both fitted values are compared with projections of exactly the same
two endpoint scores and shape score. The common baseline cancels.

## Deviations
At location one, scale one half and both shapes one half, use a.e.
measurable choices maximizing from sample size three. The contrast
represents a likelihood ratio when the masks are nested. There is no
claim that its limit is chi-square for arbitrary masks.
-/

@[expose] public section
noncomputable section
open Set Filter MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
open Asymptotics.FKMLGlobal
namespace Asymptotics

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem fkml_pair_limit {Λ : Type*} [MeasurableSpace Λ] {μ : Measure Λ}
    [IsProbabilityMeasure μ] {Z : ℕ → Ω → ℝ × ℝ} {W : Λ → ℝ × ℝ}
    {A B : ℕ → Ω → ℝ}
    (hz : TendstoInDistribution Z atTop W (fun _ ↦ P) μ)
    (hx : ∀ n, AEMeasurable (A n) P) (hy : ∀ n, AEMeasurable (B n) P)
    (ha : ∀ ε : ℝ, 0 < ε → ∀ᶠ i in highProbability P,
      |A i.1 i.2 - (Z i.1 i.2).1| < ε)
    (hb : ∀ ε : ℝ, 0 < ε → ∀ᶠ i in highProbability P,
      |B i.1 i.2 - (Z i.1 i.2).2| < ε) :
    TendstoInDistribution (fun n w ↦ (A n w, B n w)) atTop W (fun _ ↦ P) μ := by
  refine limit_of_sub_tendstoInMeasure hz (fun n ↦ (hx n).prodMk (hy n)) ?_
  rw [tendstoInMeasure_iff_norm]
  intro ε he
  have h : ∀ᶠ i in highProbability P, ‖(A i.1 i.2, B i.1 i.2) - Z i.1 i.2‖ < ε := by
    filter_upwards [ha ε he, hb ε he] with i hi hj
    rw [Prod.norm_def, max_lt_iff]
    exact ⟨hi, hj⟩
  simpa only [sub_zero, not_lt] using highProbability_iff.mp h

namespace FKMLDouble

variable (s : IIDSample P unitLaw) {f g : Free} {Q T : ℕ → Ω → Chart}

def fittedGain (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) := (statistic s Q n w).2

theorem gain_control (hm : ∀ n, AEMeasurable (Q n) P) (hf : GlobalFit s f Q)
    {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P,
      |fittedGain s Q i.1 i.2 - (report f (scores s i.1 i.2)).2| < ε ∧
      total s i.1 i.2 (Q i.1 i.2) = ↑(baseline s i.1 i.2 + fittedGain s Q i.1 i.2) := by
  have ht := split_tight s f Q hm hf (endpoint_tight s f Q hm hf)
  have h := moving_compare s f Q ht (by
    filter_upwards [near_fit s f Q hm hf one_pos] with i hi
    exact ⟨hi.1, hi.2.2.1, hi.2.2.2.1, hi.2.1⟩) he
  filter_upwards [h] with i hi
  rw [Prod.norm_def, max_lt_iff] at hi
  exact ⟨hi.1.2, hi.2⟩

theorem gain_difference (hm : ∀ n, AEMeasurable (Q n) P) (hf : GlobalFit s f Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hg : GlobalFit s g T) :
    ∀ᶠ i in highProbability P, total s i.1 i.2 (Q i.1 i.2) =
      total s i.1 i.2 (T i.1 i.2) + ↑(fittedGain s Q i.1 i.2 - fittedGain s T i.1 i.2) := by
  filter_upwards [gain_control s hm hf one_pos, gain_control s hn hg one_pos] with i hi hj
  rw [hi.2, hj.2, ← EReal.coe_add, add_assoc, add_sub_cancel]

theorem joint_gains (hm : ∀ n, AEMeasurable (Q n) P) (hf : GlobalFit s f Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hg : GlobalFit s g T) :
    TendstoInDistribution (fun n w ↦ (fittedGain s Q n w, fittedGain s T n w)) atTop
      (fun z ↦ ((report f z).2, (report g z).2)) (fun _ ↦ P) law := by
  have h := (joint_score s).continuous_comp
    ((report_continuous f).snd.prodMk (report_continuous g).snd)
  refine fkml_pair_limit (A := fittedGain s Q) (B := fittedGain s T) h
    (fun n ↦ (statistic_measurable s Q hm n).snd)
    (fun n ↦ (statistic_measurable s T hn n).snd) ?_ ?_
  · intro ε he
    filter_upwards [gain_control s hm hf he] with i hi using hi.1
  · intro ε he
    filter_upwards [gain_control s hn hg he] with i hi using hi.1

theorem ratio_law (hm : ∀ n, AEMeasurable (Q n) P) (hf : GlobalFit s f Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hg : GlobalFit s g T) :
    TendstoInDistribution (fun n w ↦ 2 * (fittedGain s Q n w - fittedGain s T n w)) atTop
      (fun z ↦ 2 * ((report f z).2 - (report g z).2)) (fun _ ↦ P) law := by
  have h := (joint_gains s hm hf hn hg).continuous_comp
    (show Continuous (fun p : ℝ × ℝ ↦ 2 * (p.1 - p.2)) by fun_prop)
  exact h

end FKMLDouble
end Asymptotics
