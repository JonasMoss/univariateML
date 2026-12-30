module

public import Asymptotics.Families.FKMLDoubleRatio
public import Asymptotics.Families.FKMLTransitionOneRatio
import all Asymptotics.Families.FKMLTransitionCompetitive
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Coupled contrasts across the critical and fractional endpoint experiments

The two optimized totals use a single Poisson peak, critical normal
score and central shape vector. Singletons also use this experiment,
even though they only retain one peak.

## Deviations
Fixed truth in gap units, one shape at one half and the other strictly
between one half and one. Every nonempty mask requires a.e. measurable
global maximization from sample size three. The mask order is location,
scale, fractional shape, critical shape in either orientation.
-/

@[expose] public section
noncomputable section
open Set Filter MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
open Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLTransition

inductive Restriction where
  | one (k : Single)
  | many (f : Free) (h : FKMLDouble.twoFree f)

def Restriction.mask : Restriction → Free
  | .one k => k.mask
  | .many f _ => f

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    {Q T : ℕ → Ω → Chart}

/-- Twice the gain in the common experiment. -/
def twiceValue : Restriction → Peaks → ℝ
  | .one k => fun p ↦ 2 * (k.peakData p).2
  | .many f _ => fun p ↦ 2 * (project ht (shapes t f) p).2

theorem continuous_twiceValue (a : Restriction) : Continuous (twiceValue ht a) := by
  cases a with
  | one k =>
    simp only [twiceValue, Single.peakData]
    split <;> fun_prop
  | many f _ =>
    have hv := FKMLDouble.fit_continuous (curvature ht) (shapes t f)
    simp only [twiceValue, project, criterion]
    fun_prop

theorem total_control (a : Restriction) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t a.mask Q) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P,
      |(totalRatio s t Q i.1 i.2).2 - twiceValue ht a (both s ht i.1 i.2)| < ε := by
  cases a with
  | one k =>
    filter_upwards [k.compare_one s ht hm h he] with i hi using hi.2.2
  | many f hf =>
    have hl := lower_bound s ht hf
    have hu := upper_bound s ht hf hm h
    filter_upwards [compare s ht hf hm h hl hu (half_pos he),
      gain_eq_total s ht hf hm h, highProbability_atTop P (eventually_ge_atTop 3)]
      with i hi hj hn
    rw [truth_total s ht, ← EReal.coe_add] at hj
    simp only [totalRatio, ite_eq_left hn, hj, truth_total s ht, EReal.toReal_coe,
      add_sub_cancel_left, withGain, twiceValue, ← mul_sub, abs_mul,
      abs_of_pos (zero_lt_two : (0 : ℝ) < 2)]
    exact (mul_comm (2 : ℝ) _).trans_lt ((lt_div_iff₀ zero_lt_two).mp hi.2.2)

theorem joint_totals (a b : Restriction)
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : GlobalFit s t a.mask Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hg : GlobalFit s t b.mask T) :
    TendstoInDistribution (fun n w ↦ ((totalRatio s t Q n w).2, (totalRatio s t T n w).2))
      atTop (fun z ↦ (twiceValue ht a (bothReport t z), twiceValue ht b (bothReport t z)))
      (fun _ ↦ P) (experiment t) := by
  have h := (both_limit s ht).continuous_comp
    ((continuous_twiceValue ht a).prodMk (continuous_twiceValue ht b))
  exact fkml_pair_limit (A := fun n w ↦ (totalRatio s t Q n w).2)
    (B := fun n w ↦ (totalRatio s t T n w).2) h
    (fun n ↦ (total_measurable s ht hm hf n).snd)
    (fun n ↦ (total_measurable s ht hn hg n).snd)
    (fun _ ↦ total_control s ht a hm hf) (fun _ ↦ total_control s ht b hn hg)

theorem contrast (a b : Restriction)
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : GlobalFit s t a.mask Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hg : GlobalFit s t b.mask T) :
    TendstoInDistribution (fun n w ↦ (totalRatio s t Q n w).2 - (totalRatio s t T n w).2)
      atTop (fun z ↦ twiceValue ht a (bothReport t z) - twiceValue ht b (bothReport t z))
      (fun _ ↦ P) (experiment t) := by
  have h := (joint_totals s ht a b hm hf hn hg).continuous_comp
    (show Continuous (fun p : ℝ × ℝ ↦ p.1 - p.2) by fun_prop)
  exact h

theorem right_contrast (a b : Restriction)
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : RightFit s t a.mask Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hg : RightFit s t b.mask T) :
    TendstoInDistribution (fun n w ↦
      (rightTotalRatio s t Q n w).2 - (rightTotalRatio s t T n w).2)
      atTop (fun z ↦ twiceValue ht a (bothReport t z) - twiceValue ht b (bothReport t z))
      (fun _ ↦ P) (experiment t) := by
  have h := contrast (orientedRight s) ht a b (reflected_measurable hm) ((right_iff s).mp hf)
    (reflected_measurable hn) ((right_iff s).mp hg)
  refine h.congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  filter_upwards [right_total_eq s ht hf n, right_total_eq s ht hg n] with w hx hy
  rw [hx, hy]

end Asymptotics.FKMLTransition
