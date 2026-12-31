module

public import Asymptotics.Families.FKMLDoubleChart
import all Asymptotics.Confine.AffinityWindow
import all Asymptotics.Families.FKMLFractionalMass
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global double-critical likelihood with location and scale holds

## Deviations
Issue #142. The input is any measurable maximizing sequence for the
ordinary extended likelihood. Both shape parameters are held at truth.
-/

@[expose] public section
noncomputable section
open Set Filter MeasureTheory ProbabilityTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
open Asymptotics.FKMLGlobal Asymptotics.Endpoint Asymptotics.FKMLCritical
namespace Asymptotics.FKMLDouble

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw)
    {l b : Bool} {n : ℕ} {w : Ω} {e : V} {q : Chart}

def total (n : ℕ) (w : Ω) := extendedTotal (leftGaps s c c) logE n w

def baseline (n : ℕ) (w : Ω) :=
  ∑ j ∈ Finset.range n, log (densityAt c c (inside (s.obs j w)) (truth c c))

private theorem finite (hs : Supported s n w e) :
    likelihood s c c n w (trialChart n e) =
      ↑(localGain s n w e + baseline s n w) := by
  unfold localGain actual fixedGain baseline
  rw [Finset.sum_sub_distrib,sub_add_cancel]
  unfold likelihood extendedTotal
  refine Eq.trans ?_ (map_sum Real.toERealAddHom _ _).symm
  refine Finset.sum_congr rfl fun j hj ↦ ?_
  have h := hs j (Finset.mem_range.mp hj)
  have he : densityAt c c (inside (s.obs j w)) (trialChart n e) =
      densityAt c c (s.obs j w) (trialChart n e) := by
    have hi : inside (inside (s.obs j w)) = inside (s.obs j w) :=
      ite_eq_left (inside_mem _)
    simp only [densityAt,hi]
  have hp : densityAt c c (s.obs j w) (trialChart n e) ≠ 0 := by
    unfold densityAt
    dsimp only
    rw [mem_Ioo,distance] at h
    rw [ite_eq_left h]
    exact (exp_pos _).ne'
  change AffinityWindow.logL _ _ _ = ↑(log (densityAt c c (inside (s.obs j w)) (trialChart n e)))
  rw [he,AffinityWindow.logL,ite_eq_right hp]

private theorem to_local (hq : q ∈ physicalSet l b) :
    total s n w q = likelihood s c c n w (toChart c c q) := by
  have ha : 0 < q.2.1 := by rw [hq.2.1]; exact half_mem.1
  have hb : 0 < q.2.2 := by rw [hq.2.1]; exact half_mem.1
  rw [← likelihood_fromChart s (chart_mem hq),fromChart_toChart half_mem.1 half_mem.1 ha hb]
  rfl

theorem transfer (hn : 1 < n) (hq : q ∈ physicalSet l b)
    (hm : IsMaxOn (total s n w) (physicalSet l b) q) :
    scaled n q ∈ feasibleEnds s (fixedFlags l b) n w ∧
    IsMaxOn (localGain s n w) (feasibleEnds s (fixedFlags l b) n w) (scaled n q) := by
  have H : total s n w (trueParam c c) ≤ total s n w q := hm (true_mem l b)
  rw [to_local s (true_mem l b),toChart_true half_mem.1 half_mem.1,
    to_local s hq,← trial_scaled hn hq] at H
  have hs : Supported s n w (scaled n q) := supported half_mem.1 half_mem.1 s H
  refine ⟨(supported_iff s hn (scaled_mem n hq)).mp hs,?_⟩
  intro y hy
  have ht := (supported_iff s hn hy.1).mpr hy
  have hz : trialChart n y ∈ localSet c c :=
    ⟨half_mem,half_mem,lt_trans (ht 0 (by omega)).1 (ht 0 (by omega)).2⟩
  have hu : total s n w (fromChart c c (trialChart n y)) ≤ total s n w q :=
    hm (physical_trial hy.1 hz)
  rw [to_local s hq,← trial_scaled hn hq,finite s hs] at hu
  unfold total at hu
  rw [likelihood_fromChart s hz,finite s ht,EReal.coe_le_coe_iff,add_le_add_iff_right] at hu
  exact hu

theorem measurable_scaled (n : ℕ) : Measurable (scaled n) := by
  have hv : Continuous vec := by
    unfold vec
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
    apply continuous_pi
    intro i
    fin_cases i <;> simp <;> fun_prop
  exact (show Measurable (fun _ : Chart ↦ criticalRate n) from measurable_const).smul
    (hv.measurable.comp (measurable_toChart c c).fst)

private theorem measurable_term (n : ℕ) :
    Measurable (fun z : ℝ × V ↦ fixedGain c c (inside z.1)
      (z.2 0 / criticalRate n) (z.2 1 / criticalRate n)) := by
  have hg := measurable_gap c c
  have hi := measurable_inside
  have hc := cdf_mono c c |>.measurable
  unfold fixedGain
  apply Measurable.sub
  · apply Measurable.log
    unfold densityAt endpointLog FKMLFractionalDensity.logDensity spanUnits
    dsimp only
    apply Measurable.ite
    · rw [Set.ofPred_and]; apply MeasurableSet.inter <;> apply measurableSet_lt <;> fun_prop
    · fun_prop
    exact measurable_const
  exact ((densityAt_measurable c c (truth c c)).comp (hi.comp measurable_fst)).log

theorem measurable_gain (p : Ω → V) (hp : AEMeasurable p P) (n : ℕ) :
    AEMeasurable (fun w ↦ localGain s n w (p w)) P := by
  unfold localGain actual
  refine Finset.aemeasurable_fun_sum _ ?_
  intro j _
  have H := (measurable_term n).comp_aemeasurable ((s.law j).aemeasurable.prodMk hp)
  simp only [Function.comp_def] at H
  exact H

/-- Location only, scale only and their joint fit, using the global extended
likelihood. The first output gives the two outward endpoint errors and the
second gives the log likelihood gain relative to truth. -/
theorem mle [IsProbabilityMeasure P] (l b : Bool) (Q : ℕ → Ω → Chart)
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hmax : ∀ᶠ i in highProbability P, Q i.1 i.2 ∈ physicalSet l b ∧
      IsMaxOn (total s i.1 i.2) (physicalSet l b) (Q i.1 i.2)) :
    TendstoInDistribution (fun n w ↦
      (scaled n (Q n w),localGain s n w (scaled n (Q n w)))) atTop
      (fixedReport (fixedFlags l b)) (fun _ ↦ P) law := by
  have hp := fun n ↦ (measurable_scaled n).comp_aemeasurable (hm n)
  refine global_limit s (fixedFlags l b) hp (fun n ↦ measurable_gain s _ (hp n) n) ?_
  filter_upwards [highProbability_atTop P (eventually_gt_atTop 1),hmax] with i hn hi
  exact transfer s hn hi.1 hi.2

/-- Exact interpretation of the report on the global fit event. -/
theorem report_eq (hn : 1 < n) (hq : q ∈ physicalSet l b)
    (hm : IsMaxOn (total s n w) (physicalSet l b) q) :
    scaled n q = criticalRate n • vec (2*q.1.2-q.1.1,q.1.1+2*q.1.2-2) ∧
    total s n w q = ↑(localGain s n w (scaled n q) + baseline s n w) ∧
    total s n w (trueParam c c) = ↑(baseline s n w) := by
  have hs := (supported_iff s hn (scaled_mem n hq)).mpr (transfer s hn hq hm).1
  refine ⟨?_,?_,?_⟩
  · unfold scaled
    simp only [toChart,hq.2.1]
    congr 3 <;> ring
  · rw [to_local s hq,← trial_scaled hn hq,finite s hs]
  · rw [to_local s (true_mem l b),toChart_true half_mem.1 half_mem.1]
    have hz : trialChart n 0 = truth c c := by simp [trialChart,truth]
    have ht : Supported s n w 0 := by
      unfold Supported
      rw [hz]
      exact supported half_mem.1 half_mem.1 s le_rfl
    have h0 : localGain s n w 0 = 0 := by simp [localGain,actual,fixedGain,truth]
    simpa only [hz,h0,zero_add] using finite s ht

end Asymptotics.FKMLDouble
