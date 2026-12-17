module

public import Asymptotics.Families.LeftEMGEdgeTransfer
public import Asymptotics.Families.LeftEMGEdgeResidual
public import Asymptotics.Families.LeftEMGEdgeDiameter
public import Asymptotics.Families.LeftEMGEdgeFullReport
public import Asymptotics.Families.LeftEMGEdgeFar
import PaperLib.Probability.CentralLimitTheorem.PolyaSlutsky

set_option linter.style.header false

/-! # Unrestricted EMG fitting at translated exponential truth

Every maximizer over the full closure enters the same chart with
probability tending to one. The diameter of all normalized reports
then tends to zero in probability, including the hard decision.

## Deviations

The fit is the exact maximum in the closure with inclusive hard contact.
Any measurable report agreeing with a maximizing fit with probability
tending to one is allowed. No finite-sample uniqueness is assumed.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftEMGEdgeGlobal
open LeftEMGEdgeWindow LeftEMGEdgeSample LeftEMGEdgeLaw LeftEMGEdgeTransfer
open LeftEMGEdgeDiameter LeftEMGEdgeResidual LeftEMGEdgeFull
open Twopiece4GedPathLaw Twopiece4GedProfilePath

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {e c ε : ℝ}

theorem diameter (hc : 0 < c) (s : IIDSample P (translated e c)) (hε : 0 < ε) :
    Tendsto (fun n ↦ P {ω | ¬ ∀ hn : 0 < n, data s n ω ∉ bad e c ε hn}) atTop (𝓝 0) := by
  refine transfer hc s (fun _ hn ↦ (bad e c ε hn)ᶜ)
    (fun _ hn ↦ (bad_measurable e c ε hn).compl)
    (fun _ hn σ y ↦ not_congr (bad_perm e c ε hn σ y)) ?_
  filter_upwards [raw_positive, centered_ae, close hε] with x hx hm hd
  filter_upwards [hd, hm.eventually (le_mem_nhds (by norm_num : (19 : ℝ) / 20 < 1))]
    with n h hmn hn
  rintro ⟨p,hp,hp',q,hq,hq',hsep⟩
  unfold out at hsep
  rw [mean_obs e hc hn hx, max_eq_right hmn, obs_min hn e hc hx] at hsep
  rw [objective_obs e hc hn hx hmn] at hp' hq' hsep
  exact (h p q ⟨hp,hp'⟩ ⟨hq,hq'⟩).not_ge hsep

def good (e c : ℝ) {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) : Prop :=
  e < first hn y ∧ 19 / 20 ≤ mean c hn y ∧ FarLoss e c y

theorem entry (hc : 0 < c) (s : IIDSample P (translated e c)) :
    Tendsto (fun n ↦ P {ω | ¬ ∀ hn : 0 < n, good e c hn (data s n ω)}) atTop (𝓝 0) := by
  have h := (sample_conditions hc s).add (LeftEMGEdgeConfine.far_loss hc s)
  rw [zero_add] at h
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h (fun _ ↦ bot_le) ?_
  intro n
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro ω hω
  by_contra he
  simp only [mem_union, mem_ofPred_eq, not_or, not_not] at he
  exact hω fun hn ↦ ⟨(he.1 hn).1, (he.1 hn).2, he.2⟩

def wins {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) (z : Model) : Prop :=
  z ∈ feasible hn y ∧ IsMaxOn (likelihood y) (feasible hn y) z

theorem attainment (hc : 0 < c) (s : IIDSample P (translated e c)) :
    Tendsto (fun n ↦ P {ω | ¬ ∀ hn : 0 < n, ∃ z, wins hn (data s n ω) z}) atTop (𝓝 0) := by
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds (entry hc s)
    (fun _ ↦ bot_le) fun n ↦ measure_mono ?_
  intro ω hω h
  apply hω
  intro hn
  obtain ⟨he, hm, hf⟩ := h hn
  exact ⟨_, global_max hc hn he.le hm hf⟩

theorem all_close (hc : 0 < c) (s : IIDSample P (translated e c)) (hε : 0 < ε) :
    Tendsto (fun n ↦ P {ω | ¬ ∀ hn : 0 < n, ∀ z, wins hn (data s n ω) z →
      dist (statistic e c n (data s n ω)) (physicalReport e c hn (data s n ω) z) < ε})
      atTop (𝓝 0) := by
  have h := (entry hc s).add (diameter hc s hε)
  rw [zero_add] at h
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h (fun _ ↦ bot_le) ?_
  intro n
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro ω hω
  by_contra he
  simp only [mem_union, mem_ofPred_eq, not_or, not_not] at he
  apply hω
  intro hn z hz
  obtain ⟨hmin, hm, hf⟩ := he.1 hn
  obtain ⟨p,hp,hmax,hrep⟩ := global_report hc hn hmin hm hf hz.1 hz.2
  by_contra! hsep
  apply he.2 hn
  refine ⟨_, (fit_spec c hn _).1, (fit_max c hn _).1, p, hp, hmax, ?_⟩
  rw [hrep, statistic, dite_eq_left hn] at hsep
  simpa only [out, max_eq_right hm] using hsep

/-- A reported vector may use any tie rule, including an order-sensitive
or randomized one, and an arbitrary fallback on a vanishing event. -/
theorem global_law (hc : 0 < c) (s : IIDSample P (translated e c))
    {Y : ℕ → Ω → Report} (hm : ∀ n, AEMeasurable (Y n) P)
    (hw : Tendsto (fun n ↦ P {ω | ¬ ∀ hn : 0 < n, ∃ z, wins hn (data s n ω) z ∧
      Y n ω = physicalReport e c hn (data s n ω) z}) atTop (𝓝 0)) :
    TendstoInDistribution Y atTop target (fun _ ↦ P) (stdExpSpace.prod (gaussianReal 0 1)) := by
  refine tendstoInDistribution_of_tendsto_measure_dist_ge' (iid_chart_law hc s) hm ?_
  intro ε hε
  have h := hw.add (all_close hc s hε)
  rw [zero_add] at h
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop 0] with n hn
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro ω hd
  by_contra he
  simp only [mem_union, mem_ofPred_eq, not_or, not_not] at he
  obtain ⟨z, hz, hy⟩ := he.1 hn
  have ht := he.2 hn z hz
  rw [← hy, dist_comm] at ht
  exact ht.not_ge hd

#print axioms attainment
#print axioms global_law

end Asymptotics.LeftEMGEdgeGlobal
