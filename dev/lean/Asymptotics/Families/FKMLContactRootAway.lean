module

public import Asymptotics.Families.FKMLContactFractionalEnd
public import Asymptotics.Families.FKMLContactPeakControl
public import Asymptotics.Inference.PoissonPivot
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Excluding vanishing empirical roots in fractional contact limits

The limiting Poisson root has no atom at zero. By the closed-set
inequality the probability of a small interval around the empirical
root can therefore be made arbitrarily small. This allows sign-based
projections and score comparisons with a nonzero denominator.

## Deviations
The opposite shape lies strictly between one half and one. No
finite-sample density for the root is assumed.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
open Asymptotics.FKMLJoint (Pair)
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLContact.Vector (active anchor witness witness_bound)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart} {L : Filter (ℕ × Ω)}

attribute [local instance] poissonLaw_probability

theorem root_away (ht : t ∈ Ioo (1 / 2 : ℝ) 1) {D : ℕ × Ω → Prop}
    (h : ∀ a > (0 : ℝ), ∀ᶠ i in highProbability P, a ≤ |empiricalRoot s t i.1 i.2| → D i) :
    ∀ᶠ i in highProbability P, D i := by
  let μ : Measure ℝ := poissonRootLaw (1/t)
  have hα := exponent ht
  have hzero : μ {0} = 0 := poissonRootLaw_atomless hα.1 hα.2 0
  have hX := (empirical_joint s ht).continuous_comp continuous_snd
  have hmap : ((poissonLaw (1/t)).prod contactLaw).map
      (fun z : PoissonSpace × ℝ ↦ poissonRoot (1/t) z.1) = μ := by
    change ((poissonLaw (1/t)).prod contactLaw).map (poissonRoot (1/t) ∘ Prod.fst) = μ
    rw [← Measure.map_map (measurable_poissonRoot _) measurable_fst]
    simp [Measure.map_fst_prod,μ,poissonRootLaw]
  rw [highProbability_iff]
  refine tendsto_order.2 ⟨fun _ hq ↦ Eventually.of_forall fun _ ↦ hq.trans_le bot_le, ?_⟩
  intro η hη
  have hη' := ENNReal.half_pos hη.ne'
  obtain ⟨U,hU,ho,hsmall⟩ := Set.exists_isOpen_lt_of_lt ({0} : Set ℝ) _
    (hzero.trans_lt hη')
  obtain ⟨a,ha,hsub⟩ := Metric.isOpen_iff.mp ho 0 (hU (mem_singleton _))
  let K := Metric.closedBall (0:ℝ) (a/2)
  have hK : IsClosed K := Metric.isClosed_closedBall
  have hm : μ K < η/2 :=
    (measure_mono ((Metric.closedBall_subset_ball (half_lt_self ha)).trans hsub)).trans_lt hsmall
  have hb : limsup (fun n ↦ (P.map (empiricalRoot s t n)) K) atTop ≤
      ((poissonLaw (1/t)).prod contactLaw).map
        (fun z : PoissonSpace × ℝ ↦ poissonRoot (1/t) z.1) K :=
    ProbabilityMeasure.limsup_measure_closed_le_of_tendsto hX.tendsto hK
  rw [hmap] at hb
  have he := eventually_lt_of_limsup_lt (hb.trans_lt hm)
    (show atTop.IsBoundedUnder (· ≤ ·) (fun n ↦ (P.map (empiricalRoot s t n)) K) from
      ⟨⊤, Eventually.of_forall fun _ ↦ le_top⟩)
  filter_upwards [he,(highProbability_iff.mp (h _ (half_pos ha))).eventually
    (Iio_mem_nhds hη')] with n hn hbad
  rw [Measure.map_apply_of_aemeasurable (empirical_meas s ht _) hK.measurableSet] at hn
  refine lt_of_le_of_lt (le_trans (measure_mono ?_) (measure_union_le _ _))
    ((ENNReal.add_lt_add hn hbad).trans_le (ENNReal.add_halves η).le)
  intro w hw
  by_cases hz : a/2 ≤ |empiricalRoot s t n w|
  · exact Or.inr fun hh ↦ hw (hh hz)
  exact Or.inl (Metric.mem_closedBall.mpr (by simpa [Real.dist_eq] using (not_le.mp hz).le))

def picked (f : Free) (x : Pair) : ℝ := if gainEnd f x.1 = 0 then 0 else x.2

theorem measurable_picked (f : Free) : Measurable (picked f) :=
  Measurable.ite (measurableSet_eq_fun
    ((continuous_gainEnd f).measurable.comp measurable_fst) measurable_const)
    measurable_const measurable_snd

theorem gainEnd_cases (f : Free) (z : ℝ) : gainEnd f z = 0 ∨ gainEnd f z = z := by
  unfold gainEnd
  split_ifs <;> grind

theorem picked_limit {ι : Type*} {F : Filter ι} {X : ι → Pair} {x : Pair}
    (f : Free) (hx : Tendsto X F (𝓝 x)) (hz : x.1 ≠ 0) :
    Tendsto (fun i ↦ picked f (X i)) F (𝓝 (picked f x)) := by
  have h : ∀ᶠ i in F, gainEnd f (X i).1 = 0 ↔ gainEnd f x.1 = 0 := by
    rcases hz.lt_or_gt with hn|hp
    · filter_upwards [hx.fst_nhds.eventually_lt_const hn] with i hi
      unfold gainEnd
      simp only [max_eq_left hn.le,max_eq_left hi.le,min_eq_right hn.le,min_eq_right hi.le]
      split_ifs <;> simp [hn.ne,hi.ne]
    filter_upwards [hx.fst_nhds.eventually (lt_mem_nhds hp)] with i hi
    unfold gainEnd
    simp only [max_eq_right hp.le,max_eq_right hi.le,min_eq_left hp.le,min_eq_left hi.le]
    split_ifs <;> simp [hp.ne',hi.ne']
  unfold picked
  by_cases hu : gainEnd f x.1 = 0
  · rw [ite_eq_left hu]
    exact tendsto_const_nhds.congr' (h.mono fun _ hi ↦ (ite_eq_left (hi.mpr hu)).symm)
  rw [ite_eq_right hu]
  exact hx.snd_nhds.congr' (h.mono fun _ hi ↦ (ite_eq_right (mt hi.mp hu)).symm)

end Asymptotics.FKMLContact
