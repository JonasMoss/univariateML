module

public import Asymptotics.Families.TukeyContactFit
import all Asymptotics.Families.TukeyHeldScaleScore
import all Asymptotics.Families.TukeyHeldJumpEndpoints

set_option linter.style.header false

/-!
# Laplace limit for the competing contact decisions

## Deviations

Both location and data are standardized here. All global maximizers
are covered. The two uniform aliases are excluded.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.TukeyLambdaRegular.Contact
open UnivariateML.LocScaleTukeyLambda
open UnivariateML.Endpoint
variable {n : ℕ} {l : ℝ}

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def left (s : IIDSample P (boundedQuantileLaw 0 1 l)) (n : ℕ) (ω : Ω) :=
  (n:ℝ) * (Threshold.sampleMin s n ω + 1/l)

def right (s : IIDSample P (boundedQuantileLaw 0 1 l)) (n : ℕ) (ω : Ω) :=
  (n:ℝ) * (1/l - Threshold.sampleMax s n ω)

theorem gap_limit (hl : 1 < l) (s : IIDSample P (boundedQuantileLaw 0 1 l))
    (A B : Set ℝ) (hA : MeasurableSet A) (hB : MeasurableSet B)
    (ha : expMeasure 1 (frontier A) = 0) (hb : expMeasure 1 (frontier B) = 0) :
    Tendsto (fun n ↦ P.real {ω | left s n ω ∈ A ∧ right s n ω ∈ B}) atTop
      (𝓝 ((expMeasure 1).real A * (expMeasure 1).real B)) := by
  let := isProbabilityMeasure_expMeasure (show (0 : ℝ) < 1 from one_pos)
  let ν := (expMeasure 1).prod (expMeasure 1)
  have h : TendstoInDistribution (fun n ω ↦ (left s n ω, right s n ω)) atTop id
      (fun _ ↦ P) ν := by
    simpa only [left, right, leftEdge, rightEdge, ν, zero_sub, sub_neg_eq_add, zero_add, div_one]
      using bounded_extreme_joint one_pos hl s
  have hbd : ν.map id (frontier (A ×ˢ B)) = 0 := by
    rw [Measure.map_id, frontier_prod_eq]
    apply measure_union_null
    · dsimp [ν]; rw [Measure.prod_prod, hb, mul_zero]
    · dsimp [ν]; rw [Measure.prod_prod, ha, zero_mul]
  have ht := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' h.tendsto hbd
  change Tendsto (fun n ↦ (P.map (fun ω ↦ (left s n ω, right s n ω))) (A ×ˢ B))
    atTop (𝓝 (ν.map id (A ×ˢ B))) at ht
  rw [Measure.map_id] at ht
  have ht' := (ENNReal.continuousAt_toReal (measure_ne_top ν (A ×ˢ B))).tendsto.comp ht
  change Tendsto (fun n ↦ (P.map (fun ω ↦ (left s n ω, right s n ω))).real (A ×ˢ B))
    atTop (𝓝 (ν.real (A ×ˢ B))) at ht'
  dsimp [ν] at ht'
  rw [measureReal_prod_prod] at ht'
  exact ht'.congr fun n ↦ by
    rw [measureReal_def, Measure.map_apply_of_aemeasurable (h.forall_aemeasurable n) (hA.prod hB)]
    rfl

/-- The winning sign becomes fair uniformly over all measurable events
on the pair of scaled gaps, including events varying with sample size. -/
theorem fair (hl : 1 < l) (h2 : l < 2) (s : IIDSample P (boundedQuantileLaw 0 1 l))
    (m : EstimatorSequence Ω ℝ) (hm : HeldScaleLocationFits s m) {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ n in atTop, ∀ E : Set (ℝ × ℝ), MeasurableSet E →
      let F := {ω | (left s n ω, right s n ω) ∈ E}
      |P.real (F ∩ {ω | 0 < m.estimate n ω}) - P.real F / 2| < ε ∧
      |P.real (F ∩ {ω | m.estimate n ω < 0}) - P.real F / 2| < ε := by
  let h := zero_lt_one.trans hl
  filter_upwards [split hl h2 s hε, eventually_ge_atTop 3] with n hs hn3 E hE
  have hn : 0 < n := by omega
  let G (x : Fin n → ℝ) := ((n:ℝ) * upper hn l x, (n:ℝ) * (1/l - sampleMax hn x))
  let F := {x | inside l x} ∩ G ⁻¹' E
  have hg : Measurable G :=
    (((lo_meas hn).add_const _).const_mul _).prodMk (((hi_meas hn).const_sub _).const_mul _)
  have hf : MeasurableSet F := (inside_meas n l).inter (hE.preimage hg)
  have hs' := hs hn F hf (fun _ hx ↦ hx.1) (by
    intro x
    have he : G (flip hn x) = G x := by
      unfold G upper
      rw [(extrema_flip hn x).1, (extrema_flip hn x).2]
    change (inside l (flip hn x) ∧ G (flip hn x) ∈ E) ↔ inside l x ∧ G x ∈ E
    rw [he]
    exact and_congr_left' ⟨fun hx ↦ by simpa only [flip_flip hn x] using flip_inside hn hx,
      flip_inside hn⟩)
  let D := {ω | (left s n ω, right s n ω) ∈ E}
  have hf' : data s n ⁻¹' F =ᵐ[P] D := by
    filter_upwards [supported h s n] with ω hx
    change (inside l (data s n ω) ∧ G (data s n ω) ∈ E) ↔ (left s n ω, right s n ω) ∈ E
    rw [and_iff_right hx, left, right, Threshold.sampleMin_eq_fin s hn,
      Threshold.sampleMax_eq_fin s hn]
    rfl
  have hw : ∀ᵐ ω ∂P, (0 < gain hn h (data s n ω) ↔ 0 < m.estimate n ω) ∧
      (gain hn h (data s n ω) < 0 ↔ m.estimate n ω < 0) := by
    filter_upwards [supported h s n, decision_ae hn hn3 hl h2 s, hm n hn] with ω hx hg' hm'
    rw [(best_rule hn hl h2 s ω hx).2 _ hm' hg', rule]
    have hz := signs hn hx
    split <;> constructor <;> constructor <;> intro <;> grind
  have hu : data s n ⁻¹' (F ∩ {x | 0 < gain hn h x}) =ᵐ[P] D ∩ {ω | 0 < m.estimate n ω} := by
    filter_upwards [hf', hw] with ω hω he
    exact and_congr hω he.1
  have hd : data s n ⁻¹' (F ∩ {x | gain hn h x < 0}) =ᵐ[P] D ∩ {ω | m.estimate n ω < 0} := by
    filter_upwards [hf', hw] with ω hω he
    exact and_congr hω he.2
  dsimp only at hs'
  rw [data_prob h s hf, measureReal_congr hf',
    data_prob h s (hf.inter (measurableSet_lt measurable_const (gain_meas hn h))),
    data_prob h s (hf.inter (measurableSet_lt (gain_meas hn h) measurable_const)),
    measureReal_congr hu, measureReal_congr hd] at hs'
  exact hs'


theorem tails (hl : 1 < l) (h2 : l < 2) (s : IIDSample P (boundedQuantileLaw 0 1 l))
    (m : EstimatorSequence Ω ℝ) (hm : HeldScaleLocationFits s m) {t : ℝ} (ht : 0 ≤ t) :
    Tendsto (fun (n : ℕ) ↦ P.real {ω | t < (n:ℝ) * m.estimate n ω}) atTop
      (𝓝 (exp (-t) / 2)) ∧
    Tendsto (fun (n : ℕ) ↦ P.real {ω | (n:ℝ) * m.estimate n ω ≤ -t}) atTop
      (𝓝 (exp (-t) / 2)) := by
  let := isProbabilityMeasure_expMeasure (show (0 : ℝ) < 1 from one_pos)
  let := Threshold.exp_nullSingleton (a:=1)
  have hu := gap_limit hl s (Ioi t) univ measurableSet_Ioi MeasurableSet.univ
    (by rw [frontier_Ioi]; exact measure_singleton _) (by simp)
  have hd := gap_limit hl s univ (Ici t) MeasurableSet.univ measurableSet_Ici
    (by simp) (by rw [frontier_Ici]; exact measure_singleton _)
  have hex : (expMeasure 1).real (Ici t) = exp (-t) := by
    rw [show Ici t = Ioi t ∪ {t} by ext x; simp [le_iff_lt_or_eq],
      measureReal_union (by simp) (measurableSet_singleton _), Threshold.exp_tail one_pos]
    simp [ht, measureReal_def]
  rw [hex, probReal_univ, one_mul] at hd
  rw [probReal_univ, mul_one, Threshold.exp_tail one_pos, ite_eq_left ht, one_mul] at hu
  let U (n : ℕ) := {ω | (left s n ω, right s n ω) ∈ Ioi t ×ˢ (univ : Set ℝ)}
  let D (n : ℕ) := {ω | (left s n ω, right s n ω) ∈ (univ : Set ℝ) ×ˢ Ici t}
  have he (n : ℕ) (hn : 0 < n) :
      {ω | t < (n:ℝ) * m.estimate n ω} =ᵐ[P] U n ∩ {ω | 0 < m.estimate n ω} ∧
      {ω | (n:ℝ) * m.estimate n ω ≤ -t} =ᵐ[P] D n ∩ {ω | m.estimate n ω < 0} := by
    have hh : ∀ᵐ ω ∂P, (m.estimate n ω < 0 ∧ (n:ℝ) * m.estimate n ω = -right s n ω) ∨
        (0 < m.estimate n ω ∧ (n:ℝ) * m.estimate n ω = left s n ω) := by
      filter_upwards [supported (zero_lt_one.trans hl) s n, hm n hn] with ω hx hm'
      obtain ⟨p, hp, hp'⟩ := hm'
      have hz := signs hn hx
      unfold lower upper data at hz
      rw [← Threshold.sampleMin_eq_fin s hn, ← Threshold.sampleMax_eq_fin s hn] at hz
      rcases heldScale_ushaped_endpoint_selection one_pos hl h2 s hn ω _ _ hp hp' with h | h
      · left
        rw [h, right]
        exact ⟨hz.1, by ring⟩
      · right
        rw [h]
        exact ⟨hz.2, rfl⟩
    have hn' : 0 < (n:ℝ) := by positivity
    constructor
    · filter_upwards [hh] with ω hw
      change t < (n:ℝ) * m.estimate n ω ↔ (t < left s n ω ∧ True) ∧ 0 < m.estimate n ω
      rcases hw with ⟨ha, hb⟩ | ⟨ha, hb⟩
      · simp [ha.not_gt, not_lt.mpr ((mul_neg_of_pos_of_neg hn' ha).le.trans ht)]
      · simp [ha, hb]
    · filter_upwards [hh] with ω hw
      change (n:ℝ) * m.estimate n ω ≤ -t ↔ (True ∧ t ≤ right s n ω) ∧ m.estimate n ω < 0
      rcases hw with ⟨ha, hb⟩ | ⟨ha, hb⟩
      · simp [ha, hb]
      · simp [ha.not_gt, not_le.mpr ((neg_nonpos.mpr ht).trans_lt (mul_pos hn' ha))]
  constructor
  · have h0 : Tendsto (fun n : ℕ ↦ P.real {ω | t < (n:ℝ) * m.estimate n ω} -
        P.real (U n) / 2) atTop (𝓝 0) := by
      apply Metric.tendsto_nhds.mpr
      intro ε hε
      filter_upwards [fair hl h2 s m hm hε, eventually_gt_atTop 0] with n hf hn
      rw [Real.dist_eq, sub_zero, measureReal_congr (he n hn).1]
      exact (hf _ (measurableSet_Ioi.prod MeasurableSet.univ)).1
    have h1 : Tendsto (fun n ↦ P.real (U n) / 2) atTop (𝓝 (exp (-t) / 2)) := hu.div_const 2
    simpa only [sub_add_cancel, zero_add] using h0.add h1
  · have h0 : Tendsto (fun n : ℕ ↦ P.real {ω | (n:ℝ) * m.estimate n ω ≤ -t} -
        P.real (D n) / 2) atTop (𝓝 0) := by
      apply Metric.tendsto_nhds.mpr
      intro ε hε
      filter_upwards [fair hl h2 s m hm hε, eventually_gt_atTop 0] with n hf hn
      rw [Real.dist_eq, sub_zero, measureReal_congr (he n hn).2]
      exact (hf _ (MeasurableSet.univ.prod measurableSet_Ici)).2
    have h1 : Tendsto (fun n ↦ P.real (D n) / 2) atTop (𝓝 (exp (-t) / 2)) := hd.div_const 2
    simpa only [sub_add_cancel, zero_add] using h0.add h1

end Asymptotics.TukeyLambdaRegular.Contact

namespace Asymptotics.TukeyLambdaRegular
open Threshold
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The same global MLE law throughout both nonuniform jump regimes. -/
theorem heldScale_contact_limit {l : ℝ} (hl : 1 < l) (hne : l ≠ 2)
    (s : IIDSample P (boundedQuantileLaw 0 1 l)) (m : EstimatorSequence Ω ℝ)
    (hm : HeldScaleLocationFits s m) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n:ℝ) * m.estimate n ω) atTop id (fun _ ↦ P)
      symmetricContactLaw := by
  rcases lt_or_gt_of_ne hne with h2 | h2
  case inr => exact heldScale_bv_contact_limit h2 s m hm
  apply distribution_of_tails (fun n ↦ (m.measurable_estimate n).aemeasurable.const_mul _)
  intro t
  rw [symmetricContactLaw_tail]
  by_cases ht : 0 ≤ t
  · rw [ite_eq_left ht]
    exact (Contact.tails hl h2 s m hm ht).1
  · rw [ite_eq_right ht]
    have h := (Contact.tails hl h2 s m hm (t := -t) (by linarith)).2
    have he (n : ℕ) : {ω | t < (n:ℝ) * m.estimate n ω} =
        {ω | (n:ℝ) * m.estimate n ω ≤ t}ᶜ := by ext ω; simp [not_le]
    have h' := (tendsto_const_nhds (x := (1:ℝ))).sub h
    rw [neg_neg] at h'
    apply h'.congr
    intro n
    rw [show (fun ω ↦ (n:ℝ) * m.estimate n ω) ⁻¹' Ioi t =
      {ω | t < (n:ℝ) * m.estimate n ω} by rfl, he, probReal_compl_eq_one_sub]
    exact measurableSet_le ((m.measurable_estimate n).const_mul _) measurable_const

end Asymptotics.TukeyLambdaRegular
end
end
