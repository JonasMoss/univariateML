module

public import Asymptotics.Families.FKMLFractionalRoot
public import Asymptotics.Families.FKMLFractionalEdge
public import Asymptotics.Edge.FractionalPair
public import Asymptotics.Threshold.Joint
import all Asymptotics.Edge.General
import Mathlib.Tactic.Linarith

set_option linter.style.header false

/-!
# FKML joint compensated crossings from a single iid quantile sample

Both distances use the same uniform observation at each index. Their joint
limit factorizes even for unequal fractional powers. The normalization is
σ/t at each end, matching the gap CDF and density calculations.

## Deviations
The crossings include infeasible trials and use the compensated pole scores
of the limiting experiment. This does not identify them with the full
likelihood scores of a fitted distribution or prove joint convergence
with shape estimation.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.Endpoint Asymptotics.Edge.Pair

namespace Asymptotics.FKMLFractional

/-- The common law before applying the FKML quantile. -/
def unitLaw : Measure ℝ := volume.restrict (Ioo 0 1)

instance unitLaw_probability : IsProbabilityMeasure unitLaw where
  measure_univ := by
    rw [unitLaw, Measure.restrict_apply_univ, Real.volume_Ioo]
    simp

/-- This totalizes the quantile argument on a null set so separation
of the two edges holds at every input, including values outside (0,1). -/
def inside (p : ℝ) : ℝ := if p ∈ Ioo (0 : ℝ) 1 then p else 1/2

theorem inside_mem (p : ℝ) : inside p ∈ Ioo (0 : ℝ) 1 := by
  unfold inside
  split
  · assumption
  · constructor <;> norm_num

theorem measurable_inside : Measurable inside :=
  Measurable.ite measurableSet_Ioo measurable_id measurable_const

theorem inside_law : HasLaw inside unitLaw unitLaw := by
  refine HasLaw.id.congr ?_
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
  simp [inside, hp]

theorem reflected_inside_law : HasLaw (fun p ↦ 1 - inside p) unitLaw unitLaw := by
  have hr := (volume.measurePreserving_sub_left (1 : ℝ)).restrict_preimage
    (measurableSet_Ioo (a := (0 : ℝ)) (b := 1))
  have he : (fun x : ℝ ↦ 1 - x) ⁻¹' Ioo (0 : ℝ) 1 = Ioo 0 1 := by
    ext x
    change (0 < 1 - x ∧ 1 - x < 1) ↔ (0 < x ∧ x < 1)
    constructor <;> intro p <;> constructor <;> linarith [p.1, p.2]
  rw [he] at hr
  exact hr.hasLaw.comp inside_law

theorem gap_hasLaw (t r : ℝ) : HasLaw (gap t r) (gapLaw t r) unitLaw :=
  ⟨(measurable_gap t r).aemeasurable, rfl⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

/-- Left inward distances of the original observations. -/
def leftGaps (s : IIDSample P unitLaw) (t r : ℝ) : IIDSample P (gapLaw t r) where
  obs i ω := gap t r (inside (s.obs i ω))
  independent := s.independent.comp (fun _ ↦ gap t r ∘ inside)
    (fun _ ↦ (measurable_gap _ _).comp measurable_inside)
  law i := ((gap_hasLaw t r).comp inside_law).comp (s.law i)

/-- Right inward distances of those same observations. -/
def rightGaps (s : IIDSample P unitLaw) (t r : ℝ) : IIDSample P (gapLaw r t) where
  obs i ω := gap r t (1 - inside (s.obs i ω))
  independent := s.independent.comp (fun _ ↦ gap r t ∘ (fun p ↦ 1 - inside p))
    (fun _ ↦ (measurable_gap _ _).comp (measurable_const.sub measurable_inside))
  law i := ((gap_hasLaw r t).comp reflected_inside_law).comp (s.law i)

variable {t r : ℝ}

theorem unit_le_gaps (ht : t ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Ioo (0 : ℝ) 1)
    (p : ℝ) :
    1 ≤ gap t r (inside p) + gap r t (1 - inside p) := by
  have h (a b x : ℝ) (ha : a ∈ Ioo (0 : ℝ) 1) (hb : b ∈ Ioo (0 : ℝ) 1)
      (hx : x ∈ Ioo (0 : ℝ) 1) : x ≤ gap a b x := by
    refine le_trans ?_ (power_le_gap ha.1 ⟨by linarith [hb.1], hb.2.le⟩ ⟨hx.1.le, hx.2⟩)
    simpa only [Real.rpow_one] using Real.rpow_le_rpow_of_exponent_ge hx.1 hx.2.le ha.2.le
  have hp := inside_mem p
  have hv : 1 - inside p ∈ Ioo (0 : ℝ) 1 := ⟨sub_pos.mpr hp.2, by linarith [hp.1]⟩
  simpa using add_le_add (h _ _ _ ht hr hp) (h _ _ _ hr ht hv)

/-- The joint test of the two normalized endpoint scores converges to the
product of the Poisson threshold probabilities. No input independence between
the two tails, nor equality of the shapes, is needed. -/
theorem gap_crossing_pair [IsProbabilityMeasure P] (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) (u v a b : ℝ) :
    Tendsto (fun n ↦ P.real (crossing 1 (1 / t) (leftGaps s t r) u a n ∩
      crossing 1 (1 / r) (rightGaps s t r) v b n)) atTop
      (𝓝 ((poissonLaw (1 / t)).real (poissonThresholdCrossing (1 / t) u a) *
        (poissonLaw (1 / r)).real (poissonThresholdCrossing (1 / r) v b))) := by
  have ht' : t ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [ht.1], ht.2⟩
  have hr' : r ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [hr.1], hr.2⟩
  have ht'' : t ∈ Icc (-1 : ℝ) 1 := ⟨by linarith [ht.1], ht.2.le⟩
  have hr'' : r ∈ Icc (-1 : ℝ) 1 := ⟨by linarith [hr.1], hr.2.le⟩
  exact fractional_crossing_pair s (leftGaps s t r) (rightGaps s t r)
    ((measurable_gap t r).comp measurable_inside)
    ((measurable_gap r t).comp (measurable_const.sub measurable_inside))
    (fun _ _ ↦ rfl) (fun _ _ ↦ rfl) one_pos (unit_le_gaps ht' hr')
    (gap_edge ht' hr'') (gap_density ht' hr'') ((one_lt_div ht'.1).mpr ht.2)
    ((div_lt_iff₀ ht'.1).mpr (by linarith [ht.1]))
    (gap_edge hr' ht'') (gap_density hr' ht'') ((one_lt_div hr'.1).mpr hr.2)
    ((div_lt_iff₀ hr'.1).mpr (by linarith [hr.1])) u v a b

theorem root_tail_eq {α : ℝ} (ha : 1 < α) (ha2 : α < 2) (u : ℝ) :
    ((poissonLaw α).map (poissonRoot α)).real (Ioi u) =
      (poissonLaw α).real (poissonThresholdCrossing α u 0) := by
  rw [Measure.real, Measure.map_apply (measurable_poissonRoot _) measurableSet_Ioi, ← Measure.real]
  apply measureReal_congr
  filter_upwards [poisson_path_limit ha ha2] with w hw
  exact poisson_root_tail hw.2.2.1 hw.1 hw.2.1

/-- Any pair of measurable statistics whose upper-tail tests agree with
the compensated crossings at zero converges jointly to the independent
Poisson roots. The event identity is a hypothesis on the statistics. -/
theorem joint_root_law [IsProbabilityMeasure P] (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (Y : ℕ → Ω → ℝ × ℝ) (hm : ∀ n, AEMeasurable (Y n) P)
    (hY : ∀ u v : ℝ, ∀ᶠ n in atTop,
      (Y n ⁻¹' (Ioi u ×ˢ Ioi v)) =ᵐ[P]
        (crossing 1 (1 / t) (leftGaps s t r) u 0 n ∩
          crossing 1 (1 / r) (rightGaps s t r) v 0 n)) :
    let := poissonLaw_probability (1 / t)
    let := poissonLaw_probability (1 / r)
    let := (Measure.isProbabilityMeasure_map_iff
      (measurable_poissonRoot (1 / t)).aemeasurable).mpr
        (inferInstance : IsProbabilityMeasure (poissonLaw (1 / t)))
    let := (Measure.isProbabilityMeasure_map_iff
      (measurable_poissonRoot (1 / r)).aemeasurable).mpr
        (inferInstance : IsProbabilityMeasure (poissonLaw (1 / r)))
    TendstoInDistribution Y atTop id (fun _ ↦ P)
      (((poissonLaw (1 / t)).map (poissonRoot (1 / t))).prod
        ((poissonLaw (1 / r)).map (poissonRoot (1 / r)))) := by
  intro hQ hR hL hK
  apply Threshold.distribution_of_joint_tails hm
  intro u v
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  rw [Measure.real, Measure.prod_prod, ENNReal.toReal_mul, ← Measure.real, ← Measure.real,
    root_tail_eq ((one_lt_div ht0).mpr ht.2) ((div_lt_iff₀ ht0).mpr (by linarith [ht.1])),
    root_tail_eq ((one_lt_div hr0).mpr hr.2) ((div_lt_iff₀ hr0).mpr (by linarith [hr.1]))]
  refine (gap_crossing_pair s ht hr u v 0 0).congr' ?_
  filter_upwards [hY u v] with n hn
  exact measureReal_congr hn.symm


theorem gap_mean_pos (ht : t ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Icc (-1) 1) :
    0 < ∫ x, x⁻¹ ∂(gapLaw t r) := by
  have hint := Edge.inverse_moment_integrable (gap_edge ht hr) (gap_density ht hr) 1
    (by simpa using (one_lt_div ht.1).mpr ht.2)
  simp only [pow_one] at hint
  rw [integral_pos_iff_support_of_nonneg_ae _ hint]
  · have he : Function.support (fun x : ℝ ↦ x⁻¹) =ᵐ[gapLaw t r] univ := by
      filter_upwards [gap_pos_ae ht.1 hr] with x hx
      simp [Function.mem_support, hx.ne']
    rw [measure_congr he, measure_univ]
    exact zero_lt_one
  · filter_upwards [gap_pos_ae ht.1 hr] with x hx
    exact (inv_pos.mpr hx).le

/-- Root of the compensated sample pole score, with true centering.
Zero is only used for an empty sample. -/
def poleFit (ht : t ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Icc (-1) 1)
    (s : IIDSample P (gapLaw t r)) (n : ℕ) (ω : Ω) : ℝ :=
  if hn : 0 < n then
    let R := Edge.scale 1 (1 / t) n
    let C := (n : ℝ) / R * (∫ x, x⁻¹ ∂(gapLaw t r))
    let hR := Edge.scale_pos (gap_edge ht hr) hn
    let hC : 0 < C := mul_pos (div_pos (Nat.cast_pos.mpr hn) hR) (gap_mean_pos ht hr)
    (finite_root hn (fun i ↦ R * s.obs i ω) C hC).choose
  else 0

theorem poleFit_tail (ht : t ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Icc (-1) 1)
    (s : IIDSample P (gapLaw t r)) {n : ℕ} (hn : 0 < n) (u : ℝ) :
    poleFit ht hr s n ⁻¹' Ioi u = crossing 1 (1 / t) s u 0 n := by
  ext ω
  let R := Edge.scale 1 (1 / t) n
  let C := (n : ℝ) / R * (∫ x, x⁻¹ ∂(gapLaw t r))
  have hR := Edge.scale_pos (gap_edge ht hr) hn
  have hC : 0 < C := mul_pos (div_pos (Nat.cast_pos.mpr hn) hR) (gap_mean_pos ht hr)
  let z := fun i ↦ R * s.obs i ω
  have H := (finite_root hn z C hC).choose_spec
  simp only [mem_preimage, mem_Ioi, poleFit, dite_eq_left hn]
  rw [H.2.2 u]
  have hpos := sub_pos.mpr ((one_lt_div ht.1).mpr ht.2)
  apply or_congr Iff.rfl
  unfold Edge.score
  rw [sub_pos, mul_div_assoc, mul_assoc, mul_lt_mul_iff_right₀ hpos]

theorem measurable_poleFit (ht : t ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Icc (-1) 1)
    (s : IIDSample P (gapLaw t r)) (hm : ∀ i, Measurable (s.obs i)) (n : ℕ) :
    Measurable (poleFit ht hr s n) := by
  rcases n.eq_zero_or_pos with rfl | hn
  · unfold poleFit
    simp only [dite_eq_right (lt_irrefl (0 : ℕ))]
    exact measurable_const
  apply measurable_of_Ioi
  intro u
  rw [poleFit_tail ht hr s hn]
  simp only [crossing, Edge.feasible, Edge.score, ofPred_or]
  apply MeasurableSet.union
  · rw [show ∀ p : Ω → Prop, {a | ¬ p a} = {a | p a}ᶜ from fun _ ↦ rfl, ofPred_forall]
    apply MeasurableSet.compl
    simp only [ofPred_forall]
    exact MeasurableSet.iInter fun i ↦ MeasurableSet.iInter fun _ ↦
      measurableSet_lt measurable_const (by fun_prop)
  · exact measurableSet_lt measurable_const (by fun_prop)

/-- Oracle pole-score roots from one quantile sample converge to independent
Poisson roots at the two respective powers. Their compensation uses the true
inverse-gap expectations. -/
theorem poleFit_pair [IsProbabilityMeasure P] (s : IIDSample P unitLaw)
    (hm : ∀ i, Measurable (s.obs i))
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    let ht' : t ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [ht.1], ht.2⟩
    let hr' : r ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [hr.1], hr.2⟩
    let ht'' : t ∈ Icc (-1 : ℝ) 1 := ⟨by linarith [ht.1], ht.2.le⟩
    let hr'' : r ∈ Icc (-1 : ℝ) 1 := ⟨by linarith [hr.1], hr.2.le⟩
    let := poissonLaw_probability (1 / t)
    let := poissonLaw_probability (1 / r)
    let := (Measure.isProbabilityMeasure_map_iff
      (measurable_poissonRoot (1 / t)).aemeasurable).mpr
        (inferInstance : IsProbabilityMeasure (poissonLaw (1 / t)))
    let := (Measure.isProbabilityMeasure_map_iff
      (measurable_poissonRoot (1 / r)).aemeasurable).mpr
        (inferInstance : IsProbabilityMeasure (poissonLaw (1 / r)))
    TendstoInDistribution (fun n ω ↦
      (poleFit ht' hr'' (leftGaps s t r) n ω, poleFit hr' ht'' (rightGaps s t r) n ω))
      atTop id (fun _ ↦ P)
      (((poissonLaw (1 / t)).map (poissonRoot (1 / t))).prod
        ((poissonLaw (1 / r)).map (poissonRoot (1 / r)))) := by
  intro ht' hr' ht'' hr'' hQ hR hL hK
  apply joint_root_law s ht hr
  · intro n
    exact ((measurable_poleFit ht' hr'' (leftGaps s t r)
      (fun i ↦ (measurable_gap t r).comp (measurable_inside.comp (hm i))) n).prodMk
      (measurable_poleFit hr' ht'' (rightGaps s t r)
        (fun i ↦ (measurable_gap r t).comp (measurable_const.sub
          (measurable_inside.comp (hm i)))) n)).aemeasurable
  · intro u v
    filter_upwards [eventually_gt_atTop 0] with n hn
    rw [← poleFit_tail ht' hr'' _ hn, ← poleFit_tail hr' ht'' _ hn]
    filter_upwards with ω
    exact Iff.rfl

end Asymptotics.FKMLFractional
