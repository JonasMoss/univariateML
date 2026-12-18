module

public import Asymptotics.Families.TukeyContactSplit
import all Asymptotics.Families.TukeyHeldScaleScore
import all Asymptotics.Families.TukeyHeldJumpConfinement
import all UnivariateML.Family.LocScaleTukeyLambda
import all UnivariateML.Family.Endpoint

set_option linter.style.header false

/-!
# Measurable global location fit and contact decision

## Deviations

The rule chooses the lower contact on exact ties, which can occur
with probability one for sample sizes one and two.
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

def rule (hn : 0 < n) (h : 0 < l) (x : Fin n → ℝ) :=
  if 0 < gain hn h x then upper hn l x else lower hn l x

theorem rule_meas (hn : 0 < n) (h : 0 < l) : Measurable (rule hn h) :=
  Measurable.ite (measurableSet_lt measurable_const (gain_meas hn h))
    ((lo_meas hn).add_const _) ((hi_meas hn).sub_const _)

def value (h : 0 < l) (x : Fin n → ℝ) (v : ℝ) := ∑ i, ell h (x i - v)

theorem value_graph (hl : 1 < l) {x : Fin n → ℝ} {v : ℝ} {p : Fin n → ℝ}
    (hp : (v, p) ∈ heldScaleGraph x l 1) :
    graphLikelihood l 1 (v, p) = exp (value (zero_lt_one.trans hl) x v) := by
  have hpos : 0 < graphLikelihood l 1 (v, p) :=
    Finset.prod_pos fun i _ ↦ div_pos ((weight_pos (hp i).1).mpr
      (Or.inl (not_lt.mpr hl.le))) one_pos
  refine (exp_log hpos).symm.trans ?_
  rw [clampLog_graph hl x one_pos p hp]
  simp [value, ell, clampLog, clampedDensity]

def Best (l : ℝ) (x : Fin n → ℝ) (v : ℝ) :=
  ∃ p, (v, p) ∈ heldScaleGraph x l 1 ∧
    ∀ (u : ℝ) (q : Fin n → ℝ), (u,q) ∈ heldScaleGraph x l 1 →
      graphLikelihood l 1 (u,q) ≤ graphLikelihood l 1 (v, p)

/-- Every optimizer agrees with the comparison except possibly on a tie.
The comparison itself always gives an optimizer. -/
theorem best_rule (hn : 0 < n) (hl : 1 < l) (h2 : l < 2)
    (s : IIDSample P (boundedQuantileLaw 0 1 l)) (ω : Ω) (hx : inside l (data s n ω)) :
    let x := data s n ω
    let h := zero_lt_one.trans hl
    Best l x (rule hn h x) ∧ (∀ v, Best l x v → gain hn h x ≠ 0 → v = rule hn h x) := by
  intro x h
  let a := lower hn l x
  let b := upper hn l x
  let r := rule hn h x
  have he : gain hn h x = value h x b - value h x a := by
    unfold gain
    rw [Finset.sum_sub_distrib]
    rfl
  have hr : r = if 0 < gain hn h x then b else a := rfl
  have hab := (signs hn hx).1.trans (signs hn hx).2
  have hfeas : ∃ p, (r,p) ∈ heldScaleGraph x l 1 := by
    apply (held_scale_location_feasible_iff one_pos h s hn ω r).mpr
    rw [Threshold.sampleMin_eq_fin s hn, Threshold.sampleMax_eq_fin s hn]
    change r ∈ Icc a b
    rw [hr]
    split
    · exact ⟨hab.le, le_rfl⟩
    · exact ⟨le_rfl, hab.le⟩
  obtain ⟨p, hp⟩ := hfeas
  have aux (v : ℝ) (hv : Best l x v) :
      value h x v ≤ value h x r ∧ (gain hn h x ≠ 0 → v = r) := by
    obtain ⟨q, hq, hm⟩ := hv
    have hmax := hm r p hp
    rw [value_graph hl hp, value_graph hl hq, exp_le_exp] at hmax
    have hs := heldScale_ushaped_endpoint_selection one_pos hl h2 s hn ω v q hq hm
    rw [Threshold.sampleMin_eq_fin s hn, Threshold.sampleMax_eq_fin s hn] at hs
    change v = a ∨ v = b at hs
    rw [hr] at hmax ⊢
    rcases hs with rfl | rfl <;> split_ifs at hmax ⊢ <;>
      exact ⟨by linarith, fun hg ↦ by first | rfl | exfalso; apply hg; linarith⟩
  refine ⟨?_, fun v hv ↦ (aux v hv).2⟩
  obtain ⟨i, hi⟩ := (min_spec hn x).2
  obtain ⟨j, hj⟩ := (max_spec hn x).2
  have hm := held_positive_shape_scale_criterion x h one_pos i j
    (fun k ↦ hi.le.trans ((min_spec hn x).1 k)) (fun k ↦ ((max_spec hn x).1 k).trans hj.ge)
  rw [ite_eq_right (not_lt.mpr hl.le)] at hm
  obtain ⟨⟨v,q⟩, hq, _, hbest⟩ := hm.mpr
    (by linarith [(hx i).1, (hx j).2, show -1/l = -(1/l) by ring])
  refine ⟨p, hp, fun u t ht ↦ (hbest ht).trans ?_⟩
  rw [value_graph hl hq, value_graph hl hp, exp_le_exp]
  exact (aux v ⟨q, hq, fun _ _ hu ↦ hbest hu⟩).1

theorem fits_exist (hl : 1 < l) (h2 : l < 2) (s : IIDSample P (boundedQuantileLaw 0 1 l)) :
    ∃ m, HeldScaleLocationFits s m := by
  let h := zero_lt_one.trans hl
  let f (n : ℕ) (x : Fin n → ℝ) := if hn : 0 < n then rule hn h x else 0
  have hf (n : ℕ) : Measurable (f n) := by
    by_cases hn : 0 < n
    · simpa only [f, dite_eq_left hn] using rule_meas hn h
    · simp only [f, dite_eq_right hn]
      exact measurable_const
  let obs (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  have hobs (i : ℕ) : Measurable (obs i) := (s.law i).aemeasurable.measurable_mk
  refine ⟨⟨fun n ω ↦ f n fun i ↦ obs i ω, fun n ↦
    (hf n).comp (Measurable.of_eval fun i : Fin n ↦ hobs i)⟩, ?_⟩
  intro n hn
  have he : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = obs i ω :=
    ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
  filter_upwards [he, supported h s n] with ω hω hx
  change Best l (data s n ω) (f n fun i ↦ obs i ω)
  rw [show (fun i : Fin n ↦ obs i ω) = data s n ω from funext fun i ↦ (hω i).symm,
    show f n (data s n ω) = rule hn h (data s n ω) by simp [f, hn]]
  exact (best_rule hn hl h2 s ω hx).1

end Asymptotics.TukeyLambdaRegular.Contact
end
end
