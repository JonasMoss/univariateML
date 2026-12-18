module

public import Asymptotics.Families.ParetoThresholdTransfer

set_option linter.style.header false

/-!
# Joint limits from local Pareto fits with one free nuisance coefficient

The local criterion uses the outward threshold shift and one positive
nuisance coordinate. A chart supplies the corresponding GB2 parameter;
`Free` names the two charts used, physical scale and upper shape.
Global optimality forces strict feasibility once a feasible local fit is
available. Consistency and local curvature then identify both coordinates
on one event. A final reflection gives the physical threshold law.

## Deviations

The comparison takes global consistency and local agreement as inputs.
The limit transfer requires exact global optimality with probability tending
to one. The two normalizations may diverge at different rates.
-/

public section
open Set Filter Topology MeasureTheory Real

namespace Asymptotics.ParetoJointTransfer

open ParetoClanMoving
open ParetoThresholdGlobal (excesses)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

/-- The free nuisance coordinate: physical scale (GB2 index 3) or upper shape (index 2). -/
inductive Free where
  | scale
  | shape

@[expose] def Free.pick {α : Type*} (j : Free) (a b : α) :=
  match j with
  | .scale => a
  | .shape => b

@[expose] def Free.index (j : Free) : Fin 4 := j.pick 3 2

/-- Replace the free coordinate of `p` by `b`. -/
@[expose] noncomputable def Free.params (j : Free) (p : GB2.Parameter) (b : ℝ) : GB2.Parameter :=
  !₂[p 0, p 1, j.pick (p 2) b, j.pick b (p 3)]

theorem Free.params_truth (j : Free) (p : GB2.Parameter) : j.params p (p j.index) = p := by
  cases j <;> ext i <;> fin_cases i <;> rfl

theorem Free.params_index (j : Free) (p : GB2.Parameter) (b : ℝ) : j.params p b j.index = b := by
  cases j <;> rfl

theorem Free.index_pos (j : Free) {p : GB2.Parameter} (hp : p ∈ GB2.domain) : 0 < p j.index := by
  cases j
  exacts [hp.2.2.2, hp.2.2.1]

theorem Free.params_mem (j : Free) {p : GB2.Parameter} (hp : p ∈ GB2.domain) {b : ℝ} (hb : 0 < b) :
    j.params p b ∈ GB2.domain := by
  cases j
  exacts [⟨hp.1, hp.2.1, hp.2.2.1, hb⟩, ⟨hp.1, hp.2.1, hb, hp.2.2.2⟩]

theorem Free.params_continuous (j : Free) (p : GB2.Parameter) : Continuous (j.params p) := by
  apply (PiLp.continuous_toLp 2 _).comp
  apply continuous_pi
  intro i
  cases j <;> fin_cases i <;> first | exact continuous_const | exact continuous_id

variable (params : GB2.Parameter → ℝ → GB2.Parameter)

@[expose] def region : Set (ℝ × ℝ) := {z | 0 < z.2}

@[expose] noncomputable def criterion (p : GB2.Parameter) (x : ℝ) (z : ℝ × ℝ) : EReal :=
  ParetoThresholdGlobal.criterion (params p z.2) x z.1

@[expose] noncomputable def outward {n : ℕ} (p : GB2.Parameter) (d : Fin n → ℝ) (z : ℝ × ℝ) :=
  ParetoThresholdGlobal.outward (params p z.2) d z.1

/-- Comparison on the finite part of the joint likelihood. -/
theorem dominates (p : GB2.Parameter) (t : ℝ) {n : ℕ} (d : Fin n → ℝ)
    {x m : ℝ × ℝ} (hx : 0 < x.2) (hf : ∀ i, 0 < d i + x.1)
    (hm : IsMaxOn (fun q ↦ ∑ i, criterion params p (t + d i) q) region m) :
    (∀ i, 0 < d i + (t - m.1)) ∧ outward params p d x ≤ outward params p d (t - m.1, m.2) := by
  have h : (∑ i, ParetoThresholdGlobal.criterion (params p x.2) (t + d i) (t - x.1)) ≤
      ∑ i, ParetoThresholdGlobal.criterion (params p m.2) (t + d i) (t - (t - m.1)) := by
    rw [sub_sub_cancel]
    exact hm (show (t - x.1, x.2) ∈ region by exact hx)
  rw [ParetoThresholdGlobal.sum_shift, ParetoThresholdGlobal.sum_shift, ite_eq_left hf] at h
  split at h
  · exact ⟨by assumption, EReal.coe_le_coe_iff.mp h⟩
  · exact False.elim ((EReal.bot_lt_coe _).not_ge h)

variable (b : ℝ)

/-- Consequence of strict concavity on a neighborhood of truth intersected
with the feasible region, in the coordinates used by the local fits. -/
@[expose] def OutwardAgreement (p : GB2.Parameter)
    (sample : IIDSample P (law 0 (p 3) (p 0) (p 1) (p 2))) : Prop :=
  ∀ {x y : ℕ → Ω → ℝ × ℝ}, Consistent P x (0, b) → Consistent P y (0, b) →
    Tendsto (fun n ↦ P {ω | ¬ ((∀ i : Fin n, 0 < sample.obs i ω + (x n ω).1) ∧
      IsLocalMax (outward params p (fun i : Fin n ↦ sample.obs i ω)) (x n ω))}) atTop (𝓝 0) →
    Tendsto (fun n ↦ P {ω | ¬ ((∀ i : Fin n, 0 < sample.obs i ω + (y n ω).1) ∧
      outward params p (fun i : Fin n ↦ sample.obs i ω) (x n ω) ≤
      outward params p (fun i : Fin n ↦ sample.obs i ω) (y n ω))}) atTop (𝓝 0) →
    Tendsto (fun n ↦ P {ω | x n ω ≠ y n ω}) atTop (𝓝 0)

/-- Compare in the outward chart before applying either normalization. -/
theorem physical_agreement (p : GB2.Parameter) (t : ℝ)
    (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ExactMaximum P (extendedTotal s (criterion params p)) region m)
    (hc : Consistent P m.estimate (t, b)) (hag : OutwardAgreement params b p (excesses t p s))
    {x : ℕ → Ω → ℝ × ℝ} (hx : Consistent P x (0, b))
    (hl : Tendsto (fun n ↦ P {ω | ¬ (0 < (x n ω).2 ∧
      (∀ i : Fin n, 0 < (excesses t p s).obs i ω + (x n ω).1) ∧
      IsLocalMax (outward params p (fun i : Fin n ↦ (excesses t p s).obs i ω)) (x n ω))})
      atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | x n ω ≠ (t - (m.estimate n ω).1, (m.estimate n ω).2)})
      atTop (𝓝 0) := by
  have hy : Consistent P (fun n ω ↦ (t - (m.estimate n ω).1, (m.estimate n ω).2)) (0, b) := by
    rw [Consistent, tendstoInMeasure_iff_dist] at hc ⊢
    intro ε hε
    simpa only [Prod.dist_eq, Real.dist_eq, sub_zero, abs_sub_comm t] using hc ε hε
  apply hag hx hy
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hl (fun _ ↦ bot_le)
    exact fun n ↦ measure_mono (fun _ h hw ↦ h hw.2)
  have hb := hl.add (show Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ region ∧
    IsMaxOn (extendedTotal s (criterion params p) n ω) region (m.estimate n ω))}) atTop (𝓝 0)
    from hm)
  rw [zero_add] at hb
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hb (fun _ ↦ bot_le)
  intro n
  refine le_trans (measure_mono ?_) (measure_union_le _ _)
  intro ω hw
  by_contra h
  simp only [mem_union, mem_ofPred_eq, not_or, not_not] at h
  let d (i : Fin n) := (excesses t p s).obs i ω
  have he (i : Fin n) : t + d i = s.obs i ω := by
    change t + (s.obs i ω - t) = _
    ring
  have heq : (fun q ↦ ∑ i, criterion params p (t + d i) q) =
      extendedTotal s (criterion params p) n ω := by
    funext q
    simp only [he, extendedTotal]
    exact Fin.sum_univ_eq_sum_range (fun j ↦ criterion params p (s.obs j ω) q) n
  exact hw (dominates params p t d (x := x n ω) (m := m.estimate n ω)
    h.1.1 h.1.2.1 (heq.symm ▸ h.2.2))

variable [IsProbabilityMeasure P]

/-- Joint weak convergence at two diverging rates gives consistency
in the unscaled product space. -/
private theorem consistent_of_joint_limit {b : ℝ} {x : ℕ → Ω → ℝ × ℝ}
    {r : ℕ → ℝ} (hr : Tendsto r atTop atTop)
    {Ω' : Type*} [MeasurableSpace Ω'] {Q : Measure Ω'} [IsProbabilityMeasure Q]
    {Z : Ω' → ℝ × ℝ}
    (hx : TendstoInDistribution (fun n ω ↦
      (r n * (x n ω).1, sqrt (n : ℝ) * ((x n ω).2 - b))) atTop Z (fun _ ↦ P) Q) :
    Consistent P x (0, b) := by
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n : ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have h₁ := ParetoThresholdGlobal.consistent_of_rescaled (X := fun n ω ↦ (x n ω).1)
    hr (hx.continuous_comp continuous_fst)
  have h₂ := ParetoThresholdGlobal.consistent_of_rescaled (X := fun n ω ↦ (x n ω).2 - b)
    hs (hx.continuous_comp continuous_snd)
  rw [Consistent, tendstoInMeasure_iff_dist] at h₁ h₂ ⊢
  intro ε hε
  have h := (h₁ ε hε).add (h₂ ε hε)
  rw [zero_add] at h
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h (fun _ ↦ bot_le)
  intro n
  refine le_trans (measure_mono ?_) (measure_union_le _ _)
  intro ω hw
  simpa only [mem_union, mem_ofPred_eq, Prod.dist_eq, Real.dist_eq, sub_zero, le_max_iff] using hw

/-- Joint global law for both physical coordinates. Only the first
component of the outward limit changes sign. -/
theorem reflected_limit (p : GB2.Parameter) (t : ℝ)
    (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ExactMaximum P (extendedTotal s (criterion params p)) region m)
    (hc : Consistent P m.estimate (t, b)) (hag : OutwardAgreement params b p (excesses t p s))
    {x : ℕ → Ω → ℝ × ℝ} {r : ℕ → ℝ} (hr : Tendsto r atTop atTop)
    (hl : Tendsto (fun n ↦ P {ω | ¬ (0 < (x n ω).2 ∧
      (∀ i : Fin n, 0 < (excesses t p s).obs i ω + (x n ω).1) ∧
      IsLocalMax (outward params p (fun i : Fin n ↦ (excesses t p s).obs i ω)) (x n ω))})
      atTop (𝓝 0))
    {Ω' : Type*} [MeasurableSpace Ω'] {Q : Measure Ω'} [IsProbabilityMeasure Q]
    {Z : Ω' → ℝ × ℝ}
    (hx : TendstoInDistribution (fun n ω ↦
      (r n * (x n ω).1, sqrt (n : ℝ) * ((x n ω).2 - b))) atTop Z (fun _ ↦ P) Q) :
    TendstoInDistribution (fun n ω ↦
      (r n * ((m.estimate n ω).1 - t), sqrt (n : ℝ) * ((m.estimate n ω).2 - b)))
      atTop (fun z ↦ (-(Z z).1, (Z z).2)) (fun _ ↦ P) Q := by
  have he := physical_agreement params b p t s m hm hc hag (consistent_of_joint_limit hr hx) hl
  have ht := OneSidedCurvature.transfer he
    (fun n _ u ↦ (r n * u.1, sqrt (n : ℝ) * (u.2 - b))) hx
    (fun n ↦ ((measurable_const.mul (measurable_const.sub (m.measurable_estimate n).fst)).prodMk
      (measurable_const.mul ((m.measurable_estimate n).snd.sub measurable_const))).aemeasurable)
  simpa only [Function.comp_def, ← mul_neg, neg_sub] using
    ht.continuous_comp (g := fun z : ℝ × ℝ ↦ (-z.1, z.2))
      (continuous_fst.neg.prodMk continuous_snd)

end ParetoJointTransfer

namespace ParetoScaleGlobal

/-- Threshold and physical scale, with all three shapes held. -/
noncomputable abbrev params : GB2.Parameter → ℝ → GB2.Parameter :=
  ParetoJointTransfer.Free.params .scale
noncomputable abbrev criterion := ParetoJointTransfer.criterion params
noncomputable abbrev outward {n : ℕ} (p : GB2.Parameter) (d : Fin n → ℝ) :=
  ParetoJointTransfer.outward params p d

end ParetoScaleGlobal

namespace ParetoShapeGlobal

/-- Threshold and upper shape, with power, lower shape and scale held. -/
noncomputable abbrev params : GB2.Parameter → ℝ → GB2.Parameter :=
  ParetoJointTransfer.Free.params .shape
noncomputable abbrev criterion := ParetoJointTransfer.criterion params
noncomputable abbrev outward {n : ℕ} (p : GB2.Parameter) (d : Fin n → ℝ) :=
  ParetoJointTransfer.outward params p d

end ParetoShapeGlobal
end Asymptotics
end
