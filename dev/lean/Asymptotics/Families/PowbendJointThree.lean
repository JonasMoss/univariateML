module

public import Asymptotics.Families.PowbendJointThreeScore
import Asymptotics.Face.Halfspace
import Mathlib.Probability.Independence.Basic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint power-bend fit at the critical exponent

The free exponent has the usual square-root sample-size rate. At
exponent three the fitted cutoff has an extra square root of the log
sample size. Their limiting law is a product of a normal law and the
positive part of an independent normal law.

## Deviations

This sharpens the two marginal results of PowbendThreeLaws. The
signed proxy also retains the exact event of contact with zero, which
cannot be recovered from weak convergence to a law with an atom alone.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Three

noncomputable section

open Boundary Heavy

def jointProxy (x : Param) : Param := (-x.1 / Singular.I 3, positive x.2)

/-- The two coordinates are independent under the joint limit. -/
theorem joint_independent :
    IndepFun (fun x ↦ (jointProxy x).1) (fun x ↦ (jointProxy x).2) jointLaw := by
  have ha : Measurable (fun x ↦ -x / Singular.I 3) := by fun_prop
  have hb : Measurable positive := by unfold positive; fun_prop
  exact indepFun_prod ha hb

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P μ) (m : EstimatorSequence Ω Param)

def mixedError (n : ℕ) (ω : Ω) : Param :=
  (sqrt (n:ℝ) * ((m.estimate n ω).1 - 3), criticalScale n * (m.estimate n ω).2)

private theorem transfer (hm : MaximizesInProbability sample logMass domain m)
    {g : ℝ → ℝ} (hg : Continuous g) {W : ℕ → Ω → ℝ}
    (hW : ∀ n, AEMeasurable (W n) P)
    (he : TendstoInMeasure P (fun n ω ↦ W n ω - g (score sample n ω))
      atTop (fun _ ↦ 0)) :
    TendstoInDistribution (fun n ω ↦ ((mixedError m n ω).1, W n ω))
      atTop (fun x ↦ (-x.1 / Singular.I 3, g x.2)) (fun _ ↦ P) jointLaw := by
  let f (z : WithLp 2 (ℝ × ℝ)) := (-z.ofLp.1 / Singular.I 3, g z.ofLp.2)
  have hc : Continuous f := by
    have h := WithLp.prod_continuous_ofLp 2 ℝ ℝ
    exact (h.fst.neg.div_const _).prodMk (hg.comp h.snd)
  apply limit_of_sub_tendstoInMeasure ((joint_clt sample).continuous_comp hc)
  · intro n
    have ht : AEMeasurable (fun ω ↦ (mixedError m n ω).1) P :=
      (((m.measurable_estimate n).fst.sub measurable_const).const_mul _).aemeasurable
    exact ht.prodMk (hW n)
  obtain ⟨c⟩ := Singular.has_control (by norm_num : (1:ℝ) < 3) le_rfl
  have ha := Singular.approximation sample m c hm
  rw [tendstoInMeasure_iff_norm] at ha he ⊢
  intro ε hε
  have hu := (ha ε hε).add (he ε hε)
  rw [add_zero] at hu
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hu
    (.of_forall fun _ ↦ bot_le)
  refine .of_forall fun n ↦ (measure_mono ?_).trans (measure_union_le _ _)
  intro ω h
  simp only [mem_ofPred_eq, mem_union, sub_zero, Prod.norm_def, le_max_iff] at h ⊢
  rcases h with hx | hy
  · exact Or.inl (Or.inl hx)
  · exact Or.inr hy

/-- Joint weak limit for every measurable sequence maximizing with
probability tending to one. The independent coordinates have respective
laws given by a scaled Gaussian and a scaled, clipped Gaussian. -/
theorem joint_mixed_limit (hm : MaximizesInProbability sample logMass domain m) :
    TendstoInDistribution (mixedError m) atTop jointProxy (fun _ ↦ P) jointLaw := by
  have h := joint_fit sample m hm
  have hc : Continuous positive := by unfold positive; fun_prop
  refine transfer sample m hm hc (W := fun n ω ↦ criticalScale n * (m.estimate n ω).2)
    (fun n ↦ (h.measurable n).const_mul _) ?_
  refine h.approx _ (fun n R ↦ rem n R / J) (fun R ↦ by
    simpa only [zero_div] using (remainder_limit R).div_const J) ?_
  intro n hn R ω hs ht hmax h₀ hw
  exact (inversion _ hn hs ht hmax h₀ hw).1

/-- A signed Gaussian proxy jointly with the fitted exponent. Its
nonnegative event is exactly the fitted cutoff being zero by
`flag_nonneg`. -/
theorem joint_flag_limit (hm : MaximizesInProbability sample logMass domain m) :
    TendstoInDistribution
      (fun n ω ↦ ((mixedError m n ω).1, flag n (score sample n ω) (m.estimate n ω).2))
      atTop (fun x ↦ (-x.1 / Singular.I 3, x.2)) (fun _ ↦ P) jointLaw := by
  have h := joint_fit sample m hm
  have hf (n : ℕ) : Measurable (fun u : ℝ × ℝ ↦ flag n u.1 u.2) := by
    unfold flag
    apply Measurable.ite (measurableSet_eq_fun measurable_snd measurable_const) <;> fun_prop
  refine transfer sample m hm continuous_id
    (W := fun n ω ↦ flag n (score sample n ω) (m.estimate n ω).2)
    (fun n ↦ (hf n).comp_aemeasurable
      (((score_clt sample).forall_aemeasurable n).prodMk (h.measurable n))) ?_
  have ht : Tendsto (fun n ↦ (rank n)⁻¹) atTop (𝓝 0) :=
    (tendsto_atTop_mono (show (fun n : ℕ ↦ (n : ℝ)) ≤ rank from fun n ↦ by
      change (n : ℝ) ≤ rank n
      rw [rank, Nat.cast_add, Nat.cast_one]
      linarith) tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  refine h.approx _ (fun n R ↦ rem n R + (rank n)⁻¹)
    (fun R ↦ by simpa only [add_zero] using (remainder_limit R).add ht) ?_
  intro n hn R ω hs ht' hmax h₀ hw
  exact (inversion _ hn hs ht' hmax h₀ hw).2

/-- The limiting law of the scaled fitted exponent. -/
abbrev exponentLaw : Measure ℝ :=
  (gaussianReal 0 (Singular.I 3).toNNReal).map (fun x ↦ -x / Singular.I 3)

/-- On every continuity set for the exponent, half the limiting mass
is on samples where the fitted cutoff is exactly zero. -/
theorem joint_exponent_contact (hm : MaximizesInProbability sample logMass domain m)
    {A : Set ℝ} (hA : MeasurableSet A) (hnull : exponentLaw (frontier A) = 0) :
    Tendsto (fun n ↦ P {ω | (mixedError m n ω).1 ∈ A ∧ (m.estimate n ω).2 = 0})
      atTop (𝓝 (exponentLaw A * (1/2 : ℝ≥0∞))) := by
  let Q := gaussianReal 0 J.toNNReal
  let Y (x : Param) := (-x.1 / Singular.I 3, x.2)
  let X n ω := ((mixedError m n ω).1, flag n (score sample n ω) (m.estimate n ω).2)
  have hv := (Real.toNNReal_pos.mpr J_pos).ne'
  let _ := nullSingletonClass_gaussianReal (μ := 0) hv
  have hh : Q (Ici 0) = 1/2 := by
    unfold Q
    rw [show Ici (0:ℝ) = (fun x : ℝ ↦ -x) ⁻¹' Iic 0 by ext; simp,
      ← Measure.map_apply (by fun_prop) measurableSet_Iic, gaussianReal_map_neg,
      neg_zero, Face.gaussian_half_nonpositive _ hv]
  have hmap : jointLaw.map Y = exponentLaw.prod Q := by
    have he := Measure.map_prod_map (gaussianReal 0 (Singular.I 3).toNNReal) Q
      (show Measurable (fun x ↦ -x / Singular.I 3) by fun_prop) measurable_id
    rw [Measure.map_id] at he
    exact he.symm
  have hz : jointLaw.map Y (frontier (A ×ˢ Ici (0:ℝ))) = 0 := by
    rw [hmap, frontier_prod_eq, frontier_Ici]
    exact measure_union_null (by rw [Measure.prod_prod, measure_singleton, mul_zero])
      (by rw [Measure.prod_prod, hnull, zero_mul])
  have hl : TendstoInDistribution X atTop Y (fun _ ↦ P) jointLaw := joint_flag_limit sample m hm
  have ht := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' hl.tendsto hz
  change Tendsto (fun n ↦ (P.map (X n)) (A ×ˢ Ici (0:ℝ))) atTop
    (𝓝 (jointLaw.map Y (A ×ˢ Ici (0:ℝ)))) at ht
  rw [hmap, Measure.prod_prod, hh] at ht
  refine ht.congr fun n ↦ ?_
  rw [Measure.map_apply_of_aemeasurable (hl.forall_aemeasurable n) (hA.prod measurableSet_Ici)]
  exact congrArg P (Set.ext fun ω ↦ and_congr_right fun _ ↦ flag_nonneg n _ _)

theorem exists_mixed :
    ∃ b : EstimatorSequence Ω Param, MaximizesInProbability sample logMass domain b ∧
      Consistent P b.estimate (3, 0) ∧
      TendstoInDistribution (mixedError b) atTop jointProxy (fun _ ↦ P) jointLaw ∧
      Tendsto (fun n ↦ P {ω | (b.estimate n ω).2 = 0}) atTop (𝓝 (1 / 2 : ℝ≥0∞)) := by
  obtain ⟨b, hm, hc, _⟩ := Singular.exists_joint sample (by norm_num : (1:ℝ) < 3) le_rfl
  exact ⟨b, hm, hc, joint_mixed_limit sample b hm, joint_zero_probability sample b hm⟩

end
end Asymptotics.Powbend.Three
end
