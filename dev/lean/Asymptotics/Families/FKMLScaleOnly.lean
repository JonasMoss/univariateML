module

import all Asymptotics.Edge.Poisson
public import Asymptotics.Families.FKMLMixedHeldPole
public import Asymptotics.Families.FKMLScaleUnboundedError
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global scale-only limit with an unbounded opposite tail

## Deviations
Issue #114. Both shapes and location are held at truth. The opposite
shape can be zero or negative, including the boundary at minus one.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
open Asymptotics.FKMLRegular Asymptotics.Endpoint
namespace Asymptotics.FKMLMixed

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {q : Chart} {Q : ℕ → Ω → Chart} [IsProbabilityMeasure P]

/-- Holding location identifies the endpoint shift with relative scale error.
The two absolute errors in the joint bound therefore add to twice the
absolute shift. Consistency suffices to enter the local window. -/
theorem unbounded_held_scale_residual (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Icc (-1 : ℝ) 0)
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : HeldFit s hq q.1.1 none (some q.2.1) (some q.2.2) Q) :
    Tendsto (fun i ↦ residualAt (gaps s d q) i.1 i.2 (scaledShift d q Q i.1 i.2))
      (highProbability P) (𝓝 0) := by
  let x := orient d q
  let a := fromSide s d
  have ht0 : 0 < x.2.1 := by unfold x; linarith [ht.1]
  have hr' : x.2.2 ∈ Ico (-1 : ℝ) (1 / 2) := ⟨hr.1, by linarith [hr.2]⟩
  have positive (v : ℝ) (hv : v ∈ Ioo (0 : ℝ) 1) : 0 < gap x.2.1 x.2.2 v :=
    (rpow_pos_of_pos hv.1 _).trans_le
      (power_le_gap ht0 (orient_domain d hq).2.2 ⟨hv.1.le,hv.2⟩)
  refine scalar_residual s d hq ht hr' hm
    (fun p ↦ remainder x.2.1 x.2.2 p + score x.2.1 x.2.2 p 0) ?_ ?_
  · simpa only [scaledSum, Finset.sum_add_distrib, add_div, zero_add] using
      (remainder_small ht hr' a).add (central_small a ht hr' 0)
  intro k hk
  obtain ⟨W,hWm,hWi,_,hW⟩ := unbounded_error ht hr hk.1 hk.2
  have hδ : 0 < k / 8 := div_pos hk.1 (by norm_num)
  refine ⟨fun p ↦ 2 * W p, by fun_prop, hWi.const_mul 2, 1, one_pos, ?_⟩
  intro b hb
  filter_upwards [held_scale_equation s d hq ht hr' hf, sample_interior a,
    Strong.held_mle hq (observed s hq), hf] with w he hp hc hf'
  have hq' := (hc (some q.1.1) none (some q.2.1) (some q.2.2)
    (by simp [holds, allowed])).2 (fun n ↦ Q n w) hf'
  have hs := ((hq'.fst_nhds.snd_nhds.div_const q.1.2).sub_const 1).abs
  rw [div_self hq.1.ne', sub_self, abs_zero] at hs
  filter_upwards [he, hs.eventually (ge_mem_nhds (lt_min hδ hb)), hf']
    with n hf₀ hsmall hn'
  let H := shift x (orient d (Q n w))
  let p := fun i ↦ a.obs i w
  have hρ : 0 < 1 + H := by rw [show 1 + H = _ from hf₀.2.1]; exact div_pos hn'.1.1.1 hq.1
  rw [← hf₀.2.1, add_sub_cancel_left] at hsmall
  have hint : Interior x.2.1 x.2.2 p n H := by
    intro i hil
    obtain ⟨hv,heq⟩ := hf₀.2.2 i hil
    refine ⟨positive _ (hp i), ?_⟩
    exact lt_of_lt_of_eq (mul_pos hρ (positive _ hv)) heq.symm
  refine ⟨(le_min_iff.mp hsmall).2, hint, _, hf₀.1, ?_⟩
  intro i hil _
  obtain ⟨hv,heq⟩ := hf₀.2.2 i hil
  have hsize : |H| + |1 + H - 1| ≤ k / 4 := by
    rw [add_sub_cancel_left]
    have hH : |H| ≤ k / 8 := (le_min_iff.mp hsmall).1
    linarith
  have h := hW _ (hp i) _ hv (1 + H) H hsize heq
  rw [← add_assoc, add_sub_add_comm]
  apply (abs_add_le _ _).trans
  apply h.trans
  rw [add_sub_cancel_left]
  exact le_of_eq (by ring)

attribute [local instance] poissonLaw_probability

/-- With location and both shapes held, relative scale itself has the
fractional endpoint rate. No residual or localization hypothesis. -/
theorem unbounded_held_scale_limit (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Icc (-1 : ℝ) 0)
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : HeldFit s hq q.1.1 none (some q.2.1) (some q.2.2) Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ (n : ℝ) ^ (orient d q).2.1 *
      ((Q n w).1.2 / q.1.2 - 1)) atTop
      (fun z : PoissonSpace × V ↦ poissonRoot (1 / (orient d q).2.1) z.1)
      (fun _ ↦ P) ((poissonLaw (1 / (orient d q).2.1)).prod
        (multivariateGaussian 0 (info (orient d q).2.1 (orient d q).2.2))) := by
  have hr' : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2) := ⟨hr.1, by linarith [hr.2]⟩
  have hj := held_joint s d hq ht hr' (by simp [holds, allowed]) hm hf
    (fun _ ↦ unbounded_held_scale_residual s d hq ht hr hm hf)
    (by cases d <;> simp [Free.tangent, fixed, free, side])
  have hl := hj.continuous_comp continuous_fst
  have ha (n : ℕ) : AEMeasurable (fun w ↦ (n : ℝ) ^ (orient d q).2.1 *
      ((Q n w).1.2 / q.1.2 - 1)) P := by fun_prop
  refine limit_of_sub_tendstoInMeasure hl ha ?_
  apply tendstoInMeasure_of_tendsto_ae
  · intro n
    exact ((ha n).sub (hl.forall_aemeasurable n)).aestronglyMeasurable
  filter_upwards [held_scale_equation s d hq ht hr' hf] with w hw
  apply tendsto_const_nhds.congr'
  filter_upwards [hw] with n hn
  change 0 = (n : ℝ) ^ (orient d q).2.1 * ((Q n w).1.2 / q.1.2 - 1) - scaledShift d q Q n w
  rw [← hn.2.1, add_sub_cancel_left, scaledShift, sub_self]

/-- The same scale-only law covers the whole mixed region in either
orientation, including the logarithmic tail and the slow shape boundary. -/
theorem mixed_held_scale_limit (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : HeldFit s hq q.1.1 none (some q.2.1) (some q.2.2) Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ (n : ℝ) ^ (orient d q).2.1 *
      ((Q n w).1.2 / q.1.2 - 1)) atTop
      (fun z : PoissonSpace × V ↦ poissonRoot (1 / (orient d q).2.1) z.1)
      (fun _ ↦ P) ((poissonLaw (1 / (orient d q).2.1)).prod
        (multivariateGaussian 0 (info (orient d q).2.1 (orient d q).2.2))) := by
  rcases le_or_gt (orient d q).2.2 0 with h | h
  · exact unbounded_held_scale_limit s d hq ht ⟨hr.1, h⟩ hm hf
  exact held_scale_limit s d hq ht ⟨h, hr.2⟩ hm hf

end Asymptotics.FKMLMixed
