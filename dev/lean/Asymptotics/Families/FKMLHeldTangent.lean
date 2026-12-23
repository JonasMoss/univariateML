module

public import Asymptotics.Families.FKMLHeldSelection
public import Asymptotics.Families.FKMLHeldDerivative
public import Asymptotics.Families.FKMLJointJacobian
import all Asymptotics.Families.FKMLJointDerivative
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Stationarity along the fitted FKML tangent

At fixed support, multiplying both shapes by a common factor preserves
location. Adding opposite increments to their reciprocals preserves scale.
Differentiation gives the two moving tangent directions.

## Deviations
These are high-probability equations at global restricted fits.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory Filter Topology RealInnerProductSpace Asymptotics.Face
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLJoint
namespace Asymptotics.FKMLHeld

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {Q : ℕ → Ω → Chart}

private theorem tangent_at (s : IIDSample P unitLaw) {n : ℕ} {w : Ω} {q : Chart}
    {S B : Set Chart} (hB : IsOpen B) (hq : q ∈ B) (hl : q ∈ localSet t r)
    (hm : IsMaxOn (likelihood s t r n w) (B ∩ (fromChart t r ⁻¹' S)) q)
    (hf : ∀ i < n, distance t r (s.obs i w) q ∈ Ioo 0 (spanUnits t r q))
    {a b : ℝ → ℝ} {v : Pair}
    (ha : HasDerivAt a v.1 0) (hb : HasDerivAt b v.2 0)
    (ha0 : a 0 = q.2.1) (hb0 : b 0 = q.2.2)
    (hc : ∀ᶠ x in 𝓝 0, fromChart t r (q.1, a x, b x) ∈ S) :
    ⟪vec (∑ j ∈ Finset.range n, fittedScore t r q (s.obs j w)),vec v⟫ = 0 := by
  let c := fun x : ℝ ↦ (q.1,a x,b x)
  have h0 : c 0 = q := by simp [c,ha0,hb0]
  have hcont : ContinuousAt c 0 := continuousAt_const.prodMk
    (ha.continuousAt.prodMk hb.continuousAt)
  have he := local_log s c hcont (n := n) (w := w) (t := t) (r := r) (by rwa [h0])
  have hloc : IsLocalMax (fun x : ℝ ↦ ∑ i ∈ Finset.range n,
      endpointLog (a x) (b x) (spanUnits t r q) (distance t r (s.obs i w) q) 0) 0 := by
    filter_upwards [he,hc,hcont.eventually (hB.eventually_mem (show c 0 ∈ B by rwa [h0]))]
      with x hx hcx hbx
    have h : likelihood s t r n w (c x) ≤ likelihood s t r n w (c 0) := by
      rw [h0]
      exact hm (show c x ∈ B ∩ (fromChart t r ⁻¹' S) from ⟨hbx,hcx⟩)
    rw [hx, he.self_of_nhds, EReal.coe_le_coe_iff] at h
    exact h
  have hsum : ∑ j ∈ Finset.range n, project v (fittedScore t r q (s.obs j w)) = 0 := by
    apply hloc.hasDerivAt_eq_zero
    apply HasDerivAt.fun_sum
    intro i hi
    have hd := hf i (Finset.mem_range.mp hi)
    obtain ⟨hp,hp'⟩ := trial_eq hl.1.1 hl.2.1.1 hl.2.2 hd
    have hh := curve_deriv hl.1.1 hl.2.1.1 hl.2.2 hd hp hp' ha hb
      (hasDerivAt_const (0:ℝ) (0:ℝ)) ha0 hb0 rfl
    rw [zero_mul,zero_div,add_zero] at hh
    exact hh
  simpa [project,vec,PiLp.inner_apply,Fin.sum_univ_two,RCLike.inner_apply,Prod.fst_sum,
    Prod.snd_sum,Finset.sum_add_distrib,← Finset.mul_sum] using hsum

private theorem location_curve (q : Chart) (ha : 0 < q.2.1) (hb : 0 < q.2.2)
    (hq : fromChart t r q ∈ location) :
    ∀ᶠ x in 𝓝 (0:ℝ),
      fromChart t r (q.1,(1+x)*q.2.1,(1+x)*q.2.2) ∈ location := by
  have h : ContinuousAt (fun x : ℝ ↦ 1+x) 0 := by fun_prop
  filter_upwards [h.eventually (lt_mem_nhds (show (0:ℝ) < 1+0 by norm_num))] with x hx
  change 0 < 1+x at hx
  have he : 1/((1+x)*q.2.1) + 1/((1+x)*q.2.2) =
      (1/q.2.1 + 1/q.2.2)/(1+x) := by field_simp
  change spanUnits t r q / (1/((1+x)*q.2.1)+1/((1+x)*q.2.2)) / ((1+x)*q.2.1) - q.1.1 = 1
  rw [he,div_div_eq_mul_div,div_mul_eq_div_div, mul_div_right_comm,
    mul_div_cancel_right₀ _ hx.ne']
  exact hq

private theorem scale_curve (q : Chart)
    (hq : fromChart t r q ∈ scaleOnly t) :
    ∀ᶠ x in 𝓝 (0:ℝ),
      fromChart t r (q.1,(1/q.2.1-x)⁻¹,(1/q.2.2+x)⁻¹) ∈ scaleOnly t := by
  apply Eventually.of_forall
  intro x
  change spanUnits t r q / (1/(1/q.2.1-x)⁻¹+1/(1/q.2.2+x)⁻¹) = t
  have he : 1/(1/q.2.1-x)⁻¹+1/(1/q.2.2+x)⁻¹ = 1/q.2.1 + 1/q.2.2 := by
    simp only [div_inv_eq_mul,one_mul]
    ring
  rw [he]
  exact hq

variable [IsProbabilityMeasure P]

theorem location_tangent (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (h : Held s t r location Q) :
    ∀ᶠ i in highProbability P, ⟪vec (∑ j ∈ Finset.range i.1,
      fittedScore t r (toChart t r (Q i.1 i.2)) (s.obs j i.2)),vec (Q i.1 i.2).2⟫ = 0 := by
  obtain ⟨B,hB,hsub,hm⟩ := local_max s ht hr (location_mem t r) h
  filter_upwards [hm,competitive s ht hr (location_mem t r) h] with i hi hc
  have hf := supported (by linarith [ht.1]) (by linarith [hr.1]) s hc
  have hl := hsub hi.1.1
  have hd (a : ℝ) : HasDerivAt (fun x ↦ (1+x)*a) a (0:ℝ) := by
    simpa using ((hasDerivAt_id' (0:ℝ)).const_add 1).mul_const a
  exact tangent_at s hB.opened hi.1.1 hl hi.2 hf (hd _) (hd _)
    (by simp [toChart]) (by simp [toChart]) (location_curve _ hl.1.1 hl.2.1.1 hi.1.2)

theorem scale_tangent (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (h : Held s t r (scaleOnly t) Q) :
    ∀ᶠ i in highProbability P, ⟪vec (∑ j ∈ Finset.range i.1,
      fittedScore t r (toChart t r (Q i.1 i.2)) (s.obs j i.2)),
        vec ((Q i.1 i.2).2.1^2,-(Q i.1 i.2).2.2^2)⟫ = 0 := by
  obtain ⟨B,hB,hsub,hm⟩ := local_max s ht hr (scaleOnly_mem t r) h
  filter_upwards [hm,competitive s ht hr (scaleOnly_mem t r) h] with i hi hc
  have hf := supported (by linarith [ht.1]) (by linarith [hr.1]) s hc
  have hl := hsub hi.1.1
  have ha (a : ℝ) (h : 0 < a) : HasDerivAt (fun x ↦ (1/a-x)⁻¹) (a^2) (0:ℝ) := by
    simpa [one_div] using! ((hasDerivAt_id' (0:ℝ)).const_sub (1/a)).inv (by simp [h.ne'])
  have hb (a : ℝ) (h : 0 < a) : HasDerivAt (fun x ↦ (1/a+x)⁻¹) (-a^2) (0:ℝ) := by
    simpa [one_div] using! ((hasDerivAt_id' (0:ℝ)).const_add (1/a)).inv (by simp [h.ne'])
  exact tangent_at s hB.opened hi.1.1 hl hi.2 hf (ha _ hl.1.1) (hb _ hl.2.1.1)
    (by simp [toChart]) (by simp [toChart]) (scale_curve _ hi.1.2)

end Asymptotics.FKMLHeld
