module

public import Asymptotics.Families.FKMLHeldScores
import all Asymptotics.Families.FKMLJointDerivative
import Mathlib.Tactic

set_option linter.style.header false

/-! # Endpoint scores when a physical coordinate can vary

Both endpoint displacements contribute to the derivative in a physical
direction. Translation shifts them in opposite directions. Scale changes
them in proportion to the reciprocal shapes.

## Deviations
These are local equations at a competitive point in the positive shape chart.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLJoint
open Asymptotics.FKMLHeld
namespace Asymptotics.FKMLCross

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {t r p L d : ℝ} {S B : Set Chart} {n : ℕ} {w : Ω} {q : Chart}

private theorem both_deriv (ht : 0 < t) (hr : 0 < r) (hL : 0 < L)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hd : gap t r p = (1 + t / r) * d / L)
    (u v : ℝ) :
    HasDerivAt (fun x ↦ endpointLog t r (L + (u+v)*x) (d + u*x) 0)
      ((u * endpointScore t r p + v * endpointScore r t (1-p)) / L) 0 := by
  let D (a b : ℝ) :=
    (((1+t/r)*a - gap t r p * (a+b)) * FKMLFractionalDensity.score t r p - (a+b)) / L
  have h (a b : ℝ) :
      HasDerivAt (fun x ↦ endpointLog t r (L + (a+b)*x) (d + a*x) 0) (D a b) 0 := by
    let x := fun h : ℝ ↦ (1+t/r)*(d+a*h)/(L+(a+b)*h)
    have hx : x 0 = gap t r p := by simp [x, hd]
    have hi := hasDerivAt_id' (0 : ℝ)
    have hu := (hi.const_mul (a+b)).const_add L
    have hx' : HasDerivAt x (((1+t/r)*a - gap t r p * (a+b))/L) 0 := by
      convert ((((hi.const_mul a).const_add d).const_mul (1+t/r)).div hu
        (by simpa using hL.ne')) using 1
      rw [hd]
      simp only [mul_zero, mul_one, add_zero]
      field_simp
    have hc : HasDerivAt (cdfGap t r) (jac t r p)⁻¹ (x 0) := by
      rw [hx]
      exact cdfGap_deriv ht r hp
    have hd' : HasDerivAt (FKMLFractionalDensity.logDensity t r)
        (FKMLFractionalDensity.score t r p * jac t r p) (cdfGap t r (x 0)) := by
      rw [hx, show cdfGap t r (gap t r p) = p from gap_cdf_eq ht r hp]
      exact (FKMLFractionalDensity.score_derivative ht hp).2.2
    have hσ := (hu.div_const (1/t+1/r)).log (by simp only [mul_zero,add_zero]; positivity)
    have hj := jac_pos (r := r) ht hp
    simp only [endpointLog, add_zero]
    convert ((hd'.comp 0 (hc.comp 0 hx')).sub hσ) using 1
    · rfl
    simp only [mul_zero, mul_one, add_zero]
    unfold D
    field_simp
  have he : D 0 1 = endpointScore r t (1-p) / L := by
    have h' := h 0 1
    simp only [zero_mul, zero_add, one_mul, add_zero, endpointLog] at h'
    exact h'.unique (rightEndpointLog_deriv ht hr hL hp hd)
  rw [add_div, mul_div_assoc v, ← he]
  convert h u v using 1
  unfold D endpointScore
  ring

private theorem physical (s : IIDSample P unitLaw) (ht : 0 < t) (hr : 0 < r)
    (α β : ℝ)
    (hS : ∀ z ∈ S, ∀ x : ℝ, ((z.1.1+α*x,z.1.2+β*x),z.2) ∈ S) (hB : IsOpen B)
    (hsub : B ⊆ localSet t r) (hq : q ∈ B ∩ (fromChart t r ⁻¹' S))
    (hc : likelihood s t r n w (truth t r) ≤ likelihood s t r n w q)
    (hm : IsMaxOn (likelihood s t r n w) (B ∩ (fromChart t r ⁻¹' S)) q) :
    (β / q.2.1 - α) * (∑ i ∈ Finset.range n, endpointScore q.2.1 q.2.2
      (trial t r q (s.obs i w))) +
    (β / q.2.2 + α) * (∑ i ∈ Finset.range n, endpointScore q.2.2 q.2.1
      (1 - trial t r q (s.obs i w))) = 0 := by
  have hf := supported ht hr s hc
  have hq' := hsub hq.1
  have ha := hq'.1.1
  have hb := hq'.2.1.1
  have hL := hq'.2.2
  let u := β / q.2.1 - α
  let v := β / q.2.2 + α
  let Z (x : ℝ) : Chart := ((q.1.1 + u*x,q.1.2 + r/t*(v*x)),q.2)
  have hz : Z 0 = q := by simp [Z]
  have hZ : ContinuousAt Z 0 := by unfold Z; fun_prop
  have hspan (x : ℝ) : spanUnits t r (Z x) = spanUnits t r q + (u+v)*x := by
    unfold spanUnits Z
    dsimp
    field_simp
    ring
  have hdist (x : ℝ) (i : ℕ) :
      distance t r (s.obs i w) (Z x) = distance t r (s.obs i w) q + u*x := by
    simp [distance,Z,add_assoc]
  have hm' (x : ℝ) : fromChart t r (Z x) ∈ S := by
    let z := fromChart t r q
    have hσ : spanUnits t r (Z x) / (1/q.2.1+1/q.2.2) = z.1.2 + β*x := by
      change _ = spanUnits t r q / (1/q.2.1+1/q.2.2) + β*x
      rw [hspan, add_div]
      congr 1
      rw [div_eq_iff (by positivity)]
      unfold u v
      ring
    have he : fromChart t r (Z x) = ((z.1.1+α*x,z.1.2+β*x),z.2) := by
      change ((spanUnits t r (Z x) / (1/q.2.1+1/q.2.2) / q.2.1 - (q.1.1 + u*x),
        spanUnits t r (Z x) / (1/q.2.1+1/q.2.2)),q.2) =
        ((z.1.2/q.2.1-q.1.1+α*x,z.1.2+β*x),q.2)
      rw [hσ]
      unfold u
      ring_nf
    rw [he]
    exact hS _ hq.2 _
  have hpeak : IsLocalMax (fun x ↦ ∑ i ∈ Finset.range n,
      endpointLog q.2.1 q.2.2 (spanUnits t r q + (u+v)*x)
        (distance t r (s.obs i w) q + u*x) 0) 0 := by
    have he := local_log (n := n) (t := t) (r := r) (w := w) s Z hZ (by rwa [hz])
    filter_upwards [hZ.eventually (hB.mem_nhds (hz.symm ▸ hq.1)),he] with x hx he'
    have hle : likelihood s t r n w (Z x) ≤ likelihood s t r n w (Z 0) := by
      rw [hz]
      exact hm ⟨hx, hm' x⟩
    rw [he',he.self_of_nhds,EReal.coe_le_coe_iff] at hle
    simp only [hspan,hdist] at hle
    exact hle
  apply (div_eq_zero_iff.mp (hpeak.hasDerivAt_eq_zero ?_)).resolve_right hL.ne'
  rw [Finset.mul_sum, Finset.mul_sum, ← Finset.sum_add_distrib, Finset.sum_div]
  apply HasDerivAt.fun_sum
  intro i hi
  obtain ⟨hp,hd⟩ := trial_eq ha hb hL (hf i (Finset.mem_range.mp hi))
  exact both_deriv ha hb hL hp hd u v

theorem free_location (s : IIDSample P unitLaw) (ht : 0 < t) (hr : 0 < r)
    (hS : ∀ z ∈ S, ∀ x : ℝ, ((z.1.1+x,z.1.2),z.2) ∈ S) (hB : IsOpen B)
    (hsub : B ⊆ localSet t r) (hq : q ∈ B ∩ (fromChart t r ⁻¹' S))
    (hc : likelihood s t r n w (truth t r) ≤ likelihood s t r n w q)
    (hm : IsMaxOn (likelihood s t r n w) (B ∩ (fromChart t r ⁻¹' S)) q) :
    (∑ i ∈ Finset.range n, endpointScore q.2.1 q.2.2 (trial t r q (s.obs i w))) =
    (∑ i ∈ Finset.range n, endpointScore q.2.2 q.2.1 (1 - trial t r q (s.obs i w))) := by
  have h := physical s ht hr 1 0 (by simpa using hS) hB hsub hq hc hm
  simp only [zero_div, zero_sub, neg_mul, one_mul, zero_add] at h
  linarith

theorem free_scale (s : IIDSample P unitLaw) (ht : 0 < t) (hr : 0 < r)
    (hS : ∀ z ∈ S, ∀ x : ℝ, ((z.1.1,z.1.2+x),z.2) ∈ S) (hB : IsOpen B)
    (hsub : B ⊆ localSet t r) (hq : q ∈ B ∩ (fromChart t r ⁻¹' S))
    (hc : likelihood s t r n w (truth t r) ≤ likelihood s t r n w q)
    (hm : IsMaxOn (likelihood s t r n w) (B ∩ (fromChart t r ⁻¹' S)) q) :
    (∑ i ∈ Finset.range n, endpointScore q.2.1 q.2.2 (trial t r q (s.obs i w))) / q.2.1 +
    (∑ i ∈ Finset.range n, endpointScore q.2.2 q.2.1 (1 - trial t r q (s.obs i w))) / q.2.2 =
      0 := by
  have h := physical s ht hr 0 1 (by simpa using hS) hB hsub hq hc hm
  simp only [sub_zero, add_zero, one_div, inv_mul_eq_div] at h
  exact h

end Asymptotics.FKMLCross
