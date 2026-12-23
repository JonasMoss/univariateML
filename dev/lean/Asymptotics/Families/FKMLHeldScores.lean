module

public import Asymptotics.Families.FKMLHeldDerivative
public import Asymptotics.Families.FKMLHeldSelection
import all Asymptotics.Families.FKMLJointDerivative
import Mathlib.Tactic

set_option linter.style.header false

/-! # Endpoint equations under restrictions on physical location and scale

Vary a single shape with both physical coordinates fixed. The induced
endpoint motion ties the aggregate endpoint derivative to the corresponding
aggregate shape derivative. Reflection gives the right endpoint formula.

## Deviations
The restriction must allow both shapes to vary freely at fixed physical
location and scale. The fitted observations are interior by competitiveness.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLJoint
namespace Asymptotics.FKMLHeld

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {t r a b p L d σ : ℝ} {S B : Set Chart} {n : ℕ} {w : Ω} {q : Chart}

def trial (t r : ℝ) (q : Chart) (x : ℝ) :=
  trialProb (spanUnits t r q) (distance t r x q) q.2.1 q.2.2

private def shift (σ a x : ℝ) := σ / (a + x) - σ / a

private theorem shift_zero (σ a : ℝ) : shift σ a 0 = 0 := by simp [shift]

private theorem shift_deriv (ha : 0 < a) (σ : ℝ) :
    HasDerivAt (shift σ a) (-σ / a^2) 0 := by
  unfold shift
  simpa using (((hasDerivAt_const (0:ℝ) σ).div ((hasDerivAt_id' (0:ℝ)).const_add a)
    (by simpa using ha.ne')).sub_const (σ/a))

private theorem reflected (ha : 0 < a) (hb : 0 < b) (hL : 0 < L) (hd : d ∈ Ioo 0 L) :
    endpointLog a b L d 0 = endpointLog b a L (L-d) 0 := by
  obtain ⟨hp,he⟩ := trial_eq ha hb hL hd
  let u := trialProb L d a b
  have hq : 1-u ∈ Ioo (0 : ℝ) 1 := ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩
  have he' : cdfGap b a ((1+b/a)*(L-d)/L) = 1-u := by
    rw [← gap_reflect ha hb hL he]
    exact gap_cdf_eq hb a hq
  unfold endpointLog FKMLFractionalDensity.logDensity
  simp only [add_zero,he',sub_sub_cancel,add_comm (1/b)]
  change -Real.log (u ^ (a-1) + (1-u) ^ (b-1)) - _ = _
  rw [add_comm (u ^ (a-1))]

private theorem right_deriv (ha : 0 < a) (hb : 0 < b) (hL : 0 < L)
    (hd : d ∈ Ioo 0 L) (hp : p ∈ Ioo (0 : ℝ) 1) (he : gap a b p = (1 + a / b) * d / L)
    (σ : ℝ) :
    HasDerivAt (fun x ↦ endpointLog a (b+x) (L+shift σ b x) d 0)
      ((score a b p).2 + (-σ / b^2) * endpointScore b a (1-p) / L) 0 := by
  have hq : 1-p ∈ Ioo (0 : ℝ) 1 := ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩
  have hd' : L-d ∈ Ioo 0 L := ⟨sub_pos.mpr hd.2,sub_lt_self _ hd.1⟩
  have h := curve_deriv hb ha hL hd' hq (gap_reflect ha hb hL he)
    ((hasDerivAt_id' (0:ℝ)).const_add b) (hasDerivAt_const 0 a) (shift_deriv hb σ)
    (add_zero _) rfl (shift_zero _ _)
  simp only [project,score,one_mul,zero_mul,add_zero] at h
  apply h.congr_of_eventuallyEq
  have hg := (shift_deriv hb σ).continuousAt
  filter_upwards [hg.eventually (lt_mem_nhds (show d - L < shift σ b 0 by
    rw [shift_zero]; exact sub_neg.mpr hd.2)),lt_mem_nhds (neg_neg_of_pos hb)] with x hx hx'
  have hdL : d < L + shift σ b x := by linarith
  rw [reflected ha (by linarith : 0 < b+x) (hd.1.trans hdL) ⟨hd.1,hdL⟩]
  simp only [endpointLog,add_zero,show L+shift σ b x-d = L-d+shift σ b x by ring]


private theorem peak (s : IIDSample P unitLaw) (ht : 0 < t) (hr : 0 < r)
    (hS : ∀ z ∈ S, ∀ a b : ℝ, (z.1, a, b) ∈ S) (hB : IsOpen B)
    (hsub : B ⊆ localSet t r) (hq : q ∈ B ∩ (fromChart t r ⁻¹' S))
    (hf : ∀ i < n, distance t r (s.obs i w) q ∈ Ioo 0 (spanUnits t r q))
    (hm : IsMaxOn (likelihood s t r n w) (B ∩ (fromChart t r ⁻¹' S)) q)
    {A D : ℝ → ℝ} (ha : ContinuousAt A 0) (hb : ContinuousAt D 0)
    (ha₀ : A 0 = q.2.1) (hb₀ : D 0 = q.2.2) :
    let σ := (fromChart t r q).1.2
    IsLocalMax (fun x ↦ ∑ i ∈ Finset.range n, endpointLog (A x) (D x)
      (spanUnits t r q + (σ/A x - σ/q.2.1) + (σ/D x - σ/q.2.2))
      (distance t r (s.obs i w) q + (σ/A x - σ/q.2.1)) 0) 0 := by
  let σ := (fromChart t r q).1.2
  let f (x : ℝ) := σ/A x - σ/q.2.1
  let g (x : ℝ) := σ/D x - σ/q.2.2
  let Z (x : ℝ) : Chart := ((q.1.1 + f x,q.1.2 + r/t*g x),A x,D x)
  have hq' := hsub hq.1
  have hi : 0 < A 0 := by rw [ha₀]; exact hq'.1.1
  have hj : 0 < D 0 := by rw [hb₀]; exact hq'.2.1.1
  have hz : Z 0 = q := by simp [Z,f,g,ha₀,hb₀]
  have hZ : ContinuousAt Z 0 := by
    unfold Z f g
    fun_prop (disch := first | exact hi.ne' | exact hj.ne')
  have hL (x : ℝ) : spanUnits t r (Z x) = spanUnits t r q + f x + g x := by
    unfold spanUnits Z
    dsimp
    field_simp
    ring
  have hm' : ∀ᶠ x in 𝓝 0, Z x ∈ B ∩ (fromChart t r ⁻¹' S) := by
    filter_upwards [hZ.eventually (hB.mem_nhds (hz.symm ▸ hq.1))] with x hx
    have hu : 0 < A x := (hsub hx).1.1
    have hv : 0 < D x := (hsub hx).2.1.1
    have he : spanUnits t r q = σ * (1/q.2.1+1/q.2.2) := by
      have hu' := hq'.1.1
      have hv' := hq'.2.1.1
      exact (div_mul_cancel₀ _ (by positivity : 1/q.2.1+1/q.2.2 ≠ 0)).symm
    have hσ : spanUnits t r (Z x) / (1/A x+1/D x) = σ := by
      rw [hL,he,div_eq_iff (by positivity)]
      unfold f g
      ring
    have he' : fromChart t r (Z x) = ((fromChart t r q).1, A x, D x) := by
      change ((spanUnits t r (Z x) / (1/A x+1/D x) / A x - (q.1.1 + f x),
        spanUnits t r (Z x) / (1/A x+1/D x)),A x,D x) = ((σ/q.2.1-q.1.1,σ),A x,D x)
      rw [hσ]
      unfold f
      ring_nf
    refine ⟨hx,mem_preimage.mpr ?_⟩
    rw [he']
    exact hS _ hq.2 _ _
  have he := local_log (n := n) (t := t) (r := r) (w := w) s Z hZ (by rwa [hz])
  have hd (x : ℝ) (i : ℕ) :
      distance t r (s.obs i w) (Z x) = distance t r (s.obs i w) q + f x := by
    simp [distance,Z,add_assoc]
  filter_upwards [hm',he] with x hx he'
  have hle : likelihood s t r n w (Z x) ≤ likelihood s t r n w (Z 0) := by
    rw [hz]
    exact hm hx
  rw [he',he.self_of_nhds,EReal.coe_le_coe_iff] at hle
  simp only [hL,hd] at hle
  exact hle


private theorem identity_sum {F G : ℕ → ℝ} (ha : 0 < a) (hL : 0 < L) (hσ : 0 < σ)
    (he : (∑ i ∈ Finset.range n, (F i + (-σ / a ^ 2) * G i / L)) = 0) :
    (∑ i ∈ Finset.range n, G i) = L * a ^ 2 / σ * ∑ i ∈ Finset.range n, F i := by
  rw [Finset.sum_add_distrib,← Finset.sum_div,← Finset.mul_sum] at he
  field_simp at he ⊢
  linarith

theorem held_scores (s : IIDSample P unitLaw) (ht : 0 < t) (hr : 0 < r)
    (hS : ∀ z ∈ S, ∀ a b : ℝ, (z.1, a, b) ∈ S) (hB : IsOpen B)
    (hsub : B ⊆ localSet t r) (hq : q ∈ B ∩ (fromChart t r ⁻¹' S))
    (hc : likelihood s t r n w (truth t r) ≤ likelihood s t r n w q)
    (hm : IsMaxOn (likelihood s t r n w) (B ∩ (fromChart t r ⁻¹' S)) q) :
    (∑ i ∈ Finset.range n, endpointScore q.2.1 q.2.2 (trial t r q (s.obs i w))) =
      spanUnits t r q * q.2.1 ^ 2 / (fromChart t r q).1.2 *
        (∑ i ∈ Finset.range n, fittedScore t r q (s.obs i w)).1 ∧
    (∑ i ∈ Finset.range n, endpointScore q.2.2 q.2.1 (1 - trial t r q (s.obs i w))) =
      spanUnits t r q * q.2.2 ^ 2 / (fromChart t r q).1.2 *
        (∑ i ∈ Finset.range n, fittedScore t r q (s.obs i w)).2 := by
  have hf := supported ht hr s hc
  have hu := hsub hq.1
  have ha := hu.1.1
  have hb := hu.2.1.1
  have hL := hu.2.2
  let σ := (fromChart t r q).1.2
  have hσ : 0 < σ := (fromChart_mem hu).1
  have hp := fun i hi ↦ trial_eq ha hb hL (hf i hi)
  constructor
  · have he := peak s ht hr hS hB hsub hq hf hm
      (A := fun x ↦ q.2.1+x) (D := fun _ ↦ q.2.2) (by fun_prop) (by fun_prop) (add_zero _) rfl
    simp only [sub_self,add_zero] at he
    rw [Prod.fst_sum]
    apply identity_sum ha hL hσ
    apply he.hasDerivAt_eq_zero
    apply HasDerivAt.fun_sum
    intro i hi
    have hi' := Finset.mem_range.mp hi
    have h := curve_deriv ha hb hL (hf i hi') (hp i hi').1 (hp i hi').2
      ((hasDerivAt_id' (0:ℝ)).const_add q.2.1) (hasDerivAt_const 0 q.2.2)
      (shift_deriv ha σ) (add_zero _) rfl (shift_zero _ _)
    simp only [endpointLog,project,one_mul,zero_mul,add_zero] at h ⊢
    exact h
  · have he := peak s ht hr hS hB hsub hq hf hm
      (A := fun _ ↦ q.2.1) (D := fun x ↦ q.2.2+x) (by fun_prop) (by fun_prop) rfl (add_zero _)
    simp only [sub_self,add_zero] at he
    rw [Prod.snd_sum]
    apply identity_sum hb hL hσ
    apply he.hasDerivAt_eq_zero
    apply HasDerivAt.fun_sum
    intro i hi
    have hi' := Finset.mem_range.mp hi
    exact right_deriv ha hb hL (hf i hi') (hp i hi').1 (hp i hi').2 σ

end Asymptotics.FKMLHeld
