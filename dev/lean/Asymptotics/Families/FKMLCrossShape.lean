module

public import Asymptotics.Families.FKMLHeldScores
public import Asymptotics.Families.FKMLHeldWeights
import all Asymptotics.Families.FKMLHeldScores
import all Asymptotics.Families.FKMLJointDerivative
import Mathlib.Tactic

set_option linter.style.header false

/-! # Varying one free FKML shape

Each free shape permits its own endpoint perturbation with the two
physical parameters and the other shape fixed. At a stationary fit this
equates the corresponding endpoint and shape scores up to rescaling.
For a fixed endpoint the true inverse moment directly controls its weights.

## Deviations
The local fit must be competitive with truth, and the restriction must
allow the stated shape variation. The weight bound assumes fractional truth.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory Filter Topology Asymptotics.Face
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLJoint
open Asymptotics.FKMLHeld Asymptotics.Edge
namespace Asymptotics.FKMLCross

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {t r : ℝ} {S B : Set Chart} {n : ℕ} {w : Ω} {q : Chart}

private theorem shape_peak (s : IIDSample P unitLaw) (ht : 0 < t) (hr : 0 < r)
    (hB : IsOpen B)
    (hsub : B ⊆ localSet t r) (hq : q ∈ B ∩ (fromChart t r ⁻¹' S))
    (hf : ∀ i < n, distance t r (s.obs i w) q ∈ Ioo 0 (spanUnits t r q))
    (hm : IsMaxOn (likelihood s t r n w) (B ∩ (fromChart t r ⁻¹' S)) q)
    {A D : ℝ → ℝ} (ha : ContinuousAt A 0) (hb : ContinuousAt D 0)
    (ha₀ : A 0 = q.2.1) (hb₀ : D 0 = q.2.2)
    (hS : ∀ x, ((fromChart t r q).1, A x, D x) ∈ S) :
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
    exact hS x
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


theorem free_left (s : IIDSample P unitLaw) (ht : 0 < t) (hr : 0 < r)
    (hS : ∀ z ∈ S, ∀ a : ℝ, (z.1, a, z.2.2) ∈ S) (hB : IsOpen B)
    (hsub : B ⊆ localSet t r) (hq : q ∈ B ∩ (fromChart t r ⁻¹' S))
    (hc : likelihood s t r n w (truth t r) ≤ likelihood s t r n w q)
    (hm : IsMaxOn (likelihood s t r n w) (B ∩ (fromChart t r ⁻¹' S)) q) :
    (∑ i ∈ Finset.range n, endpointScore q.2.1 q.2.2 (trial t r q (s.obs i w))) =
      spanUnits t r q * q.2.1 ^ 2 / (fromChart t r q).1.2 *
        (∑ i ∈ Finset.range n, fittedScore t r q (s.obs i w)).1 := by
  have hf := supported ht hr s hc
  have hu := hsub hq.1
  have ha := hu.1.1
  have hb := hu.2.1.1
  have hL := hu.2.2
  let σ := (fromChart t r q).1.2
  have hσ : 0 < σ := (fromChart_mem hu).1
  have hp := fun i hi ↦ trial_eq ha hb hL (hf i hi)
  have he := shape_peak s ht hr hB hsub hq hf hm
    (A := fun x ↦ q.2.1+x) (D := fun _ ↦ q.2.2) (by fun_prop) (by fun_prop) (add_zero _) rfl
    (fun x ↦ hS _ hq.2 _)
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
  simp only [endpointLog,FKMLJoint.project,one_mul,zero_mul,add_zero] at h ⊢
  exact h

theorem free_right (s : IIDSample P unitLaw) (ht : 0 < t) (hr : 0 < r)
    (hS : ∀ z ∈ S, ∀ b : ℝ, (z.1, z.2.1, b) ∈ S) (hB : IsOpen B)
    (hsub : B ⊆ localSet t r) (hq : q ∈ B ∩ (fromChart t r ⁻¹' S))
    (hc : likelihood s t r n w (truth t r) ≤ likelihood s t r n w q)
    (hm : IsMaxOn (likelihood s t r n w) (B ∩ (fromChart t r ⁻¹' S)) q) :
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
  have he := shape_peak s ht hr hB hsub hq hf hm
    (A := fun _ ↦ q.2.1) (D := fun x ↦ q.2.2+x) (by fun_prop) (by fun_prop) rfl (add_zero _)
    (fun x ↦ hS _ hq.2 _)
  simp only [sub_self,add_zero] at he
  rw [Prod.snd_sum]
  apply identity_sum hb hL hσ
  apply he.hasDerivAt_eq_zero
  apply HasDerivAt.fun_sum
  intro i hi
  have hi' := Finset.mem_range.mp hi
  exact right_deriv ha hb hL (hf i hi') (hp i hi').1 (hp i hi').2 σ

theorem fixed_weights [IsProbabilityMeasure P] (s : IIDSample P unitLaw)
    (ht : t ∈ Frac) (hr : r ∈ Frac) :
    ∃ K : ℝ, 0 < K ∧ ∀ᶠ i in highProbability P,
      Interior t r (fun j ↦ s.obs j i.2) i.1 0 ∧
      (∑ j ∈ Finset.range i.1, Mixed.weight (gap t r (s.obs j i.2)) 0) ≤ K * i.1 := by
  let m := ∫ x, x⁻¹ ∂gapLaw t r
  refine ⟨2 * (|m|+1), by positivity, ?_⟩
  let y : IIDSample P (gapLaw t r) := s.mapObservations (measurable_gap t r)
  have ht' : t ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  have hr' : r ∈ Icc (-1 : ℝ) 1 := ⟨by linarith [hr.1],hr.2.le⟩
  have hint := Edge.inverse_moment_integrable (gap_edge ht' hr') (gap_density ht' hr') 1
    (by simpa using (one_lt_div ht'.1).mpr ht'.2)
  simp only [pow_one] at hint
  have htrue : Tendsto (fun i : ℕ × Ω ↦
      (∑ j ∈ Finset.range i.1, (gap t r (s.obs j i.2))⁻¹) / (i.1 : ℝ))
      (highProbability P) (𝓝 (∫ x, x⁻¹ ∂gapLaw t r)) := by
    rw [Metric.tendsto_nhds]
    intro ε hε
    filter_upwards [y.empiricalMean_highProbability (by fun_prop) hint hε] with i hi
    rw [Real.dist_eq,div_eq_inv_mul]
    exact hi
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0 : ℝ) 1 := by
    apply highProbability_of_ae
    filter_upwards with n
    apply ae_all_iff.mpr
    intro j
    exact ((s.law j).ae_iff (measurableSet_Ioo.mem : Measurable (fun x : ℝ ↦ x ∈ Ioo (0:ℝ) 1))).mpr
      (ae_restrict_mem measurableSet_Ioo)
  have hm : m < |m|+1 := by linarith [le_abs_self m]
  filter_upwards [hp, htrue.eventually (gt_mem_nhds hm),
    highProbability_atTop P (eventually_gt_atTop 0)] with i hi hd hn
  constructor
  · intro j _
    have hj := (gap_inside ht'.1 (by linarith [hr.1] : 0 < r) (hi j)).1
    exact ⟨hj, by simpa using hj⟩
  · have h := (div_lt_iff₀ (Nat.cast_pos.mpr hn : 0 < (i.1:ℝ))).mp hd
    simp only [Mixed.weight, add_zero, Finset.sum_add_distrib]
    linarith only [h]

end Asymptotics.FKMLCross
