module

public import Asymptotics.Families.FKMLJointLimit
import all Asymptotics.Families.FKMLJointDerivative
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Shape likelihood gain along a fixed-endpoint segment

The support is constant along the entire segment. The score identity
therefore applies to each observation at each point on the segment.
A scalar mean value theorem integrates the projected score error.

## Deviations
A uniform score approximation on this segment is an input.
-/

@[expose] public section
noncomputable section

open Set MeasureTheory Real RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLJoint

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {t r ε : ℝ} {n : ℕ} {w : Ω} {q : Chart} {Z : V}

def shapePath (t r : ℝ) (q : Chart) (x : ℝ) : Chart :=
  (q.1,(t,r) + x • (q.2 - (t,r)))

def shapeShift (t r : ℝ) (n : ℕ) (q : Chart) : V :=
  √(n:ℝ) • vec (q.2 - (t,r))

def shapeGain (s : IIDSample P unitLaw) (t r : ℝ) (n : ℕ) (w : Ω) (q : Chart) :=
  (∑ i ∈ Finset.range n, log (densityAt t r (s.obs i w) q)) -
    ∑ i ∈ Finset.range n, log (densityAt t r (s.obs i w) (shapePath t r q 0))

theorem shapePath_one (t r : ℝ) (q : Chart) : shapePath t r q 1 = q := by
  simp [shapePath]

private theorem shape_deriv (ht : 0 < t) (hr : 0 < r) (hq : q ∈ localSet t r)
    {p x : ℝ} (hf : distance t r p q ∈ Ioo 0 (spanUnits t r q)) (hx : x ∈ Icc (0 : ℝ) 1) :
    HasDerivAt (fun y ↦ log (densityAt t r p (shapePath t r q y)))
      (project (q.2-(t,r)) (fittedScore t r (shapePath t r q x) p)) x := by
  let a := (shapePath t r q x).2.1
  let b := (shapePath t r q x).2.2
  let v := q.2 - (t,r)
  let L := spanUnits t r q
  let d := distance t r p q
  have ha : 0 < a := by
    change 0 < t + x*(q.2.1-t)
    rcases le_total t q.2.1 with h|h <;> nlinarith [hq.1.1, hx.1, hx.2]
  have hb : 0 < b := by
    change 0 < r + x*(q.2.2-r)
    rcases le_total r q.2.2 with h|h <;> nlinarith [hq.2.1.1, hx.1, hx.2]
  obtain ⟨hp,he⟩ := trial_eq ha hb hq.2.2 hf
  have h := log_deriv ha hb hq.2.2 hf hp he v
  have hlog (y : ℝ) : log (densityAt t r p (shapePath t r q y)) =
      endpointLog (t+y*v.1) (r+y*v.2) L d 0 := by
    change log (if 0 < d ∧ d < L then exp (endpointLog (t+y*v.1) (r+y*v.2) L d 0)
      else 0) = _
    rw [ite_eq_left (show 0 < d ∧ d < L from hf),log_exp]
  rw [hasDerivAt_iff_tendsto_slope_zero] at h ⊢
  change Filter.Tendsto _ _ (nhds (project v (score a b (trialProb L d a b))))
  convert h using 1
  ext y
  change y⁻¹ • (log (densityAt t r p (shapePath t r q (x+y))) -
      log (densityAt t r p (shapePath t r q x))) =
    y⁻¹ • (endpointLog (a+(0+y)*v.1) (b+(0+y)*v.2) L d 0 -
      endpointLog (a+0*v.1) (b+0*v.2) L d 0)
  simp only [hlog, add_mul, ← add_assoc, zero_add, zero_mul, add_zero]
  rfl

private theorem slope_eq (s : IIDSample P unitLaw) (hn : 0 < n) (x : ℝ) :
    ∑ i ∈ Finset.range n, project (q.2-(t,r))
      (fittedScore t r (shapePath t r q x) (s.obs i w)) =
    ⟪(√(n:ℝ))⁻¹ • vec (∑ i ∈ Finset.range n, fittedScore t r (shapePath t r q x) (s.obs i w)),
      shapeShift t r n q⟫ := by
  have hs : 0 < √(n:ℝ) := by positivity
  rw [shapeShift, real_inner_smul_left, real_inner_smul_right,inv_mul_cancel_left₀ hs.ne']
  simp [project,vec, PiLp.inner_apply,Fin.sum_univ_two,RCLike.inner_apply,Prod.fst_sum,
    Prod.snd_sum,Finset.sum_add_distrib,← Finset.mul_sum]

private theorem quadratic_gain {f : ℝ → ℝ} {g : ℝ → V} {v A : V}
    (hd : ∀ x ∈ Icc (0 : ℝ) 1, HasDerivAt f ⟪g x, v⟫ x)
    (he : ∀ x ∈ Icc (0 : ℝ) 1, ‖g x - (Z - x • A)‖ ≤ ε) :
    |f 1 - f 0 - (⟪Z,v⟫ - ⟪A,v⟫ / 2)| ≤ ε * ‖v‖ := by
  let F (x : ℝ) := f x - (x*⟪Z,v⟫ - x^2*⟪A,v⟫/2)
  let G (x : ℝ) := ⟪g x - (Z - x • A),v⟫
  have hu (x) (hx : x ∈ Icc (0:ℝ) 1) : HasDerivAt F (G x) x := by
    have hi := hasDerivAt_id' x
    convert (hd x hx).sub ((hi.mul_const ⟪Z,v⟫).sub
      (((hi.pow 2).mul_const ⟪A,v⟫).div_const 2)) using 1
    unfold G
    rw [inner_sub_left,inner_sub_left,real_inner_smul_left]
    norm_num
    ring
  obtain ⟨x,hx,h⟩ := exists_hasDerivAt_eq_slope F G zero_lt_one
    (fun x hx ↦ (hu x hx).continuousAt.continuousWithinAt)
    (fun x hx ↦ hu x (Ioo_subset_Icc_self hx))
  have hb : |G x| ≤ ε * ‖v‖ := (abs_real_inner_le_norm _ _).trans
    (mul_le_mul_of_nonneg_right (he x (Ioo_subset_Icc_self hx)) (norm_nonneg _))
  rw [h] at hb
  simp only [F,sub_zero,one_pow,one_mul,zero_pow (by norm_num : (2:ℕ) ≠ 0),
    zero_mul,zero_div,div_one] at hb
  rwa [sub_right_comm] at hb

theorem shape_gain_taylor (s : IIDSample P unitLaw)
    (ht : 0 < t) (hr : 0 < r) (hq : q ∈ localSet t r)
    (hf : ∀ i < n, distance t r (s.obs i w) q ∈ Ioo 0 (spanUnits t r q))
    (hn : 0 < n)
    (he : ∀ x ∈ Icc (0 : ℝ) 1,
      ‖(√(n : ℝ))⁻¹ • vec (∑ i ∈ Finset.range n, fittedScore t r (shapePath t r q x) (s.obs i w)) -
        (Z - x • Matrix.toEuclideanCLM (𝕜 := ℝ) (info t r) (shapeShift t r n q))‖ ≤ ε) :
    |shapeGain s t r n w q - (⟪Z,shapeShift t r n q⟫ -
      ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) (info t r) (shapeShift t r n q),shapeShift t r n q⟫ / 2)| ≤
      ε * ‖shapeShift t r n q‖ := by
  let f := fun x ↦ ∑ i ∈ Finset.range n, log (densityAt t r (s.obs i w) (shapePath t r q x))
  have hg : shapeGain s t r n w q = f 1 - f 0 := by simp only [shapeGain,f,shapePath_one]
  rw [hg]
  refine quadratic_gain ?_ he
  intro x hx
  rw [← slope_eq s hn x]
  exact HasDerivAt.fun_sum fun i hi ↦ shape_deriv ht hr hq (hf i (Finset.mem_range.mp hi)) hx

end Asymptotics.FKMLJoint
