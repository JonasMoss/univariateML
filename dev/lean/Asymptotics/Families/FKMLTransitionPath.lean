module

public import Asymptotics.Families.FKMLTransitionClearance
public import Asymptotics.Families.FKMLDoublePath
import all Asymptotics.Families.FKMLJointMixed
import all Asymptotics.Families.FKMLJointAssembly
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Relative shape expansion without preliminary endpoint rates

## Deviations
Issue #142. Uniform over competitive fits in a fixed neighborhood.
The log-distance loss is retained until after integrating the score.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Range)

open Asymptotics.FKMLDouble (loss half_closed half_range sample_inside)

def row (t : ℝ) (n : ℕ) (w : Ω) (q : Chart) :=
  (√(n:ℝ))⁻¹ • vec (∑ j ∈ Finset.range n, fittedScore c t q (s.obs j w))

def pairPenalty (t : ℝ) (n : ℕ) (w : Ω) (z : Chart) :=
  (∑ j ∈ Finset.range n, loss ((leftGaps s c t).obs j w) z.1.1) +
    ∑ j ∈ Finset.range n, loss ((rightGaps s c t).obs j w) z.1.2

def distanceSum (q : Chart) := |q.1.1|+|q.1.2|

def costError (t A : ℝ) (n : ℕ) (w : Ω) (q : Chart) :=
  A * √(n:ℝ) * distanceSum q + 126*(√(n:ℝ))⁻¹ * pairPenalty s t n w q

include ht in
theorem row_bound :
    ∃ A > (0:ℝ), ∀ᶠ i in highProbability P, ∀ q : Chart,
      q.2.1 ∈ ShapeRange → q.2.2 ∈ ShapeRange → spanUnits c t q ≤ 6 →
      (∀ j < i.1, 0 < (leftGaps s c t).obs j i.2 + q.1.1) →
      (∀ j < i.1, 0 < (rightGaps s c t).obs j i.2 + q.1.2) →
      ‖row s t i.1 i.2 q - row s t i.1 i.2 ((0,0),q.2)‖ ≤ costError s t A i.1 i.2 q := by
  let K := |∫ p, envelope c t p ∂unitLaw| + 1
  have hK : 0 < K := by unfold K; positivity
  refine ⟨150000000*K,by positivity,?_⟩
  filter_upwards [highProbability_atTop P (eventually_gt_atTop 0),sample_inside s,
    s.empiricalMean_highProbability (measurable_envelope c t) (integrable_envelope half_closed ht) one_pos]
    with i hn hp hm q ha hb hw hl hr
  let n := i.1
  let p := fun j ↦ s.obs j i.2
  have hn0 : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have hsum : ∑ j ∈ Finset.range n, envelope c t (p j) ≤ K*n := by
    have h := (abs_lt.mp hm).2
    change (n:ℝ)⁻¹ * (∑ j ∈ Finset.range n, envelope c t (p j)) - _ < 1 at h
    rw [mul_comm K,← inv_mul_le_iff₀ hn0]
    unfold K
    linarith only [h,le_abs_self (∫ x, envelope c t x ∂unitLaw)]
  have hu (j) (hj : j ∈ Finset.range n) :
      ‖vec (fittedScore c t q (p j)) - vec (fittedScore c t ((0,0),q.2) (p j))‖ ≤
      150000000*distanceSum q*envelope c t (p j) +
      126*(loss ((leftGaps s c t).obs j i.2) q.1.1 + loss ((rightGaps s c t).obs j i.2) q.1.2) := by
    have h := clearance half_closed ht ha hb hw (p j) (hl j (Finset.mem_range.mp hj)) (hr j (Finset.mem_range.mp hj))
    rw [show envelope c t (p j) = envelope c t (inside (p j)) by rw [inside,ite_eq_left (hp j)]]
    exact h
  have hh := (norm_sum_le _ _).trans (Finset.sum_le_sum hu)
  rw [Finset.sum_add_distrib,← Finset.mul_sum,← Finset.mul_sum,Finset.sum_add_distrib] at hh
  unfold row
  rw [← smul_sub,norm_smul,norm_eq_abs,abs_of_nonneg (by positivity),Mixed.vec_sum]
  have hd : 0 ≤ distanceSum q := by unfold distanceSum; positivity
  refine (mul_le_mul_of_nonneg_left (hh.trans (add_le_add
    (mul_le_mul_of_nonneg_left hsum (by positivity)) le_rfl)) (by positivity)).trans_eq ?_
  unfold costError pairPenalty
  have hs : (√(n:ℝ))⁻¹ * n = √(n:ℝ) := by
    apply mul_left_cancel₀ (show √(n:ℝ) ≠ 0 by positivity)
    rw [mul_inv_cancel_left₀ (by positivity),← sq,sq_sqrt hn0.le]
  unfold n at hs ⊢
  linear_combination 150000000*K*distanceSum q * hs

include ht in
theorem path_gain {η : ℝ} (hη : 0 < η) :
    ∃ A > (0:ℝ), ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P, ∀ q : Chart,
      dist q (truth c t) < δ → q ∈ localSet c t → OnSupport s t i.1 i.2 q →
      (∀ j < i.1, 0 < (leftGaps s c t).obs j i.2 + q.1.1) →
      (∀ j < i.1, 0 < (rightGaps s c t).obs j i.2 + q.1.2) →
      let v := shapeShift c t i.1 q
      |shapeGain s c t i.1 i.2 q - (⟪(scores s t i.1 i.2).2,v⟫ - ⟪information t v,v⟫/2)| ≤
        (costError s t A i.1 i.2 q + η*‖v‖)*‖v‖ := by
  obtain ⟨A,hA,hm⟩ := row_bound s ht
  have hH := hessian_control_wide s half_range (wide ht)
    (fun ha hb hp _ hv ↦ bounds.H_le ha hb hp hv) (mean_info_wide half_range (wide ht))
  obtain ⟨d,hd,hh⟩ := hH η hη
  have hs : Continuous (spanUnits c t) := by unfold spanUnits; fun_prop
  obtain ⟨a,ha,hsub⟩ := Metric.mem_nhds_iff.mp
    (hs.continuousAt (x:=truth c t) (gt_mem_nhds (by
      have hu : c/t ≤ 2 := (div_le_iff₀ (pos ht)).mpr (by linarith [ht.1])
      simp only [spanUnits,truth]; linarith :
      spanUnits c t (truth c t) < 6)))
  have hf : (ShapeRange ×ˢ ShapeRange : Set Pair) ∈ 𝓝 (c,t) :=
    (isOpen_Ioo.prod isOpen_Ioo).mem_nhds ⟨half_range,wide ht⟩
  obtain ⟨b,hb,hshape⟩ := Metric.mem_nhds_iff.mp hf
  refine ⟨A,hA,_,lt_min ha (lt_min hb hd),?_⟩
  filter_upwards [hh,hm,sample_inside s,highProbability_atTop P (eventually_gt_atTop 0)]
    with i hJ hmove hp hn q hq hl hf' hg hg'
  apply shape_gain_taylor s half_mem.1 (pos ht) hl hf' hn (Z:=(scores s t i.1 i.2).2)
  intro x hx
  let v := q.2 - (c,t)
  have hpath (y : ℝ) (hy : y ∈ Icc (0:ℝ) 1) :=
    (Mixed.path_dist c t q hy).trans_lt hq
  have hc (y : ℝ) (hy : y ∈ Icc (0:ℝ) 1) :
      (Assembly.line c t v y).1 ∈ ShapeRange ∧ (Assembly.line c t v y).2 ∈ ShapeRange ∧
      ∀ u : Pair, ‖u‖ ≤ 1 → ‖Assembly.variation s c t (Assembly.line c t v y).1
        (Assembly.line c t v y).2 i.1 i.2 u‖ ≤ η := by
    have hu := (lt_min_iff.mp (hpath y hy)).2
    rw [Prod.dist_eq] at hu
    have hdist : dist (Assembly.line c t v y) (c,t) < min b d := (le_max_right _ _).trans_lt hu
    have hk := hshape (Metric.mem_ball.mpr (lt_min_iff.mp hdist).1)
    exact ⟨hk.1,hk.2,hJ _ _ (lt_min_iff.mp hdist).2⟩
  have hz := hmove (shapePath c t q x) (hc x hx).1 (hc x hx).2.1
    (le_of_lt (hsub (Metric.mem_ball.mpr (lt_min_iff.mp (hpath x hx)).1))) hg hg'
  have hu := Assembly.path_bound_wide s half_mem.1 (pos ht) (Nat.cast_pos.mpr hn) hη hp hc hx
  have hi := add_le_add hz hu
  rw [← dist_eq_norm,← dist_eq_norm] at hi
  rw [← dist_eq_norm]
  exact (dist_triangle _ _ _).trans hi

end Asymptotics.FKMLTransition
