module

public import Asymptotics.Families.NIGCauchyFit
public import Asymptotics.Families.NIGCauchyRegular
public import Asymptotics.Families.NIGBoundaryCauchy
public import Asymptotics.Families.NIGCauchyPath
import Mathlib.Tactic

set_option linter.style.header false

/-! # The exact Cauchy contrast and its radial bound

The total gain decomposes into the regular gain and a two-dimensional
tail objective. Along each ray the penalty per unit shape is increasing.
The limiting penalty eventually exceeds every fixed linear slope.

## Deviations

The comparison is deterministic for standardized observations. It does
not presume that a finite-sample maximum is attained.
-/

@[expose] public section
open Real Set Filter Topology
open UnivariateML.NIG2Escape UnivariateML.NIGFaces
open UnivariateML.NIGExponent (q)

namespace Asymptotics.NIGCauchy
open NIGDistinctEscape (nigLog)

variable {n : ℕ} {held apex : Bool} {U : Submodule ℝ V}

noncomputable def mean (y : Fin n → ℝ) := (∑ i, y i) / n

noncomputable def tax (y : Fin n → ℝ) (v : V) (t : ℝ) :=
  ∑ i, cost (t * q (v 1) (y i - v 0) / n)

noncomputable def tail (y : Fin n → ℝ) (v : V) (a : ℝ × ℝ) :=
  v 1 * √(a.1^2-a.2^2) + (mean y - v 0)*a.2 - tax y v a.1

noncomputable def scaled (n : ℕ) (p : Param) := ((n:ℝ)*p.1,(n:ℝ)*p.2.1)

noncomputable def gain (y : Fin n → ℝ) (p : Param) :=
  (∑ i, nigLog (y i) p) - ∑ i, nigLog (y i) truth

theorem tax_scale (y : Fin n → ℝ) (v : V) {u t : ℝ} (hu : 0 < u) (ht : u ≤ t) :
    t * tax y v u ≤ u * tax y v t := by
  unfold tax
  rw [Finset.mul_sum, Finset.mul_sum]
  apply Finset.sum_le_sum
  intro i _
  let r := q (v 1) (y i - v 0) / n
  have hr : 0 ≤ r := div_nonneg (sqrt_nonneg _) (Nat.cast_nonneg _)
  rw [mul_div_assoc,mul_div_assoc]
  change t * cost (u*r) ≤ u * cost (t*r)
  have h := mul_nonneg hu.le hr
  have hL := (cost_bound h).2
  have hR : cost (u*r) + g (u*r) * (t*r-u*r) ≤ cost (t*r) := by
    rcases (mul_le_mul_of_nonneg_right ht hr).eq_or_lt with he | he
    · rw [he,sub_self,mul_zero,add_zero]
    · exact (tangent h (h.trans he.le) he.ne).le
  linear_combination (t-u) * hL + u * hR

theorem penalty_superlinear {w : ℕ → ℝ} (hw : Sizes w) (M : ℝ) :
    ∃ t > 0, M*t < penalty w t := by
  obtain ⟨t,ht,h⟩ := score_unbounded hw (2*|M|)
  have h' : 0 < t := ht.lt_of_ne (by
    intro he
    rw [← he,score_zero] at h
    exact (show 0 ≤ 2*|M| by positivity).not_gt h)
  have hpos : 0 ≤ penalty w t := tsum_nonneg fun i ↦
    (cost_bound (mul_nonneg ht (hw.pos i).le)).1
  have hR := radial_strict hw h' rfl (show 0 ≤ 2*t by positivity) (by linarith)
  refine ⟨2*t,by positivity,?_⟩
  linarith only [hR,hpos,mul_lt_mul_of_pos_right
    (show 2*M < score w t by linarith [le_abs_self M]) h']

theorem tail_le (y : Fin n → ℝ) (v : V) {a : ℝ × ℝ} (ha : a ∈ cone held) :
    tail y v a ≤ (|v 1| + |mean y - v 0|)*a.1 - tax y v a.1 := by
  have hp := (abs_nonneg a.2).trans ha.1
  have h : √(a.1^2-a.2^2) ≤ a.1 :=
    (sqrt_le_sqrt (sub_le_self _ (sq_nonneg _))).trans_eq (sqrt_sq hp)
  rw [tail, add_mul]
  apply sub_le_sub _ le_rfl
  apply add_le_add
  · exact mul_le_mul (le_abs_self _) h (sqrt_nonneg _) (abs_nonneg _)
  · refine (le_abs_self _).trans ?_
    rw [abs_mul]
    exact mul_le_mul_of_nonneg_left ha.1 (abs_nonneg _)

private theorem one_gain {p : Param} (hd : 0 < p.2.2.1) (ha : 0 ≤ p.1) (x : ℝ) :
    nigLog x p = CauchyLocScale.logDensity x (base p) +
      p.2.2.1 * √(p.1^2-p.2.1^2) + (x-p.2.2.2)*p.2.1 -
      cost (p.1 * q p.2.2.1 (x-p.2.2.2)) := by
  have h := NIGBoundaryCauchy.log_ratio (b:=p.2.1) (y:=x-p.2.2.2) ha hd
  have hc : log (cauchyDensity p.2.2.1 (x-p.2.2.2)) =
      CauchyLocScale.logDensity x (base p) := by
    change _ = log p.2.2.1 - log π - log ((x-p.2.2.2)^2 + p.2.2.1^2)
    rw [cauchyDensity,log_div hd.ne' (by positivity),log_mul pi_ne_zero (by positivity),
      add_comm (p.2.2.1^2)]
    ring
  rw [hc] at h
  unfold nigLog NIGDistinctEscape.observationDensity cost
  linarith only [h]

private theorem true_log (x : ℝ) :
    nigLog x truth = CauchyLocScale.logDensity x center := by
  rw [one_gain (p:=truth) one_pos le_rfl]
  simp [center,truth,cost_zero]

theorem gain_eq (hn : 0 < n) (y : Fin n → ℝ) {p : Param} (hq : p ∈ feasibleSet U held apex) :
    gain y p = regGain y (base p) + tail y (base p) (scaled n p) := by
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have ha := (abs_nonneg _).trans hq.2.1
  have hs : √(((n:ℝ)*p.1)^2-((n:ℝ)*p.2.1)^2) = n * √(p.1^2-p.2.1^2) := by
    rw [mul_pow,mul_pow,← mul_sub,sqrt_mul (sq_nonneg _),sqrt_sq hn'.le]
  have hc (r : ℝ) : (n:ℝ)*p.1*r/n = p.1*r := by field_simp
  simp only [gain,regGain,tail,tax,scaled,mean,true_log,one_gain hq.1 ha,
    Finset.sum_sub_distrib,Finset.sum_add_distrib,Finset.sum_const,Finset.card_univ,
    Fintype.card_fin,nsmul_eq_mul,← Finset.sum_mul,hs,hc]
  change _ = _ + (p.2.2.1 * _ + (_ - p.2.2.2)*_ -
    ∑ i, cost (p.1 * q p.2.2.1 (y i-p.2.2.2)))
  field_simp
  ring

end Asymptotics.NIGCauchy
