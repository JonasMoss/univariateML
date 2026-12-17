module

public import Asymptotics.Families.GedPhysicalAttainment
import all Asymptotics.Families.GedPhysicalRule

set_option linter.style.header false

/-! # The closed GED optimum equals the ordinary supremum

Keep the reported mean fixed. For a uniform interval with strict coverage,
increasing the shape to infinity at constant mean-chart span makes all
power penalties vanish. Increasing the span first handles both endpoint
ties. Hence a closed optimum is the supremum of finite-shape likelihoods.

## Deviations

The finite model uses the fixed-skew kernel coordinates. A fixed mean
is normalized to one half. The ordinary supremum need not be attained.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.GedPhysical
open Twopiece3SgedUniformChart
open UnivariateML.TwoPiece2SGED (freeShapeLogLik)

variable {n : ℕ} {r m s : ℝ} {held : Bool} {x : Fin n → ℝ} {p : Param}

def ordinary (r : ℝ) (held : Bool) (x : Fin n → ℝ) : Set ℝ :=
  {y | ∃ v c b : ℝ, 1 ≤ v ∧ 0 < b ∧
    (held = true → c + halfExt (1/v) * (1-2*r) * b = 1/2) ∧
    y = freeShapeLogLik x r v c b}

theorem ordinary_iff {y : ℝ} : y ∈ ordinary r held x ↔
    ∃ p, feasible held x p ∧ 0 < p.2 ∧ y = score r x p := by
  constructor
  · rintro ⟨v,c,b,hv,hb,hh,rfl⟩
    have ht : 0 < 1/v := one_div_pos.mpr (zero_lt_one.trans_le hv)
    have ha := half_pos ht.le
    let p : Param := ((c + halfExt (1/v) * (1-2*r) * b, b * (2*halfExt (1/v))), 1/v)
    have h : p ∈ domain held :=
      ⟨mul_pos hb (mul_pos two_pos ha),ht.le,one_div_le_one_div_of_le one_pos hv |>.trans
        (by norm_num),hh⟩
    have he : breadth p = b := by
      dsimp [breadth,p]
      exact mul_inv_cancel_right₀ (mul_pos two_pos ha).ne' _
    have hj : join r p = c := by rw [join,he]; exact add_sub_cancel_right _ _
    exact ⟨p,⟨h,fun e ↦ (ht.ne' e).elim⟩,ht, by
      rw [score,ite_eq_left ht,hj,he,show 1 / p.2 = v by simp [p]]⟩
  · rintro ⟨p,hp,ht,rfl⟩
    refine ⟨1/p.2,join r p,breadth p,(one_le_div ht).mpr hp.1.2.2.1,breadth_pos hp.1,?_,
      ite_eq_left ht⟩
    intro h
    rw [one_div,one_div,inv_inv,join,sub_add_cancel]
    exact hp.1.2.2.2 h

private theorem inside (hr : r ∈ Ioo (0 : ℝ) 1) (hs : 0 < s) {y : ℝ}
    (hy : |y - m| < s / 2) : edge r y ((m,s),0) < 1 := by
  let p : Param := ((m,s),0)
  have hp : p ∈ domain false := ⟨hs,le_rfl,zero_le_one,by simp⟩
  have hb : breadth p = s := by norm_num [p,breadth,halfExt,Gamma_one]
  change edge r y p < 1
  rw [edge,div_lt_iff₀ (breadth_pos hp),one_mul,hb]
  have hj := join_eq r hp
  change join r p = m - (1-2*r)*s/2 at hj
  unfold distance
  rcases le_total y (join r p) with hl|hl
  · rw [max_eq_left (by linarith),max_eq_right (by linarith),zero_div,add_zero,div_lt_iff₀ hr.1]
    linarith [(abs_lt.mp hy).1]
  · rw [max_eq_right (by linarith),max_eq_left (by linarith),zero_div,zero_add,
      div_lt_iff₀ (sub_pos.mpr hr.2)]
    linarith [(abs_lt.mp hy).2]

theorem strict_cover_limit (hr : r ∈ Ioo (0 : ℝ) 1) (hs : 0 < s)
    (hx : ∀ i, |x i - m| < s / 2) :
    Tendsto (fun t : ℝ ↦ score r x ((m,s),t)) (𝓝[>] 0) (𝓝 (-(n : ℝ) * log s)) := by
  let z (t : ℝ) : Param := ((m,s),t)
  have hp : z 0 ∈ domain false := ⟨hs,le_rfl,zero_le_one,by simp⟩
  have hc : Tendsto (fun t ↦ (x,z t)) (𝓝[>] (0 : ℝ)) (𝓝 (x,z 0)) :=
    (show Continuous (fun t ↦ (x,z t)) by unfold z; fun_prop).continuousWithinAt
  have he : ∀ᶠ t in 𝓝[>] (0 : ℝ), 0 < t ∧ z t ∈ domain false := by
    filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds one_pos)]
      with t ht ht'
    exact ⟨ht,hs,le_of_lt ht,le_of_lt ht',by simp⟩
  have h (i : Fin n) :
      Tendsto (fun t ↦ edge r (x i) (z t) ^ (1/t)) (𝓝[>] 0) (𝓝 0) := by
    obtain ⟨a,ha,ha'⟩ := exists_between (inside hr hs (hx i))
    have ha0 := (edge_nn hr hp (x i)).trans ha.le
    have ht := (edge_cont (x := x) r hp i).tendsto.comp hc
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      ((tendsto_rpow_atTop_of_base_lt_one a (by linarith : -1 < a) ha').comp
        tendsto_inv_nhdsGT_zero)
    · filter_upwards [he] with t hh
      exact rpow_nonneg (edge_nn hr hh.2 _) _
    · filter_upwards [he,ht.eventually (gt_mem_nhds ha)] with t hh ht'
      rw [one_div]
      exact rpow_le_rpow (edge_nn hr hh.2 _) ht'.le (inv_nonneg.mpr hh.1.le)
  have hsum := tendsto_finsetSum Finset.univ (fun i _ ↦ h i)
  have hlim := ((cap_cont hp).tendsto.comp hc).sub hsum
  have hzero : cap n (z 0) = -(n : ℝ) * log s := by
    norm_num [cap,z,factor,halfExt,Gamma_one]
  simp only [hzero,Finset.sum_const_zero,sub_zero] at hlim
  apply hlim.congr'
  filter_upwards [he] with t hh
  exact (score_eq (x := x) hr hh.2 hh.1).symm

/-- Any bound on ordinary finite-shape fits holds at the closed interval too,
even with ties at one or both endpoints. The centre need never move. -/
theorem closure_le (hr : r ∈ Ioo (0 : ℝ) 1) (hp : feasible held x p)
    {L : ℝ} (h : L ∈ upperBounds (ordinary r held x)) : score r x p ≤ L := by
  rcases hp.1.2.1.eq_or_lt with ht|ht
  case inr => exact h (ordinary_iff.mpr ⟨p,hp,ht,rfl⟩)
  rw [score,ite_eq_right (not_lt_of_ge ht.ge)]
  have hlim : Tendsto (fun u ↦ -(n : ℝ) * log u) (𝓝[>] p.1.2) (𝓝 (-(n : ℝ) * log p.1.2)) :=
    (continuousAt_const.mul (continuousAt_id.log hp.1.1.ne')).continuousWithinAt
  apply le_of_tendsto hlim
  filter_upwards [self_mem_nhdsWithin] with u hu
  have hw : p.1.2 < u := hu
  have hu' := hp.1.1.trans hw
  have hx : ∀ i, |x i - p.1.1| < u/2 :=
    fun i ↦ (hp.2 ht.symm i).trans_lt (by linarith)
  apply le_of_tendsto (strict_cover_limit hr hu' hx)
  filter_upwards [self_mem_nhdsWithin,mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds one_pos)]
    with t ht0 ht1
  have hpos : 0 < t := ht0
  have hfe : feasible held x ((p.1.1,u),t) :=
    ⟨⟨hu',hpos.le,le_of_lt ht1,hp.1.2.2.2⟩,fun e ↦ (hpos.ne' e).elim⟩
  exact h (ordinary_iff.mpr ⟨_,hfe,hpos,rfl⟩)

/-- The optimized closed score is the least upper bound over all admissible
finite shapes, in actual kernel coordinates. -/
theorem optimal_value (hr : r ∈ Ioo (0 : ℝ) 1) (hw : win r held x p) :
    IsLUB (ordinary r held x) (score r x p) := by
  refine ⟨?_,fun _ h ↦ closure_le hr hw.1 h⟩
  intro y hy
  obtain ⟨q,hq,_,rfl⟩ := ordinary_iff.mp hy
  exact hw.2 q hq

theorem finite_iff (hr : r ∈ Ioo (0 : ℝ) 1) :
    (∃ y, IsGreatest (ordinary r held x) y) ↔ ∃ p, win r held x p ∧ 0 < p.2 := by
  constructor
  · rintro ⟨y,hy,hm⟩
    obtain ⟨p,hp,ht,rfl⟩ := ordinary_iff.mp hy
    exact ⟨p,⟨hp,fun _ hq ↦ closure_le hr hq hm⟩,ht⟩
  · rintro ⟨p,hp,ht⟩
    exact ⟨_,ordinary_iff.mpr ⟨p,hp.1,ht,rfl⟩,(optimal_value hr hp).1⟩

end Asymptotics.GedPhysical
