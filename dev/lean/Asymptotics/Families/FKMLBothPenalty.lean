module

public import Asymptotics.Families.FKMLBothBasic
public import Asymptotics.Families.FKMLFastNear
import all Asymptotics.Families.FKMLFastPath
import Asymptotics.Families.FKMLRegularLikelihood
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Near-end penalty for the fast FKML shape

## Deviations
Issue #114. The location, scale and opposite shape are held fixed in
this comparison. Both fitted quantiles must be interior at the observed
value. The bound is uniform over the segment between the two fits.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology RealInnerProductSpace
open Asymptotics.FKMLRegular Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLMixed

variable {t a r p u v x m b : ℝ} {q : Chart}

private def fastLog (q : Chart) (p a : ℝ) := logAt q p (stepBoth (a - q.2.1) 0)

private theorem fastLog_deriv (hq : q ∈ domain) (hu : u ∈ Ioo (0 : ℝ) 1)
    (he : physical (std a q.2.2) u = quantile q.2.1 q.2.2 p) :
    HasDerivAt (fastLog q p) (leftScore a q.2.2 u) a := by
  let z : Chart := (q.1, a, q.2.2)
  have hx : physical z u = physical q p := by
    change q.1.1 + q.1.2 * quantile a q.2.2 u = _
    have he' : quantile a q.2.2 u = quantile q.2.1 q.2.2 p := by
      simpa [std, physical, quantile] using he
    rw [he']
    rfl
  have hd := logAt_deriv (q := z) hq.1 hu fastAxisBoth
  have hpath : HasDerivAt (fun b : ℝ ↦ b - a) 1 a := by
    simpa using (hasDerivAt_id' a).sub_const a
  have hl := hd.comp_of_eq a hpath (sub_self _).symm
  have hf : fastLog q p = fun b ↦ logAt z u ((b - a) • fastAxisBoth) := by
    ext b
    rw [fastLog, logAt, logAt, hx, stepBoth_move]
    simp [z, move, fastAxisBoth]
  rw [hf]
  simpa [Function.comp_def, fastAxisBoth, EuclideanSpace.inner_single_right, scoreVector, z]
    using hl

/-- Vary the point of tangency while the target stays fixed. -/
private theorem strong_tangent {F A H : ℝ → ℝ} {K : ℝ}
    (hd : ∀ a ∈ uIcc b m, HasDerivAt F (A a) a ∧ HasDerivAt A (H a) a ∧ H a + 2 * K ≤ 0) :
    F m - F b - (m - b) * A b + K * (m - b) ^ 2 ≤ 0 := by
  let G (a : ℝ) := F a + A a * (m - a) - K * (m - a) ^ 2
  let D (a : ℝ) := (H a + 2 * K) * (m - a)
  have hder (a : ℝ) (ha : a ∈ uIcc b m) : HasDerivAt G (D a) a := by
    obtain ⟨hf,hs,_⟩ := hd a ha
    have hg := (hasDerivAt_id' a).const_sub m
    convert (hf.add (hs.mul hg)).sub ((hg.pow 2).const_mul K) using 1
    dsimp [D]
    ring
  have hmin : G m ≤ G b := by
    rcases lt_trichotomy b m with h|h|h
    · rw [uIcc_of_le h.le] at hder hd
      obtain ⟨a,ha,he⟩ := exists_hasDerivAt_eq_slope G D h
        (fun a ha ↦ (hder a ha).continuousAt.continuousWithinAt)
        (fun a ha ↦ hder a (Ioo_subset_Icc_self ha))
      have hn : D a ≤ 0 := mul_nonpos_of_nonpos_of_nonneg (hd a (Ioo_subset_Icc_self ha)).2.2
        (sub_nonneg.mpr ha.2.le)
      rwa [he, div_le_iff₀ (sub_pos.mpr h), zero_mul, sub_nonpos] at hn
    · exact le_of_eq (congrArg G h.symm)
    rw [uIcc_of_ge h.le] at hder hd
    obtain ⟨a,ha,he⟩ := exists_hasDerivAt_eq_slope G D h
      (fun a ha ↦ (hder a ha).continuousAt.continuousWithinAt)
      (fun a ha ↦ hder a (Ioo_subset_Icc_self ha))
    have hn : 0 ≤ D a := mul_nonneg_of_nonpos_of_nonpos (hd a (Ioo_subset_Icc_self ha)).2.2
      (sub_nonpos.mpr ha.1.le)
    rwa [he, le_div_iff₀ (sub_pos.mpr h), zero_mul, sub_nonneg] at hn
  simp only [G, sub_self, mul_zero, zero_pow (by decide : 2 ≠ 0), add_zero, sub_zero] at hmin
  linarith only [hmin]

private theorem fast_rectangle (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ c > (0 : ℝ), ∃ e > (0 : ℝ), ∀ a : ℝ, |a - t| < e → a ∈ Ioo (0 : ℝ) 1 ∧
      ∀ y ∈ Ioo (0 : ℝ) e, gap a r y ^ 2 * fastH a r y ≤ -(8 * c) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hneg : (t - 1) / t ^ 3 < 0 := div_neg_of_neg_of_pos (sub_neg.mpr ht.2) (by positivity)
  obtain ⟨L,hL,hL'⟩ := exists_between hneg
  obtain ⟨A,hA,B,hB,hAB⟩ := eventually_prod_iff.mp ((fast_near ht hr).eventually_lt_const hL)
  obtain ⟨δ,hδ,hδ'⟩ := Metric.mem_nhds_iff.mp (inter_mem hA (Ioo_mem_nhds ht0 ht.2))
  obtain ⟨η,hη,hη'⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp hB
  refine ⟨-L / 8, by linarith, min δ η, lt_min hδ hη, ?_⟩
  intro a ha
  have h := hδ' (show a ∈ Metric.ball t δ by
    rw [Metric.mem_ball, Real.dist_eq]; exact (lt_min_iff.mp ha).1)
  refine ⟨h.2, ?_⟩
  intro y hy
  have hh : gap a r y ^ 2 * fastH a r y < L :=
    hAB h.1 (hη' (show y ∈ Ioo (0 : ℝ) η from ⟨hy.1,(lt_min_iff.mp hy.2).2⟩))
  linarith only [hh]

private theorem fast_radius (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    {e : ℝ} (he : 0 < e) :
    ∃ d ∈ Ioc (0 : ℝ) (e / 8), ∀ p ∈ Ioo (0 : ℝ) d,
      0 < gap t r p ∧ gap t r p < e / 2 ∧ |quantile t r p| ≤ 2 := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hl : Tendsto (fun p : ℝ ↦ p ^ t + t * (2 * p)) (𝓝 0) (𝓝 0) := by
    have h : Continuous (fun p : ℝ ↦ p ^ t + t * (2 * p)) :=
      (continuous_rpow_const ht0.le).add (continuous_const.mul (continuous_const.mul continuous_id))
    simpa [zero_rpow ht0.ne'] using h.tendsto 0
  obtain ⟨δ,hδ,h⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp (eventually_nhdsWithin_of_eventually_nhds
    (hl.eventually_lt_const (lt_min zero_lt_one (half_pos he))))
  refine ⟨min (e / 8) (min δ (1 / 2)),
    ⟨lt_min (by positivity) (lt_min hδ (by norm_num)), min_le_left _ _⟩, ?_⟩
  intro p hp
  obtain ⟨hpδ,hp2⟩ := lt_min_iff.mp (lt_min_iff.mp hp.2).2
  have hg := (rpow_pos_of_pos hp.1 t).trans_le
    (power_le_gap ht0 hr ⟨hp.1.le, by linarith only [hp2]⟩)
  have hsmall := (gap_le_power_add ht0 hr ⟨hp.1.le,hp2.le⟩).trans_lt
    (h (show p ∈ Ioo 0 δ from ⟨hp.1, hpδ⟩))
  obtain ⟨hg1,hge⟩ := lt_min_iff.mp hsmall
  refine ⟨hg, hge, ?_⟩
  have heq : gap t r p = 1 + t * quantile t r p :=
    gap_eq ht0 (by simp [std, physical, quantile])
  refine abs_le.mpr ⟨le_of_mul_le_mul_left ?_ ht0, le_of_mul_le_mul_left ?_ ht0⟩ <;>
    linarith only [ht.1,heq,hg,hg1]

/-- Every intermediate fitted probability stays in the small rectangle.
This follows from the gap identity at the common standardized observation. -/
private theorem fast_segment {e d c : ℝ} (hc : 0 < c) (he : 0 < e)
    (hrect : ∀ a : ℝ, |a - t| < e → a ∈ Ioo (0 : ℝ) 1 ∧
      ∀ y ∈ Ioo (0 : ℝ) e, gap a r y ^ 2 * fastH a r y ≤ -(8 * c))
    (ht : 0 < t) (hr : r ∈ Icc (-1 : ℝ) 1)
    (hd : d ≤ e / 8) (hg : 0 < gap t r p) (hge : gap t r p < e / 2)
    (hx : |x| ≤ 2) (hp : physical (std t r) p = x)
    (hu : u ∈ Ioo (0 : ℝ) 1) (hv : v ∈ Ioo (0 : ℝ) 1)
    (hm : |m| ≤ d) (hb : |b| ≤ d) (hbu : physical (std (t + b) r) u = x)
    (hmv : physical (std (t + m) r) v = x) (ha : a ∈ uIcc (t + b) (t + m)) :
    a ∈ Ioo (0 : ℝ) 1 ∧ prob r x a ∈ Ioo (0 : ℝ) 1 ∧ physical (std a r) (prob r x a) = x ∧
      fastH a r (prob r x a) + 2 * (c / (gap t r p + |m| + |b|) ^ 2) ≤ 0 := by
  have had : |a - t| ≤ max |m| |b| := by
    have h₁ := abs_le.mp (le_max_left |m| |b|)
    have h₂ := abs_le.mp (le_max_right |m| |b|)
    rcases mem_uIcc.mp ha with h|h <;> apply abs_le.mpr <;>
      constructor <;> linarith only [h.1,h.2,h₁,h₂]
  have had' := had.trans (max_le hm hb)
  obtain ⟨ha',hh⟩ := hrect a (by linarith only [had',hd,he])
  obtain ⟨hy,hy'⟩ : prob r x a ∈ Ioo (0 : ℝ) 1 ∧ physical (std a r) (prob r x a) = x := by
    rcases mem_uIcc.mp ha with h|h
    · exact between_prob ha' hr hu hv hbu hmv h
    · exact between_prob ha' hr hv hu hmv hbu h
  refine ⟨ha',hy,hy',?_⟩
  let y := prob r x a
  have hgy : y ≤ gap a r y :=
    (self_le_rpow_of_le_one hy.1.le hy.2.le ha'.2.le).trans (power_le_gap ha'.1 hr ⟨hy.1.le,hy.2⟩)
  have hgy' : 0 < gap a r y := hy.1.trans_le hgy
  have hupper : gap a r y ≤ gap t r p + 2 * |a - t| := by
    rw [gap_eq ha'.1 hy', gap_eq ht hp]
    have h := mul_le_mul_of_nonneg_left hx (abs_nonneg (a - t))
    rw [← abs_mul] at h
    linarith only [(abs_le.mp h).2]
  have hsmall : y < e := by linarith only [hgy,hupper,hge,had',hd,he]
  have hH := hh y ⟨hy.1,hsmall⟩
  let D := gap t r p + |m| + |b|
  have hD : gap a r y ≤ 2 * D := by
    have hsum := had.trans (max_le (le_add_of_nonneg_right (abs_nonneg b))
      (le_add_of_nonneg_left (abs_nonneg m)))
    unfold D
    linarith only [hupper,hsum,hg]
  have hH' : fastH a r y + 8 * c / gap a r y ^ 2 ≤ 0 := by
    rw [← le_neg_iff_add_nonpos_right, neg_div', le_div_iff₀ (by positivity)]
    rwa [mul_comm]
  have hscale : 2 * (c / D ^ 2) = 8 * c / (2 * D) ^ 2 := by
    have hD0 : 0 < D := by unfold D; positivity
    field_simp
    ring
  rw [hscale]
  exact (add_le_add_right (div_le_div_of_nonneg_left (by positivity) (by positivity)
    (pow_le_pow_left₀ hgy'.le hD 2)) _).trans hH'

/-- The fast-shape likelihood loses at least a constant times the squared
relative displacement from its tangent at the reference fit. -/
theorem both_penalty (hq : q ∈ domain) (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ c > (0 : ℝ), ∃ d > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) d, ∀ u ∈ Ioo (0 : ℝ) 1,
      ∀ v ∈ Ioo (0 : ℝ) 1, ∀ m b : ℝ, |m| ≤ d → |b| ≤ d →
      quantile (q.2.1 + b) q.2.2 u = quantile q.2.1 q.2.2 p →
      quantile (q.2.1 + m) q.2.2 v = quantile q.2.1 q.2.2 p →
      logAt q p (stepBoth m 0) - logAt q p (stepBoth b 0) -
        (m - b) * leftScore (q.2.1 + b) q.2.2 u + c * charge q.2.1 q.2.2 p m b ≤ 0 := by
  have ht0 : 0 < q.2.1 := by linarith [ht.1]
  have hr' : q.2.2 ∈ Icc (-1 : ℝ) 1 := hq.2.2
  obtain ⟨c,hc,e,he,hrect⟩ := fast_rectangle ht hr
  obtain ⟨d,hd,hp'⟩ := fast_radius ht hr' he
  refine ⟨c,hc,d,hd.1,?_⟩
  intro p hp u hu v hv m b hm hb hbu hmv
  obtain ⟨hg,hge,hx⟩ := hp' p hp
  let x := quantile q.2.1 q.2.2 p
  have hp0 : physical (std q.2.1 q.2.2) p = x := by simp [x,std,physical,quantile]
  have hbu' : physical (std (q.2.1 + b) q.2.2) u = x := by
    simpa [x,std,physical,quantile] using hbu
  have hmv' : physical (std (q.2.1 + m) q.2.2) v = x := by
    simpa [x,std,physical,quantile] using hmv
  have hseg := fun a (ha : a ∈ uIcc (q.2.1 + b) (q.2.1 + m)) ↦
    fast_segment hc he hrect ht0 hr' hd.2 hg hge hx hp0 hu hv hm hb hbu' hmv' ha
  let D := gap q.2.1 q.2.2 p + |m| + |b|
  let A (a : ℝ) := leftScore a q.2.2 (prob q.2.2 x a)
  let H (a : ℝ) := fastH a q.2.2 (prob q.2.2 x a)
  have hd' (a : ℝ) (ha : a ∈ uIcc (q.2.1 + b) (q.2.1 + m)) :
      HasDerivAt (fastLog q p) (A a) a ∧ HasDerivAt A (H a) a ∧ H a + 2 * (c / D ^ 2) ≤ 0 := by
    obtain ⟨ha',hy,hy',hH⟩ := hseg a ha
    exact ⟨fastLog_deriv hq hy hy', fastH_deriv ha'.1 hy (prob_derivative ha' hr' hy hy'), hH⟩
  have h := strong_tangent hd'
  have hup := unique_prob (hseg _ left_mem_uIcc).1 hr' hu hbu'
  simp only [fastLog,A,hup,add_sub_cancel_left,add_sub_add_left_eq_sub] at h
  rw [charge,div_pow,show c * ((m - b) ^ 2 / D ^ 2) = c / D ^ 2 * (m - b) ^ 2 by ring]
  exact h

end Asymptotics.FKMLMixed
