module

public import Asymptotics.Families.FKMLUniformPositive
import all Asymptotics.Families.FKMLUniformRank
import all Asymptotics.Families.FKMLUniformMotion
import all Asymptotics.Families.FKMLUniformSandwich
import all Asymptotics.Families.FKMLUniformSlice
import all Asymptotics.Families.FKMLUniformPositive
import all Asymptotics.Families.TukeyAliasEnvelope
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Upper comparison with the equal - shape FKML trial

## Deviations
Held location at uniform truth. The comparison uses strict support
and allows either radius to move outwards or inwards.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.Threshold
namespace Asymptotics.FKMLGlobal.Uniform
open TukeyLambdaRegular

variable {a b s p u c S m x D : ℝ}

private theorem gap_abs (hs : 0 < s) (ha : 0 < a) (hp : p ∈ Ioo (0 : ℝ) 1) :
    |1 - p ^ s - s * tail a p| ≤ |1 - s / a| := by
  rcases le_total s a with h|h
  · rw [abs_of_nonneg (tail_gap hs h hp).1]
    exact (tail_gap hs h hp).2.trans (le_abs_self _)
  obtain ⟨hl, hr⟩ := tail_gap ha h hp
  have ht : 1 - p ^ a - a * tail s p =
      -(a / s) * (1 - p ^ s - s * tail a p) := by
    rw [tail, tail, ite_eq_right ha.ne', ite_eq_right hs.ne']
    field_simp
    ring
  rw [ht] at hl hr
  have hh : 0 < a / s := div_pos ha hs
  rw [abs_of_nonpos (by nlinarith : 1 - p ^ s - s * tail a p ≤ 0)]
  refine le_trans ?_ (neg_le_abs _)
  apply le_of_mul_le_mul_left _ hh
  rw [show a / s * -(1 - s / a) = 1 - a / s by field_simp; ring]
  linarith

theorem power_rise (hs : 0 < s) (ha : 0 < a) (hb : 0 < b)
    (hp : p ∈ Ioo (0 : ℝ) 1) (_hu : u ∈ Ioo (0 : ℝ) 1)
    (he : s * (tail b (1 - p) - tail a p) = u ^ s - (1 - u) ^ s) :
    p ^ s - u ^ s ≤ |1 - s / a| + |1 - s / b| := by
  rcases le_total p u with h|h
  · exact (sub_nonpos.mpr (rpow_le_rpow hp.1.le h hs.le)).trans (by positivity)
  have h1 := (abs_le.mp (gap_abs hs ha hp)).1
  have h2 := (abs_le.mp (gap_abs hs hb (complement_mem hp))).2
  have h3 := rpow_le_rpow (complement_mem hp).1.le (sub_le_sub_left h 1) hs.le
  linarith

private theorem log_rise (hs : 1 / 2 ≤ s) (hp : p ∈ Ioo (0 : ℝ) 1)
    (hu : u ∈ Ioo (0 : ℝ) 1) {t : ℝ} (ht : 0 < t) (hl : t ≤ 2 * u ^ s)
    (hd : 0 ≤ D) (he : p ^ s - u ^ s ≤ D) :
    log p - log u ≤ 4 * (2 * D) ^ exponent * t ^ (-exponent) := by
  have h0 := rpow_pos_of_pos hu.1 s
  have h1 : p ^ s / u ^ s ≤ 1 + 2 * D / t := by
    rw [div_le_iff₀ h0, add_mul, one_mul, div_mul_eq_mul_div, ← sub_le_iff_le_add',
      le_div_iff₀ ht]
    nlinarith [mul_le_mul_of_nonneg_right he ht.le]
  have h2 := log_le_log (div_pos (rpow_pos_of_pos hp.1 s) h0) h1
  rw [log_div (rpow_pos_of_pos hp.1 _).ne' h0.ne', log_rpow hp.1, log_rpow hu.1] at h2
  have hz : 0 ≤ 2 * D / t := by positivity
  have h3 := log_le_sub_one_of_pos (show 0 < (1 + 2 * D / t) ^ exponent by positivity)
  rw [log_rpow (by positivity)] at h3
  have h4 := rpow_add_le_add_rpow zero_le_one hz
    (show 0 ≤ exponent by norm_num [exponent]) (show exponent ≤ 1 by norm_num [exponent])
  rw [one_rpow] at h4
  rw [rpow_neg ht.le, mul_assoc, ← div_eq_mul_inv, ← div_rpow (by positivity) ht.le]
  have h5 : 0 ≤ (2 * D / t) ^ exponent := by positivity
  apply le_of_mul_le_mul_left _ (show 0 < s by linarith)
  have h6 := mul_le_mul_of_nonneg_right hs h5
  unfold exponent at *
  linarith

private theorem fraction_bound {l r : ℝ} (hl : 1 ≤ l) (hr : 1 ≤ r) :
    |l / (l + r) - 1 / 2| ≤ log l + log r := by
  have aux {a b : ℝ} (ha : 1 ≤ a) (hb : 1 ≤ b) :
      a / (a + b) - 1 / 2 ≤ log a := by
    have ha0 : 0 < a := by linarith
    have h := log_le_sub_one_of_pos (inv_pos.mpr ha0)
    rw [log_inv] at h
    have h' := mul_le_mul_of_nonneg_left h ha0.le
    rw [mul_sub, mul_inv_cancel₀ ha0.ne'] at h'
    rw [sub_le_iff_le_add, div_le_iff₀ (by linarith : 0 < a + b)]
    nlinarith [mul_nonneg (log_nonneg ha) (show 0 ≤ b by linarith)]
  have h : l / (l + r) + r / (r + l) = 1 := by
    rw [add_comm r l, ← add_div, div_self (by linarith)]
  exact abs_le.mpr ⟨by linarith [aux hr hl, log_nonneg hl], by linarith [aux hl hr, log_nonneg hr]⟩

private theorem weighted_depth (hs : 1 / 2 ≤ s) (hs1 : s ≤ 1)
    (hc : c ∈ Ioo (0 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1)
    (he : u ^ s + 1 - (1 - u) ^ s = 2 * c) :
    |u ^ (s - 1) / (u ^ (s - 1) + (1 - u) ^ (s - 1)) * (-log u) - (-log c) / 2| ≤
      5 * (1 - s) * Alias.weight c ^ 2 := by
  have h := Alias.log_rank hc hs hs1 hu he
  have h' := Alias.log_rank (complement_mem hc) hs hs1 (complement_mem hu)
    (by rw [sub_sub_cancel]; linarith)
  have hl : 1 ≤ u ^ (s - 1) := by
    simpa using rpow_le_rpow_of_exponent_ge hu.1 hu.2.le (sub_nonpos.mpr hs1)
  have hr : 1 ≤ (1 - u) ^ (s - 1) := by
    simpa using rpow_le_rpow_of_exponent_ge (complement_mem hu).1
      (complement_mem hu).2.le (sub_nonpos.mpr hs1)
  have hw := fraction_bound hl hr
  rw [log_rpow hu.1, log_rpow (complement_mem hu).1] at hw
  have hw1 := Alias.weight_one hc
  have hw2 : 1 - log c ≤ Alias.weight c := by
    unfold Alias.weight
    linarith [log_nonpos (complement_mem hc).1.le (complement_mem hc).2.le]
  have hw3 : -log u ≤ 2 * Alias.weight c := by linarith [h.2.1]
  have hw4 : -log u - log (1 - u) ≤ 2 * Alias.weight c := by
    unfold Alias.weight
    linarith [h.2.1, h'.2.1]
  have hw5 := hw.trans (show (s - 1) * log u + (s - 1) * log (1 - u) ≤
      2 * (1 - s) * Alias.weight c by
    nlinarith [mul_le_mul_of_nonneg_left hw4 (sub_nonneg.mpr hs1)])
  let w := u ^ (s - 1) / (u ^ (s - 1) + (1 - u) ^ (s - 1))
  rw [show w * (-log u) - (-log c) / 2 =
    (w - 1 / 2) * (-log u) + (log c - log u) / 2 by ring]
  refine (abs_add_le _ _).trans ?_
  rw [abs_mul, abs_of_nonneg (neg_nonneg.mpr h.1), abs_div, abs_sub_comm (log c), abs_of_pos
    (by norm_num : (0 : ℝ) < 2)]
  have h1 := mul_le_mul hw5 hw3 (neg_nonneg.mpr h.1)
    ((abs_nonneg _).trans hw5)
  have h2 := mul_le_mul_of_nonneg_left (show 1 - log c ≤ Alias.weight c ^ 2 by nlinarith)
    (sub_nonneg.mpr hs1)
  unfold w
  linarith [h.2.2]

private theorem side_upper {t : ℝ} (hs : 1 / 2 ≤ s) (hs1 : s ≤ 1)
    (ha : a ≤ 1) (hc : c ∈ Ioo (0 : ℝ) 1)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1)
    (he : u ^ s + 1 - (1 - u) ^ s = 2 * c) (ht : 0 < t) (htc : t ≤ 2 * c)
    (hD : |a - s| ≤ D) (hg : p ^ s - u ^ s ≤ 2 * D) :
    u ^ (s - 1) / (u ^ (s - 1) + (1 - u) ^ (s - 1)) * rankChange a s p u ≤
      (a - s) * (-log c) / 2 + 5 * D * (1 - s) * Alias.weight c ^ 2 +
      (1 - s + D) * (4 * (4 * D) ^ exponent * t ^ (-exponent)) := by
  have hd := (abs_nonneg _).trans hD
  have hcu : c ≤ u ^ s := by
    have h1 : u ≤ u ^ s := by simpa using rpow_le_rpow_of_exponent_ge hu.1 hu.2.le hs1
    have h2 : 1 - u ≤ (1 - u) ^ s := by
      simpa using rpow_le_rpow_of_exponent_ge (complement_mem hu).1 (complement_mem hu).2.le hs1
    linarith
  have hl := log_rise hs hp hu ht (htc.trans (by linarith)) (by positivity) hg
  rw [show 2 * (2 * D) = 4 * D by ring] at hl
  let w := u ^ (s - 1) / (u ^ (s - 1) + (1 - u) ^ (s - 1))
  have h0 := hu.1
  have h1 := sub_pos.mpr hu.2
  have hw : 0 ≤ w := by unfold w; positivity
  have hw' : w ≤ 1 := (div_le_one (by positivity)).mpr (by linarith [rpow_pos_of_pos h1 (s - 1)])
  have h2 : w * (1 - a) ≤ 1 - s + D :=
    (mul_le_of_le_one_left (sub_nonneg.mpr ha) hw').trans (by linarith [(abs_le.mp hD).1])
  have h3 := mul_le_mul_of_nonneg_left hl (mul_nonneg hw (sub_nonneg.mpr ha))
  have h4 := h3.trans (mul_le_mul_of_nonneg_right h2 (by positivity))
  have h5 := weighted_depth hs hs1 hc hu he
  have h6 := mul_le_mul hD h5 (abs_nonneg _) hd
  rw [← abs_mul] at h6
  have h7 := (abs_le.mp h6).2
  change w * rankChange a s p u ≤ _
  change (a - s) * (w * (-log u) - (-log c) / 2) ≤ _ at h7
  unfold rankChange
  linarith

def spread (s a b : ℝ) := |a - s| + |b - s|

private theorem relative_gap (ha : 1 / 2 ≤ a) (s : ℝ) : |1 - s / a| ≤ 2 * |a - s| := by
  have h : 0 < a := by linarith
  rw [show 1 - s / a = (a - s) / a by rw [sub_div, div_self h.ne'],
    abs_div, abs_of_pos h, div_le_iff₀ h]
  nlinarith [mul_le_mul_of_nonneg_left ha (abs_nonneg (a - s))]

private theorem reverse_tangent (hS : 0 < S) (hs : 0 < s)
    (hq : ((m, S * s), a, b) ∈ domain) (hd : diagonal m S s ∈ domain)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1)
    (hx : physical ((m, S * s), a, b) p = x) (hy : physical (diagonal m S s) u = x) :
    log (density x ((m, S * s), a, b)) - log (density x (diagonal m S s)) ≤
      u ^ (s - 1) / (u ^ (s - 1) + (1 - u) ^ (s - 1)) * rankChange a s p u +
      (1 - u) ^ (s - 1) / ((1 - u) ^ (s - 1) + u ^ (s - 1)) * rankChange b s (1 - p) (1 - u) := by
  have hl := hp.1
  have hr := sub_pos.mpr hp.2
  have hL := hu.1
  have hR := sub_pos.mpr hu.2
  have h0 := mul_pos hS hs
  have h := tangent (rpow_pos_of_pos hL (s - 1)) (rpow_pos_of_pos hR (s - 1))
    (rpow_pos_of_pos hl (a - 1)) (rpow_pos_of_pos hr (b - 1))
  have he {p u : ℝ} (hp : 0 < p) (hu : 0 < u) (b : ℝ) :
      log (p ^ (b - 1)) - log (u ^ (s - 1)) = -rankChange b s p u := by
    rw [log_rpow hu, log_rpow hp, rankChange]
    ring
  rw [he hl hL, he hr hR] at h
  have h1 := density_on hq hp
  have h2 := density_on hd hu
  rw [hx] at h1
  rw [hy] at h2
  rw [h1, h2]
  simp only [weight, diagonal, log_inv, log_mul h0.ne' (by positivity :
    p ^ (a - 1) + (1 - p) ^ (b - 1) ≠ 0),
    log_mul h0.ne' (by positivity : u ^ (s - 1) + (1 - u) ^ (s - 1) ≠ 0)]
  rw [add_comm ((1 - u) ^ (s - 1)) (u ^ (s - 1))]
  rw [add_div, mul_neg, mul_neg, neg_div, neg_div, mul_div_right_comm,
    mul_div_right_comm ((1 - u) ^ (s - 1))] at h
  linarith

def squareDepth (m S x : ℝ) := Alias.weight (coord false m S x) ^ 2

def allowance (s d W M : ℝ) :=
  10 * d * (1 - s) * W + 8 * (1 - s + d) * (4 * d) ^ exponent * M

theorem strict_upper (hS : 0 < S) (hs : s ∈ Icc (1 / 2 : ℝ) 1)
    (ha : a ∈ Ico (1 / 2 : ℝ) 1) (hb : b ∈ Ico (1 / 2 : ℝ) 1)
    (hx : x ∈ Ioo (m - S) (m + S)) (hq : 0 < density x ((m, S * s), a, b)) :
    log (density x ((m, S * s), a, b)) - log (density x (diagonal m S s)) ≤
      ((a - s) * depth false m S x + (b - s) * depth true m S x) / 2 +
      allowance s (spread s a b) (squareDepth m S x) (moment m S x) := by
  have hs0 : 0 < s := by linarith [hs.1]
  have hd := (diagonal_mem m hS hs).1
  have hm : ((m, S * s), a, b) ∈ domain :=
    ⟨mul_pos hS hs0, ⟨by linarith [ha.1], ha.2.le⟩, ⟨by linarith [hb.1], hb.2.le⟩⟩
  obtain ⟨hl, hr⟩ := (density_pos_iff hm).mp hq
  obtain ⟨p, hp, h1⟩ := interior_witness hm
    (hl.imp_right fun h ↦ h.resolve_right fun he ↦ ha.2.ne he.2)
    (hr.imp_right fun h ↦ h.resolve_right fun he ↦ hb.2.ne he.2)
  have hi : ∃ u ∈ Ioo (0 : ℝ) 1, physical (diagonal m S s) u = x := by
    apply interior_witness hd
    · right
      change m - x < S * s / s
      rw [mul_div_cancel_right₀ _ hs0.ne']
      linarith [hx.1]
    · right
      change x - m < S * s / s
      rw [mul_div_cancel_right₀ _ hs0.ne']
      linarith [hx.2]
  obtain ⟨u, hu, h2⟩ := hi
  refine (reverse_tangent hS hs0 hm hd hp hu h1 h2).trans ?_
  have H : S * (s * (tail b (1 - p) - tail a p)) = x - m := by
    simp only [physical] at h1
    linarith
  have U : S * (u ^ s - (1 - u) ^ s) = x - m := by
    simp [physical, diagonal, tail, hs0.ne'] at h2
    field_simp at h2
    linarith
  have he := mul_left_cancel₀ hS.ne' (H.trans U.symm)
  let c := coord false m S x
  have hc := coord_mem false hS hx
  have hcl : u ^ s + 1 - (1 - u) ^ s = 2 * c := by
    simp [c, coord, orient]
    field_simp
    linarith
  have hcr : coord true m S x = 1 - c := by
    simp [c, coord, orient]
    field_simp
    ring
  let t := Alias.edge (2 * c)
  have ht : 0 < t := Alias.edge_pos ⟨by unfold c; linarith [hc.1], by unfold c; linarith [hc.2]⟩
  have hD : |1 - s / a| + |1 - s / b| ≤ 2 * spread s a b := by
    unfold spread
    linarith [relative_gap ha.1 s, relative_gap hb.1 s]
  have ha0 : 0 < a := by linarith [ha.1]
  have hb0 : 0 < b := by linarith [hb.1]
  have hL := side_upper hs.1 hs.2 ha.2.le hc hp hu hcl ht (min_le_left _ _)
    (show |a - s| ≤ spread s a b from le_add_of_nonneg_right (abs_nonneg _))
    ((power_rise hs0 ha0 hb0 hp hu he).trans hD)
  have hR := side_upper hs.1 hs.2 hb.2.le (complement_mem hc) (complement_mem hp)
    (complement_mem hu) (by rw [sub_sub_cancel]; unfold c at hcl; linarith) ht
    (by change t ≤ 2 * (1 - c); rw [mul_sub, mul_one]; exact min_le_right _ _)
    (show |b - s| ≤ spread s a b from le_add_of_nonneg_left (abs_nonneg _))
    ((power_rise hs0 hb0 ha0 (complement_mem hp) (complement_mem hu)
      (by rw [sub_sub_cancel, sub_sub_cancel]; linarith)).trans (by linarith))
  rw [sub_sub_cancel, show Alias.weight (1 - coord false m S x) =
    Alias.weight c by unfold c Alias.weight; rw [sub_sub_cancel]; ring] at hR
  refine (add_le_add hL hR).trans (le_of_eq ?_)
  change _ = ((a - s) * (-log c) + (b - s) * (-log (coord true m S x))) / 2 + _
  rw [hcr]
  unfold squareDepth moment allowance t c
  ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (y : IIDSample P (Strong.law (param m S))) {w : Ω} {n : ℕ}

theorem sample_upper (hn : 0 < n) (hS : 0 < S) (hs : s ∈ Icc (1 / 2 : ℝ) 1)
    (ha : a ∈ Ico (1 / 2 : ℝ) 1) (hb : b ∈ Ico (1 / 2 : ℝ) 1)
    (hx : ∀ i, y.obs i w ∈ Ioo (m - S) (m + S))
    (hq : Positive y n w ((m, S * s), a, b)) :
    gain y S n w ((m, S * s), a, b) - gain y S n w (diagonal m S s) ≤
      (n : ℝ) * (((a - s) * empiricalMean y (depth false m S) n w +
        (b - s) * empiricalMean y (depth true m S) n w) / 2 +
        allowance s (spread s a b) (empiricalMean y (squareDepth m S) n w)
          (empiricalMean y (moment m S) n w)) := by
  have hd : Positive y n w (diagonal m S s) := fun i ↦
    (diagonal_density hS hs (coord_mem false hS (hx i))).1
  have h := Finset.sum_le_sum (s := Finset.univ) fun (i : Fin n) _ ↦
    strict_upper hS hs ha hb (hx i) (hq i)
  rw [gain, gain, Real.log_prod (fun i _ ↦ (hq i).ne'), Real.log_prod (fun i _ ↦ (hd i).ne'),
    add_sub_add_right_eq_sub, ← Finset.sum_sub_distrib]
  refine h.trans (le_of_eq ?_)
  simp only [allowance, Finset.sum_add_distrib, ← Finset.sum_div, ← Finset.mul_sum,
    sum_mean y hn (depth false m S), sum_mean y hn (depth true m S),
    sum_mean y hn (squareDepth m S), sum_mean y hn (moment m S)]
  ring

theorem square_limit (hs : 0 < S) :
    ∀ᵐ w ∂P, ∃ W, Tendsto (fun n ↦ empiricalMean y (squareDepth m S) n w) atTop (𝓝 W) := by
  filter_upwards [(unitSample y hs).empiricalMean_tendsto_ae
    (by unfold Alias.weight; fun_prop) Alias.weight_integrable] with w hw
  exact ⟨_, hw⟩

def remainderRate (s d W M : ℝ) :=
  10 * |1 - s| * |W| + 8 * (1 + √d) * (4 : ℝ) ^ exponent * d ^ ((1 : ℝ) / 4) * |M|

theorem allowance_bound (hs : s ≤ 1) (hd : 0 ≤ D) (W M : ℝ) :
    allowance s D W M ≤ (D + (1 - s) ^ 2) * remainderRate s D W M := by
  have ht := sub_nonneg.mpr hs
  have hr : (4 * D) ^ exponent = (4 : ℝ) ^ exponent * √D * D ^ ((1 : ℝ) / 4) := by
    rw [mul_rpow (by norm_num) hd, sqrt_eq_rpow, mul_assoc]
    by_cases h : D = 0
    · subst D
      norm_num [exponent]
    rw [← rpow_add (hd.lt_of_ne (Ne.symm h))]
    norm_num [exponent]
  have h1 : (1 - s + D) * √D ≤ (D + (1 - s) ^ 2) * (1+√D) := by
    nlinarith [sq_sqrt hd, sq_nonneg (1 - s-√D), mul_nonneg (sq_nonneg (1 - s)) (sqrt_nonneg D)]
  have h2 := mul_le_mul_of_nonneg_right h1
    (show 0 ≤ 8 * (4 : ℝ) ^ exponent * D ^ ((1 : ℝ) / 4) * |M| by positivity)
  have h3 := mul_le_mul_of_nonneg_left (le_abs_self W) (show 0 ≤ 10 * D * (1 - s) by positivity)
  have h4 := mul_le_mul_of_nonneg_left (le_abs_self M)
    (show 0 ≤ 8 * (1 - s + D) * (4 * D) ^ exponent by positivity)
  have h5 : 0 ≤ (1 - s) ^ 2 * (10 * (1 - s)*|W|) := by positivity
  rw [allowance, remainderRate, abs_of_nonneg ht, hr]
  rw [hr] at h4
  linarith

theorem remainder_zero {s d W M : ℕ → ℝ} {w m : ℝ}
    (hs : Tendsto s atTop (𝓝 1)) (hd : Tendsto d atTop (𝓝 0))
    (hw : Tendsto W atTop (𝓝 w)) (hm : Tendsto M atTop (𝓝 m)) :
    Tendsto (fun j ↦ remainderRate (s j) (d j) (W j) (M j)) atTop (𝓝 0) := by
  have ht := hd.rpow_const (p := (1 : ℝ) / 4) (Or.inr (by norm_num))
  have h := ((((hs.const_sub 1).abs.const_mul 10).mul hw.abs)).add
    (((((hd.sqrt.const_add 1).const_mul 8).mul_const ((4 : ℝ) ^ exponent)).mul ht).mul hm.abs)
  norm_num at h
  exact h

end Asymptotics.FKMLGlobal.Uniform
