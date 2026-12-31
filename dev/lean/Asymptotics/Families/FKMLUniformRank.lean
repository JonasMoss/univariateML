module

public import Asymptotics.Families.FKMLUniformMotion
public import Asymptotics.Families.TukeyAliasSpatial
import all Asymptotics.Families.FKMLUniformSlice
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Rank changes for the moving FKML trial

## Deviations
The center is held and the limiting spacings are strictly positive.
The bounds concern spatial changes relative to the common - shape trial.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.Threshold
namespace Asymptotics.FKMLGlobal.Uniform
open TukeyLambdaRegular

variable {a b s p u S m x : ℝ}

private theorem tail_gap (hs : 0 < s) (ha : s ≤ a) (hp : p ∈ Ioo (0 : ℝ) 1) :
    0 ≤ 1 - p ^ s - s * tail a p ∧ 1 - p ^ s - s * tail a p ≤ 1 - s / a := by
  have ha0 := hs.trans_le ha
  have hh := rpow_one_add_le_one_add_mul_self
    (s := p ^ a - 1) (by linarith [rpow_pos_of_pos hp.1 a])
    (div_pos hs ha0).le ((div_le_one ha0).mpr ha)
  rw [add_sub_cancel, ← rpow_mul hp.1.le, mul_div_cancel₀ _ ha0.ne'] at hh
  rw [tail, ite_eq_right ha0.ne']
  constructor
  · rw [← mul_div_assoc, mul_div_right_comm]
    linarith
  · have h := rpow_le_rpow_of_exponent_ge hp.1 hp.2.le ha
    field_simp
    nlinarith [mul_le_mul_of_nonneg_left h hs.le,
      mul_le_mul_of_nonneg_right ha (rpow_pos_of_pos hp.1 s).le]

private theorem complement_mem (hp : p ∈ Ioo (0 : ℝ) 1) : 1 - p ∈ Ioo (0 : ℝ) 1 :=
  ⟨sub_pos.mpr hp.2, sub_lt_self _ hp.1⟩

/-- The own endpoint movement alone bounds a downward change in powered rank. -/
theorem power_drop (hs : 0 < s) (ha : s ≤ a) (hb : s ≤ b)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1)
    (he : s * (tail b (1 - p) - tail a p) = u ^ s - (1 - u) ^ s) :
    u ^ s - p ^ s ≤ 1 - s / a := by
  rcases le_total u p with h|h
  · exact (sub_nonpos.mpr (rpow_le_rpow hu.1.le h hs.le)).trans
      (sub_nonneg.mpr ((div_le_one (hs.trans_le ha)).mpr ha))
  have h1 := (tail_gap hs ha hp).2
  have h2 := (tail_gap hs hb (complement_mem hp)).1
  have h3 := rpow_le_rpow (complement_mem hu).1.le (sub_le_sub_left h 1) hs.le
  linarith

theorem power_floor (hs : 0 < s) (ha : s ≤ a) (hb : s ≤ b) (hb1 : b ≤ 1)
    (hp : p ∈ Ioo (0 : ℝ) 1) :
    s / a + s * (tail b (1 - p) - tail a p) ≤ 2 * p ^ s := by
  have ha0 := hs.trans_le ha
  have hb0 := hs.trans_le hb
  have h1 := rpow_le_rpow_of_exponent_ge hp.1 hp.2.le ha
  have h2 : 1 - p ≤ (1 - p) ^ b := by
    simpa using rpow_le_rpow_of_exponent_ge (complement_mem hp).1
      (complement_mem hp).2.le hb1
  have h3 : p ≤ p ^ s := by simpa using rpow_le_rpow_of_exponent_ge hp.1 hp.2.le (hb.trans hb1)
  have h4 := mul_le_of_le_one_left (rpow_pos_of_pos hp.1 a).le ((div_le_one ha0).mpr ha)
  have h5 := mul_le_of_le_one_left (sub_nonneg.mpr
    (rpow_le_one (complement_mem hp).1.le (complement_mem hp).2.le hb0.le))
    ((div_le_one hb0).mpr hb)
  rw [tail, tail, ite_eq_right ha0.ne', ite_eq_right hb0.ne']
  rw [show s / a + s * ((1 - (1 - p) ^ b) / b - (1 - p ^ a) / a) =
    s / b * (1 - (1 - p) ^ b) + s / a * p ^ a by ring]
  linarith

def exponent : ℝ := 3 / 4

private theorem log_drop {P U t D C : ℝ}
    (ht : 0 < t) (hd : 0 < D) (hc : 1 ≤ C)
    (hp : 0 < P) (hu : U ≤ 1) (hl : t ≤ 2 * U)
    (hf : 1 ≤ C * P) (hg : U - P ≤ D) :
    log U - log P ≤ (1 + log C) * (4 * D) ^ exponent * t ^ (-exponent) := by
  have hu0 : 0 < U := by linarith
  have hc0 : 0 < C := by linarith
  have hlc := log_nonneg hc
  rw [rpow_neg ht.le, mul_assoc, ← div_eq_mul_inv, ← div_rpow (by positivity) ht.le]
  rcases le_total t (4 * D) with h|h
  · have h1 := log_nonneg hf
    rw [log_mul hc0.ne' hp.ne'] at h1
    have h2 := one_le_rpow (one_le_div ht |>.mpr h) (show 0 ≤ exponent by norm_num [exponent])
    exact le_trans (by linarith [log_nonpos hu0.le hu] : log U - log P ≤ 1 + log C)
      (le_mul_of_one_le_right (by linarith) h2)
  · have h1 := log_le_sub_one_of_pos (div_pos hu0 hp)
    rw [log_div hu0.ne' hp.ne'] at h1
    have h2 : U / P - 1 ≤ 4 * D / t := by
      rw [div_sub_one hp.ne', div_le_div_iff₀ hp ht]
      nlinarith [mul_le_mul_of_nonneg_right hg ht.le,
        mul_le_mul_of_nonneg_left (show t ≤ 4 * P by linarith) hd.le]
    have h3 : 4 * D / t ≤ (4 * D / t) ^ exponent := by
      simpa using rpow_le_rpow_of_exponent_ge (by positivity : 0 < 4 * D / t)
        ((div_le_one ht).mpr h) (show exponent ≤ 1 by norm_num [exponent])
    exact (h1.trans (h2.trans h3)).trans
      (le_mul_of_one_le_left (by positivity) (by linarith))

def lossFactor (S K n : ℝ) := 2 * (1 + log (2 * S * n ^ 2)) * (4 * (K / n)) ^ exponent

theorem rank_penalty {K n t : ℝ} (hS : 0 < S) (hK : 0 < K) (hn : 0 < n)
    (hc : 1 ≤ 2 * S * n ^ 2) (ht : 0 < t) (hs : 1 / 2 ≤ s) (ha : s ≤ a) (hb : s ≤ b)
    (hb1 : b ≤ 1) (hp : p ∈ Ioo (0 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1)
    (he : s * (tail b (1 - p) - tail a p) = u ^ s - (1 - u) ^ s)
    (hd : 1 - s / a ≤ K / n) (hl : t ≤ 2 * u ^ s)
    (hf : 1 / n / n ≤ S * (s / a + s * (tail b (1 - p) - tail a p))) :
    log u - log p ≤ lossFactor S K n * t ^ (-exponent) := by
  have hs0 : 0 < s := by linarith
  have hfloor : 1 ≤ 2 * S * n ^ 2 * p ^ s := by
    have h := hf.trans (mul_le_mul_of_nonneg_left (power_floor hs0 ha hb hb1 hp) hS.le)
    rw [div_le_iff₀ hn, div_le_iff₀ hn] at h
    linarith
  have h := log_drop ht (div_pos hK hn) hc (rpow_pos_of_pos hp.1 s)
    (rpow_le_one hu.1.le hu.2.le hs0.le) hl hfloor ((power_drop hs0 ha hb hp hu he).trans hd)
  rw [log_rpow hp.1, log_rpow hu.1] at h
  have h0 := log_nonneg hc
  have h1 : 0 ≤ (1 + log (2 * S * n ^ 2)) * (4 * (K / n)) ^ exponent * t ^ (-exponent) := by
    positivity
  unfold lossFactor
  nlinarith [mul_le_mul_of_nonneg_right hs h1]

def cap (S n s : ℝ) := exp (2 * (1 - s) * log (2 * S * n ^ 2))

private theorem side_control {K n t c : ℝ} (hS : 0 < S) (hK : 0 < K) (hn : 0 < n)
    (hc : 1 ≤ 2 * S * n ^ 2) (ht : 0 < t) (hs : 1 / 2 ≤ s) (ha : s ≤ a) (hb : s ≤ b)
    (ha1 : a ≤ 1) (hb1 : b ≤ 1) (hp : p ∈ Ioo (0 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1)
    (he : s * (tail b (1 - p) - tail a p) = u ^ s - (1 - u) ^ s)
    (hd : 1 - s / a ≤ K / n) (hl : t ≤ 2 * c)
    (hf : 1 / n / n ≤ S * (s / a + s * (tail b (1 - p) - tail a p)))
    (hx : 2 * c = 1 + (u ^ s - (1 - u) ^ s)) :
    1 ≤ p ^ (a - 1) ∧ p ^ (a - 1) ≤ cap S n s ∧
    (a - s) * max (-log c + log s) 0 -
      p ^ (a - 1) * ((1 - s) * (lossFactor S K n * t ^ (-exponent))) ≤
      p ^ (a - 1) * rankChange a s p u := by
  have hs0 : 0 < s := by linarith
  have ha0 := hs0.trans_le ha
  have hb0 := hs0.trans_le hb
  have hs1 := ha.trans ha1
  have hc' : c ≤ u ^ s := by
    have hu1 : u ≤ u ^ s := by simpa using rpow_le_rpow_of_exponent_ge hu.1 hu.2.le hs1
    have hu2 : 1 - u ≤ (1 - u) ^ s := by
      simpa using rpow_le_rpow_of_exponent_ge (complement_mem hu).1 (complement_mem hu).2.le hs1
    linarith
  have hlog := rank_penalty hS hK hn hc ht hs ha hb hb1 hp hu he hd
    (hl.trans (by linarith)) hf
  have hfloor : 1 ≤ 2 * S * n ^ 2 * p ^ s := by
    have h := hf.trans (mul_le_mul_of_nonneg_left (power_floor hs0 ha hb hb1 hp) hS.le)
    rw [div_le_iff₀ hn, div_le_iff₀ hn] at h
    linarith
  have hln := log_nonneg hfloor
  rw [log_mul (by positivity) (rpow_pos_of_pos hp.1 _).ne', log_rpow hp.1] at hln
  have hneg := log_nonpos hp.1.le hp.2.le
  have hw : 1 ≤ p ^ (a - 1) := by
    simpa using rpow_le_rpow_of_exponent_ge hp.1 hp.2.le (sub_nonpos.mpr ha1)
  refine ⟨hw, ?_, ?_⟩
  · rw [cap, rpow_def_of_pos hp.1, exp_le_exp]
    have h : -log p ≤ 2 * log (2 * S * n ^ 2) := by nlinarith
    nlinarith [mul_le_mul_of_nonneg_left h (sub_nonneg.mpr hs1),
      mul_le_mul_of_nonpos_left ha hneg]
  have hpc : s * p ≤ c := by
    have h1 := rpow_one_add_le_one_add_mul_self (s := -p) (by linarith [hp.2]) hb0.le hb1
    rw [← sub_eq_add_neg] at h1
    have h2 : p ≤ p ^ a := by simpa using rpow_le_rpow_of_exponent_ge hp.1 hp.2.le ha1
    have h3 : p ≤ tail b (1 - p) := by
      rw [tail, ite_eq_right hb0.ne', le_div_iff₀ hb0]
      linarith
    have h4 : p ≤ 1 / a - tail a p := by
      rw [tail, ite_eq_right ha0.ne', ← sub_div, le_div_iff₀ ha0]
      nlinarith [hp.1]
    have h5 : s / a ≤ 1 := (div_le_one ha0).mpr ha
    rw [← he] at hx
    rw [show s / a = s * (1 / a) by ring] at h5
    nlinarith
  have hpl := log_le_log (mul_pos hs0 hp.1) hpc
  rw [log_mul hs0.ne' hp.1.ne'] at hpl
  have hA := mul_le_mul_of_nonneg_left
    (show max (-log c + log s) 0 ≤ -log p from max_le (by linarith) (by linarith))
    (sub_nonneg.mpr ha)
  have hB := le_mul_of_one_le_left (mul_nonneg (sub_nonneg.mpr ha) (neg_nonneg.mpr hneg)) hw
  have hC := mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left hlog
    (sub_nonneg.mpr hs1)) (rpow_pos_of_pos hp.1 (a - 1)).le
  unfold rankChange
  linarith

def moment (m S x : ℝ) := Alias.edge (2 * coord false m S x) ^ (-exponent)

private theorem combine {l r A B L R C E : ℝ} (hl : 1 ≤ l) (hr : 1 ≤ r)
    (hl' : l ≤ C) (hr' : r ≤ C) (hA : 0 ≤ A) (hB : 0 ≤ B)
    (hL : A - l * E ≤ l * L) (hR : B - r * E ≤ r * R) :
    (A + B) / (2 * C) - E ≤ (l * L + r * R) / (l + r) := by
  rw [sub_le_iff_le_add]
  refine (div_le_div_of_nonneg_left (add_nonneg hA hB)
    (show 0 < l + r by linarith) (show l + r ≤ 2 * C by linarith)).trans ?_
  rw [← sub_le_iff_le_add, le_div_iff₀ (by linarith : 0 < l + r), sub_mul,
    div_mul_cancel₀ _ (by linarith : l + r ≠ 0)]
  linarith

theorem paired_bound {K n : ℝ} (hS : 0 < S) (hK : 0 < K) (hn : 0 < n)
    (hc : 1 ≤ 2 * S * n ^ 2) (hs : 1 / 2 ≤ s) (ha : s ≤ a) (hb : s ≤ b)
    (ha1 : a ≤ 1) (hb1 : b ≤ 1) (hp : p ∈ Ioo (0 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1)
    (hd : 1 - s / a ≤ K / n) (hd' : 1 - s / b ≤ K / n)
    (hf : 1 / n / n ≤ S * (s / a) + (x - m)) (hf' : 1 / n / n ≤ S * (s / b) + (m - x))
    (hx : x ∈ Ioo (m - S) (m + S))
    (h1 : physical ((m, S * s), a, b) p = x) (h2 : physical (diagonal m S s) u = x) :
    ((a - s) * (depth false m S x + log s) + (b - s) * (depth true m S x + log s)) /
      (2 * cap S n s) - (1 - s) * (lossFactor S K n * moment m S x) ≤
        rankBound ((m, S * s), a, b) s p u := by
  have hs0 : 0 < s := by linarith
  have H : S * (s * (tail b (1 - p) - tail a p)) = x - m := by
    simp only [physical] at h1
    linarith
  have U : S * (u ^ s - (1 - u) ^ s) = x - m := by
    simp [physical, diagonal, tail, hs0.ne'] at h2
    field_simp at h2
    linarith
  have he := mul_left_cancel₀ hS.ne' (H.trans U.symm)
  have hc0 := coord_mem false hS hx
  let t := Alias.edge (2 * coord false m S x)
  have ht : 0 < t := Alias.edge_pos ⟨by linarith [hc0.1], by linarith [hc0.2]⟩
  have hcl : 2 * coord false m S x = 1 + (u ^ s - (1 - u) ^ s) := by
    simp [coord, orient]
    field_simp
    linarith
  have hcr : 2 * coord true m S x = 2 - 2 * coord false m S x := by
    simp [coord, orient]
    field_simp
    ring
  have hl := side_control hS hK hn hc ht hs ha hb ha1 hb1 hp hu he hd
    (show t ≤ 2 * coord false m S x from min_le_left _ _) (by rw [mul_add, H]; exact hf) hcl
  have hr := side_control hS hK hn hc ht hs hb ha hb1 ha1 (complement_mem hp)
    (complement_mem hu) (by rw [sub_sub_cancel, sub_sub_cancel]; linarith) hd'
    (show t ≤ 2 * coord true m S x by rw [hcr]; exact min_le_right _ _)
    (by rw [sub_sub_cancel]; linarith)
    (by rw [sub_sub_cancel, hcr, hcl]; ring)
  have h := combine hl.1 hr.1 hl.2.1 hr.2.1
    (mul_nonneg (sub_nonneg.mpr ha) (le_max_right _ _))
    (mul_nonneg (sub_nonneg.mpr hb) (le_max_right _ _)) hl.2.2 hr.2.2
  refine le_trans ?_ h
  exact sub_le_sub (div_le_div_of_nonneg_right (add_le_add
    (mul_le_mul_of_nonneg_left (le_max_left _ _) (sub_nonneg.mpr ha))
    (mul_le_mul_of_nonneg_left (le_max_left _ _) (sub_nonneg.mpr hb)))
    (by unfold cap; positivity)) (le_refl _)

end Asymptotics.FKMLGlobal.Uniform
