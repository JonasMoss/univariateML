module

public import Mathlib.Analysis.SpecialFunctions.BinaryEntropy
public import Mathlib.Analysis.Convex.SpecificFunctions.Pow

@[expose] public section

namespace UnivariateML.AF3Bounds

open Real Set

private theorem entropy_bound {a b p : ℝ} (ha : 0 < a) (hb : 0 < b)
    (hp : p ∈ Icc (0 : ℝ) 1) :
    p * log a + (1-p) * log b + binEntropy p ≤ log (a+b) := by
  rcases hp.1.eq_or_lt with h | h
  · subst p
    simpa using log_le_log hb (by linarith : b ≤ a+b)
  rcases hp.2.eq_or_lt with h' | h'
  · subst p
    simpa using log_le_log ha (by linarith : a ≤ a+b)
  have hq : 0 < 1-p := sub_pos.mpr h'
  have hj := strictConcaveOn_log_Ioi.concaveOn.2
    (show a/p ∈ Ioi 0 from div_pos ha h) (show b/(1-p) ∈ Ioi 0 from div_pos hb hq)
    h.le hq.le (show p+(1-p)=1 by ring)
  simp only [smul_eq_mul] at hj
  rw [show p*(a/p)+(1-p)*(b/(1-p))=a+b by field_simp,
    log_div ha.ne' h.ne', log_div hb.ne' hq.ne'] at hj
  rw [binEntropy_eq_negMulLog_add_negMulLog_one_sub]
  simp only [negMulLog_def]
  linarith

/-- The student penalty can be bounded below using a dual weight.
The retained distance may vanish when the dual weight is zero. -/
theorem weighted_penalty {d v p : ℝ} (hv : 0 < v)
    (hd : 0 ≤ d) (hp : p ∈ Icc (0 : ℝ) 1) (hz : d = 0 → p = 0) :
    p * log (d^2/2) + binEntropy p - 2*p*log v ≤ log (1+d^2/(2*v^2)) := by
  rcases hd.eq_or_lt with he | he
  · subst d
    simp [hz rfl]
  have hD : 0 < d^2/2 := by positivity
  have hV : 0 < v^2 := by positivity
  have h := entropy_bound (div_pos hD hV) one_pos hp
  rw [log_div hD.ne' hV.ne', log_pow, log_one, mul_zero, add_zero] at h
  rw [show 1+d^2/(2*v^2)=d^2/2/v^2+1 by ring]
  linarith only [h]

/-- Dual weights with the required total mass cancel both log widths.
Here `left` assigns each retained distance to its side. -/
theorem dual_bound {n : ℕ} (hn : 0 < n) (left : Fin n → Bool)
    (d p : Fin n → ℝ) {u v : ℝ} (hu : 0 < u) (hv : 0 < v)
    (hd : ∀ i, 0 ≤ d i) (hp : ∀ i, p i ∈ Icc (0 : ℝ) 1)
    (hz : ∀ i, d i = 0 → p i = 0) (hm : ∑ i, p i = (n : ℝ)/3) :
    let w := (3 / (n : ℝ)) * ∑ i, if left i then p i else 0
    (-log (u+v) - (3/(2*(n : ℝ))) *
      (∑ i, log (1+(d i)^2/(2*(if left i then u else v)^2))) ≤
      -binEntropy w - (3/(2*(n : ℝ))) *
        (∑ i, (p i * log ((d i)^2/2) + binEntropy (p i)))) := by
  intro w
  have hN : 0 < (n : ℝ) := by exact_mod_cast hn
  let L := ∑ i, if left i then p i else 0
  have hL : 0 ≤ L := Finset.sum_nonneg fun i _ ↦ by
    split <;> first | exact (hp i).1 | exact le_rfl
  have hLm : L ≤ (n : ℝ)/3 := by
    rw [← hm]
    exact Finset.sum_le_sum fun i _ ↦ by split <;> first | exact le_rfl | exact (hp i).1
  have hw : w ∈ Icc (0 : ℝ) 1 := by
    refine ⟨mul_nonneg (by positivity) hL, ?_⟩
    change 3 / (n : ℝ) * L ≤ 1
    calc
      _ ≤ 3 / (n : ℝ) * ((n : ℝ)/3) := mul_le_mul_of_nonneg_left hLm (by positivity)
      _ = 1 := by field_simp
  have hA := entropy_bound hu hv hw
  have hB := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦
    weighted_penalty (v := if left i then u else v)
      (by split <;> assumption) (hd i) (hp i) (hz i)
  have hsum : (∑ i, 2*p i*log (if left i then u else v)) =
      2*(L*log u+((n : ℝ)/3-L)*log v) := by
    have hsplit : (∑ i, (p i - (if left i then p i else 0))) = (n : ℝ)/3-L := by
      rw [Finset.sum_sub_distrib, hm]
    change _ = 2*((∑ i, if left i then p i else 0)*log u+((n : ℝ)/3-L)*log v)
    rw [← hsplit, Finset.sum_mul, Finset.sum_mul, ← Finset.sum_add_distrib,
      Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro i _
    cases h : left i <;> simp [h] <;> ring
  rw [Finset.sum_sub_distrib, hsum] at hB
  have hC := mul_le_mul_of_nonneg_left hB (show 0 ≤ 3/(2*(n : ℝ)) by positivity)
  have hcancel : 3/(2*(n : ℝ)) * (2*(L*log u+((n : ℝ)/3-L)*log v)) =
      w*log u+(1-w)*log v := by
    change _ = (3 / (n : ℝ) * L)*log u+(1-3 / (n : ℝ) * L)*log v
    field_simp
  rw [mul_sub, hcancel] at hC
  linarith

/-- The cubic-root profile bounds the normal loss at a fixed total width.
The variables `a,b` are the nonnegative cube roots of the two mean squares. -/
theorem normal_split {a b u v : ℝ} (ha : 0 ≤ a) (hb : 0 ≤ b)
    (hu : 0 < u) (hv : 0 < v) :
    (a+b)^3/(u+v)^2 ≤ a^3/u^2+b^3/v^2 := by
  have hT := add_pos hu hv
  have h := (convexOn_rpow (show (1 : ℝ) ≤ 3 by norm_num)).2
    (show a/u ∈ Ici (0 : ℝ) from div_nonneg ha hu.le)
    (show b/v ∈ Ici (0 : ℝ) from div_nonneg hb hv.le)
    (div_nonneg hu.le hT.le) (div_nonneg hv.le hT.le)
    (show u/(u+v)+v/(u+v)=1 by rw [← add_div, div_self hT.ne'])
  simp only [smul_eq_mul, show (3 : ℝ) = (3 : ℕ) by norm_num, rpow_natCast] at h
  rw [show u/(u+v)*(a/u)+v/(u+v)*(b/v)=(a+b)/(u+v) by
    field_simp [hu.ne', hv.ne', hT.ne'] <;> ring] at h
  have h' := mul_le_mul_of_nonneg_left h hT.le
  convert h' using 1 <;> field_simp [hu.ne',hv.ne',hT.ne'] <;> ring

/-- Profiling the total width after the split bound. The peak term is
`-log T` and `Q` is the cube of the sum of the two cube roots. -/
theorem normal_width {Q T : ℝ} (hQ : 0 < Q) (hT : 0 < T) :
    -log T - Q/(2*T^2) ≤ -log Q/2-1/2 := by
  have hs : 0 < T^2 := by positivity
  have h := log_le_sub_one_of_pos (div_pos hQ hs)
  rw [log_div hQ.ne' hs.ne', log_pow] at h
  linarith only [h, show Q/(2*T^2)=Q/T^2/2 by ring]

/-- If the larger standardized residual covers the gap in total-width
units, every positive-width two-level fit pays strictly more than assigning
that gap only to the minority level. -/
theorem two_level_penalty {u v a b d h k : ℝ} (hu : 0 < u) (hv : 0 < v)
    (ha : 0 ≤ a) (hb : 0 ≤ b) (hd : 0 < d) (hh : 0 < h) (hk : 0 < k)
    (hgap : d ≤ u*a+v*b) {f : ℝ → ℝ}
    (hf : StrictMonoOn f (Ici 0)) (h0 : f 0 = 0) :
    min h k * f (d/(u+v)) < h*f a+k*f b := by
  have ht : 0 < d/(u+v) := div_pos hd (add_pos hu hv)
  have hfa : 0 ≤ f a := h0 ▸ hf.monotoneOn (le_refl 0) ha ha
  have hfb : 0 ≤ f b := h0 ▸ hf.monotoneOn (le_refl 0) hb hb
  have hft : 0 ≤ f (d/(u+v)) := h0 ▸ hf.monotoneOn (le_refl 0) ht.le ht.le
  by_cases hA : d/(u+v) < a
  · exact ((mul_le_mul_of_nonneg_right (min_le_left h k) hft).trans_lt
      (mul_lt_mul_of_pos_left (hf ht.le ha hA) hh)).trans_le
      (le_add_of_nonneg_right (mul_nonneg hk.le hfb))
  by_cases hB : d/(u+v) < b
  · exact ((mul_le_mul_of_nonneg_right (min_le_right h k) hft).trans_lt
      (mul_lt_mul_of_pos_left (hf ht.le hb hB) hk)).trans_le
      (le_add_of_nonneg_left (mul_nonneg hh.le hfa))
  have he : (u+v)*(d/(u+v))=d := by field_simp [(add_pos hu hv).ne']
  have hA' : a = d/(u+v) := by
    refine (le_of_not_gt hA).antisymm (le_of_not_gt fun h ↦ ?_)
    have hl := mul_lt_mul_of_pos_left h hu
    have hr := mul_le_mul_of_nonneg_left (le_of_not_gt hB) hv.le
    nlinarith only [hgap, he, hl, hr]
  have hB' : b = d/(u+v) := by
    refine (le_of_not_gt hB).antisymm (le_of_not_gt fun h ↦ ?_)
    have hl := congrArg (u * ·) hA'
    have hr := mul_lt_mul_of_pos_left h hv
    nlinarith only [hgap, he, hl, hr]
  rw [hA',hB',← add_mul]
  apply mul_lt_mul_of_pos_right
  · linarith [min_le_left h k]
  · rw [← h0]
    exact hf (le_refl 0) ht.le ht

/-- Exact optimization of the squared denominator width in a two-level
Student half profile. The parameter `r` is the positive width-score root. -/
theorem student_width {r u : ℝ} (hr : 0 < r) (hu : 0 < u) :
    r*log u-(r+1)*log (1+u) ≤ r*log r-(r+1)*log (1+r) := by
  have hR := add_pos hr one_pos
  have hU := add_pos hu one_pos
  let w := r/(r+1)
  have hw : w ∈ Icc (0 : ℝ) 1 :=
    ⟨div_nonneg hr.le hR.le, (div_le_one hR).mpr (by linarith)⟩
  have hw' : 1-w = 1/(r+1) := by dsimp [w]; field_simp <;> ring
  have h := entropy_bound hu one_pos hw
  have hwlog : log w=log r-log (r+1) := log_div hr.ne' hR.ne'
  rw [log_one,mul_zero,add_zero,add_comm u 1,binEntropy_eq_negMulLog_add_negMulLog_one_sub,
    hw', negMulLog_def] at h
  dsimp only at h
  rw [hwlog,log_div one_ne_zero hR.ne',log_one] at h
  have hw₁ : (r+1)*w=r := by dsimp [w]; field_simp
  have hw₂ : (r+1)*(1/(r+1))=1 := by field_simp
  have hh := mul_le_mul_of_nonneg_left h hR.le
  have he : (r+1)*(w*log u+(-w*(log r-log (r+1)) +
      -(1/(r+1))*(0-log (r+1)))) =
      r*log u-r*log r+(r+1)*log (r+1) := by
    linear_combination (log u-log r+log (r+1))*hw₁ + log (r+1)*hw₂
  rw [he] at hh
  rw [add_comm (1 : ℝ) r]
  rw [add_comm (1 : ℝ) u] at hh ⊢
  linarith only [hh]

/-- At the critical width exponent the finite half height is strictly
below its collapse height. -/
theorem student_width_critical {u : ℝ} (hu : 0 < u) :
    -log (1+u) < 0 := by
  exact neg_neg_of_pos (log_pos (by linarith))

/-- On a finite shape cell, this is the common lower bound for the
Student penalty at a fixed squared standardized residual. -/
theorem student_shape_penalty {a q b z : ℝ} (ha : 0 < a) (haq : a ≤ q)
    (hqb : q ≤ b) (hz : 0 ≤ z) :
    a*(1+1/b)/2 * log (1+z/a) ≤ (q+1)/2 * log (1+z/q) := by
  have hq := ha.trans_le haq
  have hb := hq.trans_le hqb
  have ha' : 0 < 1+z/a := by positivity
  have hj := strictConcaveOn_log_Ioi.concaveOn.2 (show 1+z/a ∈ Ioi 0 from ha')
    (show (1 : ℝ) ∈ Ioi 0 from one_pos) (div_nonneg ha.le hq.le)
    (sub_nonneg.mpr ((div_le_one hq).mpr haq)) (by ring : a/q+(1-a/q)=1)
  simp only [smul_eq_mul, log_one, mul_zero, add_zero, mul_one] at hj
  rw [show a/q*(1+z/a)+(1-a/q)=1+z/q by field_simp [ha.ne'] <;> ring] at hj
  have h₁ := mul_le_mul_of_nonneg_left hj hq.le
  have h₀ := log_nonneg (show 1 ≤ 1+z/a by linarith [div_nonneg hz ha.le])
  have h₂ := one_div_le_one_div_of_le hq hqb
  have h₃ : a * log (1+z/a) ≤ q * log (1+z/q) := by
    convert h₁ using 1
    field_simp
  have h₄ := mul_le_mul_of_nonneg_left h₃ (show 0 ≤ (1+1/b)/2 by positivity)
  have h₅ := mul_le_mul_of_nonneg_right
    (show (1+1/b)/2 ≤ (1+1/q)/2 by linarith)
    (mul_nonneg hq.le (log_nonneg (show 1 ≤ 1+z/q by linarith [div_nonneg hz hq.le])))
  have h₆ := h₄.trans h₅
  convert h₆ using 1 <;> field_simp [ha.ne',hq.ne',hb.ne'] <;> ring

/-- The unbounded terminal shape cell replaces the multiplier
`1+1/b` by one. -/
theorem student_terminal_penalty {a q z : ℝ} (ha : 0 < a) (haq : a ≤ q)
    (hz : 0 ≤ z) :
    a/2 * log (1+z/a) ≤ (q+1)/2 * log (1+z/q) := by
  have hq := ha.trans_le haq
  have h := student_shape_penalty ha haq (le_refl q) hz
  have hB : a/2 ≤ a*(1+1/q)/2 := by
    linarith [mul_nonneg ha.le (one_div_nonneg.mpr hq.le)]
  exact (mul_le_mul_of_nonneg_right hB (log_nonneg (by
    linarith [div_nonneg hz ha.le]))).trans h

end UnivariateML.AF3Bounds
end
