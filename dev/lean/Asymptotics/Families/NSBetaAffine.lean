module

public import Asymptotics.Families.NSBetaAffineBasic

set_option linter.style.header false

/-!
# Global selection for a beta interval with two free endpoints

In inverse affine coordinates the logarithms of reciprocal width and
the two standardized distances have a common Jensen inequality. The
first two coordinates determine the interval, giving a strict inequality
for any two distinct feasible intervals. A segment in endpoint coordinates
traverses the same segment in inverse affine coordinates with weights
proportional to the original weights times the interval widths.

## Deviations

Both shapes are held above one. The result assumes that a strictly
feasible maximum on a set lies in its interior. The sample is nonempty
and no separate nonconstancy assumption is needed for this implication.
-/

public section
open Set Filter Topology Real
namespace Asymptotics.NSBetaBoth
open NSBetaJoint
local notation "F" => EuclideanSpace ℝ (Fin 2)

private theorem mix_log {r s A B d e D : ℝ}
    (hA : 0 < A) (hB : 0 < B) (hab : A + B = 1)
    (hd : 0 < d) (he : 0 < e) (hD : 0 < D) (hr : A * D = r * d) (hs : B * D = s * e)
    {x y z : ℝ} (hx : 0 < x) (hy : 0 < y) (hz : z = r * x + s * y) :
    A * log (x / d) + B * log (y / e) ≤ log (z / D) ∧
    (x / d ≠ y / e → A * log (x / d) + B * log (y / e) < log (z / D)) := by
  have h : A * (x / d) + B * (y / e) = z / D := by
    rw [eq_div_iff hD.ne', add_mul, mul_right_comm A, mul_right_comm B, hr, hs, hz]
    field_simp
  have h1 : x / d ∈ Ioi (0 : ℝ) := div_pos hx hd
  have h2 : y / e ∈ Ioi (0 : ℝ) := div_pos hy he
  rw [← h]
  refine ⟨strictConcaveOn_log_Ioi.concaveOn.2 h1 h2 hA.le hB.le hab, ?_⟩
  exact fun hne ↦ strictConcaveOn_log_Ioi.2 h1 h2 hne hA hB hab

private noncomputable def width (m : F) := m 1 - m 0
private noncomputable def term (a b x : ℝ) (m : F) :=
  kernel x !₂[m 0, m 1, a, b]

private theorem term_eq {m : F} (a b x : ℝ) (hm : m 0 < x ∧ x < m 1) :
    term a b x m = -UnivariateML.Beta.logBeta (a,b) + log (1 / width m) +
      (a - 1) * log ((x - m 0) / width m) + (b - 1) * log ((m 1 - x) / width m) := by
  have h : 0 < width m := sub_pos.mpr (hm.1.trans hm.2)
  rw [log_div one_ne_zero h.ne', log_one, log_div (sub_pos.mpr hm.1).ne' h.ne',
    log_div (sub_pos.mpr hm.2).ne' h.ne']
  simp only [term, kernel, width]
  change -UnivariateML.Beta.logBeta (a,b) - (a + b - 1) * log (m 1 - m 0) +
    (a - 1) * log (x - m 0) + (b - 1) * log (m 1 - x) = _
  ring

private theorem standardized_ne {m z : F} (hne : z ≠ m)
    (hm : 0 < width m) {x : ℝ} :
    1 / width m ≠ 1 / width z ∨ (x - m 0) / width m ≠ (x - z 0) / width z := by
  by_contra! h
  have hw : width m = width z := by simpa only [one_div, inv_inj] using h.1
  have h0 := h.2
  rw [← hw, div_left_inj₀ hm.ne'] at h0
  unfold width at hw
  apply hne
  ext i
  fin_cases i
  · change z 0 = m 0
    linarith
  · change z 1 = m 1
    linarith

private theorem term_strict {a b : ℝ} (ha : 1 < a) (hb : 1 < b)
    {r s A B : ℝ} (hrs : r + s = 1)
    (hA : 0 < A) (hB : 0 < B) (hab : A + B = 1)
    {m z w : F} (hw : w = r • m + s • z)
    (hr : A * width w = r * width m) (hs : B * width w = s * width z)
    {x : ℝ} (hm : m 0 < x ∧ x < m 1) (hz : z 0 < x ∧ x < z 1)
    (hf : w 0 < x ∧ x < w 1) (hne : z ≠ m) :
    A * term a b x m + B * term a b x z < term a b x w := by
  have hd : 0 < width m := sub_pos.mpr (hm.1.trans hm.2)
  have he : 0 < width z := sub_pos.mpr (hz.1.trans hz.2)
  have hD : 0 < width w := sub_pos.mpr (hf.1.trans hf.2)
  have h0 := mix_log hA hB hab hd he hD hr hs one_pos one_pos
    (show (1 : ℝ) = r * 1 + s * 1 by linarith)
  have h1 := mix_log hA hB hab hd he hD hr hs (sub_pos.mpr hm.1) (sub_pos.mpr hz.1)
    (show x - w 0 = r * (x - m 0) + s * (x - z 0) by
      rw [hw, PiLp.add_apply, PiLp.smul_apply, PiLp.smul_apply, smul_eq_mul, smul_eq_mul]
      linear_combination -x * hrs)
  have h2 := mix_log hA hB hab hd he hD hr hs (sub_pos.mpr hm.2) (sub_pos.mpr hz.2)
    (show w 1 - x = r * (m 1 - x) + s * (z 1 - x) by
      rw [hw, PiLp.add_apply, PiLp.smul_apply, PiLp.smul_apply, smul_eq_mul, smul_eq_mul]
      linear_combination x * hrs)
  have h3 := mul_le_mul_of_nonneg_left h2.1 (sub_pos.mpr hb).le
  have h4 := congrArg (fun c ↦ c * UnivariateML.Beta.logBeta (a,b)) hab
  rw [term_eq a b x hm, term_eq a b x hz, term_eq a b x hf]
  rcases standardized_ne (x := x) hne hd with h | h
  · linarith only [h4, h0.2 h, mul_le_mul_of_nonneg_left h1.1 (sub_pos.mpr ha).le, h3]
  · linarith only [h4, h0.1, mul_lt_mul_of_pos_left (h1.2 h) (sub_pos.mpr ha), h3]

private theorem between {r s : ℝ} (hr : 0 < r) (hs : 0 < s) (hrs : r + s = 1)
    {m z : F} {x : ℝ} (hm : m 0 < x ∧ x < m 1) (hz : z 0 < x ∧ x < z 1) :
    (r • m + s • z) 0 < x ∧ x < (r • m + s • z) 1 := by
  simp only [PiLp.add_apply, PiLp.smul_apply, smul_eq_mul]
  have eq : r*x + s*x = x := by rw [← add_mul, hrs, one_mul]
  constructor
  · exact (add_lt_add (mul_lt_mul_of_pos_left hm.1 hr) (mul_lt_mul_of_pos_left hz.1 hs)).trans_eq eq
  · exact eq.symm.trans_lt (add_lt_add (mul_lt_mul_of_pos_left hm.2 hr)
      (mul_lt_mul_of_pos_left hz.2 hs))

private theorem better_between {a b : ℝ} (ha : 1 < a) (hb : 1 < b)
    {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) {m z : F}
    (hm : ∀ i, m 0 < sigmoid (y i) ∧ sigmoid (y i) < m 1)
    (hz : ∀ i, z 0 < sigmoid (y i) ∧ sigmoid (y i) < z 1) (hne : z ≠ m)
    (h : (∑ i, criterion a b (y i) m) ≤ ∑ i, criterion a b (y i) z)
    {r s : ℝ} (hr : 0 < r) (hs : 0 < s) (hrs : r + s = 1) :
    (∑ i, criterion a b (y i) m) < ∑ i, criterion a b (y i) (r • m + s • z) := by
  let w := r • m + s • z
  have hf (i) : w 0 < sigmoid (y i) ∧ sigmoid (y i) < w 1 :=
    between hr hs hrs (hm i) (hz i)
  let i : Fin n := ⟨0,hn⟩
  have hd : 0 < width m := sub_pos.mpr ((hm i).1.trans (hm i).2)
  have he : 0 < width z := sub_pos.mpr ((hz i).1.trans (hz i).2)
  have hD : 0 < width w := sub_pos.mpr ((hf i).1.trans (hf i).2)
  let A := r * width m / width w
  let B := s * width z / width w
  have hA : 0 < A := div_pos (mul_pos hr hd) hD
  have hB : 0 < B := div_pos (mul_pos hs he) hD
  have hab : A + B = 1 := by
    rw [show A + B = _ from (add_div (r * width m) (s * width z) (width w)).symm,
      div_eq_iff hD.ne', one_mul]
    simp only [width, w, PiLp.add_apply, PiLp.smul_apply, smul_eq_mul]
    ring
  have hlt := Finset.sum_lt_sum_of_nonempty
    (show (Finset.univ : Finset (Fin n)).Nonempty from ⟨i,Finset.mem_univ _⟩)
    (fun j _ ↦ term_strict ha hb hrs hA hB hab (show w = _ from rfl)
      (div_mul_cancel₀ _ hD.ne') (div_mul_cancel₀ _ hD.ne') (hm j) (hz j) (hf j) hne)
  rw [Finset.sum_add_distrib, ← Finset.mul_sum, ← Finset.mul_sum] at hlt
  rw [sum_eq, sum_eq, ite_eq_left hm, ite_eq_left hz, EReal.coe_le_coe_iff] at h
  rw [sum_eq, sum_eq, ite_eq_left hm, ite_eq_left hf, EReal.coe_lt_coe_iff]
  exact lt_of_eq_of_lt (by unfold term; rw [← add_mul, hab, one_mul]) <|
    lt_of_le_of_lt (add_le_add le_rfl (mul_le_mul_of_nonneg_left h hB.le)) hlt

/-- Any feasible interior optimum is the unique global optimum.
The competing pair may even cross or touch observations. -/
theorem global_strict_superunit {a b : ℝ} (ha : 1 < a) (hb : 1 < b)
    {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) {K : Set F} {m : F}
    (hint : m ∈ interior K)
    (hf : ∀ i, m 0 < sigmoid (y i) ∧ sigmoid (y i) < m 1)
    (hm : IsMaxOn (fun z ↦ ∑ i, criterion a b (y i) z) K m)
    (z : F) (hne : z ≠ m) :
    (∑ i, criterion a b (y i) z) < ∑ i, criterion a b (y i) m := by
  by_cases hz : ∀ i, z 0 < sigmoid (y i) ∧ sigmoid (y i) < z 1
  · let q (s : ℝ) := (1 - s) • m + s • z
    have hq : Continuous q := by unfold q; fun_prop
    have hr : ∀ᶠ s in 𝓝[>] (0:ℝ), q s ∈ K :=
      (hq.continuousWithinAt (x := 0)).eventually
        (by simpa [q] using mem_interior_iff_mem_nhds.mp hint)
    obtain ⟨s,hK,h0,h1⟩ := (hr.and (Ioo_mem_nhdsGT zero_lt_one)).exists
    apply lt_of_not_ge
    intro h
    exact (better_between ha hb hn y hf hz hne h (sub_pos.mpr h1) h0
      (sub_add_cancel 1 s)).not_ge (hm hK)
  · rw [sum_eq, sum_eq, ite_eq_right hz, ite_eq_left hf]
    exact EReal.bot_lt_coe _

/-- The regular specialization on the open set of ordered endpoints. -/
theorem global_strict {a b : ℝ} (ha : 2 < a) (hb : 2 < b)
    {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) {K : Set F} {m : F}
    (hint : m ∈ interior K)
    (hf : ∀ i, m 0 < sigmoid (y i) ∧ sigmoid (y i) < m 1)
    (hm : IsMaxOn (fun z ↦ ∑ i, criterion a b (y i) z) K m) :
    ∀ z : F, z 0 < z 1 → z ≠ m → (∑ i, criterion a b (y i) z) < ∑ i, criterion a b (y i) m :=
  fun z _ ↦ global_strict_superunit (one_lt_two.trans ha) (one_lt_two.trans hb) hn y hint hf hm z

end Asymptotics.NSBetaBoth
end
