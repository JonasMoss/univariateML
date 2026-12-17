module

public import Asymptotics.Families.BhattClosed

set_option linter.style.header false

/-! # Attainment for the closed Bhattacharjee likelihood

On a positive likelihood superlevel, both scales are bounded above.
Multiplying the log likelihood by the noise scale also bounds the sum
of absolute residuals. Thus separation of two observations excludes
joint collapse and controls the centre. The same estimate at zero noise
follows from interval coverage.

## Deviations

The assertion covers nonconstant samples, for either centre convention.
-/

@[expose] public section

open Real Set MeasureTheory UnivariateML.SkewLSGaussian
namespace Asymptotics.BhattClosed
open Bhatt (Param)

variable {p : Param} {n : ℕ} {c δ : ℝ}

private theorem residual (hp : p ∈ D) {x : ℝ} (hx : 0 < density x p)
    (hδ : 0 < δ) {C : ℝ} (hC : 1 ≤ C)
    (hlog : log (φ 0) - log δ - log c ≤ C) :
    p.2.2 * (log (density x p) - log c) + |x - p.2.1| ≤ δ + C * (p.1 + p.2.2) := by
  have ha : p.1 ≤ C * p.1 := le_mul_of_one_le_left hp.1 hC
  rcases hp.2.1.eq_or_lt with h | h
  · have hin : |x - p.2.1| ≤ p.1 := by
      by_contra h'
      rw [density_hard h.symm, ite_eq_right h'] at hx
      exact lt_irrefl _ hx
    rw [← h,zero_mul,zero_add,add_zero]
    exact hin.trans (ha.trans (le_add_of_nonneg_left hδ.le))
  rw [density_soft h]
  have hl := Bhatt.fitLog_linear_bound (p := p) ⟨hp.1,h⟩ x
  unfold Bhatt.fitLog at hl
  have hh := log_le_sub_one_of_pos (div_pos hδ h)
  rw [log_div hδ.ne' h.ne'] at hh
  have h₁ := mul_le_mul_of_nonneg_left hl h.le
  have h₂ := mul_le_mul_of_nonneg_left hh h.le
  rw [mul_sub, mul_add, mul_div_cancel₀ _ h.ne', mul_div_cancel₀ _ h.ne'] at h₁
  rw [mul_sub p.2.2 (δ / _), mul_div_cancel₀ _ h.ne'] at h₂
  linarith only [ha,h₁,h₂,h,mul_le_mul_of_nonneg_left hlog h.le]

theorem sum_residual_bound (x : Fin n → ℝ) (hc : 0 < c) (hδ : 0 < δ)
    (hp : p ∈ D) (hl : c ^ n ≤ ∏ i, density (x i) p) :
    ∑ i, |x i - p.2.1| ≤
      n * (δ + max 1 (log (φ 0) - log δ - log c) * (p.1 + p.2.2)) := by
  have hpos : 0 < ∏ i, density (x i) p := (pow_pos hc _).trans_le hl
  have hi (i : Fin n) : 0 < density (x i) p := by
    refine lt_of_le_of_ne' (density_nonneg hp _) fun h ↦ hpos.ne' ?_
    exact Finset.prod_eq_zero (Finset.mem_univ i) h
  have hlog := log_le_log (pow_pos hc n) hl
  rw [log_pow, log_prod (fun i _ ↦ (hi i).ne')] at hlog
  have hs := Finset.sum_le_sum (s := Finset.univ) (fun i _ ↦
    residual (c := c) hp (hi i) hδ (le_max_left 1 _) (le_max_right _ _))
  rw [Finset.sum_add_distrib, ← Finset.mul_sum, Finset.sum_sub_distrib,
    Finset.sum_const, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
    nsmul_eq_mul, nsmul_eq_mul] at hs
  exact (le_add_of_nonneg_left (mul_nonneg hp.2.1 (sub_nonneg.mpr hlog))).trans hs

theorem scale_bounds (x : Fin n → ℝ) (hn : 0 < n) (hc : 0 < c)
    (hp : p ∈ D) (hl : c ^ n ≤ ∏ i, density (x i) p) :
    p.1 ≤ 1 / (2*c) ∧ p.2.2 ≤ φ 0 / c := by
  have aux (u : ℝ) (hu : 0 ≤ u) (h : ∀ i, density (x i) p ≤ u) : c ≤ u := by
    by_contra! h'
    have hlt := pow_lt_pow_left₀ h' hu hn.ne'
    apply hlt.not_ge
    exact hl.trans ((Finset.prod_le_prod₀ (fun i _ ↦ density_nonneg hp _) (fun i _ ↦ h i)).trans_eq
      (by simp))
  constructor
  · rcases hp.1.eq_or_lt with h | h
    · rw [← h]; positivity
    have h' := aux _ (by positivity : 0 ≤ 1/(2*p.1)) (fun _ ↦ density_width_bound hp h _)
    rw [le_div_iff₀ (by positivity)] at h' ⊢
    linarith
  rcases hp.2.1.eq_or_lt with h | h
  · rw [← h]; positivity [phi_pos 0]
  have h' := aux _ (by positivity [phi_pos 0] : 0 ≤ φ 0/p.2.2) (fun _ ↦ density_scale_bound hp h _)
  rw [le_div_iff₀ h] at h'
  rw [le_div_iff₀ hc,mul_comm]
  exact h'

/-- The same compact set works for all samples having a common spread
lower bound and a common first absolute moment upper bound. -/
theorem compact_superlevel {d : ℝ} (hc : 0 < c) (hd : 0 < d) (M : ℝ) :
    ∃ K : Set Param, IsCompact K ∧ K ⊆ D ∧ ∀ {n : ℕ} (x : Fin n → ℝ), 0 < n →
      (∀ z : ℝ, n * d ≤ ∑ i, |x i - z|) → (∑ i, |x i|) ≤ n * M →
      ∀ p ∈ D, c ^ n ≤ (∏ i, density (x i) p) → p ∈ K := by
  let C := max 1 (log (φ 0) - log (d/2) - log c)
  have hC : 0 < C := zero_lt_one.trans_le (le_max_left _ _)
  let A := 1 / (2*c)
  let S := φ 0 / c
  let R := M + (d / 2 + C * (A + S))
  let B := Icc 0 A ×ˢ Icc (-R) R ×ˢ Icc 0 S
  let H : Set Param := {q | (d/2)/C ≤ q.1 + q.2.2}
  have hH : IsClosed H := isClosed_le continuous_const (by fun_prop)
  have hB : IsCompact B := isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)
  refine ⟨B ∩ H, hB.inter_right hH, ?_, ?_⟩
  · exact fun _ h ↦ ⟨h.1.1.1,h.1.2.2.1,lt_of_lt_of_le (by positivity : 0 < (d/2)/C) h.2⟩
  intro n x hn hs hm p hp hl
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  obtain ⟨ha,hσ⟩ := scale_bounds x hn hc hp hl
  have hres : ∑ i, |x i - p.2.1| ≤ n * (d/2 + C * (p.1 + p.2.2)) :=
    sum_residual_bound x hc (half_pos hd) hp hl
  have hlow := (mul_le_mul_iff_right₀ hn').mp ((hs p.2.1).trans hres)
  have htri : n * |p.2.1| ≤ (∑ i, |x i|) + ∑ i, |x i - p.2.1| := by
    have h := Finset.sum_le_sum (s := Finset.univ) (fun i ↦ fun _ ↦
      abs_sub_le (0 : ℝ) (x i) p.2.1)
    simpa [Finset.sum_add_distrib,nsmul_eq_mul] using h
  have hr : |p.2.1| ≤ R := by
    apply (mul_le_mul_iff_right₀ hn').mp
    unfold R
    rw [mul_add]
    exact htri.trans (add_le_add hm (hres.trans (by unfold A S; gcongr)))
  exact ⟨⟨⟨hp.1,ha⟩,abs_le.mp hr,⟨hp.2.1,hσ⟩⟩, (div_le_iff₀ hC).mpr (by linarith)⟩

theorem attained (held : Bool) (m : ℝ) (x : Fin n → ℝ) (hx : ∃ i j, x i ≠ x j) :
    ∃ q ∈ chart held m, IsMaxOn (fun p ↦ ∏ i, density (x i) p) (chart held m) q := by
  obtain ⟨i,j,hij⟩ := hx
  have hn : 0 < n := Nat.zero_lt_of_lt i.isLt
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  let r := (∑ k, |x k - m|) + 1
  have hr : 0 < r := by unfold r; positivity
  let c := 1 / (2*r)
  have hc : 0 < c := by unfold c; positivity
  let d := |x i - x j| / (2*n)
  have hd : 0 < d := div_pos (abs_pos.mpr (sub_ne_zero.mpr hij)) (by positivity)
  let M := (∑ k, |x k|) / n
  have hm : (∑ k, |x k|) ≤ n * M := by unfold M; rw [mul_div_cancel₀ _ hn'.ne']
  have hsum (z : ℝ) (k : Fin n) : |x k - z| ≤ ∑ l, |x l - z| :=
    Finset.single_le_sum (fun i _ ↦ abs_nonneg (x i - z)) (Finset.mem_univ k)
  have hs (z : ℝ) : n * d ≤ ∑ k, |x k - z| := by
    have h := abs_sub_le (x i) z (x j)
    rw [abs_sub_comm z] at h
    rw [show n * d = |x i - x j| / 2 by unfold d; field_simp]
    linarith only [h, hsum z i, hsum z j]
  obtain ⟨K,hK,hKD,hbound⟩ := compact_superlevel hc hd M
  let T := K ∩ {p : Param | held = true → p.2.1 = m}
  have ht : IsCompact T := hK.inter_right (centre_closed held m)
  have hsub : T ⊆ chart held m := fun _ h ↦ ⟨hKD h.1,h.2⟩
  have h0 : (r,m,0) ∈ D := by simp [D,hr,hr.le]
  have he : (∏ k, density (x k) (r,m,0)) = c ^ n := by
    have h (k : Fin n) : |x k - m| ≤ r := (hsum m k).trans (lt_add_one _).le
    simp [density,h,c]
  have hmem : (r,m,0) ∈ T := ⟨hbound x hn hs hm _ h0 he.ge, fun _ ↦ rfl⟩
  obtain ⟨a,_,ha⟩ := exists_measurable_product_argmax ht ⟨_,hmem⟩
    (fun _ h ↦ density_nonneg (hsub h).1)
    (density_usc.mono (fun _ h ↦ ⟨h.1,(hsub h.2).1⟩)) n
  refine ⟨a x,hsub (ha x).1,isMaxOn_iff.mpr fun p hp ↦ ?_⟩
  rcases le_total (∏ k, density (x k) p) (c ^ n) with hlo | hhi
  · exact (hlo.trans_eq he.symm).trans ((ha x).2 hmem)
  · exact (ha x).2 (show p ∈ T from ⟨hbound x hn hs hm p hp.1 hhi,hp.2⟩)

#print axioms compact_superlevel
#print axioms attained

end Asymptotics.BhattClosed
end
