module

public import UnivariateML.Generic.SectorSeries
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Reciprocals of uniform sector expansions

The same geometric convolution bound controls the reciprocal coefficients
and the exact remainder after multiplication by the original function.
-/

@[expose] public section

namespace UnivariateML.SectorSeries
open Real Set Finset Filter Topology
noncomputable section

def reciprocal (c : ℕ → ℂ) : ℕ → ℂ
  | 0 => (c 0)⁻¹
  | k + 1 => -(∑ i ∈ range (k + 1), if _h : i < k + 1 then
      reciprocal c i * c (k + 1 - i) else 0) * (c 0)⁻¹
termination_by k => k

lemma reciprocal_succ (c : ℕ → ℂ) (k : ℕ) :
    reciprocal c (k + 1) =
      -(∑ i ∈ range (k + 1), reciprocal c i * c (k + 1 - i)) * (c 0)⁻¹ := by
  rw [reciprocal]
  congr 2
  exact sum_congr rfl fun i hi ↦ dite_eq_left (mem_range.mp hi)

lemma conv_reciprocal {c : ℕ → ℂ} (hc : c 0 ≠ 0) (k : ℕ) :
    conv (reciprocal c) c k = if k = 0 then 1 else 0 := by
  cases k with
  | zero => simp [conv, reciprocal, hc]
  | succ k =>
    rw [conv, sum_range_succ, reciprocal_succ, Nat.sub_self, mul_assoc, inv_mul_cancel₀ hc]
    simp

private lemma geom {K C A : ℝ} (hK : 0 ≤ K) (hC : 0 ≤ C) (hA : 0 < A) (k : ℕ) :
    let D := A * (1 + K * C)
    K * C * (∑ i ∈ range k, D ^ i * A ^ (k - i)) ≤ D ^ k := by
  intro D
  have hD : 0 < D := by unfold D; positivity
  induction k with
  | zero => simp
  | succ k ih =>
    have h : ∀ i ∈ range k, D ^ i * A ^ (k + 1 - i) = D ^ i * A ^ (k - i) * A := by
      intro i hi
      rw [show k + 1 - i = k - i + 1 by have := mem_range.mp hi; omega, pow_succ, mul_assoc]
    rw [sum_range_succ, show k + 1 - k = 1 by omega, pow_one, sum_congr rfl h,
      ← Finset.sum_mul, pow_succ D]
    have he : D ^ k * D = D ^ k * A + K * C * (D ^ k * A) := by unfold D; ring
    rw [he]
    linarith only [mul_le_mul_of_nonneg_right ih hA.le]

variable {r k : ℕ} {C K A : ℝ} {a b : ℕ → ℂ}

private lemma convolution_le (hK : 0 ≤ K) (hC : 0 ≤ C) (hA : 0 < A) (x : ℂ)
    (ha : ∀ i < k, ‖a i‖ ≤ K * (A * (1 + K * C)) ^ i * M r i)
    (hb : ∀ j ≤ k, ‖b j‖ ≤ C * A ^ j * M r j * ‖x‖ ^ j) :
    ‖∑ i ∈ range k, a i * b (k - i) * x ^ i‖ * K ≤
      K * (A * (1 + K * C)) ^ k * M r k * ‖x‖ ^ k := by
  let D := A * (1 + K * C)
  have hD : 0 < D := by unfold D; positivity
  have hi (i) (hi : i ∈ range k) :
      ‖a i * b (k - i) * x ^ i‖ ≤
        K * C * (D ^ i * A ^ (k - i)) * M r k * ‖x‖ ^ k :=
    term_le (mem_range.mp hi).le hK hD hC hA (ha i (mem_range.mp hi))
      (hb _ (Nat.sub_le _ _))
  refine (mul_le_mul_of_nonneg_right ((norm_sum_le _ _).trans (sum_le_sum hi)) hK).trans ?_
  rw [← Finset.sum_mul, ← Finset.sum_mul, ← Finset.mul_sum]
  have := M_pos r k
  rw [mul_comm _ K, ← mul_assoc K, ← mul_assoc K]
  gcongr
  exact geom hK hC hA k

private lemma reciprocal_le {c : ℕ → ℂ} (hK : 0 ≤ K) (hC : 0 ≤ C) (hA : 0 < A)
    (hc : ∀ j, ‖c j‖ ≤ C * A ^ j * M r j) (h₀ : ‖(c 0)⁻¹‖ ≤ K) (k : ℕ) :
    ‖reciprocal c k‖ ≤ K * (A * (1 + K * C)) ^ k * M r k := by
  induction k using Nat.strong_induction_on with
  | ind k ih =>
    cases k with
    | zero => simpa [reciprocal] using h₀
    | succ k =>
      have h := convolution_le hK hC hA (a := reciprocal c) (b := c) 1 ih
        (fun j _ ↦ by simpa using hc j)
      rw [reciprocal_succ, norm_mul, norm_neg]
      exact (mul_le_mul_of_nonneg_left h₀ (norm_nonneg _)).trans (by simpa using h)

private lemma reciprocal_err {c : ℕ → ℂ} (hc : c 0 ≠ 0) {v : ℂ} (hv : v ≠ 0)
    (x : ℂ) (k : ℕ) :
    err v⁻¹ (reciprocal c) x (k + 1) =
      -(∑ i ∈ range (k + 1), reciprocal c i * err v c x (k + 1 - i) * x ^ i) * v⁻¹ := by
  have h := err_mul v⁻¹ v (reciprocal c) c x (k + 1)
  have hz : err (v⁻¹ * v) (conv (reciprocal c) c) x (k + 1) = 0 := by
    simp [err, conv_reciprocal hc, hv]
  rw [hz] at h
  rw [eq_mul_inv_iff_mul_eq₀ hv]
  exact eq_neg_of_add_eq_zero_left h.symm

variable {S Y : Set ℂ} {f : ℂ → ℂ → ℂ} {c : ℕ → ℂ → ℂ}

lemma Bound.inv (h : Bound r S Y f c C A) (hs : Radial S) (hK : 0 ≤ K)
    (h₀ : ∀ y ∈ Y, c 0 y ≠ 0 ∧ ‖(c 0 y)⁻¹‖ ≤ K)
    (hf : ∀ x ∈ S, ∀ y ∈ Y, f x y ≠ 0 ∧ ‖(f x y)⁻¹‖ ≤ K) :
    Bound r S Y (fun x y ↦ (f x y)⁻¹) (fun k y ↦ reciprocal (fun i ↦ c i y) k)
      K (A * (1 + K * C)) := by
  have hC := h.nonneg
  have hA := h.pos
  refine ⟨hK, by positivity, ?_⟩
  intro x hx y hy k
  obtain ⟨hv,hb⟩ := hf x hx y hy
  obtain ⟨hc,hc'⟩ := h₀ y hy
  let d := fun i ↦ c i y
  change ‖err (f x y)⁻¹ (reciprocal d) x k‖ ≤ _
  cases k with
  | zero => simpa [err] using hb
  | succ k =>
    rw [reciprocal_err (c := d) hc hv, norm_mul, norm_neg]
    apply (mul_le_mul_of_nonneg_left hb (norm_nonneg _)).trans
    exact convolution_le hK hC hA x (a := reciprocal d) (b := err (f x y) d x)
      (fun i _ ↦ reciprocal_le hK hC hA (c := d) (fun j ↦ h.coeff hs j hy) hc' i)
      (fun j _ ↦ h.estimate x hx y hy j)

lemma Bound.limit (h : Bound r S Y f c C A) (hs : Radial S) {y : ℂ} (hy : y ∈ Y) :
    Tendsto (fun t : ℝ ↦ f t y) (𝓝[>] 0) (𝓝 (c 0 y)) := by
  apply tendsto_iff_norm_sub_tendsto_zero.mpr
  have ht : Tendsto (fun t : ℝ ↦ C * A * M r 1 * t) (𝓝[>] 0) (𝓝 0) := by
    simpa using ((tendsto_id (α := ℝ)).mono_left (nhdsWithin_le_nhds
      (s := Ioi (0 : ℝ)) (a := 0)) |>.const_mul (C * A * M r 1))
  apply squeeze_zero' (Eventually.of_forall fun _ ↦ norm_nonneg _) _ ht
  filter_upwards [hs, self_mem_nhdsWithin] with t hx ht'
  simpa [err, Complex.norm_real, abs_of_pos (show 0 < t from ht')] using h.estimate _ hx y hy 1

lemma Has.inv (h : Has r S Y f) (hs : Radial S) {δ : ℝ} (hδ : 0 < δ)
    (hf : ∀ x ∈ S, ∀ y ∈ Y, δ ≤ ‖f x y‖) :
    Has r S Y (fun x y ↦ (f x y)⁻¹) := by
  obtain ⟨hg,c,C,A,hc',h⟩ := h
  have hi (z : ℂ) (hz : δ ≤ ‖z‖) : z ≠ 0 ∧ ‖z⁻¹‖ ≤ δ⁻¹ :=
    ⟨norm_pos_iff.mp (hδ.trans_le hz), by rw [norm_inv]; exact inv_anti₀ hδ hz⟩
  have hu (y) (hy : y ∈ Y) := hi (c 0 y) (ge_of_tendsto (h.limit hs hy).norm
    (hs.mono fun x hx ↦ hf _ hx _ hy))
  refine ⟨fun x hx ↦ (hg x hx).inv₀ (fun y hy ↦ (hi _ (hf x hx y hy)).1), _, _, _, ?_,
    h.inv hs (inv_pos.mpr hδ).le hu (fun x hx y hy ↦ hi _ (hf x hx y hy))⟩
  intro k
  induction k using Nat.strong_induction_on with
  | ind k ih =>
    cases k with
    | zero =>
      simp only [reciprocal]
      exact (hc' 0).inv₀ fun y hy ↦ (hu y hy).1
    | succ k =>
      simp only [reciprocal_succ]
      apply ContinuousOn.mul _ ((hc' 0).inv₀ fun y hy ↦ (hu y hy).1)
      exact (continuousOn_finsetSum _ fun i hi ↦
        (ih i (mem_range.mp hi)).mul (hc' (k + 1 - i))).neg

end
end UnivariateML.SectorSeries
