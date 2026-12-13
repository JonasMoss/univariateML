module

public import UnivariateML.Generic.FlatExpansion
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform factorial expansions with a transverse parameter

A common domain and constants permit products and reciprocals without
requiring convergence of the formal series. The weight is (n!)^(1/r).
The scalar specialization feeds the half-plane flatness argument.
-/

@[expose] public section

namespace UnivariateML.SectorSeries
open Real Set Finset Filter Topology
open scoped Nat

noncomputable section

def M (r k : ℕ) : ℝ := (k ! : ℝ) ^ (r : ℝ)⁻¹

lemma M_pos (r k : ℕ) : 0 < M r k := by unfold M; positivity

@[simp] lemma M_zero (r : ℕ) : M r 0 = 1 := by simp [M]

lemma M_mul (r : ℕ) {i k : ℕ} (hi : i ≤ k) : M r i * M r (k - i) ≤ M r k := by
  have h : i ! * (k - i)! ≤ k ! := by
    calc
      _ ≤ k.choose i * i ! * (k - i)! :=
        Nat.mul_le_mul_right _ (Nat.le_mul_of_pos_left _ (Nat.choose_pos hi))
      _ = _ := Nat.choose_mul_factorial_mul_factorial hi
  unfold M
  rw [← Real.mul_rpow (by positivity) (by positivity)]
  exact Real.rpow_le_rpow (by positivity) (by exact_mod_cast h) (by positivity)

def err (v : ℂ) (c : ℕ → ℂ) (x : ℂ) (k : ℕ) : ℂ :=
  v - ∑ i ∈ range k, c i * x ^ i

lemma err_succ (v : ℂ) (c : ℕ → ℂ) (x : ℂ) (k : ℕ) :
    err v c x (k + 1) = err v c x k - c k * x ^ k := by
  rw [err, err, sum_range_succ, sub_add_eq_sub_sub]

variable {r : ℕ} {S Y : Set ℂ} {f g : ℂ → ℂ → ℂ} {c d : ℕ → ℂ → ℂ} {C A : ℝ}

structure Bound (r : ℕ) (S Y : Set ℂ) (f : ℂ → ℂ → ℂ) (c : ℕ → ℂ → ℂ)
    (C A : ℝ) : Prop where
  nonneg : 0 ≤ C
  pos : 0 < A
  estimate : ∀ x ∈ S, ∀ y ∈ Y, ∀ k : ℕ,
    ‖err (f x y) (fun i ↦ c i y) x k‖ ≤ C * A ^ k * M r k * ‖x‖ ^ k

/-- The estimates include order zero. -/
lemma Bound.norm (h : Bound r S Y f c C A) {x y} (hx : x ∈ S) (hy : y ∈ Y) :
    ‖f x y‖ ≤ C := by simpa [err] using h.estimate x hx y hy 0

lemma of_power (hr : 0 < r) (hC : 0 ≤ C) (hA : 0 < A)
    (he : ∀ x ∈ S, ∀ y ∈ Y, ∀ k : ℕ, ‖f x y - ∑ i ∈ range k, c i y * x ^ i‖ ^ r ≤
        C * A ^ k * k ! * (‖x‖ ^ r) ^ k) :
    Bound r S Y f c (C ^ (r : ℝ)⁻¹) (A ^ (r : ℝ)⁻¹) := by
  refine ⟨by positivity, by positivity, ?_⟩
  intro x hx y hy k
  have := M_pos r k
  apply (pow_le_pow_iff_left₀ (norm_nonneg _) (by positivity) hr.ne').mp
  rw [mul_pow, mul_pow, mul_pow, pow_right_comm (A ^ (r : ℝ)⁻¹),
    Real.rpow_inv_natCast_pow hC hr.ne', Real.rpow_inv_natCast_pow hA.le hr.ne',
    pow_right_comm ‖x‖, M, Real.rpow_inv_natCast_pow (by positivity) hr.ne']
  exact he x hx y hy k

/-- Real positive radii in the sector suffice to recover all coefficients. -/
def Radial (S : Set ℂ) : Prop := ∀ᶠ t : ℝ in 𝓝[>] 0, (t : ℂ) ∈ S

lemma radial_sector {a ε : ℝ} (ha : 0 < a) (hε : 0 < ε) :
    Radial (FlatExpansion.sector a ε) := by
  filter_upwards [Ioo_mem_nhdsGT hε] with t ht
  exact ⟨Complex.ofReal_ne_zero.mpr ht.1.ne',
    by simpa [Complex.norm_real, abs_of_pos ht.1] using ht.2,
    by rw [Complex.arg_ofReal_of_nonneg ht.1.le, abs_zero]; positivity⟩

lemma Bound.coeff (h : Bound r S Y f c C A) (hs : Radial S) (k : ℕ) {y} (hy : y ∈ Y) :
    ‖c k y‖ ≤ C * A ^ k * M r k := by
  let B := C * A ^ (k + 1) * M r (k + 1)
  have ht : Tendsto (fun t : ℝ ↦ C * A ^ k * M r k + B * t) (𝓝[>] 0)
      (𝓝 (C * A ^ k * M r k)) := by
    simpa using ((tendsto_id (α := ℝ)).mono_left (nhdsWithin_le_nhds
      (s := Ioi (0 : ℝ)) (a := 0)) |>.const_mul B |>.const_add (C * A ^ k * M r k))
  apply ge_of_tendsto ht
  filter_upwards [hs, self_mem_nhdsWithin] with t hx ht
  have h₀ : 0 < t := ht
  have hn : ‖(t : ℂ)‖ = t := by simp [Complex.norm_real, abs_of_pos h₀]
  have h₁ := h.estimate _ hx _ hy k
  have h₂ := h.estimate _ hx _ hy (k + 1)
  let e := err (f t y) (fun i ↦ c i y) t
  have he : c k y * (t : ℂ) ^ k = e k - e (k + 1) := by
    unfold e
    rw [err_succ, sub_sub_cancel]
  have hu := (norm_sub_le (e k) (e (k + 1))).trans (add_le_add h₁ h₂)
  rw [← he, norm_mul, norm_pow, hn, pow_succ t] at hu
  apply (mul_le_mul_iff_left₀ (pow_pos h₀ k)).mp
  unfold B
  linarith

/-- Uniform bounds and continuity in the parameter along the contour. -/
def Has (r : ℕ) (S Y : Set ℂ) (f : ℂ → ℂ → ℂ) : Prop :=
  (∀ x ∈ S, ContinuousOn (f x) Y) ∧
    ∃ c C A, (∀ i, ContinuousOn (c i) Y) ∧ Bound r S Y f c C A

lemma Has.congr (h : Has r S Y f) (he : ∀ x ∈ S, ∀ y ∈ Y, f x y = g x y) :
    Has r S Y g := by
  obtain ⟨hf, c, C, A, hc, hb⟩ := h
  refine ⟨fun x hx ↦ (hf x hx).congr fun y hy ↦ (he x hx y hy).symm, c, C, A, hc,
    hb.nonneg, hb.pos, ?_⟩
  intro x hx y hy k
  rw [← he x hx y hy]
  exact hb.estimate x hx y hy k

lemma Has.const (r : ℕ) (S : Set ℂ) {u : ℂ → ℂ} (hu : ContinuousOn u Y)
    (hC : 0 ≤ C) (hb : ∀ y ∈ Y, ‖u y‖ ≤ C) : Has r S Y (fun _ ↦ u) := by
  refine ⟨fun _ _ ↦ hu, fun i ↦ if i = 0 then u else fun _ ↦ 0, C, 1,
    fun i ↦ by by_cases hi : i = 0 <;> simp [hi, hu, continuousOn_const], hC, one_pos, ?_⟩
  intro x hx y hy k
  cases k with
  | zero => simpa [err] using hb y hy
  | succ k =>
    have := M_pos r (k + 1)
    simpa [err, sum_range_succ'] using
      (show 0 ≤ C * M r (k + 1) * ‖x‖ ^ (k + 1) by positivity)

lemma Bound.add {D B : ℝ} (h : Bound r S Y f c C A) (h' : Bound r S Y g d D B) :
    Bound r S Y (fun x y ↦ f x y + g x y) (fun k y ↦ c k y + d k y)
      (C + D) (max A B) := by
  have hC := h.nonneg
  have hD := h'.nonneg
  have hA := h.pos
  have hB := h'.pos
  refine ⟨by positivity, by positivity, ?_⟩
  intro x hx y hy k
  have := M_pos r k
  simp only [err, add_mul, sum_add_distrib]
  rw [add_sub_add_comm]
  refine (norm_add_le _ _).trans (add_le_add ((h.estimate x hx y hy k).trans ?_)
    ((h'.estimate x hx y hy k).trans ?_)) <;> gcongr <;> simp

lemma Has.add (h : Has r S Y f) (h' : Has r S Y g) :
    Has r S Y (fun x y ↦ f x y + g x y) := by
  obtain ⟨hf,c,C,A,hc,h⟩ := h
  obtain ⟨hg,d,D,B,hd,h'⟩ := h'
  exact ⟨fun x hx ↦ (hf x hx).add (hg x hx), _, _, _,
    fun i ↦ (hc i).add (hd i), h.add h'⟩

/-- Coefficients of a product without any summability assumptions. -/
def conv (u v : ℕ → ℂ) (k : ℕ) : ℂ := ∑ i ∈ range (k + 1), u i * v (k - i)

lemma err_mul (a b : ℂ) (u v : ℕ → ℂ) (x : ℂ) (k : ℕ) :
    err (a * b) (conv u v) x k =
      err a u x k * b + ∑ i ∈ range k, u i * err b v x (k - i) * x ^ i := by
  induction k with
  | zero => simp [err]
  | succ k ih =>
    have he : ∀ i ∈ range k, u i * err b v x (k + 1 - i) * x ^ i =
        u i * err b v x (k - i) * x ^ i - u i * v (k - i) * x ^ k := by
      intro i hi
      have hi' := mem_range.mp hi
      rw [show k + 1 - i = k - i + 1 by omega, err_succ]
      have hpow : x ^ (k - i) * x ^ i = x ^ k := by rw [← pow_add, Nat.sub_add_cancel hi'.le]
      linear_combination -(u i * v (k - i)) * hpow
    rw [err_succ, ih, err_succ a, sum_range_succ (fun i ↦ u i * err b v x (k + 1 - i) * x ^ i),
      sum_congr rfl he, sum_sub_distrib, ← Finset.sum_mul, conv, sum_range_succ,
      Nat.sub_self, show k + 1 - k = 1 by omega, show err b v x 1 = b - v 0 by simp [err]]
    ring

lemma term_le {i k : ℕ} {a b x : ℂ} {D B : ℝ}
    (hi : i ≤ k) (hC : 0 ≤ C) (hA : 0 < A)
    (hD : 0 ≤ D) (hB : 0 < B)
    (h₁ : ‖a‖ ≤ C * A ^ i * M r i)
    (h₂ : ‖b‖ ≤ D * B ^ (k - i) * M r (k - i) * ‖x‖ ^ (k - i)) :
    ‖a * b * x ^ i‖ ≤ C * D * (A ^ i * B ^ (k - i)) * M r k * ‖x‖ ^ k := by
  have := M_pos r i
  rw [norm_mul, norm_mul, norm_pow]
  calc
    _ ≤ (C * A ^ i * M r i) * (D * B ^ (k - i) * M r (k - i) * ‖x‖ ^ (k - i)) * ‖x‖ ^ i :=
      mul_le_mul_of_nonneg_right (mul_le_mul h₁ h₂ (norm_nonneg _) (by positivity)) (by positivity)
    _ = C * D * (A ^ i * B ^ (k - i)) * (M r i * M r (k - i)) *
        (‖x‖ ^ (k - i) * ‖x‖ ^ i) := by ring
    _ ≤ _ := by
      rw [← pow_add, Nat.sub_add_cancel hi]
      apply mul_le_mul_of_nonneg_right _ (by positivity)
      apply mul_le_mul_of_nonneg_left (M_mul r hi)
      rw [show C * D * (A ^ i * B ^ (k - i)) = C * A ^ i * (D * B ^ (k - i)) by ring]
      positivity

lemma Bound.mul {D B : ℝ} (h : Bound r S Y f c C A) (hs : Radial S)
    (h' : Bound r S Y g d D B) :
    Bound r S Y (fun x y ↦ f x y * g x y)
      (fun k y ↦ conv (fun i ↦ c i y) (fun i ↦ d i y) k) (C * D) (2 * max A B) := by
  have hC := h.nonneg
  have hD := h'.nonneg
  have hA := h.pos
  have hB := h'.pos
  let L := max A B
  have hL : 0 < L := lt_of_lt_of_le hA (le_max_left _ _)
  refine ⟨by positivity, by positivity, ?_⟩
  intro x hx y hy k
  have hk := M_pos r k
  let T := C * D * L ^ k * M r k * ‖x‖ ^ k
  have h₁ : ‖err (f x y) (fun i ↦ c i y) x k * g x y‖ ≤ T := by
    rw [norm_mul]
    refine (mul_le_mul (h.estimate x hx y hy k) (h'.norm hx hy)
      (norm_nonneg _) (by positivity)).trans ?_
    unfold T L
    rw [show C * D * max A B ^ k * M r k * ‖x‖ ^ k =
      C * max A B ^ k * M r k * ‖x‖ ^ k * D by ring]
    gcongr
    exact le_max_left _ _
  have h₂ (i) (hi : i ∈ range k) :
      ‖c i y * err (g x y) (fun j ↦ d j y) x (k - i) * x ^ i‖ ≤ T := by
    have hi' := (mem_range.mp hi).le
    have hu : A ^ i * B ^ (k - i) ≤ L ^ k := by
      calc
        _ ≤ L ^ i * L ^ (k - i) := by unfold L; gcongr <;> simp
        _ = _ := by rw [← pow_add, Nat.add_sub_of_le hi']
    refine (term_le hi' hC hA hD hB (h.coeff hs i hy) (h'.estimate x hx y hy _)).trans ?_
    unfold T
    gcongr
  rw [err_mul]
  refine (norm_add_le _ _).trans ((add_le_add h₁
    ((norm_sum_le _ _).trans (sum_le_sum h₂))).trans ?_)
  rw [sum_const, card_range, nsmul_eq_mul, mul_pow]
  have hp : (k : ℝ) + 1 ≤ 2 ^ k := by exact_mod_cast (Nat.lt_two_pow_self (n := k))
  calc
    _ = ((k : ℝ) + 1) * T := by ring
    _ ≤ (2 : ℝ) ^ k * T := mul_le_mul_of_nonneg_right hp (by unfold T; positivity)
    _ = _ := by unfold T; ring

lemma Has.mul (hs : Radial S) (h : Has r S Y f) (h' : Has r S Y g) :
    Has r S Y (fun x y ↦ f x y * g x y) := by
  obtain ⟨hf,c,C,A,hc,h⟩ := h
  obtain ⟨hg,d,D,B,hd,h'⟩ := h'
  exact ⟨fun x hx ↦ (hf x hx).mul (hg x hx),
    fun k y ↦ conv (fun i ↦ c i y) (fun i ↦ d i y) k, _, _,
    fun k ↦ continuousOn_finsetSum _ fun i _ ↦ (hc i).mul (hd (k - i)),
    h.mul hs h'⟩

end
end UnivariateML.SectorSeries
