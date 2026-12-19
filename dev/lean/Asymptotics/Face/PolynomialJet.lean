module

public import Mathlib.Analysis.Calculus.MeanValue

set_option linter.style.header false

/-! # Uniform quadratic remainders on families of lines

The index can include data, latent variables and a base point. Only
the size of the envelope depends on the weight. The slope can vary
with the index but must work for every admissible signed step.

## Deviations

This is a finite difference estimate. It requires no differentiability
or measurability in the index.
-/

@[expose] public section
open Set
namespace Asymptotics.Face
noncomputable section

structure Lines (ι : Type*) where
  weight : ι → ℝ
  one : ∀ i, 1 ≤ weight i
  steps : ι → Set ℝ
  zero : ∀ i, 0 ∈ steps i

namespace Lines
variable {ι : Type*} {L : Lines ι} {A B : ι → ℝ}
  {f g : ι → ℝ → ℝ}

def Major (L : Lines ι) (A : ι → ℝ) :=
  (∀ i, 0 ≤ A i) ∧ ∃ C ≥ (0 : ℝ), ∃ k : ℕ, ∀ i, A i ≤ C * L.weight i ^ k

theorem Major.const {c : ℝ} (hc : 0 ≤ c) : L.Major (fun _ ↦ c) :=
  ⟨fun _ ↦ hc, c, hc, 0, fun _ ↦ by simp⟩

theorem Major.weight (L : Lines ι) : L.Major L.weight :=
  ⟨fun i ↦ zero_le_one.trans (L.one i), 1, zero_le_one, 1, fun _ ↦ by simp⟩

theorem Major.add (a : L.Major A) (b : L.Major B) : L.Major (fun i ↦ A i + B i) := by
  obtain ⟨ha, C, hC, k, h⟩ := a
  obtain ⟨hb, D, hD, l, h'⟩ := b
  refine ⟨fun i ↦ add_nonneg (ha i) (hb i), C + D, by positivity, k + l, fun i ↦ ?_⟩
  rw [add_mul]
  exact add_le_add ((h i).trans (mul_le_mul_of_nonneg_left
    (pow_le_pow_right₀ (L.one i) (Nat.le_add_right _ _)) hC))
    ((h' i).trans (mul_le_mul_of_nonneg_left
    (pow_le_pow_right₀ (L.one i) (Nat.le_add_left _ _)) hD))

theorem Major.mul (a : L.Major A) (b : L.Major B) : L.Major (fun i ↦ A i * B i) := by
  obtain ⟨ha, C, hC, k, h⟩ := a
  obtain ⟨hb, D, hD, l, h'⟩ := b
  refine ⟨fun i ↦ mul_nonneg (ha i) (hb i), C * D, by positivity, k + l, fun i ↦ ?_⟩
  rw [pow_add, mul_mul_mul_comm]
  exact mul_le_mul (h i) (h' i) (hb i) ((ha i).trans (h i))

def Jet (L : Lines ι) (f : ι → ℝ → ℝ) :=
  ∃ A, L.Major A ∧ ∀ i, ∃ d : ℝ, ∀ u ∈ L.steps i,
    |f i u| ≤ A i ∧ |f i u - f i 0| ≤ A i * |u| ∧
    |f i u - f i 0 - d * u| ≤ A i * u ^ 2

theorem Jet.fixed {v : ι → ℝ} (h : L.Major A) (hv : ∀ i, |v i| ≤ A i) :
    L.Jet (fun i _ ↦ v i) := by
  refine ⟨A, h, fun i ↦ ⟨0, fun u _ ↦ ⟨hv i, ?_⟩⟩⟩
  simp only [sub_self, abs_zero, zero_mul]
  exact ⟨mul_nonneg (h.1 i) (abs_nonneg _), mul_nonneg (h.1 i) (sq_nonneg _)⟩

theorem Jet.const (L : Lines ι) (c : ℝ) : L.Jet (fun _ _ ↦ c) :=
  fixed (.const (abs_nonneg c)) (fun _ ↦ le_rfl)

theorem Jet.congr (a : L.Jet f) (he : ∀ i, ∀ u ∈ L.steps i, f i u = g i u) :
    L.Jet g := by
  obtain ⟨A, h, hA⟩ := a
  refine ⟨A, h, fun i ↦ ?_⟩
  obtain ⟨d, hd⟩ := hA i
  exact ⟨d, fun u hu ↦ by rw [← he i u hu, ← he i 0 (L.zero i)]; exact hd u hu⟩

theorem Jet.add (a : L.Jet f) (b : L.Jet g) : L.Jet (fun i u ↦ f i u + g i u) := by
  obtain ⟨A, ha, hA⟩ := a
  obtain ⟨B, hb, hB⟩ := b
  refine ⟨_, ha.add hb, fun i ↦ ?_⟩
  obtain ⟨d, hd⟩ := hA i
  obtain ⟨e, he⟩ := hB i
  refine ⟨d + e, fun u hu ↦ ?_⟩
  obtain ⟨h, j, k⟩ := hd u hu
  obtain ⟨h', j', k'⟩ := he u hu
  refine ⟨(abs_add_le _ _).trans (add_le_add h h'), ?_⟩
  rw [add_sub_add_comm, add_mul, add_mul, add_mul, add_sub_add_comm]
  exact ⟨(abs_add_le _ _).trans (add_le_add j j'), (abs_add_le _ _).trans (add_le_add k k')⟩

theorem Jet.mul (a : L.Jet f) (b : L.Jet g) : L.Jet (fun i u ↦ f i u * g i u) := by
  obtain ⟨A, ha, hA⟩ := a
  obtain ⟨B, hb, hB⟩ := b
  refine ⟨_, (Major.const (by norm_num : (0 : ℝ) ≤ 3)).mul (ha.mul hb), fun i ↦ ?_⟩
  obtain ⟨d, hd⟩ := hA i
  obtain ⟨e, he⟩ := hB i
  refine ⟨d * g i 0 + f i 0 * e, fun u hu ↦ ?_⟩
  obtain ⟨h, j, k⟩ := hd u hu
  obtain ⟨h', j', k'⟩ := he u hu
  have h₀ := (hd 0 (L.zero i)).1
  have h₁ := (he 0 (L.zero i)).1
  have prod {x y c r : ℝ} (hx : |x| ≤ c) (hy : |y| ≤ r) : |x * y| ≤ c * r := by
    rw [abs_mul]
    exact mul_le_mul hx hy (abs_nonneg _) ((abs_nonneg _).trans hx)
  refine ⟨(prod h h').trans (le_mul_of_one_le_left
    (mul_nonneg (ha.1 i) (hb.1 i)) (by norm_num)), ?_, ?_⟩
  · rw [show f i u * g i u - f i 0 * g i 0 =
        (f i u - f i 0) * g i u + f i 0 * (g i u - g i 0) by ring]
    refine ((abs_add_le _ _).trans (add_le_add (prod j h') (prod h₀ j'))).trans ?_
    nlinarith only [mul_nonneg (mul_nonneg (ha.1 i) (hb.1 i)) (abs_nonneg u)]
  rw [show f i u * g i u - f i 0 * g i 0 - (d * g i 0 + f i 0 * e) * u =
      (f i u - f i 0 - d * u) * g i 0 + f i 0 * (g i u - g i 0 - e * u) +
      (f i u - f i 0) * (g i u - g i 0) by ring]
  refine ((abs_add_le _ _).trans (add_le_add ((abs_add_le _ _).trans
    (add_le_add (prod k h₁) (prod h₀ k'))) (prod j j'))).trans_eq ?_
  rw [mul_mul_mul_comm (A i) |u|, ← sq, sq_abs]
  ring

theorem Jet.sub (a : L.Jet f) (b : L.Jet g) : L.Jet (fun i u ↦ f i u - g i u) := by
  simpa only [neg_one_mul, ← sub_eq_add_neg] using a.add ((Jet.const L (-1)).mul b)

def Regular (S : Set ℝ) (g : ℝ → ℝ) :=
  ∃ M ≥ (0 : ℝ), ∀ x ∈ S, DifferentiableAt ℝ g x ∧
    DifferentiableAt ℝ (deriv g) x ∧ |deriv g x| ≤ M ∧ |deriv (deriv g) x| ≤ M

theorem Regular.bounds {S : Set ℝ} {r : ℝ → ℝ} (h : Regular S r)
    (hs : Convex ℝ S) (hne : S.Nonempty) :
    ∃ M ≥ (0 : ℝ), ∀ x ∈ S, |r x| ≤ M * (1 + |x|) ∧ |deriv r x| ≤ M ∧
      ∀ y ∈ S, |r y - r x| ≤ M * |y - x| ∧
      |r y - r x - deriv r x * (y - x)| ≤ M * (y - x) ^ 2 := by
  obtain ⟨C, hc, H⟩ := h
  obtain ⟨a, ha⟩ := hne
  let M := C + |r a| + C * |a|
  have hm : C ≤ M := by unfold M; nlinarith [abs_nonneg (r a), mul_nonneg hc (abs_nonneg a)]
  have lip {x y : ℝ} (hx : x ∈ S) (hy : y ∈ S) : |r y - r x| ≤ C * |y - x| := by
    simpa only [Real.norm_eq_abs] using hs.norm_image_sub_le_of_norm_deriv_le
      (fun t ht ↦ (H t ht).1) (fun t ht ↦ by rw [Real.norm_eq_abs]; exact (H t ht).2.2.1) hx hy
  refine ⟨M, hc.trans hm, fun x hx ↦ ⟨?_, (H x hx).2.2.1.trans hm, fun y hy ↦
    ⟨(lip hx hy).trans (mul_le_mul_of_nonneg_right hm (abs_nonneg _)), ?_⟩⟩⟩
  · have ht := (lip ha hx).trans (mul_le_mul_of_nonneg_left (abs_sub x a) hc)
    have hj := mul_le_mul_of_nonneg_right hm (abs_nonneg x)
    unfold M at *
    linarith only [ht, hj, hc,
      show |r x| ≤ |r x - r a| + |r a| by simpa using abs_sub_le (r x) (r a) 0]
  have sub := hs.ordConnected.uIcc_subset hx hy
  have hb (t : ℝ) (ht : t ∈ uIcc x y) : ‖deriv r t - deriv r x‖ ≤ M * |y - x| := by
    have hh := hs.norm_image_sub_le_of_norm_deriv_le (fun z hz ↦ (H z hz).2.1)
      (fun z hz ↦ by rw [Real.norm_eq_abs]; exact (H z hz).2.2.2) hx (sub ht)
    rw [Real.norm_eq_abs (t - x)] at hh
    exact hh.trans (mul_le_mul hm (abs_sub_left_of_mem_uIcc ht) (abs_nonneg _) (hc.trans hm))
  have hd (t : ℝ) (ht : t ∈ uIcc x y) :
      HasDerivWithinAt (fun z ↦ r z - deriv r x * z)
        (deriv r t - deriv r x) (uIcc x y) t := by
    simpa only [mul_one] using! ((H t (sub ht)).1.hasDerivAt.sub
      ((hasDerivAt_id' t).const_mul (deriv r x))).hasDerivWithinAt (s := uIcc x y)
  have h' := (convex_uIcc x y).norm_image_sub_le_of_norm_hasDerivWithin_le
    (f' := fun t ↦ deriv r t - deriv r x) hd hb left_mem_uIcc right_mem_uIcc
  rw [Real.norm_eq_abs, Real.norm_eq_abs, mul_assoc, ← sq, sq_abs] at h'
  exact le_trans (le_of_eq (congrArg abs (by ring))) h'

theorem Jet.comp {S : Set ℝ} {r : ℝ → ℝ} (a : L.Jet f)
    (h : Regular S r) (hs : Convex ℝ S) (hne : S.Nonempty)
    (hr : ∀ i, ∀ u ∈ L.steps i, f i u ∈ S) : L.Jet (fun i u ↦ r (f i u)) := by
  obtain ⟨M, hm, H⟩ := h.bounds hs hne
  obtain ⟨A, ha, hA⟩ := a
  refine ⟨_, (Major.const hm).mul (((Major.const zero_le_one).add ha).add (ha.mul ha)), ?_⟩
  intro i
  obtain ⟨d, hd⟩ := hA i
  obtain ⟨_, hj, hh⟩ := H _ (hr i 0 (L.zero i))
  refine ⟨deriv r (f i 0) * d, fun u hu ↦ ?_⟩
  obtain ⟨h₁, h₂, h₃⟩ := hd u hu
  obtain ⟨hl, he⟩ := hh _ (hr i u hu)
  have hm' : M * A i ≤ M * (1 + A i + A i * A i) :=
    mul_le_mul_of_nonneg_left (by nlinarith [sq_nonneg (A i)]) hm
  refine ⟨(H _ (hr i u hu)).1.trans (mul_le_mul_of_nonneg_left
    (by nlinarith [sq_nonneg (A i)]) hm), ?_, ?_⟩
  · exact (hl.trans (mul_le_mul_of_nonneg_left h₂ hm)).trans
      (by rw [← mul_assoc]; exact mul_le_mul_of_nonneg_right hm' (abs_nonneg _))
  have hsq := pow_le_pow_left₀ (abs_nonneg _) h₂ 2
  rw [sq_abs, mul_pow, sq_abs] at hsq
  have hk := he.trans (mul_le_mul_of_nonneg_left hsq hm)
  have hg := mul_le_mul hj h₃ (abs_nonneg _) hm
  rw [← abs_mul] at hg
  rw [show r (f i u) - r (f i 0) - deriv r (f i 0) * d * u =
    r (f i u) - r (f i 0) - deriv r (f i 0) * (f i u - f i 0) +
    deriv r (f i 0) * (f i u - f i 0 - d * u) by ring]
  refine ((abs_add_le _ _).trans (add_le_add hk hg)).trans ?_
  nlinarith only [mul_nonneg hm (sq_nonneg u)]

theorem Jet.affine (L : Lines ι) (f : ι → ℝ) (d : ℝ) {M : ℝ}
    (h : ∀ i, ∀ u ∈ L.steps i, |f i + u * d| ≤ M) :
    L.Jet (fun i u ↦ f i + u * d) := by
  have hm : 0 ≤ |M| + |d| := by positivity
  refine ⟨_, .const hm, fun i ↦ ⟨d, fun u hu ↦ ⟨(h i u hu).trans
    ((le_abs_self _).trans (le_add_of_nonneg_right (abs_nonneg _))), ?_⟩⟩⟩
  dsimp only
  rw [zero_mul, add_zero, add_sub_cancel_left, mul_comm u d, sub_self, abs_zero, abs_mul]
  exact ⟨mul_le_mul_of_nonneg_right (le_add_of_nonneg_left (abs_nonneg _)) (abs_nonneg _),
    mul_nonneg hm (sq_nonneg _)⟩

theorem Major.pow (a : L.Major A) (n : ℕ) : L.Major (fun i ↦ A i ^ n) := by
  induction n with
  | zero => simpa only [pow_zero] using (Major.const (L := L) zero_le_one)
  | succ n ih => simpa only [pow_succ] using ih.mul a

theorem Jet.chord (h : L.Jet f) :
    ∃ C ≥ (0 : ℝ), ∃ k : ℕ, ∀ i, ∀ a b : ℝ, 0 < b → b ≤ a →
      a ∈ L.steps i → -b ∈ L.steps i →
      b * (f i 0 - f i a) + a * (f i 0 - f i (-b)) ≤
        b * a ^ 2 * (C * L.weight i ^ k) := by
  obtain ⟨A, ⟨ha, C, hc, k, H⟩, he⟩ := h
  refine ⟨2 * C, by positivity, k, fun i a b hb hab hu hv ↦ ?_⟩
  obtain ⟨d, hd⟩ := he i
  have h₁ := (abs_le.mp (hd a hu).2.2).1
  have h₂ := (abs_le.mp (hd (-b) hv).2.2).1
  have h₃ := mul_nonneg (mul_nonneg (mul_nonneg (ha i) hb.le) (hb.le.trans hab))
    (sub_nonneg.mpr hab)
  linarith only [mul_le_mul_of_nonneg_left h₁ hb.le,
    mul_le_mul_of_nonneg_left h₂ (hb.le.trans hab), h₃,
    mul_le_mul_of_nonneg_left (H i) (mul_nonneg hb.le (sq_nonneg a))]

end Lines
end
end Asymptotics.Face
