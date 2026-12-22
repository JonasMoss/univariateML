module

public import UnivariateML.Family.Cauchy
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint Cauchy score certificates

Compare the fitted density with any rival by bounding the log ratio below
by a linear combination of the two score components. The midpoint of the
logarithm chord is zero because the endpoint product is one.

## Deviations
These results concern exact arithmetic. No fixed point theorem or bound
on positive-radius disks is assumed for the stationary-point certificate.
-/

@[expose] public section

namespace UnivariateML.Cauchy

open Real Set

variable {n : ℕ}

private theorem chord {A L : ℝ} (hA : 0 < A) (hL : 0 ≤ L)
    (h : A ^ 2 - L ^ 2 = 1) :
    ∃ k : ℝ, ∀ z : ℝ, z ^ 2 ≤ L ^ 2 → k * z ≤ log (A + z) := by
  have hp : 0 < A + L := by positivity
  have hl : 0 < A - L := by nlinarith
  rcases hL.eq_or_lt with rfl | hL
  · have hA1 : A = 1 := by nlinarith
    refine ⟨0, fun z hz ↦ ?_⟩
    have hz' : z = 0 := by nlinarith
    simp [hA1, hz']
  refine ⟨log (A + L) / L, fun z hz ↦ ?_⟩
  have he : log (A - L) + log (A + L) = 0 := by
    rw [← Real.log_mul hl.ne' hp.ne', show (A - L) * (A + L) = 1 by nlinarith,
      Real.log_one]
  let u := (L - z) / (2 * L)
  let v := (L + z) / (2 * L)
  have hu : 0 ≤ u := div_nonneg (by nlinarith) (by positivity)
  have hv : 0 ≤ v := div_nonneg (by nlinarith) (by positivity)
  have huv : u + v = 1 := by dsimp [u, v]; field_simp; ring
  have hc := strictConcaveOn_log_Ioi.concaveOn.2 hl hp hu hv huv
  simp only [smul_eq_mul] at hc
  have hx : u * (A - L) + v * (A + L) = A + z := by
    dsimp [u, v]; field_simp; ring
  rw [hx, show log (A - L) = -log (A + L) by linarith] at hc
  convert hc using 1
  dsimp [u, v]; field_simp; ring

private theorem unit_chord {A B C : ℝ} (hA : 0 < A)
    (h : A ^ 2 - (B ^ 2 + C ^ 2) = 1) :
    ∃ k : ℝ, ∀ u v : ℝ, u ^ 2 + v ^ 2 = 1 →
      k * (B * u + C * v) ≤ log (A + (B * u + C * v)) := by
  have hs := Real.sq_sqrt (show 0 ≤ B ^ 2 + C ^ 2 by positivity)
  obtain ⟨k, hk⟩ := chord hA (Real.sqrt_nonneg (B ^ 2 + C ^ 2)) (by rw [hs, h])
  refine ⟨k, fun u v huv ↦ hk _ ?_⟩
  rw [hs]
  nlinarith only [sq_nonneg (B * v - C * u),
    congrArg (fun t : ℝ ↦ (B ^ 2 + C ^ 2) * t) huv]

/-- The two summands are the location and scale scores multiplied by scale. -/
theorem joint_of_scores {x : Fin n → ℝ} {m s : ℝ} (hs : 0 < s)
    (hm : ∑ i, 2 * s * (x i - m) / ((x i - m) ^ 2 + s ^ 2) = 0)
    (ht : ∑ i, ((x i - m) ^ 2 - s ^ 2) / ((x i - m) ^ 2 + s ^ 2) = 0) :
    IsMaxOn (fun p ↦ logLik x p.1 p.2) domain (m, s) := by
  rintro ⟨l, t⟩ hp
  have htp : 0 < t := hp.2
  let A := (s ^ 2 + t ^ 2 + (l - m) ^ 2) / (2 * s * t)
  let B := -(l - m) / t
  let C := (s ^ 2 - t ^ 2 - (l - m) ^ 2) / (2 * s * t)
  let u := fun i ↦ 2 * s * (x i - m) / ((x i - m) ^ 2 + s ^ 2)
  let v := fun i ↦ ((x i - m) ^ 2 - s ^ 2) / ((x i - m) ^ 2 + s ^ 2)
  have hA : 0 < A := by dsimp [A]; positivity
  have hd : A ^ 2 - (B ^ 2 + C ^ 2) = 1 := by
    dsimp [A, B, C]; field_simp; ring
  obtain ⟨k, hk⟩ := unit_chord hA hd
  have step (i : Fin n) :
      k * (B * u i + C * v i) ≤ logDensity m s (x i) - logDensity l t (x i) := by
    have hu : 0 < (x i - m) ^ 2 + s ^ 2 := by positivity
    have hv : 0 < (x i - l) ^ 2 + t ^ 2 := by positivity
    have hunit : u i ^ 2 + v i ^ 2 = 1 := by
      dsimp [u, v]; field_simp; ring
    have hr : A + (B * u i + C * v i) =
        s * ((x i - l) ^ 2 + t ^ 2) / (t * ((x i - m) ^ 2 + s ^ 2)) := by
      dsimp [A, B, C, u, v]; field_simp; ring
    apply (hk _ _ hunit).trans
    rw [hr, Real.log_div (mul_pos hs hv).ne' (mul_pos htp hu).ne',
      Real.log_mul hs.ne' hv.ne', Real.log_mul htp.ne' hu.ne',
      logDensity, logDensity, show (m - x i) ^ 2 = (x i - m) ^ 2 by ring,
      show (l - x i) ^ 2 = (x i - l) ^ 2 by ring]
    exact le_of_eq (by ring)
  have he := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦ step i
  change (∑ i, u i) = 0 at hm
  change (∑ i, v i) = 0 at ht
  rw [← Finset.mul_sum, Finset.sum_add_distrib, ← Finset.mul_sum, ← Finset.mul_sum,
    hm, ht, Finset.sum_sub_distrib] at he
  exact sub_nonneg.mp (by simpa only [mul_zero, add_zero, logLik] using he)

/-- Exact radius-zero disk certificate. The two rational sums are the real
part and the imaginary part divided by scale of the first disk moment.
The strict half-mass check ensures uniqueness. -/
theorem joint_of_moment_zero {x : Fin n → ℚ} {m q : ℚ} (hq : 0 < q)
    (ha : ∑ i, ((x i - m) ^ 2 - q) / ((x i - m) ^ 2 + q) = 0)
    (hb : ∑ i, -2 * (x i - m) / ((x i - m) ^ 2 + q) = 0)
    (hn : 0 < n) (hx : ∀ a, 2 * multiplicity (fun i ↦ (x i : ℝ)) a < n) :
    let L := fun p : ℝ × ℝ ↦ logLik (fun i ↦ (x i : ℝ)) p.1 p.2
    ((m : ℝ), sqrt q) ∈ domain ∧ IsMaxOn L domain ((m : ℝ), sqrt q) ∧
      ∀ p ∈ domain, IsMaxOn L domain p → p = ((m : ℝ), sqrt q) := by
  intro L
  have hq' : 0 < (q : ℝ) := by exact_mod_cast hq
  have hs := Real.sqrt_pos.mpr hq'
  have hp : ((m : ℝ), sqrt q) ∈ domain := ⟨mem_univ _, hs⟩
  have hm : IsMaxOn L domain ((m : ℝ), sqrt q) := by
    apply joint_of_scores hs
    · have hz : ∑ i, -2 * ((x i : ℝ) - m) / (((x i : ℝ) - m) ^ 2 + (q : ℝ)) = 0 := by
        exact_mod_cast hb
      rw [Real.sq_sqrt hq'.le, ← mul_zero (-sqrt (q : ℝ)), ← hz, Finset.mul_sum]
      apply Finset.sum_congr rfl
      intro i _
      ring
    · rw [Real.sq_sqrt hq'.le]
      exact_mod_cast ha
  refine ⟨hp, hm, fun p h d ↦ ?_⟩
  exact (jointMLE hn _ hx).unique ⟨h, d⟩ ⟨hp, hm⟩

/-- A one-dimensional alternative to the fixed point step. Along a ray of
the disk, let w be the projection of each unit vector onto the ray. U and V
bound the first two projected moments. A positive-radius certificate excludes
any radial stationary point beyond that radius. -/
theorem radial_bound {w : Fin n → ℝ} {r d U V : ℝ}
    (hn : 0 < n) (hr : 0 < r) (hd : d < 1)
    (hV : 0 ≤ V) (hV' : V ≤ n) (hw : ∀ i, (w i) ^ 2 ≤ 1)
    (h₁ : ∑ i, w i ≤ U) (h₂ : (n : ℝ) - V ≤ ∑ i, 2 * (1 - (w i) ^ 2))
    (hcert : U + r * V ≤ n * r - 2 * n * r ^ 2 / (1 - r))
    (hstationary : ∑ i, w i =
      ∑ i, 2 * d * (1 - (w i) ^ 2) / (1 + d ^ 2 - 2 * d * w i)) : d ≤ r := by
  by_contra! h
  have hd' := hr.trans h
  have hnr : 0 < (n : ℝ) := by exact_mod_cast hn
  have hdR : r / (1 + r) ^ 2 ≤ d / (1 + d) ^ 2 := by
    rw [div_le_div_iff₀ (by positivity) (by positivity)]
    have hm : 0 < 1 - r * d := by nlinarith
    nlinarith only [mul_nonneg (sub_nonneg.mpr h.le) hm.le]
  have lo : (n - V) * (r / (1 + r) ^ 2) ≤ U := by
    apply le_trans _ h₁
    rw [hstationary]
    apply le_trans (mul_le_mul h₂ hdR (by positivity) (by linarith))
    rw [Finset.sum_mul]
    refine Finset.sum_le_sum fun i _ ↦ ?_
    have hw' := hw i
    have hp : 0 < 1 + d ^ 2 - 2 * d * w i := by
      nlinarith [mul_nonneg hd'.le (show 0 ≤ 1 - w i by nlinarith),
        sq_pos_of_ne_zero (sub_ne_zero.mpr hd.ne)]
    rw [← mul_div_assoc]
    apply le_trans _ (div_le_div_of_nonneg_left
      (show 0 ≤ 2 * d * (1 - (w i) ^ 2) by
        exact mul_nonneg (by positivity) (by linarith)) hp
      (show 1 + d ^ 2 - 2 * d * w i ≤ (1 + d) ^ 2 by
        nlinarith [mul_nonneg hd'.le (show 0 ≤ 1 + w i by nlinarith)]))
    exact le_of_eq (by ring)
  have hrR : r - 2 * r ^ 2 ≤ r / (1 + r) ^ 2 := by
    rw [le_div_iff₀ (by positivity)]
    nlinarith only [show 0 ≤ r ^ 3 by positivity, show 0 ≤ r ^ 4 by positivity]
  have hh := (mul_le_mul_of_nonneg_left hrR (sub_nonneg.mpr hV')).trans lo
  have hc : 2 * (n : ℝ) * r ^ 2 < 2 * n * r ^ 2 / (1 - r) := by
    rw [lt_div_iff₀ (by linarith)]
    nlinarith only [show 0 < (n : ℝ) * r ^ 3 by positivity]
  nlinarith only [hh, hc, hcert, mul_nonneg hV (sq_nonneg r)]

/-- Rational replay of the two-modulus disk inequality. The side condition
on the gap is essential when squaring the second time. -/
theorem disk_gap_iff {u v h : ℝ} (hu : 0 ≤ u) (hv : 0 ≤ v) (hh : 0 ≤ h) :
    u + v ≤ h ↔
    0 ≤ h ^ 2 - u ^ 2 - v ^ 2 ∧
      4 * u ^ 2 * v ^ 2 ≤ (h ^ 2 - u ^ 2 - v ^ 2) ^ 2 := by
  have hs : u + v ≤ h ↔ 2 * u * v ≤ h ^ 2 - u ^ 2 - v ^ 2 := by
    rw [← sq_le_sq₀ (add_nonneg hu hv) hh]
    constructor <;> intro h <;> nlinarith
  rw [hs, show 4 * u ^ 2 * v ^ 2 = (2 * u * v) ^ 2 by ring]
  have hpos : 0 ≤ 2 * u * v := by positivity
  exact ⟨fun e ↦ ⟨hpos.trans e, (sq_le_sq₀ hpos (hpos.trans e)).mpr e⟩,
    fun e ↦ (sq_le_sq₀ hpos e.1).mp e.2⟩

end UnivariateML.Cauchy
