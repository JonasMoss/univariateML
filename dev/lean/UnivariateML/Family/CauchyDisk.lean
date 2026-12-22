module

public import UnivariateML.Family.CauchyChord
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint Cauchy localization by two moments

At a maximum the sum of the reciprocal density ratios equals n times
their common constant term. This gives radial stationarity directly in
real coordinates, without a complex argument or a fixed point theorem.

## Deviations
These real inequalities concern localization. They do not verify the
Python code, rational decoding or the final binary64 cell comparisons.
-/

@[expose] public section

namespace UnivariateML.Cauchy.Disk

open Real Set

variable {n : ℕ} {x : Fin n → ℝ} {m s l t : ℝ}

noncomputable def u (m s y : ℝ) := 2 * s * (y - m) / ((m - y) ^ 2 + s ^ 2)
noncomputable def v (m s y : ℝ) := ((m - y) ^ 2 - s ^ 2) / ((m - y) ^ 2 + s ^ 2)

theorem scores (hs : 0 < s) (h : IsMaxOn (fun p ↦ logLik x p.1 p.2) domain (m, s)) :
    (∑ i, u m s (x i)) = 0 ∧ (∑ i, v m s (x i)) = 0 := by
  have hd (y : ℝ) : 0 < (m - y) ^ 2 + s ^ 2 := by positivity
  have hl : HasDerivAt (fun z ↦ logLik x z s) (∑ i, u m s (x i) / s) m := by
    unfold logLik
    apply HasDerivAt.fun_sum
    intro i _
    have d := (((((hasDerivAt_id' m).sub_const (x i)).pow 2).add_const (s ^ 2)).log
      (hd (x i)).ne').const_sub (log s - log π)
    convert d using 1
    · rfl
    unfold u
    norm_num
    field_simp [hd (x i)]
    ring
  have ht : HasDerivAt (fun z ↦ logLik x m z) (∑ i, v m s (x i) / s) s := by
    unfold logLik
    apply HasDerivAt.fun_sum
    intro i _
    have d := ((hasDerivAt_log hs.ne').sub_const (log π)).sub
      ((((hasDerivAt_id' s).pow 2).const_add ((m - x i) ^ 2)).log (hd (x i)).ne')
    convert d using 1
    · rfl
    unfold v
    norm_num
    field_simp [hd (x i)]
    ring
  have h₁ : IsMaxOn (fun z ↦ logLik x z s) univ m := fun z _ ↦
    h (show (z, s) ∈ domain from ⟨mem_univ _, hs⟩)
  have h₂ : IsMaxOn (fun z ↦ logLik x m z) (Ioi 0) s := fun z hz ↦
    h (show (m, z) ∈ domain from ⟨mem_univ _, hz⟩)
  have e₁ := (h₁.isLocalMax Filter.univ_mem).hasDerivAt_eq_zero hl
  have e₂ := (h₂.isLocalMax (Ioi_mem_nhds hs)).hasDerivAt_eq_zero ht
  rw [← Finset.sum_div, div_eq_zero_iff] at e₁ e₂
  exact ⟨e₁.resolve_right hs.ne', e₂.resolve_right hs.ne'⟩

noncomputable def A (m s l t : ℝ) := (s ^ 2 + t ^ 2 + (l - m) ^ 2) / (2 * s * t)
noncomputable def B (m _s l t : ℝ) := -(l - m) / t
noncomputable def C (m s l t : ℝ) := (s ^ 2 - t ^ 2 - (l - m) ^ 2) / (2 * s * t)
noncomputable def ratio (m s l t y : ℝ) := s * ((l - y) ^ 2 + t ^ 2) / (t * ((m - y) ^ 2 + s ^ 2))

private theorem expand (hs : 0 < s) (ht : 0 < t) (y : ℝ) :
    ratio m s l t y = A m s l t + B m s l t * u m s y + C m s l t * v m s y := by
  have hp : 0 < (m - y) ^ 2 + s ^ 2 := by positivity
  unfold ratio A B C u v
  field_simp
  ring

private theorem inverse_sum (hs : 0 < s) (ht : 0 < t)
    (h : IsMaxOn (fun p ↦ logLik x p.1 p.2) domain (l, t)) :
    ∑ i, ((ratio m s l t (x i))⁻¹ - A m s l t) = 0 := by
  obtain ⟨h₁, h₂⟩ := scores ht h
  have e (i : Fin n) : (ratio m s l t (x i))⁻¹ - A m s l t =
      B l t m s * u l t (x i) + C l t m s * v l t (x i) := by
    rw [show (ratio m s l t (x i))⁻¹ = ratio l t m s (x i) from inv_div _ _,
      expand ht hs, show A m s l t = A l t m s by unfold A; ring]
    ring
  simp only [e, Finset.sum_add_distrib, ← Finset.mul_sum, h₁, h₂, mul_zero, add_zero]

private theorem project {a b c d S : ℝ}
    (h : a ^ 2 + b ^ 2 = 1) (hs : 0 ≤ S) (hS : c ^ 2 + d ^ 2 ≤ S ^ 2) :
    a*c + b*d ≤ S := by
  have hh : (a*c + b*d)^2 ≤ S^2 := by
    nlinarith only [sq_nonneg (a*d-b*c), hS,
      congrArg (fun z ↦ z * (c^2+d^2)) h]
  nlinarith

private theorem projection {a b U V : ℝ} {f g : Fin n → ℝ}
    (hab : a ^ 2 + b ^ 2 = 1) (h : ∀ i, (f i) ^ 2 + (g i) ^ 2 = 1)
    (hu : 0 ≤ U) (hv : 0 ≤ V)
    (hU : (∑ i, f i) ^ 2 + (∑ i, g i) ^ 2 ≤ U ^ 2)
    (hV : (∑ i, ((f i) ^ 2 - (g i) ^ 2)) ^ 2 + (∑ i, 2 * f i * g i) ^ 2 ≤ V ^ 2) :
    let w := fun i ↦ a * f i + b * g i
    (∀ i, (w i)^2 ≤ 1) ∧ (∑ i, w i) ≤ U ∧ (n : ℝ) - V ≤ ∑ i, 2 * (1 - (w i)^2) := by
  intro w
  refine ⟨fun i ↦ ?_, ?_, ?_⟩
  · have he : (w i)^2 + (a * g i - b * f i)^2 = 1 := by
      calc
        _ = (a^2 + b^2) * ((f i)^2 + (g i)^2) := by dsimp [w]; ring
        _ = 1 := by rw [hab, h, one_mul]
    nlinarith
  · unfold w
    rw [Finset.sum_add_distrib, ← Finset.mul_sum, ← Finset.mul_sum]
    exact project hab hu hU
  · have hh : (a^2-b^2)^2 + (2*a*b)^2 = 1 := by
      rw [show (a^2-b^2)^2 + (2*a*b)^2 = (a^2+b^2)^2 by ring, hab, one_pow]
    have e (i : Fin n) : 2 * (1 - (w i)^2) =
        1 - ((a^2-b^2)*((f i)^2 - (g i)^2) + (2*a*b)*(2 * f i * g i)) := by
      dsimp [w]
      linear_combination -(congrArg (fun z ↦ z * ((f i)^2 + (g i)^2)) hab) - h i
    simp_rw [e]
    rw [Finset.sum_sub_distrib, Finset.sum_add_distrib, ← Finset.mul_sum, ← Finset.mul_sum,
      Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, mul_one]
    exact sub_le_sub_left (project hh hv hV) _

private theorem step {w d : ℝ} (hd : 0 < d) (hd' : d < 1) (hw : w ^ 2 ≤ 1) :
    w - 2*d*(1-w^2)/(1+d^2-2*d*w) =
      (((1+d^2)/(1-d^2) - 2*d/(1-d^2)*w)⁻¹ - (1+d^2)/(1-d^2)) /
      (2*d/(1-d^2)) := by
  have hp : 0 < 1+d^2-2*d*w := by
    nlinarith [mul_nonneg hd.le (show 0 ≤ 1-w by nlinarith), sq_pos_of_ne_zero
      (sub_ne_zero.mpr hd'.ne)]
  have hx : 0 < 1-d^2 := by nlinarith
  rw [show (1+d^2)/(1-d^2) - 2*d/(1-d^2)*w = (1+d^2-2*d*w)/(1-d^2) by ring, inv_div]
  generalize hq : 1+d^2-2*d*w = q at hp ⊢
  field_simp
  rw [← hq]
  ring
theorem localized {r U V : ℝ} (hn : 0 < n) (hs : 0 < s) (ht : 0 < t)
    (h : IsMaxOn (fun p ↦ logLik x p.1 p.2) domain (l, t))
    (hr : 0 < r) (hu : 0 ≤ U) (hv : 0 ≤ V) (hv' : V ≤ n)
    (hU : (∑ i, u m s (x i)) ^ 2 + (∑ i, v m s (x i)) ^ 2 ≤ U ^ 2)
    (hV : (∑ i, ((u m s (x i)) ^ 2 - (v m s (x i)) ^ 2)) ^ 2 +
        (∑ i, 2 * u m s (x i) * v m s (x i)) ^ 2 ≤ V ^ 2)
    (hc : U + r * V ≤ n * r - 2 * n * r ^ 2 / (1 - r)) :
    (l-m) ^ 2 + (t-s) ^ 2 ≤ r ^ 2 * ((l-m) ^ 2 + (t+s) ^ 2) := by
  let a := A m s l t
  let b := B m s l t
  let c := C m s l t
  let L := sqrt (b^2+c^2)
  have hL : L^2 = b^2+c^2 := Real.sq_sqrt (by positivity)
  have ha : 0 < a := by dsimp [a, A]; positivity
  have hA : a^2 - L^2 = 1 := by
    rw [hL]; dsimp [a, b, c, A, B, C]; field_simp; ring
  let d := L / (a+1)
  have hd : d < 1 := (div_lt_one (by positivity)).mpr (by nlinarith)
  have hd0 : 0 ≤ d := div_nonneg (Real.sqrt_nonneg _) (by positivity)
  have hd2 : d^2 * (a+1) = a-1 := by
    dsimp [d]; field_simp; nlinarith only [hA]
  have goal (hbound : d ≤ r) :
      (l-m)^2 + (t-s)^2 ≤ r^2 * ((l-m)^2 + (t+s)^2) := by
    have hh := hd2.ge.trans (mul_le_mul_of_nonneg_right
      (pow_le_pow_left₀ hd0 hbound 2) (show 0 ≤ a + 1 by positivity))
    have hh' := hh
    dsimp [a, A] at hh'
    field_simp at hh'
    linarith only [hh']
  rcases (Real.sqrt_nonneg (b^2+c^2)).eq_or_lt with hz | hp
  · apply goal; simp [d, L, ← hz, hr.le]
  change 0 < L at hp
  let f := fun i ↦ u m s (x i)
  let g := fun i ↦ v m s (x i)
  let w := fun i ↦ (-b/L) * f i + (-c/L) * g i
  have hab : (-b/L)^2 + (-c/L)^2 = 1 := by field_simp; nlinarith only [hL]
  have hu' (i : Fin n) : (f i)^2 + (g i)^2 = 1 := by
    have hpos : 0 < (m - x i)^2 + s^2 := by positivity
    unfold f g u v
    field_simp
    ring
  obtain ⟨hw, h₁, h₂⟩ := projection hab hu' hu hv hU hV
  apply goal
  apply radial_bound hn hr hd hv hv' hw h₁ h₂ hc
  have hx : 0 < 1-d^2 := by nlinarith
  have ha' : (1+d^2)/(1-d^2) = a := by
    rw [div_eq_iff hx.ne']; nlinarith only [hd2]
  have hL' : 2*d/(1-d^2) = L := by
    have e : d * (a+1) = L := div_mul_cancel₀ _ (by positivity)
    rw [div_eq_iff hx.ne']
    linear_combination d * hd2 + (1 - d^2) * e
  have he (i : Fin n) :
      w i - 2*d*(1-(w i)^2)/(1+d^2-2*d*w i) =
      ((ratio m s l t (x i))⁻¹ - a)/L := by
    rw [step (div_pos hp (by positivity) : 0 < d) hd (hw i), ha', hL', expand hs ht]
    have heq : a - L * w i = a + b * f i + c * g i := by
      dsimp [w]; field_simp; ring
    rw [heq]
  have hs' := Finset.sum_congr (rfl : (Finset.univ : Finset (Fin n)) = Finset.univ) (fun i _ ↦ he i)
  rw [Finset.sum_sub_distrib, ← Finset.sum_div, inverse_sum (m := m) hs ht h, zero_div] at hs'
  exact sub_eq_zero.mp hs'


/-- Convert the disk inequality to both coordinate intervals used in replay. -/
theorem box {r : ℝ} (hs : 0 < s) (ht : 0 < t) (hr : 0 ≤ r) (hr' : r < 1)
    (h : (l - m) ^ 2 + (t - s) ^ 2 ≤ r ^ 2 * ((l - m) ^ 2 + (t + s) ^ 2)) :
    |l - m| ≤ 2 * s * r / (1 - r) ∧ t ∈ Icc (s * (1 - r) / (1 + r)) (s * (1 + r) / (1 - r)) := by
  have h1 : 0 < 1-r := by linarith
  have h2 : 0 < 1+r := by positivity
  have h3 : 0 ≤ 1-r^2 := by nlinarith
  have hh : (t-s)^2 ≤ (r*(t+s))^2 := by
    nlinarith only [h, mul_nonneg h3 (sq_nonneg (l-m))]
  have hx := (sq_le_sq.mp hh)
  rw [abs_of_nonneg (by positivity : 0 ≤ r*(t+s)), abs_le] at hx
  have hh' : t * (1-r) ≤ s * (1+r) := by linarith
  refine ⟨?_, (div_le_iff₀ h2).mpr (by linarith), (le_div_iff₀ h1).mpr hh'⟩
  rw [le_div_iff₀ h1, ← abs_of_pos h1, ← abs_mul, abs_le]
  have hp : ((l-m)*(1-r))^2 ≤ (2*s*r)^2 := by
    have hh'' := mul_le_mul_of_nonneg_right hh' (show 0 ≤ 4*s*r^2 by positivity)
    have h4 := mul_le_mul_of_nonneg_left h h1.le
    have h6 : 0 ≤ (1-r)*(1-r^2)*(t-s)^2 := mul_nonneg (mul_nonneg h1.le h3) (sq_nonneg _)
    apply le_of_mul_le_mul_right _ h2
    linarith only [hh'', h4, h6]
  constructor <;> nlinarith [show 0 ≤ 2*s*r by positivity]
end UnivariateML.Cauchy.Disk
