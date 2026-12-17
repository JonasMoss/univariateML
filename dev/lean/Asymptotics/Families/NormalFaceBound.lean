module

public import Asymptotics.Families.NormalFaceReport

set_option linter.style.header false

/-! # Quantitative approximation of the joint convolution report

On a moment event of radius R divided by the square root of the sample
size, and with bounded scaled score, the projected shape trial eventually
lies in each fixed box. The optimizer inequality then gives a simultaneous
bound for the five reported coordinates. The scale coordinate also needs
a quadratic correction for replacing the sample SD by a raw moment.

## Deviations

The comparison is deterministic. It uses the exact selection rule and
localization encoded in Optimal.
-/

@[expose] public section
open Real
namespace Asymptotics.NormalFaceFit
open BoundaryQuadratic

variable {n k : ℕ} {x : Fin n → ℝ} {gain : ℝ → ℝ → ℝ → ℝ}
  {p : Point} {a z b C r δ c ε R B : ℝ}

private theorem proj_scale (b z : ℝ) {u : ℝ} (hu : 0 ≤ u) :
    projected b (u * z) = u * projected b z := by
  unfold projected
  rw [← mul_div_assoc, mul_max_of_nonneg _ _ hu, mul_zero]

private theorem raw_sd (h : Comparison x a gain k b C r z δ) :
    |scale x a - 1 - (second x - 1) / 2| ≤ 3 * r ^ 2 := by
  obtain ⟨_, he, ha, hs⟩ := h.normal_fit
  have h₁ := pow_le_pow_left₀ (abs_nonneg _) ha 2
  have h₂ := pow_le_pow_left₀ (abs_nonneg _) hs 2
  rw [sq_abs] at h₁ h₂
  rw [abs_le]
  constructor <;> nlinarith [sq_nonneg (scale x a - 1), sq_nonneg a]

private theorem opt_bound (h : Comparison x a gain k b C r z δ)
    (ho : Optimal x a z gain δ p) (hk : 0 < k) (hb : 0 < b)
    (hc : 0 < c) (hc₀ : c ≤ 1 / 16) (hbc : c ≤ b)
    (he : 8 * (4 * C * δ) ≤ c) (ht : projected b z ≤ δ ^ k) :
    let w := projected b z
    let d := |p.1 - a| + |p.2.1 - scale x a|
    let e := 4 * C * δ * ((4 * r) ^ 2 + w ^ 2)
    let g := if p.2.2 = 0 then 0 else excess x a gain p.1 p.2.1 p.2.2
    c * (d ^ 2 + (p.2.2 ^ k - w) ^ 2) ≤ 12 * e ∧ |g - b * w ^ 2| ≤ 5 * e := by
  have hd := h.radius_nonneg
  have hC := h.constant_pos
  have hw : 0 ≤ projected b z := div_nonneg (le_max_right _ _) (by positivity)
  obtain ⟨hi, hp | ⟨ha,hm,hs,hp,hpt,hn,hopt⟩⟩ := ho
  · subst p
    have hz : z ≤ 0 := by
      by_cases hn : n = 0
      · subst n
        have hh := h.second_le
        simp [second] at hh
        linarith [h.small,h.radius]
      exact nonpos_of_mul_nonpos_right (hi.mp rfl) (by positivity)
    simp only [projected, max_eq_right hz, zero_div, sub_self, abs_zero, zero_pow hk.ne',
      add_zero, zero_pow (by decide : 2 ≠ 0), ite_true, mul_zero]
    constructor <;> positivity
  · let t₀ := (projected b z) ^ ((k : ℝ)⁻¹)
    have hp₀ : t₀ ^ k = projected b z := rpow_inv_natCast_pow hw hk.ne'
    have ht₀ : t₀ ≤ δ := le_of_pow_le_pow_left₀ hk.ne' hd (hp₀.le.trans ht)
    simp only [ite_eq_right hp.ne']
    exact h.optimizer hc hc₀ hbc he ha hm hs hp hpt hp₀
      (rpow_nonneg hw _) ht₀ hk hn (fun tpos => hopt t₀ tpos ht₀)

private theorem coord_bound {u d w e : ℝ} (_hu : 0 < u) (hc : 0 < c) (hε : 0 < ε)
    (he : c * (d ^ 2 + w ^ 2) ≤ 12 * e) (ht : 12 * (u ^ 2 * e) < c * (ε / 2) ^ 2) :
    u * |d| < ε / 2 ∧ u * |w| < ε / 2 := by
  have h := mul_le_mul_of_nonneg_left he (sq_nonneg u)
  have h₁ : (u * |d|) ^ 2 + (u * |w|) ^ 2 < (ε / 2) ^ 2 := by
    rw [mul_pow, mul_pow, sq_abs, sq_abs]
    apply lt_of_mul_lt_mul_left _ hc.le
    nlinarith only [h, ht]
  constructor <;> nlinarith only [h₁, hε, sq_nonneg (u * |d|), sq_nonneg (u * |w|)]

theorem report_bound (h : Comparison x a gain k b C r z δ)
    (ho : Optimal x a z gain δ p) (hk : 0 < k) (hb : 0 < b)
    (hc : 0 < c) (hc₀ : c ≤ 1 / 16) (hbc : c ≤ b)
    (he : 8 * (4 * C * δ) ≤ c) (hn : 0 < n) (hε : 0 < ε)
    (hr : √(n : ℝ) * r = R) (hz : |√(n : ℝ) * z| ≤ B)
    (ht : B / (2 * b) ≤ √(n : ℝ) * δ ^ k)
    (hv : 3 * R ^ 2 < √(n : ℝ) * (ε / 2))
    (hd : 12 * (4 * C * δ * ((4 * R) ^ 2 + (B / (2 * b)) ^ 2)) < c * (ε / 2) ^ 2)
    (hg : 10 * (4 * C * δ * ((4 * R) ^ 2 + (B / (2 * b)) ^ 2)) < ε) :
    ‖report x a gain k p - proxy x a z b‖ < ε := by
  let u := √(n : ℝ)
  have hu : 0 < u := by unfold u; positivity
  have hu₂ : u ^ 2 = n := sq_sqrt (by positivity)
  let w := projected b z
  let e := 4 * C * δ * ((4 * r) ^ 2 + w ^ 2)
  have hw : 0 ≤ w := div_nonneg (le_max_right _ _) (by positivity)
  have hw' : u * w ≤ B / (2 * b) := by
    rw [show u * w = projected b (u * z) from (proj_scale _ _ hu.le).symm]
    exact div_le_div_of_nonneg_right (max_le (le_trans (le_abs_self _) hz)
      ((abs_nonneg _).trans hz)) (by positivity)
  have hp : projected b z ≤ δ ^ k := le_of_mul_le_mul_left (hw'.trans ht) hu
  have he' : u ^ 2 * e ≤ 4 * C * δ * ((4 * R) ^ 2 + (B / (2 * b)) ^ 2) := by
    have := h.constant_pos
    have := h.radius_nonneg
    calc
      _ = 4 * C * δ * ((4 * (u * r)) ^ 2 + (u * w) ^ 2) := by unfold e; ring
      _ ≤ _ := by
        rw [show u * r = R from hr]
        gcongr
  obtain ⟨hl,hl'⟩ := opt_bound h ho hk hb hc hc₀ hbc he hp
  have h₁ : 12 * (u ^ 2 * e) < c * (ε / 2) ^ 2 := by linarith only [he',hd]
  obtain ⟨hd',hw''⟩ := coord_bound hu hc hε hl h₁
  rw [abs_of_nonneg (add_nonneg (abs_nonneg _) (abs_nonneg _)), mul_add] at hd'
  have hsd : u * |scale x a - 1 - (second x - 1) / 2| < ε / 2 := by
    apply (mul_le_mul_of_nonneg_left (raw_sd h) hu.le).trans_lt
    apply lt_of_mul_lt_mul_left _ hu.le
    rw [← hr] at hv
    nlinarith only [hv, show u = √(n : ℝ) by rfl]
  simp only [report, proxy, Prod.norm_def, Prod.fst_sub, Prod.snd_sub, Real.norm_eq_abs,
    max_lt_iff, ← ho.1, sub_self, abs_zero, proj_scale b z (sqrt_nonneg (n : ℝ))]
  refine ⟨?_, ?_, ?_, hε, ?_⟩
  · rw [← mul_sub, abs_mul, abs_of_pos hu]
    change u * |p.1 - a| < ε
    linarith [mul_nonneg hu.le (abs_nonneg (p.2.1 - scale x a))]
  · rw [mul_div_assoc, ← mul_sub, abs_mul, abs_of_pos hu]
    have htri := abs_add_le (p.2.1 - scale x a) (scale x a - 1 - (second x - 1) / 2)
    rw [show p.2.1 - scale x a + (scale x a - 1 - (second x - 1) / 2) =
      p.2.1 - 1 - (second x - 1) / 2 by ring] at htri
    apply (mul_le_mul_of_nonneg_left htri hu.le).trans_lt
    linarith [mul_nonneg hu.le (abs_nonneg (p.1 - a))]
  · rw [← mul_sub,abs_mul,abs_of_pos hu]
    exact hw''.trans (half_lt_self hε)
  · let g := if p.2.2 = 0 then 0 else excess x a gain p.1 p.2.1 p.2.2
    change |2 * (n : ℝ) * g - 2 * b * (u * w) ^ 2| < ε
    rw [← hu₂, show 2 * u ^ 2 * g - 2 * b * (u * w) ^ 2 = 2 * u ^ 2 * (g - b * w ^ 2) by ring,
      abs_mul, abs_of_nonneg (by positivity : 0 ≤ 2 * u ^ 2)]
    have H : |g - b * w ^ 2| ≤ 5 * e := hl'
    nlinarith only [mul_le_mul_of_nonneg_left H (sq_nonneg u), he', hg]

end Asymptotics.NormalFaceFit
