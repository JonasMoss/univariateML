module

public import UnivariateML.Family.AE9EMG

import Mathlib.Analysis.Calculus.LocalExtr.Rolle
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.LinearCombination
import Mathlib.Tactic.NormNum
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-! Fixed-location and fixed-scale EMG with constant positive residuals.

## Deviations

The constant-residual singleton is joined to the fixed-count theorem.
A finite stationary-rate list for general data is open here. -/

@[expose] public section

open Set Filter MeasureTheory Real
open scoped Topology
open UnivariateML.SkewLSGaussian (Φ φ cdf_pos phi_pos phi_formula phi_hasDerivAt
  cdf_hasDerivAt cdf_atBot)
open UnivariateML.SkewLSEMG (density)

namespace UnivariateML.AE14EMG

noncomputable section

private def normalized (d k : ℝ) : ℝ :=
  k * exp (k^2 / 2 - k * d) * Φ (d - k)

private theorem normalized_pos (d : ℝ) {k : ℝ} (hk : 0 < k) : 0 < normalized d k :=
  mul_pos (mul_pos hk (exp_pos _)) (cdf_pos _)

private def residual (d H k : ℝ) : ℝ :=
  Φ (d - k) - H * (exp (-(k^2 / 2 - k * d)) / k)

private theorem residual_eq (d H : ℝ) {k : ℝ} (hk : 0 < k) :
    residual d H k = (normalized d k - H) * (exp (-(k^2 / 2 - k * d)) / k) := by
  unfold residual normalized
  rw [exp_neg]
  field_simp [hk.ne', (exp_pos _).ne']

private theorem residual_deriv (d H : ℝ) {k : ℝ} (hk : 0 < k) :
    HasDerivAt (residual d H)
      (exp (-(k^2 / 2 - k * d)) * (H * (1 + 1 / k^2 - d / k) - φ d)) k := by
  let e (v : ℝ) := -(v^2 / 2 - v * d)
  have he : HasDerivAt e (d - k) k := by
    convert ((((hasDerivAt_id k).pow 2).div_const 2).sub
      ((hasDerivAt_id k).mul_const d)).neg using 1
    · funext v
      simp only [e, Pi.neg_apply, Pi.sub_apply, Pi.pow_apply, id_eq]
    · change d - k = -(2 * k^1 * 1 / 2 - 1 * d)
      ring
  have hΦ := (cdf_hasDerivAt (d - k)).comp k ((hasDerivAt_id k).const_sub d)
  have hφ : φ (d - k) = exp (e k) * φ d := by
    rw [phi_formula, phi_formula, ← mul_left_comm, ← exp_add]
    congr 2
    unfold e
    ring
  have h := hΦ.sub ((he.exp.div (hasDerivAt_id k) hk.ne').const_mul H)
  convert h using 1
  · rfl
  · simp only [id_eq, mul_one, hφ]
    change exp (e k) * (H * (1 + 1 / k^2 - d / k) - φ d) =
      exp (e k) * φ d * -1 - H * ((exp (e k) * (d - k) * k - exp (e k)) / k^2)
    field_simp [hk.ne']
    ring

private theorem normalized_unique (d : ℝ) {p q : ℝ}
    (hp : p ∈ Ioi (0 : ℝ)) (hq : q ∈ Ioi (0 : ℝ))
    (hmp : IsMaxOn (normalized d) (Ioi 0) p)
    (hmq : IsMaxOn (normalized d) (Ioi 0) q) : p = q := by
  wlog hpq : p ≤ q generalizing p q
  · exact (this hq hp hmq hmp (le_of_not_ge hpq)).symm
  by_contra hne
  have hlt := lt_of_le_of_ne hpq hne
  let H := normalized d p
  have hH : 0 < H := normalized_pos d hp
  have hEq : normalized d q = H := (hmp hq).antisymm (hmq hp)
  have hb (k : ℝ) (hk : k ∈ Ioi (0 : ℝ)) : residual d H k ≤ 0 := by
    rw [residual_eq d H hk]
    exact mul_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr (hmp hk))
      (div_nonneg (exp_pos _).le (le_of_lt hk))
  have h0p : residual d H p = 0 := by rw [residual_eq d H hp]; simp [H]
  have h0q : residual d H q = 0 := by rw [residual_eq d H hq, hEq, sub_self, zero_mul]
  have hMax (k : ℝ) (hk : k ∈ Ioi (0 : ℝ)) (h0 : residual d H k = 0) :
      H * (1 + 1 / k^2 - d / k) = φ d := by
    have hm : IsMaxOn (residual d H) (Ioi 0) k := fun l hl ↦
      (hb l hl).trans_eq h0.symm
    have hz := (hm.isLocalMax (isOpen_Ioi.mem_nhds hk)).deriv_eq_zero
    rw [(residual_deriv d H hk).deriv] at hz
    exact sub_eq_zero.mp ((mul_eq_zero.mp hz).resolve_left (exp_pos _).ne')
  obtain ⟨r, hr, hrd⟩ := exists_hasDerivAt_eq_zero hlt
    (fun k hk ↦ (residual_deriv d H (hp.trans_le hk.1)).continuousAt.continuousWithinAt)
    (h0p.trans h0q.symm) (fun k hk ↦ residual_deriv d H (hp.trans hk.1))
  have hr0 : 0 < r := hp.trans hr.1
  have hrEq : H * (1 + 1 / r^2 - d / r) = φ d :=
    sub_eq_zero.mp ((mul_eq_zero.mp hrd).resolve_left (exp_pos _).ne')
  have hpair {a b : ℝ} (hab : a ≠ b)
      (ha : H * (1 + 1 / a^2 - d / a) = φ d)
      (hb : H * (1 + 1 / b^2 - d / b) = φ d) :
      a⁻¹ + b⁻¹ = d := by
    have he := mul_left_cancel₀ hH.ne' (ha.trans hb.symm)
    have hf : (a⁻¹ - b⁻¹) * (a⁻¹ + b⁻¹ - d) = 0 := by
      simp only [div_eq_mul_inv] at he
      linear_combination he
    exact sub_eq_zero.mp ((mul_eq_zero.mp hf).resolve_left
      (sub_ne_zero.mpr (fun h ↦ hab (inv_injective h))))
  have h₁ := hpair hne (hMax p hp h0p) (hMax q hq h0q)
  have h₂ := hpair hr.1.ne (hMax p hp h0p) hrEq
  exact hr.2.ne (inv_injective (by linarith : r⁻¹ = q⁻¹))

private theorem mills_lower (y : ℝ) : y * φ y / (1 + y^2) < Φ (-y) := by
  let G (t : ℝ) := Φ (-t) - t * φ t / (1 + t^2)
  have hφ (t : ℝ) : φ (-t) = φ t := by simp [phi_formula]
  have hG (t : ℝ) : HasDerivAt G (-(2 * φ t) / (1 + t^2)^2) t := by
    have hp : 0 < 1 + t^2 := by positivity
    have h := ((cdf_hasDerivAt (-t)).comp t (hasDerivAt_neg t)).sub
      (((hasDerivAt_id t).mul (phi_hasDerivAt t)).div
        (((hasDerivAt_id t).pow 2).const_add 1) hp.ne')
    change HasDerivAt G _ t at h
    refine h.congr_deriv ?_
    simp only [id_eq, Nat.reduceSub, pow_one, one_mul, hφ, mul_one, Pi.pow_apply, Pi.mul_apply]
    field_simp [hp.ne']
    ring
  have hanti : StrictAnti G := strictAnti_of_deriv_neg (fun t ↦ by
    rw [(hG t).deriv]
    exact div_neg_of_neg_of_pos (neg_neg_of_pos (mul_pos two_pos (phi_pos t))) (by positivity))
  have hphi : Tendsto φ atTop (𝓝 0) := by
    have he := (tendsto_id.atTop_pow₀ (by decide : (2 : ℕ) ≠ 0)).atTop_div_const
      (by norm_num : (0 : ℝ) < 2)
    have h := (tendsto_exp_neg_atTop_nhds_zero.comp he).const_mul (1 / sqrt (2 * π))
    simp only [mul_zero] at h
    refine h.congr fun t ↦ ?_
    simp only [Function.comp_def, id_eq, phi_formula]
  have hfrac : Tendsto (fun t : ℝ ↦ t * φ t / (1 + t^2)) atTop (𝓝 0) := by
    refine squeeze_zero' ?_ ?_ hphi
    · filter_upwards [eventually_ge_atTop (0 : ℝ)] with t ht
      exact div_nonneg (mul_nonneg ht (phi_pos t).le) (by positivity)
    · filter_upwards [eventually_ge_atTop (1 : ℝ)] with t ht
      apply (div_le_iff₀ (by positivity : 0 < 1 + t^2)).mpr
      rw [mul_comm (φ t)]
      have h' := mul_nonneg (sub_nonneg.mpr ht) (by linarith : 0 ≤ t)
      exact mul_le_mul_of_nonneg_right (by nlinarith only [h']) (phi_pos t).le
  have h := (cdf_atBot.comp tendsto_neg_atTop_atBot).sub hfrac
  have hlim : Tendsto G atTop (𝓝 0) := by simpa only [G, Function.comp_def, sub_zero] using h
  have hnon : 0 ≤ G (y + 1) :=
    le_of_tendsto hlim ((eventually_ge_atTop (y + 1)).mono (fun _ ht ↦ hanti.antitone ht))
  exact sub_pos.mp (hnon.trans_lt (hanti (lt_add_one y)))

private theorem normalized_above_normal {d : ℝ} (hd : 0 < d) :
    ∃ k > 0, φ d < normalized d k := by
  let y := 1 / d + 1
  have hy : 0 < y := by dsimp [y]; positivity
  have hk : 0 < d + y := add_pos hd hy
  have hprod : 1 < (d + y) * y / (1 + y^2) := by
    apply (lt_div_iff₀ (by positivity : 0 < 1 + y^2)).mpr
    have h : d * y = 1 + d := by dsimp [y]; field_simp
    nlinarith only [h, hd]
  have hE : exp ((d + y)^2 / 2 - (d + y) * d) * φ y = φ d := by
    rw [phi_formula, phi_formula, ← mul_left_comm, ← exp_add]
    congr 2
    ring
  have h := mul_lt_mul_of_pos_left (mills_lower y)
    (mul_pos hk (exp_pos ((d + y)^2 / 2 - (d + y) * d)))
  refine ⟨d + y, hk, ?_⟩
  have hh : (d + y) * exp ((d + y)^2 / 2 - (d + y) * d) *
      (y * φ y / (1 + y^2)) = φ d * ((d + y) * y / (1 + y^2)) := by
    rw [← hE]
    ring
  rw [hh] at h
  unfold normalized
  rw [show d - (d + y) = -y by ring]
  have hcmp : φ d < φ d * ((d + y) * y / (1 + y^2)) := by
    simpa only [mul_one] using mul_lt_mul_of_pos_left hprod (phi_pos d)
  exact hcmp.trans h

private theorem physical_eq (m s x r : ℝ) (hs : 0 < s) :
    density r m s x = normalized ((x - m) / s) (r * s) / s := by
  unfold density normalized
  rw [show r * s * ((x - m) / s) = r * (x - m) by field_simp]
  field_simp

private theorem positive_constant {n : ℕ} (hn : 0 < n)
    (x : Fin n → ℝ) (m a : ℝ) (ha : m < a) {s : ℝ} (hs : 0 < s) (hx : ∀ i, x i = a) :
    ∃! r, r ∈ Ioi (0 : ℝ) ∧ IsMaxOn (fun t ↦ ∏ i, density t m s (x i)) (Ioi 0) r := by
  let d := (a - m) / s
  have hd : 0 < d := div_pos (sub_pos.mpr ha) hs
  obtain ⟨k, hk, hheight⟩ := normalized_above_normal hd
  have hb : φ d / s ≤ density (k / s) m s a := by
    rw [physical_eq m s a _ hs, div_mul_cancel₀ _ hs.ne']
    exact div_le_div_of_nonneg_right hheight.le hs.le
  have ha' := (SkewLSEMG.held_location_scale_criterion hn x (μ := m) hs).mpr
  have hex : ∃ r ∈ Ioi (0 : ℝ),
      IsMaxOn (fun t ↦ ∏ i, density t m s (x i)) (Ioi 0) r := by
    apply ha'
    refine ⟨k / s, div_pos hk hs, ?_⟩
    exact Finset.prod_le_prod₀ (fun _ _ ↦ div_nonneg (phi_pos _).le hs.le)
      (fun i _ ↦ by rw [hx i]; exact hb)
  apply (AE6Counts.existsUnique_iff_exists ?_).mpr hex
  intro p q hp hq
  have change_max {r : ℝ} (hr : r ∈ Ioi (0 : ℝ))
      (hm : IsMaxOn (fun t ↦ ∏ i, density t m s (x i)) (Ioi 0) r) :
      IsMaxOn (normalized d) (Ioi 0) (r * s) := by
    intro t ht
    have h := hm (show t / s ∈ Ioi (0 : ℝ) from div_pos ht hs)
    change (∏ i, density (t / s) m s (x i)) ≤ ∏ i, density r m s (x i) at h
    simp only [hx, Finset.prod_const, Finset.card_univ, Fintype.card_fin] at h
    rw [physical_eq m s a _ hs, physical_eq m s a _ hs, div_mul_cancel₀ _ hs.ne'] at h
    exact (div_le_div_iff_of_pos_right hs).mp
      ((pow_le_pow_iff_left₀ (div_nonneg (normalized_pos d ht).le hs.le)
        (div_nonneg (normalized_pos d (mul_pos hr hs)).le hs.le) hn.ne').mp h)
  exact mul_right_cancel₀ hs.ne' (normalized_unique d (mul_pos hp.1 hs) (mul_pos hq.1 hs)
    (change_max hp.1 hp.2) (change_max hq.1 hq.2))

/-- At fixed location and positive Gaussian scale, positive constant
residuals always give a singleton and attained rates on nonempty
fixed-count strata are unique almost everywhere. -/
theorem held_mu_sigma (m s : ℝ) (hs : 0 < s) :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → ∀ a > m, (∀ i, x i = a) →
      ∃! r, r ∈ Ioi (0 : ℝ) ∧ IsMaxOn (fun t ↦ ∏ i, density t m s (x i)) (Ioi 0) r) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) → 0 < n →
      ∀ᵐ x : Fin n → ℝ ∂volume,
        let z := AE5Lomax.expanded w x
        let L := fun t ↦ ∏ i, density t m s (z i)
        (∃ r ∈ Ioi (0 : ℝ), IsMaxOn L (Ioi 0) r) →
          ∃! r, r ∈ Ioi (0 : ℝ) ∧ IsMaxOn L (Ioi 0) r) := by
  refine ⟨fun x hn a ha hx ↦ positive_constant hn x m a ha hs hx, ?_⟩
  intro n w hw hn
  filter_upwards [(AE9EMG.held_mu_sigma w hw hn m hs).2.2] with x hx
  exact hx.1.mpr

end

end UnivariateML.AE14EMG

end
