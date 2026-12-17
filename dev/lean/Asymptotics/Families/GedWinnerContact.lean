module

public import Asymptotics.Families.Rate2EndpointCriterion
import all UnivariateML.Family.TwoPieceGED

set_option linter.style.header false

/-! # Separation of the finite SGED temperature at a held mean

The contact with the hard interval forces a lower bound on the loss
of every competing finite fit. This works at each finite sample size
even though the physical join is displaced by the mean constraint.

## Deviations

The temperature gap depends on the fixed interior skew fraction.
The comparison interval is centred at the held mean, with an observation
on its boundary and strictly positive width.
-/

@[expose] public section
open Real Set Filter Topology

namespace Asymptotics.GedWinnerContact
open Rate2EndpointCriterion Twopiece3SgedUniformChart UnivariateML.TwoPieceGED

private theorem half_bound : ∀ᶠ v : ℝ in atTop, |halfExt (1/v) - 1/2| ≤ 1/v := by
  have h := (continuousAt_dslope_same.mpr halfExt_derivative.differentiableAt).tendsto
  rw [dslope_same, halfExt_derivative.deriv] at h
  have hl : Tendsto (fun v : ℝ ↦ 1/v) atTop (𝓝 0) := by
    simpa using (tendsto_inv_atTop_zero (𝕜 := ℝ))
  have hc : |(-eulerMascheroniConstant / 2)| < 1 := abs_lt.mpr
    ⟨by linarith [eulerMascheroniConstant_lt_two_thirds],
      by linarith [one_half_lt_eulerMascheroniConstant]⟩
  filter_upwards [(h.comp hl).abs.eventually (gt_mem_nhds hc), eventually_gt_atTop 0]
    with v hv hv0
  have he : 1/v * dslope halfExt 0 (1/v) = halfExt (1/v) - 1/2 := by
    simpa [smul_eq_mul, halfExt, Gamma_one] using sub_smul_dslope halfExt 0 (1/v)
  rw [← he, abs_mul, abs_of_pos (one_div_pos.mpr hv0)]
  exact mul_le_of_le_one_right (one_div_pos.mpr hv0).le hv.le

private theorem exclusion {a : ℝ} (ha : 0 < a) :
    ∃ ε : ℝ, 0 < ε ∧ ∀ᶠ v : ℝ in atTop, ∀ s t : ℝ, 0 ≤ s → 0 < t → t < ε →
      t * (3 + 2 * a * (v * (s - 1))) < s ^ v := by
  let c := exp (-(2/a)) / 2
  have hc : 0 < c := by unfold c; positivity
  have hlim : Tendsto (fun v : ℝ ↦ (max (1 - (2/a)/v) 0)^v)
      atTop (𝓝 (exp (-(2/a)))) := by
    simpa using power_filter (show Tendsto (fun v : ℝ ↦ v) atTop atTop from tendsto_id)
      (tendsto_const_nhds (x := 2/a)) tendsto_const_nhds tendsto_const_nhds one_pos one_pos
  refine ⟨min (c / 3) (1 / (3 + 2 * a)), by positivity, ?_⟩
  have hh : c < exp (-(2/a)) := half_lt_self (exp_pos _)
  filter_upwards [hlim.eventually (lt_mem_nhds hh), eventually_ge_atTop 1] with v hv hv1
  intro s t hs ht hε
  have hv0 : 0 < v := zero_lt_one.trans_le hv1
  rcases le_total 1 s with h | h
  · have hb := one_add_mul_self_le_rpow_one_add (by linarith : -1 ≤ s-1) hv1
    rw [add_sub_cancel] at hb
    apply lt_of_lt_of_le _ hb
    have ht' := (lt_div_iff₀ (by positivity : 0 < 3 + 2*a)).mp (lt_min_iff.mp hε).2
    have h₁ := mul_pos (mul_pos two_pos ha) ht
    have h₂ := mul_nonneg hv0.le (sub_nonneg.mpr h)
    linarith only [ht', h₁, ht, mul_le_mul_of_nonneg_right ht'.le h₂, mul_nonneg ht.le h₂]
  rcases lt_or_ge (v*(s-1)) (-(2/a)) with hlow | hhigh
  · have h' := mul_lt_mul_of_pos_left hlow ha
    rw [mul_neg, mul_div_cancel₀ _ ha.ne'] at h'
    exact lt_of_lt_of_le (mul_neg_of_pos_of_neg ht (by linarith)) (rpow_nonneg hs _)
  · have hb : max (1 - (2/a)/v) 0 ≤ s := max_le (by
      rw [sub_le_comm, le_div_iff₀ hv0]
      linarith) hs
    exact lt_of_lt_of_le (show t * (3 + 2 * a * (v * (s - 1))) < c by
      have h' := (lt_div_iff₀ (by norm_num : (0:ℝ)<3)).mp (lt_min_iff.mp hε).1
      have h'' := mul_nonpos_of_nonneg_of_nonpos (by positivity : 0 ≤ t*2*a*v)
        (sub_nonpos.mpr h)
      linarith only [h', h'']) (hv.le.trans (rpow_le_rpow (le_max_right _ _) hb hv0.le))

private theorem contact {w v W c m : ℝ} (hw : w ∈ Ioo (0 : ℝ) 1) (hW : 0 < W)
    (hm : c + halfExt (1 / v) * (1 - 2 * w) * W = m)
    (hh : |halfExt (1 / v) - 1 / 2| ≤ 1 / v) (x : ℝ) :
    ∃ a : ℝ, (a = w ∨ a = 1-w) ∧
      2*|x-m| / W - 1 ≤ 2*a*(distance w (x-c)/W - 1) + 2/v := by
  have he := mul_le_of_le_one_right (abs_nonneg (halfExt (1/v)-1/2))
    (show |1-2*w| ≤ 1 by rw [abs_le]; constructor <;> linarith [hw.1,hw.2])
  rw [← abs_mul, abs_le] at he
  have hl := mul_le_mul_of_nonneg_right (he.2.trans hh) hW.le
  have hr := mul_le_mul_of_nonneg_right ((neg_le_neg hh).trans he.1) hW.le
  have h₁ := hw.1
  have h₂ := sub_pos.mpr hw.2
  rcases le_total (x-m) 0 with hx | hx
  · refine ⟨w, Or.inl rfl, ?_⟩
    have hd : -(x-c) ≤ w * distance w (x-c) := by
      rw [distance, mul_add, mul_div_cancel₀ _ h₁.ne']
      exact (le_max_left _ _).trans (le_add_of_nonneg_right
        (mul_nonneg h₁.le (div_nonneg (le_max_right _ _) h₂.le)))
    rw [abs_of_nonpos hx]
    apply le_of_mul_le_mul_right _ hW
    simp only [add_mul, sub_mul, mul_assoc, div_mul_cancel₀ _ hW.ne', one_mul]
    rw [show 2/v = 2 * (1/v) by ring]
    linarith only [hl, hd, hm]
  · refine ⟨1-w, Or.inr rfl, ?_⟩
    have hd : x-c ≤ (1-w) * distance w (x-c) := by
      rw [distance, mul_add, mul_div_cancel₀ _ h₂.ne']
      exact (le_max_left _ _).trans (le_add_of_nonneg_left
        (mul_nonneg h₂.le (div_nonneg (le_max_right _ _) h₁.le)))
    rw [abs_of_nonneg hx]
    apply le_of_mul_le_mul_right _ hW
    simp only [add_mul, sub_mul, mul_assoc, div_mul_cancel₀ _ hW.ne', one_mul]
    rw [show 2/v = 2 * (1/v) by ring]
    linarith only [hr, hd, hm]

/-- At any positive sample size, the temperature of an SGED fit with fixed
skew and mean cannot approach zero while matching the covering uniform.
Take the contact index to be a point farthest from the held mean. -/
theorem competitive_temperature_gap {w : ℝ} (hw : w ∈ Ioo (0 : ℝ) 1) :
    ∃ δ : ℝ, 0 < δ ∧ ∀ {n : ℕ}, 0 < n → ∀ (x : Fin n → ℝ) (i : Fin n) {v W c m : ℝ},
      0 < v → 0 < W → c + halfExt (1/v) * (1-2*w) * W = m → 0 < 2 * |x i - m| →
      -(n:ℝ) * log (2 * |x i - m|) ≤ UnivariateML.TwoPiece2SGED.freeShapeLogLik x w v c W →
      δ ≤ (n:ℝ) / v := by
  obtain ⟨ε,hε,h₁⟩ := exclusion hw.1
  obtain ⟨η,hη,h₂⟩ := exclusion (sub_pos.mpr hw.2)
  obtain ⟨N,hN⟩ := eventually_atTop.mp (h₁.and (h₂.and half_bound))
  let M := max 1 N
  have hM : 0 < M := zero_lt_one.trans_le (le_max_left _ _)
  refine ⟨min (min ε η) (1 / M), by positivity, ?_⟩
  intro n hn x i v W c m hv hW hm hi hc
  have ht : (0:ℝ) < n := Nat.cast_pos.mpr hn
  have hn1 : (1:ℝ) ≤ n := by exact_mod_cast hn
  by_contra! hsmall
  obtain ⟨hsm,hnv⟩ := lt_min_iff.mp hsmall
  have hvN : N ≤ v := by
    rw [div_lt_div_iff₀ hv hM] at hnv
    linarith only [hnv, show N ≤ M from le_max_right _ _, mul_le_mul_of_nonneg_right hn1 hM.le]
  obtain ⟨hL,hR,hh⟩ := hN v hvN
  obtain ⟨a,ha,hb⟩ := contact hw hW hm hh (x i)
  let s := distance w (x i - c) / W
  have hs : 0 ≤ distance w (x i - c) := add_nonneg (div_nonneg (le_max_right _ _) hw.1.le)
    (div_nonneg (le_max_right _ _) (sub_pos.mpr hw.2).le)
  have hs' : 0 ≤ s := div_nonneg hs hW.le
  have hlt : (n:ℝ) / v * (3 + 2 * a * (v * (s - 1))) < s ^ v := by
    rcases ha with rfl | rfl
    · exact hL _ _ hs' (div_pos ht hv) (lt_min_iff.mp hsm).1
    · exact hR _ _ hs' (div_pos ht hv) (lt_min_iff.mp hsm).2
  have hG : 0 < Gamma (1 + 1/v) := Gamma_pos_of_pos (by positivity)
  rw [as_ged_eq x hv hw hW, kernelLogLik, log_mul (by positivity : 2 * W ≠ 0) hG.ne',
    log_mul (by norm_num : (2:ℝ) ≠ 0) hW.ne'] at hc
  have hp := Finset.single_le_sum (f := fun j ↦ (|distance w (x j-c)-0|/W)^v)
    (fun j _ ↦ rpow_nonneg (by positivity : 0 ≤ |distance w (x j-c)-0|/W) v)
    (Finset.mem_univ i)
  rw [sub_zero, abs_of_nonneg hs] at hp
  have hlog := (log_le_sub_one_of_pos (div_pos hi hW)).trans hb
  rw [log_div hi.ne' hW.ne'] at hlog
  have hg : -(1/v) ≤ log (Gamma (1+1/v)) := by
    apply le_trans _ (logGamma_tangent (one_div_pos.mpr hv))
    linarith only [mul_le_mul_of_nonneg_right (show eulerMascheroniConstant ≤ 1 by
      linarith [eulerMascheroniConstant_lt_two_thirds]) (one_div_pos.mpr hv).le]
  have he : (n:ℝ)/v * (3 + 2*a*(v*(s-1))) = (n:ℝ) * (2*a*(s-1)+2/v + 1/v) := by
    field_simp
    ring
  rw [he] at hlt
  unfold s at hlt
  linarith only [hc, hp, hlt, mul_le_mul_of_nonneg_left hlog ht.le,
    mul_le_mul_of_nonneg_left hg ht.le]

end Asymptotics.GedWinnerContact
