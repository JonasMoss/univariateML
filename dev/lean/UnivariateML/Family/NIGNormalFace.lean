module

public import UnivariateML.Family.NIGCollapse

import Mathlib.Tactic

set_option linter.style.header false

/-!
# Normal density limit in the escaping-radius chart

## Deviations

The convergences of the curvature and center are explicit hypotheses. Extracting
these convergences from competitiveness belongs to the exhaustive escape argument.
-/

@[expose] public section

namespace UnivariateML.NIGNormalFace

open Real Filter Set
open scoped Topology
open UnivariateML.NIGExponent UnivariateML.NIGBessel UnivariateML.NIGCollapse

noncomputable section

private theorem normalized_q {δ μ u : ℝ} (hδ : 0 < δ) :
    q δ (u-μ)/q δ μ =
      √(1-2*u*(μ/(q δ μ)^2)+u^2/(q δ μ)^2) := by
  let Q := q δ μ
  let V := q δ (u-μ)
  have hQ : 0 < Q := sqrt_pos.2 (by positivity)
  have hV : 0 < V := sqrt_pos.2 (by positivity)
  have hQ2 : Q^2 = δ^2+μ^2 := sq_sqrt (by positivity)
  have hV2 : V^2 = δ^2+(u-μ)^2 := sq_sqrt (by positivity)
  symm
  apply (sqrt_eq_iff_mul_self_eq_of_pos (div_pos hV hQ)).2
  change (V/Q)*(V/Q) = 1-2*u*(μ/Q^2)+u^2/Q^2
  field_simp [hQ.ne']
  linear_combination hV2-hQ2

private theorem scaled_dot {δ μ u c : ℝ} (hδ : 0 < δ) :
    (δ^2+(u-μ)*(c-μ))/(q δ μ)^2 =
      1-(u+c)*(μ/(q δ μ)^2)+u*c/(q δ μ)^2 := by
  let Q := q δ μ
  have hQ : 0 < Q := sqrt_pos.2 (by positivity)
  have hQ2 : Q^2 = δ^2+μ^2 := sq_sqrt (by positivity)
  change (δ^2+(u-μ)*(c-μ))/Q^2 = 1-(u+c)*(μ/Q^2)+u*c/Q^2
  field_simp [hQ.ne']
  linear_combination -hQ2

/-- Rationalized centered exponent in the escaping-radius chart. -/
private theorem exponent_chart {α δ μ c x : ℝ} (ha : 0 < α) (hd : 0 < δ)
    (hden : 0 < q δ (x-μ)*q δ (c-μ)+(δ^2+(x-μ)*(c-μ))) :
    exponent α (α*(c-μ)/q δ (c-μ)) δ (x-μ) =
      (α*δ^2/(q δ μ)^3)*(x-c)^2 /
        ((q δ (c-μ)/q δ μ)*((q δ (x-μ)/q δ μ)*(q δ (c-μ)/q δ μ)+
          (δ^2+(x-μ)*(c-μ))/(q δ μ)^2)) := by
  let Q := q δ μ
  let U := q δ (x-μ)
  let V := q δ (c-μ)
  let D := δ^2+(x-μ)*(c-μ)
  have hQ : 0 < Q := sqrt_pos.2 (by positivity)
  have hV : 0 < V := sqrt_pos.2 (by positivity)
  have hU2 : U^2 = δ^2+(x-μ)^2 := sq_sqrt (by positivity)
  have hV2 : V^2 = δ^2+(c-μ)^2 := sq_sqrt (by positivity)
  have hden' : 0 < U*V+D := hden
  have hg : √(α^2-(α*(c-μ)/V)^2) = α*δ/V := by
    apply (sqrt_eq_iff_mul_self_eq_of_pos (by positivity)).2
    field_simp [hV.ne']
    linear_combination -hV2
  have hdot : (U*V-D)*(U*V+D) = δ^2*(x-c)^2 := by
    dsimp only [D]
    linear_combination V^2*hU2+(δ^2+(x-μ)^2)*hV2
  have hE : exponent α (α*(c-μ)/V) δ (x-μ) = α*(U*V-D)/V := by
    unfold exponent
    change α*U-(α*(c-μ)/V)*(x-μ)-δ*√(α^2-(α*(c-μ)/V)^2) = _
    rw [hg]
    dsimp only [D]
    field_simp [hV.ne']
    ring
  rw [hE]
  change α*(U*V-D)/V = (α*δ^2/Q^3)*(x-c)^2/((V/Q)*((U/Q)*(V/Q)+D/Q^2))
  have h : (V/Q)*((U/Q)*(V/Q)+D/Q^2) = V*(U*V+D)/Q^3 := by
    field_simp [hQ.ne']
  rw [h]
  field_simp [hQ.ne', hV.ne', hden'.ne']
  linear_combination hdot

theorem normal_escaping_radius_face {ι : Type*} {l : Filter ι}
    {α β δ μ c : ι → ℝ} {κ₀ c₀ : ℝ} (hk₀ : 0 < κ₀) (x : ℝ)
    (hQ : Tendsto (fun j ↦ q (δ j) (μ j)) l atTop)
    (hκ : Tendsto (fun j ↦ α j*(δ j)^2/(q (δ j) (μ j))^3) l (𝓝 κ₀))
    (hc : Tendsto c l (𝓝 c₀))
    (hparam : ∀ᶠ j in l, 0 < δ j ∧ |β j| < α j ∧
      β j = α j*(c j-μ j)/q (δ j) (c j-μ j)) :
    Tendsto (fun j ↦ density (α j) (β j) (δ j) (x-μ j)) l
      (𝓝 (√(κ₀/(2*π))*exp (-(κ₀*(x-c₀)^2/2)))) := by
  let Q j := q (δ j) (μ j)
  let κ j := α j*(δ j)^2/(Q j)^3
  let M j := μ j/(Q j)^2
  let R j := ((Q j)^2)⁻¹
  let U j := q (δ j) (x-μ j)/Q j
  let V j := q (δ j) (c j-μ j)/Q j
  let D j := ((δ j)^2+(x-μ j)*(c j-μ j))/(Q j)^2
  have hQi := tendsto_inv_atTop_zero.comp hQ
  have hR : Tendsto R l (𝓝 0) := tendsto_inv_atTop_zero.comp (hQ.atTop_pow₀ (by decide : 2 ≠ 0))
  have hM : Tendsto M l (𝓝 0) := by
    have hlow : Tendsto (fun j ↦ -(Q j)⁻¹) l (𝓝 0) := by
      simpa only [neg_zero,Function.comp_apply] using hQi.neg
    have hbound : ∀ᶠ j in l, |M j| ≤ (Q j)⁻¹ := by
      filter_upwards [hparam] with j hj
      have hq : 0 < Q j := sqrt_pos.2 (by positivity [hj.1])
      have hμ : |μ j| ≤ Q j := by
        dsimp only [Q,q]
        calc
          |μ j| = √((μ j)^2) := (sqrt_sq_eq_abs _).symm
          _ ≤ _ := sqrt_le_sqrt (le_add_of_nonneg_left (sq_nonneg (δ j)))
      dsimp only [M]
      rw [abs_div,abs_of_pos (sq_pos_of_pos hq),← one_div]
      apply (div_le_div_iff₀ (sq_pos_of_pos hq) hq).2
      nlinarith only [mul_le_mul_of_nonneg_right hμ hq.le]
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' hlow hQi
    · exact hbound.mono fun _ h ↦ (abs_le.mp h).1
    · exact hbound.mono fun _ h ↦ (abs_le.mp h).2
  have hnorm (u : ι → ℝ) (u₀ : ℝ) (hu : Tendsto u l (𝓝 u₀)) :
      Tendsto (fun j ↦ q (δ j) (u j-μ j)/Q j) l (𝓝 1) := by
    have h := (((hu.const_mul 2).mul hM).const_sub 1).add ((hu.pow 2).mul hR) |>.sqrt
    simp only [mul_zero,sub_zero,add_zero,sqrt_one] at h
    apply h.congr'
    filter_upwards [hparam] with j hj
    rw [normalized_q hj.1]
    dsimp only [M,R,Q]
    ring
  have hU : Tendsto U l (𝓝 1) := hnorm _ x tendsto_const_nhds
  have hV : Tendsto V l (𝓝 1) := hnorm _ c₀ hc
  have hD : Tendsto D l (𝓝 1) := by
    have h := (((hc.const_add x).mul hM).const_sub 1).add ((hc.const_mul x).mul hR)
    simp only [mul_zero,sub_zero,add_zero] at h
    apply h.congr'
    filter_upwards [hparam] with j hj
    dsimp only [D,Q]
    rw [scaled_dot hj.1]
    dsimp only [M,R,Q]
    ring
  let A j := V j*(U j*V j+D j)
  have hA : Tendsto A l (𝓝 2) := by
    simpa only [one_mul,one_add_one_eq_two] using hV.mul ((hU.mul hV).add hD)
  have hE : Tendsto (fun j ↦ exponent (α j) (β j) (δ j) (x-μ j)) l
      (𝓝 (κ₀*(x-c₀)^2/2)) := by
    have hC : Tendsto (fun j ↦ x-c j) l (𝓝 (x-c₀)) := tendsto_const_nhds.sub hc
    have h := (hκ.mul (hC.pow 2)).div hA (by norm_num : (2:ℝ) ≠ 0)
    apply h.congr'
    filter_upwards [hparam,(hA.eventually (Ioi_mem_nhds (by norm_num : (0:ℝ)<2)))] with j hj hAj
    have hq : 0 < Q j := sqrt_pos.2 (by positivity [hj.1])
    have hv : 0 < V j := div_pos (sqrt_pos.2 (by positivity [hj.1])) hq
    have hUV : 0 < U j*V j+D j := pos_of_mul_pos_right hAj hv.le
    have hden : q (δ j) (x-μ j)*q (δ j) (c j-μ j)+
        ((δ j)^2+(x-μ j)*(c j-μ j)) = (U j*V j+D j)*(Q j)^2 := by
      dsimp only [U,V,D]
      field_simp [hq.ne']
    rw [hj.2.2, exponent_chart ((abs_nonneg _).trans_lt hj.2.1) hj.1
      (hden.symm ▸ mul_pos hUV (sq_pos_of_pos hq))]
    rfl
  have hP : Tendsto (fun j ↦ √(α j*(δ j)^2/(2*π*(q (δ j) (x-μ j))^3))) l
      (𝓝 (√(κ₀/(2*π)))) := by
    have h := (hκ.div ((hU.pow 3).const_mul (2*π)) (by positivity)).sqrt
    simp only [one_pow,mul_one] at h
    apply h.congr'
    filter_upwards [hparam] with j hj
    have hq : 0 < Q j := sqrt_pos.2 (by positivity [hj.1])
    have hu : 0 < q (δ j) (x-μ j) := sqrt_pos.2 (by positivity [hj.1])
    dsimp only [Pi.div_apply,U,κ]
    congr 1
    change (α j*(δ j)^2/(Q j)^3)/(2*π*(q (δ j) (x-μ j)/Q j)^3) = _
    field_simp [hq.ne',hu.ne',pi_ne_zero]
  have hα : Tendsto α l atTop := by
    apply tendsto_atTop_mono' l _ (Filter.Tendsto.pos_mul_atTop hk₀ hκ hQ)
    filter_upwards [hparam] with j hj
    have hq : 0 < Q j := sqrt_pos.2 (by positivity [hj.1])
    have hαu : 0 < α j := (abs_nonneg _).trans_lt hj.2.1
    have hs : (δ j)^2 ≤ (Q j)^2 := by
      have he : (Q j)^2 = (δ j)^2+(μ j)^2 := sq_sqrt (by positivity)
      linarith only [he,sq_nonneg (μ j)]
    change κ j*Q j ≤ α j
    rw [show κ j*Q j = α j*(δ j)^2/(Q j)^2 by dsimp only [κ]; field_simp [hq.ne']]
    exact (div_le_iff₀ (sq_pos_of_pos hq)).2 (mul_le_mul_of_nonneg_left hs hαu.le)
  have hu : Tendsto (fun j ↦ q (δ j) (x-μ j)) l atTop := by
    have h := Filter.Tendsto.pos_mul_atTop (show (0:ℝ)<1 by norm_num) hU hQ
    apply h.congr'
    filter_upwards [hparam] with j hj
    have hq : 0 < Q j := sqrt_pos.2 (by positivity [hj.1])
    exact div_mul_cancel₀ _ hq.ne'
  have hJ := normalized_tendsto_one.comp (hα.atTop_mul_atTop₀ hu)
  have he : Tendsto (fun j ↦ exp (-exponent (α j) (β j) (δ j) (x-μ j))) l
      (𝓝 (exp (-(κ₀*(x-c₀)^2/2)))) := continuous_exp.continuousAt.tendsto.comp hE.neg
  have h := (hP.mul he).mul hJ
  rw [mul_one] at h
  apply h.congr'
  filter_upwards [hparam] with j hj
  symm
  exact density_eq_normalized ((abs_nonneg _).trans_lt hj.2.1) hj.1

end
end UnivariateML.NIGNormalFace
end
