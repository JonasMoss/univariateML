module

public import Mathlib.NumberTheory.Harmonic.GammaDeriv
public import Mathlib.Analysis.Calculus.Deriv.Slope
public import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
public import Mathlib.Analysis.SpecialFunctions.Sqrt
public import UnivariateML.Generic.SG3Localization
public import UnivariateML.Generic.SG3Interval
public import Mathlib.Analysis.SpecialFunctions.Gamma.BohrMollerup
public import Mathlib.Topology.Order.IsLUB
public import Mathlib.Topology.Sequences

/-!
# SGED uniform contact at fixed skew

The reciprocal-shape chart uses Gamma functions regular at zero. The
fixed-skew contact calculation applies with both moments held.

The fixed-skew chart gives the contact trace and strict-containment
comparison. Joint endpoints with moving skew use a different chart.
-/

@[expose] public section

open Real Filter Set Topology

namespace UnivariateML.SG3Uniform

private noncomputable def a (t : ℝ) := Gamma (1+t)
private noncomputable def k (t : ℝ) := Gamma (1+2*t) / (2*a t)
private noncomputable def v (t : ℝ) := Gamma (1+3*t) / (3*a t)
private noncomputable def D (t : ℝ) := 3*v t - 4*(k t)^2
private noncomputable def W (z t : ℝ) := sqrt (v t + D t*z^2)

private theorem gamma_deriv (m : ℝ) :
    HasDerivAt (fun t : ℝ ↦ Gamma (1+m*t)) (-eulerMascheroniConstant*m) 0 := by
  have h : HasDerivAt (fun t : ℝ ↦ 1+m*t) m 0 := by
    simpa using ((hasDerivAt_id (0 : ℝ)).const_mul m).const_add 1
  have hg : HasDerivAt Gamma (-eulerMascheroniConstant) (1 + m * (0 : ℝ)) := by
    simpa using hasDerivAt_Gamma_one
  exact hg.comp (0 : ℝ) h

private theorem k_deriv : HasDerivAt k (-eulerMascheroniConstant/2) 0 := by
  unfold k a
  convert (gamma_deriv 2).div ((gamma_deriv 1).const_mul 2) (by simp) using 1
  · funext t
    simp [Pi.div_apply]
  · simp
    ring

private theorem v_deriv : HasDerivAt v (-2*eulerMascheroniConstant/3) 0 := by
  unfold v a
  convert (gamma_deriv 3).div ((gamma_deriv 1).const_mul 3) (by simp) using 1
  · funext t
    simp [Pi.div_apply]
  · simp
    ring

private theorem D_deriv : HasDerivAt D 0 0 := by
  unfold D
  convert (v_deriv.const_mul 3).sub ((k_deriv.pow 2).const_mul 4) using 1
  simp [k, a]
  ring

private theorem W_zero (z : ℝ) : W z 0 = sqrt (1/3) := by
  unfold W D v k a
  simp
  norm_num

private theorem W_deriv (z : ℝ) :
    HasDerivAt (W z) (-eulerMascheroniConstant * sqrt (1/3)) 0 := by
  have h := v_deriv.add (D_deriv.mul_const (z^2))
  have hz : 0 < v 0 + D 0*z^2 := by unfold D v k a; norm_num
  unfold W
  convert h.sqrt hz.ne' using 1
  have hs : 0 < sqrt (1/3 : ℝ) := by positivity
  have hs' := sq_sqrt (by norm_num : (0 : ℝ) ≤ 1/3)
  have he : v 0 + D 0 * z ^ 2 = 1/3 := by unfold D v k a; norm_num
  simp only [Pi.add_apply]
  rw [he]
  field_simp [hs.ne']
  nlinarith [congrArg (fun r : ℝ ↦ r * eulerMascheroniConstant) hs']

private noncomputable def ratio (z t : ℝ) : ℝ :=
  (sqrt 3 * W z t + 2*k t*z) / (1+z)

private theorem ratio_zero {z : ℝ} (hz : -1 < z) : ratio z 0 = 1 := by
  have he : sqrt 3 * sqrt (1/3 : ℝ) = 1 := by
    rw [← sqrt_mul (by norm_num : (0 : ℝ) ≤ 3)]
    norm_num
  unfold ratio
  rw [W_zero, he]
  simp [k, a, show (1 : ℝ) + z ≠ 0 by linarith]

private theorem ratio_deriv {z : ℝ} (hz : -1 < z) :
    HasDerivAt (ratio z) (-eulerMascheroniConstant) 0 := by
  have he : sqrt 3 * sqrt (1/3 : ℝ) = 1 := by
    rw [← sqrt_mul (by norm_num : (0 : ℝ) ≤ 3)]
    norm_num
  unfold ratio
  convert (((W_deriv z).const_mul (sqrt 3)).add
    ((k_deriv.const_mul 2).mul_const z)).div_const (1+z) using 1
  symm
  apply (div_eq_iff (show (1 : ℝ) + z ≠ 0 by linarith)).mpr
  rw [show sqrt 3 * (-eulerMascheroniConstant * sqrt (1/3)) =
      -eulerMascheroniConstant by
    calc
      _ = -eulerMascheroniConstant * (sqrt 3 * sqrt (1/3)) := by ring
      _ = _ := by rw [he, mul_one]]
  ring

/-- At fixed interior skew an observation touching the centered uniform
edge contributes a power loss tending to `exp (-γ)`. The signed skew in
this formula is measured towards that observation. -/
theorem fixed_skew_contact {z : ℝ} (hz : z ∈ Ioo (-1 : ℝ) 1) :
    Tendsto (fun t : ℝ ↦
      ((sqrt 3 * sqrt (Gamma (1+3*t) / (3*Gamma (1+t)) +
          (3*(Gamma (1+3*t) / (3*Gamma (1+t))) -
            4*(Gamma (1+2*t) / (2*Gamma (1+t)))^2)*z^2) +
        2*(Gamma (1+2*t) / (2*Gamma (1+t)))*z) / (1+z))^(1/t))
      (𝓝[>] 0) (𝓝 (exp (-eulerMascheroniConstant))) := by
  change Tendsto (fun t ↦ (ratio z t) ^ (1/t)) (𝓝[>] 0)
    (𝓝 (exp (-eulerMascheroniConstant)))
  have h₀ := ratio_zero hz.1
  have hd := ratio_deriv hz.1
  have hl := (hasDerivAt_log (show ratio z 0 ≠ 0 by simp [h₀])).comp 0 hd
  have hl' : HasDerivAt (fun t ↦ log (ratio z t)) (-eulerMascheroniConstant) 0 := by
    simpa [h₀, Function.comp_def] using hl
  have ht := hl'.tendsto_slope.mono_left (nhdsGT_le_nhdsNE 0)
  simp only [slope_fun_def_field, h₀, log_one, sub_zero] at ht
  apply (continuous_exp.continuousAt.tendsto.comp ht).congr'
  have hpos : ∀ᶠ t in 𝓝[>] 0, 0 < ratio z t := by
    have hn : Ioi (0 : ℝ) ∈ 𝓝 (ratio z 0) := by rw [h₀]; exact Ioi_mem_nhds zero_lt_one
    exact (hd.continuousAt.tendsto.eventually hn).filter_mono nhdsWithin_le_nhds
  filter_upwards [hpos] with t ht
  simp [rpow_def_of_pos ht, div_eq_mul_inv, mul_comm]

private noncomputable def sideRatio (σ z r t : ℝ) :=
  max 0 (r * W z t / σ + 2*k t*z) / (1+z)

private noncomputable def sideFactor (σ z r t : ℝ) :=
  exp (-((sideRatio σ z r t) ^ (1/t)))

private noncomputable def edgeFactor (σ r : ℝ) :=
  if r < sqrt 3 * σ then 1 else
  if r = sqrt 3 * σ then exp (-(exp (-eulerMascheroniConstant))) else 0

private theorem sqrt_mul_cancel : sqrt 3 * sqrt (1/3 : ℝ) = 1 := by
  rw [← sqrt_mul (by norm_num : (0 : ℝ) ≤ 3)]
  norm_num

private theorem ratio_side_lt {σ z r : ℝ} (hσ : 0 < σ) (hz : -1 < z)
    (hr : r < sqrt 3 * σ) : sideRatio σ z r 0 < 1 := by
  have hz' : 0 < 1 + z := by linarith
  have hs : 0 < sqrt (1/3 : ℝ) := by positivity
  have hrr : r * sqrt (1/3 : ℝ) / σ < 1 := by
    apply (div_lt_iff₀ hσ).mpr
    calc
      _ < (sqrt 3 * σ) * sqrt (1/3) := mul_lt_mul_of_pos_right hr hs
      _ = _ := by rw [mul_right_comm, sqrt_mul_cancel, one_mul]
  unfold sideRatio
  rw [W_zero]
  have hk : k 0 = 1/2 := by norm_num [k,a]
  rw [hk]
  exact (div_lt_iff₀ hz').mpr (by rw [one_mul]; exact max_lt hz' (by linarith))

private theorem ratio_side_gt {σ z r : ℝ} (hσ : 0 < σ) (hz : -1 < z)
    (hr : sqrt 3 * σ < r) : 1 < sideRatio σ z r 0 := by
  have hz' : 0 < 1 + z := by linarith
  have hs : 0 < sqrt (1/3 : ℝ) := by positivity
  have hrr : 1 < r * sqrt (1/3 : ℝ) / σ := by
    apply (lt_div_iff₀ hσ).mpr
    calc
      _ = (sqrt 3 * σ) * sqrt (1/3) := by rw [mul_right_comm, sqrt_mul_cancel, one_mul]
      _ < _ := mul_lt_mul_of_pos_right hr hs
  unfold sideRatio
  rw [W_zero]
  have hk : k 0 = 1/2 := by norm_num [k,a]
  rw [hk]
  exact (lt_div_iff₀ hz').mpr (by rw [one_mul]; exact
    (show 1+z < r * sqrt (1/3 : ℝ) / σ + 2*(1/2)*z by linarith).trans_le (le_max_right _ _))

private theorem side_tendsto {σ z r : ℝ} (hσ : 0 < σ) (hz : z ∈ Ioo (-1 : ℝ) 1) :
    Tendsto (sideFactor σ z r) (𝓝[>] 0) (𝓝 (edgeFactor σ r)) := by
  have hcont : ContinuousAt (sideRatio σ z r) 0 := by
    unfold sideRatio
    have hw := (W_deriv z).continuousAt
    have hk := k_deriv.continuousAt
    fun_prop
  have ht := hcont.tendsto.mono_left (nhdsWithin_le_nhds (s := Ioi (0 : ℝ)))
  have hp : Tendsto (fun t : ℝ ↦ 1/t) (𝓝[>] 0) atTop := by
    simpa only [one_div] using (tendsto_inv_nhdsGT_zero (𝕜 := ℝ))
  unfold edgeFactor
  rcases lt_trichotomy r (sqrt 3 * σ) with hr | hr | hr
  · rw [ite_eq_left hr]
    have h := SG3Localization.uniform_loss_inside (ratio_side_lt hσ hz.1 hr) ht hp
      (Eventually.of_forall fun _ ↦ div_nonneg (le_max_left _ _) (by linarith [hz.1]))
    unfold sideFactor
    simpa only [Function.comp_def, neg_zero, exp_zero] using
      continuous_exp.continuousAt.tendsto.comp h.neg
  · rw [hr, ite_eq_right (lt_irrefl _), ite_eq_left rfl]
    have h : Tendsto (fun t ↦ (ratio z t)^(1/t)) (𝓝[>] 0)
        (𝓝 (exp (-eulerMascheroniConstant))) := fixed_skew_contact hz
    apply (continuous_exp.continuousAt.tendsto.comp h.neg).congr'
    have h₀ := ratio_zero hz.1
    have hn : Ioi (0 : ℝ) ∈ 𝓝 (ratio z 0) := by rw [h₀]; exact Ioi_mem_nhds zero_lt_one
    filter_upwards [((ratio_deriv hz.1).continuousAt.tendsto.eventually hn).filter_mono
      (nhdsWithin_le_nhds (s := Ioi (0 : ℝ)))] with t ht
    have he : sqrt 3 * σ * W z t / σ = sqrt 3 * W z t := by
      field_simp [hσ.ne']
    have hpos : 0 < sqrt 3 * W z t + 2*k t*z := by
      unfold ratio at ht
      have h : 0 < 1+z := by linarith [hz.1]
      simpa only [zero_mul] using (lt_div_iff₀ h).mp ht
    simp [sideFactor, sideRatio, ratio, he, max_eq_right hpos.le]
  · rw [ite_eq_right hr.not_gt, ite_eq_right hr.ne']
    have h := SG3Localization.uniform_loss_outside (ratio_side_gt hσ hz.1 hr) ht hp
    exact tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp h)

/-- The likelihood in the reciprocal-shape chart for held moments and skew. -/
@[no_expose] noncomputable def heldMomentsHeight {n : ℕ} (x : Fin n → ℝ) (μ σ z t : ℝ) :=
  (W z t / (2*σ*a t))^n *
    ∏ i, sideFactor σ z (x i-μ) t * sideFactor σ (-z) (μ-x i) t

/-- Its uniform trace, with separate factors for each supported edge contact. -/
@[no_expose] noncomputable def uniformHeight {n : ℕ} (x : Fin n → ℝ) (μ σ : ℝ) :=
  (sqrt (1/3 : ℝ) / (2*σ))^n *
    ∏ i, edgeFactor σ (x i-μ) * edgeFactor σ (μ-x i)

/-- The whole sample likelihood converges to the centered uniform trace
at fixed interior skew. Multiplicities enter through the finite product. -/
theorem heldMoments_uniform_trace {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {σ z : ℝ}
    (hσ : 0 < σ) (hz : z ∈ Ioo (-1 : ℝ) 1) :
    Tendsto (heldMomentsHeight x μ σ z) (𝓝[>] 0) (𝓝 (uniformHeight x μ σ)) := by
  have hp : ContinuousAt (fun t ↦ W z t / (2*σ*a t)) 0 := by
    apply (W_deriv z).continuousAt.div
    · unfold a
      have ha := (gamma_deriv 1).continuousAt
      simp only [one_mul] at ha
      fun_prop
    · simp [a, hσ.ne']
  have hp' := hp.tendsto.mono_left (nhdsWithin_le_nhds (s := Ioi (0 : ℝ)))
  rw [W_zero, show a 0 = 1 by simp [a], mul_one] at hp'
  unfold heldMomentsHeight uniformHeight
  apply (hp'.pow n).mul
  apply tendsto_finsetProd Finset.univ
  intro i _
  exact (side_tendsto hσ hz).mul (side_tendsto hσ ⟨by linarith [hz.2], by linarith [hz.1]⟩)

private theorem gamma_cont {s : ℝ} (hs : 0 < s) : ContinuousAt Gamma s :=
  (differentiableAt_Gamma fun m ↦ by linarith [Nat.cast_nonneg (α := ℝ) m]).continuousAt

private theorem gamma_pos_arg {t : ℝ} (ht : 0 ≤ t) (j : ℝ) (hj : 0 ≤ j) :
    0 < Gamma (1+j*t) := Gamma_pos_of_pos (by positivity)

private theorem moment_cont {t : ℝ} (ht : 0 ≤ t) (z : ℝ) :
    ContinuousAt a t ∧ ContinuousAt k t ∧ ContinuousAt (W z) t := by
  have ha : ContinuousAt a t := by
    unfold a
    exact (gamma_cont (show 0 < 1+t by positivity)).comp
      (show ContinuousAt (fun y : ℝ ↦ 1+y) t by fun_prop)
  have hk : ContinuousAt k t := by
    unfold k
    have harg : ContinuousAt (fun y : ℝ ↦ 1+2*y) t := by fun_prop
    have hg : ContinuousAt Gamma ((fun y : ℝ ↦ 1+2*y) t) :=
      gamma_cont (show 0 < 1+2*t by positivity)
    have hΓ : ContinuousAt (fun y : ℝ ↦ Gamma (1+2*y)) t := hg.comp (f := fun y : ℝ ↦ 1+2*y) harg
    exact hΓ.div (by fun_prop) (mul_pos (by norm_num)
      (Gamma_pos_of_pos (show 0 < 1+t by positivity))).ne'
  have hv : ContinuousAt v t := by
    unfold v
    have harg : ContinuousAt (fun y : ℝ ↦ 1+3*y) t := by fun_prop
    have hg : ContinuousAt Gamma ((fun y : ℝ ↦ 1+3*y) t) :=
      gamma_cont (show 0 < 1+3*t by positivity)
    have hΓ : ContinuousAt (fun y : ℝ ↦ Gamma (1+3*y)) t := hg.comp (f := fun y : ℝ ↦ 1+3*y) harg
    exact hΓ.div (by fun_prop) (mul_pos (by norm_num)
      (Gamma_pos_of_pos (show 0 < 1+t by positivity))).ne'
  refine ⟨ha,hk,?_⟩
  unfold W D
  fun_prop

private theorem heldMoments_continuousOn {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {σ z : ℝ}
    (hσ : 0 < σ) :
    ContinuousOn (heldMomentsHeight x μ σ z) (Ioc 0 1) := by
  intro t ht
  have hpos : 0 < t := ht.1
  obtain ⟨ha,_,hW⟩ := moment_cont hpos.le z
  have hΓ : 0 < a t := Gamma_pos_of_pos (by positivity)
  apply ContinuousAt.continuousWithinAt
  unfold heldMomentsHeight
  apply ContinuousAt.mul
  · apply ContinuousAt.pow
    exact hW.div (by fun_prop) (by positivity)
  apply tendsto_finsetProd Finset.univ
  intro i _
  have hfac (e r : ℝ) : ContinuousAt (sideFactor σ e r) t := by
    unfold sideFactor sideRatio
    obtain ⟨_,hk,hW⟩ := moment_cont hpos.le e
    apply continuous_exp.continuousAt.comp
    apply ContinuousAt.neg
    exact (continuousAt_rpow _ (Or.inr (one_div_pos.mpr hpos))).comp₂
      (by fun_prop) (by fun_prop (disch := exact hpos.ne'))
  exact ((hfac z _).mul (hfac (-z) _)).tendsto

private theorem D_nonneg {t : ℝ} (ht : 0 ≤ t) : 0 ≤ D t := by
  obtain ⟨_,hv⟩ := convexOn_log_Gamma
  have h := hv (show 1+t ∈ Ioi (0 : ℝ) by simp; positivity)
    (show 1+3*t ∈ Ioi (0 : ℝ) by simp; positivity)
    (a := (1/2 : ℝ)) (b := (1/2 : ℝ)) (by norm_num) (by norm_num) (by norm_num)
  simp only [Function.comp_apply, smul_eq_mul] at h
  rw [show 1/2*(1+t)+1/2*(1+3*t)=1+2*t by ring] at h
  have hprod : Gamma (1+2*t)^2 ≤ Gamma (1+t)*Gamma (1+3*t) := by
    apply (log_le_log_iff (by positivity [gamma_pos_arg ht 2 (by norm_num)])
      (mul_pos (Gamma_pos_of_pos (show 0 < 1+t by positivity))
        (gamma_pos_arg ht 3 (by norm_num)))).mp
    rw [log_pow, log_mul (Gamma_pos_of_pos (show 0 < 1+t by positivity)).ne'
      (gamma_pos_arg ht 3 (by norm_num)).ne']
    push_cast
    linarith
  unfold D v k a
  have hG : 0 < Gamma (1+t) := Gamma_pos_of_pos (by positivity)
  apply (mul_nonneg_iff_of_pos_right (sq_pos_of_pos hG)).mp
  field_simp
  rw [mul_comm t (2 : ℝ)]
  nlinarith only [hprod]

private theorem heldMoments_positive {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {σ z t : ℝ}
    (hσ : 0 < σ) (ht : 0 ≤ t) : 0 < heldMomentsHeight x μ σ z t := by
  have ha : 0 < a t := Gamma_pos_of_pos (by positivity)
  have hv : 0 < v t := by
    unfold v
    exact div_pos (gamma_pos_arg ht 3 (by norm_num)) (by positivity)
  have hw : 0 < W z t := sqrt_pos.mpr
    (add_pos_of_pos_of_nonneg hv (mul_nonneg (D_nonneg ht) (sq_nonneg z)))
  unfold heldMomentsHeight sideFactor
  exact mul_pos (pow_pos (div_pos hw (by positivity)) _)
    (Finset.prod_pos fun _ _ ↦ mul_pos (exp_pos _) (exp_pos _))

/-- The held-moment and held-skew finite-witness comparison includes
constants, infeasible uniforms and arbitrarily many edge contacts. -/
theorem heldMoments_compare {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {σ z : ℝ}
    (hσ : 0 < σ) (hz : z ∈ Ioo (-1 : ℝ) 1) :
    let F := heldMomentsHeight x μ σ z
    let E := Ioc (0 : ℝ) 1
    ((∃ t ∈ E, IsMaxOn F E t) ↔ ∃ t ∈ E, uniformHeight x μ σ ≤ F t) ∧
    ((¬ ∃ t ∈ E, IsMaxOn F E t) → sSup (F '' E) = uniformHeight x μ σ) :=
  SG3Interval.closed_right_attained_iff zero_lt_one (heldMoments_continuousOn x μ hσ)
    (heldMoments_uniform_trace x μ hσ hz)

/-- A uniform that excludes even one observation cannot win in this mask. -/
theorem heldMoments_attains_outside {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {σ z : ℝ}
    (hσ : 0 < σ) (hz : z ∈ Ioo (-1 : ℝ) 1) (hx : ∃ i, sqrt 3 * σ < |x i-μ|) :
    ∃ t ∈ Ioc (0 : ℝ) 1, IsMaxOn (heldMomentsHeight x μ σ z) (Ioc 0 1) t := by
  have hface : uniformHeight x μ σ = 0 := by
    obtain ⟨i, hi⟩ := hx
    unfold uniformHeight
    apply mul_eq_zero_of_right
    apply Finset.prod_eq_zero (Finset.mem_univ i)
    rcases le_or_gt 0 (x i-μ) with h | h
    · rw [abs_of_nonneg h] at hi
      simp [edgeFactor, hi.not_gt, hi.ne']
    · rw [abs_of_neg h, neg_sub] at hi
      simp [edgeFactor, hi.not_gt, hi.ne']
  apply (heldMoments_compare x μ hσ hz).1.mpr
  exact ⟨1, by norm_num, hface.symm ▸ (heldMoments_positive x μ hσ (by norm_num : (0:ℝ) ≤ 1)).le⟩

private theorem gamma_log_gap {t : ℝ} (ht : 0 ≤ t) :
    3*log (1+t) - log (1+3*t) ≤ log (Gamma (1+3*t)) - 3*log (Gamma (1+t)) := by
  obtain ⟨_,hv⟩ := convexOn_log_Gamma
  have h := hv (show (2 : ℝ) ∈ Ioi 0 by norm_num)
    (show 2+3*t ∈ Ioi (0 : ℝ) by simp; positivity)
    (a := (2/3 : ℝ)) (b := (1/3 : ℝ)) (by norm_num) (by norm_num) (by norm_num)
  simp only [Function.comp_apply, smul_eq_mul, Gamma_ofNat_eq_factorial, Nat.factorial_one,
    Nat.cast_one, log_one, mul_zero, zero_add] at h
  rw [show 2/3*2+1/3*(2+3*t)=1+t+1 by ring,
    show 2+3*t=1+3*t+1 by ring] at h
  have h₁ : 0 < 1+t := by positivity
  have h₃ : 0 < 1+3*t := by positivity
  rw [Gamma_add_one h₁.ne', Gamma_add_one h₃.ne',
    log_mul h₁.ne' (Gamma_pos_of_pos h₁).ne',
    log_mul h₃.ne' (Gamma_pos_of_pos h₃).ne'] at h
  linarith

private theorem log_width_excess {t : ℝ} (ht : t ∈ Ioc (0 : ℝ) 1) (z : ℝ) :
    t^2/8 ≤ log (W z t / a t) - log (sqrt (1/3 : ℝ)) := by
  have hΓ : 0 < a t := Gamma_pos_of_pos (by positivity [ht.1])
  have h3 := gamma_pos_arg ht.1.le 3 (by norm_num)
  have hv : 0 < v t := div_pos h3 (by positivity)
  have hw : sqrt (v t) ≤ W z t := by
    unfold W
    exact sqrt_le_sqrt (le_add_of_nonneg_right (mul_nonneg (D_nonneg ht.1.le) (sq_nonneg _)))
  have hwpos : 0 < W z t := (sqrt_pos.mpr hv).trans_le hw
  have hlog := log_le_log (sqrt_pos.mpr hv) hw
  have hlogW : log (sqrt (v t)) - log (a t) - log (sqrt (1/3 : ℝ)) =
      (log (Gamma (1+3*t)) - 3*log (Gamma (1+t)))/2 := by
    rw [log_sqrt hv.le, log_sqrt (by norm_num : (0:ℝ) ≤ 1/3)]
    unfold v
    rw [log_div h3.ne' (mul_pos (by norm_num : (0:ℝ) < 3) hΓ).ne',
      log_mul (by norm_num : (3:ℝ) ≠ 0) hΓ.ne',
      log_div (by norm_num : (1:ℝ) ≠ 0) (by norm_num : (3:ℝ) ≠ 0), log_one]
    unfold a
    ring
  have hd : 0 < 1+3*t := by positivity [ht.1]
  have hbase : 0 < 1+t := by positivity [ht.1]
  have hpow : 0 < (1+t)^3 := pow_pos hbase _
  have hl := one_sub_inv_le_log_of_pos (div_pos hpow hd)
  rw [inv_div, log_div hpow.ne' hd.ne', log_pow] at hl
  have hcap : (1+t)^3 ≤ 8 := by
    have h := pow_le_pow_left₀ hbase.le (show 1+t ≤ 2 by linarith [ht.2]) 3
    norm_num at h ⊢
    exact h
  have hquad : t^2/4 ≤ 1 - (1+3*t)/(1+t)^3 := by
    rw [le_sub_iff_add_le', ← mul_le_mul_iff_right₀ hpow]
    rw [mul_add, mul_comm ((1+t)^3) ((1+3*t)/(1+t)^3), div_mul_cancel₀ _ hpow.ne', mul_one]
    have h := mul_le_mul_of_nonneg_left hcap (by positivity : 0 ≤ t^2/4)
    nlinarith [mul_nonneg ht.1.le (sq_nonneg t)]
  rw [log_div hwpos.ne' hΓ.ne']
  have hgap := gamma_log_gap ht.1.le
  push_cast at hl
  linarith

private theorem inside_decay {b : ℝ} (hb₀ : 0 < b) (hb₁ : b < 1) :
    Tendsto (fun t : ℝ ↦ b^(1/t)/t^2) (𝓝[>] 0) (𝓝 0) := by
  have hb : 0 < -log b := neg_pos.mpr (log_neg hb₀ hb₁)
  have ht : Tendsto (fun t : ℝ ↦ 1/t) (𝓝[>] 0) atTop := by
    simpa only [one_div] using (tendsto_inv_nhdsGT_zero (𝕜 := ℝ))
  apply ((tendsto_rpow_mul_exp_neg_mul_atTop_nhds_zero 2 (-log b) hb).comp ht).congr'
  filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with t _
  simp only [Function.comp_def, rpow_two, div_pow, one_pow, neg_neg, rpow_def_of_pos hb₀]
  ring

/-- Strict containment has a genuine finite witness above the uniform
trace, from the quadratic peak increase and exponentially small losses. -/
theorem heldMoments_attains_inside {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) {σ z : ℝ}
    (hσ : 0 < σ) (hz : z ∈ Ioo (-1 : ℝ) 1)
    (hx : ∀ i, |x i-μ| < sqrt 3 * σ) :
    ∃ t ∈ Ioc (0 : ℝ) 1, IsMaxOn (heldMomentsHeight x μ σ z) (Ioc 0 1) t := by
  let R : Fin n × Bool → ℝ → ℝ := fun i ↦ if i.2 then
    sideRatio σ z (x i.1-μ) else sideRatio σ (-z) (μ-x i.1)
  have hzL : -1 < -z := by linarith [hz.2]
  have hR (i : Fin n × Bool) : R i 0 < 1 := by
    rcases i with ⟨i,b⟩
    cases b
    · simp only [R, Bool.false_eq_true, reduceIte]
      exact ratio_side_lt hσ hzL ((show μ-x i ≤ |x i-μ| by simpa only [neg_sub] using neg_le_abs (x i-μ)).trans_lt (hx i))
    · simp only [R, ite_true]
      exact ratio_side_lt hσ hz.1 ((le_abs_self _).trans_lt (hx i))
  have hcont (i : Fin n × Bool) : ContinuousAt (R i) 0 := by
    rcases i with ⟨i,b⟩
    have h (z r : ℝ) : ContinuousAt (sideRatio σ z r) 0 := by
      unfold sideRatio
      have hw := (W_deriv z).continuousAt
      have hk := k_deriv.continuousAt
      fun_prop
    cases b <;> simp [R, h]
  have hnonempty : (Finset.univ : Finset (Fin n × Bool)).Nonempty :=
    ⟨(⟨0,hn⟩,true),Finset.mem_univ _⟩
  obtain ⟨i,_,hi⟩ := Finset.exists_max_image Finset.univ (fun i ↦ R i 0) hnonempty
  obtain ⟨b,hb,hb₁⟩ := exists_between (max_lt zero_lt_one (hR i))
  have hb₀ : 0 < b := (le_max_left _ _).trans_lt hb
  have hsmall : ∀ᶠ t in 𝓝[>] (0 : ℝ), ∀ i, R i t < b := by
    rw [Filter.eventually_all]
    intro j
    have hj := ((hi j (Finset.mem_univ _)).trans (le_max_right _ _)).trans_lt hb
    exact ((hcont j).tendsto.eventually (gt_mem_nhds hj)).filter_mono nhdsWithin_le_nhds
  have hdec := (inside_decay hb₀ hb₁).eventually (gt_mem_nhds (show (0 : ℝ) < 1/16 by norm_num))
  have hshape : ∀ᶠ t in 𝓝[>] (0 : ℝ), t ∈ Ioo 0 1 := Ioo_mem_nhdsGT zero_lt_one
  obtain ⟨t, ht, hsmall, hdec⟩ := (hshape.and (hsmall.and hdec)).exists
  have ht' : t ∈ Ioc (0 : ℝ) 1 := Ioo_subset_Ioc_self ht
  have hnR : 0 < (n : ℝ) := by exact_mod_cast hn
  have hbdec : b^(1/t) < t^2/16 := by
    have h := (div_lt_iff₀ (sq_pos_of_pos ht.1)).mp hdec
    linarith
  have hpair (i : Fin n) :
      sideRatio σ z (x i-μ) t ^ (1/t) + sideRatio σ (-z) (μ-x i) t ^ (1/t) <
        t^2/8 := by
    have h₁ := rpow_le_rpow (show 0 ≤ sideRatio σ z (x i-μ) t from
      div_nonneg (le_max_left _ _) (by linarith [hz.1]))
        (show sideRatio σ z (x i-μ) t ≤ b from (hsmall (i,true)).le) (one_div_nonneg.mpr ht.1.le)
    have h₂ := rpow_le_rpow (show 0 ≤ sideRatio σ (-z) (μ-x i) t from
      div_nonneg (le_max_left _ _) (by linarith [hz.2]))
        (show sideRatio σ (-z) (μ-x i) t ≤ b from (hsmall (i,false)).le) (one_div_nonneg.mpr ht.1.le)
    linarith
  have hΓ : 0 < a t := Gamma_pos_of_pos (by positivity [ht.1])
  have hv : 0 < v t := div_pos (gamma_pos_arg ht.1.le 3 (by norm_num)) (by positivity)
  have hw : 0 < W z t := sqrt_pos.mpr
    (add_pos_of_pos_of_nonneg hv (mul_nonneg (D_nonneg ht.1.le) (sq_nonneg z)))
  have hs : 0 < sqrt (1/3 : ℝ) := by positivity
  have hσ' : 0 < 2*σ := by positivity
  have hbase : 0 < W z t / (2*σ*a t) := div_pos hw (by positivity)
  have hbase₀ : 0 < sqrt (1/3 : ℝ) / (2*σ) := div_pos hs hσ'
  have hpeak : log (sqrt (1/3 : ℝ) / (2*σ)) + t^2/8 ≤ log (W z t / (2*σ*a t)) := by
    have h := log_width_excess ht' z
    rw [log_div hw.ne' hΓ.ne'] at h
    rw [log_div hs.ne' hσ'.ne', log_div hw.ne' (by positivity : 2*σ*a t ≠ 0),
      log_mul hσ'.ne' hΓ.ne']
    linarith
  have hfac (i : Fin n) : (sqrt (1/3 : ℝ) / (2*σ)) <
      W z t / (2*σ*a t) * (sideFactor σ z (x i-μ) t * sideFactor σ (-z) (μ-x i) t) := by
    unfold sideFactor
    rw [← exp_add, ← exp_log hbase, ← exp_add, ← exp_log hbase₀]
    exact exp_lt_exp.mpr (by linarith [hpair i])
  have hu : uniformHeight x μ σ = (sqrt (1/3 : ℝ) / (2*σ))^n := by
    unfold uniformHeight
    have h₁ (i : Fin n) : x i-μ < sqrt 3*σ := (le_abs_self _).trans_lt (hx i)
    have h₂ (i : Fin n) : μ-x i < sqrt 3*σ :=
      (show μ-x i ≤ |x i-μ| by simpa only [neg_sub] using neg_le_abs (x i-μ)).trans_lt (hx i)
    simp [edgeFactor, h₁, h₂]
  apply (heldMoments_compare x μ hσ hz).1.mpr
  refine ⟨t,ht',?_⟩
  rw [hu]
  unfold heldMomentsHeight
  simpa only [Finset.prod_mul_distrib, Finset.prod_const, Finset.card_univ, Fintype.card_fin] using
    (Finset.prod_lt_prod_of_nonempty₀ (s := (Finset.univ : Finset (Fin n)))
    (f := fun _ ↦ sqrt (1/3 : ℝ)/(2*σ))
    (g := fun i ↦ W z t/(2*σ*a t) * (sideFactor σ z (x i-μ) t *
      sideFactor σ (-z) (μ-x i) t))
    (fun _ _ ↦ hbase₀) (fun i _ ↦ hfac i) ⟨⟨0,hn⟩,Finset.mem_univ _⟩).le

/-- With both moments and skew held, strict containment and strict
exclusion both attain. At width contact the finite-witness test is exact. -/
theorem heldMoments_criterion {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) {σ z : ℝ}
    (hσ : 0 < σ) (hz : z ∈ Ioo (-1 : ℝ) 1) :
    let F := heldMomentsHeight x μ σ z
    let E := Ioc (0 : ℝ) 1
    let r := sqrt 3 * σ
    (∃ t ∈ E, IsMaxOn F E t) ↔
      (∀ i, |x i-μ| < r) ∨ (∃ i, r < |x i-μ|) ∨
        ((∀ i, |x i-μ| ≤ r) ∧ (∃ i, |x i-μ| = r) ∧
          ∃ t ∈ E, uniformHeight x μ σ ≤ F t) := by
  intro F E r
  constructor
  · intro hm
    by_cases hi : ∀ i, |x i-μ| < r
    · exact Or.inl hi
    by_cases ho : ∃ i, r < |x i-μ|
    · exact Or.inr (Or.inl ho)
    have hbound (i : Fin n) : |x i-μ| ≤ r := le_of_not_gt (fun h ↦ ho ⟨i,h⟩)
    have he : ∃ i, |x i-μ| = r := by
      by_contra! h
      exact hi (fun i ↦ lt_of_le_of_ne (hbound i) (h i))
    exact Or.inr (Or.inr ⟨hbound,he,(heldMoments_compare x μ hσ hz).1.mp hm⟩)
  · rintro (hi | ho | h)
    · exact heldMoments_attains_inside hn x μ hσ hz hi
    · exact heldMoments_attains_outside x μ hσ hz ho
    · exact (heldMoments_compare x μ hσ hz).1.mpr h.2.2

/-- If no finite shape attains, the centered uniform is at exact contact,
and its contact-penalized likelihood is the supremum. Any convergent
maximizing shape sequence tends to the uniform end. -/
theorem heldMoments_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) {σ z : ℝ}
    (hσ : 0 < σ) (hz : z ∈ Ioo (-1 : ℝ) 1) :
    let F := heldMomentsHeight x μ σ z
    let E := Ioc (0 : ℝ) 1
    let r := sqrt 3 * σ
    let H := uniformHeight x μ σ
    (¬ ∃ t ∈ E, IsMaxOn F E t) →
      (∀ i, |x i-μ| ≤ r) ∧ (∃ i, |x i-μ| = r) ∧ sSup (F '' E) = H ∧
        ∀ (t : ℕ → ℝ) (b : ℝ), (∀ᶠ i in atTop, t i ∈ E) →
          Tendsto t atTop (𝓝 b) → Tendsto (F ∘ t) atTop (𝓝 H) → b = 0 := by
  intro F E r H hno
  have hle (i : Fin n) : |x i-μ| ≤ r := le_of_not_gt
    (fun hi ↦ hno (heldMoments_attains_outside x μ hσ hz ⟨i,hi⟩))
  have he : ∃ i, |x i-μ| = r := by
    by_contra! h
    exact hno (heldMoments_attains_inside hn x μ hσ hz
      (fun i ↦ lt_of_le_of_ne (hle i) (h i)))
  have hc := heldMoments_compare x μ hσ hz
  refine ⟨hle,he,hc.2 hno,?_⟩
  intro t b ht htb htf
  have hb : b ∈ Icc (0 : ℝ) 1 := isClosed_Icc.mem_of_tendsto htb
    (ht.mono fun _ hi ↦ ⟨hi.1.le,hi.2⟩)
  by_contra hnz
  have hbE : b ∈ E := ⟨lt_of_le_of_ne hb.1 (Ne.symm hnz),hb.2⟩
  have htbE : Tendsto t atTop (𝓝[E] b) := tendsto_inf.mpr ⟨htb,tendsto_principal.mpr ht⟩
  have hlim := ((heldMoments_continuousOn x μ (z := z) hσ b hbE).tendsto.comp htbE)
  have hEq : F b = H := tendsto_nhds_unique hlim htf
  exact hno (hc.1.mpr ⟨b,hbE,hEq.ge⟩)

private noncomputable def meanRatio (z r : ℝ) (y : ℝ × ℝ) :=
  max 0 (2*r*y.1 + 2*k y.2*z) / (1+z)

private noncomputable def meanFactor (z r : ℝ) (y : ℝ × ℝ) :=
  exp (-((meanRatio z r y) ^ (1/y.2)))

/-- SGED with held mean and skew, in inverse width and reciprocal shape. -/
@[no_expose] noncomputable def heldMeanHeight {n : ℕ} (x : Fin n → ℝ) (μ z : ℝ) (y : ℝ × ℝ) :=
  (y.1 / a y.2)^n * ∏ i, meanFactor z (x i-μ) y * meanFactor (-z) (μ-x i) y

private theorem meanRatio_cont {y : ℝ × ℝ} (ht : 0 ≤ y.2) (z r : ℝ) :
    ContinuousAt (meanRatio z r) y := by
  unfold meanRatio
  have hk : ContinuousAt (fun q : ℝ × ℝ ↦ k q.2) y :=
    ((moment_cont ht z).2.1).comp continuousAt_snd
  fun_prop

private theorem heldMean_cont {n : ℕ} (x : Fin n → ℝ) (μ z : ℝ) {y : ℝ × ℝ} (ht : 0 < y.2) :
    ContinuousAt (heldMeanHeight x μ z) y := by
  unfold heldMeanHeight
  apply ContinuousAt.mul
  · have ha := ((moment_cont ht.le z).1).comp continuousAt_snd (x := y)
    apply ContinuousAt.pow
    exact continuousAt_fst.div ha (Gamma_pos_of_pos (by positivity)).ne'
  apply tendsto_finsetProd Finset.univ
  intro i _
  have h (e r : ℝ) : ContinuousAt (meanFactor e r) y := by
    unfold meanFactor
    apply continuous_exp.continuousAt.comp
    apply ContinuousAt.neg
    exact (continuousAt_rpow _ (Or.inr (one_div_pos.mpr ht))).comp₂
      (meanRatio_cont ht.le e r) (by fun_prop (disch := exact ht.ne'))
  exact ((h z _).mul (h (-z) _)).tendsto

private theorem meanRatio_face {z r u : ℝ} (_hz : -1 < z) :
    meanRatio z r (u,0) = max 0 (2*r*u+z) / (1+z) := by
  unfold meanRatio
  have hk : k 0 = 1/2 := by norm_num [k,a]
  simp [hk]

private theorem meanRatio_strict {z r u : ℝ} (hz : -1 < z) (hs : r*u < 1/2) :
    meanRatio z r (u,0) < 1 := by
  rw [meanRatio_face hz]
  have hz' : 0 < 1+z := by linarith
  exact (div_lt_iff₀ hz').mpr (by simpa only [one_mul] using max_lt hz' (by linarith))

private theorem meanRatio_outside {z r u : ℝ} (hz : -1 < z) (hs : 1/2 < r*u) :
    1 < meanRatio z r (u,0) := by
  rw [meanRatio_face hz]
  have hz' : 0 < 1+z := by linarith
  exact (lt_div_iff₀ hz').mpr (by simpa only [one_mul] using
    (show 1+z < 2*r*u+z by linarith).trans_le (le_max_right _ _))

private theorem mean_support_path {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {z u : ℝ}
    (hz : z ∈ Ioo (-1 : ℝ) 1) (hs : ∀ i, |x i-μ| * u < 1/2) (hu : 0 ≤ u) :
    Tendsto (fun t ↦ heldMeanHeight x μ z (u,t)) (𝓝[>] 0) (𝓝 (u^n)) := by
  have hpe : ContinuousAt (fun t : ℝ ↦ u / a t) 0 :=
    continuousAt_const.div (moment_cont (le_rfl : (0:ℝ) ≤ 0) z).1 (by simp [a])
  have hpeak := hpe.tendsto.mono_left (nhdsWithin_le_nhds (s := Ioi (0 : ℝ)))
  rw [show a 0 = 1 by simp [a], div_one] at hpeak
  have ht : Tendsto (fun t : ℝ ↦ 1/t) (𝓝[>] 0) atTop := by
    simpa only [one_div] using (tendsto_inv_nhdsGT_zero (𝕜 := ℝ))
  have hfac {e r : ℝ} (he : -1 < e) (hr : r*u < 1/2) :
      Tendsto (fun t ↦ meanFactor e r (u,t)) (𝓝[>] 0) (𝓝 1) := by
    have hc : ContinuousAt (fun t : ℝ ↦ meanRatio e r (u,t)) 0 :=
      (meanRatio_cont (y := (u,0)) (le_rfl : (0:ℝ) ≤ 0) e r).comp
        (show ContinuousAt (fun t : ℝ ↦ (u,t)) 0 by fun_prop)
    have hl := SG3Localization.uniform_loss_inside (meanRatio_strict he hr)
      (hc.tendsto.mono_left nhdsWithin_le_nhds) ht
      (Eventually.of_forall (fun _ ↦ div_nonneg (le_max_left _ _) (by linarith)))
    unfold meanFactor
    simpa only [Function.comp_def, neg_zero, exp_zero] using
      continuous_exp.continuousAt.tendsto.comp hl.neg
  have hprod : Tendsto (fun t ↦ ∏ i, meanFactor z (x i-μ) (u,t) *
      meanFactor (-z) (μ-x i) (u,t)) (𝓝[>] 0) (𝓝 1) := by
    have h := tendsto_finsetProd (Finset.univ : Finset (Fin n)) (a := fun _ ↦ 1*1) (fun i _ ↦
      (hfac hz.1 ((mul_le_mul_of_nonneg_right (le_abs_self (x i-μ)) hu).trans_lt (hs i))).mul
      (hfac (e := -z) (by linarith [hz.2]) ((mul_le_mul_of_nonneg_right
        (show μ-x i ≤ |x i-μ| by simpa only [neg_sub] using neg_le_abs (x i-μ)) hu).trans_lt (hs i))))
    simpa using h
  simpa only [heldMeanHeight, mul_one] using (hpeak.pow n).mul hprod

private theorem meanFactor_le_one {e r : ℝ} (he : -1 < e) (y : ℝ × ℝ) :
    meanFactor e r y ≤ 1 := by
  unfold meanFactor meanRatio
  exact exp_le_one_iff.mpr (neg_nonpos.mpr
    (rpow_nonneg (div_nonneg (le_max_left _ _) (by linarith)) _))

private theorem meanFactor_pos (e r : ℝ) (y : ℝ × ℝ) : 0 < meanFactor e r y := exp_pos _

private theorem mean_peak_band {n : ℕ} (x : Fin n → ℝ) (μ z : ℝ) {y : ℝ × ℝ}
    (hu : 0 < y.1) (ht : 0 ≤ y.2) (hz : z ∈ Ioo (-1 : ℝ) 1) :
    0 < heldMeanHeight x μ z y ∧ heldMeanHeight x μ z y ≤ (y.1 / a y.2)^n := by
  have hpeak : 0 < y.1 / a y.2 := div_pos hu (Gamma_pos_of_pos (by positivity))
  unfold heldMeanHeight meanFactor
  refine ⟨mul_pos (pow_pos hpeak _) (Finset.prod_pos fun _ _ ↦ mul_pos (exp_pos _) (exp_pos _)),?_⟩
  conv_rhs => rw [← mul_one ((y.1 / a y.2)^n)]
  apply mul_le_mul_of_nonneg_left _ (pow_nonneg hpeak.le _)
  apply Finset.prod_le_one₀
  · intro i _
    positivity
  · intro i _
    exact (mul_le_of_le_one_right (exp_pos _).le
      (meanFactor_le_one (by linarith [hz.2]) y)).trans (meanFactor_le_one hz.1 y)

private theorem a_lower_bound :
    ∃ c > 0, ∀ t ∈ Icc (0 : ℝ) 1, c ≤ a t := by
  have hc : ContinuousOn a (Icc (0 : ℝ) 1) := fun t ht ↦
    (moment_cont ht.1 0).1.continuousWithinAt
  obtain ⟨t,ht,hm⟩ := isCompact_Icc.exists_isMinOn ⟨0,by norm_num⟩ hc
  exact ⟨a t,Gamma_pos_of_pos (by positivity [ht.1]),fun r hr ↦ hm hr⟩

private theorem k_upper_bound :
    ∃ C > 0, ∀ t ∈ Icc (0 : ℝ) 1, k t ≤ C := by
  have hc : ContinuousOn k (Icc (0 : ℝ) 1) := fun t ht ↦
    (moment_cont ht.1 0).2.1.continuousWithinAt
  obtain ⟨t,ht,hm⟩ := isCompact_Icc.exists_isMaxOn ⟨0,by norm_num⟩ hc
  let C := max 1 (k t)
  exact ⟨C, zero_lt_one.trans_le (le_max_left _ _),
    fun r hr ↦ (show k r ≤ k t from hm hr).trans (le_max_right _ _)⟩

/-- Positive likelihood superlevels avoid scale collapse uniformly in
shape when at least one residual to the held mean is nonzero. -/
theorem heldMean_scale_localization {n : ℕ} {x : Fin n → ℝ} {μ z ε : ℝ}
    (hz : z ∈ Ioo (-1 : ℝ) 1) (hx : ∃ i, x i ≠ μ) (hε : 0 < ε) :
    ∃ B > 0, ∀ u ≥ B, ∀ t ∈ Ioc (0 : ℝ) 1, heldMeanHeight x μ z (u,t) < ε := by
  obtain ⟨i,hi⟩ := hx
  obtain ⟨g,hg,hG⟩ := a_lower_bound
  obtain ⟨K,hK,hKb⟩ := k_upper_bound
  let d := |x i-μ|/2
  have hd : 0 < d := div_pos (abs_pos.mpr (sub_ne_zero.mpr hi)) (by norm_num)
  let N := (n : ℝ)
  have ht : Tendsto (fun u : ℝ ↦ exp (N*log u + -(N*log g) - (d*u)^((1:ℝ)))) atTop (𝓝 0) :=
    tendsto_exp_atBot.comp (SG3Localization.log_peak_sub_power hd one_pos)
  obtain ⟨B₀,hB₀⟩ := eventually_atTop.mp (ht.eventually (gt_mem_nhds hε))
  let B := max 1 (max B₀ (max (K/d) (1/d)))
  refine ⟨B,zero_lt_one.trans_le (le_max_left _ _),?_⟩
  intro u hu t ht'
  have hu₀ : 0 < u := zero_lt_one.trans_le ((le_max_left _ _).trans hu)
  have ht₀ : 0 < t := ht'.1
  have hT : t ∈ Icc (0 : ℝ) 1 := ⟨ht₀.le,ht'.2⟩
  have hA : g ≤ a t := hG t hT
  have hK' : k t ≤ K := hKb t hT
  have hdu : K ≤ d*u := by
    have h : K/d ≤ B := (le_max_left _ _).trans ((le_max_right _ _).trans (le_max_right _ _))
    simpa [mul_comm] using (div_le_iff₀ hd).mp (h.trans hu)
  have hdu' : 1 ≤ d*u := by
    have h : 1/d ≤ B := (le_max_right _ _).trans ((le_max_right _ _).trans (le_max_right _ _))
    simpa [mul_comm] using (div_le_iff₀ hd).mp (h.trans hu)
  have hk : 0 < k t := div_pos (gamma_pos_arg ht₀.le 2 (by norm_num))
    (mul_pos (by norm_num) (Gamma_pos_of_pos (by positivity)))
  let q := (x i-μ)*u + k t*z
  have hq : d*u ≤ |q| := by
    have he := abs_sub_le q 0 (k t*z)
    have he' : q-k t*z = (x i-μ)*u := by unfold q; ring
    rw [sub_zero, zero_sub, he', abs_neg, abs_mul, abs_mul, abs_of_pos hu₀, abs_of_pos hk] at he
    have hzA : |z| ≤ 1 := abs_le.mpr (Ioo_subset_Icc_self hz)
    have hh := mul_le_mul_of_nonneg_left hzA hk.le
    unfold d at *
    linarith
  have hp : 1 ≤ 1/t := (le_div_iff₀ ht₀).mpr (by simpa using ht'.2)
  let g₀ : Fin n → ℝ :=
    fun j ↦ meanFactor z (x j-μ) (u,t) * meanFactor (-z) (μ-x j) (u,t)
  have hprod : (∏ j, g₀ j) ≤ g₀ i := by
    rw [← Finset.mul_prod_erase Finset.univ g₀ (Finset.mem_univ i)]
    apply mul_le_of_le_one_right (mul_pos (meanFactor_pos _ _ _) (meanFactor_pos _ _ _)).le
    apply Finset.prod_le_one₀
    · exact fun _ _ ↦ (mul_pos (meanFactor_pos _ _ _) (meanFactor_pos _ _ _)).le
    · intro j _
      exact (mul_le_of_le_one_right (meanFactor_pos _ _ _).le
        (meanFactor_le_one (by linarith [hz.2]) _)).trans (meanFactor_le_one hz.1 _)
  have hle (r e : ℝ) (he : e ∈ Ioo (-1 : ℝ) 1)
      (hlarge : d*u ≤ r*u+k t*e) :
      meanFactor e r (u,t) ≤ exp (-(d*u)) := by
    have hd' : d*u ≤ meanRatio e r (u,t) := by
      unfold meanRatio
      apply (le_div_iff₀ (by linarith [he.1] : 0 < 1+e)).mpr
      have h : (d*u)*(1+e) ≤ (d*u)*2 :=
        mul_le_mul_of_nonneg_left (by linarith [he.2]) (by positivity)
      exact h.trans (le_max_of_le_right (by dsimp; linarith))
    unfold meanFactor
    apply exp_le_exp.mpr
    apply neg_le_neg
    exact ((show d*u ≤ (d*u)^((1:ℝ)) by rw [rpow_one]).trans
      (rpow_le_rpow_of_exponent_le hdu' hp)).trans
      (rpow_le_rpow (by positivity) hd' (by positivity))
  have hg₀ : g₀ i ≤ exp (-(d*u)) := by
    by_cases h : 0 ≤ q
    · have h' : d*u ≤ q := (abs_of_nonneg h) ▸ hq
      exact (mul_le_of_le_one_right (meanFactor_pos _ _ _).le
        (meanFactor_le_one (by linarith [hz.2]) _)).trans (hle _ _ hz h')
    · have h' : d*u ≤ -q := (abs_of_neg (lt_of_not_ge h)) ▸ hq
      have he : -q = (μ-x i)*u + k t*(-z) := by unfold q; ring
      rw [he] at h'
      exact (mul_le_of_le_one_left (meanFactor_pos _ _ _).le
        (meanFactor_le_one hz.1 _)).trans (hle _ _ ⟨by linarith [hz.2],by linarith [hz.1]⟩ h')
  have hP : (u/a t)^n ≤ (u/g)^n :=
    pow_le_pow_left₀ (div_nonneg hu₀.le (hg.trans_le hA).le)
      (div_le_div_of_nonneg_left hu₀.le hg hA) _
  have hpn : (u/g)^n = exp (N*log u + -(N*log g)) := by
    conv_rhs =>
      rw [← sub_eq_add_neg, ← mul_sub, ← log_div hu₀.ne' hg.ne', ← log_pow,
        exp_log (pow_pos (div_pos hu₀ hg) n)]
  have hB' : B₀ ≤ B := (le_max_left _ _).trans (le_max_right _ _)
  calc
    _ ≤ (u/g)^n * exp (-(d*u)) :=
      mul_le_mul hP (hprod.trans hg₀)
        (Finset.prod_nonneg fun _ _ ↦ (mul_pos (meanFactor_pos _ _ _) (meanFactor_pos _ _ _)).le)
        (pow_nonneg (div_pos hu₀ hg).le _)
    _ = _ := by rw [hpn, ← exp_add, rpow_one, sub_eq_add_neg]
    _ < ε := hB₀ u (hB'.trans hu)

private theorem heldMean_le_factor {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {z : ℝ}
    (i : Fin n) (hz : z ∈ Ioo (-1 : ℝ) 1) {y : ℝ × ℝ} (hu : 0 < y.1) (ht : 0 ≤ y.2) :
    heldMeanHeight x μ z y ≤ (y.1/a y.2)^n * meanFactor z (x i-μ) y ∧
    heldMeanHeight x μ z y ≤ (y.1/a y.2)^n * meanFactor (-z) (μ-x i) y := by
  have h₁ : -1 < -z := by linarith [hz.2]
  have hpeak : 0 ≤ (y.1/a y.2)^n := pow_nonneg
    (div_pos hu (Gamma_pos_of_pos (by positivity))).le _
  let f := fun j ↦ meanFactor z (x j-μ) y * meanFactor (-z) (μ-x j) y
  have hpos (j : Fin n) : 0 ≤ f j := (mul_pos (meanFactor_pos _ _ _) (meanFactor_pos _ _ _)).le
  have hone (j : Fin n) : f j ≤ 1 :=
    (mul_le_of_le_one_right (meanFactor_pos _ _ _).le (meanFactor_le_one h₁ y)).trans
      (meanFactor_le_one hz.1 y)
  have hprod : (∏ j, f j) ≤ f i := by
    rw [← Finset.mul_prod_erase Finset.univ f (Finset.mem_univ i)]
    exact mul_le_of_le_one_right (hpos i) (Finset.prod_le_one₀ (fun j _ ↦ hpos j)
      (fun j _ ↦ hone j))
  exact ⟨mul_le_mul_of_nonneg_left (hprod.trans (mul_le_of_le_one_right
    (meanFactor_pos _ _ _).le (meanFactor_le_one h₁ y))) hpeak,
    mul_le_mul_of_nonneg_left (hprod.trans (mul_le_of_le_one_left
      (meanFactor_pos _ _ _).le (meanFactor_le_one hz.1 y))) hpeak⟩

/-- A constant sample at the held mean gives unbounded height with held
skew. This path uses the allowed shape-one slice. -/
theorem heldMean_collapse {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} {μ z : ℝ}
    (hx : ∀ i, x i = μ) :
    Tendsto (fun u ↦ heldMeanHeight x μ z (u,1)) atTop atTop := by
  let C := ∏ i : Fin n, meanFactor z 0 (0,1) * meanFactor (-z) 0 (0,1)
  have hC : 0 < C := Finset.prod_pos fun _ _ ↦ mul_pos (meanFactor_pos _ _ _) (meanFactor_pos _ _ _)
  have hp := tendsto_rpow_atTop (show 0 < (n : ℝ) by exact_mod_cast hn)
  apply (hp.atTop_mul_pos hC tendsto_const_nhds).congr
  intro u
  unfold heldMeanHeight
  have ha : a 1 = 1 := by norm_num [a]
  rw [ha,div_one,rpow_natCast]
  congr 1
  apply Finset.prod_congr rfl
  intro i _
  simp [hx,meanFactor,meanRatio]

private theorem heldMean_uniform_le_upper {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {z ρ M : ℝ}
    (hz : z ∈ Ioo (-1 : ℝ) 1) (hρ : 0 < ρ) (hx : ∀ i, |x i-μ| ≤ ρ)
    (hM : ∀ y ∈ Ioi (0 : ℝ) ×ˢ Ioc (0 : ℝ) 1, heldMeanHeight x μ z y ≤ M) :
    (1/(2*ρ))^n ≤ M := by
  let U := 1/(2*ρ)
  have hU : 0 < U := by unfold U; positivity
  have hlim : Tendsto (fun u : ℝ ↦ u^n) (𝓝[<] U) (𝓝 (U^n)) :=
    (continuous_id.pow n).continuousAt.tendsto.mono_left nhdsWithin_le_nhds
  apply le_of_tendsto hlim
  filter_upwards [Ioo_mem_nhdsLT hU] with u hu
  have hu' : ρ*u < 1/2 := by
    have h := (lt_div_iff₀ (show 0 < 2*ρ by positivity)).mp hu.2
    nlinarith
  have hsup (i : Fin n) : |x i-μ| * u < 1/2 :=
    (mul_le_mul_of_nonneg_right (hx i) hu.1.le).trans_lt hu'
  apply le_of_tendsto (mean_support_path x μ hz hsup hu.1.le)
  filter_upwards [Ioo_mem_nhdsGT (show (0 : ℝ) < 1 by norm_num)] with t ht
  exact hM (u,t) ⟨hu.1,Ioo_subset_Ioc_self ht⟩

private theorem heldMean_limit_classification {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {z M ρ : ℝ}
    (hz : z ∈ Ioo (-1 : ℝ) 1) (hM : 0 < M) (hρ : 0 < ρ)
    (hi : ∃ i, |x i-μ| = ρ)
    {y : ℕ → ℝ × ℝ} {b : ℝ × ℝ}
    (hy : ∀ᶠ j in atTop, y j ∈ Ioi (0 : ℝ) ×ˢ Ioc (0 : ℝ) 1)
    (hb : Tendsto y atTop (𝓝 b)) (hf : Tendsto (heldMeanHeight x μ z ∘ y) atTop (𝓝 M)) :
    (b ∈ Ioi (0 : ℝ) ×ˢ Ioc (0 : ℝ) 1 ∧ heldMeanHeight x μ z b = M) ∨
      (b.2 = 0 ∧ M ≤ (1/(2*ρ))^n) := by
  let K := Ici (0 : ℝ) ×ˢ Icc (0 : ℝ) 1
  have hbK : b ∈ K := (isClosed_Ici.prod isClosed_Icc : IsClosed K).mem_of_tendsto hb
    (hy.mono fun _ h ↦ ⟨h.1.le,h.2.1.le,h.2.2⟩)
  have hB : 0 < a b.2 := Gamma_pos_of_pos (by positivity [hbK.2.1])
  have hsnd : Tendsto (fun j ↦ (y j).2) atTop (𝓝 b.2) :=
    continuous_snd.continuousAt.tendsto.comp hb
  have hfst : Tendsto (fun j ↦ (y j).1) atTop (𝓝 b.1) :=
    continuous_fst.continuousAt.tendsto.comp hb
  have hca := (moment_cont hbK.2.1 z).1.tendsto.comp hsnd
  have hpk := (hfst.div hca hB.ne').pow n
  have hlim : M ≤ (b.1/a b.2)^n := le_of_tendsto_of_tendsto hf hpk
    (hy.mono fun j hj ↦ (mean_peak_band x μ z hj.1 hj.2.1.le hz).2)
  have hbu : 0 < b.1 := by
    by_contra! h
    have h0 : b.1 = 0 := le_antisymm h hbK.1
    by_cases hn : n = 0
    · obtain ⟨i,_⟩ := hi
      exact (Fin.elim0 (hn ▸ i) : False)
    · rw [h0,zero_div,zero_pow hn] at hlim
      exact hM.not_ge hlim
  rcases hbK.2.1.eq_or_lt with h0 | ht
  · right
    have h0' : b.2 = 0 := h0.symm
    refine ⟨h0',?_⟩
    have hup : b.1 ≤ 1/(2*ρ) := by
      by_contra! h
      obtain ⟨i,hi⟩ := hi
      have hp : 1/2 < ρ*b.1 := by
        have hh := (div_lt_iff₀ (show 0 < 2*ρ by positivity)).mp h
        nlinarith
      let r := x i-μ
      have ht₀ : Tendsto (fun j ↦ (y j).2) atTop (𝓝[>] 0) :=
        tendsto_inf.mpr ⟨h0' ▸ hsnd,tendsto_principal.mpr (hy.mono fun _ h ↦ h.2.1)⟩
      have hsh : Tendsto (fun j ↦ 1/(y j).2) atTop atTop := by
        simpa only [one_div, Function.comp_def] using tendsto_inv_nhdsGT_zero.comp ht₀
      have hcontr {e v : ℝ} (he : -1 < e) (hv : 1/2 < v*b.1)
          (hc : ∀ᶠ j in atTop, heldMeanHeight x μ z (y j) ≤
            ((y j).1/a (y j).2)^n * meanFactor e v (y j)) : False := by
        have hR := (meanRatio_cont hbK.2.1 e v).tendsto.comp hb
        have hR' : 1 < meanRatio e v b := by
          rw [show b = (b.1,0) from Prod.ext rfl h0']
          exact meanRatio_outside he hv
        have hl := SG3Localization.uniform_loss_outside hR' hR hsh
        have hzlim : Tendsto (fun j ↦ meanFactor e v (y j)) atTop (𝓝 0) :=
          tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp hl)
        have hh := hpk.mul hzlim
        rw [mul_zero] at hh
        exact hM.not_ge (le_of_tendsto_of_tendsto hf hh hc)
      rcases le_or_gt 0 r with hr | hr
      · have he : r = ρ := (abs_of_nonneg hr) ▸ hi
        exact hcontr (e := z) (v := r) hz.1 (by rwa [he])
          (hy.mono fun j hj ↦ (heldMean_le_factor x μ i hz hj.1 hj.2.1.le).1)
      · have he : -r = ρ := (abs_of_neg hr) ▸ hi
        have he' : μ-x i = ρ := by dsimp [r] at he; linarith
        exact hcontr (e := -z) (v := μ-x i) (by linarith [hz.2]) (by rwa [he'])
          (hy.mono fun j hj ↦ (heldMean_le_factor x μ i hz hj.1 hj.2.1.le).2)
    rw [h0',show a 0=1 by simp [a],div_one] at hlim
    exact hlim.trans (pow_le_pow_left₀ hbu.le hup _)
  · exact Or.inl ⟨⟨hbu,ht,hbK.2.2⟩,
      tendsto_nhds_unique ((heldMean_cont x μ z ht).tendsto.comp hb) hf⟩

/-- At held mean and skew, a constant sample at the mean collapses.
Otherwise the centered range-uniform height decides attainment by a
finite witness. If unattained, that height is the supremum and every
convergent maximizing sequence has reciprocal shape tending to zero. -/
theorem heldMean_criterion_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ)
    {z : ℝ} (hz : z ∈ Ioo (-1 : ℝ) 1) :
    let F := heldMeanHeight x μ z
    let E := Ioi (0 : ℝ) ×ˢ Ioc (0 : ℝ) 1
    ((∀ i, x i = μ) ∧ Tendsto (fun u ↦ F (u,1)) atTop atTop ∧
      ¬ ∃ y ∈ E, IsMaxOn F E y) ∨
    (∃ i : Fin n, 0 < |x i-μ| ∧ (∀ j, |x j-μ| ≤ |x i-μ|) ∧
      let H := (1/(2*|x i-μ|))^n
      ((∃ y ∈ E, IsMaxOn F E y) ↔ ∃ y ∈ E, H ≤ F y) ∧
      ((¬ ∃ y ∈ E, IsMaxOn F E y) →
        sSup (F '' E) = H ∧ ∀ (y : ℕ → ℝ × ℝ) (b : ℝ × ℝ),
          (∀ᶠ j in atTop, y j ∈ E) → Tendsto y atTop (𝓝 b) →
          Tendsto (F ∘ y) atTop (𝓝 H) → b.2 = 0)) := by
  intro F E
  by_cases hx : ∃ i, x i ≠ μ
  · right
    let j : Fin n := ⟨0,hn⟩
    obtain ⟨i,_,hi⟩ := Finset.exists_max_image Finset.univ (fun i ↦ |x i-μ|)
      ⟨j,Finset.mem_univ j⟩
    let ρ := |x i-μ|
    have hρ : 0 < ρ := by
      obtain ⟨k,hk⟩ := hx
      exact (abs_pos.mpr (sub_ne_zero.mpr hk)).trans_le (hi k (Finset.mem_univ k))
    have hdata (k : Fin n) : |x k-μ| ≤ ρ := hi k (Finset.mem_univ k)
    refine ⟨i,hρ,hdata,?_⟩
    let H : ℝ := (1/(2*ρ))^n
    let V := F '' E
    have h₁ : (1,1) ∈ E := by norm_num [E]
    have hP : 0 < F (1,1) :=
      (mean_peak_band x μ z (y := (1,1)) one_pos zero_le_one hz).1
    obtain ⟨g,hg,hG⟩ := a_lower_bound
    obtain ⟨B,hB,hupper⟩ := heldMean_scale_localization hz hx (half_pos hP)
    have hbd : BddAbove V := ⟨max ((B/g)^n) (F (1,1)/2),by
      rintro _ ⟨y,hy,rfl⟩
      by_cases h : y.1 ≤ B
      · have ha := hG y.2 ⟨hy.2.1.le,hy.2.2⟩
        have hg' := hg.trans_le ha
        refine ((mean_peak_band x μ z hy.1 hy.2.1.le hz).2.trans ?_).trans (le_max_left _ _)
        exact pow_le_pow_left₀ (div_nonneg hy.1.le hg'.le)
          ((div_le_div_of_nonneg_left hy.1.le hg ha).trans (div_le_div_of_nonneg_right h hg.le)) _
      · exact (hupper _ (le_of_lt (lt_of_not_ge h)) _ hy.2).le.trans (le_max_right _ _)⟩
    let M := sSup V
    have hP' : F (1,1) ≤ M := le_csSup hbd (mem_image_of_mem F h₁)
    have hM₀ : 0 < M := hP.trans_le hP'
    have hH : H ≤ M := heldMean_uniform_le_upper x μ hz hρ hdata
      (fun y hy ↦ le_csSup hbd (mem_image_of_mem F hy))
    have hmain : (∃ y ∈ E, IsMaxOn F E y) ∨ M = H := by
      obtain ⟨s,_,hs,hmem⟩ := exists_seq_tendsto_sSup
        ⟨F (1,1),mem_image_of_mem F h₁⟩ hbd
      choose y hy he using hmem
      have hval : Tendsto (F ∘ y) atTop (𝓝 M) :=
        hs.congr (fun j ↦ (he j).symm)
      let K := Icc (0 : ℝ) B ×ˢ Icc (0 : ℝ) 1
      have hK : ∀ᶠ j in atTop, y j ∈ K := by
        have hgt : F (1,1)/2 < M := (half_lt_self hP).trans_le hP'
        filter_upwards [hval.eventually (lt_mem_nhds hgt)] with j hj
        refine ⟨⟨(hy j).1.le,?_⟩, (hy j).2.1.le, (hy j).2.2⟩
        by_contra! hh
        exact hj.not_gt (hupper _ hh.le _ (hy j).2)
      obtain ⟨b,_,φ,hφ,hseq⟩ := (isCompact_Icc.prod isCompact_Icc).tendsto_subseq' hK.frequently
      have hsub := heldMean_limit_classification x μ hz hM₀ hρ ⟨i,rfl⟩
        (Eventually.of_forall fun j ↦ hy (φ j)) hseq (hval.comp hφ.tendsto_atTop)
      rcases hsub with ⟨hb,he⟩ | ⟨_,hM⟩
      · exact Or.inl ⟨b,hb,fun y hy ↦ (le_csSup hbd (mem_image_of_mem F hy)).trans_eq he.symm⟩
      · exact Or.inr (le_antisymm hM hH)
    have hi₁ : (∃ y ∈ E, IsMaxOn F E y) ↔ ∃ y ∈ E, H ≤ F y := by
      constructor
      · rintro ⟨y,hy,hm⟩
        exact ⟨y,hy,heldMean_uniform_le_upper x μ hz hρ hdata (fun _ h ↦ hm h)⟩
      · rintro ⟨y,hy,hh⟩
        rcases hmain with h | h
        · exact h
        · exact ⟨y,hy,fun a ha ↦ ((le_csSup hbd (mem_image_of_mem F ha)).trans_eq h).trans hh⟩
    refine ⟨hi₁,?_⟩
    intro hn
    have hMH := hmain.resolve_left hn
    refine ⟨hMH,?_⟩
    intro y b hy hb hf
    have hf' : Tendsto (F ∘ y) atTop (𝓝 M) := hMH.symm ▸ hf
    rcases heldMean_limit_classification x μ hz hM₀ hρ ⟨i,rfl⟩ hy hb hf' with h | h
    · exact (hn ⟨b,h.1,fun a ha ↦ (le_csSup hbd (mem_image_of_mem F ha)).trans_eq h.2.symm⟩).elim
    · exact h.1
  · left
    have hzero : ∀ i, x i = μ := fun i ↦ not_ne_iff.mp (fun h ↦ hx ⟨i,h⟩)
    have hlim := heldMean_collapse (z := z) hn hzero
    refine ⟨hzero,hlim,?_⟩
    rintro ⟨b,hb,hm⟩
    obtain ⟨u,hu,hgt⟩ := ((eventually_gt_atTop (0 : ℝ)).and
      (hlim.eventually (eventually_gt_atTop (F b)))).exists
    exact hgt.not_ge (hm (show (u,1) ∈ E from ⟨hu,by norm_num⟩))

private theorem reciprocal_power_limit {f : ℝ → ℝ} {d : ℝ}
    (h₀ : f 0 = 1) (hd : HasDerivAt f d 0) :
    Tendsto (fun t : ℝ ↦ (f t)^(1/t)) (𝓝[>] 0) (𝓝 (exp d)) := by
  have hl : HasDerivAt (fun t ↦ log (f t)) d 0 := by
    simpa [h₀, Function.comp_def] using
      (hasDerivAt_log (show f 0 ≠ 0 by simp [h₀])).comp 0 hd
  have ht := hl.tendsto_slope.mono_left (nhdsGT_le_nhdsNE 0)
  simp only [slope_fun_def_field,h₀,log_one,sub_zero] at ht
  apply (continuous_exp.continuousAt.tendsto.comp ht).congr'
  have hn : Ioi (0 : ℝ) ∈ 𝓝 (f 0) := by rw [h₀]; exact Ioi_mem_nhds zero_lt_one
  filter_upwards [(hd.continuousAt.tendsto.eventually hn).filter_mono
    (nhdsWithin_le_nhds (s := Ioi (0 : ℝ)))] with t ht
  simp [rpow_def_of_pos ht,div_eq_mul_inv,mul_comm]

/-- At exact held-width contact, the optimized two-extreme expression
has the weighted contact penalty, for positive extreme multiplicities. -/
theorem weighted_extreme_penalty_limit {w A B : ℝ}
    (hw : w ∈ Ioo (0 : ℝ) 1) (hA : 0 < A) (hB : 0 < B) :
    Tendsto (fun t : ℝ ↦
      (sqrt 3 * sqrt (Gamma (1+3*t) / (3*Gamma (1+t)) +
        (3*(Gamma (1+3*t) / (3*Gamma (1+t))) -
          4*(Gamma (1+2*t) / (2*Gamma (1+t)))^2)*(1-2*w)^2))^(1/t) /
      (w * (w/A)^(t/(1-t)) + (1-w) * ((1-w)/B)^(t/(1-t)))^((1-t)/t))
      (𝓝[>] 0) (𝓝 (exp (-eulerMascheroniConstant) * (A/w)^w * (B/(1-w))^(1-w))) := by
  let z := 1-2*w
  let q (t : ℝ) := t/(1-t)
  let f (u : ℝ) := w * (w/A)^u + (1-w) * ((1-w)/B)^u
  have h1w : 0 < 1-w := sub_pos.mpr hw.2
  have hnum₀ : sqrt 3 * W z 0 = 1 := by rw [W_zero,sqrt_mul_cancel]
  have hnumd : HasDerivAt (fun t ↦ sqrt 3 * W z t) (-eulerMascheroniConstant) 0 := by
    convert (W_deriv z).const_mul (sqrt 3) using 1
    calc
      _ = -eulerMascheroniConstant * 1 := by ring
      _ = -eulerMascheroniConstant * (sqrt 3 * sqrt (1/3)) := by rw [sqrt_mul_cancel]
      _ = _ := by ring
  have hnum := reciprocal_power_limit hnum₀ hnumd
  have hf₀ : f 0 = 1 := by unfold f; simp
  have hfd : HasDerivAt f (w*log (w/A)+(1-w)*log ((1-w)/B)) 0 := by
    have h₁ := ((hasDerivAt_id (0 : ℝ)).const_rpow (div_pos hw.1 hA)).const_mul w
    have h₂ := ((hasDerivAt_id (0 : ℝ)).const_rpow (div_pos h1w hB)).const_mul (1-w)
    convert h₁.add h₂ using 1
    · funext t
      rfl
    · simp only [id_eq, rpow_zero, mul_one]
  have hq : Tendsto q (𝓝[>] 0) (𝓝[>] 0) := by
    apply tendsto_inf.mpr
    have hc : ContinuousAt q 0 := by unfold q; fun_prop (disch := norm_num)
    have hq₀ : q 0 = 0 := by simp [q]
    refine ⟨?_,tendsto_principal.mpr ?_⟩
    · have h := hc.tendsto.mono_left (nhdsWithin_le_nhds (s := Ioi (0 : ℝ)))
      rwa [hq₀] at h
    · filter_upwards [Ioo_mem_nhdsGT (show (0:ℝ) < 1 by norm_num)] with t ht
      exact div_pos ht.1 (sub_pos.mpr ht.2)
  have hden := (reciprocal_power_limit hf₀ hfd).comp hq
  have hs := hnum.div hden (exp_pos _).ne'
  have hval : exp (-eulerMascheroniConstant) /
      exp (w*log (w/A)+(1-w)*log ((1-w)/B)) =
      exp (-eulerMascheroniConstant) * (A/w)^w * (B/(1-w))^(1-w) := by
    rw [rpow_def_of_pos (div_pos hA hw.1),rpow_def_of_pos (div_pos hB h1w)]
    have hlog₁ : log (A/w) = -log (w/A) := by
      rw [log_div hA.ne' hw.1.ne',log_div hw.1.ne' hA.ne']; ring
    have hlog₂ : log (B/(1-w)) = -log ((1-w)/B) := by
      rw [log_div hB.ne' h1w.ne',log_div h1w.ne' hB.ne']; ring
    rw [hlog₁,hlog₂,div_eq_mul_inv,← exp_neg]
    conv_lhs => rw [← exp_add]
    conv_rhs => rw [← exp_add,← exp_add]
    congr 1
    ring
  rw [hval] at hs
  apply hs.congr
  intro t
  change (sqrt 3 * W z t)^(1/t) / (f (q t))^(1/q t) =
    (sqrt 3 * W z t)^(1/t) / (f (q t))^((1-t)/t)
  rw [show 1/q t=(1-t)/t by unfold q; rw [one_div,inv_div]]

/-- For either orientation a mean-and-sd uniform contact ratio is
bounded below by the broad-side half-moment ratio, uniformly in skew. -/
theorem centered_contact_ratio_lower {t z : ℝ} (ht : 0 ≤ t) (hz : -1 < z) :
    2 * (Gamma (1+2*t) / (2*Gamma (1+t))) ≤
      (sqrt 3 * sqrt (Gamma (1+3*t) / (3*Gamma (1+t)) +
          (3*(Gamma (1+3*t) / (3*Gamma (1+t))) -
            4*(Gamma (1+2*t) / (2*Gamma (1+t)))^2)*z^2) +
        2*(Gamma (1+2*t) / (2*Gamma (1+t)))*z)/(1+z) := by
  change 2*k t ≤ ratio z t
  have hD := D_nonneg ht
  have hk : 0 < k t := div_pos (gamma_pos_arg ht 2 (by norm_num))
    (mul_pos (by norm_num) (Gamma_pos_of_pos (by positivity)))
  have hW : 2*k t ≤ sqrt 3 * W z t := by
    have he : 2*k t = sqrt ((2*k t)^2) := (sqrt_sq (by positivity)).symm
    unfold W
    rw [he,← sqrt_mul (by norm_num : (0 : ℝ) ≤ 3)]
    apply sqrt_le_sqrt
    unfold D at *
    nlinarith [mul_nonneg hD (sq_nonneg z)]
  unfold ratio
  exact (le_div_iff₀ (by linarith : 0 < 1+z)).mpr (by nlinarith)

private noncomputable def gammaSpread (t : ℝ) :=
  log (Gamma (1+t)) + log (Gamma (1+3*t)) - 2*log (Gamma (1+2*t))

private noncomputable def spreadTerm (j t : ℝ) :=
  log (1+t^2/((j+t)*(j+3*t)))

private theorem spreadTerm_strict {j a b : ℝ} (hj : 0 < j) (ha : 0 < a) (hab : a < b) :
    spreadTerm j a < spreadTerm j b := by
  have hb := ha.trans hab
  have he (t : ℝ) (ht : 0 < t) : t^2/((j+t)*(j+3*t)) =
      1/((j/t+1)*(j/t+3)) := by
    field_simp [ht.ne', (show j+t ≠ 0 by positivity), (show j+3*t ≠ 0 by positivity)]
  have hlt := div_lt_div_of_pos_left hj ha hab
  have hp : (j/b+1)*(j/b+3) < (j/a+1)*(j/a+3) :=
    mul_lt_mul (by linarith) (by linarith) (by positivity) (by positivity)
  have hr := one_div_lt_one_div_of_lt (by positivity : 0 < (j/b+1)*(j/b+3)) hp
  unfold spreadTerm
  rw [he a ha,he b hb]
  exact log_lt_log (by positivity) (by linarith)

private theorem spread_sum {t : ℝ} (ht : 0 < t) (n : ℕ) :
    BohrMollerup.logGammaSeq (1+t) n + BohrMollerup.logGammaSeq (1+3*t) n -
      2*BohrMollerup.logGammaSeq (1+2*t) n =
      ∑ j ∈ Finset.range (n+1), spreadTerm ((j : ℝ)+1) t := by
  unfold BohrMollerup.logGammaSeq
  have hcancel : 1+t+(1+3*t)-2*(1+2*t) = 0 := by ring
  calc
    _ = ∑ j ∈ Finset.range (n+1),
        (2*log (1+2*t+j) - log (1+t+j) - log (1+3*t+j)) := by
      rw [Finset.sum_sub_distrib,Finset.sum_sub_distrib,← Finset.mul_sum]
      ring
    _ = _ := by
      apply Finset.sum_congr rfl
      intro j _
      let a := (j : ℝ)+1
      have ha : 0 < a := by unfold a; positivity
      have hp : 0 < a+2*t := by positivity
      have hq : 0 < (a+t)*(a+3*t) := by positivity
      have harg : 1+t^2/((a+t)*(a+3*t)) = (a+2*t)^2/((a+t)*(a+3*t)) := by
        apply (eq_div_iff hq.ne').mpr
        rw [add_mul,one_mul,div_mul_cancel₀ _ hq.ne']
        ring
      rw [show 1+2*t+(j:ℝ)=a+2*t by unfold a; ring,
        show 1+t+(j:ℝ)=a+t by unfold a; ring,
        show 1+3*t+(j:ℝ)=a+3*t by unfold a; ring]
      change _ = spreadTerm a t
      rw [spreadTerm,harg,log_div (pow_ne_zero _ hp.ne') hq.ne',log_pow,
        log_mul (by positivity : a+t ≠ 0) (by positivity : a+3*t ≠ 0)]
      push_cast
      ring

/-- The normalized Gamma ratio controlling the centered half endpoint
is strictly increasing in reciprocal shape. -/
theorem gamma_spread_strict :
    StrictMonoOn (fun t : ℝ ↦
      log (Gamma (1+t)) + log (Gamma (1+3*t)) - 2*log (Gamma (1+2*t))) (Ioi 0) := by
  change StrictMonoOn gammaSpread (Ioi 0)
  intro x hx y hy hxy
  have hx' : 0 < x := hx
  have hy' : 0 < y := hy
  let F (t : ℝ) (n : ℕ) := ∑ j ∈ Finset.range (n+1), spreadTerm ((j : ℝ)+1) t
  have hF {t : ℝ} (ht : 0 < t) : Tendsto (F t) atTop (𝓝 (gammaSpread t)) := by
    have h₁ := BohrMollerup.tendsto_log_gamma (show 0 < 1+t by positivity)
    have h₂ := BohrMollerup.tendsto_log_gamma (show 0 < 1+2*t by positivity)
    have h₃ := BohrMollerup.tendsto_log_gamma (show 0 < 1+3*t by positivity)
    exact ((h₁.add h₃).sub (h₂.const_mul 2)).congr fun n ↦ spread_sum ht n
  let d := spreadTerm 1 y - spreadTerm 1 x
  have hd : 0 < d := sub_pos.mpr (spreadTerm_strict one_pos hx' hxy)
  have he (n : ℕ) : d ≤ F y n - F x n := by
    unfold F
    rw [← Finset.sum_sub_distrib]
    simpa only [d, Nat.cast_zero, zero_add] using Finset.single_le_sum
      (f := fun j : ℕ ↦ spreadTerm ((j : ℝ)+1) y - spreadTerm ((j : ℝ)+1) x)
      (fun j _ ↦ sub_nonneg.mpr (spreadTerm_strict (by positivity) hx' hxy).le)
      (show 0 ∈ Finset.range (n+1) from Finset.mem_range.mpr (Nat.zero_lt_succ n))
  have h := ge_of_tendsto ((hF hy').sub (hF hx')) (Eventually.of_forall he)
  exact sub_pos.mp (hd.trans_le h)

private theorem gammaSpread_ratio {t : ℝ} (ht : 0 ≤ t) :
    v t/(k t)^2 = (4/3)*exp (gammaSpread t) := by
  have h1 : 0 < Gamma (1+t) := Gamma_pos_of_pos (by positivity)
  have h2 := gamma_pos_arg ht 2 (by norm_num)
  have h3 := gamma_pos_arg ht 3 (by norm_num)
  unfold v k a gammaSpread
  rw [exp_sub,exp_add,exp_log h1,exp_log h3,
    show 2*log (Gamma (1+2*t))=log (Gamma (1+2*t)^2) by simp [log_pow],
    exp_log (sq_pos_of_pos h2)]
  field_simp [h1.ne',h2.ne']
  norm_num

/-- The supported right half endpoint under both moment holds moves
strictly to the left as the finite shape increases. The statement uses
reciprocal shape, so the endpoint is strictly increasing. -/
theorem centered_right_endpoint_strict {μ σ : ℝ} (hσ : 0 < σ) :
    StrictMonoOn (fun t : ℝ ↦ μ - σ /
      sqrt ((4/3)*exp (log (Gamma (1+t)) + log (Gamma (1+3*t)) -
        2*log (Gamma (1+2*t))) - 1)) (Ioi 0) := by
  change StrictMonoOn (fun t : ℝ ↦ μ - σ / sqrt ((4/3)*exp (gammaSpread t)-1)) (Ioi 0)
  have hpos (t : ℝ) (ht : 0 < t) : 0 < (4/3)*exp (gammaSpread t)-1 := by
    have hk : 0 < k t := div_pos (gamma_pos_arg ht.le 2 (by norm_num))
      (mul_pos (by norm_num) (Gamma_pos_of_pos (by positivity)))
    have hD := D_nonneg ht.le
    unfold D at hD
    rw [← gammaSpread_ratio ht.le, sub_pos, lt_div_iff₀ (sq_pos_of_pos hk), one_mul]
    nlinarith [sq_pos_of_pos hk]
  intro t₁ ht₁ t₂ ht₂ hlt
  have h : exp (gammaSpread t₁) < exp (gammaSpread t₂) :=
    exp_lt_exp.mpr (gamma_spread_strict ht₁ ht₂ hlt)
  have hw := sqrt_lt_sqrt (hpos t₁ ht₁).le
    (show (4/3)*exp (gammaSpread t₁)-1 < (4/3)*exp (gammaSpread t₂)-1 by linarith)
  exact sub_lt_sub_left (div_lt_div_of_pos_left hσ (sqrt_pos.mpr (hpos t₁ ht₁)) hw) μ

private noncomputable def countPenalty (A B w : ℝ) :=
  (A/w)^w * (B/(1-w))^(1-w)

private theorem countPenalty_tendsto_zero {A B : ℝ} (hA : 0 < A) (_hB : 0 < B) :
    Tendsto (countPenalty A B) (𝓝[>] 0) (𝓝 B) := by
  have hAlog : Tendsto (fun w : ℝ ↦ w*log A) (𝓝[>] 0) (𝓝 0) := by
    have h : Tendsto (fun w : ℝ ↦ w) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
    simpa only [zero_mul] using h.mul_const (log A)
  have hwlog : Tendsto (fun w : ℝ ↦ w*log w) (𝓝[>] 0) (𝓝 0) := by
    simpa only [rpow_one,mul_comm] using tendsto_log_mul_rpow_nhdsGT_zero zero_lt_one
  have hleft : Tendsto (fun w : ℝ ↦ (A/w)^w) (𝓝[>] 0) (𝓝 1) := by
    have h := hAlog.sub hwlog
    rw [sub_zero] at h
    have h' : Tendsto (fun w : ℝ ↦ exp (w*log A-w*log w)) (𝓝[>] 0) (𝓝 1) := by
      simpa only [exp_zero,Function.comp_def] using (continuous_exp.continuousAt.tendsto.comp h)
    apply h'.congr'
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with w hw
    rw [rpow_def_of_pos (div_pos hA hw),log_div hA.ne' (ne_of_gt hw)]
    congr 1
    ring
  have hpos : ContinuousAt (fun w : ℝ ↦ (B/(1-w))^(1-w)) 0 := by
    apply (continuousAt_rpow _ (Or.inr (by norm_num : (0:ℝ) < 1-0))).comp₂
    · fun_prop (disch := norm_num)
    · fun_prop
  have hright := hpos.tendsto.mono_left (nhdsWithin_le_nhds (s := Ioi (0 : ℝ)))
  rw [sub_zero,div_one,rpow_one] at hright
  unfold countPenalty
  simpa only [one_mul] using hleft.mul hright

/-- Optimizing the limiting contact expression over free skew gives
the smaller of the two positive extreme counts. -/
theorem optimized_uniform_count {A B : ℝ} (hA : 0 < A) (hB : 0 < B) :
    IsGLB ((fun w : ℝ ↦ (A/w)^w*(B/(1-w))^(1-w)) '' Ioo 0 1) (min A B) := by
  change IsGLB (countPenalty A B '' Ioo 0 1) (min A B)
  constructor
  · rintro _ ⟨w,hw,rfl⟩
    have hw' : 0 < 1-w := sub_pos.mpr hw.2
    have hm : 0 < min A B := lt_min hA hB
    have hAw : min A B ≤ A/w := (min_le_left _ _).trans
      ((le_div_iff₀ hw.1).mpr (by simpa only [mul_one] using mul_le_mul_of_nonneg_left hw.2.le hA.le))
    have hBw : min A B ≤ B/(1-w) := (min_le_right _ _).trans
      ((le_div_iff₀ hw').mpr (by simpa only [mul_one] using
        mul_le_mul_of_nonneg_left (show 1-w ≤ 1 by linarith [hw.1]) hB.le))
    calc
      _ = (min A B)^w * (min A B)^(1-w) := by
        rw [← rpow_add hm, show w+(1-w)=1 by ring, rpow_one]
      _ ≤ _ := mul_le_mul (rpow_le_rpow hm.le hAw hw.1.le)
        (rpow_le_rpow hm.le hBw hw'.le) (rpow_nonneg hm.le _)
        (rpow_nonneg (div_nonneg hA.le hw.1.le) _)
  · intro M hM
    apply le_min
    · apply ge_of_tendsto (countPenalty_tendsto_zero hB hA)
      filter_upwards [Ioo_mem_nhdsGT (show (0:ℝ) < 1 by norm_num)] with w hw
      have hm : 1-w ∈ Ioo (0:ℝ) 1 := ⟨by linarith [hw.2],by linarith [hw.1]⟩
      have h := hM (mem_image_of_mem (countPenalty A B) hm)
      simpa [countPenalty, show 1-(1-w)=w by ring, mul_comm] using h
    · apply ge_of_tendsto (countPenalty_tendsto_zero hA hB)
      filter_upwards [Ioo_mem_nhdsGT (show (0:ℝ) < 1 by norm_num)] with w hw
      exact hM (mem_image_of_mem (countPenalty A B) hw)

end UnivariateML.SG3Uniform

end
