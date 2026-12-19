module

public import Asymptotics.Families.GenBetaGammaDensity
public import Asymptotics.Families.GenBetaFixedRecover
import all Asymptotics.Families.GenBetaFixedSlope
import all Asymptotics.Families.GenBetaFixedRecover
import all Asymptotics.Families.GenBetaJointIdentify

set_option linter.style.header false

/-! # Global parameter recovery at the gamma face

Four consecutive slopes identify the vanishing power by their cross
ratio, whose gamma value is four. Two of the slopes then recover the
upper shape and the product of power and lower shape. The lower shape
itself diverges at the gamma face.

## Deviations

The upper shape at truth must differ from one. Trial triples are
arbitrary positive finite parameters and need not stay bounded.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaGamma
noncomputable section

open GenBetaPowerLocal (positiveDomain)
open GenBetaGammaScore (V)
open GenBetaMoving (logKernel kernel_deriv)
open GenBetaFixed (slopeValue)
open GenBetaJointIdentify (upper upper_eq)

variable {q r x : ℝ} {v : ℕ → V}

private def gammaSlope (q r x : ℝ) := -r + (q - 1) / x

private theorem gamma_slope_deriv (hq : 0 < q) (hr : 0 < r) (hx : 0 < x) :
    HasDerivAt (fun t ↦ log (gammaPDFReal q r t)) (gammaSlope q r x) x := by
  have h := (((hasDerivAt_log hx.ne').const_mul (q - 1)).const_add
    (log (r ^ q / Real.Gamma q))).sub ((hasDerivAt_id' x).const_mul r)
  have hd : HasDerivAt (fun t ↦ log (r ^ q / Real.Gamma q) + (q - 1) * log t - r * t)
      (gammaSlope q r x) x := by
    convert h using 1
    unfold gammaSlope
    ring
  apply hd.congr_of_eventuallyEq
  filter_upwards [lt_mem_nhds hx] with t ht
  exact gamma_log hq hr ht

private theorem gamma_slope_cross (q r : ℝ) (hx : 0 < x) :
    (gammaSlope q r x - gammaSlope q r (x + 1 + 1)) *
      (gammaSlope q r (x + 1) - gammaSlope q r (x + 1 + 1 + 1)) =
    4 * ((gammaSlope q r x - gammaSlope q r (x + 1)) *
      (gammaSlope q r (x + 1 + 1) - gammaSlope q r (x + 1 + 1 + 1))) := by
  unfold gammaSlope
  field_simp
  ring

private theorem gamma_slope_ne (r : ℝ) (h1 : q ≠ 1) (hx : 0 < x) :
    gammaSlope q r x - gammaSlope q r (x + 1) ≠ 0 := by
  unfold gammaSlope
  rw [add_sub_add_left_eq_sub, div_eq_mul_inv, div_eq_mul_inv, ← mul_sub]
  exact mul_ne_zero (sub_ne_zero.mpr h1)
    (sub_pos.mpr (inv_strictAnti₀ hx (lt_add_one x))).ne'

private theorem adjusted_basis (hx : 0 < x) (hv : ∀ n, v n ∈ positiveDomain)
    (ha : Tendsto (fun n ↦ v n 0) atTop (𝓝 0)) :
    Tendsto (fun n ↦ v n 0 / (exp (v n 0 * x) - 1)) atTop (𝓝 x⁻¹) := by
  have hd : HasDerivAt (fun t : ℝ ↦ exp (t * x)) x 0 := by
    simpa using ((hasDerivAt_id' (0 : ℝ)).mul_const x).exp
  have ht : Tendsto (fun n ↦ v n 0) atTop (𝓝[>] 0) :=
    tendsto_nhdsWithin_iff.mpr ⟨ha, Eventually.of_forall fun n ↦ (hv n).1⟩
  have he := (hd.tendsto_slope_zero_right.comp ht).inv₀ hx.ne'
  simpa [Function.comp_def, smul_eq_mul, div_eq_mul_inv, mul_comm] using he

private theorem recover_power (hx : 0 < x) (h1 : q ≠ 1) (hv : ∀ n, v n ∈ positiveDomain)
    (h : ∀ i : ℕ, Tendsto (fun n ↦ slopeValue (v n) (x + i)) atTop
      (𝓝 (gammaSlope q r (x + i)))) :
    Tendsto (fun n ↦ v n 0) atTop (𝓝 0) := by
  have h0 := h 0
  have hL := h (0 : ℕ).succ
  have h2 := h (0 : ℕ).succ.succ
  have h3 := h (0 : ℕ).succ.succ.succ
  simp only [Nat.cast_succ, Nat.cast_zero, ← add_assoc, add_zero] at h0 hL h2 h3
  have hn := (h0.sub h2).mul (hL.sub h3)
  have hd := (h0.sub hL).mul (h2.sub h3)
  have hne := mul_ne_zero (gamma_slope_ne r h1 hx)
    (gamma_slope_ne r h1 (show 0 < x + 1 + 1 by positivity))
  have ht := (hn.div hd hne).sub_const 2
  rw [gamma_slope_cross q r hx, mul_div_cancel_right₀ _ hne, show (4 : ℝ) - 2 = 2 by norm_num] at ht
  have he : Tendsto (fun n ↦ exp (v n 0) + (exp (v n 0))⁻¹) atTop (𝓝 2) := by
    apply ht.congr'
    filter_upwards [hd.eventually_ne hne] with n hn'
    simp only [Pi.div_apply] at hn' ⊢
    rw [GenBetaFixed.slope_cross (hv n) hx, mul_div_cancel_right₀ _ hn', add_sub_cancel_right]
  have hu : Continuous upper := by unfold upper; fun_prop
  have hs : Tendsto (fun n ↦ exp (v n 0)) atTop (𝓝 1) := by
    have hl := (hu.tendsto _).comp he
    rw [show upper 2 = 1 by norm_num [upper]] at hl
    exact hl.congr' (Eventually.of_forall fun n ↦ upper_eq (one_lt_exp_iff.mpr (hv n).1))
  simpa only [log_exp, log_one] using hs.log one_ne_zero

private theorem recover_shape (hx : 0 < x) (hv : ∀ n, v n ∈ positiveDomain)
    (ha : Tendsto (fun n ↦ v n 0) atTop (𝓝 0))
    (h0 : Tendsto (fun n ↦ slopeValue (v n) x) atTop (𝓝 (gammaSlope q r x)))
    (hL : Tendsto (fun n ↦ slopeValue (v n) (x + 1)) atTop (𝓝 (gammaSlope q r (x + 1)))) :
    Tendsto (fun n ↦ v n 2) atTop (𝓝 q) := by
  have hB := (adjusted_basis hx hv ha).sub (adjusted_basis (show 0 < x + 1 by positivity) hv ha)
  have hne := (sub_pos.mpr (inv_strictAnti₀ hx (lt_add_one x))).ne'
  have ht := ((h0.sub hL).div hB hne).add_const 1
  rw [gammaSlope, gammaSlope, add_sub_add_left_eq_sub, div_eq_mul_inv (q - 1),
    div_eq_mul_inv (q - 1), ← mul_sub, mul_div_cancel_right₀ _ hne, sub_add_cancel] at ht
  apply ht.congr'
  filter_upwards [hB.eventually_ne hne] with n hn
  change (slopeValue (v n) x - slopeValue (v n) (x+1)) /
    (v n 0 / (exp (v n 0 * x) - 1) - v n 0 / (exp (v n 0 * (x+1)) - 1)) + 1 = v n 2
  rw [slopeValue, slopeValue, add_sub_add_left_eq_sub, mul_div_assoc, mul_div_assoc, ← mul_sub,
    mul_div_cancel_right₀ _ hn, sub_add_cancel]

/-- Convergence on almost all positive log distances recovers the
adjusted rate, upper shape and squared power at gamma truth. -/
theorem recover_ae (hq : 0 < q) (hr : 0 < r) (h1 : q ≠ 1)
    {v : ℕ → V} (hv : ∀ n, v n ∈ positiveDomain)
    (h : ∀ᵐ x : ℝ ∂volume, 0 < x → Tendsto (fun n ↦ logKernel (v n) x) atTop
      (𝓝 (log (gammaPDFReal q r x)))) :
    Tendsto (fun n ↦ fromFinite q r (v n)) atTop (𝓝 0) := by
  have hd := GenBetaFixed.monotone_derivative_ae (d := fun n ↦ slopeValue (v n))
    (fun n _ hx ↦ kernel_deriv (hv n) hx) (fun _ hx ↦ gamma_slope_deriv hq hr hx)
    (fun n ↦ GenBetaFixed.monotone_slope (hv n)) h
  have ht : ∀ᵐ x : ℝ ∂volume, ∀ i : ℕ, 0 < x + i →
      Tendsto (fun n ↦ slopeValue (v n) (x + i)) atTop (𝓝 (gammaSlope q r (x + i))) :=
    ae_all_iff.mpr fun i ↦
      (measurePreserving_add_right volume (i : ℝ)).quasiMeasurePreserving.ae hd
  obtain ⟨x, hx, hi⟩ := Measure.exists_mem_of_measure_ne_zero_of_ae
    (show volume (Ioo (0 : ℝ) 1) ≠ 0 by simp) (ae_restrict_of_ae ht)
  have hs (i : ℕ) := hi i (add_pos_of_pos_of_nonneg hx.1 (Nat.cast_nonneg _))
  have ha := recover_power hx.1 h1 hv hs
  have h0 := hs 0
  have hL := hs 1
  simp only [Nat.cast_zero, add_zero, Nat.cast_one] at h0 hL
  have hq' := recover_shape hx.1 hv ha h0 hL
  have hr' : Tendsto (fun n ↦ v n 0 * v n 1) atTop (𝓝 r) := by
    have hp := ((hq'.sub_const 1).mul (adjusted_basis hx.1 hv ha)).sub h0
    rw [show (q - 1) * x⁻¹ - gammaSlope q r x = r by
      unfold gammaSlope; rw [div_eq_mul_inv]; ring] at hp
    apply hp.congr'
    filter_upwards with n
    change (v n 2 - 1) * (v n 0 / (exp (v n 0 * x) - 1)) -
      slopeValue (v n) x = v n 0 * v n 1
    rw [slopeValue, mul_div_assoc]
    ring
  have hπ : Tendsto (fun n ↦ (fromFinite q r (v n)).ofLp) atTop (𝓝 (0 : V).ofLp) := by
    apply tendsto_pi_nhds.mpr
    intro i
    fin_cases i
    · simpa [fromFinite] using (hr'.add (((hq'.sub_const 1).mul ha).div_const 2)).sub_const r
    · simpa [fromFinite] using hq'.sub_const q
    · simpa [fromFinite] using ha.pow 2
  exact ((PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).tendsto _).comp hπ

end
end Asymptotics.GenBetaGamma
end
