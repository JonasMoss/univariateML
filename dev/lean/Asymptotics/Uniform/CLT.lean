module

public import Mathlib.Probability.CentralLimitTheorem
public import Mathlib.Probability.Distributions.Gaussian.Multivariate
import Mathlib.MeasureTheory.Measure.LevyConvergence
import Mathlib.Probability.Independence.CharacteristicFunction

set_option linter.style.header false

/-! # A row-i.i.d. Lindeberg central limit theorem -/

public section

open MeasureTheory ProbabilityTheory Filter Topology Set RealInnerProductSpace
open scoped Real Matrix

namespace Asymptotics.Uniform

variable {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
variable (P : ∀ n, Measure (Ω n)) [∀ n, IsProbabilityMeasure (P n)]

/-- Lindeberg's condition expressed in the units of a single observation in each row. -/
@[expose] def Lindeberg (Y : ∀ n, Ω n → ℝ) : Prop :=
  ∀ δ > 0, Tendsto (fun n ↦ ∫ x in {x | δ * √(n : ℝ) < |Y n x|},
    (Y n x)^2 ∂P n) atTop (𝓝 0)

private noncomputable def remainder (u : ℝ) : ℂ :=
  Complex.exp ((u : ℂ) * Complex.I) - 1 - (u : ℂ) * Complex.I + (u : ℂ)^2 / 2

private theorem remainder_small (u : ℝ) :
    ‖remainder u‖ ≤ |u|^3 * Real.exp |u| := by
  have h := Complex.norm_exp_sub_sum_le_norm_mul_exp ((u : ℂ) * Complex.I) 3
  norm_num [Finset.sum_range_succ, Complex.norm_mul] at h
  convert h using 1
  congr 1
  unfold remainder
  rw [mul_pow, Complex.I_sq]
  ring

private theorem remainder_large (u : ℝ) (hu : 1 ≤ |u|) :
    ‖remainder u‖ ≤ 4 * u^2 := by
  have he : ‖Complex.exp ((u : ℂ) * Complex.I)‖ = 1 := by
    rw [Complex.norm_exp]
    simp [Complex.mul_re]
  calc
    _ ≤ ‖Complex.exp ((u : ℂ) * Complex.I) - 1 - (u : ℂ) * Complex.I‖ +
        ‖(u : ℂ)^2 / 2‖ := norm_add_le _ _
    _ ≤ (‖Complex.exp ((u : ℂ) * Complex.I)‖ + ‖(1 : ℂ)‖ +
        ‖(u : ℂ) * Complex.I‖) + ‖(u : ℂ)^2 / 2‖ := by
      gcongr
      exact (norm_sub_le _ _).trans (add_le_add_left (norm_sub_le _ _) _)
    _ ≤ _ := by
      simp [he, norm_pow]
      nlinarith [sq_abs u, mul_nonneg (sub_nonneg.mpr hu) (abs_nonneg u)]

private theorem remainder_bound (u a : ℝ) (ha : 0 < a) (ha1 : a ≤ 1) :
    ‖remainder u‖ ≤ (a * Real.exp 1) * u^2 +
        (if a < |u| then (4 + Real.exp 1) * u^2 else 0) := by
  split_ifs with h
  · have hb : ‖remainder u‖ ≤ (4 + Real.exp 1) * u^2 := by
      by_cases hu : 1 ≤ |u|
      · exact (remainder_large u hu).trans (mul_le_mul_of_nonneg_right
          (le_add_of_nonneg_right (Real.exp_pos _).le) (sq_nonneg u))
      · exact (remainder_small u).trans (by
          rw [pow_succ, sq_abs]
          calc
            u^2 * |u| * Real.exp |u| ≤ u^2 * 1 * Real.exp 1 := by
              have : |u| ≤ 1 := le_of_not_ge hu
              gcongr
            _ ≤ _ := by nlinarith [sq_nonneg u])
    exact hb.trans (le_add_of_nonneg_left (by positivity))
  · have hu := le_of_not_gt h
    rw [add_zero]
    exact (remainder_small u).trans (by
      rw [pow_succ, sq_abs, mul_comm _ (u^2), mul_assoc]
      gcongr
      exact hu.trans ha1)

@[expose] noncomputable def scale (n : ℕ) : ℝ := (√(n : ℝ))⁻¹

private theorem scale_sq {n : ℕ} (hn : n ≠ 0) :
    (n : ℝ) * scale n ^ 2 = 1 := by
  rw [scale, inv_pow, Real.sq_sqrt (Nat.cast_nonneg _), mul_inv_cancel₀]
  exact_mod_cast hn

omit [∀ n, IsProbabilityMeasure (P n)] in
private theorem scaled_remainder {Y : ∀ n, Ω n → ℝ}
    (hY : ∀ n, AEMeasurable (Y n) (P n))
    (h2 : ∀ n, Integrable (fun x ↦ Y n x ^ 2) (P n))
    {v : ℝ} (hv : Tendsto (fun n ↦ ∫ x, Y n x ^ 2 ∂P n) atTop (𝓝 v))
    (hL : Lindeberg P Y) :
    Tendsto (fun (n : ℕ) ↦ (n : ℂ) * ∫ x, remainder (scale n * Y n x) ∂P n) atTop (𝓝 0) := by
  rw [tendsto_zero_iff_norm_tendsto_zero, tendsto_order]
  refine ⟨fun b hb ↦ Eventually.of_forall fun _ ↦ hb.trans_le (norm_nonneg _), ?_⟩
  intro b hb
  let a := min 1 (b / (2 * Real.exp 1 * (|v| + 1)))
  have ha : 0 < a := lt_min zero_lt_one (by positivity)
  have ha1 : a ≤ 1 := min_le_left _ _
  have hav : a * Real.exp 1 * v ≤ b / 2 := by
    have H : a * (2 * Real.exp 1 * (|v| + 1)) ≤ b :=
      (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
    have hV : a * Real.exp 1 * v ≤ a * Real.exp 1 * (|v| + 1) :=
      mul_le_mul_of_nonneg_left (by linarith [le_abs_self v]) (by positivity)
    linarith only [hV, H]
  let tail (n : ℕ) : Set (Ω n) := {x | a * √(n : ℝ) < |Y n x|}
  have ht (n : ℕ) : NullMeasurableSet (tail n) (P n) :=
    nullMeasurableSet_lt aemeasurable_const (continuous_abs.measurable.comp_aemeasurable (hY n))
  have hlim := (hv.const_mul (a * Real.exp 1)).add ((hL a ha).const_mul (4 + Real.exp 1))
  simp only [mul_zero, add_zero] at hlim
  filter_upwards [(tendsto_order.mp hlim).2 b (hav.trans_lt (by linarith)),
    eventually_ne_atTop (0 : ℕ)] with n hbound hn
  have hn0 : (0 : ℝ) < n := by exact_mod_cast Nat.pos_of_ne_zero hn
  have hs : 0 < √(n : ℝ) := Real.sqrt_pos.2 hn0
  let g := fun x : Ω n ↦ (a * Real.exp 1) * Y n x ^ 2 +
    (tail n).indicator (fun x ↦ (4 + Real.exp 1) * Y n x ^ 2) x
  have hi := ((h2 n).const_mul (4 + Real.exp 1)).indicator₀ (ht n)
  have hg : Integrable g (P n) := ((h2 n).const_mul _).add hi
  have hpt (x : Ω n) : (n : ℝ) * ‖remainder (scale n * Y n x)‖ ≤ g x := by
    have h := mul_le_mul_of_nonneg_left (remainder_bound (scale n * Y n x) a ha ha1) hn0.le
    have hsq : (n : ℝ) * (scale n * Y n x)^2 = Y n x ^ 2 := by
      rw [mul_pow, ← mul_assoc, scale_sq hn, one_mul]
    have hiff : a < |scale n * Y n x| ↔ x ∈ tail n := by
      rw [scale, abs_mul, abs_of_pos (inv_pos.mpr hs)]
      change a < (√(n : ℝ))⁻¹ * |Y n x| ↔ _
      rw [inv_mul_eq_div, lt_div_iff₀ hs]
      rfl
    by_cases hx : x ∈ tail n
    · simp only [hiff.mpr hx, ite_true, mul_add, mul_left_comm (n : ℝ), hsq] at h
      simpa [g, hx] using h
    · simp only [mt hiff.mp hx, ite_false, add_zero, mul_left_comm (n : ℝ), hsq] at h
      simpa [g, hx] using h
  rw [norm_mul, Complex.norm_natCast, ← show ‖(n : ℝ)‖ = (n : ℝ) from Real.norm_natCast n,
    ← norm_smul, ← integral_smul]
  refine (norm_integral_le_of_norm_le hg (ae_of_all _ fun x ↦ ?_)).trans_lt ?_
  · simpa only [norm_smul, Real.norm_natCast] using hpt x
  · rw [show g = (fun x ↦ _) + (tail n).indicator (fun x ↦ _) from rfl,
      integral_add' ((h2 n).const_mul _) hi, integral_indicator₀ (ht n),
      integral_const_mul, integral_const_mul]
    exact hbound

/-- The characteristic function of an i.i.d. row, raised to the row length. -/
theorem tendsto_charFun_row_pow {Y : ∀ n, Ω n → ℝ}
    (h2 : ∀ n, MemLp (Y n) 2 (P n))
    (h0 : ∀ n, (∫ x, Y n x ∂P n) = 0)
    {v : ℝ} (hv : Tendsto (fun n ↦ ∫ x, Y n x ^ 2 ∂P n) atTop (𝓝 v))
    (hL : Lindeberg P Y) :
    Tendsto (fun n ↦ charFun ((P n).map (Y n)) (scale n) ^ n)
      atTop (𝓝 (Complex.exp (-(v : ℂ) / 2))) := by
  have hY n := (h2 n).aestronglyMeasurable.aemeasurable
  have hsq n := (memLp_two_iff_integrable_sq (h2 n).aestronglyMeasurable).mp (h2 n)
  have h1 n := (h2 n).integrable (by norm_num)
  have he (n : ℕ) (hn : n ≠ 0) :
      (n : ℂ) * (charFun ((P n).map (Y n)) (scale n) - 1) =
        (n : ℂ) * (∫ x, remainder (scale n * Y n x) ∂P n) -
          ((∫ x, Y n x ^ 2 ∂P n : ℝ) : ℂ) / 2 := by
    have hExp : Integrable (fun x ↦ Complex.exp ((scale n * Y n x : ℝ) * Complex.I)) (P n) := by
      apply (integrable_const (1 : ℝ)).mono' (by fun_prop)
      exact ae_of_all _ fun x ↦ by simp [Complex.norm_exp, Complex.mul_re]
    have hlin : Integrable (fun x ↦ ((scale n * Y n x : ℝ) : ℂ) * Complex.I) (P n) := by
      push_cast
      exact ((h1 n).ofReal.const_mul _).mul_const _
    have hquad : Integrable (fun x ↦ ((scale n * Y n x : ℝ) : ℂ)^2 / 2) (P n) := by
      push_cast
      simp only [mul_pow]
      convert ((hsq n).ofReal.const_mul (((scale n ^ 2 : ℝ) : ℂ))).div_const (2 : ℂ) using 1
      funext x
      push_cast
      rfl
    have hRem :
        (∫ x, remainder (scale n * Y n x) ∂P n) =
          charFun ((P n).map (Y n)) (scale n) - 1 +
            ((scale n : ℂ)^2 * ((∫ x, Y n x ^ 2 ∂P n : ℝ) : ℂ)) / 2 := by
      rw [charFun_apply_real, integral_map (hY n) (by fun_prop)]
      simp only [remainder]
      rw [integral_add (f := fun x ↦ _ - _) ((hExp.sub (integrable_const (1 : ℂ))).sub hlin) hquad,
        integral_sub (f := fun x ↦ _ - _) (hExp.sub (integrable_const (1 : ℂ))) hlin,
        integral_sub hExp (integrable_const (1 : ℂ))]
      push_cast
      simp only [mul_pow, integral_div, integral_const_mul, integral_mul_const,
        integral_complex_ofReal, h0, Complex.ofReal_zero, mul_zero, zero_mul, sub_zero,
        integral_const, probReal_univ, one_smul]
      rw [← integral_complex_ofReal]
      push_cast
      rfl
    rw [hRem]
    have hs : (n : ℂ) * (scale n : ℂ)^2 = 1 := by exact_mod_cast scale_sq hn
    linear_combination -((∫ x, Y n x ^ 2 ∂P n : ℝ) : ℂ) / 2 * hs
  have hlim := (scaled_remainder P hY hsq hv hL).sub
    ((Complex.continuous_ofReal.tendsto v).comp hv |>.div_const (2 : ℂ))
  simp only [zero_sub] at hlim
  have hpow := Complex.tendsto_one_add_pow_exp_of_tendsto
    (hlim.congr' ((eventually_ne_atTop 0).mono fun n hn ↦ (he n hn).symm))
  simpa only [add_sub_cancel, neg_div] using hpow

/-- A row-i.i.d. CLT for finite rows on changing sample spaces. The reference
observation Z has the row law and can be the first observation in each nonempty row.
Covariance convergence and Lindeberg are expressed along Euclidean projections. -/
theorem row_iid_fin_clt {d : ℕ}
    {Y : ∀ n, Fin n → Ω n → EuclideanSpace ℝ (Fin d)}
    {Z : ∀ n, Ω n → EuclideanSpace ℝ (Fin d)}
    {cov : Matrix (Fin d) (Fin d) ℝ} (hcov : cov.PosSemidef)
    (hind : ∀ n, iIndepFun (Y n) (P n))
    (hid : ∀ n i, IdentDistrib (Y n i) (Z n) (P n) (P n))
    (h2 : ∀ t n, MemLp (fun x ↦ ⟪Z n x, t⟫) 2 (P n))
    (h0 : ∀ t n, (∫ x, ⟪Z n x, t⟫ ∂P n) = 0)
    (hv : ∀ t, Tendsto (fun n ↦ ∫ x, ⟪Z n x, t⟫ ^ 2 ∂P n) atTop
      (𝓝 (WithLp.ofLp t ⬝ᵥ cov *ᵥ WithLp.ofLp t)))
    (hL : ∀ t, Lindeberg P (fun n x ↦ ⟪Z n x, t⟫)) :
    TendstoInDistribution
      (fun n x ↦ scale n • ∑ i, Y n i x) atTop id P
      (multivariateGaussian 0 cov) := by
  have hm (n : ℕ) : AEMeasurable
      (fun x ↦ scale n • ∑ i, Y n i x) (P n) := by
    change AEMeasurable (scale n • (fun x ↦ ∑ i, Y n i x)) (P n)
    have hsum : AEMeasurable (fun x ↦ ∑ i, Y n i x) (P n) :=
      Finset.aemeasurable_fun_sum _ fun i _ ↦ (hid n i).aemeasurable_fst
    exact hsum.const_smul (scale n)
  apply TendstoInDistribution.of_tendsto_charFun hm aemeasurable_id
  intro t
  rw [Measure.map_id, charFun_multivariateGaussian hcov]
  simp only [inner_zero_right, Complex.ofReal_zero, zero_mul, zero_sub, ← neg_div]
  have h := tendsto_charFun_row_pow P (h2 t) (h0 t) (hv t) (hL t)
  refine h.congr fun n ↦ ?_
  rw [charFun_map_eq_charFun_map_inner_one (hm n)]
  simp only [real_inner_smul_left, sum_inner]
  let proj := fun y : EuclideanSpace ℝ (Fin d) ↦ ⟪y, t⟫
  have hp : Measurable proj := by dsimp [proj]; fun_prop
  have hproj (i : Fin n) := (hid n i).comp hp
  have hsum : AEMeasurable (fun x ↦ ∑ i, proj (Y n i x)) (P n) :=
    Finset.aemeasurable_fun_sum _ fun i _ ↦ (hproj i).aemeasurable_fst
  have hInd := (hind n).comp (fun _ ↦ proj) (fun _ ↦ hp)
  change _ = charFun ((P n).map (fun x ↦ scale n * ∑ i, proj (Y n i x))) 1
  rw [charFun_map_mul_comp hsum]
  change _ = charFun ((P n).map (fun x ↦ ∑ i, (proj ∘ Y n i) x)) (scale n * 1)
  rw [hInd.charFun_map_fun_sum_eq_prod (fun i ↦ (hproj i).aemeasurable_fst)]
  change charFun ((P n).map (proj ∘ Z n)) (scale n) ^ n = _
  simp [fun i ↦ (hproj i).map_eq]

/-- A row-i.i.d. CLT with changing sample spaces and laws. The covariance convergence
and Lindeberg conditions are expressed along each Euclidean projection. -/
theorem row_iid_clt {d : ℕ}
    {Y : ∀ n, ℕ → Ω n → EuclideanSpace ℝ (Fin d)}
    {cov : Matrix (Fin d) (Fin d) ℝ} (hcov : cov.PosSemidef)
    (hind : ∀ n, iIndepFun (Y n) (P n))
    (hid : ∀ n i, IdentDistrib (Y n i) (Y n 0) (P n) (P n))
    (h2 : ∀ t n, MemLp (fun x ↦ ⟪Y n 0 x, t⟫) 2 (P n))
    (h0 : ∀ t n, (∫ x, ⟪Y n 0 x, t⟫ ∂P n) = 0)
    (hv : ∀ t, Tendsto (fun n ↦ ∫ x, ⟪Y n 0 x, t⟫ ^ 2 ∂P n) atTop
      (𝓝 (WithLp.ofLp t ⬝ᵥ cov *ᵥ WithLp.ofLp t)))
    (hL : ∀ t, Lindeberg P (fun n x ↦ ⟪Y n 0 x, t⟫)) :
    TendstoInDistribution
      (fun n x ↦ scale n • ∑ i ∈ Finset.range n, Y n i x) atTop id P
      (multivariateGaussian 0 cov) := by
  have h := row_iid_fin_clt P (Y := fun n i ↦ Y n (i : ℕ)) (Z := fun n ↦ Y n 0) hcov
    (fun n ↦ iIndepFun.precomp Fin.val_injective (hind n))
    (fun n i ↦ hid n i) h2 h0 hv hL
  refine h.congr (fun n ↦ ae_of_all _ fun x ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  rw [Fin.sum_univ_eq_sum_range (fun i ↦ Y n i x)]

end Asymptotics.Uniform

end
