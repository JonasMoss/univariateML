module

public import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
import Mathlib.Analysis.Calculus.FDeriv.Basic
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Analysis.Asymptotics.Defs

set_option linter.style.header false

@[expose] public section

open Real Set Filter Topology Asymptotics
open scoped Topology

namespace Asymptotics.GedKernel

noncomputable def sign (z : ℝ) : ℝ := if z < 0 then -1 else 1

noncomputable def term (odd : Bool) (k : ℕ) (p : ℝ × ℝ) : ℝ :=
  (if odd then sign p.1 else 1) * |p.1|^p.2 * (log |p.1|)^k

theorem abs_sign (z : ℝ) : |sign z| = 1 := by
  unfold sign
  split <;> norm_num

theorem abs_term (odd : Bool) (k : ℕ) (p : ℝ × ℝ) :
    |term odd k p| = |p.1|^p.2 * |log (|p.1|)|^k := by
  rw [term,abs_mul,abs_mul,abs_pow,abs_of_nonneg (rpow_nonneg (abs_nonneg _) _)]
  cases odd <;> simp [abs_sign]

theorem term_zero (odd : Bool) (k : ℕ) {v : ℝ} (hv : 0 < v) :
    term odd k (0,v) = 0 := by simp [term,zero_rpow hv.ne']

/-- A small-residual power bound that absorbs any fixed number of logarithms. -/
theorem small_bound (odd : Bool) (k : ℕ) {p : ℝ × ℝ} {a δ : ℝ}
    (ha : 0 < a) (hδ : 0 < δ) (hv : a + (k:ℝ)*δ ≤ p.2) (hz : |p.1| ≤ 1) :
    |term odd k p| ≤ δ⁻¹^k * |p.1|^a := by
  have hvp : 0 < p.2 := lt_of_lt_of_le (by positivity) hv
  by_cases h0 : p.1 = 0
  · have he : p = (0,p.2) := Prod.ext h0 rfl
    rw [he,term_zero odd k hvp,abs_zero]
    positivity
  have hpos : 0 < |p.1| := abs_pos.mpr h0
  have hl : |log (|p.1|)| ≤ |p.1|^(-δ)*δ⁻¹ := by
    rw [abs_of_nonpos (log_nonpos hpos.le hz)]
    have h := neg_rpow_div_le_log hpos.le hδ
    rw [div_eq_mul_inv] at h
    linarith
  rw [abs_term]
  calc
    _ ≤ |p.1|^p.2 * (|p.1|^(-δ)*δ⁻¹)^k :=
      mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (abs_nonneg _) hl _) (rpow_nonneg hpos.le _)
    _ = δ⁻¹^k * |p.1|^(p.2-(k:ℝ)*δ) := by
      rw [mul_pow, ← rpow_natCast (|p.1|^(-δ)) k, ← rpow_mul hpos.le]
      rw [← mul_assoc, ← rpow_add hpos]
      rw [show p.2 + -δ * (k:ℝ) = p.2 - (k:ℝ)*δ by ring, mul_comm]
    _ ≤ _ := by
      exact mul_le_mul_of_nonneg_left
        (rpow_le_rpow_of_exponent_ge hpos hz (by linarith)) (by positivity)

theorem continuousAt_term (odd : Bool) (k : ℕ) (p : ℝ × ℝ) (hv : 0 < p.2) :
    ContinuousAt (term odd k) p := by
  by_cases hz : p.1 = 0
  · let a := p.2/2
    let δ := p.2/(4*((k:ℝ)+1))
    have ha : 0 < a := by dsimp [a]; positivity
    have hδ : 0 < δ := by dsimp [δ]; positivity
    have hlt : a+(k:ℝ)*δ < p.2 := by
      dsimp [a,δ]
      have h : (0:ℝ) < 4*((k:ℝ)+1) := by positivity
      apply (lt_of_sub_pos ?_)
      rw [show p.2 - (p.2 / 2 + (k:ℝ) * (p.2 / (4 * ((k:ℝ)+1)))) =
        (p.2*((k:ℝ)+2))/(4*((k:ℝ)+1)) by field_simp; ring]
      positivity
    have hbound : ∀ᶠ q : ℝ × ℝ in 𝓝 p, |term odd k q| ≤ δ⁻¹^k * |q.1|^a := by
      filter_upwards [continuous_snd.continuousAt.eventually (lt_mem_nhds hlt),
        (continuous_abs.comp continuous_fst).continuousAt.eventually
          (Iio_mem_nhds (show |p.1| < 1 by simp [hz]))] with q hq hq'
      exact small_bound odd k ha hδ hq.le hq'.le
    have ht : Tendsto (fun q : ℝ × ℝ ↦ δ⁻¹^k*|q.1|^a) (𝓝 p) (𝓝 0) := by
      have h := (continuous_const.mul
        ((continuous_abs.comp continuous_fst).rpow_const (fun _ ↦ Or.inr ha.le)) :
        Continuous (fun q : ℝ × ℝ ↦ δ⁻¹^k*|q.1|^a)).continuousAt (x := p)
      change Tendsto (fun q : ℝ × ℝ ↦ δ⁻¹^k*|q.1|^a) (𝓝 p) (𝓝 (δ⁻¹^k*|p.1|^a)) at h
      simpa [hz,zero_rpow ha.ne'] using h
    have hp : term odd k p = 0 := by
      rw [show p = (0,p.2) from Prod.ext hz rfl,term_zero odd k hv]
    rw [ContinuousAt,hp]
    exact tendsto_zero_iff_norm_tendsto_zero.mpr
      (tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
        (Eventually.of_forall fun _ ↦ norm_nonneg _) (by simpa [Real.norm_eq_abs] using hbound))
  · rcases lt_or_gt_of_ne hz with hn | hp
    · have he : term odd k =ᶠ[𝓝 p] fun q ↦ (if odd then (-1:ℝ) else 1) *
          (-q.1)^q.2 * (log (-q.1))^k := by
        filter_upwards [continuous_fst.continuousAt.eventually (Iio_mem_nhds hn)] with q hq
        simp [term,sign,hq,abs_of_neg hq]
      apply ContinuousAt.congr ?_ he.symm
      exact (continuousAt_const.mul
        (continuous_fst.continuousAt.neg.rpow continuous_snd.continuousAt
          (Or.inl (neg_ne_zero.mpr hn.ne)))).mul
        ((continuous_fst.continuousAt.neg.log (neg_ne_zero.mpr hn.ne)).pow k)
    · have he : term odd k =ᶠ[𝓝 p] fun q ↦ (1:ℝ) * q.1^q.2 * (log q.1)^k := by
        filter_upwards [continuous_fst.continuousAt.eventually (Ioi_mem_nhds hp)] with q hq
        cases odd <;> simp [term,sign,not_lt.mpr hq.le,abs_of_pos hq]
      apply ContinuousAt.congr ?_ he.symm
      exact (continuousAt_const.mul
        (continuous_fst.continuousAt.rpow continuous_snd.continuousAt
          (Or.inl hp.ne'))).mul ((continuous_fst.continuousAt.log hp.ne').pow k)

local notation "F" => ContinuousLinearMap.fst ℝ ℝ ℝ
local notation "S" => ContinuousLinearMap.snd ℝ ℝ ℝ

/-- All positive-power terms are differentiable with zero derivative at
the join when the residual exponent exceeds one. -/
theorem term_deriv_zero (odd : Bool) (k : ℕ) (p : ℝ × ℝ)
    (hz : p.1 = 0) (hv : 1 < p.2) :
    HasFDerivAt (term odd k) (0 : ℝ × ℝ →L[ℝ] ℝ) p := by
  let a := (1+p.2)/2
  let δ := (p.2-1)/(4*((k:ℝ)+1))
  have ha : 1 < a := by dsimp [a]; linarith
  have hδ : 0 < δ := by dsimp [δ]; positivity
  have hlt : a+(k:ℝ)*δ < p.2 := by
    dsimp [a,δ]
    have h : (0:ℝ) < 4*((k:ℝ)+1) := by positivity
    apply (lt_of_sub_pos ?_)
    rw [show p.2 - ((1+p.2)/2 + (k:ℝ)*((p.2-1)/(4*((k:ℝ)+1)))) =
      ((p.2-1)*((k:ℝ)+2))/(4*((k:ℝ)+1)) by field_simp; ring]
    positivity
  have hp : term odd k p = 0 := by
    rw [show p = (0,p.2) from Prod.ext hz rfl,term_zero odd k (by linarith : 0 < p.2)]
  rw [hasFDerivAt_iff_isLittleO, Asymptotics.isLittleO_iff]
  intro ε hε
  have ht : Tendsto (fun q : ℝ × ℝ ↦ δ⁻¹^k*|q.1|^(a-1)) (𝓝 p) (𝓝 0) := by
    have h := (continuous_const.mul
      ((continuous_abs.comp continuous_fst).rpow_const (fun _ ↦ Or.inr (by linarith : 0 ≤ a-1))) :
      Continuous (fun q : ℝ × ℝ ↦ δ⁻¹^k*|q.1|^(a-1))).continuousAt (x := p)
    change Tendsto (fun q : ℝ × ℝ ↦ δ⁻¹^k*|q.1|^(a-1)) (𝓝 p) (𝓝 (δ⁻¹^k*|p.1|^(a-1))) at h
    simpa [hz,zero_rpow (show a-1 ≠ 0 by linarith)] using h
  filter_upwards [continuous_snd.continuousAt.eventually (lt_mem_nhds hlt),
    (continuous_abs.comp continuous_fst).continuousAt.eventually
      (Iio_mem_nhds (show |p.1| < 1 by simp [hz])),
    ht.eventually (Iio_mem_nhds hε)] with q hq hq' hε'
  simp only [hp,sub_zero,ContinuousLinearMap.zero_apply,Real.norm_eq_abs]
  have h := small_bound odd k (show 0 < a by linarith) hδ hq.le hq'.le
  by_cases hq0 : q.1 = 0
  · rw [show q = (0,q.2) from Prod.ext hq0 rfl,term_zero odd k (by linarith [show 0 ≤ (k:ℝ)*δ by positivity])]
    simp only [abs_zero]
    exact mul_nonneg hε.le (norm_nonneg ((0,q.2)-p))
  calc
    _ ≤ δ⁻¹^k*|q.1|^a := h
    _ = (δ⁻¹^k*|q.1|^(a-1))*|q.1| := by
      rw [mul_assoc]
      congr 1
      calc
        _ = |q.1|^(a-1+1) := by ring_nf
        _ = _ := by rw [rpow_add (abs_pos.mpr hq0), rpow_one]
    _ ≤ ε*|q.1| := mul_le_mul_of_nonneg_right hε'.le (abs_nonneg _)
    _ ≤ ε*‖q-p‖ := by
      apply mul_le_mul_of_nonneg_left _ hε.le
      have hf := norm_fst_le (q-p)
      simpa [hz,Real.norm_eq_abs] using hf

/-- Gradient of the sign-weighted pure power. -/
theorem power_deriv (odd : Bool) (p : ℝ × ℝ) (hv : 1 < p.2) :
    HasFDerivAt (term odd 0)
      ((p.2*term (!odd) 0 (p.1,p.2-1)) • F + term odd 1 p • S) p := by
  by_cases hz : p.1 = 0
  · have h := term_deriv_zero odd 0 p hz hv
    have he : p = (0,p.2) := Prod.ext hz rfl
    rw [show term (!odd) 0 (p.1,p.2-1) = 0 by rw [hz,term_zero _ _ (by linarith)]]
    rw [show term odd 1 p = 0 by rw [← Prod.eta p,hz,term_zero _ _ (by linarith)]]
    simpa using h
  · rcases lt_or_gt_of_ne hz with hn | hp
    · have h := (hasStrictFDerivAt_rpow_of_pos (-p.1,p.2) (by linarith)).hasFDerivAt.comp p
        (((F).hasFDerivAt.neg).prodMk (S).hasFDerivAt)
      have hf := h.const_mul (if odd then (-1:ℝ) else 1)
      have he : (fun q : ℝ × ℝ ↦ (if odd then (-1:ℝ) else 1)*(-q.1)^q.2) =ᶠ[𝓝 p] term odd 0 := by
        filter_upwards [continuous_fst.continuousAt.eventually (Iio_mem_nhds hn)] with q hq
        simp [term,sign,hq,abs_of_neg hq]
      apply (hf.congr_of_eventuallyEq he.symm).congr_fderiv
      apply ContinuousLinearMap.ext
      intro q
      cases odd <;> simp [term,sign,hn,abs_of_neg hn,ContinuousLinearMap.comp_apply,
        ContinuousLinearMap.add_apply,ContinuousLinearMap.smul_apply]
      all_goals ring
    · have h := (hasStrictFDerivAt_rpow_of_pos p hp).hasFDerivAt
      have he : (fun q : ℝ × ℝ ↦ q.1^q.2) =ᶠ[𝓝 p] term odd 0 := by
        filter_upwards [continuous_fst.continuousAt.eventually (Ioi_mem_nhds hp)] with q hq
        cases odd <;> simp [term,sign,not_lt.mpr hq.le,abs_of_pos hq]
      apply (h.congr_of_eventuallyEq he.symm).congr_fderiv
      apply ContinuousLinearMap.ext
      intro q
      cases odd <;> simp [term,sign,not_lt.mpr hp.le,abs_of_pos hp,
        ContinuousLinearMap.add_apply,ContinuousLinearMap.smul_apply]

/-- Gradient of the power times one logarithm (the shape derivative). -/
theorem logpower_deriv (odd : Bool) (p : ℝ × ℝ) (hv : 1 < p.2) :
    HasFDerivAt (term odd 1)
      ((p.2*term (!odd) 1 (p.1,p.2-1)+term (!odd) 0 (p.1,p.2-1)) • F +
        term odd 2 p • S) p := by
  by_cases hz : p.1 = 0
  · have h := term_deriv_zero odd 1 p hz hv
    have he : p = (0,p.2) := Prod.ext hz rfl
    rw [show term (!odd) 1 (p.1,p.2-1) = 0 by rw [hz,term_zero _ _ (by linarith)],
      show term (!odd) 0 (p.1,p.2-1) = 0 by rw [hz,term_zero _ _ (by linarith)]]
    rw [show term odd 2 p = 0 by rw [← Prod.eta p,hz,term_zero _ _ (by linarith)]]
    simpa using h
  · rcases lt_or_gt_of_ne hz with hn | hp
    · have hl := ((F).hasFDerivAt (x := p)).neg.log (neg_ne_zero.mpr hn.ne)
      have h := (power_deriv odd p hv).mul hl
      have he : (fun q : ℝ × ℝ ↦ term odd 0 q * log (-q.1)) =ᶠ[𝓝 p] term odd 1 := by
        filter_upwards [continuous_fst.continuousAt.eventually (Iio_mem_nhds hn)] with q hq
        simp [term,abs_of_neg hq]
      apply (h.congr_of_eventuallyEq he.symm).congr_fderiv
      apply ContinuousLinearMap.ext
      intro q
      have hpow := rpow_sub_one (show -p.1 ≠ 0 by linarith) p.2
      cases odd <;> simp [term,sign,hn,abs_of_neg hn,ContinuousLinearMap.add_apply,
        ContinuousLinearMap.smul_apply,div_eq_mul_inv,pow_two,hpow]
      all_goals ring
    · have hl := ((F).hasFDerivAt (x := p)).log hp.ne'
      have h := (power_deriv odd p hv).mul hl
      have he : (fun q : ℝ × ℝ ↦ term odd 0 q * log q.1) =ᶠ[𝓝 p] term odd 1 := by
        filter_upwards [continuous_fst.continuousAt.eventually (Ioi_mem_nhds hp)] with q hq
        simp [term,abs_of_pos hq]
      apply (h.congr_of_eventuallyEq he.symm).congr_fderiv
      apply ContinuousLinearMap.ext
      intro q
      have hpow := rpow_sub_one hp.ne' p.2
      cases odd <;> simp [term,sign,not_lt.mpr hp.le,abs_of_pos hp,ContinuousLinearMap.add_apply,
        ContinuousLinearMap.smul_apply,div_eq_mul_inv,pow_two,hpow]
      all_goals ring

end Asymptotics.GedKernel
end
