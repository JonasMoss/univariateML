module

public import UnivariateML.Family.Gamma
public import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
public import Mathlib.Analysis.Complex.CauchyIntegral

import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.NormNum
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-! # Analyticity and a reciprocal-shape remainder bound for the gamma score gap. -/

@[expose] public section

open Real Filter Set Topology

namespace UnivariateML.GG4ScoreGap

noncomputable section

private theorem gamma_analytic {k : ℝ} (hk : 0 < k) : AnalyticAt ℝ Real.Gamma k := by
  have h : DifferentiableOn ℂ Complex.Gamma {z | 0 < z.re} := by
    intro z hz
    apply (Complex.differentiableAt_Gamma z _).differentiableWithinAt
    intro m he
    have hz' : 0 < z.re := hz
    rw [he, Complex.neg_re, Complex.natCast_re] at hz'
    exact (neg_nonpos.mpr (Nat.cast_nonneg m : (0 : ℝ) ≤ m)).not_gt hz'
  have hc := h.analyticAt ((isOpen_lt continuous_const Complex.continuous_re).mem_nhds
    (show (k : ℂ) ∈ {z | 0 < z.re} by simpa using hk))
  simpa only [Complex.Gamma_ofReal, Complex.ofReal_re] using hc.re_ofReal

/-- The shape-score gap is real analytic at every positive shape. -/
theorem analyticAt_gap {k : ℝ} (hk : 0 < k) : AnalyticAt ℝ Gamma.scoreGap k := by
  have hlog : AnalyticAt ℝ (log ∘ Real.Gamma) k :=
    (analyticAt_log (Gamma_pos_of_pos hk)).comp (gamma_analytic hk)
  exact (analyticAt_log hk).sub hlog.deriv

private theorem gap_step {k : ℝ} (hk : 0 < k) :
    Gamma.scoreGap k = Gamma.scoreGap (k + 1) + (k⁻¹ - log (1 + k⁻¹)) := by
  let g : ℝ → ℝ := log ∘ Real.Gamma
  have hd {v : ℝ} (hv : 0 < v) : HasDerivAt g (Gamma.digamma v) v :=
    ((Real.hasDerivAt_Gamma_of_pos hv).log (Gamma_pos_of_pos hv).ne').differentiableAt.hasDerivAt
  have hshift := (hd (show 0 < k + 1 by positivity)).comp k ((hasDerivAt_id k).add_const 1)
  have hsame : (fun t ↦ log t + g t) =ᶠ[𝓝 k] g ∘ (fun t ↦ t + 1) := by
    filter_upwards [Ioi_mem_nhds hk] with t ht
    change log t + log (Real.Gamma t) = log (Real.Gamma (t + 1))
    rw [Real.Gamma_add_one ht.ne', log_mul ht.ne' (Gamma_pos_of_pos ht).ne']
  have hr : Gamma.digamma (k + 1) = k⁻¹ + Gamma.digamma k := by
    have h := ((hasDerivAt_log hk.ne').add (hd hk)).congr_of_eventuallyEq hsame.symm
    simpa using hshift.unique h
  rw [Gamma.scoreGap, Gamma.scoreGap, hr,
    show 1 + k⁻¹ = (k + 1) / k by field_simp,
    log_div (show k + 1 ≠ 0 by positivity) hk.ne']
  ring

private def approx (w : ℝ) : ℝ := w / 2 + w^2 / 12

private def residual (w : ℝ) : ℝ :=
  approx w - approx (w / (1 + w)) - (w - log (1 + w))

private theorem residual_deriv {w : ℝ} (hw : 0 ≤ w) :
    HasDerivAt residual (w^4 / (6 * (1 + w)^3)) w := by
  have hn : 1 + w ≠ 0 := by positivity
  have hi := hasDerivAt_id w
  have hs := hi.const_add 1
  have hq := hi.div hs hn
  have hA (v : ℝ) :
      HasDerivAt approx (1 / 2 + v / 6) v := by
    have hv := hasDerivAt_id v
    have h : HasDerivAt approx _ v := (hv.div_const 2).fun_add ((hv.pow 2).div_const 12)
    refine h.congr_deriv ?_
    simp only [id_eq]
    norm_num
    ring
  have hd : HasDerivAt residual _ w :=
    ((hA w).fun_sub ((hA _).comp w hq)).fun_sub (hi.fun_sub (hs.log hn))
  refine hd.congr_deriv ?_
  change 1 / 2 + w / 6 - (1 / 2 + (w / (1 + w)) / 6) *
    ((1 * (1 + w) - w * 1) / (1 + w)^2) - (1 - 1 / (1 + w)) = _
  field_simp
  ring

private theorem shift_bounds {w : ℝ} (hw : 0 ≤ w) :
    0 ≤ residual w ∧ residual w ≤ (w^4 - (w / (1 + w))^4) / 120 := by
  let b : ℝ → ℝ := fun v ↦ (v^4 - (v / (1 + v))^4) / 120 - residual v
  have hb {v : ℝ} (hv : 0 ≤ v) :
      HasDerivAt b (v^6 * (v^2 + 5*v + 5) / (30 * (1+v)^5)) v := by
    have hi := hasDerivAt_id v
    have hn : 1 + v ≠ 0 := by positivity
    have hq := hi.div (hi.const_add 1) hn
    have hd : HasDerivAt b _ v :=
      (((hi.pow 4).fun_sub (hq.pow 4)).div_const 120).fun_sub (residual_deriv hv)
    refine hd.congr_deriv ?_
    change ((4 : ℝ) * v^3 * 1 - 4 * (v / (1 + v))^3 *
      ((1 * (1 + v) - v * 1) / (1 + v)^2)) / 120 - v^4 / (6 * (1 + v)^3) = _
    field_simp
    ring
  have hm : MonotoneOn residual (Ici 0) := by
    apply monotoneOn_of_deriv_nonneg (convex_Ici _)
      (fun v hv ↦ (residual_deriv hv).continuousAt.continuousWithinAt)
      (fun v hv ↦ (residual_deriv (interior_subset hv)).differentiableAt.differentiableWithinAt)
    intro v hv
    rw [interior_Ici] at hv
    have hv' : 0 ≤ v := (show 0 < v from hv).le
    rw [(residual_deriv hv').deriv]
    positivity
  have hm' : MonotoneOn b (Ici 0) := by
    apply monotoneOn_of_deriv_nonneg (convex_Ici _)
      (fun v hv ↦ (hb hv).continuousAt.continuousWithinAt)
      (fun v hv ↦ (hb (interior_subset hv)).differentiableAt.differentiableWithinAt)
    intro v hv
    rw [interior_Ici] at hv
    have hv' : 0 ≤ v := (show 0 < v from hv).le
    rw [(hb hv').deriv]
    positivity
  have h0 : residual 0 = 0 := by norm_num [residual, approx]
  have h0' : b 0 = 0 := by norm_num [b, h0]
  have hleft := hm (show (0 : ℝ) ∈ Ici 0 from le_rfl) hw hw
  have hright := hm' (show (0 : ℝ) ∈ Ici 0 from le_rfl) hw hw
  rw [h0] at hleft
  rw [h0'] at hright
  exact ⟨hleft, sub_nonneg.mp hright⟩

/-- Reciprocal-shape enclosure from the digamma recurrence, with a
fourth-order remainder. -/
theorem gap_bounds {k : ℝ} (hk : 0 < k) :
    k⁻¹ / 2 + (k⁻¹)^2 / 12 - (k⁻¹)^4 / 120 ≤ Gamma.scoreGap k ∧
    Gamma.scoreGap k ≤ k⁻¹ / 2 + (k⁻¹)^2 / 12 := by
  -- Both errors decrease under integer shifts and vanish at infinity.
  let e : ℝ → ℝ := fun t ↦ approx t⁻¹ - Gamma.scoreGap t
  let b : ℝ → ℝ := fun t ↦ t⁻¹ ^ 4 / 120 - e t
  have hstep (t : ℝ) (ht : 0 < t) : (t + 1)⁻¹ = t⁻¹ / (1 + t⁻¹) := by
    have h₁ : t + 1 ≠ 0 := by positivity
    have h₂ : 1 + t⁻¹ ≠ 0 := by positivity
    field_simp
  have he (t : ℝ) (ht : 0 < t) : e (t + 1) ≤ e t := by
    have hr := (shift_bounds (inv_nonneg.mpr ht.le)).1
    dsimp [residual] at hr
    dsimp [e]
    rw [gap_step ht, hstep t ht]
    linarith
  have hb (t : ℝ) (ht : 0 < t) : b (t + 1) ≤ b t := by
    have hr := (shift_bounds (inv_nonneg.mpr ht.le)).2
    dsimp [residual] at hr
    dsimp [b, e]
    rw [gap_step ht, hstep t ht]
    linarith
  have hi : Tendsto (fun t : ℝ ↦ t⁻¹) atTop (𝓝 0) := tendsto_inv_atTop_zero
  have hte : Tendsto e atTop (𝓝 0) := by
    simpa [e, approx] using
      ((hi.div_const 2).add ((hi.pow 2).div_const 12)).sub Gamma.scoreGap_tendsto_atTop
  have htb : Tendsto b atTop (𝓝 0) := by
    simpa [b] using ((hi.pow 4).div_const 120).sub hte
  have hseq : Tendsto (fun m : ℕ ↦ k + m) atTop atTop :=
    tendsto_atTop_add_const_left atTop k tendsto_natCast_atTop_atTop
  have hnonneg (f : ℝ → ℝ) (hs : ∀ t > 0, f (t + 1) ≤ f t)
      (hlim : Tendsto f atTop (𝓝 0)) : 0 ≤ f k := by
    apply le_of_tendsto (hlim.comp hseq)
    apply Eventually.of_forall
    intro m
    change f (k + m) ≤ f k
    induction m with
    | zero => simp
    | succ m ih =>
      rw [Nat.cast_succ, ← add_assoc]
      exact (hs _ (by positivity)).trans ih
  have h₁ := hnonneg e he hte
  have h₂ := hnonneg b hb htb
  dsimp [b, e, approx] at h₁ h₂
  constructor <;> linarith

end
end UnivariateML.GG4ScoreGap
end
