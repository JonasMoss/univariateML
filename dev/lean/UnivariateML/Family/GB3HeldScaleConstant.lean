module

public import UnivariateML.Family.GBEndpointTrace
public import UnivariateML.Generic.GB3Concentration
public import UnivariateML.Generic.GB3GammaRatio

import Mathlib.Tactic

/-!
# Held-endpoint concentration with both beta shapes free
-/

@[expose] public section

open Set Real Filter MeasureTheory
open scoped Topology

namespace UnivariateML.GB3HeldScaleConstant

open GB3Concentration (poweredBetaLogDensity)

private theorem logGamma_cont {z : ℝ} (hz : 0 < z) : ContinuousAt (fun t ↦ log (Gamma t)) z :=
  (hasDerivAt_Gamma_of_pos hz).continuousAt.log (Gamma_pos_of_pos hz).ne'

private theorem correction_box {Q : ℝ} (hQ : 1 ≤ Q) :
    ∃ C, ∀ p > 0, ∀ q ∈ Icc 1 Q,
      -Beta.logBeta (p,q) - log p - (q-1)*log (1+p) ≤ C := by
  let Γ := fun t : ℝ ↦ log (Gamma t)
  let L := fun v : ℝ × ℝ ↦ Γ (v.1+v.2)-Γ (v.1+1)-Γ v.2-(v.2-1)*log (1+v.1)
  have he (p q : ℝ) (hp : 0 < p) (hq : 0 < q) :
      -Beta.logBeta (p,q) - log p - (q-1)*log (1+p) = L (p,q) := by
    unfold L Γ Beta.logBeta Beta.normalizer
    dsimp
    rw [log_div (mul_pos (Gamma_pos_of_pos hp) (Gamma_pos_of_pos hq)).ne'
      (Gamma_pos_of_pos (add_pos hp hq)).ne',
      log_mul (Gamma_pos_of_pos hp).ne' (Gamma_pos_of_pos hq).ne',
      Gamma_add_one hp.ne',log_mul hp.ne' (Gamma_pos_of_pos hp).ne']
    ring
  obtain ⟨P,hP⟩ := eventually_atTop.mp (GB3GammaRatio.uniform_log_gamma_ratio
    (zero_le_one.trans hQ) 1 zero_lt_one)
  let M := max 1 P
  let K := Icc (0 : ℝ) M ×ˢ Icc 1 Q
  have hK : IsCompact K := isCompact_Icc.prod isCompact_Icc
  have hc : ContinuousOn L K := by
    intro v hv
    have hp : 0 ≤ v.1 := hv.1.1
    have hq : 0 < v.2 := one_pos.trans_le hv.2.1
    have h₁ := (logGamma_cont (add_pos_of_nonneg_of_pos hp hq)).comp' (x := v)
      (continuous_fst.continuousAt.add continuous_snd.continuousAt)
    have h₂ := (logGamma_cont (add_pos_of_nonneg_of_pos hp one_pos)).comp' (x := v)
      (continuous_fst.continuousAt.add_const 1)
    have h₃ := (logGamma_cont hq).comp' continuous_snd.continuousAt
    have h₄ := (continuous_snd.continuousAt.sub_const 1).mul
      ((continuous_fst.continuousAt.const_add 1).log (by positivity : 1+v.1 ≠ 0))
    exact (((h₁.sub h₂).sub h₃).sub h₄).continuousWithinAt
  obtain ⟨v,hv,hvm⟩ := hK.exists_isMaxOn
    ⟨(0,1),⟨⟨le_rfl,zero_le_one.trans (le_max_left _ _)⟩,⟨le_rfl,hQ⟩⟩⟩ hc
  obtain ⟨q₀,hq₀,hqmin⟩ := (isCompact_Icc (a := (1 : ℝ)) (b := Q)).exists_isMinOn
    ⟨1,le_rfl,hQ⟩ (fun q hq ↦ (logGamma_cont (one_pos.trans_le hq.1)).continuousWithinAt)
  refine ⟨max (L v) (1-Γ q₀),fun p hp q hq ↦ ?_⟩
  have hqp : 0 < q := one_pos.trans_le hq.1
  rw [he p q hp hqp]
  by_cases h : p ≤ M
  · exact (hvm (show (p,q) ∈ K from ⟨⟨hp.le,h⟩,hq⟩)).trans (le_max_left _ _)
  · have H := (abs_lt.mp (hP p ((le_max_right _ _).trans (le_of_not_ge h)) q
      ⟨zero_le_one.trans hq.1,hq.2⟩)).2
    have hlog : log p ≤ log (1+p) := log_le_log hp (by linarith)
    have hh := mul_le_mul_of_nonneg_left hlog (sub_nonneg.mpr hq.1)
    have H' := hqmin hq
    have hΓ : Γ (p+1) = log p + Γ p := by
      unfold Γ
      rw [Gamma_add_one hp.ne', log_mul hp.ne' (Gamma_pos_of_pos hp).ne']
    apply le_trans _ (le_max_right (L v) (1-Γ q₀))
    unfold L
    dsimp [Γ] at H' hΓ ⊢
    rw [hΓ]
    linarith only [H,hh,H']

private theorem regular_height_bound {Q y : ℝ} (hQ : 1 ≤ Q) (hy : 0 < y) :
    ∃ C, ∀ p > 0, ∀ q ∈ Icc 1 Q, ∀ a > 0, poweredBetaLogDensity p q a y ≤ C := by
  obtain ⟨C,hC⟩ := correction_box hQ
  let k := Q-1
  let U := (2*(1+k))⁻¹
  let B := y/2
  have hk : 0 ≤ k := sub_nonneg.mpr hQ
  have hB : 0 < B := half_pos hy
  refine ⟨C + k*(U-1-log U) - 1 - log B,fun p hp q hq a ha ↦ ?_⟩
  let r := p*a
  have hr : 0 < r := mul_pos hp ha
  let t := 1-exp (-(a*y))
  have ht : 0 < t := sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos (mul_pos ha hy)))
  have ht₁ : t ≤ 1 := by dsimp [t]; linarith [exp_pos (-(a*y))]
  have ht₂ : t ≤ a*y := by dsimp [t]; linarith [add_one_le_exp (-(a*y))]
  have hpT : p*t ≤ r*y := by
    simpa [r,mul_assoc] using mul_le_mul_of_nonneg_left ht₂ hp.le
  have hT : (1+p)*t ≤ 1+r*y := by rw [add_mul,one_mul]; linarith
  have hlog := log_le_log (mul_pos (by positivity : 0 < 1+p) ht) hT
  rw [log_mul (by positivity : 1+p ≠ 0) ht.ne'] at hlog
  have h₁ := mul_le_mul_of_nonneg_left hlog (sub_nonneg.mpr hq.1)
  have h₂ := mul_le_mul_of_nonneg_right (sub_le_sub_right hq.2 1)
    (log_nonneg (le_add_of_nonneg_right (mul_pos hr hy).le))
  have hfoo := hC p hp q hq
  have hZ := log_le_sub_one_of_pos (mul_pos hB hr)
  rw [log_mul hB.ne' hr.ne'] at hZ
  have hH := log_le_sub_one_of_pos (mul_pos (show 0 < (2*(1+k))⁻¹ by positivity)
    (show 0 < 1+r*y by positivity))
  change log (U*(1+r*y)) ≤ U*(1+r*y)-1 at hH
  have hU : 0 < U := by dsimp [U]; positivity
  rw [log_mul hU.ne' (by positivity : 1+r*y ≠ 0)] at hH
  have hkU : k*U ≤ 1/2 := by
    dsimp [U]
    rw [← div_eq_mul_inv]
    apply (div_le_iff₀ (by positivity : 0 < 2*(1+k))).mpr
    ring_nf
    linarith
  have hFin : poweredBetaLogDensity p q a y ≤
      C + k*(U-1-log U) - 1 - log B := by
    unfold poweredBetaLogDensity
    change log a - Beta.logBeta (p,q) - r*y + (q-1)*log t ≤ _
    have hrLog : log r = log p+log a := log_mul hp.ne' ha.ne'
    have hl := mul_le_mul_of_nonneg_left hH hk
    have hh := mul_le_mul_of_nonneg_right hkU (mul_pos hr hy).le
    dsimp [B] at *
    nlinarith only [h₁,h₂,hfoo,hZ,hrLog,hl,hh]
  exact hFin

/-- Every divergent held-endpoint constant-data path sends the
second shape to infinity and concentrates at the observation.
The first shape and power are allowed to vary jointly. -/
theorem held_scale_constant_concentration {n : ℕ} (hn : 0 < n)
    {y : ℝ} (hy : 0 < y) {ι : Type*} {l : Filter ι} {p q a : ι → ℝ}
    (hdom : ∀ᶠ j in l, 0 < p j ∧ 0 < q j ∧ 0 < a j)
    (hdiv : Tendsto (fun j ↦ GBEndpointTrace.endpointObjective (fun _ : Fin n ↦ y)
      (p j) (q j) (a j) 0) l atTop) :
    Tendsto q l atTop ∧ ∀ ε > 0, Tendsto (fun j ↦
      ∫ u in Ioi (0 : ℝ) ∩ {u | ε ≤ |u-y|},
        exp (log (a j) - Beta.logBeta (p j,q j) - p j*a j*u +
          (q j-1)*log (1-exp (-(a j*u))))) l (𝓝 0) := by
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  let f := fun j ↦ poweredBetaLogDensity (p j) (q j) (a j)
  have hF : Tendsto (fun j ↦ f j y) l atTop := by
    apply (tendsto_const_mul_atTop_of_pos hN).mp
    simpa only [GBEndpointTrace.endpointObjective, f, poweredBetaLogDensity,add_zero,
      Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] using hdiv
  have hreg : ∀ᶠ j in l, 1 ≤ q j := by
    filter_upwards [hdom,hF.eventually_gt_atTop (-log y)] with j hj h
    by_contra! he
    have H := GBEndpointTrace.subunit_endpoint_upper (n := n) (d := fun _ ↦ 0)
      (fun _ ↦ le_rfl) hj.1 hj.2.1 he.le hj.2.2 hy
    have H' : (n : ℝ)*f j y ≤ -(n : ℝ)*log y := by
      simpa only [f,GBEndpointTrace.endpointObjective,poweredBetaLogDensity,zero_add,
        Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] using H
    exact h.not_ge ((mul_le_mul_iff_right₀ hN).mp (by simpa [mul_comm,neg_mul] using H'))
  have hq : Tendsto q l atTop := by
    rw [tendsto_atTop]
    intro Q
    let Q' := max Q 1
    obtain ⟨C,hC⟩ := regular_height_bound (le_max_right Q 1) hy
    filter_upwards [hdom,hreg,hF.eventually_gt_atTop C] with j hj hqj hL
    have h : Q' < q j := lt_of_not_ge fun h' ↦ hL.not_ge
      (hC (p j) hj.1 (q j) ⟨hqj,h'⟩ (a j) hj.2.2)
    exact (le_max_left Q 1).trans h.le
  refine ⟨hq,?_⟩
  intro ε hε
  have hH : Tendsto (fun j ↦ exp ((f j y + log ε)/2)) l atTop :=
    tendsto_exp_atTop.comp
      ((tendsto_atTop_add_const_right _ (log ε) hF).atTop_div_const (by norm_num))
  have hlim : Tendsto (fun j ↦ 2/exp ((f j y + log ε)/2)) l (𝓝 0) := by
    simpa [div_eq_mul_inv] using (tendsto_inv_atTop_zero.comp hH).const_mul (2 : ℝ)
  change Tendsto (fun j ↦ ∫ u in Ioi (0 : ℝ) ∩ {u | ε ≤ |u-y|}, exp (f j u)) l (𝓝 0)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
  · exact .of_forall fun j ↦ setIntegral_nonneg_of_ae_restrict
      (ae_of_all _ fun _ ↦ (exp_pos _).le)
  · filter_upwards [hdom,hreg,(tendsto_exp_atTop.comp hF).eventually_gt_atTop ε⁻¹] with j hj hq' h
    obtain ⟨hI,hN⟩ := GB3Concentration.powered_beta_normalized hj.1 hj.2.1 hj.2.2
    exact GB3Concentration.tail_bound measurableSet_Ioi
      (GB3Concentration.powered_beta_log_concave hq' hj.2.2) hy hε hI hN h

end UnivariateML.GB3HeldScaleConstant

end
