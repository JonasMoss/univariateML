module

public import Mathlib.Analysis.Calculus.Deriv.MeanValue
public import Mathlib.Analysis.SpecialFunctions.Log.Deriv

@[expose] public section

namespace UnivariateML.AF3HalfWidth

open Real Set Filter
open scoped Topology

noncomputable section

/-- The shape-cell upper log likelihood as a function of broad width. -/
def upperLog {n : ℕ} (d : Fin n → ℝ) (a k C s : ℝ) : ℝ :=
  n*(C-log s) - k*∑ i, log (1+(d i)^2/(a*s^2))

/-- Width score of the upper log likelihood, in log-width coordinates. -/
def widthScore {n : ℕ} (d : Fin n → ℝ) (a k s : ℝ) : ℝ :=
  -(n : ℝ)+2*k*∑ i, (d i)^2/(a*s^2+(d i)^2)

private theorem score_anti {n : ℕ} (d : Fin n → ℝ) {a k : ℝ} (ha : 0 < a) (hk : 0 ≤ k) :
    AntitoneOn (widthScore d a k) (Ioi 0) := by
  intro s hs t _ hst
  have hs' : 0 < s := hs
  unfold widthScore
  apply add_le_add_right
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  apply Finset.sum_le_sum
  intro i _
  exact div_le_div_of_nonneg_left (sq_nonneg _) (by positivity [show 0 < s from hs])
    (add_le_add_left (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hs.le hst 2) ha.le) _)

private theorem hasDerivAt_upper {n : ℕ} (d : Fin n → ℝ)
    {a : ℝ} (ha : 0 < a) (k C : ℝ) {s : ℝ} (hs : 0 < s) :
    HasDerivAt (upperLog d a k C) (widthScore d a k s/s) s := by
  have hD (i : Fin n) : HasDerivAt (fun w ↦ log (1+(d i)^2/(a*w^2)))
      (-2*(d i)^2/(s*(a*s^2+(d i)^2))) s := by
    have hpos : 0 < a*s^2 := mul_pos ha (pow_pos hs 2)
    have hden := ((hasDerivAt_id s).pow 2).const_mul a
    have hfrac := (hasDerivAt_const s ((d i)^2)).div hden hpos.ne'
    have hlog := (hfrac.const_add 1).log (show (1+(d i)^2/(a*s^2)) ≠ 0 by positivity)
    convert hlog using 1
    · rfl
    · simp only [id_eq, Pi.pow_apply, Pi.div_apply, pow_one,mul_one]
      field_simp [ha.ne',hs.ne', (show 0 < a*s^2+(d i)^2 by positivity).ne',
        (show 0 < 1+(d i)^2/(a*s^2) by positivity).ne']
      <;> ring
  have h := (((hasDerivAt_log hs.ne').const_sub C).const_mul (n : ℝ)).sub
    ((HasDerivAt.fun_sum (u := Finset.univ) fun i _ ↦ hD i).const_mul k)
  convert h using 1
  · rfl
  · unfold widthScore
    have hs' (i : Fin n) : -2*(d i)^2/(s*(a*s^2+(d i)^2)) =
        (-2/s)*((d i)^2/(a*s^2+(d i)^2)) := by rw [div_mul_eq_div_div]; ring
    simp_rw [hs',← Finset.mul_sum]
    field_simp [hs.ne']
    ring

/-- Signs of the log-width score at both bracket endpoints give a
global height bound. Inside the bracket use the smaller width for the
peak and the larger width for every penalty. -/
theorem bracket_upper {n : ℕ} (d : Fin n → ℝ) {a k C L U : ℝ}
    (ha : 0 < a) (hk : 0 ≤ k) (hL : 0 < L) (hLU : L ≤ U)
    (hpos : 0 ≤ widthScore d a k L) (hneg : widthScore d a k U ≤ 0)
    {s : ℝ} (hs : 0 < s) :
    upperLog d a k C s ≤
      n*(C-log L) - k*∑ i, log (1+(d i)^2/(a*U^2)) := by
  have hU := hL.trans_le hLU
  have hl : MonotoneOn (upperLog d a k C) (Ioc 0 L) := by
    apply monotoneOn_of_deriv_nonneg (convex_Ioc _ _)
    · exact fun w hw ↦ (hasDerivAt_upper d ha k C hw.1).continuousAt.continuousWithinAt
    · intro w hw
      exact (hasDerivAt_upper d ha k C (interior_subset hw).1).differentiableAt.differentiableWithinAt
    · intro w hw
      have hw' : w ∈ Ioc 0 L := interior_subset hw
      rw [(hasDerivAt_upper d ha k C hw'.1).deriv]
      exact div_nonneg (hpos.trans ((score_anti d ha hk) hw'.1 hL hw'.2)) hw'.1.le
  have hr : AntitoneOn (upperLog d a k C) (Ici U) := by
    apply antitoneOn_of_deriv_nonpos (convex_Ici _)
    · exact fun w hw ↦ (hasDerivAt_upper d ha k C (hU.trans_le hw)).continuousAt.continuousWithinAt
    · intro w hw
      exact (hasDerivAt_upper d ha k C
        (hU.trans_le (interior_subset hw))).differentiableAt.differentiableWithinAt
    · intro w hw
      have hw' : U ≤ w := interior_subset hw
      have hw₀ := hU.trans_le hw'
      rw [(hasDerivAt_upper d ha k C hw₀).deriv]
      exact div_nonpos_of_nonpos_of_nonneg ((score_anti d ha hk hU hw₀ hw').trans hneg) hw₀.le
  have hmid (w : ℝ) (hw : w ∈ Icc L U) :
      upperLog d a k C w ≤ n*(C-log L)-k*∑ i, log (1+(d i)^2/(a*U^2)) := by
    have hw₀ := hL.trans_le hw.1
    have hlog := log_le_log hL hw.1
    have hsum : (∑ i, log (1+(d i)^2/(a*U^2))) ≤
        ∑ i, log (1+(d i)^2/(a*w^2)) := by
      apply Finset.sum_le_sum
      intro i _
      exact log_le_log (by positivity) (add_le_add_right
        (div_le_div_of_nonneg_left (sq_nonneg _) (by positivity)
          (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hw₀.le hw.2 2) ha.le)) 1)
    exact sub_le_sub (mul_le_mul_of_nonneg_left (sub_le_sub_left hlog C) (by positivity))
      (mul_le_mul_of_nonneg_left hsum hk)
  by_cases h₁ : s ≤ L
  · exact (hl ⟨hs,h₁⟩ ⟨hL,le_rfl⟩ h₁).trans (hmid L ⟨le_rfl,hLU⟩)
  by_cases h₂ : U ≤ s
  · exact (hr le_rfl h₂ h₂).trans (hmid U ⟨hLU,le_rfl⟩)
  exact hmid s ⟨(le_of_not_ge h₁),(le_of_not_ge h₂)⟩

/-- When the lower penalty multiplier times the positive-residual
fraction exceeds one, there is a strict width-score bracket. -/
theorem width_bracket_exists {n : ℕ} (hn : 0 < n) (d : Fin n → ℝ) {a k : ℝ}
    (ha : 0 < a)
    (hcount : (n : ℝ) < 2*k*((Finset.univ.filter fun i ↦ d i ≠ 0).card : ℝ)) :
    ∃ L U : ℝ, 0 < L ∧ L ≤ U ∧ 0 < widthScore d a k L ∧ widthScore d a k U < 0 := by
  classical
  have hN : 0 < (n : ℝ) := by exact_mod_cast hn
  have hzero (i : Fin n) :
      Tendsto (fun s : ℝ ↦ (d i)^2/(a*s^2+(d i)^2)) (𝓝[>] 0)
        (𝓝 (if d i ≠ 0 then 1 else 0)) := by
    by_cases h : d i = 0
    · simpa [h] using (tendsto_const_nhds (x := (0:ℝ))
        (f := 𝓝[>] (0:ℝ)))
    · have hs : 0 < (d i)^2 := sq_pos_of_ne_zero h
      have hc : ContinuousAt (fun s : ℝ ↦ (d i)^2/(a*s^2+(d i)^2)) 0 :=
        continuousAt_const.div (by fun_prop) (by simpa using hs.ne')
      simpa [h,hs.ne'] using hc.continuousWithinAt.tendsto
  have hlarge (i : Fin n) :
      Tendsto (fun s : ℝ ↦ (d i)^2/(a*s^2+(d i)^2)) atTop (𝓝 0) := by
    have hPow : Tendsto (fun s : ℝ ↦ s^2) atTop atTop := tendsto_pow_atTop (by decide : 2 ≠ 0)
    have hDen : Tendsto (fun s : ℝ ↦ a*s^2+(d i)^2) atTop atTop :=
      tendsto_atTop_add_const_right _ _ ((tendsto_const_mul_atTop_of_pos ha).mpr hPow)
    simpa only [div_eq_mul_inv,mul_zero,Function.comp_apply] using
      (tendsto_inv_atTop_zero.comp hDen).const_mul ((d i)^2)
  have hpos' : 0 < -(n : ℝ)+2*k*(∑ i, if d i ≠ 0 then (1:ℝ) else 0) := by
    rw [← Finset.sum_filter,Finset.sum_const,nsmul_eq_mul,mul_one]
    linarith
  have hL := (((tendsto_finsetSum Finset.univ fun i _ ↦ hzero i).const_mul (2*k)).const_add
    (-(n : ℝ))).eventually (lt_mem_nhds hpos')
  obtain ⟨L,hL',hLp⟩ := (hL.and (self_mem_nhdsWithin (a := (0:ℝ)) (s := Ioi 0))).exists
  have hu := ((tendsto_finsetSum Finset.univ fun i _ ↦ hlarge i).const_mul (2*k)).const_add (-(n:ℝ))
  simp only [Finset.sum_const_zero,mul_zero,add_zero] at hu
  obtain ⟨U,hUn,hLU⟩ := ((hu.eventually (gt_mem_nhds (neg_neg_of_pos hN))).and
    (eventually_ge_atTop L)).exists
  exact ⟨L,U,hLp,hLU,hL',hUn⟩


end
end UnivariateML.AF3HalfWidth
end
