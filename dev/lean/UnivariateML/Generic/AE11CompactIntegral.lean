module

public import Mathlib.Analysis.Normed.Algebra.Logarithm
public import Mathlib.Analysis.SpecialFunctions.Log.Deriv
public import Mathlib.Topology.ContinuousMap.Compact
public import Mathlib.MeasureTheory.Integral.IntervalIntegral.Basic

set_option linter.style.header false

/-! Joint analyticity for the compact integral used in the standardized
Student CDF. Work in the sup-norm algebra of continuous integrands. -/

@[expose] public section

open Set Filter MeasureTheory
open scoped Topology Interval

namespace UnivariateML.AE11CompactIntegral

noncomputable section

private abbrev I := Icc (0 : ℝ) 1
private abbrev A := C(I, ℝ)

private def logSeries : FormalMultilinearSeries ℝ A A := NormedSpace.logSeries ℝ A

private theorem radius_bound : 1 ≤ logSeries.radius := by
  change ENNReal.ofNNReal 1 ≤ logSeries.radius
  apply logSeries.le_radius_of_bound 1
  intro n
  simp only [NNReal.coe_one, one_pow, mul_one]
  obtain rfl | hn := n.eq_zero_or_pos
  · rw [logSeries, NormedSpace.logSeries, norm_smul]
    simp
  · unfold logSeries NormedSpace.logSeries
    rw [norm_smul]
    have hc : ‖((-1 : ℝ) ^ (n + 1) / (n : ℝ))‖ ≤ 1 := by
      rw [norm_div, norm_pow, norm_neg, norm_one, one_pow, Real.norm_natCast]
      exact div_le_one_of_le₀ (by exact_mod_cast hn) (by positivity)
    calc
      _ ≤ 1 * ‖ContinuousMultilinearMap.mkPiAlgebraFin ℝ n A‖ :=
        mul_le_mul_of_nonneg_right hc (ContinuousMultilinearMap.opNorm_nonneg _)
      _ ≤ 1 := by
        rw [one_mul]
        exact ContinuousMultilinearMap.norm_mkPiAlgebraFin_le_of_pos hn

private theorem logSeries_eval {v : A} (hv : ‖v‖ < 1) (t : I) :
    logSeries.sum v t = Real.log (1 + v t) := by
  have hmem : v ∈ Metric.eball (0 : A) logSeries.radius := by
    apply lt_of_lt_of_le _ radius_bound
    simpa [edist_dist, dist_zero_right] using ENNReal.ofReal_lt_ofReal_iff (by norm_num : (0:ℝ) < 1) |>.2 hv
  have h := (logSeries.hasSum hmem).mapL (ContinuousMap.evalCLM ℝ t)
  have ht : |v t| < 1 := (v.norm_coe_le_norm t).trans_lt hv
  apply h.unique
  simp only [logSeries, NormedSpace.logSeries_apply_eq, ContinuousMap.evalCLM_apply,
    ContinuousMap.smul_apply, ContinuousMap.pow_apply, smul_eq_mul]
  rw [← hasSum_nat_add_iff' 1]
  simp only [Finset.sum_range_one, Nat.cast_zero, div_zero, zero_mul, sub_zero]
  have hh := (Real.hasSum_pow_div_log_of_abs_lt_one (x := -v t) (by simpa using ht)).neg
  convert hh using 1
  · ext n
    simp only [Nat.cast_add, Nat.cast_one, Nat.add_assoc]
    rw [neg_pow (v t)]
    rw [pow_succ' (-1 : ℝ) (n+1)]
    ring
  · rw [neg_neg, sub_neg_eq_add]

private def coordinate : A := ⟨(↑), continuous_subtype_val⟩

private def integrandBase (b : ℝ) : A :=
  1 + b • coordinate^2

private theorem base_pos {b : ℝ} (hb : 0 ≤ b) (t : I) : 0 < integrandBase b t := by
  change 0 < 1 + b * (t : ℝ)^2
  positivity

private def baseLog (b : ℝ) (hb : 0 ≤ b) : A :=
  ⟨fun t ↦ Real.log (integrandBase b t), (integrandBase b).continuous.log
    (fun t ↦ (base_pos hb t).ne')⟩

private def perturbation (b : ℝ) (hb : 0 ≤ b) : A :=
  ⟨fun t ↦ (t : ℝ)^2 / integrandBase b t, (continuous_subtype_val.pow 2).div
    (integrandBase b).continuous (fun t ↦ (base_pos hb t).ne')⟩

private def clamp (t : ℝ) : I :=
  ⟨max 0 (min t 1), le_max_left _ _, max_le (by norm_num) (min_le_right _ _)⟩

private theorem continuous_clamp : Continuous clamp :=
  (continuous_const.max (continuous_id.min continuous_const)).subtype_mk _

private theorem clamp_eq {t : ℝ} (ht : t ∈ I) : clamp t = ⟨t,ht⟩ := by
  apply Subtype.ext
  exact (congrArg (max 0) (min_eq_left ht.2)).trans (max_eq_right ht.1)

private def integralMap : A →L[ℝ] ℝ := by
  have hm (f : A) : IntervalIntegrable (fun t ↦ f (clamp t)) volume 0 1 :=
    (f.continuous.comp continuous_clamp).intervalIntegrable _ _
  let L : A →ₗ[ℝ] ℝ :=
    { toFun := fun f ↦ ∫ t in (0:ℝ)..1, f (clamp t)
      map_add' := fun f g ↦ intervalIntegral.integral_add (hm f) (hm g)
      map_smul' := fun a f ↦ intervalIntegral.integral_const_mul a _ }
  refine L.mkContinuous 1 (fun f ↦ ?_)
  change ‖∫ t in (0:ℝ)..1, f (clamp t)‖ ≤ 1 * ‖f‖
  simpa using intervalIntegral.norm_integral_le_of_norm_le_const
    (f := fun t ↦ f (clamp t)) (a := 0) (b := 1) (C := ‖f‖)
    (fun t _ ↦ f.norm_coe_le_norm (clamp t))

private theorem integralMap_eq (f : A) (g : ℝ → ℝ) (h : ∀ t : I, f t = g t) :
    integralMap f = ∫ t in (0:ℝ)..1, g t := by
  unfold integralMap
  apply intervalIntegral.integral_congr
  intro t ht
  have ht' : t ∈ I := by simpa [uIcc_of_le (by norm_num : (0:ℝ) ≤ 1)] using ht
  change f (clamp t) = g t
  rw [clamp_eq ht']
  exact h ⟨t,ht'⟩

/-- The compact, rescaled Student integral is analytic in its exponent
and in the nonnegative coefficient of the squared integration variable. -/
theorem analytic_compact_kernel (a b : ℝ) (hb : 0 ≤ b) :
    AnalyticAt ℝ (fun z : ℝ × ℝ ↦ ∫ t in (0:ℝ)..1,
      Real.exp (z.1 * Real.log (1 + z.2 * t^2))) (a,b) := by
  let V := fun z : ℝ × ℝ ↦ (z.2 - b) • perturbation b hb
  have hv : AnalyticAt ℝ V (a,b) :=
    (analyticAt_snd.sub analyticAt_const).smul analyticAt_const
  have hz : V (a,b) = 0 := by simp [V]
  have hs := (logSeries.hasFPowerSeriesOnBall
    (zero_lt_one.trans_le radius_bound)).analyticAt
  have hlog : AnalyticAt ℝ (fun z ↦ baseLog b hb + logSeries.sum (V z)) (a,b) :=
    analyticAt_const.add (AnalyticAt.comp (g := logSeries.sum) (f := V) (hz ▸ hs) hv)
  have he := (NormedSpace.exp_analytic (𝕂 := ℝ) _).comp (f := fun z : ℝ × ℝ ↦
    z.1 • (baseLog b hb + logSeries.sum (V z))) (analyticAt_fst.smul hlog)
  have hi := (integralMap.analyticAt _).comp (f := fun z : ℝ × ℝ ↦
    NormedSpace.exp (z.1 • (baseLog b hb + logSeries.sum (V z)))) he
  apply hi.congr
  have hsmall : ∀ᶠ z in 𝓝 (a,b), ‖V z‖ < 1 := by
    have hball : Metric.ball (0 : A) 1 ∈ 𝓝 (V (a,b)) := by
      rw [hz]
      exact Metric.ball_mem_nhds _ one_pos
    simpa only [Metric.mem_ball, dist_zero_right] using hv.continuousAt.eventually hball
  filter_upwards [hsmall] with z hsmall
  apply integralMap_eq
  intro t
  rw [show (NormedSpace.exp (z.1 • (baseLog b hb + logSeries.sum (V z)))) t =
      Real.exp ((z.1 • (baseLog b hb + logSeries.sum (V z))) t) from ?_]
  · rw [ContinuousMap.smul_apply, ContinuousMap.add_apply, logSeries_eval hsmall]
    change Real.exp (z.1 * (Real.log (integrandBase b t) + Real.log (1 + V z t))) = _
    have ht : 0 < 1 + V z t :=
      by linarith [neg_lt_of_abs_lt ((V z).norm_coe_le_norm t |>.trans_lt hsmall)]
    rw [← Real.log_mul (base_pos hb t).ne' ht.ne']
    congr 2
    apply congrArg Real.log
    change (1 + b * (t : ℝ)^2) *
      (1 + (z.2 - b) * ((t : ℝ)^2 / (1 + b * (t : ℝ)^2))) = _
    have hden : 1 + b * (t : ℝ)^2 ≠ 0 := (base_pos hb t).ne'
    field_simp [hden]
    ring
  · let ev : A →+* ℝ :=
      { toFun := fun f ↦ f t
        map_zero' := rfl
        map_one' := rfl
        map_add' := fun _ _ ↦ rfl
        map_mul' := fun _ _ ↦ rfl }
    rw [Real.exp_eq_exp_ℝ]
    exact NormedSpace.map_exp ev (ContinuousMap.evalCLM ℝ t).continuous _

end

end UnivariateML.AE11CompactIntegral

end
