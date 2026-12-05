module

public import Asymptotics.Families.PGWGompertzFaceConfine
import Mathlib.MeasureTheory.Integral.IntegralEqImproper

set_option linter.style.header false
@[expose] public section
open Real Filter Set Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftPGWScore
open PGWGompertzFaceConfine

noncomputable def f (y : ℝ) := exp (y+exp y+1-exp (exp y))

theorem standard_log (y : ℝ) :
    PGW.closedLog y (1,1,0)=y+exp y+1-exp (exp y) := by
  have hp : (1,1,0)∈UnivariateML.PGWEnvelope.chartDomain := by
    change 0<(1:ℝ) ∧ 0<(1:ℝ) ∧ 0≤(0:ℝ); norm_num
  rw [PGW.closedLog_zero rfl hp]
  unfold UnivariateML.PGWEnvelope.loss
  norm_num
  ring

theorem f_deriv (y : ℝ) : HasDerivAt f (f y*PGWLayer.bulkScore y) y := by
  have h := ((((hasDerivAt_id y).add (hasDerivAt_exp y)).add_const 1).sub
    ((hasDerivAt_exp (exp y)).comp y (hasDerivAt_exp y))).exp
  convert h using 1
  · rfl
  · simp [f,PGWLayer.bulkScore]
    ring

theorem yf_deriv (y : ℝ) :
    HasDerivAt (fun z ↦ z*f z) (f y*(1+y*PGWLayer.bulkScore y)) y := by
  convert (hasDerivAt_id y).mul (f_deriv y) using 1
  · rfl
  · simp; ring

theorem tf_deriv (y : ℝ) :
    HasDerivAt (fun z ↦ -exp z/2*f z) (f y*PGWLayer.shapeScore y) y := by
  convert ((hasDerivAt_exp y).neg.div_const 2).mul (f_deriv y) using 1
  simp [PGWLayer.bulkScore, PGWLayer.shapeScore]
  ring

theorem f_left (y : ℝ) : f y≤exp y := by
  unfold f
  exact exp_le_exp.mpr (by linarith [add_one_le_exp (exp y)])

theorem f_right {y : ℝ} (hy : 0≤y) : f y≤exp (20-3*y) := by
  unfold f
  apply exp_le_exp.mpr
  have ht := exp_pos y
  have h := quadratic_le_exp_of_nonneg ht.le
  have hy' : y≤exp y := by linarith [add_one_le_exp y]
  nlinarith only [h,hy',sq_nonneg (exp y-5)]

theorem weighted_tails (g : ℝ→ℝ) (hg : ∀ y, |g y|≤1+|y|+exp y) :
    Tendsto (fun y ↦ g y*f y) atBot (𝓝 0) ∧
    Tendsto (fun y ↦ g y*f y) atTop (𝓝 0) := by
  have hbound (y : ℝ) : 0≤f y := (exp_pos _).le
  constructor
  · apply tendsto_zero_iff_norm_tendsto_zero.mpr
    simp only [Real.norm_eq_abs]
    have hlim : Tendsto (fun y : ℝ ↦ (2+|y|)*exp y) atBot (𝓝 0) := by
      have H := tendsto_pow_mul_exp_neg_atTop_nhds_zero 1
      have H' := H.comp tendsto_neg_atBot_atTop
      have H'' : Tendsto (fun y : ℝ ↦ |y| * exp y) atBot (𝓝 0) := by
        refine H'.congr' ?_
        filter_upwards [eventually_le_atBot (0:ℝ)] with y hy
        simp [abs_of_nonpos hy]
      simpa [add_mul] using (tendsto_exp_atBot.const_mul 2).add H''
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
      (Eventually.of_forall fun _ ↦ abs_nonneg _)
    filter_upwards [eventually_le_atBot (0:ℝ)] with y hy
    rw [abs_mul,abs_of_nonneg (hbound y)]
    apply (mul_le_mul (hg y) (f_left y) (hbound y) (by positivity)).trans
    apply mul_le_mul_of_nonneg_right _ (exp_pos y).le
    linarith [exp_le_one_iff.mpr hy]
  · apply tendsto_zero_iff_norm_tendsto_zero.mpr
    simp only [Real.norm_eq_abs]
    have hlim : Tendsto (fun y : ℝ ↦ 3*exp 20*exp (-2*y)) atTop (𝓝 0) := by
      have H := tendsto_exp_atBot.comp (tendsto_id.const_mul_atTop_of_neg (by norm_num : (-2:ℝ)<0))
      simpa using H.const_mul (3*exp 20)
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
      (Eventually.of_forall fun _ ↦ abs_nonneg _)
    filter_upwards [eventually_ge_atTop (0:ℝ)] with y hy
    rw [abs_mul,abs_of_nonneg (hbound y)]
    have hb : 1+|y|+exp y≤3*exp y := by
      rw [abs_of_nonneg hy]
      linarith [add_one_le_exp y,one_le_exp_iff.mpr hy]
    calc
      _ ≤ (3*exp y)*exp (20-3*y) := mul_le_mul ((hg y).trans hb) (f_right hy) (hbound y) (by positivity)
      _ = _ := by
        rw [mul_assoc,← exp_add,show y+(20-3*y)=20+(-2*y) by ring,exp_add]
        ring

theorem integrate_score (g : ℝ→ℝ) (hg : ∀ y, |g y|≤1+|y|+exp y)
    (S : ℝ→ℝ) (hm : Measurable S) (hi : Integrable S (law (1,1,0)))
    (hd : ∀ y, HasDerivAt (fun z ↦ g z*f z) (f y*S y) y) :
    (∫ y,S y ∂law (1,1,0))=0 := by
  have hdens : law (1,1,0)=volume.withDensity (fun y ↦ ENNReal.ofReal (f y)) := by
    unfold law
    simp_rw [standard_log, f]
  have hfm : Measurable f := by unfold f; fun_prop
  have hfpos (y : ℝ) : 0≤f y := (exp_pos _).le
  rw [hdens,integrable_withDensity_iff_integrable_smul' hfm.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hi
  simp only [ENNReal.toReal_ofReal (hfpos _),smul_eq_mul] at hi
  rw [hdens,integral_withDensity_eq_integral_toReal_smul hfm.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (hfpos _),smul_eq_mul]
  obtain ⟨hb,ht⟩ := weighted_tails g hg
  rw [integral_of_hasDerivAt_of_tendsto hd hi hb ht,sub_self]

/-- All three true score coordinates in the standardized Gompertz face
are centered. The b-score has an additional constant 1. -/
theorem score_centered :
    (∫ y,PGWLayer.bulkScore y ∂law (1,1,0))=0 ∧
    (∫ y,(1+y*PGWLayer.bulkScore y) ∂law (1,1,0))=0 ∧
    (∫ y,PGWLayer.shapeScore y ∂law (1,1,0))=0 := by
  have hp : (1,1,0)∈UnivariateML.PGWEnvelope.chartDomain := by
    change 0<(1:ℝ) ∧ 0<(1:ℝ) ∧ 0≤(0:ℝ); norm_num
  letI := law_probability hp
  obtain ⟨hB,hY,hS⟩ := standard_scores_memLp
  refine ⟨integrate_score (fun _ ↦ 1) (fun y ↦ by simp; linarith [abs_nonneg y, exp_pos y]) _ (by unfold PGWLayer.bulkScore; fun_prop)
      (hB.integrable (by norm_num)) (fun y ↦ by simpa using f_deriv y), ?_, ?_⟩
  · exact integrate_score id (fun y ↦ by dsimp; linarith [exp_pos y]) _ (by unfold PGWLayer.bulkScore; fun_prop)
      ((integrable_const 1).add (hY.integrable (by norm_num))) yf_deriv
  · exact integrate_score (fun y ↦ -exp y/2) (fun y ↦ by
      rw [abs_div,abs_neg,abs_of_pos (exp_pos y),abs_of_pos (by norm_num : (0:ℝ)<2)]
      linarith [exp_pos y,abs_nonneg y]) _ (by unfold PGWLayer.shapeScore; fun_prop)
      (hS.integrable (by norm_num)) tf_deriv

#print axioms score_centered
end Asymptotics.LeftPGWScore
