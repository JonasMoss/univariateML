module
public import Asymptotics.Families.LeftHuberTailCount
public import Asymptotics.Families.HuberEndpointConsistency
import Mathlib.MeasureTheory.Integral.DominatedConvergence
import Mathlib.MeasureTheory.Integral.Gamma
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftHuberNormalMoments

noncomputable def bump (c z : ℝ) := (max (|z|-c) 0)^2/2
noncomputable def prof (c d : ℝ) (k : ℕ) (u : ℝ) :=
  u^(2*k)*exp (-u-(1-d)*u^2/(2*c^2))

theorem prof_integrable (c : ℝ) {d : ℝ} (hd : d≤1) (k : ℕ) :
    IntegrableOn (prof c d k) (Ioi 0) := by
  apply ((Burr.integrable_abs_pow_exp (2*k) (by norm_num : 0<(1:ℝ))).integrableOn
    (s:=Ioi (0:ℝ))).mono'
  · exact (show Continuous (prof c d k) by unfold prof; fun_prop).aestronglyMeasurable
  · filter_upwards [ae_restrict_mem measurableSet_Ioi] with u hu
    unfold prof
    rw [Real.norm_of_nonneg (mul_nonneg (by rw [pow_mul]; positivity : 0≤u^(2*k)) (exp_pos _).le),abs_of_pos hu,neg_one_mul]
    apply mul_le_mul_of_nonneg_left _ (by rw [pow_mul]; positivity)
    exact exp_le_exp.mpr (sub_le_self _ (div_nonneg (mul_nonneg (sub_nonneg.mpr hd) (sq_nonneg _)) (by positivity)))

theorem prof_limit {d : ℝ} (hd : d≤1) (k : ℕ) :
    Tendsto (fun c : ℝ ↦ ∫ u in Ioi (0:ℝ),prof c d k u) atTop (𝓝 ((2*k).factorial:ℝ)) := by
  have hi : IntegrableOn (fun u : ℝ ↦ u^(2*k)*exp (-u)) (Ioi 0) := by
    apply ((Burr.integrable_abs_pow_exp (2*k) (by norm_num : 0<(1:ℝ))).integrableOn
      (s:=Ioi (0:ℝ))).congr_fun _ measurableSet_Ioi
    intro u hu
    simp [abs_of_pos hu]
  have H := tendsto_integral_filter_of_dominated_convergence (μ:=volume.restrict (Ioi (0:ℝ)))
    (fun u : ℝ ↦ u^(2*k)*exp (-u))
    (Eventually.of_forall fun c ↦ (prof_integrable c hd k).aestronglyMeasurable)
    (Eventually.of_forall fun c ↦ ae_of_all _ fun u ↦ by
      -- Outside the positive half-line replace powers with an even power.
      unfold prof
      rw [Real.norm_of_nonneg (mul_nonneg (by rw [pow_mul]; positivity : 0≤u^(2*k)) (exp_pos _).le)]
      apply mul_le_mul_of_nonneg_left _ (by rw [pow_mul]; positivity)
      exact exp_le_exp.mpr (sub_le_self _ (div_nonneg (mul_nonneg (sub_nonneg.mpr hd) (sq_nonneg _)) (by positivity))))
    hi (f:=fun u : ℝ ↦ u^(2*k)*exp (-u)) (ae_of_all _ fun u ↦ by
      have H := ((tendsto_inv_atTop_zero (𝕜:=ℝ)).pow 2).const_mul ((1-d)*u^2/2)
      simp only [zero_pow (by omega : 2≠0),mul_zero] at H
      have H' : Tendsto (fun c : ℝ ↦ (1-d)*u^2/(2*c^2)) atTop (𝓝 0) := by
        apply H.congr
        intro c
        simp only [div_eq_mul_inv,inv_pow]
        ring
      simpa [prof,Function.comp_def] using
        (continuous_exp.continuousAt.tendsto.comp (H'.const_sub (-u))).const_mul (u^(2*k)))
  have hval : (∫ u in Ioi (0:ℝ),u^(2*k)*exp (-u))=((2*k).factorial:ℝ) := by
    have h := integral_rpow_mul_exp_neg_rpow (p:=1) (q:=((2*k:ℕ):ℝ)) (by norm_num) (by linarith [Nat.cast_nonneg (α:=ℝ) (2*k)])
    simp only [Real.rpow_natCast,Real.rpow_one,div_one,one_div,inv_one,one_mul] at h
    rw [Real.Gamma_nat_eq_factorial] at h
    exact h
  rwa [hval] at H

noncomputable def tail (c d : ℝ) (k : ℕ) (t : ℝ) :=
  (t^2/2)^k*exp (-(c+t)^2/2+d*t^2/2)

theorem tail_scaling {c : ℝ} (hc : 0<c) (d : ℝ) (k : ℕ) :
    (∫ t in Ioi (0:ℝ),tail c d k t)=
      exp (-c^2/2)/(2^k*c^(2*k+1))*(∫ u in Ioi (0:ℝ),prof c d k u) := by
  have h := integral_comp_mul_left_Ioi (prof c d k) 0 hc
  simp only [mul_zero,smul_eq_mul] at h
  have he (t : ℝ) : tail c d k t=exp (-c^2/2)/(2^k*c^(2*k))*prof c d k (c*t) := by
    unfold tail prof
    rw [div_pow,← pow_mul,mul_pow]
    -- separate the positive algebraic factor from the exponential
    rw [show (-(c+t)^2/2+d*t^2/2)=-c^2/2+(-c*t-(1-d)*(c*t)^2/(2*c^2)) by field_simp [hc.ne']; ring,exp_add]
    field_simp [hc.ne']
    <;> ring
  simp_rw [he,integral_const_mul,h,pow_succ]
  ring

theorem tail_moment_limit {d : ℝ} (hd : d≤1) (k : ℕ) :
    Tendsto (fun c : ℝ ↦ c^(2*k+1)*exp (c^2/2)*(∫ t in Ioi (0:ℝ),tail c d k t))
      atTop (𝓝 (((2*k).factorial:ℝ)/2^k)) := by
  apply ((prof_limit hd k).div_const (2^k)).congr'
  filter_upwards [eventually_gt_atTop (0:ℝ)] with c hc
  rw [tail_scaling hc]
  field_simp [hc.ne']
  rw [mul_assoc,← exp_add,show c^2/2+-(c^2/2)=0 by ring,exp_zero,mul_one]

noncomputable def weighted (c d : ℝ) (k : ℕ) (z : ℝ) :=
    exp (-z^2/2+d*bump c z)*bump c z^k

theorem weighted_integrable {c d : ℝ} (hc : 0<c) (hd : d≤1) {k : ℕ} (hk : 0<k) :
    Integrable (weighted c d k) := by
  apply ((Burr.integrable_abs_pow_exp (2*k) hc).const_mul (exp (c^2/2))).mono'
  · exact (show Continuous (weighted c d k) by unfold weighted bump; fun_prop).aestronglyMeasurable
  · apply ae_of_all
    intro z
    unfold weighted
    rw [Real.norm_of_nonneg (mul_nonneg (exp_pos _).le (pow_nonneg (by unfold bump; positivity) _))]
    by_cases hz : c≤|z|
    · have hg : bump c z=(|z|-c)^2/2 := by unfold bump; rw [max_eq_left (sub_nonneg.mpr hz)]
      have he : -z^2/2+d*bump c z≤c^2/2-c*|z| := by
        rw [hg,← sq_abs z]
        nlinarith [mul_nonneg (sub_nonneg.mpr hd) (sq_nonneg (|z|-c))]
      have hb : bump c z≤|z|^2 := by
        rw [hg]
        nlinarith [pow_le_pow_left₀ (sub_nonneg.mpr hz) (sub_le_self |z| hc.le) 2,sq_nonneg (|z|-c)]
      rw [show |z|^(2*k)=(|z|^2)^k by rw [pow_mul],mul_comm (exp (c^2/2)),mul_assoc,← exp_add]
      rw [mul_comm (exp (-z^2/2+d*bump c z))]
      exact mul_le_mul (pow_le_pow_left₀ (by unfold bump; positivity) hb k) (exp_le_exp.mpr (by linarith only [he])) (exp_pos _).le (by positivity)
    · have hg : bump c z=0 := by unfold bump; rw [max_eq_right (by linarith [not_le.mp hz])]; norm_num
      rw [hg,zero_pow hk.ne',mul_zero]
      positivity

theorem normal_moment_scaling {c d : ℝ} (hc : 0<c) (hd : d≤1) {k : ℕ} (hk : 0<k) :
    (∫ z,bump c z^k*exp (d*bump c z) ∂gaussianReal 0 1) =
      (2/sqrt (2*π))*(∫ t in Ioi (0:ℝ),tail c d k t) := by
  rw [integral_gaussianReal_eq_integral_smul (by norm_num)]
  have he (z : ℝ) : gaussianPDFReal 0 1 z • (bump c z^k*exp (d*bump c z)) =
      (1/sqrt (2*π))*weighted c d k z := by
    rw [smul_eq_mul]
    -- expose the standard normal PDF formula
    simp only [gaussianPDFReal, NNReal.coe_one, sub_zero, one_mul, div_one]
    unfold weighted
    rw [exp_add]
    ring
  simp_rw [he,integral_const_mul]
  have hi := weighted_integrable hc hd hk
  have hE (z : ℝ) : weighted c d k (-z)=weighted c d k z := by simp [weighted,bump]
  have hhalf := integral_add_compl (s:=Ioi (0:ℝ)) measurableSet_Ioi hi
  rw [compl_Ioi] at hhalf
  have hr := integral_comp_neg_Ioi 0 (weighted c d k)
  simp_rw [hE,neg_zero] at hr
  have hshift : (∫ z in Ioi (0:ℝ),weighted c d k z)=∫ t in Ioi (0:ℝ),tail c d k t := by
    rw [← integral_indicator measurableSet_Ioi]
    have H := (measurePreserving_add_right (volume : Measure ℝ) c).integral_comp
      (Homeomorph.addRight c).measurableEmbedding ((Ioi (0:ℝ)).indicator (weighted c d k))
    rw [← H]
    have he' (t : ℝ) : (Ioi (0:ℝ)).indicator (weighted c d k) (t+c) =
        (Ioi (0:ℝ)).indicator (tail c d k) t := by
      by_cases ht : 0<t
      · rw [indicator_of_mem (show t+c∈Ioi (0:ℝ) from add_pos ht hc),indicator_of_mem ht]
        have hb : bump c (t+c)=t^2/2 := by unfold bump; rw [abs_of_pos (by positivity),add_sub_cancel_right,max_eq_left ht.le]
        rw [weighted,hb,tail]
        ring_nf
      · rw [indicator_of_notMem (show t∉Ioi (0:ℝ) from ht)]
        by_cases htc : 0<t+c
        · rw [indicator_of_mem htc,weighted]
          have hb : bump c (t+c)=0 := by unfold bump; rw [abs_of_pos htc,add_sub_cancel_right,max_eq_right (le_of_not_gt ht)]; norm_num
          rw [hb,zero_pow hk.ne',mul_zero]
        · exact indicator_of_notMem htc _
    change (∫ t,(Ioi (0:ℝ)).indicator (weighted c d k) (t+c)) = _
    simp_rw [he']
    rw [integral_indicator measurableSet_Ioi]
  rw [← hhalf,← hr,hshift]
  ring

theorem normal_moment_limit {d : ℝ} (hd : d≤1) {k : ℕ} (hk : 0<k) :
    Tendsto (fun c : ℝ ↦ c^(2*k+1)*exp (c^2/2)*
      (∫ z,bump c z^k*exp (d*bump c z) ∂gaussianReal 0 1))
      atTop (𝓝 ((2/sqrt (2*π))*((2*k).factorial/2^k))) := by
  apply ((tail_moment_limit hd k).const_mul (2/sqrt (2*π))).congr'
  filter_upwards [eventually_gt_atTop (0:ℝ)] with c hc
  rw [normal_moment_scaling hc hd hk]
  ring

#print axioms normal_moment_limit
#print axioms tail_moment_limit
end Asymptotics.LeftHuberNormalMoments
