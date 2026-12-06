module

public import Asymptotics.Families.SupportTwoCritical
public import Asymptotics.Families.NSBetaCriticalFit
import all Asymptotics.Families.Beta
import all Asymptotics.Endpoint.TriangCharacteristic
import all Asymptotics.Edge.General

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.NSBetaTwoCriticalScores

open NSBetaMixedScores
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
local notation "r" => Endpoint.criticalRate

noncomputable def truth : V := WithLp.toLp 2 ![2,2]
noncomputable def leftScore (d : ℝ) := d⁻¹-3
noncomputable def rightScore (d : ℝ) := (1-d)⁻¹-3
noncomputable def coefficient := NSBetaEdge.coefficient 2 2/2

noncomputable def reflectSample (s : IIDSample P (betaMeasure 2 2)) : IIDSample P (betaMeasure 2 2) :=
  (NSBetaJoint.betaMeasure_reflect (a:=2) (b:=2) (by norm_num) (by norm_num)) ▸
    Threshold.mapSample s (fun x ↦ 1-x) (by fun_prop)

theorem reflectSample_obs (s : IIDSample P (betaMeasure 2 2)) (i : ℕ) (w : Ω) :
    (reflectSample s).obs i w=1-s.obs i w :=
  SupportEdge.transport_obs (NSBetaJoint.betaMeasure_reflect (a:=2) (b:=2) (by norm_num) (by norm_num)) _ i w

theorem left_integrable : Integrable leftScore (betaMeasure 2 2) := by
  let := isProbabilityMeasureBeta (by norm_num : (0:ℝ)<2) (by norm_num : (0:ℝ)<2)
  have h := NSBetaEdge.edge (by norm_num : (0:ℝ)<2) (by norm_num : (0:ℝ)<2)
  have hi := Edge.inverse_moment_integrable h.1 h.2 1 (by norm_num)
  change Integrable (fun d : ℝ ↦ d⁻¹-3) _
  exact (show Integrable (fun d : ℝ ↦ d⁻¹) (betaMeasure 2 2) from by simpa using hi).sub
    (integrable_const (3:ℝ))

theorem right_integrable : Integrable rightScore (betaMeasure 2 2) := by
  have H := left_integrable
  rw [← NSBetaJoint.betaMeasure_reflect (by norm_num : (0:ℝ)<2) (by norm_num : (0:ℝ)<2),
    integrable_map_measure (by unfold leftScore; fun_prop) (by fun_prop : Measurable (fun x : ℝ ↦ 1-x)).aemeasurable] at H
  exact H

theorem cross_integrable : Integrable (fun d ↦ |leftScore d| * |rightScore d|) (betaMeasure 2 2) := by
  let := isProbabilityMeasureBeta (by norm_num : (0:ℝ)<2) (by norm_num : (0:ℝ)<2)
  have h1 : Integrable (fun d : ℝ ↦ d⁻¹) (betaMeasure 2 2) := by
    convert left_integrable.add (integrable_const (3:ℝ)) using 1
    funext x; simp [leftScore,Pi.add_apply]
  have h2 : Integrable (fun d : ℝ ↦ (1-d)⁻¹) (betaMeasure 2 2) := by
    convert right_integrable.add (integrable_const (3:ℝ)) using 1
    funext x; simp [rightScore,Pi.add_apply]
  have H : Integrable (fun d : ℝ ↦ d⁻¹*(1-d)⁻¹) (betaMeasure 2 2) := by
    apply (h1.add h2).congr
    filter_upwards [Beta.beta_ae_interior 2 2] with x hx
    change x⁻¹+(1-x)⁻¹=x⁻¹*(1-x)⁻¹
    field_simp [hx.1.ne',(sub_pos.mpr hx.2).ne']
    ring
  have H' : Integrable (fun d ↦ leftScore d*rightScore d) (betaMeasure 2 2) := by
    apply (((H.sub (h1.const_mul 3)).sub (h2.const_mul 3)).add (integrable_const (9:ℝ))).congr
    exact ae_of_all _ fun x ↦ by unfold leftScore rightScore; simp only [Pi.add_apply,Pi.sub_apply]; ring
  simpa only [abs_mul] using H'.abs

theorem inner_reflect (d : ℝ) (v : V) :
    ⟪Beta.score truth (1-d),v⟫=⟪Beta.score truth d,WithLp.toLp 2 ![v 1,v 0]⟫ := by
  have h := NSBetaJoint.betaMeasure_reflect (a:=2) (b:=2) (by norm_num) (by norm_num)
  have he : (∫ x,log x ∂betaMeasure 2 2)=(∫ x,log (1-x) ∂betaMeasure 2 2) := by
    calc
      _ = ∫ x,log x ∂(betaMeasure 2 2).map (fun x : ℝ ↦ 1-x) := by rw [h]
      _ = _ := integral_map (by fun_prop : AEMeasurable (fun x : ℝ ↦ 1-x) (betaMeasure 2 2)) measurable_log.aestronglyMeasurable
  simp [Beta.score,truth,PiLp.inner_apply,Fin.sum_univ_two,he]
  ring

theorem right_cross_integrable (v : V) :
    Integrable (fun d ↦ |rightScore d| * |⟪Beta.score truth d,v⟫|) (betaMeasure 2 2) := by
  let w : V := WithLp.toLp 2 ![v 1,v 0]
  have H := NSBetaMixedScores.cross_integrable (p:=truth)
    (by change (1:ℝ)<2; norm_num) (by change (0:ℝ)<2; norm_num) w
  have h : Integrable (fun d ↦ |leftScore d| * |⟪Beta.score truth d,w⟫|) (betaMeasure 2 2) := by
    change Integrable (fun d ↦ |d⁻¹-3| * |⟪Beta.score truth d,w⟫|) _
    convert H using 1
    · funext d
      change _ = |d⁻¹-((2:ℝ)+2-1)/(2-1)| * |⟪Beta.score truth d,w⟫|
      norm_num
    · rfl
  have hm : Measurable (fun d ↦ |leftScore d| * |⟪Beta.score truth d,w⟫|) := by
    have hscore := Beta.measurable_score truth
    unfold leftScore
    fun_prop
  rw [← NSBetaJoint.betaMeasure_reflect (by norm_num : (0:ℝ)<2) (by norm_num : (0:ℝ)<2),
    integrable_map_measure hm.aestronglyMeasurable (by fun_prop : Measurable (fun x : ℝ ↦ 1-x)).aemeasurable] at h
  apply h.congr
  exact ae_of_all _ fun d ↦ by
    change |leftScore (1-d)| * |⟪Beta.score truth (1-d),w⟫|=_
    rw [inner_reflect]
    rfl

theorem left_limit (s : IIDSample P (betaMeasure 2 2)) :
    TendstoInDistribution (Endpoint.Triang.rowSum s leftScore (fun n ↦ (r n)⁻¹))
      atTop id (fun _ ↦ P) (gaussianReal 0 coefficient.toNNReal) := by
  let := isProbabilityMeasureBeta (by norm_num : (0:ℝ)<2) (by norm_num : (0:ℝ)<2)
  have he := NSBetaEdge.edge (by norm_num : (0:ℝ)<2) (by norm_num : (0:ℝ)<2)
  have H := Edge.Gaussian.critical_truth_clt he.1 he.2 s
  apply H.congr _ (ae_of_all _ fun _ ↦ rfl)
  intro n
  apply ae_of_all
  intro w
  change Edge.score (betaMeasure 2 2) 2 (r n) n (fun i ↦ s.obs i w) 0=
    Endpoint.Triang.rowSum s leftScore (fun n ↦ (r n)⁻¹) n w
  have hmean := NSBetaEdge.inverse_mean (a:=2) (b:=2) (by norm_num) (by norm_num)
  have hmean' : (∫ x,x⁻¹ ∂betaMeasure 2 2)=3 := by linarith
  unfold Edge.score Endpoint.Triang.rowSum leftScore
  rw [hmean']
  simp only [show (2:ℝ)-1=1 by norm_num,one_mul,add_zero,mul_inv,Finset.sum_sub_distrib,
    Finset.sum_const,Finset.card_range,nsmul_eq_mul,← Finset.mul_sum]
  ring

theorem right_limit (s : IIDSample P (betaMeasure 2 2)) :
    TendstoInDistribution (Endpoint.Triang.rowSum s rightScore (fun n ↦ (r n)⁻¹))
      atTop id (fun _ ↦ P) (gaussianReal 0 coefficient.toNNReal) := by
  apply (left_limit (reflectSample s)).congr _ (ae_of_all _ fun _ ↦ rfl)
  intro n
  apply ae_of_all
  intro w
  unfold Endpoint.Triang.rowSum
  simp_rw [reflectSample_obs]
  rfl

/-- The two critical endpoint scores and the arbitrary held/free beta
shape block have three independent Gaussian limits. -/
theorem joint_limit (s : IIDSample P (betaMeasure 2 2)) (e : Fin k ↪ Fin 2) :
    TendstoInDistribution (fun n w ↦
      (Endpoint.Triang.rowSum s leftScore (fun n ↦ (r n)⁻¹) n w,
       Endpoint.Triang.rowSum s rightScore (fun n ↦ (r n)⁻¹) n w,
       normalizedScore s (influence truth e) n w)) atTop id (fun _ ↦ P)
      ((gaussianReal 0 coefficient.toNNReal).prod ((gaussianReal 0 coefficient.toNNReal).prod
        (multivariateGaussian 0 (freeInfo truth e)⁻¹))) := by
  let := isProbabilityMeasureBeta (by norm_num : (0:ℝ)<2) (by norm_num : (0:ℝ)<2)
  let : IsProbabilityMeasure (betaMeasure (truth 0) (truth 1)) := by change IsProbabilityMeasure (betaMeasure 2 2); infer_instance
  have ha : 0<truth 0 := by change (0:ℝ)<2; norm_num
  have hb : 0<truth 1 := by change (0:ℝ)<2; norm_num
  have hcross (v : F) :
      Integrable (fun d ↦ |leftScore d| * |⟪influence truth e d,v⟫|) (betaMeasure 2 2) ∧
      Integrable (fun d ↦ |rightScore d| * |⟪influence truth e d,v⟫|) (betaMeasure 2 2) := by
    let A := Held.includeCoordinates e
    let B := op (freeInfo truth e)⁻¹
    have he (d : ℝ) : ⟪influence truth e d,v⟫=⟪Beta.score truth d,A (B.adjoint v)⟫ := by
      unfold influence freeScore
      rw [← ContinuousLinearMap.adjoint_inner_right,ContinuousLinearMap.adjoint_inner_left]
    constructor
    · simp_rw [he]
      have H := NSBetaMixedScores.cross_integrable (p:=truth) (by change (1:ℝ)<2; norm_num) hb (A (B.adjoint v))
      convert H using 1
      · funext d
        change |d⁻¹-3| * _=|d⁻¹-((2:ℝ)+2-1)/(2-1)| * _
        norm_num
      · rfl
    · simp_rw [he]
      exact right_cross_integrable (A (B.adjoint v))
  have hr : Tendsto (fun n : ℕ ↦ (n:ℝ)*(|(r n)⁻¹| * |(sqrt (n:ℝ))⁻¹|)) atTop (𝓝 0) := by
    apply Endpoint.GPDJoint.critical_sqrt_ratio.congr'
    filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
    have hn' : (1:ℝ)<n := by exact_mod_cast hn
    have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (by linarith)
    have hR : 0<r n := sqrt_pos.mpr (mul_pos (by linarith) (log_pos hn'))
    rw [abs_of_pos (inv_pos.mpr hs),abs_of_pos (inv_pos.mpr hR)]
    field_simp [hs.ne',hR.ne']
    nlinarith [sq_sqrt (show 0≤(n:ℝ) by positivity)]
  have hr2 : Tendsto (fun n : ℕ ↦ (n:ℝ)*(|(r n)⁻¹| * |(r n)⁻¹|)) atTop (𝓝 0) := by
    apply NSBetaEdge.critical_negligible.congr'
    exact Eventually.of_forall fun n ↦ by dsimp only; rw [← pow_two,sq_abs,inv_pow,div_eq_mul_inv]
  exact SupportTwoCritical.joint_rows s (by unfold leftScore; fun_prop) (by unfold rightScore; fun_prop)
    (influence_measurable ha hb s e) left_integrable right_integrable
    ((influence_memLp ha hb s e).integrable (by norm_num)) cross_integrable
    (fun v ↦ (hcross v).1) (fun v ↦ (hcross v).2) _ _ hr2 hr hr
    (left_limit s) (right_limit s) (influence_clt ha hb s e)

end Asymptotics.NSBetaTwoCriticalScores
