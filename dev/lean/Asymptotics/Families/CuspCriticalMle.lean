module

public import Asymptotics.Families.CuspCriticalLAN
import all Asymptotics.Families.CuspCriticalLAN
import all Asymptotics.Families.CuspFamilyExperiment
import all Asymptotics.Families.CuspCriticalRateTools
public import Asymptotics.Families.CuspRateTransfer

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal NNReal

namespace Asymptotics.Cusp

theorem critical_step_scaled_gauge (R : ℝ) (hR : 0<R) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*criticalGauge (R*criticalStep n)) atTop (𝓝 (R^2/2)) := by
  have H₁ : Tendsto (fun n : ℕ ↦ (n:ℝ)*(criticalStep n)^2) atTop (𝓝 0) := by
    have H := (tendsto_log_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop
    apply H.congr'
    filter_upwards [eventually_ge_atTop (2:ℕ)] with n hn
    have hn' : (1:ℝ)<n := by exact_mod_cast (show 1<n by omega)
    have hn0 : 0<(n:ℝ) := by linarith
    have hln := log_pos hn'
    simp only [Pi.inv_apply,Function.comp_apply,criticalStep,Endpoint.criticalRate,inv_pow,sq_sqrt (mul_nonneg hn0.le hln.le)]
    field_simp [hn0.ne',hln.ne']
  have H := (criticalStep_normalization.add (H₁.const_mul (1-log R))).const_mul (R^2)
  simp only [mul_zero,add_zero] at H
  rw [show R^2*(1/2)=R^2/2 by ring] at H
  apply H.congr'
  filter_upwards [eventually_ge_atTop (2:ℕ)] with n hn
  have hn' : (1:ℝ)<n := by exact_mod_cast (show 1<n by omega)
  have hn0 : 0<(n:ℝ) := by linarith
  have hln := log_pos hn'
  have hs : 0<criticalStep n := inv_pos.mpr (sqrt_pos_of_pos (mul_pos hn0 hln))
  unfold criticalGauge
  rw [log_mul hR.ne' hs.ne',log_div one_ne_zero hs.ne',log_one,zero_sub]
  ring

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

/-- Uniform quadratic approximation of the critical-cusp contrast and
the Gaussian limit of its centered unit contrast, from LAN hypotheses
stated directly in the scalar criterion. -/
theorem critical_uniform_and_score {θ A K J : ℝ} (hA : 0<A) (hK : 0<K) (hJ : 0<J)
    (sample : IIDSample P ν) (ℓ : X→ℝ→ℝ)
    (hm : ∀ t,Measurable (fun x ↦ ℓ x t))
    (hobs : ∀ x,Continuous (fun t ↦ ℓ x t))
    (habs : ∀ s t x, |ℓ x s-ℓ x t|≤A*sqrt |s-t|)
    (hnorm : ∀ t,(∫ x,exp (ℓ x t-ℓ x θ) ∂ν)=1)
    (hinc : ∀ s t, |s-t|≤1 →
      (∫ x,(ℓ x s-ℓ x t)^2 ∂ν)≤K*criticalGauge |s-t|)
    (hlim : ∀ s t, Tendsto (fun h : ℝ ↦
      (∫ x,(ℓ x (θ+h*s)-ℓ x (θ+h*t))^2 ∂ν)/(h^2*log (1/h))) (𝓝[>] 0) (𝓝 (2*J*(s-t)^2))) :
    let D (n : ℕ) (t : ℝ) (x : X) := ℓ x (θ+criticalStep n*t)-ℓ x θ
    (∀ R>0, ∀ ε>0,Tendsto (fun n ↦ P {w | ∃ t : ℝ,|t|≤R ∧ ε ≤ |(∑ i ∈ Finset.range n,D n t (sample.obs i w))-
      (t*centeredUnitContrast sample D n w-J*t^2/2)|}) atTop (𝓝 0)) ∧
    TendstoInDistribution (centeredUnitContrast sample D) atTop id (fun _ ↦ P) (gaussianReal 0 J.toNNReal) := by
  let D (n : ℕ) (t : ℝ) (x : X) := ℓ x (θ+criticalStep n*t)-ℓ x θ
  let L (n : ℕ) (w : Ω) (t : ℝ) := ∑ i ∈ Finset.range n,D n t (sample.obs i w)
  let z := centeredUnitContrast sample D
  have hD0 (n : ℕ) (x : X) : D n 0 x=0 := by simp [D]
  have hDm (n : ℕ) (t : ℝ) : Measurable (D n t) := (hm _).sub (hm _)
  have h2 (n : ℕ) (t : ℝ) : MemLp (D n t) 2 ν := by
    apply MemLp.of_bound (hDm n t).aestronglyMeasurable (A*sqrt |criticalStep n*t|)
    exact ae_of_all _ fun x ↦ by
      have h := habs (θ+criticalStep n*t) θ x
      simpa [D,Real.norm_eq_abs,add_sub_cancel_left] using h
  have hcont (n : ℕ) (x : X) : Continuous (fun t ↦ D n t x) :=
    ((hobs x).comp (continuous_const.add (continuous_const.mul continuous_id))).sub continuous_const
  have hDn (n : ℕ) (t : ℝ) : (∫ x,exp (D n t x) ∂ν)=1 := hnorm _
  have hmean (n : ℕ) : Continuous (fun t ↦ ∫ x,D n t x ∂ν) := by
    let F := fun t ↦ ∫ x,D n t x ∂ν
    have hB (s t : ℝ) : |F s-F t|≤A*sqrt |criticalStep n*(s-t)| := by
      unfold F
      rw [← integral_sub ((h2 n s).integrable (by norm_num)) ((h2 n t).integrable (by norm_num))]
      refine abs_integral_le_integral_abs.trans ?_
      have hI := ((h2 n s).integrable (by norm_num)).sub ((h2 n t).integrable (by norm_num))
      calc
        _ ≤ ∫ x,A*sqrt |criticalStep n*(s-t)| ∂ν := integral_mono hI.abs (integrable_const _) (fun x ↦ by
          have h := habs (θ+criticalStep n*s) (θ+criticalStep n*t) x
          rw [show θ+criticalStep n*s-(θ+criticalStep n*t)=criticalStep n*(s-t) by ring] at h
          simp only [D,Pi.sub_apply]
          rw [show ℓ x (θ+criticalStep n*s)-ℓ x θ-(ℓ x (θ+criticalStep n*t)-ℓ x θ)=
              ℓ x (θ+criticalStep n*s)-ℓ x (θ+criticalStep n*t) by ring]
          exact h)
        _ = _ := by simp
    apply continuous_iff_continuousAt.mpr
    intro t
    apply Metric.continuousAt_iff.mpr
    intro e he
    have hc : Continuous (fun s : ℝ ↦ A*sqrt |criticalStep n*(s-t)|) := by fun_prop
    have ht : Tendsto (fun s : ℝ ↦ A*sqrt |criticalStep n*(s-t)|) (𝓝 t) (𝓝 0) := by
      simpa using (hc.continuousAt (x:=t)).tendsto
    obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp (ht.eventually (Iio_mem_nhds he))
    exact ⟨r,hr,fun s hs ↦ by rw [Real.dist_eq]; exact (hB s t).trans_lt (hball hs)⟩
  have hStep : Tendsto criticalStep atTop (𝓝 0) := criticalStep_tendsto.mono_right nhdsWithin_le_nhds
  have hPos : ∀ᶠ n in atTop, 0<criticalStep n ∧ 0<log (1/criticalStep n) := by
    filter_upwards [Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop 1)] with n hn
    exact ⟨inv_pos.mpr (by linarith),by rw [criticalStep,one_div,inv_inv]; exact log_pos hn⟩
  have hlim' (s t : ℝ) : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,(D n s x-D n t x)^2 ∂ν)
        atTop (𝓝 (J*(s-t)^2)) := by
    have H := ((hlim s t).comp criticalStep_tendsto).mul criticalStep_normalization
    have he : (2*J*(s-t)^2)*(1/2)=J*(s-t)^2 := by ring
    rw [he] at H
    apply H.congr'
    filter_upwards [hPos] with n hn
    dsimp only [Function.comp_apply,D]
    have he (x : X) : ℓ x (θ+criticalStep n*s)-ℓ x θ-
        (ℓ x (θ+criticalStep n*t)-ℓ x θ)=ℓ x (θ+criticalStep n*s)-ℓ x (θ+criticalStep n*t) := by ring
    simp_rw [he]
    let U := ∫ x,(ℓ x (θ+criticalStep n*s)-ℓ x (θ+criticalStep n*t))^2 ∂ν
    let T := (criticalStep n)^2*log (1/criticalStep n)
    have hT : T≠0 := mul_ne_zero (pow_ne_zero 2 hn.1.ne') hn.2.ne'
    change U/T*((n:ℝ)*(criticalStep n)^2*log (1/criticalStep n)) = (n:ℝ)*U
    rw [mul_assoc (n:ℝ)]
    calc
      _ = (n:ℝ)*(U/T*T) := by unfold T; ring
      _ = _ := by rw [div_mul_cancel₀ _ hT]
  have hU : ∀ R>0, ∀ ε>0,Tendsto (fun n ↦ P {w | ∃ t : ℝ,|t|≤R ∧ ε≤|L n w t-(t*z n w-J*t^2/2)|}) atTop (𝓝 0) := by
    intro R hR ε hε
    let M : ℝ≥0 := ⟨4*K*(R^2/2+1),by positivity⟩
    have hRadius : Tendsto (fun n : ℕ ↦ R*criticalStep n) atTop (𝓝 0) := by simpa using hStep.const_mul R
    have hmod : ∀ᶠ n : ℕ in atTop, ∀ s t : Metric.closedBall (0:ℝ) 1,
        (n:ℝ)*∫ x,(D n (R*(s:ℝ)) x-D n (R*(t:ℝ)) x)^2 ∂ν≤(M:ℝ)*dist s t^(3/2:ℝ) := by
      filter_upwards [hPos,hRadius.eventually (Iio_mem_nhds (by norm_num : (0:ℝ)<1/2)),
        (critical_step_scaled_gauge R hR).eventually (Iio_mem_nhds (show R^2/2<R^2/2+1 by linarith))] with n hp hr hg s t
      have hrad : 0<R*criticalStep n := mul_pos hR hp.1
      have hdist : |(s:ℝ)-(t:ℝ)|≤2 := by
        have hs : |(s:ℝ)|≤1 := by
          have h : dist (s:ℝ) 0≤1 := s.property
          rwa [Real.dist_eq,sub_zero] at h
        have ht : |(t:ℝ)|≤1 := by
          have h : dist (t:ℝ) 0≤1 := t.property
          rwa [Real.dist_eq,sub_zero] at h
        exact (abs_sub _ _).trans (by linarith)
      have hd : |θ+criticalStep n*(R*(s:ℝ))-(θ+criticalStep n*(R*(t:ℝ)))|=
          (R*criticalStep n)*|(s:ℝ)-(t:ℝ)| := by
        rw [show θ+criticalStep n*(R*(s:ℝ))-(θ+criticalStep n*(R*(t:ℝ)))=
          (R*criticalStep n)*((s:ℝ)-(t:ℝ)) by ring,abs_mul,abs_of_pos hrad]
      by_cases hs : s=t
      · simp [hs]
      have hs' : 0 < |(s:ℝ)-(t:ℝ)| := abs_pos.mpr (sub_ne_zero.mpr (Subtype.coe_ne_coe.mpr hs))
      have hh := hinc _ _ (show |θ+criticalStep n*(R*(s:ℝ))-(θ+criticalStep n*(R*(t:ℝ)))|≤1 from by
        rw [hd]; nlinarith [mul_le_mul_of_nonneg_left hdist hrad.le])
      rw [hd] at hh
      have hb := criticalGauge_shell_bound hrad (by linarith) hs' hdist
      have hD (x : X) : D n (R*(s:ℝ)) x-D n (R*(t:ℝ)) x =
          ℓ x (θ+criticalStep n*(R*(s:ℝ)))-ℓ x (θ+criticalStep n*(R*(t:ℝ))) := by unfold D; ring
      simp_rw [hD]
      calc
        _ ≤ (n:ℝ)*(K*criticalGauge ((R*criticalStep n)*|(s:ℝ)-(t:ℝ)|)) :=
          mul_le_mul_of_nonneg_left hh (Nat.cast_nonneg n)
        _ ≤ (n:ℝ)*(K*(4*criticalGauge (R*criticalStep n)*|(s:ℝ)-(t:ℝ)|^(3/2:ℝ))) :=
          mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left hb hK.le) (Nat.cast_nonneg n)
        _ = 4*K*((n:ℝ)*criticalGauge (R*criticalStep n))*dist s t^(3/2:ℝ) := by
          change _=4*K*_*(dist (s:ℝ) (t:ℝ))^(3/2:ℝ)
          rw [Real.dist_eq]
          ring
        _ ≤ _ := by
          apply mul_le_mul_of_nonneg_right _ (rpow_nonneg dist_nonneg _)
          change 4*K*((n:ℝ)*criticalGauge (R*criticalStep n))≤4*K*(R^2/2+1)
          exact mul_le_mul_of_nonneg_left hg.le (by positivity)
    have hsmall : ∀ ε>0,∀ᶠ n in atTop,∀ t : Metric.closedBall (0:ℝ) 1,∀ x,|D n (R*(t:ℝ)) x|<ε := by
      intro ε hε
      have H : Tendsto (fun n : ℕ ↦ A*sqrt (R*criticalStep n)) atTop (𝓝 0) := by
        simpa using (continuous_sqrt.continuousAt.tendsto.comp hRadius).const_mul A
      filter_upwards [hPos,H.eventually (Iio_mem_nhds hε)] with n hn hB t x
      have ht : |(t:ℝ)|≤1 := by
        have h : dist (t:ℝ) 0≤1 := t.property
        rwa [Real.dist_eq,sub_zero] at h
      have h := habs (θ+criticalStep n*(R*(t:ℝ))) θ x
      rw [add_sub_cancel_left,abs_mul,abs_of_pos hn.1,abs_mul,abs_of_pos hR] at h
      refine h.trans_lt ?_
      apply lt_of_le_of_lt (mul_le_mul_of_nonneg_left (sqrt_le_sqrt ?_) hA.le) hB
      nlinarith [mul_le_mul_of_nonneg_left ht (mul_nonneg hn.1.le hR.le)]
    exact critical_LAN_uniform sample D hDm h2 hD0 hcont hmean hJ hlim' hDn R hR M hmod hsmall ε hε
  have hvar : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,(D n 1 x)^2 ∂ν) atTop (𝓝 J) := by
    simpa [hD0] using hlim' 1 0
  let B (n : ℕ) := A*sqrt |criticalStep n|
  have hB : Tendsto B atTop (𝓝 0) := by simpa [B] using (continuous_sqrt.continuousAt.tendsto.comp hStep.abs).const_mul A
  have hb (n : ℕ) (x : X) : |D n 1 x|≤B n := by simpa [D,B,add_sub_cancel_left] using habs (θ+criticalStep n*1) θ x
  have hLLR := local_contrast_gaussian hJ sample (fun n ↦ D n 1) (fun n ↦ hDm n 1) (fun n ↦ h2 n 1)
    hvar B hB (Eventually.of_forall hb) (Eventually.of_forall fun n ↦ hDn n 1)
  have hU1 : TendstoInDistribution (fun n w ↦ L n w 1+J/2) atTop id (fun _ ↦ P) (gaussianReal 0 J.toNNReal) := by
    have H := hLLR.continuous_comp (g:=fun v : ℝ ↦ v+J/2) (continuous_id.add continuous_const)
    exact H.congr (fun n ↦ ae_of_all _ fun _ ↦ rfl) (ae_of_all _ fun v ↦ by simp)
  have hZerr : TendstoInMeasure P (fun n w ↦ z n w-(L n w 1+J/2)) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_dist]
    intro ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hU 1 one_pos ε hε)
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw
    refine ⟨1,by norm_num,?_⟩
    change ε≤dist (z n w-(L n w 1+J/2)) 0 at hw
    rw [Real.dist_eq,sub_zero] at hw
    have he : L n w 1-(1*z n w-J*1^2/2)=-(z n w-(L n w 1+J/2)) := by ring
    rwa [he,abs_neg]
  have hZm (n : ℕ) : AEMeasurable (z n) P :=
    Finset.aemeasurable_fun_sum _ fun i _ ↦ ((hDm n 1).comp_aemeasurable (sample.law i).aemeasurable).sub_const _
  have hZ := limit_of_sub_tendstoInMeasure hU1 hZm hZerr
  exact ⟨hU,hZ⟩

/-- Critical-cusp LAN hypotheses stated directly in the actual scalar
criterion. The fast scale is sqrt(n log n); no fixed L² score or
stationarity hypothesis on the MLE is needed. -/
theorem critical_mle_linearization_from_contrasts {θ A K J : ℝ} (hA : 0<A) (hK : 0<K) (hJ : 0<J)
    (sample : IIDSample P ν) (ℓ : X→ℝ→ℝ) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample ℓ univ m)
    (htight : BoundedInProbability P (fun n w ↦ Endpoint.criticalRate n*(m.estimate n w-θ)))
    (hm : ∀ t,Measurable (fun x ↦ ℓ x t))
    (hobs : ∀ x,Continuous (fun t ↦ ℓ x t))
    (habs : ∀ s t x, |ℓ x s-ℓ x t|≤A*sqrt |s-t|)
    (hnorm : ∀ t,(∫ x,exp (ℓ x t-ℓ x θ) ∂ν)=1)
    (hinc : ∀ s t, |s-t|≤1 →
      (∫ x,(ℓ x s-ℓ x t)^2 ∂ν)≤K*criticalGauge |s-t|)
    (hlim : ∀ s t, Tendsto (fun h : ℝ ↦
      (∫ x,(ℓ x (θ+h*s)-ℓ x (θ+h*t))^2 ∂ν)/(h^2*log (1/h))) (𝓝[>] 0) (𝓝 (2*J*(s-t)^2))) :
    TendstoInMeasure P (fun n w ↦ Endpoint.criticalRate n*(m.estimate n w-θ) -
      centeredUnitContrast sample (fun n t x ↦ ℓ x (θ+criticalStep n*t)-ℓ x θ) n w/J)
      atTop (fun _ ↦ 0) := by
  obtain ⟨hU,hZ⟩ := critical_uniform_and_score hA hK hJ sample ℓ hm hobs habs hnorm hinc hlim
  let D (n : ℕ) (t : ℝ) (x : X) := ℓ x (θ+criticalStep n*t)-ℓ x θ
  let L (n : ℕ) (w : Ω) (t : ℝ) := ∑ i ∈ Finset.range n,D n t (sample.obs i w)
  let a (n : ℕ) (w : Ω) := Endpoint.criticalRate n*(m.estimate n w-θ)
  have hMa : Tendsto (fun n ↦ P {w | ¬∀ t : ℝ,L n w t≤L n w (a n w)}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop 0)] with n hn
    apply measure_mono
    intro w hw hfit
    apply hw
    intro t
    have H := hfit.2 (show θ+criticalStep n*t∈univ from mem_univ _)
    have he : θ+criticalStep n*a n w=m.estimate n w := by
      unfold a criticalStep
      field_simp [hn.ne']
      <;> ring
    unfold L D
    rw [he,Finset.sum_sub_distrib,Finset.sum_sub_distrib]
    exact sub_le_sub_right H _
  exact quadratic_argmax_linearization L a _ hJ htight (boundedInProbability_of_limit hZ) hMa hU

/-- The weak limit of the critical-cusp estimator. -/
theorem critical_mle_limit_from_contrasts {θ A K J : ℝ} (hA : 0<A) (hK : 0<K) (hJ : 0<J)
    (sample : IIDSample P ν) (ℓ : X→ℝ→ℝ) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample ℓ univ m)
    (htight : BoundedInProbability P (fun n w ↦ Endpoint.criticalRate n*(m.estimate n w-θ)))
    (hm : ∀ t,Measurable (fun x ↦ ℓ x t))
    (hobs : ∀ x,Continuous (fun t ↦ ℓ x t))
    (habs : ∀ s t x, |ℓ x s-ℓ x t|≤A*sqrt |s-t|)
    (hnorm : ∀ t,(∫ x,exp (ℓ x t-ℓ x θ) ∂ν)=1)
    (hinc : ∀ s t, |s-t|≤1 →
      (∫ x,(ℓ x s-ℓ x t)^2 ∂ν)≤K*criticalGauge |s-t|)
    (hlim : ∀ s t, Tendsto (fun h : ℝ ↦
      (∫ x,(ℓ x (θ+h*s)-ℓ x (θ+h*t))^2 ∂ν)/(h^2*log (1/h))) (𝓝[>] 0) (𝓝 (2*J*(s-t)^2))) :
    TendstoInDistribution (fun n w ↦ Endpoint.criticalRate n*(m.estimate n w-θ))
      atTop (fun z : ℝ ↦ z/J) (fun _ ↦ P) (gaussianReal 0 J.toNNReal) :=
  limit_of_sub_tendstoInMeasure
    ((critical_uniform_and_score hA hK hJ sample ℓ hm hobs habs hnorm hinc hlim).2.continuous_comp
      (g:=fun x : ℝ ↦ x/J) (continuous_id.div_const J))
    (fun n ↦ (((m.measurable_estimate n).sub_const θ).const_mul _).aemeasurable)
    (critical_mle_linearization_from_contrasts hA hK hJ sample ℓ m hmax htight hm hobs habs hnorm hinc hlim)

end Asymptotics.Cusp
end
