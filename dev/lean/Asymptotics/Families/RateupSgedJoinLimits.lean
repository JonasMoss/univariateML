module

public import Asymptotics.Families.RateupGlobalMLE
import all Asymptotics.Families.RateupSubcriticalArgmax
import all Asymptotics.Families.RateupGlobalWindows
import all Asymptotics.Families.RateupCompactCusp
public import Asymptotics.Families.RateupApproxArgmax
public import Asymptotics.Families.RateupSgedMixedContrast
public import Asymptotics.Families.CuspCriticalMle
import all Asymptotics.Families.RateupSgedMixedContrast
import all Asymptotics.Families.RateupSgedLinearization
import all Asymptotics.Families.CuspCriticalMle
import all Asymptotics.Families.CuspCriticalLAN
import all Asymptotics.Families.CuspFamilyExperiment
import all Asymptotics.Families.CuspCriticalRateTools
public import Asymptotics.Families.CuspRateTransfer

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal NNReal

namespace Asymptotics.RateupSgedJoinLimits
open Cusp

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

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

theorem quadratic_approx_linearization (L : ℕ→Ω→ℝ→ℝ) (a z : ℕ→Ω→ℝ)
    {J : ℝ} (hJ : 0<J)
    (ha : BoundedInProbability P a) (hz : BoundedInProbability P z)
    (hmax : ∀ R>0,∀ ε>0,Tendsto (fun n ↦ P {w | |a n w|≤R ∧ ∃ t : ℝ, |t|≤R ∧ L n w (a n w)+ε<L n w t}) atTop (𝓝 0))
    (huniform : ∀ R>0, ∀ ε>0, Tendsto (fun n ↦ P {w |
       ∃ t : ℝ, |t|≤R ∧ ε ≤ |L n w t-(t*z n w-J*t^2/2)|}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n w ↦ a n w-z n w/J) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  refine tendsto_order.2 ⟨fun u hu ↦ Eventually.of_forall fun _ ↦ hu.trans_le bot_le,?_⟩
  intro η hη
  let η' := min 1 η/4
  have hη' : 0<η' := ENNReal.div_pos (lt_min (by norm_num) hη).ne' (by norm_num)
  obtain ⟨A,hA,hAt⟩ := ha η' hη'
  obtain ⟨B,hB,hBt⟩ := hz η' hη'
  let R := max 1 (max A (B/J))
  have hR : 0<R := zero_lt_one.trans_le (le_max_left _ _)
  let δ := J*ε^2/12
  have hδ : 0<δ := by dsimp [δ]; positivity
  filter_upwards [hAt,hBt,(hmax R hR δ hδ).eventually (Iio_mem_nhds hη'),
    (huniform R hR δ hδ).eventually (Iio_mem_nhds hη')] with n hAn hBn hMn hUn
  let AF : Set Ω := {w | A<‖a n w‖}
  let BF : Set Ω := {w | B<‖z n w‖}
  let MF : Set Ω := {w | |a n w|≤R ∧ ∃ t : ℝ, |t|≤R ∧ L n w (a n w)+δ<L n w t}
  let UF : Set Ω := {w | ∃ t : ℝ,|t|≤R ∧ δ ≤ |L n w t-(t*z n w-J*t^2/2)|}
  have hsub : {w | ε≤dist (a n w-z n w/J) 0} ⊆ ((AF∪BF)∪MF)∪UF := by
    intro w hw
    by_contra h
    simp only [mem_union,not_or] at h
    have h1 : |a n w|≤A := by simpa [AF,Real.norm_eq_abs,not_lt] using h.1.1.1
    have h2 : |z n w|≤B := by simpa [BF,Real.norm_eq_abs,not_lt] using h.1.1.2
    have h4 : ∀ t : ℝ,|t|≤R → |L n w t-(t*z n w-J*t^2/2)|<δ := by
      intro t ht
      exact lt_of_not_ge (fun ht' ↦ h.2 ⟨t,ht,ht'⟩)
    have ha' : |a n w|≤R := h1.trans ((le_max_left _ _).trans (le_max_right _ _))
    have hb' : |z n w/J|≤R := by
      rw [abs_div,abs_of_pos hJ]
      exact (div_le_div_of_nonneg_right h2 hJ.le).trans
        ((le_max_right _ _).trans (le_max_right _ _))
    have hM : L n w (z n w/J)≤L n w (a n w)+δ := le_of_not_gt (fun H ↦ h.1.2 ⟨ha',z n w/J,hb',H⟩)
    have hU1 := abs_lt.mp (h4 _ ha')
    have hU2 := abs_lt.mp (h4 _ hb')
    have H : J/2*(a n w-z n w/J)^2<3*δ := by
      have he : (z n w/J)*z n w-J*(z n w/J)^2/2-
          (a n w*z n w-J*(a n w)^2/2)=J/2*(a n w-z n w/J)^2 := by
        field_simp [hJ.ne']; ring
      linarith [he,hU1.2,hU2.1,hM]
    change ε≤dist (a n w-z n w/J) 0 at hw
    rw [Real.dist_eq,sub_zero] at hw
    have hsq := pow_le_pow_left₀ hε.le hw 2
    rw [sq_abs] at hsq
    dsimp [δ] at H
    nlinarith [mul_le_mul_of_nonneg_left hsq (show 0≤J/2 by positivity)]
  have htail : P {w | ε≤dist (a n w-z n w/J) 0} ≤ P AF+P BF+P MF+P UF := by
    calc
      _ ≤ P (((AF∪BF)∪MF)∪UF) := measure_mono hsub
      _ ≤ P ((AF∪BF)∪MF)+P UF := measure_union_le _ _
      _ ≤ (P (AF∪BF)+P MF)+P UF := add_le_add (measure_union_le _ _) le_rfl
      _ ≤ _ := add_le_add (add_le_add (measure_union_le AF BF) le_rfl) le_rfl
  have H : P AF+P BF+P MF+P UF < η'+η'+η'+η' :=
    ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add hAn hBn) hMn) hUn
  have he : η'+η'+η'+η'=min 1 η := by
    rw [show η'+η'+η'+η'=4*η' by
      calc
        _ = (η'+η')+(η'+η') := by ac_rfl
        _ = (2:ℝ≥0∞)*(2*η') := by rw [two_mul (2*η'),two_mul η']
        _ = _ := by rw [← mul_assoc]; norm_num]
    dsimp [η']
    rw [mul_comm,ENNReal.div_mul_cancel (by norm_num) (by norm_num)]
  exact htail.trans_lt (H.trans_le (he.le.trans (min_le_right _ _)))

section SGED
open SgedSubunit
open SgedKernel (Parameter width loss logDensity density law density_pos density_measurable logDensity_measurable)
open RateupSgedMixedContrast RateupSubcriticalArgmax RateupGlobalWindows

noncomputable def criticalScore {p : Parameter} (sample : IIDSample P (law p)) :=
  centeredUnitContrast sample (fun n t x ↦ logDensity x (p.1,p.2.1+criticalStep n*t,p.2.2.1,p.2.2.2)-logDensity x p)

theorem critical_join_uniform_and_score {p : Parameter} (hp : p∈domain) (hv : p.1=1/2)
    (sample : IIDSample P (law p)) :
    (∀ R>0,∀ ε>0,Tendsto (fun n ↦ P {w | ∃ t : ℝ, |t|≤R ∧ ε ≤
      |joinContrast sample n w (criticalStep n*t)-(t*criticalScore sample n w-joinCriticalI p 1*t^2/2)|}) atTop (𝓝 0)) ∧
    TendstoInDistribution (criticalScore sample) atTop id (fun _ ↦ P) (gaussianReal 0 (joinCriticalI p 1).toNNReal) := by
  let := probability hp
  let ℓ := fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)
  let a := p.2.2.1^(-p.1)
  let b := p.2.2.2^(-p.1)
  let A := |a|+|b|
  have ha : 0<a := rpow_pos_of_pos hp.2.1 _
  have hb : 0<b := rpow_pos_of_pos hp.2.2 _
  have hA : 0<A := by dsimp [A]; positivity
  obtain ⟨K,hK,hinc⟩ := critical_join_increment hp hv
  have hobs (x : ℝ) : Continuous (ℓ x) := by
    change Continuous (fun t ↦ -log (width p)-log (Gamma (1+1/p.1)) -
      ((max (t-x) 0/p.2.2.1)^p.1+(max (x-t) 0/p.2.2.2)^p.1))
    exact continuous_const.sub
      ((((continuous_id.sub continuous_const).max continuous_const).div_const _ |>.rpow_const
        (fun _ ↦ Or.inr hp.1.le)).add
      (((continuous_const.sub continuous_id).max continuous_const).div_const _ |>.rpow_const
        (fun _ ↦ Or.inr hp.1.le)))
  have habs (s t x : ℝ) : |ℓ x s-ℓ x t|≤A*sqrt |s-t| := by
    have he : ℓ x s-ℓ x t =
        -(Cusp.criticalKernel a b (x-s)-Cusp.criticalKernel a b (x-t)) := by
      dsimp [ℓ,a,b]
      rw [logDensity_twoPiece hp,logDensity_twoPiece hp,
        Cusp.criticalKernel_eq_twoPiece,Cusp.criticalKernel_eq_twoPiece,hv]
      ring
    rw [he,abs_neg]
    have h := Cusp.criticalKernel_abs_increment a b (x-s) (x-t)
    rw [show x-s-(x-t)=t-s by ring,abs_sub_comm t s] at h
    exact h
  have hnorm (t : ℝ) : (∫ x, exp (ℓ x t-ℓ x p.2.1) ∂law p)=1 :=
    Cusp.exp_contrast_normalized (logDensity_measurable p)
      (integral_density (show (p.1,t,p.2.2.1,p.2.2.2)∈domain from hp))
  have hI (s t : ℝ) (hd : |s-t|≤1) :
      (∫ x,(ℓ x s-ℓ x t)^2 ∂law p)≤K*Cusp.criticalGauge |s-t| := by
    rcases lt_trichotomy s t with h|rfl|h
    · rw [abs_of_neg (sub_neg.mpr h),neg_sub] at hd ⊢
      unfold Cusp.criticalGauge
      have hh := (hinc s t h hd).2
      rw [log_div one_ne_zero (sub_pos.mpr h).ne',log_one,zero_sub] at hh
      simpa [sub_eq_add_neg,mul_assoc] using hh
    · simp [Cusp.criticalGauge_zero]
    · have he (x : ℝ) : (ℓ x s-ℓ x t)^2=(ℓ x t-ℓ x s)^2 := by ring
      simp_rw [he]
      rw [abs_of_pos (sub_pos.mpr h)] at hd ⊢
      unfold Cusp.criticalGauge
      have hh := (hinc t s h hd).2
      rw [log_div one_ne_zero (sub_pos.mpr h).ne',log_one,zero_sub] at hh
      simpa [sub_eq_add_neg,mul_assoc] using hh
  let J := joinCriticalI p 1
  have hJ : 0<J := by
    unfold J joinCriticalI
    have h : 0<density p p.2.1 := exp_pos _
    have hL := rpow_pos_of_pos hp.2.1 (-p.1)
    have hR := rpow_pos_of_pos hp.2.2 (-p.1)
    positivity
  apply critical_uniform_and_score hA hK hJ sample ℓ (fun t ↦ logDensity_measurable _) hobs habs hnorm hI
  intro s t
  have H := join_critical_difference hp hv s t
  have he : (((p.2.2.1^(-p.1))^2+(p.2.2.2^(-p.1))^2)*density p p.2.1/8)*2*(s-t)^2=2*J*(s-t)^2 := by unfold J joinCriticalI; ring
  have ht : (((p.2.2.1^(-p.1))^2+(p.2.2.2^(-p.1))^2)*density p p.2.1/4*(s-t)^2)=2*J*(s-t)^2 := by
    unfold J joinCriticalI
    ring
  rw [ht] at H
  exact H




theorem critical_approx_join_limit {p : Parameter} (hp : p∈domain) (hv : p.1=1/2)
    (sample : IIDSample P (law p)) (X : ℕ→Ω→ℝ) (hm : ∀ n,AEMeasurable (X n) P)
    (ht : BoundedInProbability P X)
    (hmax : ∀ R>0,∀ ε>0,Tendsto (fun n ↦ P {w | |X n w|≤R ∧ ∃ t : ℝ, |t|≤R ∧
      joinContrast sample n w (criticalStep n*X n w)+ε<joinContrast sample n w (criticalStep n*t)}) atTop (𝓝 0)) :
    TendstoInDistribution X atTop (fun z : ℝ ↦ z/joinCriticalI p 1) (fun _ ↦ P)
      (gaussianReal 0 (joinCriticalI p 1).toNNReal) := by
  let J := joinCriticalI p 1
  have hJ : 0<J := by
    unfold J joinCriticalI
    have h : 0<density p p.2.1 := exp_pos _
    have hL := rpow_pos_of_pos hp.2.1 (-p.1)
    have hR := rpow_pos_of_pos hp.2.2 (-p.1)
    positivity
  obtain ⟨hU,hZ⟩ := critical_join_uniform_and_score hp hv sample
  have hlin := quadratic_approx_linearization (fun n w t ↦ joinContrast sample n w (criticalStep n*t))
    X (criticalScore sample) hJ ht (boundedInProbability_of_limit hZ) hmax hU
  have H := hZ.continuous_comp (g:=fun z : ℝ ↦ z/J) (continuous_id.div_const J)
  exact limit_of_sub_tendstoInMeasure H hm hlin

local notation "K" => Metric.closedBall (0:ℝ) 1
local notation "F" => C(K,ℝ)

theorem subcritical_approx_join_limit {p : Parameter} (hp : p∈domain) (hv : p.1<1/2)
    (sample : IIDSample P (law p)) (X : ℕ→Ω→ℝ) (hm : ∀ n,AEMeasurable (X n) P)
    (ht : BoundedInProbability P X)
    (hmax : ∀ R>0,∀ ε>0,Tendsto (fun n ↦ P {w | |X n w|≤R ∧ ∃ t : ℝ, |t|≤R ∧
      joinContrast sample n w (subcriticalStep p.1 n*X n w)+ε<
        joinContrast sample n w (subcriticalStep p.1 n*t)}) atTop (𝓝 0)) :
    ∃ L : ProbabilityMeasure ℝ,FractionalArgmaxLaw (2*p.1+1) (sgedAmplitude p) L ∧
      TendstoInDistribution X atTop id (fun _ ↦ P) (L:Measure ℝ) := by
  classical
  let := probability hp
  let q := 2*p.1+1
  let J := sgedAmplitude p
  have hq : 0<q := by dsimp [q]; linarith [hp.1]
  have hJ : 0<J := sgedAmplitude_pos hp hv
  have H (R : ℝ) : ∃ (G : ℕ→Ω→F) (Q : ProbabilityMeasure F),0<R →
      (∀ n w t,G n w t=joinContrast sample n w (subcriticalStep p.1 n*(R*t))) ∧
      TendstoInDistribution G atTop (fun f : F ↦ f+drift q J R hq)
        (fun _ ↦ P) (Q : Measure F) ∧
      (∀ I : Finset K,(Q : Measure F).map (fun f : F ↦ I.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (kernel q J R) I) := by
    by_cases hR : 0<R
    · obtain ⟨G,Q,hG,hQ,hF⟩ := RateupCompactCusp.sged_compact_join_limit hp hv hR sample
      refine ⟨G,Q,fun _ ↦ ⟨hG,?_,?_⟩⟩
      · apply hQ.congr (fun _ ↦ ae_of_all _ fun _ ↦ rfl)
        apply ae_of_all
        intro f
        ext t
        change f t+(-joinSubcriticalCov p (R*t) (R*t)/2)=f t+(-kernel q J R t t/2)
        rw [sged_kernel_eq]
      · intro I
        rw [hF I]
        congr 1
        ext s t
        exact sged_kernel_eq p R s t
    · exact ⟨fun _ _ ↦ 0,⟨Measure.dirac 0,inferInstance⟩,fun h ↦ False.elim (hR h)⟩
  choose G Q hG using H
  let W (R : ℝ) := windowCriterionLaw q J R hq (Q R)
  have hlim (R : ℝ) (hR : 0<R) : TendstoInDistribution (G R) atTop id (fun _ ↦ P) (W R : Measure F) := by
    have h := (hG R hR).2.1
    refine ⟨h.forall_aemeasurable,aemeasurable_id,?_⟩
    have he : (⟨(W R : Measure F).map id,inferInstance⟩ : ProbabilityMeasure F)=W R := by apply Subtype.ext; simp
    rw [he]
    exact h.tendsto
  have hPSD (R : ℝ) (hR : 0<R) (I : Finset K) :
      (Matrix.of (fun s t : I ↦ kernel q J R s t)).PosSemidef := by
    obtain ⟨L,hL,hinc⟩ := log_join_increment hp hv
    let D (n : ℕ) (t : K) (x : ℝ) :=
      logDensity x (p.1,p.2.1+subcriticalStep p.1 n*(R*t),p.2.2.1,p.2.2.2)-logDensity x p
    exact RateupGaussianProcess.kernel_posSemidef_of_moments D (fun n t ↦ (hinc _ _).1)
      (kernel q J R) (fun s t ↦ by rw [← sged_kernel_eq]; exact join_subcritical_row_covariance hp hv (R*s) (R*t)) I
  have huniq (R : ℝ) (hR : 0<R) : ∀ᵐ (f : F) ∂(W R : Measure F),
      ∀ s t : K,IsMaxOn (f:K→ℝ) univ s→IsMaxOn (f:K→ℝ) univ t→s=t :=
    window_unique hq hJ hR (Q R) (hPSD R hR) (hG R hR).2.2
  have hmax' (R : ℝ) (hR : 0<R) (ε : ℝ) (hε : 0<ε) :
      Tendsto (fun n ↦ P {w | ∃ t s : K,R*(t:ℝ)=X n w ∧ G R n w t+ε<G R n w s}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hmax R hR ε hε)
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    rintro w ⟨t,s,ht,hbad⟩
    have hbound (t : K) : |R*(t:ℝ)|≤R := by
      have H : dist (t:ℝ) 0≤1 := t.property
      rw [Real.dist_eq,sub_zero] at H
      rw [abs_mul,abs_of_pos hR]
      exact mul_le_of_le_one_right hR.le H
    refine ⟨ht ▸ hbound t,R*s,hbound s,?_⟩
    rwa [(hG R hR).1,(hG R hR).1,ht] at hbad
  obtain ⟨a,L,ha,hA,hL,hW⟩ := RateupApproxArgmax.window_approx_argmax_limit X hm ht G W hlim huniq hmax'
  exact ⟨L,RateupGlobalMLE.sged_fractional_argmax_law hp hv sample Q a L ha hA (fun R hR ↦ (hG R hR).2.2) hW,hL⟩

end SGED

end Asymptotics.RateupSgedJoinLimits
end
