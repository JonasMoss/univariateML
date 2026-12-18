module

public import Asymptotics.Families.CuspCriticalShell
public import Asymptotics.Families.CuspLikelihoodGain
public import Asymptotics.Families.CuspCriticalMean
public import Asymptotics.Families.CuspCriticalWindow
import all Asymptotics.Families.CuspCriticalRateTools
public import Asymptotics.Families.GedFixedCuspProfile
public import Asymptotics.Families.CuspReportedCoordinates

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal

namespace Asymptotics.Cusp

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

/-- The pointwise and second-moment modulus of a critical-cusp
contrast: a square-root Hölder bound, normalized exponential contrasts,
and the `h²log(1/h)` increment gauge. -/
structure CriticalIncrements (ν : Measure X) (ℓ : X→ℝ→ℝ) (θ : ℝ) : Prop where
  measurable : ∀ t,Measurable (fun x ↦ ℓ x t)
  continuous : ∀ x,Continuous (fun t ↦ ℓ x t)
  holder : ∃ A>0, ∀ s t x, |ℓ x s-ℓ x t|≤A*sqrt |s-t|
  normalized : ∀ t,(∫ x,exp (ℓ x t-ℓ x θ) ∂ν)=1
  increment : ∃ K>0, ∀ s t, |s-t|≤1 → (∫ x,(ℓ x s-ℓ x t)^2 ∂ν)≤K*criticalGauge |s-t|

/-- Scalar critical-rate assembly. In addition to the log variance
window, it uses a global pointwise contrast modulus and compact-Wald
consistency; no score equation is required at observation knots. -/
theorem critical_rate_from_contrasts {θ c d : ℝ} {ℓ : X → ℝ → ℝ}
    (hℓ : CriticalIncrements ν ℓ θ) (hc : 0<c) (hd : 0<d)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample ℓ univ m)
    (hcons : Consistent P m.estimate θ)
    (hlower : ∀ t, 0 < |t-θ| → |t-θ|≤d →
      c*|t-θ|^2*log (d/|t-θ|)≤∫ x,(ℓ x t-ℓ x θ)^2 ∂ν) :
    (∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {ω | M<(n:ℝ)*criticalGauge |m.estimate n ω-θ|}<η) ∧
    BoundedInProbability P (fun n w ↦ sampleLogLikelihood sample ℓ n w (m.estimate n w) -
      sampleLogLikelihood sample ℓ n w θ) := by
  obtain ⟨hmeas,hobs,⟨A,hA,habs⟩,hnormal,⟨K,hK,hinc⟩⟩ := hℓ
  have hLp (t : ℝ) : MemLp (fun x ↦ ℓ x t-ℓ x θ) 2 ν := by
    apply (memLp_const (A*sqrt |t-θ|)).mono' ((hmeas t).sub (hmeas θ)).aestronglyMeasurable
    filter_upwards [] with x
    rw [Real.norm_eq_abs]
    exact habs t θ x
  have hmean : Continuous (fun t ↦ ∫ x,ℓ x t-ℓ x θ ∂ν) := by
    let F := fun t ↦ ∫ x,ℓ x t-ℓ x θ ∂ν
    have hbound (s t : ℝ) : |F s-F t|≤A*sqrt |s-t| := by
      unfold F
      rw [← integral_sub ((hLp s).integrable (by norm_num)) ((hLp t).integrable (by norm_num))]
      have he (x : X) : (ℓ x s-ℓ x θ)-(ℓ x t-ℓ x θ)=ℓ x s-ℓ x t := by ring
      simp_rw [he]
      apply abs_integral_le_integral_abs.trans
      have hi := ((hLp s).integrable (by norm_num)).sub ((hLp t).integrable (by norm_num))
      have hI : Integrable (fun x ↦ ℓ x s-ℓ x t) ν := by
        apply hi.congr
        filter_upwards [] with x
        exact he x
      calc
        _ ≤ ∫ x,A*sqrt |s-t| ∂ν := integral_mono hI.abs (integrable_const _) (habs s t)
        _ = _ := by simp
    apply continuous_iff_continuousAt.mpr
    intro t
    apply Metric.continuousAt_iff.mpr
    intro e he
    have hc : Continuous (fun s : ℝ ↦ A*sqrt |s-t|) :=
      (continuous_sqrt.comp (continuous_id.sub continuous_const).abs).const_mul A
    have ht : Tendsto (fun s : ℝ ↦ A*sqrt |s-t|) (𝓝 t) (𝓝 0) := by
      simpa using (hc.continuousAt (x:=t)).tendsto
    obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp (ht.eventually (Iio_mem_nhds he))
    exact ⟨r,hr,fun s hs ↦ by rw [Real.dist_eq]; exact (hbound s t).trans_lt (hball hs)⟩
  obtain ⟨B,hB,hTail⟩ := Chaining.critical_shell_tail_of_increment (θ:=θ)
    sample ℓ (⟨K,hK.le⟩:ℝ≥0) hmeas hLp hinc hobs hmean
  obtain ⟨d₁,hd₁,hdd,hwin⟩ := log_window_dominates_gauge hd
  obtain ⟨e,he,hsmall⟩ := small_contrast_mean (ν:=ν)
  let δ := min d₁ ((e/(2*A))^2)
  have hδ : 0<δ := lt_min hd₁ (sq_pos_of_pos (by positivity))
  have hδ1 : δ≤1/2 := (min_le_left _ _).trans (hdd.trans (min_le_right _ _))
  have hdrift (t : ℝ) (ht : |t-θ|≤δ) :
      (∫ x,ℓ x t-ℓ x θ ∂ν)≤ -(c/8)*criticalGauge |t-θ| := by
    by_cases h : t=θ
    · simp [h,criticalGauge_zero]
    have ht0 : 0 < |t-θ| := abs_pos.mpr (sub_ne_zero.mpr h)
    have hD (x : X) : |ℓ x t-ℓ x θ|<e := by
      have hh := sqrt_le_sqrt (ht.trans (min_le_right _ _))
      rw [sqrt_sq (by positivity : 0≤e/(2*A))] at hh
      have hh' := mul_le_mul_of_nonneg_left hh hA.le
      have heq : A*(e/(2*A))=e/2 := by field_simp
      rw [heq] at hh'
      exact (habs t θ x).trans_lt (hh'.trans_lt (by linarith))
    have hM := hsmall (fun x ↦ ℓ x t-ℓ x θ) (hLp t) hD (hnormal t)
    have hL := hlower t ht0 (ht.trans ((min_le_left _ _).trans (hdd.trans (min_le_left _ _))))
    have hW := hwin |t-θ| ht0 (ht.trans (min_le_left _ _))
    have hCL := mul_le_mul_of_nonneg_left hW hc.le
    nlinarith only [hM,hL,hCL]
  have hmono := criticalGauge_strictMono.mono (Icc_subset_Icc le_rfl (hδ1.trans (by norm_num)))
  have hR := Chaining.monotone_rate_of_shell_tail (by positivity : 0<c/8) criticalGauge
    criticalGauge_zero criticalGauge_continuous.continuousOn hmono
    hB hδ sample ℓ m hcons hm hdrift
    (fun r hr hrδ n a ha ↦ hTail r hr (hrδ.trans hδ1) n a ha)
  refine ⟨hR, gain_bounded_of_shell hδ hB criticalGauge criticalGauge_zero
    criticalGauge_continuous.continuousOn hmono sample ℓ m hcons hm hR ?_
    (fun r hr hrδ n a ha ↦ hTail r hr (hrδ.trans hδ1) n a ha)⟩
  intro t ht
  have hnon : 0≤criticalGauge |t-θ| := by
    by_cases hz : |t-θ|=0
    · simp [hz,criticalGauge_zero]
    · exact (criticalGauge_pos (lt_of_le_of_ne (abs_nonneg _) (Ne.symm hz)) (ht.trans (hδ1.trans (by norm_num)))).le
  exact (hdrift t ht).trans (mul_nonpos_of_nonpos_of_nonneg (by linarith) hnon)

/-- Combine left and right lower windows with the smaller radius and
coefficient, preserving strict positivity of both. -/
theorem both_log_windows {θ d₁ d₂ c₁ c₂ : ℝ} (hd₁ : 0<d₁) (hd₂ : 0<d₂)
    (hc₁ : 0<c₁) (hc₂ : 0<c₂) (F : ℝ→ℝ)
    (h₁ : ∀ h>0, h≤d₁ → c₁*h^2*log (d₁/h)≤F (θ-h))
    (h₂ : ∀ h>0, h≤d₂ → c₂*h^2*log (d₂/h)≤F (θ+h)) :
    ∀ t, 0 < |t-θ| → |t-θ|≤min d₁ d₂ →
      min c₁ c₂*|t-θ|^2*log (min d₁ d₂/|t-θ|)≤F t := by
  intro t ht0 ht
  have hR : 0<min d₁ d₂ := lt_min hd₁ hd₂
  have hlog : 0≤log (min d₁ d₂/|t-θ|) :=
    log_nonneg ((one_le_div ht0).mpr ht)
  have hL (d c : ℝ) (hd : min d₁ d₂≤d) (hc : min c₁ c₂≤c) :
      min c₁ c₂*|t-θ|^2*log (min d₁ d₂/|t-θ|)≤c*|t-θ|^2*log (d/|t-θ|) := by
    have hc0 : 0≤c := (lt_min hc₁ hc₂).le.trans hc
    have hlog' := log_le_log (div_pos hR ht0) (div_le_div_of_nonneg_right hd ht0.le)
    calc
      _ ≤ c*|t-θ|^2*log (min d₁ d₂/|t-θ|) :=
        mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_right hc (sq_nonneg _)) hlog
      _ ≤ _ := mul_le_mul_of_nonneg_left hlog' (mul_nonneg hc0 (sq_nonneg _))
  rcases lt_trichotomy t θ with h|rfl|h
  · refine (hL d₁ c₁ (min_le_left _ _) (min_le_left _ _)).trans ?_
    rw [abs_of_neg (sub_neg.mpr h),neg_sub] at ht ⊢
    have h := h₁ (θ-t) (sub_pos.mpr h) (ht.trans (min_le_left _ _))
    rw [show θ-(θ-t)=t by ring] at h
    exact h
  · simp at ht0
  · refine (hL d₂ c₂ (min_le_right _ _) (min_le_right _ _)).trans ?_
    rw [abs_of_pos (sub_pos.mpr h)] at ht ⊢
    have h := h₂ (t-θ) (sub_pos.mpr h) (ht.trans (min_le_right _ _))
    rw [show θ+(t-θ)=t by ring] at h
    exact h

end Asymptotics.Cusp

namespace Asymptotics.GedSubunit
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The critical GED location contrast has the critical-cusp increment modulus. -/
theorem location_critical_increments {p : Parameter} (hp : p∈domain) (hv : p.2.2=1/2) :
    Cusp.CriticalIncrements (law p) (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) p.1 := by
  let := law_isProbabilityMeasure hp
  let ℓ := fun x t ↦ logDensity x (t,p.2.1,p.2.2)
  let a := p.2.1^(-p.2.2)
  let A := |a|+|a|
  have ha : 0<a := rpow_pos_of_pos hp.1 _
  have hA : 0<A := by dsimp [A]; positivity
  obtain ⟨K,hK,hinc⟩ := critical_location_increment hp hv
  have hobs (x : ℝ) : Continuous (ℓ x) := by
    change Continuous (fun t ↦ -log (2*p.2.1*Gamma (1+1/p.2.2))-(|x-t|/p.2.1)^p.2.2)
    exact continuous_const.sub ((continuous_rpow_const hp.2.le).comp
      ((continuous_const.sub continuous_id).abs.div_const _))
  have habs (s t x : ℝ) : |ℓ x s-ℓ x t|≤A*sqrt |s-t| := by
    have he : ℓ x s-ℓ x t =
        -(Cusp.criticalKernel a a (x-s)-Cusp.criticalKernel a a (x-t)) := by
      dsimp [ℓ,a]
      rw [logDensity_twoPiece hp,logDensity_twoPiece hp,
        Cusp.criticalKernel_eq_twoPiece,Cusp.criticalKernel_eq_twoPiece,hv]
      ring
    rw [he,abs_neg]
    have h := Cusp.criticalKernel_abs_increment a a (x-s) (x-t)
    rw [show x-s-(x-t)=t-s by ring,abs_sub_comm t s] at h
    exact h
  have hnorm (t : ℝ) : (∫ x, exp (ℓ x t-ℓ x p.1) ∂law p)=1 :=
    Cusp.exp_contrast_normalized (measurable_logDensity p)
      (integral_density (show (t,p.2.1,p.2.2)∈domain from hp))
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
  exact ⟨fun t ↦ measurable_logDensity _,hobs,⟨A,hA,habs⟩,hnorm,⟨K,hK,hI⟩⟩

/-- Critical GED location is bounded in probability on the
sqrt(n log n) scale, including all exact finite-likelihood maximizers. -/
theorem location_critical_rate_gain {p : Parameter} (hp : p∈domain) (hv : p.2.2=1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) univ m) :
    Consistent P m.estimate p.1 ∧
    BoundedInProbability P (fun n ω ↦ sqrt ((n:ℝ)*log n)*(m.estimate n ω-p.1)) ∧
    BoundedInProbability P (fun n w ↦ sampleLogLikelihood sample
        (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) n w (m.estimate n w) -
      sampleLogLikelihood sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) n w p.1) := by
  let := law_isProbabilityMeasure hp
  have hcons := location_consistent hp sample m hm
  refine ⟨hcons,?_⟩
  let ℓ := fun x t ↦ logDensity x (t,p.2.1,p.2.2)
  obtain ⟨d₁,hd₁,h₁⟩ := critical_location_lower hp hv
  obtain ⟨d₂,hd₂,h₂⟩ := critical_location_lower_right hp hv
  let c := density p p.1/(18*p.2.1)
  have hc : 0<c := div_pos (exp_pos _) (mul_pos (by norm_num) hp.1)
  have hlo := Cusp.both_log_windows hd₁ hd₂ hc hc
    (fun t ↦ ∫ x,(ℓ x t-ℓ x p.1)^2 ∂law p) h₁ h₂
  have hfull := Cusp.critical_rate_from_contrasts (location_critical_increments hp hv) hc
    (lt_min hd₁ hd₂) sample m hm hcons (by simpa only [min_self] using hlo)
  exact ⟨Cusp.criticalGauge_boundedInProbability hcons hfull.1,hfull.2⟩

theorem location_critical_rate {p : Parameter} (hp : p∈domain) (hv : p.2.2=1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) univ m) :
    Consistent P m.estimate p.1 ∧
    BoundedInProbability P (fun n ω ↦ sqrt ((n:ℝ)*log n)*(m.estimate n ω-p.1)) := by
  have h := location_critical_rate_gain hp hv sample m hm
  exact ⟨h.1,h.2.1⟩

theorem joint_location_critical_rate {p : Parameter} (hp : p∈domain) (hv : p.2.2=1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (fun x q ↦ logDensity x (q.1,q.2,p.2.2))
      {q | 0<q.2} m) :
    Consistent P (fun n ω ↦ (m.estimate n ω).1) p.1 ∧
    BoundedInProbability P (fun n ω ↦ sqrt ((n:ℝ)*log n)*((m.estimate n ω).1-p.1)) := by
  let a : EstimatorSequence Ω ℝ :=
    ⟨fun n ω ↦ (m.estimate n ω).1,fun n ↦ (m.measurable_estimate n).fst⟩
  have ha : MaximizesInProbability sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) univ a :=
    joint_location_maximizes hp sample m hm
  exact location_critical_rate hp hv sample a ha

end Asymptotics.GedSubunit

namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter width logDensity density law density_pos logDensity_measurable)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The critical SGED join contrast has the critical-cusp increment modulus. -/
theorem join_critical_increments {p : Parameter} (hp : p∈domain) (hv : p.1=1/2) :
    Cusp.CriticalIncrements (law p) (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) p.2.1 := by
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
  exact ⟨fun t ↦ logDensity_measurable _,hobs,⟨A,hA,habs⟩,hnorm,⟨K,hK,hI⟩⟩

/-- Critical SGED join is bounded in probability on the
sqrt(n log n) scale, including all exact finite-likelihood maximizers. -/
theorem join_critical_rate_gain {p : Parameter} (hp : p∈domain) (hv : p.1=1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) univ m) :
    Consistent P m.estimate p.2.1 ∧
    BoundedInProbability P (fun n ω ↦ sqrt ((n:ℝ)*log n)*(m.estimate n ω-p.2.1)) ∧
    BoundedInProbability P (fun n w ↦ sampleLogLikelihood sample
        (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) n w (m.estimate n w) -
      sampleLogLikelihood sample (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) n w p.2.1) := by
  let := probability hp
  have hcons := join_consistent hp sample m hm
  refine ⟨hcons,?_⟩
  let ℓ := fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)
  obtain ⟨d₁,hd₁,h₁⟩ := critical_join_lower hp hv
  obtain ⟨d₂,hd₂,h₂⟩ := critical_join_lower_right hp hv
  let c₁ := density p p.2.1/(18*p.2.2.2)
  let c₂ := density p p.2.1/(18*p.2.2.1)
  have hc₁ : 0<c₁ := div_pos (density_pos p _) (mul_pos (by norm_num) hp.2.2)
  have hc₂ : 0<c₂ := div_pos (density_pos p _) (mul_pos (by norm_num) hp.2.1)
  have hlo := Cusp.both_log_windows hd₁ hd₂ hc₁ hc₂
    (fun t ↦ ∫ x,(ℓ x t-ℓ x p.2.1)^2 ∂law p) h₁ h₂
  have hfull := Cusp.critical_rate_from_contrasts (join_critical_increments hp hv) (lt_min hc₁ hc₂)
    (lt_min hd₁ hd₂) sample m hm hcons hlo
  exact ⟨Cusp.criticalGauge_boundedInProbability hcons hfull.1,hfull.2⟩

theorem join_critical_rate {p : Parameter} (hp : p∈domain) (hv : p.1=1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) univ m) :
    Consistent P m.estimate p.2.1 ∧
    BoundedInProbability P (fun n ω ↦ sqrt ((n:ℝ)*log n)*(m.estimate n ω-p.2.1)) := by
  have h := join_critical_rate_gain hp hv sample m hm
  exact ⟨h.1,h.2.1⟩

end Asymptotics.SgedSubunit

namespace Asymptotics.SgedRegular

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The reported mean is a pure translation when σ, ν, ξ are fixed.
This closes the actual reported mean-only critical slice rather than
an oracle for a kernel coordinate detached from the fitted chart. -/
theorem held_mean_critical_rate {p : V}
    (hσ : 0<p 1) (hv2 : p 2=1/2) (hξ : 0<p 3)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample
      (fun x t ↦ logDensity x (WithLp.toLp 2 ![t,p 1,p 2,p 3])) univ m) :
    Consistent P m.estimate (p 0) ∧
    BoundedInProbability P (fun n ω ↦ sqrt ((n:ℝ)*log n)*(m.estimate n ω-p 0)) := by
  have hv : 0<p 2 := by rw [hv2]; norm_num
  let q := chart p
  have hw := fraction_mem hξ
  have hB : 0<p 1/sdFactor (p 2) (fraction (p 3)) :=
    div_pos hσ (sdFactor_pos hv hw)
  have hq : q ∈ SgedSubunit.domain :=
    ⟨hv,mul_pos hB hw.1,mul_pos hB (sub_pos.mpr hw.2)⟩
  let k := joinOffset (p 2) (p 3)*p 1
  have hqj : q.2.1 = p 0-k := chart_join_eq p
  have hqv : q.1=p 2 := rfl
  have he (t : ℝ) : chart (WithLp.toLp 2 ![t,p 1,p 2,p 3]) =
      (q.1,t-k,q.2.2.1,q.2.2.2) := by
    apply Prod.ext
    · rfl
    apply Prod.ext
    · rw [chart_join_eq]
      rfl
    · rfl
  let a : EstimatorSequence Ω ℝ :=
    ⟨fun n ω ↦ m.estimate n ω-k,fun n ↦ (m.measurable_estimate n).sub_const k⟩
  have ha : MaximizesInProbability sample
      (fun x t ↦ SgedKernel.logDensity x (q.1,t,q.2.2.1,q.2.2.2)) univ a := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hbad hfit
    apply hbad
    refine ⟨mem_univ _,?_⟩
    intro t _
    have hh := hfit.2 (mem_univ (t+k))
    change sampleLogLikelihood sample (fun x t ↦ logDensity x (WithLp.toLp 2 ![t,p 1,p 2,p 3]))
      n ω (t+k) ≤ _ at hh
    unfold sampleLogLikelihood logDensity at hh
    simp_rw [he,add_sub_cancel_right] at hh
    exact hh
  have hr := SgedSubunit.join_critical_rate hq (show q.1=1/2 from hv2) sample a ha
  have hdiff (n : ℕ) (ω : Ω) : a.estimate n ω-q.2.1 = m.estimate n ω-p 0 := by
    rw [hqj]; dsimp [a]; ring
  refine ⟨?_,?_⟩
  · rw [Consistent,tendstoInMeasure_iff_dist] at hr ⊢
    intro ε hε
    simpa only [Real.dist_eq,hdiff] using hr.1 ε hε
  · simpa only [hdiff] using hr.2

end Asymptotics.SgedRegular
end
