module

public import Asymptotics.Families.RateupSgedJoinLimits
import all Asymptotics.Families.RateupSgedJoinLimits
import all Asymptotics.Families.RateupSgedMixedContrast
import all Asymptotics.Families.SgedFixedShapeJoint
import all Asymptotics.Families.RateupSgedShell

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.RateupSgedFastChart
open SgedSubunit Cusp RateupSgedMixedContrast RateupSgedJoinLimits RateupGlobalWindows
open SgedKernel (Parameter law)
local notation "V" => EuclideanSpace ℝ (Fin 3)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- A smooth one-dimensional curve in the fixed-shape model, using the
moving density join as its coordinate. No information in the width
direction is assumed, and no unrestricted-width maximizer is used. -/
structure JoinChart (p : Parameter) where
  map : ℝ→V
  domain : Set ℝ
  measurable_map : Measurable map
  differentiable_map : DifferentiableAt ℝ map p.2.1
  truth : map p.2.1=fixedTruth p
  join : ∀ j,map j 0=j
  valid : ∀ j∈domain,map j∈fixedRateDomain
  near : domain∈𝓝 p.2.1

theorem local_lipschitz {p : Parameter} (u : JoinChart p) :
    ∃ C>0,∃ δ>0,∀ t, |t-p.2.1|<δ → ‖u.map t-fixedTruth p‖≤C*|t-p.2.1| := by
  obtain ⟨D,hD⟩ := u.differentiable_map
  have he := (Asymptotics.isLittleO_iff.mp hD.isLittleO) (show (0:ℝ)<1 by norm_num)
  obtain ⟨δ,hδ,hball⟩ := Metric.mem_nhds_iff.mp he
  refine ⟨1+‖D‖,by positivity,δ,hδ,?_⟩
  intro t ht
  have hr := hball (show t∈Metric.ball p.2.1 δ from by rwa [Metric.mem_ball,Real.dist_eq])
  change ‖u.map t-u.map p.2.1-D (t-p.2.1)‖≤1*‖t-p.2.1‖ at hr
  rw [u.truth,Real.norm_eq_abs] at hr
  calc
    _≤‖u.map t-fixedTruth p-D (t-p.2.1)‖+‖D (t-p.2.1)‖ := by
      simpa only [add_comm] using norm_le_insert' (u.map t-fixedTruth p) (D (t-p.2.1))
    _≤_ := by
      have H := D.le_opNorm (t-p.2.1)
      rw [Real.norm_eq_abs] at H
      linarith

noncomputable def lifted {p : Parameter} (u : JoinChart p) (m : EstimatorSequence Ω ℝ) :
    EstimatorSequence Ω V := ⟨fun n ↦ u.map ∘ m.estimate n,fun n ↦ u.measurable_map.comp (m.measurable_estimate n)⟩

theorem lifted_fit {p : Parameter} (u : JoinChart p) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x j ↦ fixedCriterion p x (u.map j)) u.domain m) :
    MaximizesInProbability sample (fixedCriterion p) (u.map '' u.domain) (lifted u m) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro w hw hfit
  apply hw
  refine ⟨⟨m.estimate n w,hfit.1,rfl⟩,?_⟩
  rintro t ⟨j,hj,rfl⟩
  exact hfit.2 hj

theorem join_consistency {p : Parameter} (hp : p∈SgedSubunit.domain) (u : JoinChart p)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x j ↦ fixedCriterion p x (u.map j)) u.domain m) :
    Consistent P m.estimate p.2.1 := by
  have hD : u.map '' u.domain⊆fixedRateDomain := by rintro _ ⟨j,hj,rfl⟩; exact u.valid j hj
  have ht : fixedTruth p∈u.map '' u.domain :=
    ⟨p.2.1,mem_of_mem_nhds u.near,u.truth⟩
  have H := fixed_rate_consistent hp sample hD ht (lifted u m) (lifted_fit u sample m hm)
  have H' := consistent_map H ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0).continuousAt)
  simpa [Consistent,lifted,Function.comp_def,u.join,show fixedTruth p 0=p.2.1 from rfl] using H'

theorem subcritical_tight {p : Parameter} (hp : p∈SgedSubunit.domain) (hv : p.1<1/2)
    (u : JoinChart p) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x j ↦ fixedCriterion p x (u.map j)) u.domain m) :
    BoundedInProbability P (fun (n:ℕ) w ↦ (n:ℝ)^((2*p.1+1)⁻¹)*(m.estimate n w-p.2.1)) := by
  have hD : u.map '' u.domain⊆fixedRateDomain := by rintro _ ⟨j,hj,rfl⟩; exact u.valid j hj
  have ht : fixedTruth p∈u.map '' u.domain := ⟨p.2.1,mem_of_mem_nhds u.near,u.truth⟩
  have H := RateupSgedShell.fixed_subcritical_gauge_rate hp hv sample hD ht (lifted u m) (lifted_fit u sample m hm)
  apply power_rate_boundedInProbability (by linarith [hp.1] : 0<2*p.1+1)
  intro η hη
  obtain ⟨M,hM,h⟩ := H η hη
  refine ⟨M,hM,?_⟩
  filter_upwards [h] with n hn
  refine (measure_mono ?_).trans_lt hn
  intro w hw
  change M<(n:ℝ)*|(m.estimate n w)-p.2.1|^(2*p.1+1) at hw
  change M<(n:ℝ)*RateupSgedShell.gauge p (fun t ↦ t^(2*p.1+1)) ((lifted u m).estimate n w)
  unfold RateupSgedShell.gauge
  simp only [PiLp.sub_apply,lifted,Function.comp_apply,u.join,show fixedTruth p 0=p.2.1 from rfl]
  nlinarith [mul_nonneg (Nat.cast_nonneg (α:=ℝ) n) (sq_nonneg (u.map (m.estimate n w) 1-fixedTruth p 1)),
    mul_nonneg (Nat.cast_nonneg (α:=ℝ) n) (sq_nonneg (u.map (m.estimate n w) 2-fixedTruth p 2))]

theorem critical_tight {p : Parameter} (hp : p∈SgedSubunit.domain) (hv : p.1=1/2)
    (u : JoinChart p) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x j ↦ fixedCriterion p x (u.map j)) u.domain m) :
    BoundedInProbability P (fun n w ↦ Endpoint.criticalRate n*(m.estimate n w-p.2.1)) := by
  have hD : u.map '' u.domain⊆fixedRateDomain := by rintro _ ⟨j,hj,rfl⟩; exact u.valid j hj
  have ht : fixedTruth p∈u.map '' u.domain := ⟨p.2.1,mem_of_mem_nhds u.near,u.truth⟩
  have H := RateupSgedShell.fixed_critical_gauge_rate hp hv sample hD ht (lifted u m) (lifted_fit u sample m hm)
  apply criticalGauge_boundedInProbability (join_consistency hp u sample m hm)
  intro η hη
  obtain ⟨M,hM,h⟩ := H η hη
  refine ⟨M,hM,?_⟩
  filter_upwards [h] with n hn
  refine (measure_mono ?_).trans_lt hn
  intro w hw
  change M<(n:ℝ)*criticalGauge |(m.estimate n w)-p.2.1| at hw
  change M<(n:ℝ)*RateupSgedShell.gauge p criticalGauge ((lifted u m).estimate n w)
  unfold RateupSgedShell.gauge
  simp only [PiLp.sub_apply,lifted,Function.comp_apply,u.join,show fixedTruth p 0=p.2.1 from rfl]
  nlinarith [mul_nonneg (Nat.cast_nonneg (α:=ℝ) n) (sq_nonneg (u.map (m.estimate n w) 1-fixedTruth p 1)),
    mul_nonneg (Nat.cast_nonneg (α:=ℝ) n) (sq_nonneg (u.map (m.estimate n w) 2-fixedTruth p 2))]

theorem chart_approx_join {p : Parameter} (hp : p∈SgedSubunit.domain) (hv : p.1≤1/2)
    (u : JoinChart p) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x j ↦ fixedCriterion p x (u.map j)) u.domain m)
    (s : ℕ→ℝ) (hs : Tendsto s atTop (𝓝 0)) (hspos : ∀ᶠ n in atTop,0<s n)
    (hsfast : Tendsto (fun (n:ℕ) ↦ sqrt (n:ℝ)*s n) atTop (𝓝 0))
    (X : ℕ→Ω→ℝ) (hX : ∀ᶠ n in atTop,∀ w,m.estimate n w=p.2.1+s n*X n w) :
    ∀ R>0,∀ ε>0,Tendsto (fun n ↦ P {w | |X n w|≤R ∧ ∃ t : ℝ, |t|≤R ∧
      joinContrast sample n w (s n*X n w)+ε<joinContrast sample n w (s n*t)}) atTop (𝓝 0) := by
  intro R hR ε hε
  obtain ⟨C,hC,d,hd,hLip⟩ := local_lipschitz u
  obtain ⟨D,hD,hball⟩ := Metric.mem_nhds_iff.mp u.near
  let r (n : ℕ) := C*R*s n
  have hr : Tendsto r atTop (𝓝 0) := by simpa [r] using hs.const_mul (C*R)
  have hrpos : ∀ᶠ n in atTop,0<r n := hspos.mono fun n hn ↦ by dsimp [r]; positivity
  have hrfast : Tendsto (fun (n:ℕ) ↦ sqrt (n:ℝ)*r n) atTop (𝓝 0) := by
    have H := hsfast.const_mul (C*R)
    simp only [mul_zero] at H
    apply H.congr'
    exact Eventually.of_forall fun n ↦ by dsimp [r]; ring
  have hsmall : Tendsto (fun n ↦ R*s n) atTop (𝓝 0) := by simpa using hs.const_mul R
  have hU := fast_only_uniform hp hv sample r hr hrpos hrfast (ε/2) (half_pos hε)
  have hsum := hm.add hU
  rw [zero_add] at hsum
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (tendsto_const_nhds (x:=(0:ℝ≥0∞))) hsum
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [hspos,hX,hsmall.eventually (Iio_mem_nhds hd),hsmall.eventually (Iio_mem_nhds hD)]
    with n hn hEq hsm hsm'
  refine (measure_mono (t:={w | ¬(m.estimate n w∈u.domain ∧
      IsMaxOn (sampleLogLikelihood sample (fun x j ↦ fixedCriterion p x (u.map j)) n w) u.domain (m.estimate n w))} ∪
    {w | ∃ h : V,‖h‖≤r n ∧ ε/2 ≤ |fullContrast sample n w h-joinContrast sample n w (h 0)|}) ?_).trans
    (measure_union_le _ _)
  rintro w ⟨hw,t,ht,hbad⟩
  by_contra hh
  simp only [mem_union,not_or,mem_setOf_eq,not_not] at hh
  have ht' (v : ℝ) (hv : |v|≤R) : |(p.2.1+s n*v)-p.2.1|≤R*s n := by
    rw [add_sub_cancel_left,abs_mul,abs_of_pos hn]
    nlinarith [mul_le_mul_of_nonneg_left hv hn.le]
  have htD : p.2.1+s n*t∈u.domain := hball (by
    rw [Metric.mem_ball,Real.dist_eq]
    exact (ht' t ht).trans_lt hsm')
  let A := u.map (m.estimate n w)-fixedTruth p
  let B := u.map (p.2.1+s n*t)-fixedTruth p
  have hA : ‖A‖≤r n := by
    dsimp [A]
    rw [hEq w]
    have H := hLip _ ((ht' (X n w) hw).trans_lt hsm)
    exact H.trans (by dsimp [r]; rw [mul_assoc]; exact mul_le_mul_of_nonneg_left (ht' (X n w) hw) hC.le)
  have hB : ‖B‖≤r n := by
    dsimp [B]
    have H := hLip _ ((ht' t ht).trans_lt hsm)
    exact H.trans (by dsimp [r]; rw [mul_assoc]; exact mul_le_mul_of_nonneg_left (ht' t ht) hC.le)
  have hA0 : A 0=s n*X n w := by
    simp [A,u.join,show fixedTruth p 0=p.2.1 from rfl,hEq w]
  have hB0 : B 0=s n*t := by
    simp [B,u.join,show fixedTruth p 0=p.2.1 from rfl]
  have hmax' : fullContrast sample n w B≤fullContrast sample n w A := by
    have H := hh.1.2 htD
    change sampleLogLikelihood sample (fun x j ↦ fixedCriterion p x (u.map j)) n w (p.2.1+s n*t)≤
      sampleLogLikelihood sample (fun x j ↦ fixedCriterion p x (u.map j)) n w (m.estimate n w) at H
    unfold fullContrast sampleLogLikelihood at *
    have hAe : fixedTruth p+A=u.map (m.estimate n w) := by dsimp [A]; abel
    have hBe : fixedTruth p+B=u.map (p.2.1+s n*t) := by dsimp [B]; abel
    rw [hAe,hBe,Finset.sum_sub_distrib,Finset.sum_sub_distrib]
    exact sub_le_sub_right H _
  have hErr (h : V) (hh' : ‖h‖≤r n) : |fullContrast sample n w h-joinContrast sample n w (h 0)|<ε/2 :=
    lt_of_not_ge (fun H ↦ hh.2 ⟨h,hh',H⟩)
  have hEA := abs_lt.mp (hErr A hA)
  have hEB := abs_lt.mp (hErr B hB)
  rw [hA0] at hEA
  rw [hB0] at hEB
  linarith

theorem fast_chart_critical_limit {p : Parameter} (hp : p∈SgedSubunit.domain) (hv : p.1=1/2)
    (u : JoinChart p) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x j ↦ fixedCriterion p x (u.map j)) u.domain m) :
    TendstoInDistribution (fun n w ↦ Endpoint.criticalRate n*(m.estimate n w-p.2.1)) atTop
      (fun z : ℝ ↦ z/joinCriticalI p 1) (fun _ ↦ P) (gaussianReal 0 (joinCriticalI p 1).toNNReal) := by
  let X (n : ℕ) (w : Ω) := Endpoint.criticalRate n*(m.estimate n w-p.2.1)
  have hX : ∀ᶠ n in atTop,∀ w,m.estimate n w=p.2.1+criticalStep n*X n w := by
    filter_upwards [Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop (0:ℝ))] with n hn w
    dsimp [criticalStep,X]
    field_simp [hn.ne']
    <;> ring
  apply critical_approx_join_limit hp hv sample X
    (fun n ↦ (((m.measurable_estimate n).sub_const _).const_mul _).aemeasurable) (critical_tight hp hv u sample m hm)
  exact chart_approx_join hp (by linarith) u sample m hm criticalStep
    (criticalStep_tendsto.mono_right nhdsWithin_le_nhds)
    (criticalStep_tendsto.eventually self_mem_nhdsWithin) critical_rootN_step_zero X hX

theorem fast_chart_subcritical_limit {p : Parameter} (hp : p∈SgedSubunit.domain) (hv : p.1<1/2)
    (u : JoinChart p) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x j ↦ fixedCriterion p x (u.map j)) u.domain m) :
    ∃ L : ProbabilityMeasure ℝ,FractionalArgmaxLaw (2*p.1+1) (RateupSubcriticalArgmax.sgedAmplitude p) L ∧
      TendstoInDistribution (fun (n:ℕ) w ↦ (n:ℝ)^((2*p.1+1)⁻¹)*(m.estimate n w-p.2.1))
        atTop id (fun _ ↦ P) (L:Measure ℝ) := by
  let X (n : ℕ) (w : Ω) := (n:ℝ)^((2*p.1+1)⁻¹)*(m.estimate n w-p.2.1)
  have hX : ∀ᶠ n in atTop,∀ w,m.estimate n w=p.2.1+subcriticalStep p.1 n*X n w := by
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn w
    have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    dsimp [subcriticalStep,X]
    rw [← mul_assoc,← rpow_add hn',neg_add_cancel,rpow_zero,one_mul]
    ring
  apply subcritical_approx_join_limit hp hv sample X
    (fun n ↦ (((m.measurable_estimate n).sub_const _).const_mul _).aemeasurable)
    (subcritical_tight hp hv u sample m hm)
  exact chart_approx_join hp hv.le u sample m hm (subcriticalStep p.1)
    ((subcriticalStep_tendsto hp.1).mono_right nhdsWithin_le_nhds)
    ((subcriticalStep_tendsto hp.1).eventually self_mem_nhdsWithin) (subcritical_rootN_step_zero hp.1 hv) X hX

end Asymptotics.RateupSgedFastChart
end
