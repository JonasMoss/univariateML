module

public import Asymptotics.Families.RateupSgedHeldFast
public import Asymptotics.Families.RateupSgedMark
public import Asymptotics.Families.HyperFaceRecoveryChart
import all Asymptotics.Families.CuspFamilyExperiment
import all Asymptotics.Families.RateupSgedMixedContrast
import all Asymptotics.Families.SgedFixedShapeJoint
import all Asymptotics.Families.RateupSgedShell
import all Asymptotics.Families.SgedFixedNormalizer
import all Asymptotics.Families.EmpiricalLinear

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace
namespace Asymptotics.RateupSgedMixedChart
open SgedSubunit Cusp RateupSgedMixedContrast RateupGlobalWindows
open SgedKernel (Parameter law)
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ) (n:=Fin 3)
variable {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E] [MeasurableSpace E] [BorelSpace E]
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- A local product coordinate system for fixed-shape SGED, with
the join itself fast and the reported nuisance parameter ordinary. -/
structure MixedChart (p : Parameter) (t₀ : E) where
  map : ℝ×E→V
  domain : Set (ℝ×E)
  measurable_map : Measurable map
  D : (ℝ×E)→L[ℝ] V
  differentiable_map : HasFDerivAt map D (p.2.1,t₀)
  truth : map (p.2.1,t₀)=fixedTruth p
  join : ∀ z,map z 0=z.1
  valid : ∀ z∈domain,map z∈fixedRateDomain
  near : domain∈𝓝 (p.2.1,t₀)
  inverse : V→E
  inverse_diff : DifferentiableAt ℝ inverse (fixedTruth p)
  inverse_eq : ∀ z∈domain,inverse (map z)=z.2

noncomputable def lifted {p : Parameter} {t₀ : E} (u : MixedChart p t₀)
    (m : EstimatorSequence Ω (ℝ×E)) : EstimatorSequence Ω V :=
  ⟨fun n ↦ u.map ∘ m.estimate n,fun n ↦ u.measurable_map.comp (m.measurable_estimate n)⟩

theorem lifted_fit {p : Parameter} {t₀ : E} (u : MixedChart p t₀) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω (ℝ×E))
    (hm : MaximizesInProbability sample (fun x z ↦ fixedCriterion p x (u.map z)) u.domain m) :
    MaximizesInProbability sample (fixedCriterion p) (u.map '' u.domain) (lifted u m) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro w hw hfit
  apply hw
  refine ⟨⟨m.estimate n w,hfit.1,rfl⟩,?_⟩
  rintro t ⟨z,hz,rfl⟩
  exact hfit.2 hz

noncomputable def joinEstimate (m : EstimatorSequence Ω (ℝ×E)) : EstimatorSequence Ω ℝ :=
  ⟨fun n w ↦ (m.estimate n w).1,fun n ↦ (m.measurable_estimate n).fst⟩

theorem rate_consistent {p : Parameter} (hp : p∈domain) {t₀ : E} (u : MixedChart p t₀)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ×E))
    (hm : MaximizesInProbability sample (fun x z ↦ fixedCriterion p x (u.map z)) u.domain m) :
    Consistent P (lifted u m).estimate (fixedTruth p) := by
  apply fixed_rate_consistent hp sample ?_ ?_ (lifted u m) (lifted_fit u sample m hm)
  · rintro _ ⟨z,hz,rfl⟩; exact u.valid z hz
  · exact ⟨_,mem_of_mem_nhds u.near,u.truth⟩

theorem join_consistent {p : Parameter} (hp : p∈domain) {t₀ : E} (u : MixedChart p t₀)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ×E))
    (hm : MaximizesInProbability sample (fun x z ↦ fixedCriterion p x (u.map z)) u.domain m) :
    Consistent P (joinEstimate m).estimate p.2.1 := by
  have h := consistent_map (rate_consistent hp u sample m hm)
    ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0).continuousAt)
  simpa [Consistent,lifted,joinEstimate,Function.comp_def,u.join,show fixedTruth p 0=p.2.1 from rfl] using h

theorem gauge_tight {p : Parameter} (hp : p∈domain) (hv : p.1≤1/2) {t₀ : E} (u : MixedChart p t₀)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ×E))
    (hm : MaximizesInProbability sample (fun x z ↦ fixedCriterion p x (u.map z)) u.domain m) :
    ∀ η : ℝ≥0∞,0<η→∃ M>0,∀ᶠ n : ℕ in atTop,
      P {w | M<(n:ℝ)*RateupSgedShell.gauge p (if p.1=1/2 then criticalGauge else fun r ↦ r^(2*p.1+1))
        ((lifted u m).estimate n w)}<η := by
  have hD : u.map '' u.domain⊆fixedRateDomain := by rintro _ ⟨z,hz,rfl⟩; exact u.valid z hz
  have ht : fixedTruth p∈u.map '' u.domain := ⟨_,mem_of_mem_nhds u.near,u.truth⟩
  by_cases h : p.1=1/2
  · simp only [h,ite_true]
    exact RateupSgedShell.fixed_critical_gauge_rate hp h sample hD ht (lifted u m) (lifted_fit u sample m hm)
  · simp only [h,ite_false]
    exact RateupSgedShell.fixed_subcritical_gauge_rate hp (lt_of_le_of_ne hv h) sample hD ht (lifted u m) (lifted_fit u sample m hm)

theorem join_pow_rate {p : Parameter} (hp : p∈domain) (hv : p.1<1/2) {t₀ : E} (u : MixedChart p t₀)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ×E))
    (hm : MaximizesInProbability sample (fun x z ↦ fixedCriterion p x (u.map z)) u.domain m) :
    ∀ η : ℝ≥0∞,0<η→∃ M>0,∀ᶠ n : ℕ in atTop,
      P {w | M<(n:ℝ)*|(m.estimate n w).1-p.2.1|^(2*p.1+1)}<η := by
  have H := gauge_tight hp hv.le u sample m hm
  simp only [hv.ne,ite_false] at H
  intro η hη
  obtain ⟨M,hM,h⟩ := H η hη
  refine ⟨M,hM,?_⟩
  filter_upwards [h] with n hn
  refine (measure_mono ?_).trans_lt hn
  intro w hw
  change M<(n:ℝ)*|(m.estimate n w).1-p.2.1|^(2*p.1+1) at hw
  change M<(n:ℝ)*RateupSgedShell.gauge p _ ((lifted u m).estimate n w)
  unfold RateupSgedShell.gauge
  simp only [PiLp.sub_apply,lifted,Function.comp_apply,u.join,show fixedTruth p 0=p.2.1 from rfl]
  nlinarith [mul_nonneg (Nat.cast_nonneg (α:=ℝ) n) (sq_nonneg (u.map (m.estimate n w) 1-fixedTruth p 1)),
    mul_nonneg (Nat.cast_nonneg (α:=ℝ) n) (sq_nonneg (u.map (m.estimate n w) 2-fixedTruth p 2))]

theorem join_critical_tight {p : Parameter} (hp : p∈domain) (hv : p.1=1/2) {t₀ : E} (u : MixedChart p t₀)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ×E))
    (hm : MaximizesInProbability sample (fun x z ↦ fixedCriterion p x (u.map z)) u.domain m) :
    BoundedInProbability P (fun n w ↦ Endpoint.criticalRate n*((m.estimate n w).1-p.2.1)) := by
  have H := gauge_tight hp hv.le u sample m hm
  simp only [hv,ite_true] at H
  apply criticalGauge_boundedInProbability (join_consistent hp u sample m hm)
  intro η hη
  obtain ⟨M,hM,h⟩ := H η hη
  refine ⟨M,hM,?_⟩
  filter_upwards [h] with n hn
  refine (measure_mono ?_).trans_lt hn
  intro w hw
  change M<(n:ℝ)*criticalGauge |(m.estimate n w).1-p.2.1| at hw
  change M<(n:ℝ)*RateupSgedShell.gauge p criticalGauge ((lifted u m).estimate n w)
  unfold RateupSgedShell.gauge
  simp only [PiLp.sub_apply,lifted,Function.comp_apply,u.join,show fixedTruth p 0=p.2.1 from rfl]
  nlinarith [mul_nonneg (Nat.cast_nonneg (α:=ℝ) n) (sq_nonneg (u.map (m.estimate n w) 1-fixedTruth p 1)),
    mul_nonneg (Nat.cast_nonneg (α:=ℝ) n) (sq_nonneg (u.map (m.estimate n w) 2-fixedTruth p 2))]

theorem rootN_join_small {p : Parameter} (hp : p∈domain) (hv : p.1≤1/2) {t₀ : E} (u : MixedChart p t₀)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ×E))
    (hm : MaximizesInProbability sample (fun x z ↦ fixedCriterion p x (u.map z)) u.domain m) :
    TendstoInMeasure P (fun (n:ℕ) w ↦ sqrt (n:ℝ)*((m.estimate n w).1-p.2.1)) atTop (fun _ ↦ 0) := by
  by_cases h : p.1=1/2
  · exact critical_rootN_negligible (m:=joinEstimate m) (join_critical_tight hp h u sample m hm)
  · have hv' := lt_of_le_of_ne hv h
    exact subcritical_rootN_negligible (m:=joinEstimate m) (by linarith [hp.1]) (by linarith)
      (join_pow_rate hp hv' u sample m hm)

theorem gauge_sq_le {p : Parameter} (hp : p∈domain) (hv : p.1≤1/2) {h : V} (hh : ‖h‖≤1) :
    ‖h‖^2≤RateupSgedShell.gauge p (if p.1=1/2 then criticalGauge else fun r ↦ r^(2*p.1+1)) (fixedTruth p+h) := by
  have h0 : |h 0|≤1 := (by simpa [Real.norm_eq_abs] using PiLp.norm_apply_le h 0 : |h 0|≤‖h‖).trans hh
  have hsq : ‖h‖^2=h 0^2+h 1^2+h 2^2 := by
    rw [EuclideanSpace.norm_eq,sq_sqrt (by positivity)]
    simp [Fin.sum_univ_three,Real.norm_eq_abs,sq_abs]
  have he : fixedTruth p+h-fixedTruth p=h := by abel
  rw [RateupSgedShell.gauge,he,hsq]
  have H : h 0^2≤(if p.1=1/2 then criticalGauge else fun r ↦ r^(2*p.1+1)) |h 0| := by
    by_cases hc : p.1=1/2
    · simp only [hc,ite_true,criticalGauge]
      rw [sq_abs]
      have hlog : log |h 0|≤0 := log_nonpos (abs_nonneg _) h0
      nlinarith [mul_nonneg (sq_nonneg (h 0)) (neg_nonneg.mpr hlog)]
    · simp only [hc,ite_false]
      by_cases hzero : h 0=0
      · simp [hzero,zero_rpow (by linarith [hp.1] : 2*p.1+1≠0)]
      · rw [← sq_abs,← rpow_natCast]
        exact rpow_le_rpow_of_exponent_ge (abs_pos.mpr hzero) h0 (by norm_num; linarith)
  linarith

theorem rate_rootN_tight {p : Parameter} (hp : p∈domain) (hv : p.1≤1/2) {t₀ : E} (u : MixedChart p t₀)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ×E))
    (hm : MaximizesInProbability sample (fun x z ↦ fixedCriterion p x (u.map z)) u.domain m) :
    BoundedInProbability P (rootNError (lifted u m).estimate (fixedTruth p)) := by
  have hg := gauge_tight hp hv u sample m hm
  have hc := rate_consistent hp u sample m hm
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨M,hM,hMt⟩ := hg (η/2) hη2
  refine ⟨sqrt M,sqrt_nonneg _,?_⟩
  have hct := (tendstoInMeasure_iff_dist.mp hc 1 one_pos).eventually (Iio_mem_nhds hη2)
  filter_upwards [hMt,hct] with n hn hn'
  let h (w : Ω) := (lifted u m).estimate n w-fixedTruth p
  refine ((measure_mono (t:={w | M<(n:ℝ)*RateupSgedShell.gauge p
      (if p.1=1/2 then criticalGauge else fun r ↦ r^(2*p.1+1)) ((lifted u m).estimate n w)}∪
      {w | 1≤dist ((lifted u m).estimate n w) (fixedTruth p)}) ?_).trans (measure_union_le _ _)).trans_lt
      ((ENNReal.add_lt_add hn hn').trans_eq (ENNReal.add_halves η))
  intro w hw
  by_cases hh : ‖h w‖≤1
  · left
    have H := gauge_sq_le hp hv hh
    have he : fixedTruth p+h w=(lifted u m).estimate n w := by dsimp [h]; abel
    rw [he] at H
    change sqrt M<‖rootNError (lifted u m).estimate (fixedTruth p) n w‖ at hw
    rw [rootNError,norm_smul,Real.norm_of_nonneg (sqrt_nonneg _)] at hw
    have hlt : (sqrt M)^2<(sqrt (n:ℝ)*‖(lifted u m).estimate n w-fixedTruth p‖)^2 := by
      nlinarith [mul_pos (sub_pos.mpr hw) (show 0<sqrt (n:ℝ)*‖(lifted u m).estimate n w-fixedTruth p‖+sqrt M by linarith [sqrt_nonneg M])]
    rw [sq_sqrt hM.le,mul_pow,sq_sqrt (by positivity)] at hlt
    exact hlt.trans_le (mul_le_mul_of_nonneg_left H (Nat.cast_nonneg _))
  · right
    change 1≤dist ((lifted u m).estimate n w) (fixedTruth p)
    rw [dist_eq_norm]
    exact (lt_of_not_ge hh).le

theorem nuisance_tight {p : Parameter} (hp : p∈domain) (hv : p.1≤1/2) {t₀ : E} (u : MixedChart p t₀)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ×E))
    (hm : MaximizesInProbability sample (fun x z ↦ fixedCriterion p x (u.map z)) u.domain m) :
    BoundedInProbability P (fun (n:ℕ) w ↦ sqrt (n:ℝ) • ((m.estimate n w).2-t₀)) := by
  have H := HyperFaceRecoveryChart.differentiable_tight u.inverse_diff (rate_rootN_tight hp hv u sample m hm)
  have h0 : u.inverse (fixedTruth p)=t₀ := by rw [← u.truth,u.inverse_eq _ (mem_of_mem_nhds u.near)]
  rw [h0] at H
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hRt⟩ := H (η/2) hη2
  refine ⟨R,hR,?_⟩
  filter_upwards [hRt,hm.eventually (Iio_mem_nhds hη2)] with n hn hn'
  refine ((measure_mono (t:={w | R<‖rootNError (fun n w ↦ u.inverse ((lifted u m).estimate n w)) t₀ n w‖}∪
    {w | ¬(m.estimate n w∈u.domain ∧ IsMaxOn (sampleLogLikelihood sample (fun x z ↦ fixedCriterion p x (u.map z)) n w)
      u.domain (m.estimate n w))}) ?_).trans (measure_union_le _ _)).trans_lt
      ((ENNReal.add_lt_add hn hn').trans_eq (ENNReal.add_halves η))
  intro w hw
  by_cases hfit : m.estimate n w∈u.domain ∧ IsMaxOn (sampleLogLikelihood sample
    (fun x z ↦ fixedCriterion p x (u.map z)) n w) u.domain (m.estimate n w)
  · left
    change R<‖sqrt (n:ℝ) • (u.inverse (u.map (m.estimate n w))-t₀)‖
    rw [u.inverse_eq _ hfit.1]
    exact hw
  · exact Or.inr hfit

noncomputable def localPoint {p : Parameter} {t₀ : E} (u : MixedChart p t₀)
    (s : ℕ→ℝ) (n : ℕ) (x : ℝ) (y : E) :=
  (p.2.1+s n*x,t₀+(sqrt (n:ℝ))⁻¹ • y)

noncomputable def tangent {p : Parameter} {t₀ : E} (u : MixedChart p t₀) (y : E) :=
  u.D (0,y)

theorem tangent_bound {p : Parameter} {t₀ : E} (u : MixedChart p t₀) (y : E) :
    ‖tangent u y‖≤‖u.D‖*‖y‖ := by
  unfold tangent
  simpa [Prod.norm_def,max_eq_right (norm_nonneg y)] using u.D.le_opNorm ((0:ℝ),y)

theorem local_chart_linear {p : Parameter} {t₀ : E} (u : MixedChart p t₀)
    (s : ℕ→ℝ) (hs : Tendsto s atTop (𝓝 0)) (hspos : ∀ᶠ n : ℕ in atTop,0<s n)
    (hsfast : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)*s n) atTop (𝓝 0))
    (R : ℝ) (hR : 0<R) (ε : ℝ) (hε : 0<ε) :
    ∀ᶠ n : ℕ in atTop,∀ x : ℝ, |x|≤R→∀ y : E,‖y‖≤R→
      localPoint u s n x y∈u.domain ∧
      ‖sqrt (n:ℝ) • (u.map (localPoint u s n x y)-fixedTruth p)-tangent u y‖<ε := by
  obtain ⟨d,hd,hball⟩ := Metric.mem_nhds_iff.mp u.near
  obtain ⟨δ,hδ,hrem⟩ := Metric.mem_nhds_iff.mp
    ((Asymptotics.isLittleO_iff.mp u.differentiable_map.isLittleO) (show 0<ε/(4*R) by positivity))
  have hsqrt : Tendsto (fun n : ℕ ↦ (sqrt (n:ℝ))⁻¹) atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  have hsmall₁ : Tendsto (fun n ↦ s n*R) atTop (𝓝 0) := by simpa using hs.mul_const R
  have hsmall₂ : Tendsto (fun (n:ℕ) ↦ (sqrt (n:ℝ))⁻¹*R) atTop (𝓝 0) := by simpa using hsqrt.mul_const R
  have hfast : Tendsto (fun (n:ℕ) ↦ ‖u.D‖*(sqrt (n:ℝ)*s n)*R) atTop (𝓝 0) := by
    simpa using (hsfast.const_mul ‖u.D‖).mul_const R
  filter_upwards [eventually_gt_atTop (0:ℕ),hspos,hsfast.eventually (Iio_mem_nhds one_pos),
    hsmall₁.eventually (Iio_mem_nhds (lt_min hd hδ)),hsmall₂.eventually (Iio_mem_nhds (lt_min hd hδ)),
    hfast.eventually (Iio_mem_nhds (half_pos hε))] with n hn hsn hsf hsmall₁ hsmall₂ hf x hx y hy
  let b := localPoint u s n x y
  let z := (p.2.1,t₀)
  have hsn' : 0<sqrt (n:ℝ) := sqrt_pos_of_pos (by exact_mod_cast hn)
  have he : b-z=(s n*x,(sqrt (n:ℝ))⁻¹ • y) := by
    ext <;> simp [b,z,localPoint]
  have hn' : ‖b-z‖≤max (s n*R) ((sqrt (n:ℝ))⁻¹*R) := by
    rw [he,Prod.norm_def,Real.norm_eq_abs,abs_mul,abs_of_pos hsn,norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hsn'.le)]
    exact max_le_max (mul_le_mul_of_nonneg_left hx hsn.le) (mul_le_mul_of_nonneg_left hy (inv_nonneg.mpr hsn'.le))
  have hnear : ‖b-z‖<min d δ := hn'.trans_lt (max_lt hsmall₁ hsmall₂)
  have hb : b∈u.domain := hball (by rw [Metric.mem_ball,dist_eq_norm]; exact hnear.trans_le (min_le_left _ _))
  refine ⟨hb,?_⟩
  have hdist : sqrt (n:ℝ)*‖b-z‖≤R := by
    have H := mul_le_mul_of_nonneg_left hn' hsn'.le
    have h1 : sqrt (n:ℝ)*(s n*R)≤R := by nlinarith [mul_le_mul_of_nonneg_right hsf.le hR.le]
    have h2 : sqrt (n:ℝ)*((sqrt (n:ℝ))⁻¹*R)≤R := by rw [← mul_assoc,mul_inv_cancel₀ hsn'.ne',one_mul]
    rcases le_total (s n*R) ((sqrt (n:ℝ))⁻¹*R) with hh|hh
    · rw [max_eq_right hh] at H; exact H.trans h2
    · rw [max_eq_left hh] at H; exact H.trans h1
  have H := hrem (show b∈Metric.ball z δ by rw [Metric.mem_ball,dist_eq_norm]; exact hnear.trans_le (min_le_right _ _))
  change ‖u.map b-u.map z-u.D (b-z)‖≤ε/(4*R)*‖b-z‖ at H
  rw [show u.map z=fixedTruth p from u.truth] at H
  have hscale : ‖sqrt (n:ℝ) • (u.map b-fixedTruth p-u.D (b-z))‖≤ε/4 := by
    rw [norm_smul,Real.norm_of_nonneg hsn'.le]
    calc
      _≤sqrt (n:ℝ)*(ε/(4*R)*‖b-z‖) := mul_le_mul_of_nonneg_left H hsn'.le
      _=ε/(4*R)*(sqrt (n:ℝ)*‖b-z‖) := by ring
      _≤ε/(4*R)*R := mul_le_mul_of_nonneg_left hdist (by positivity)
      _=ε/4 := by field_simp [hR.ne']
  have hDe : sqrt (n:ℝ) • u.D (b-z)-tangent u y=u.D (sqrt (n:ℝ)*(s n*x),0) := by
    rw [he,← map_smul]
    have h : sqrt (n:ℝ) • (s n*x,(sqrt (n:ℝ))⁻¹ • y)=(sqrt (n:ℝ)*(s n*x),y) := by
      ext <;> simp [smul_smul,hsn'.ne',smul_eq_mul]
    rw [h]
    unfold tangent
    rw [← map_sub]
    congr 1
    ext <;> simp
  have hDnorm : ‖u.D (sqrt (n:ℝ)*(s n*x),0)‖<ε/2 := by
    have H := u.D.le_opNorm (sqrt (n:ℝ)*(s n*x),0)
    simp only [Prod.norm_def,norm_zero,max_eq_left (norm_nonneg _),Real.norm_eq_abs,abs_mul,abs_of_pos hsn',abs_of_pos hsn] at H
    rw [max_eq_left (by positivity : 0≤sqrt (n:ℝ)*(s n*|x|))] at H
    apply H.trans_lt
    calc
      _ = ‖u.D‖*(sqrt (n:ℝ)*s n)*|x| := by ring
      _ ≤ ‖u.D‖*(sqrt (n:ℝ)*s n)*R := by gcongr
      _ < _ := hf
  change ‖sqrt (n:ℝ) • (u.map b-fixedTruth p)-tangent u y‖<ε
  have he' : sqrt (n:ℝ) • (u.map b-fixedTruth p)-tangent u y=
      sqrt (n:ℝ) • (u.map b-fixedTruth p-u.D (b-z))+
        (sqrt (n:ℝ) • u.D (b-z)-tangent u y) := by simp only [smul_sub]; abel
  rw [he',hDe]
  exact (norm_add_le _ _).trans_lt (by linarith)

noncomputable def sideScores {p : Parameter} (sample : IIDSample P (law p)) (n : ℕ) (w : Ω) :=
  (Chaining.centeredSum sample (halfRateScore p true) n w,
    Chaining.centeredSum sample (halfRateScore p false) n w)

noncomputable def widthQ (p : Parameter) (S : ℝ×ℝ) (h : V) :=
  h 1*S.1+h 2*S.2+⟪op (normHessian p) h,h⟫/2

theorem widthQ_continuous (p : Parameter) : Continuous (fun z : (ℝ×ℝ)×V ↦ widthQ p z.1 z.2) := by
  unfold widthQ
  fun_prop

theorem widthQuadratic_eq {p : Parameter} (sample : IIDSample P (law p)) (n : ℕ) (w : Ω) (h : V) :
    widthQuadratic sample n w h=widthQ p (sideScores sample n w) (sqrt (n:ℝ) • h) := by
  unfold widthQuadratic widthQ sideScores
  simp only [PiLp.smul_apply,smul_eq_mul,map_smul,real_inner_smul_left,real_inner_smul_right]
  rw [← mul_assoc (sqrt (n:ℝ)),← pow_two,sq_sqrt (Nat.cast_nonneg _)]

theorem side_score_tight {p : Parameter} (hp : p∈domain) (sample : IIDSample P (law p)) :
    BoundedInProbability P (sideScores sample) := by
  let := probability hp
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have hex (l : Bool) : ∃ A>0, ENNReal.ofReal (∫ x,(halfRateScore p l x)^2 ∂law p)/ENNReal.ofReal A^2<η/2 := by
    let C := ∫ x,(halfRateScore p l x)^2 ∂law p
    have H : Tendsto (fun a : ℝ ↦ C/a^2) atTop (𝓝 0) := by
      have H := (tendsto_inv_atTop_zero.comp (tendsto_pow_atTop (by norm_num : (2:ℕ)≠0))).const_mul C
      simpa [div_eq_mul_inv] using H
    have H' : Tendsto (fun a : ℝ ↦ ENNReal.ofReal (C/a^2)) atTop (𝓝 0) := by
      simpa [Function.comp_def] using ENNReal.continuous_ofReal.continuousAt.tendsto.comp H
    obtain ⟨A,hA,hA'⟩ := ((eventually_gt_atTop (0:ℝ)).and (H'.eventually (Iio_mem_nhds hη2))).exists
    refine ⟨A,hA,?_⟩
    change ENNReal.ofReal C/ENNReal.ofReal A^2<η/2
    rw [← ENNReal.ofReal_pow hA.le,← ENNReal.ofReal_div_of_pos (sq_pos_of_pos hA)]
    exact hA'
  obtain ⟨A,hA,hA'⟩ := hex true
  obtain ⟨B,hB,hB'⟩ := hex false
  have hm (l : Bool) : Measurable (halfRateScore p l) := by
    unfold halfRateScore
    exact measurable_const.sub (halfPower_measurable p l p.1)
  refine ⟨max A B,hA.le.trans (le_max_left _ _),Eventually.of_forall fun n ↦ ?_⟩
  have h₁ := (Chaining.centeredSum_tail sample (hm true) (halfRateScore_memLp hp true) n hA).trans_lt hA'
  have h₂ := (Chaining.centeredSum_tail sample (hm false) (halfRateScore_memLp hp false) n hB).trans_lt hB'
  refine ((measure_mono (t:={w | A≤|Chaining.centeredSum sample (halfRateScore p true) n w|}∪
      {w | B≤|Chaining.centeredSum sample (halfRateScore p false) n w|}) ?_).trans (measure_union_le _ _)).trans_lt
      ((ENNReal.add_lt_add h₁ h₂).trans_eq (ENNReal.add_halves η))
  intro w hw
  change max A B<‖sideScores sample n w‖ at hw
  rw [Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs] at hw
  rcases lt_max_iff.mp hw with h|h
  · exact Or.inl ((le_max_left _ _).trans h.le)
  · exact Or.inr ((le_max_right _ _).trans h.le)

noncomputable def nuisanceQ {p : Parameter} {t₀ : E} (u : MixedChart p t₀) (sample : IIDSample P (law p))
    (n : ℕ) (w : Ω) (y : E) := widthQ p (sideScores sample n w) (tangent u y)

noncomputable def chartContrast {p : Parameter} {t₀ : E} (u : MixedChart p t₀) (sample : IIDSample P (law p))
    (s : ℕ→ℝ) (n : ℕ) (w : Ω) (x : ℝ) (y : E) :=
  fullContrast sample n w (u.map (localPoint u s n x y)-fixedTruth p)

/-- The constrained mixed-rate local experiment separates uniformly
into the cusp join criterion and the ordinary tangent quadratic. -/
theorem mixed_chart_uniform {p : Parameter} (hp : p∈domain) (hv : p.1≤1/2) {t₀ : E}
    (u : MixedChart p t₀) (sample : IIDSample P (law p))
    (s : ℕ→ℝ) (hs : Tendsto s atTop (𝓝 0)) (hspos : ∀ᶠ n : ℕ in atTop,0<s n)
    (hsfast : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)*s n) atTop (𝓝 0))
    (R : ℝ) (hR : 0<R) (ε : ℝ) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ (x : ℝ) (y : E), |x|≤R ∧ ‖y‖≤R ∧
      ε ≤ |chartContrast u sample s n w x y-joinContrast sample n w (s n*x)-nuisanceQ u sample n w y|})
      atTop (𝓝 0) := by
  let T := ‖u.D‖*R+1
  have hT : 0<T := by dsimp [T]; positivity
  let r (n : ℕ) := R*s n
  have hr : Tendsto r atTop (𝓝 0) := by simpa [r] using hs.const_mul R
  have hrp : ∀ᶠ n in atTop,0<r n := hspos.mono fun n hn ↦ mul_pos hR hn
  have hrf : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)*r n) atTop (𝓝 0) := by
    have H := hsfast.const_mul R
    rw [mul_zero] at H
    apply H.congr'
    exact Eventually.of_forall fun n ↦ by dsimp [r]; ring
  have hmain := uniform_mixed_remainder hp hv sample r hr hrp hrf T hT (ε/2) (half_pos hε)
  refine tendsto_order.2 ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le bot_le,?_⟩
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨B,hB,hBt⟩ := side_score_tight hp sample (η/2) hη2
  have huc := ((isCompact_closedBall (0:ℝ×ℝ) B).prod (isCompact_closedBall (0:V) T)).uniformContinuousOn_of_continuous
    (widthQ_continuous p).continuousOn
  obtain ⟨δ,hδ,hrel⟩ := Metric.uniformContinuousOn_iff.mp huc (ε/2) (half_pos hε)
  filter_upwards [eventually_gt_atTop (0:ℕ),hspos,hBt,hmain.eventually (Iio_mem_nhds hη2),
    local_chart_linear u s hs hspos hsfast R hR (min δ 1) (lt_min hδ one_pos)] with n hn hsn htail hfail hlin
  refine ((measure_mono (t:={w | B<‖sideScores sample n w‖}∪
      {w | ∃ h : V,‖h‖≤T/sqrt (n:ℝ) ∧ |h 0|≤r n ∧
        ε/2 ≤ |fullContrast sample n w h-joinContrast sample n w (h 0)-widthQuadratic sample n w h|}) ?_).trans
      (measure_union_le _ _)).trans_lt ((ENNReal.add_lt_add htail hfail).trans_eq (ENNReal.add_halves η))
  rintro w ⟨x,y,hx,hy,hbad⟩
  by_contra hnot
  simp only [mem_union,mem_setOf_eq,not_or,not_lt] at hnot
  let h := u.map (localPoint u s n x y)-fixedTruth p
  let z := sqrt (n:ℝ) • h
  let a := tangent u y
  have H := (hlin x hx y hy).2
  change ‖z-a‖<min δ 1 at H
  have ha : ‖a‖≤‖u.D‖*R := (tangent_bound u y).trans (mul_le_mul_of_nonneg_left hy (norm_nonneg _))
  have hz : ‖z‖≤T := by
    have hh := norm_le_insert' z a
    dsimp [T]
    linarith [H.trans_le (min_le_right _ _)]
  have hs' : 0<sqrt (n:ℝ) := sqrt_pos_of_pos (by exact_mod_cast hn)
  have hh : ‖h‖≤T/sqrt (n:ℝ) := by
    apply (le_div_iff₀ hs').mpr
    simpa [z,norm_smul,Real.norm_of_nonneg hs'.le,mul_comm] using hz
  have h0 : h 0=s n*x := by simp [h,localPoint,u.join,show fixedTruth p 0=p.2.1 from rfl]
  have hjoin : |h 0|≤r n := by rw [h0,abs_mul,abs_of_pos hsn]; dsimp [r]; nlinarith [mul_le_mul_of_nonneg_left hx hsn.le]
  have hmain' : |fullContrast sample n w h-joinContrast sample n w (h 0)-widthQuadratic sample n w h|<ε/2 :=
    lt_of_not_ge (fun H ↦ hnot.2 ⟨h,hh,hjoin,H⟩)
  have hQ := hrel (x:=(sideScores sample n w,z)) ⟨by simpa using hnot.1,by simpa using hz⟩
    (y:=(sideScores sample n w,a)) ⟨by simpa using hnot.1,by simpa using ha.trans (show ‖u.D‖*R≤T by dsimp [T]; linarith)⟩
    (by rw [Prod.dist_eq,dist_self,max_lt_iff,dist_eq_norm]; exact ⟨hδ,H.trans_le (min_le_left _ _)⟩)
  rw [Real.dist_eq] at hQ
  rw [widthQuadratic_eq,h0] at hmain'
  change |fullContrast sample n w h-joinContrast sample n w (s n*x)-widthQ p (sideScores sample n w) a|≥ε at hbad
  have he : fullContrast sample n w h-joinContrast sample n w (s n*x)-widthQ p (sideScores sample n w) a=
      (fullContrast sample n w h-joinContrast sample n w (s n*x)-widthQ p (sideScores sample n w) z)+
        (widthQ p (sideScores sample n w) z-widthQ p (sideScores sample n w) a) := by ring
  rw [he] at hbad
  have H' := abs_add_le (fullContrast sample n w h-joinContrast sample n w (s n*x)-widthQ p (sideScores sample n w) z)
    (widthQ p (sideScores sample n w) z-widthQ p (sideScores sample n w) a)
  change |fullContrast sample n w h-joinContrast sample n w (s n*x)-widthQ p (sideScores sample n w) z|<ε/2 at hmain'
  linarith

noncomputable def localNuisance {t₀ : E} (m : EstimatorSequence Ω (ℝ×E)) (n : ℕ) (w : Ω) :=
  sqrt (n:ℝ) • ((m.estimate n w).2-t₀)

theorem scaled_point_eq {p : Parameter} {t₀ : E} (u : MixedChart p t₀)
    (s : ℕ→ℝ) (m : EstimatorSequence Ω (ℝ×E)) (X : ℕ→Ω→ℝ)
    (hX : ∀ᶠ n in atTop,∀ w,(m.estimate n w).1=p.2.1+s n*X n w) :
    ∀ᶠ n in atTop,∀ w,m.estimate n w=localPoint u s n (X n w) (localNuisance (t₀:=t₀) m n w) := by
  filter_upwards [hX,eventually_gt_atTop (0:ℕ)] with n hn hn' w
  have hs : sqrt (n:ℝ)≠0 := sqrt_ne_zero'.mpr (by exact_mod_cast hn')
  refine Prod.ext (hn w) ?_
  simp [localPoint,localNuisance,smul_smul,hs]

theorem mixed_approx_fit {p : Parameter} (hp : p∈domain) (hv : p.1≤1/2) {t₀ : E}
    (u : MixedChart p t₀) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ×E))
    (hm : MaximizesInProbability sample (fun x z ↦ fixedCriterion p x (u.map z)) u.domain m)
    (s : ℕ→ℝ) (hs : Tendsto s atTop (𝓝 0)) (hspos : ∀ᶠ n in atTop,0<s n)
    (hsfast : Tendsto (fun (n:ℕ) ↦ sqrt (n:ℝ)*s n) atTop (𝓝 0))
    (X : ℕ→Ω→ℝ) (hX : ∀ᶠ n in atTop,∀ w,(m.estimate n w).1=p.2.1+s n*X n w)
    (R : ℝ) (hR : 0<R) (ε : ℝ) (hε : 0<ε) :
    let Y := localNuisance (t₀:=t₀) m
    Tendsto (fun n ↦ P {w | |X n w|≤R ∧ ‖Y n w‖≤R ∧ ∃ (x : ℝ) (y : E), |x|≤R ∧ ‖y‖≤R ∧
      joinContrast sample n w (s n*X n w)+nuisanceQ u sample n w (Y n w)+ε<
        joinContrast sample n w (s n*x)+nuisanceQ u sample n w y}) atTop (𝓝 0) := by
  let Y := localNuisance (t₀:=t₀) m
  have hU := mixed_chart_uniform hp hv u sample s hs hspos hsfast R hR (ε/2) (half_pos hε)
  have hsum := hm.add hU
  rw [zero_add] at hsum
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (tendsto_const_nhds (x:=(0:ℝ≥0∞))) hsum
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [scaled_point_eq u s m X hX,local_chart_linear u s hs hspos hsfast R hR 1 one_pos] with n he hvalid
  refine (measure_mono (t:={w | ¬(m.estimate n w∈u.domain ∧
      IsMaxOn (sampleLogLikelihood sample (fun x z ↦ fixedCriterion p x (u.map z)) n w) u.domain (m.estimate n w))}∪
      {w | ∃ (x : ℝ) (y : E), |x|≤R ∧ ‖y‖≤R ∧ ε/2 ≤
        |chartContrast u sample s n w x y-joinContrast sample n w (s n*x)-nuisanceQ u sample n w y|}) ?_).trans
    (measure_union_le _ _)
  rintro w ⟨hx,hy,x,y,hx',hy',hbad⟩
  by_contra hn
  simp only [mem_union,mem_setOf_eq,not_or,not_not] at hn
  have H := hn.1.2 (hvalid x hx' y hy').1
  have hfit : chartContrast u sample s n w x y≤chartContrast u sample s n w (X n w) (Y n w) := by
    unfold chartContrast fullContrast
    have hh (z : ℝ×E) : fixedTruth p+(u.map z-fixedTruth p)=u.map z := by abel
    rw [hh,hh,← he w,Finset.sum_sub_distrib,Finset.sum_sub_distrib]
    exact sub_le_sub_right H _
  have hU' (x : ℝ) (hx : |x|≤R) (y : E) (hy : ‖y‖≤R) :
      |chartContrast u sample s n w x y-joinContrast sample n w (s n*x)-nuisanceQ u sample n w y|<ε/2 :=
    lt_of_not_ge (fun H ↦ hn.2 ⟨x,y,hx,hy,H⟩)
  have h1 := abs_lt.mp (hU' x hx' y hy')
  have h2 := abs_lt.mp (hU' (X n w) hx (Y n w) hy)
  change joinContrast sample n w (s n*X n w)+nuisanceQ u sample n w (Y n w)+ε<
    joinContrast sample n w (s n*x)+nuisanceQ u sample n w y at hbad
  linarith

theorem mixed_approx_join {p : Parameter} (hp : p∈domain) (hv : p.1≤1/2) {t₀ : E}
    (u : MixedChart p t₀) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ×E))
    (hm : MaximizesInProbability sample (fun x z ↦ fixedCriterion p x (u.map z)) u.domain m)
    (s : ℕ→ℝ) (hs : Tendsto s atTop (𝓝 0)) (hspos : ∀ᶠ n in atTop,0<s n)
    (hsfast : Tendsto (fun (n:ℕ) ↦ sqrt (n:ℝ)*s n) atTop (𝓝 0))
    (X : ℕ→Ω→ℝ) (hX : ∀ᶠ n in atTop,∀ w,(m.estimate n w).1=p.2.1+s n*X n w) :
    ∀ R>0,∀ ε>0,Tendsto (fun n ↦ P {w | |X n w|≤R ∧ ∃ t : ℝ, |t|≤R ∧
      joinContrast sample n w (s n*X n w)+ε<joinContrast sample n w (s n*t)}) atTop (𝓝 0) := by
  intro R hR ε hε
  let Y := localNuisance (t₀:=t₀) m
  have ht := nuisance_tight hp hv u sample m hm
  refine tendsto_order.2 ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le bot_le,?_⟩
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨B,hB,hBt⟩ := ht (η/2) hη2
  let T := max R B+1
  have hT : 0<T := by dsimp [T]; linarith [le_max_left R B]
  have hT' : R≤T := by dsimp [T]; linarith [le_max_left R B]
  have hT'' : B≤T := by dsimp [T]; linarith [le_max_right R B]
  have H := mixed_approx_fit hp hv u sample m hm s hs hspos hsfast X hX T hT ε hε
  filter_upwards [hBt,H.eventually (Iio_mem_nhds hη2)] with n hn hh
  refine ((measure_mono (t:={w | B<‖Y n w‖}∪
      {w | |X n w|≤T ∧ ‖Y n w‖≤T ∧ ∃ (x : ℝ) (y : E), |x|≤T ∧ ‖y‖≤T ∧
        joinContrast sample n w (s n*X n w)+nuisanceQ u sample n w (Y n w)+ε<
          joinContrast sample n w (s n*x)+nuisanceQ u sample n w y}) ?_).trans
      (measure_union_le _ _)).trans_lt ((ENNReal.add_lt_add hn hh).trans_eq (ENNReal.add_halves η))
  rintro w ⟨hx,t,ht',hbad⟩
  by_cases hY : B<‖Y n w‖
  · exact Or.inl hY
  · right
    have hy := (le_of_not_gt hY).trans hT''
    exact ⟨hx.trans hT',hy,t,Y n w,ht'.trans hT',hy,by linarith⟩

theorem nuisance_approx_linearization {p : Parameter} (hp : p∈domain) (hv : p.1≤1/2) {t₀ : E}
    (u : MixedChart p t₀) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ×E))
    (hm : MaximizesInProbability sample (fun x z ↦ fixedCriterion p x (u.map z)) u.domain m)
    (s : ℕ→ℝ) (hs : Tendsto s atTop (𝓝 0)) (hspos : ∀ᶠ n in atTop,0<s n)
    (hsfast : Tendsto (fun (n:ℕ) ↦ sqrt (n:ℝ)*s n) atTop (𝓝 0))
    (X : ℕ→Ω→ℝ) (hX : ∀ᶠ n in atTop,∀ w,(m.estimate n w).1=p.2.1+s n*X n w)
    (ht : BoundedInProbability P X) (b : ℕ→Ω→E) (hb : BoundedInProbability P b)
    {c : ℝ} (hc : 0<c)
    (hquad : ∀ n w y,c*‖y-b n w‖^2≤nuisanceQ u sample n w (b n w)-nuisanceQ u sample n w y) :
    TendstoInMeasure P (fun n w ↦ localNuisance (t₀:=t₀) m n w-b n w) atTop (fun _ ↦ 0) := by
  let Y := localNuisance (t₀:=t₀) m
  have hY := nuisance_tight hp hv u sample m hm
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le bot_le,?_⟩
  intro η hη
  let η' := min 1 η/4
  have hη' : 0<η' := ENNReal.div_pos (lt_min (by norm_num) hη).ne' (by norm_num)
  obtain ⟨A,hA,hAt⟩ := ht η' hη'
  obtain ⟨B,hB,hBt⟩ := hY η' hη'
  obtain ⟨C,hC,hCt⟩ := hb η' hη'
  let T := max A (max B C)+1
  have hT : 0<T := by dsimp [T]; linarith [le_max_left A (max B C)]
  have hTA : A≤T := by dsimp [T]; linarith [le_max_left A (max B C)]
  have hTB : B≤T := by dsimp [T]; linarith [le_max_left B C,le_max_right A (max B C)]
  have hTC : C≤T := by dsimp [T]; linarith [le_max_right B C,le_max_right A (max B C)]
  let δ := c*ε^2/2
  have hδ : 0<δ := by dsimp [δ]; positivity
  have H := mixed_approx_fit hp hv u sample m hm s hs hspos hsfast X hX T hT δ hδ
  filter_upwards [hAt,hBt,hCt,H.eventually (Iio_mem_nhds hη')] with n hn hBn hCn hfail
  let E₁ := {w | A<‖X n w‖}
  let E₂ := {w | B<‖Y n w‖}
  let E₃ := {w | C<‖b n w‖}
  let E₄ := {w | |X n w|≤T ∧ ‖Y n w‖≤T ∧ ∃ (x : ℝ) (y : E), |x|≤T ∧ ‖y‖≤T ∧
    joinContrast sample n w (s n*X n w)+nuisanceQ u sample n w (Y n w)+δ<
      joinContrast sample n w (s n*x)+nuisanceQ u sample n w y}
  have hsub : {w | ε≤‖Y n w-b n w-0‖}⊆((E₁∪E₂)∪E₃)∪E₄ := by
    intro w hw
    by_contra hw'
    simp only [mem_union,not_or] at hw'
    have hx : |X n w|≤T := (by simpa [E₁,Real.norm_eq_abs,not_lt] using hw'.1.1.1 : |X n w|≤A).trans hTA
    have hy : ‖Y n w‖≤T := (by simpa [E₂,not_lt] using hw'.1.1.2 : ‖Y n w‖≤B).trans hTB
    have hb' : ‖b n w‖≤T := (by simpa [E₃,not_lt] using hw'.1.2 : ‖b n w‖≤C).trans hTC
    have H := hquad n w (Y n w)
    change ε≤‖Y n w-b n w-0‖ at hw
    rw [sub_zero] at hw
    have hsq := pow_le_pow_left₀ hε.le hw 2
    apply hw'.2
    refine ⟨hx,hy,X n w,b n w,hx,hb',?_⟩
    dsimp [δ]
    nlinarith [mul_le_mul_of_nonneg_left hsq hc.le,mul_pos hc (sq_pos_of_pos hε)]
  have htail : P {w | ε≤‖Y n w-b n w-0‖}≤P E₁+P E₂+P E₃+P E₄ :=
    (measure_mono hsub).trans ((measure_union_le _ _).trans
      (add_le_add ((measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl)) le_rfl))
  have H' : P E₁+P E₂+P E₃+P E₄<η'+η'+η'+η' :=
    ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add hn hBn) hCn) hfail
  have he : η'+η'+η'+η'=min 1 η := by
    rw [show η'+η'+η'+η'=4*η' by
      calc
        _=(η'+η')+(η'+η') := by ac_rfl
        _=(2:ℝ≥0∞)*(2*η') := by rw [two_mul (2*η'),two_mul η']
        _=_ := by rw [← mul_assoc]; norm_num]
    dsimp [η']
    rw [mul_comm,ENNReal.div_mul_cancel (by norm_num) (by norm_num)]
  exact htail.trans_lt (H'.trans_le (he.le.trans (min_le_right _ _)))

theorem tangent_join_zero {p : Parameter} {t₀ : E} (u : MixedChart p t₀) (y : E) :
    tangent u y 0=0 := by
  let L := EuclideanSpace.proj (0:Fin 3) (𝕜:=ℝ)
  have H := L.hasFDerivAt.comp (p.2.1,t₀) u.differentiable_map
  have he : (L ∘ u.map)=Prod.fst := funext u.join
  rw [he] at H
  have H' := H.unique (hasFDerivAt_fst (𝕜:=ℝ) (p:=(p.2.1,t₀)))
  have h := congrArg (fun F : (ℝ×E)→L[ℝ] ℝ ↦ F (0,y)) H'
  exact h

theorem tangent_injective {p : Parameter} {t₀ : E} (u : MixedChart p t₀) :
    Function.Injective (tangent u) := by
  obtain ⟨L,hL⟩ := u.inverse_diff
  have hL' : HasFDerivAt u.inverse L (u.map (p.2.1,t₀)) := by rwa [u.truth]
  have H := hL'.comp (p.2.1,t₀) u.differentiable_map
  have he : u.inverse ∘ u.map =ᶠ[𝓝 (p.2.1,t₀)] Prod.snd := by
    filter_upwards [u.near] with z hz
    exact u.inverse_eq z hz
  have H' := (H.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_snd (𝕜:=ℝ) (p:=(p.2.1,t₀)))
  have h (y : E) : L (tangent u y)=y := congrArg (fun F : (ℝ×E)→L[ℝ] E ↦ F (0,y)) H'
  intro y z hy
  rw [← h y,← h z,hy]

noncomputable def mark {p : Parameter} {t₀ : E} (u : MixedChart p t₀) (y : E) (x : ℝ) :=
  tangent u y 1*halfRateScore p true x+tangent u y 2*halfRateScore p false x
noncomputable def information {p : Parameter} {t₀ : E} (u : MixedChart p t₀) (y : E) :=
  -⟪op (normHessian p) (tangent u y),tangent u y⟫

theorem information_pos {p : Parameter} (hp : p∈domain) {t₀ : E} (u : MixedChart p t₀)
    {y : E} (hy : y≠0) : 0 < information u y := by
  have hz : tangent u y≠0 := by
    have hzero : tangent u (0:E)=0 := by unfold tangent; exact map_zero u.D
    intro H
    exact hy (tangent_injective u (H.trans hzero.symm))
  have h0 := tangent_join_zero u y
  have hsq : 0<(tangent u y 1)^2+(tangent u y 2)^2 := by
    by_contra! h
    have h1 : tangent u y 1=0 := by nlinarith [sq_nonneg (tangent u y 2)]
    have h2 : tangent u y 2=0 := by nlinarith [sq_nonneg (tangent u y 1)]
    apply hz
    ext i
    fin_cases i <;> assumption
  have ha : 0<leftFraction p := div_pos hp.2.1 (width_pos hp)
  have hb : 0<rightFraction p := div_pos hp.2.2 (width_pos hp)
  have hC := RateupSgedSideMean.normalizer_width_curvature hp (tangent u y)
  unfold information
  exact lt_of_lt_of_le (mul_pos (div_pos (lt_min ha hb) hp.1) hsq) (by linarith)

theorem mark_moments {p : Parameter} (hp : p∈domain) {t₀ : E} (u : MixedChart p t₀) (y : E) :
    Measurable (mark u y) ∧ MemLp (mark u y) 2 (law p) ∧
      (∫ x,mark u y x ∂law p)=0 ∧
      (∫ x,(mark u y x)^2 ∂law p)=information u y := by
  let := probability hp
  let a := tangent u y 1
  let b := tangent u y 2
  have hm (l : Bool) : Measurable (halfRateScore p l) := by
    unfold halfRateScore
    exact measurable_const.sub (halfPower_measurable p l p.1)
  have hA := halfRateScore_memLp hp true
  have hB := halfRateScore_memLp hp false
  refine ⟨((hm true).const_mul a).add ((hm false).const_mul b),(hA.const_mul a).add (hB.const_mul b),?_,?_⟩
  · unfold mark
    rw [integral_add ((hA.const_mul _).integrable (by norm_num)) ((hB.const_mul _).integrable (by norm_num)),
      integral_const_mul,integral_const_mul,halfRateScore_mean hp,halfRateScore_mean hp,mul_zero,mul_zero,add_zero]
  · have he (x : ℝ) : (mark u y x)^2=
        a^2*(halfRateScore p true x)^2+b^2*(halfRateScore p false x)^2+
          2*a*b*(halfRateScore p true x*halfRateScore p false x) := by unfold mark a b; ring
    simp_rw [he]
    have h1 : Integrable (fun x ↦ a^2*(halfRateScore p true x)^2) (law p) := hA.integrable_sq.const_mul _
    have h2 : Integrable (fun x ↦ b^2*(halfRateScore p false x)^2) (law p) := hB.integrable_sq.const_mul _
    have h3 : Integrable (fun x ↦ 2*a*b*(halfRateScore p true x*halfRateScore p false x)) (law p) := (hA.integrable_mul hB).const_mul _
    have h12 : Integrable (fun x ↦ a^2*(halfRateScore p true x)^2+b^2*(halfRateScore p false x)^2) (law p) := h1.add h2
    rw [integral_add h12 h3,integral_add h1 h2,
      integral_const_mul,integral_const_mul,integral_const_mul,halfRateScore_second hp,halfRateScore_second hp,
      halfRateScore_cross hp]
    unfold information
    simp [Matrix.inner_toEuclideanCLM,real_inner_comm,Matrix.ofLp_toEuclideanCLM,Matrix.mulVec,dotProduct,normHessian,
      Fin.sum_univ_three,a,b]
    ring

theorem mark_score_eq {p : Parameter} (hp : p∈domain) {t₀ : E} (u : MixedChart p t₀)
    (sample : IIDSample P (law p)) (n : ℕ) (w : Ω) (y : E) :
    normalizedScore sample (mark u y) n w=
      tangent u y 1*(sideScores sample n w).1+tangent u y 2*(sideScores sample n w).2 := by
  let := probability hp
  have ha := (halfRateScore_memLp hp true).integrable (by norm_num)
  have hb := (halfRateScore_memLp hp false).integrable (by norm_num)
  have H (l : Bool) : Chaining.centeredSum sample (halfRateScore p l) n w=normalizedScore sample (halfRateScore p l) n w := by
    unfold Chaining.centeredSum Chaining.empiricalProcess
    simp [halfRateScore_mean hp]
  unfold sideScores mark normalizedScore
  simp only [H]
  unfold normalizedScore
  simp only [Finset.sum_add_distrib,← Finset.mul_sum,smul_eq_mul]
  ring

section Scalar

theorem scalar_tangent {p : Parameter} {t₀ : ℝ} (u : MixedChart p t₀) (y : ℝ) :
    tangent u y=y • tangent u 1 := by
  unfold tangent
  rw [← map_smul]
  congr 1
  ext <;> simp [smul_eq_mul]

theorem scalar_nuisanceQ {p : Parameter} (hp : p∈domain) {t₀ : ℝ} (u : MixedChart p t₀)
    (sample : IIDSample P (law p)) (n : ℕ) (w : Ω) (y : ℝ) :
    nuisanceQ u sample n w y=y*normalizedScore sample (mark u 1) n w-information u 1*y^2/2 := by
  unfold nuisanceQ widthQ information
  rw [scalar_tangent u y,mark_score_eq hp u sample n w 1]
  simp only [PiLp.smul_apply,smul_eq_mul,map_smul,real_inner_smul_left,real_inner_smul_right]
  ring

theorem scalar_oracle_gap {p : Parameter} (hp : p∈domain) {t₀ : ℝ} (u : MixedChart p t₀)
    (sample : IIDSample P (law p)) (n : ℕ) (w : Ω) (y : ℝ) :
    let b := normalizedScore sample (mark u 1) n w/information u 1
    information u 1/2*‖y-b‖^2=nuisanceQ u sample n w b-nuisanceQ u sample n w y := by
  intro b
  have hI := information_pos hp u (show (1:ℝ)≠0 by norm_num)
  rw [scalar_nuisanceQ hp u sample n w b,scalar_nuisanceQ hp u sample n w y,Real.norm_eq_abs,sq_abs]
  have hb : information u 1*b=normalizedScore sample (mark u 1) n w := by dsimp [b]; field_simp [hI.ne']
  rw [← hb]
  ring

/-- Joint limit on every smooth mixed chart having one regular
reported nuisance coordinate. -/
theorem scalar_critical_limit {p : Parameter} (hp : p∈domain) (hv : p.1=1/2) {t₀ : ℝ}
    (u : MixedChart p t₀) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability sample (fun x z ↦ fixedCriterion p x (u.map z)) u.domain m) :
    TendstoInDistribution (fun n w ↦ (Endpoint.criticalRate n*((m.estimate n w).1-p.2.1),
        sqrt (n:ℝ)*((m.estimate n w).2-t₀))) atTop
      (fun z : EuclideanSpace ℝ (Fin 2) ↦ (z 0/joinCriticalI p 1,z 1/information u 1)) (fun _ ↦ P)
      (multivariateGaussian (0:EuclideanSpace ℝ (Fin 2)) (Matrix.diagonal ![joinCriticalI p 1,information u 1])) := by
  let X (n : ℕ) (w : Ω) := Endpoint.criticalRate n*((m.estimate n w).1-p.2.1)
  let Y := localNuisance (t₀:=t₀) m
  let b (n : ℕ) (w : Ω) := normalizedScore sample (mark u 1) n w/information u 1
  have hX : ∀ᶠ n in atTop,∀ w,(m.estimate n w).1=p.2.1+criticalStep n*X n w := by
    filter_upwards [Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop (0:ℝ))] with n hn w
    dsimp [criticalStep,X]
    field_simp [hn.ne']
    <;> ring
  have ht := join_critical_tight hp hv u sample m hm
  have hmax := mixed_approx_join hp hv.le u sample m hm criticalStep
    (criticalStep_tendsto.mono_right nhdsWithin_le_nhds) (criticalStep_tendsto.eventually self_mem_nhdsWithin)
    critical_rootN_step_zero X hX
  have hI := information_pos hp u (show (1:ℝ)≠0 by norm_num)
  obtain ⟨hs,hS,hS0,hSv⟩ := mark_moments hp u 1
  have H := RateupSgedMark.critical_approx_join_mark hp hv sample X
    (fun n ↦ (((m.measurable_estimate n).fst.sub_const _).const_mul _).aemeasurable) ht hmax
    (mark u 1) hs hS hS0 hI.le hSv
  have H' := H.continuous_comp (g:=fun z : ℝ×ℝ ↦ (z.1,z.2/information u 1))
    (continuous_fst.prodMk (continuous_snd.div_const _))
  have hb : BoundedInProbability P b := boundedInProbability_of_limit (H'.continuous_comp continuous_snd)
  have herr := nuisance_approx_linearization hp hv.le u sample m hm criticalStep
    (criticalStep_tendsto.mono_right nhdsWithin_le_nhds) (criticalStep_tendsto.eventually self_mem_nhdsWithin)
    critical_rootN_step_zero X hX ht b hb (half_pos hI)
    (fun n w y ↦ (scalar_oracle_gap hp u sample n w y).le)
  exact RateupSubcriticalJoint.replace_second X b Y _ H'
    (fun n ↦ (((m.measurable_estimate n).snd.sub_const _).const_mul _).aemeasurable) herr

theorem scalar_subcritical_limit {p : Parameter} (hp : p∈domain) (hv : p.1<1/2) {t₀ : ℝ}
    (u : MixedChart p t₀) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability sample (fun x z ↦ fixedCriterion p x (u.map z)) u.domain m) :
    ∃ L : ProbabilityMeasure ℝ,FractionalArgmaxLaw (2*p.1+1) (RateupSubcriticalArgmax.sgedAmplitude p) L ∧
      TendstoInDistribution (fun (n:ℕ) w ↦ ((n:ℝ)^((2*p.1+1)⁻¹)*((m.estimate n w).1-p.2.1),
        sqrt (n:ℝ)*((m.estimate n w).2-t₀))) atTop
        (fun z : ℝ×ℝ ↦ (z.1,z.2/information u 1)) (fun _ ↦ P)
        ((L:Measure ℝ).prod (gaussianReal 0 (information u 1).toNNReal)) := by
  let X (n : ℕ) (w : Ω) := (n:ℝ)^((2*p.1+1)⁻¹)*((m.estimate n w).1-p.2.1)
  let Y := localNuisance (t₀:=t₀) m
  let b (n : ℕ) (w : Ω) := normalizedScore sample (mark u 1) n w/information u 1
  have hX : ∀ᶠ n in atTop,∀ w,(m.estimate n w).1=p.2.1+subcriticalStep p.1 n*X n w := by
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn w
    have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    dsimp [subcriticalStep,X]
    rw [← mul_assoc,← rpow_add hn',neg_add_cancel,rpow_zero,one_mul]
    ring
  have ht : BoundedInProbability P X := power_rate_boundedInProbability (m:=joinEstimate m) (by linarith [hp.1])
    (join_pow_rate hp hv u sample m hm)
  have hmax := mixed_approx_join hp hv.le u sample m hm (subcriticalStep p.1)
    ((subcriticalStep_tendsto hp.1).mono_right nhdsWithin_le_nhds)
    ((subcriticalStep_tendsto hp.1).eventually self_mem_nhdsWithin) (subcritical_rootN_step_zero hp.1 hv) X hX
  have hI := information_pos hp u (show (1:ℝ)≠0 by norm_num)
  obtain ⟨hs,hS,hS0,hSv⟩ := mark_moments hp u 1
  obtain ⟨L,hL,H⟩ := RateupSgedMark.subcritical_approx_join_mark hp hv sample X
    (fun n ↦ (((m.measurable_estimate n).fst.sub_const _).const_mul _).aemeasurable) ht hmax
    (mark u 1) hs hS hS0 hI.le hSv
  refine ⟨L,hL,?_⟩
  have H' := H.continuous_comp (g:=fun z : ℝ×ℝ ↦ (z.1,z.2/information u 1))
    (continuous_fst.prodMk (continuous_snd.div_const _))
  have hb : BoundedInProbability P b := boundedInProbability_of_limit (H'.continuous_comp continuous_snd)
  have herr := nuisance_approx_linearization hp hv.le u sample m hm (subcriticalStep p.1)
    ((subcriticalStep_tendsto hp.1).mono_right nhdsWithin_le_nhds)
    ((subcriticalStep_tendsto hp.1).eventually self_mem_nhdsWithin) (subcritical_rootN_step_zero hp.1 hv) X hX ht b hb
    (half_pos hI) (fun n w y ↦ (scalar_oracle_gap hp u sample n w y).le)
  exact RateupSubcriticalJoint.replace_second X b Y _ H'
    (fun n ↦ (((m.measurable_estimate n).snd.sub_const _).const_mul _).aemeasurable) herr

end Scalar

end Asymptotics.RateupSgedMixedChart
end
