module

public import Asymptotics.Families.RateupSgedShell
public import Asymptotics.Families.CuspOrthogonality
import all Asymptotics.Families.RateupSgedSideMean
import all Asymptotics.Families.SgedFixedNormalizer
import all Asymptotics.Families.SgedFixedShapeJoint
import all Asymptotics.Families.SgedFixedShapeMean
import all Asymptotics.Chaining.EmpiricalLinear

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal
namespace Asymptotics.RateupSgedMixedContrast
open SgedSubunit Chaining
open SgedKernel (Parameter law)
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ) (n:=Fin 3)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem raw_centered_eq {p : Parameter} (hp : p∈domain) (sample : IIDSample P (law p))
    (f : ℝ→ℝ) (n : ℕ) (hn : 0<n) (w : Ω) :
    (∑ i∈Finset.range n,f (sample.obs i w))=
      sqrt (n:ℝ)*centeredSum sample f n w+(n:ℝ)*(∫ x,f x ∂law p) := by
  unfold centeredSum empiricalProcess normalizedScore
  simp only [smul_eq_mul,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
  have hs : sqrt (n:ℝ)≠0 := sqrt_ne_zero'.mpr (by exact_mod_cast hn)
  rw [← mul_assoc,mul_inv_cancel₀ hs,one_mul]
  ring

noncomputable def joinContrast {p : Parameter} (sample : IIDSample P (law p))
    (n : ℕ) (w : Ω) (t : ℝ) :=
  ∑ i∈Finset.range n,(SgedKernel.logDensity (sample.obs i w) (shift p (p.2.1+t))-
    SgedKernel.logDensity (sample.obs i w) p)

noncomputable def widthQuadratic {p : Parameter} (sample : IIDSample P (law p))
    (n : ℕ) (w : Ω) (h : V) :=
  sqrt (n:ℝ)*h 1*centeredSum sample (halfRateScore p true) n w+
  sqrt (n:ℝ)*h 2*centeredSum sample (halfRateScore p false) n w+
  (n:ℝ)*⟪op (normHessian p) h,h⟫/2

noncomputable def fullContrast {p : Parameter} (sample : IIDSample P (law p))
    (n : ℕ) (w : Ω) (h : V) :=
  ∑ i∈Finset.range n,(fixedCriterion p (sample.obs i w) (fixedTruth p+h)-
    fixedCriterion p (sample.obs i w) (fixedTruth p))

/-- The exact finite-sample cross remainder separates into the smooth
normalizer Taylor error and two products of width error with half-side
translation contrasts. -/
theorem mixed_remainder_eq {p : Parameter} (hp : p∈domain)
    (sample : IIDSample P (law p)) (n : ℕ) (hn : 0<n) (w : Ω) (h : V) :
    fullContrast sample n w h-joinContrast sample n w (h 0)-widthQuadratic sample n w h =
      (n:ℝ)*(normalizerResidual p h-⟪op (normHessian p) h,h⟫/2)+
      h 1*(sqrt (n:ℝ)*centeredSum sample (halfDelta p true (h 0)) n w+
        (n:ℝ)*(∫ x,halfDelta p true (h 0) x ∂law p))+
      h 2*(sqrt (n:ℝ)*centeredSum sample (halfDelta p false (h 0)) n w+
        (n:ℝ)*(∫ x,halfDelta p false (h 0) x ∂law p)) := by
  let := probability hp
  unfold fullContrast joinContrast widthQuadratic
  simp_rw [RateupSgedSideMean.fixed_cusp_contrast_eq,← delta_sum hp (h 0)]
  simp only [Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,← Finset.mul_sum]
  simp_rw [raw_centered_eq hp sample (halfRateScore p true) n hn w,raw_centered_eq hp sample (halfRateScore p false) n hn w,
    raw_centered_eq hp sample (halfDelta p true (h 0)) n hn w,
    raw_centered_eq hp sample (halfDelta p false (h 0)) n hn w]
  simp [halfRateScore_mean hp]
  ring

/-- Uniform normalized half-contrast fluctuations vanish as the join
window shrinks, without requiring an L² join derivative. -/
theorem half_side_small {p : Parameter} (hp : p∈domain) (hv : p.1≤1/2)
    (sample : IIDSample P (law p)) (left : Bool) (r : ℕ→ℝ)
    (hr : Tendsto r atTop (𝓝 0)) (hrpos : ∀ᶠ n in atTop,0<r n) {ε : ℝ} (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ t : ℝ,|t|≤r n ∧ ε≤|centeredSum sample (halfDelta p left t) n w|})
      atTop (𝓝 0) := by
  let := probability hp
  by_cases hc : p.1=1/2
  · obtain ⟨L,hL,hi⟩ := RateupSgedSideModulus.critical_half_increment hp hc left
    have hLp := half_contrast_memLp hp (by linarith : p.1≤1) left
    obtain ⟨B,hB,hbound⟩ := RateupSgedShell.absolute_critical_shell (θ:=p.2.1) sample (halfCriterion p left) ⟨L,hL⟩
      (RateupSgedSideModulus.halfCriterion_measurable hp left) hLp hi
      (halfCriterion_continuous hp left)
      (RateupSgedShell.critical_mean_continuous _ ⟨L,hL⟩ hLp hi)
    have ht : Tendsto (fun n ↦ ENNReal.ofReal (B*Cusp.criticalGauge (r n)/ε^2)) atTop (𝓝 0) := by
      have H := (Cusp.criticalGauge_continuous.continuousAt.tendsto.comp hr).const_mul B
      rw [Cusp.criticalGauge_zero,mul_zero] at H
      have H' := ENNReal.continuous_ofReal.continuousAt.tendsto.comp (H.div_const (ε^2))
      simpa [Function.comp_def] using H'
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [hrpos,hr.eventually (Iio_mem_nhds (by norm_num : (0:ℝ)<1/2))] with n hn hn'
    refine (measure_mono ?_).trans (hbound (r n) hn hn'.le n ε hε)
    rintro w ⟨t,ht,he⟩
    exact ⟨p.2.1+t,by simpa using ht,he⟩
  · have hv' : p.1<1/2 := lt_of_le_of_ne hv hc
    obtain ⟨L,hL,hi⟩ := RateupSgedSideModulus.subcritical_half_increment hp hv' left
    obtain ⟨B,hB,hbound⟩ := RateupSgedShell.absolute_power_shell (θ:=p.2.1) (by linarith [hp.1] : 1<2*p.1+1)
      sample (halfCriterion p left) ⟨L,hL⟩
      (RateupSgedSideModulus.halfCriterion_measurable hp left)
      (half_contrast_memLp hp (by linarith) left) hi
      (halfCriterion_continuous hp left)
    have ht : Tendsto (fun n ↦ ENNReal.ofReal (B*(r n)^(2*p.1+1)/ε^2)) atTop (𝓝 0) := by
      have H := ((continuous_rpow_const (by linarith [hp.1] : 0≤2*p.1+1)).continuousAt.tendsto.comp hr).const_mul B
      rw [zero_rpow (by linarith [hp.1]),mul_zero] at H
      have H' := ENNReal.continuous_ofReal.continuousAt.tendsto.comp (H.div_const (ε^2))
      simpa [Function.comp_def] using H'
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [hrpos] with n hn
    refine (measure_mono ?_).trans (hbound (r n) hn n ε hε)
    rintro w ⟨t,ht,he⟩
    exact ⟨p.2.1+t,by simpa using ht,he⟩

/-- Mixed-rate local separation for the actual two-side criterion,
uniform on every bounded local window and for either cusp scaling. -/
theorem uniform_mixed_remainder {p : Parameter} (hp : p∈domain) (hv : p.1≤1/2)
    (sample : IIDSample P (law p)) (r : ℕ→ℝ)
    (hr : Tendsto r atTop (𝓝 0)) (hrpos : ∀ᶠ n in atTop,0<r n)
    (hfast : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)*r n) atTop (𝓝 0))
    (R : ℝ) (hR : 0<R) (ε : ℝ) (hε : 0<ε) :
    Tendsto (fun (n : ℕ) ↦ P {w | ∃ h : V,‖h‖≤R/sqrt (n:ℝ) ∧ |h 0|≤r n ∧
      ε ≤ |fullContrast sample n w h-joinContrast sample n w (h 0)-widthQuadratic sample n w h|})
      atTop (𝓝 0) := by
  let := probability hp
  let δ := ε/(8*(R+1))
  have hδ : 0<δ := by dsimp [δ]; positivity
  obtain ⟨d₁,hd₁,C₁,hC₁,hmean₁⟩ := RateupSgedSideMean.halfDelta_mean_lipschitz hp (by linarith) true
  obtain ⟨d₂,hd₂,C₂,hC₂,hmean₂⟩ := RateupSgedSideMean.halfDelta_mean_lipschitz hp (by linarith) false
  let E (left : Bool) (n : ℕ) := {w | ∃ t : ℝ, |t|≤r n ∧ δ ≤ |centeredSum sample (halfDelta p left t) n w|}
  have hE : Tendsto (fun n ↦ P (E true n)+P (E false n)) atTop (𝓝 0) := by
    simpa only [zero_add] using (half_side_small hp hv sample true r hr hrpos hδ).add
      (half_side_small hp hv sample false r hr hrpos hδ)
  obtain ⟨d,hd,hTaylor⟩ := fixedNormalizer_quadratic hp (ε/(4*R^2)) (by positivity)
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hroot : Tendsto (fun n : ℕ ↦ R/sqrt (n:ℝ)) atTop (𝓝 0) := by
    have H := (tendsto_inv_atTop_zero.comp hs).const_mul R
    simpa [div_eq_mul_inv] using H
  have t₁ := hfast.const_mul C₁
  have t₂ := hfast.const_mul C₂
  rw [mul_zero] at t₁ t₂
  have hfast₁ := t₁.eventually (Iio_mem_nhds hδ)
  have hfast₂ := t₂.eventually (Iio_mem_nhds hδ)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hE
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ),hr.eventually (Iio_mem_nhds hd₁),
    hr.eventually (Iio_mem_nhds hd₂),hrpos,hroot.eventually (Iio_mem_nhds hd),hfast₁,hfast₂] with n hn hr₁ hr₂ hrn hsmall hf₁ hf₂
  refine (measure_mono (t:=E true n∪E false n) ?_).trans (measure_union_le _ _)
  rintro w ⟨h,hhn,hjoin,hbad⟩
  by_contra hnot
  simp only [mem_union,not_or] at hnot
  have hs' : 0<sqrt (n:ℝ) := sqrt_pos_of_pos (by exact_mod_cast hn)
  have hs2 : (sqrt (n:ℝ))^2=n := sq_sqrt (by positivity)
  have hbound : sqrt (n:ℝ)*‖h‖≤R := by
    have H := (le_div_iff₀ hs').mp hhn
    linarith
  have hN : (n:ℝ)*‖h‖^2≤R^2 := by
    have H := pow_le_pow_left₀ (mul_nonneg hs'.le (norm_nonneg _)) hbound 2
    rwa [mul_pow,hs2] at H
  have hT := hTaylor h (hhn.trans_lt hsmall)
  change |normalizerResidual p h-⟪op (normHessian p) h,h⟫/2|≤ε/(4*R^2)*‖h‖^2 at hT
  have hTaylor' : |(n:ℝ)*(normalizerResidual p h-⟪op (normHessian p) h,h⟫/2)|≤ε/4 := by
    rw [abs_mul,abs_of_nonneg (Nat.cast_nonneg _)]
    calc
      _≤(n:ℝ)*(ε/(4*R^2)*‖h‖^2) := mul_le_mul_of_nonneg_left hT (Nat.cast_nonneg _)
      _=ε/(4*R^2)*((n:ℝ)*‖h‖^2) := by ring
      _≤ε/(4*R^2)*R^2 := mul_le_mul_of_nonneg_left hN (by positivity)
      _=ε/4 := by field_simp [hR.ne']
  have hterm (left : Bool) (i : Fin 3) (c : ℝ) (hc : 0<c)
      (hm : |∫ x,halfDelta p left (h 0) x ∂law p|≤c*|h 0|)
      (hf : c*(sqrt (n:ℝ)*r n)<δ)
      (he : w∉E left n) :
      |h i*(sqrt (n:ℝ)*centeredSum sample (halfDelta p left (h 0)) n w+
        (n:ℝ)*(∫ x,halfDelta p left (h 0) x ∂law p))|≤2*R*δ := by
    have hC : |centeredSum sample (halfDelta p left (h 0)) n w|<δ :=
      lt_of_not_ge (fun H ↦ he ⟨h 0,hjoin,H⟩)
    have hwidth : sqrt (n:ℝ)*|h i|≤R := (mul_le_mul_of_nonneg_left
      (by simpa [Real.norm_eq_abs] using PiLp.norm_apply_le h i) hs'.le).trans hbound
    have hM : sqrt (n:ℝ)*|∫ x,halfDelta p left (h 0) x ∂law p|<δ := by
      calc
        _≤sqrt (n:ℝ)*(c*|h 0|) := mul_le_mul_of_nonneg_left hm hs'.le
        _≤sqrt (n:ℝ)*(c*r n) := by gcongr
        _=c*(sqrt (n:ℝ)*r n) := by ring
        _<δ := hf
    rw [abs_mul]
    have hineq := abs_add_le (sqrt (n:ℝ)*centeredSum sample (halfDelta p left (h 0)) n w)
       ((n:ℝ)*(∫ x,halfDelta p left (h 0) x ∂law p))
    simp only [abs_mul,abs_of_nonneg hs'.le,abs_of_nonneg (show (0:ℝ)≤n from Nat.cast_nonneg n)] at hineq
    calc
      _≤|h i| *(sqrt (n:ℝ)*|centeredSum sample (halfDelta p left (h 0)) n w|+
        (n:ℝ)*|∫ x,halfDelta p left (h 0) x ∂law p|) := mul_le_mul_of_nonneg_left hineq (abs_nonneg _)
      _=(sqrt (n:ℝ)*|h i|)*(|centeredSum sample (halfDelta p left (h 0)) n w|+
        sqrt (n:ℝ)*|∫ x,halfDelta p left (h 0) x ∂law p|) := by rw [← hs2,sqrt_sq hs'.le]; ring
      _≤R*(δ+δ) := by gcongr
      _=2*R*δ := by ring
  have hL := hterm true 1 C₁ hC₁ (hmean₁ _ (hjoin.trans hr₁.le)) (by simpa using hf₁) hnot.1
  have hR' := hterm false 2 C₂ hC₂ (hmean₂ _ (hjoin.trans hr₂.le)) (by simpa using hf₂) hnot.2
  rw [mixed_remainder_eq hp sample n hn w h] at hbad
  have habs := abs_add_le ((n:ℝ)*(normalizerResidual p h-⟪op (normHessian p) h,h⟫/2)+
      h 1*(sqrt (n:ℝ)*centeredSum sample (halfDelta p true (h 0)) n w+
      (n:ℝ)*(∫ x,halfDelta p true (h 0) x ∂law p))) (h 2*(sqrt (n:ℝ)*centeredSum sample (halfDelta p false (h 0)) n w+
        (n:ℝ)*(∫ x,halfDelta p false (h 0) x ∂law p)))
  have habs' := abs_add_le ((n:ℝ)*(normalizerResidual p h-⟪op (normHessian p) h,h⟫/2))
        (h 1*(sqrt (n:ℝ)*centeredSum sample (halfDelta p true (h 0)) n w+
        (n:ℝ)*(∫ x,halfDelta p true (h 0) x ∂law p)))
  have hcontr : ε≤ε/4+4*R*δ := by linarith [habs,habs',hTaylor',hL,hR']
  have hEq : δ*(8*(R+1))=ε := by dsimp [δ]; field_simp [show R+1≠0 by linarith]
  nlinarith [mul_pos hR hδ]

theorem fast_only_uniform {p : Parameter} (hp : p∈domain) (hv : p.1≤1/2)
    (sample : IIDSample P (law p)) (r : ℕ→ℝ)
    (hr : Tendsto r atTop (𝓝 0)) (hrpos : ∀ᶠ n in atTop,0<r n)
    (hfast : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)*r n) atTop (𝓝 0))
    (ε : ℝ) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ h : V,‖h‖≤r n ∧
      ε ≤ |fullContrast sample n w h-joinContrast sample n w (h 0)|}) atTop (𝓝 0) := by
  let := probability hp
  let E (n : ℕ) := {w | ∃ h : V,‖h‖≤1/sqrt (n:ℝ) ∧ |h 0|≤r n ∧
      ε/2 ≤ |fullContrast sample n w h-joinContrast sample n w (h 0)-widthQuadratic sample n w h|}
  have hE := uniform_mixed_remainder hp hv sample r hr hrpos hfast 1 one_pos (ε/2) (half_pos hε)
  have h2 (l : Bool) := halfRateScore_memLp hp l
  have hm (l : Bool) : Measurable (halfRateScore p l) := by
    unfold halfRateScore
    exact measurable_const.sub (halfPower_measurable p l p.1)
  have htail (l : Bool) {a : ℝ} (ha : 0<a) (n : ℕ) := centeredSum_tail sample (hm l) (h2 l) n ha
  refine tendsto_order.2 ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le bot_le,?_⟩
  intro η hη
  have hη3 : 0<η/3 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have hex (l : Bool) : ∃ A>0, ENNReal.ofReal (∫ x,(halfRateScore p l x)^2 ∂law p)/ENNReal.ofReal A^2<η/3 := by
    let C := ∫ x,(halfRateScore p l x)^2 ∂law p
    have hC : 0≤C := integral_nonneg fun _ ↦ sq_nonneg _
    have H : Tendsto (fun a : ℝ ↦ C/a^2) atTop (𝓝 0) := by
      have H := (tendsto_inv_atTop_zero.comp (tendsto_pow_atTop (by norm_num : (2:ℕ)≠0))).const_mul C
      simpa [div_eq_mul_inv] using H
    have H' : Tendsto (fun a : ℝ ↦ ENNReal.ofReal (C/a^2)) atTop (𝓝 0) := by
      simpa [Function.comp_def] using ENNReal.continuous_ofReal.continuousAt.tendsto.comp H
    obtain ⟨A,hA,hA'⟩ := ((eventually_gt_atTop (0:ℝ)).and (H'.eventually (Iio_mem_nhds hη3))).exists
    refine ⟨A,hA,?_⟩
    change ENNReal.ofReal C/ENNReal.ofReal A^2<η/3
    rw [← ENNReal.ofReal_pow hA.le,← ENNReal.ofReal_div_of_pos (sq_pos_of_pos hA)]
    exact hA'
  obtain ⟨A,hA,hA'⟩ := hex true
  obtain ⟨B,hB,hB'⟩ := hex false
  let J := op (normHessian p)
  have hdet : Tendsto (fun n : ℕ ↦ (sqrt (n:ℝ)*r n)*(A+B)+‖J‖*(sqrt (n:ℝ)*r n)^2/2) atTop (𝓝 0) := by
    have H := (hfast.mul_const (A+B)).add ((hfast.pow 2).const_mul ‖J‖ |>.div_const 2)
    simpa using H
  filter_upwards [eventually_gt_atTop (0:ℕ),hrpos,hE.eventually (Iio_mem_nhds hη3),
    hfast.eventually (Iio_mem_nhds one_pos),hdet.eventually (Iio_mem_nhds (half_pos hε))] with n hn hrn hEn hsmall hdet'
  let E₁ := {w | A≤|centeredSum sample (halfRateScore p true) n w|}
  let E₂ := {w | B≤|centeredSum sample (halfRateScore p false) n w|}
  have hE₁ : P E₁<η/3 := (htail true hA n).trans_lt hA'
  have hE₂ : P E₂<η/3 := (htail false hB n).trans_lt hB'
  have hs : 0<sqrt (n:ℝ) := sqrt_pos_of_pos (by exact_mod_cast hn)
  have hs2 : (sqrt (n:ℝ))^2=n := sq_sqrt (by positivity)
  have hsub : {w | ∃ h : V,‖h‖≤r n ∧ ε ≤ |fullContrast sample n w h-joinContrast sample n w (h 0)|}
      ⊆(E n∪E₁)∪E₂ := by
    rintro w ⟨h,hhn,hbad⟩
    by_contra hnot
    simp only [mem_union,not_or] at hnot
    have hsmall' : ‖h‖≤1/sqrt (n:ℝ) := (le_div_iff₀ hs).mpr
      ((mul_le_mul_of_nonneg_right hhn hs.le).trans (by linarith))
    have hjoin : |h 0|≤r n := (by simpa [Real.norm_eq_abs] using PiLp.norm_apply_le h 0 : |h 0|≤‖h‖).trans hhn
    have hrem : |fullContrast sample n w h-joinContrast sample n w (h 0)-widthQuadratic sample n w h|<ε/2 :=
      lt_of_not_ge (fun H ↦ hnot.1.1 ⟨h,hsmall',hjoin,H⟩)
    have h₁ : |centeredSum sample (halfRateScore p true) n w|<A := lt_of_not_ge hnot.1.2
    have h₂ : |centeredSum sample (halfRateScore p false) n w|<B := lt_of_not_ge hnot.2
    have hh₁ : |h 1|≤r n := (by simpa [Real.norm_eq_abs] using PiLp.norm_apply_le h 1 : |h 1|≤‖h‖).trans hhn
    have hh₂ : |h 2|≤r n := (by simpa [Real.norm_eq_abs] using PiLp.norm_apply_le h 2 : |h 2|≤‖h‖).trans hhn
    have hQ : |⟪J h,h⟫|≤‖J‖*(r n)^2 := by
      calc
        _≤‖J h‖*‖h‖ := abs_real_inner_le_norm _ _
        _≤(‖J‖*‖h‖)*‖h‖ := mul_le_mul_of_nonneg_right (J.le_opNorm h) (norm_nonneg _)
        _≤(‖J‖*r n)*r n := by gcongr
        _=_ := by ring
    have hwidth : |widthQuadratic sample n w h|<ε/2 := by
      unfold widthQuadratic
      have H₁ : |sqrt (n:ℝ)*h 1*centeredSum sample (halfRateScore p true) n w|≤sqrt (n:ℝ)*r n*A := by
        rw [abs_mul,abs_mul,abs_of_nonneg hs.le]; gcongr
      have H₂ : |sqrt (n:ℝ)*h 2*centeredSum sample (halfRateScore p false) n w|≤sqrt (n:ℝ)*r n*B := by
        rw [abs_mul,abs_mul,abs_of_nonneg hs.le]; gcongr
      have H₃ : |(n:ℝ)*⟪J h,h⟫/2|≤‖J‖*(sqrt (n:ℝ)*r n)^2/2 := by
        rw [abs_div,abs_of_pos (by norm_num : (0:ℝ)<2),abs_mul,abs_of_nonneg (Nat.cast_nonneg _),mul_pow,hs2]
        apply div_le_div_of_nonneg_right _ (by norm_num)
        exact (mul_le_mul_of_nonneg_left hQ (Nat.cast_nonneg _)).trans_eq (by ring)
      have H := abs_add_le (sqrt (n:ℝ)*h 1*centeredSum sample (halfRateScore p true) n w+
        sqrt (n:ℝ)*h 2*centeredSum sample (halfRateScore p false) n w) ((n:ℝ)*⟪J h,h⟫/2)
      have H' := abs_add_le (sqrt (n:ℝ)*h 1*centeredSum sample (halfRateScore p true) n w)
        (sqrt (n:ℝ)*h 2*centeredSum sample (halfRateScore p false) n w)
      change |sqrt (n:ℝ)*h 1*centeredSum sample (halfRateScore p true) n w+
        sqrt (n:ℝ)*h 2*centeredSum sample (halfRateScore p false) n w+(n:ℝ)*⟪J h,h⟫/2|<ε/2
      linarith [show sqrt (n:ℝ)*r n*(A+B)=sqrt (n:ℝ)*r n*A+sqrt (n:ℝ)*r n*B by ring]
    have H := abs_add_le (fullContrast sample n w h-joinContrast sample n w (h 0)-widthQuadratic sample n w h)
      (widthQuadratic sample n w h)
    rw [sub_add_cancel] at H
    linarith
  refine lt_of_le_of_lt ((measure_mono hsub).trans ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _))) ?_
  calc
    _ < η/3+η/3+η/3 := ENNReal.add_lt_add (ENNReal.add_lt_add hEn hE₁) hE₂
    _ = η := by
      rw [← two_mul,← add_one_mul,show (2:ℝ≥0∞)+1=3 by norm_num,mul_comm,ENNReal.div_mul_cancel] <;> norm_num

end Asymptotics.RateupSgedMixedContrast
end
