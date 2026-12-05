module

public import Asymptotics.Families.RateupGedJoint
public import Asymptotics.Families.RateupSgedJoint
import all Asymptotics.Families.SgedFixedSkewCuspReported
import all Asymptotics.Families.CuspCriticalReportedLimit

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal Matrix

namespace Asymptotics.RateupReportedJoint

local notation "V2" => EuclideanSpace ℝ (Fin 2)
variable {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]

/-- At shape one half the regular power chart is exactly inverted by
squaring. The quadratic residual is negligible jointly with any other
coordinate, even with a different rate. -/
theorem critical_scale_transfer (a b : ℕ → Ω → ℝ) (σ : ℝ)
    (ha : ∀ n, Measurable (a n)) (hb : ∀ n, Measurable (b n))
    (hfit : Tendsto (fun n ↦ P {w | b n w < 0}) atTop (𝓝 0))
    {Z : Ω' → V2}
    (h : TendstoInDistribution
      (fun n w ↦ WithLp.toLp 2 ![a n w,sqrt (n:ℝ)*(sqrt (b n w)-1)])
      atTop Z (fun _ ↦ P) Q) :
    TendstoInDistribution (fun n w ↦ WithLp.toLp 2 ![a n w,sqrt (n:ℝ)*(σ*b n w-σ)])
      atTop (fun z ↦ WithLp.toLp 2 ![Z z 0,2*σ*Z z 1]) (fun _ ↦ P) Q := by
  let u (n : ℕ) (w : Ω) := sqrt (n:ℝ)*(sqrt (b n w)-1)
  let T (v : V2) : V2 := WithLp.toLp 2 ![v 0,2*σ*v 1]
  have hc : Continuous T := by
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
    apply continuous_pi
    intro i
    fin_cases i
    · exact PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 0
    · exact continuous_const.mul (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1)
  have hsq : BoundedInProbability P (fun n w ↦ (u n w)^2) := by
    have H := h.continuous_comp (g:=fun v : V2 ↦ (v 1)^2)
      ((PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1).pow 2)
    exact boundedInProbability_of_limit H
  have hcoeff : Tendsto (fun n : ℕ ↦ σ*(sqrt (n:ℝ))⁻¹) atTop (𝓝 0) := by
    simpa using ((tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop).const_mul σ
  have hrem := Cusp.bounded_mul_vanishing hsq hcoeff
  have herr : TendstoInMeasure P (fun (n:ℕ) w ↦ sqrt (n:ℝ)*(σ*b n w-σ)-2*σ*u n w)
      atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_dist] at hrem ⊢
    intro ε hε
    have H := hfit.add (hrem ε hε)
    simp only [add_zero] at H
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    refine (measure_mono (t:={w | b n w<0} ∪ {w | ε≤dist (σ*(sqrt (n:ℝ))⁻¹*(u n w)^2) 0}) ?_).trans
      (measure_union_le _ _)
    intro w hw
    by_cases hbw : b n w<0
    · exact Or.inl hbw
    · right
      have he : sqrt (n:ℝ)*(σ*b n w-σ)-2*σ*u n w =
          σ*(sqrt (n:ℝ))⁻¹*(u n w)^2 := by
        unfold u
        have hs := sqrt_pos_of_pos (Nat.cast_pos.mpr hn)
        have hbq := sq_sqrt (le_of_not_gt hbw)
        field_simp [hs.ne']
        have he' : b n w - 1 - 2*(sqrt (b n w)-1) = (sqrt (b n w)-1)^2 := by nlinarith only [hbq]
        rw [he']
      change ε≤dist (σ*(sqrt (n:ℝ))⁻¹*(u n w)^2) 0
      rw [← he]
      exact hw
  have H := h.continuous_comp hc
  apply limit_of_sub_tendstoInMeasure H
  · intro n
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).measurable.comp_aemeasurable
    apply Measurable.aemeasurable
    apply measurable_pi_lambda
    intro i
    fin_cases i
    · exact ha n
    · exact (((hb n).const_mul σ).sub_const σ).const_mul _
  · have H := RateupMixedCLT.pair_error_small (fun _ _ ↦ 0) _ (tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦ tendsto_const_nhds)) herr
    convert H using 1
    funext n w
    ext i
    fin_cases i <;> simp [T,u]

section GED
open GedSubunit

/-- Full mixed-rate GED limit: reported standard deviation is the
ordinary coordinate and mean is the fast coordinate. -/
theorem ged_critical_joint_reported {p : Parameter} (hp : p∈domain) (hv : p.2.2=1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (fun x q ↦ logDensity x (q.1,q.2,p.2.2))
      {q | 0<q.2} m) :
    let σ := p.2.1*UnivariateML.Ged.sdFactor p.2.2
    TendstoInDistribution
      (fun n w ↦ WithLp.toLp 2 ![Endpoint.criticalRate n*((m.estimate n w).1-p.1),
        sqrt (n:ℝ)*((m.estimate n w).2*UnivariateML.Ged.sdFactor p.2.2-σ)])
      atTop (fun z : V2 ↦ WithLp.toLp 2 ![z 0/locationCriticalI p 1,2*σ*z 1])
      (fun _ ↦ P) (multivariateGaussian 0 (Matrix.diagonal ![locationCriticalI p 1,p.2.2])) := by
  intro σ
  let a (n : ℕ) (w : Ω) := Endpoint.criticalRate n*((m.estimate n w).1-p.1)
  let b (n : ℕ) (w : Ω) := (m.estimate n w).2/p.2.1
  have hfit : Tendsto (fun n ↦ P {w | b n w<0}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw h
    have hpos : 0<b n w := div_pos h.1 hp.1
    exact (not_lt_of_ge hpos.le) hw
  have hb (n : ℕ) : Measurable (b n) := (m.measurable_estimate n).snd.div_const _
  have ha (n : ℕ) : Measurable (a n) := ((m.measurable_estimate n).fst.sub_const _).const_mul _
  have H := RateupGedJoint.critical_joint_mle_power hp hv sample m hm
  have H' : TendstoInDistribution (fun n w ↦ WithLp.toLp 2 ![a n w,sqrt (n:ℝ)*(sqrt (b n w)-1)])
      atTop (fun z : V2 ↦ WithLp.toLp 2 ![z 0/locationCriticalI p 1,z 1])
      (fun _ ↦ P) (multivariateGaussian 0 (Matrix.diagonal ![locationCriticalI p 1,p.2.2])) := by
    refine H.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
    ext i
    fin_cases i
    · rfl
    · simp only [hv,← sqrt_eq_rpow,a,b,Matrix.cons_val_one,Matrix.cons_val_zero]
      rw [sqrt_div' _ hp.1.le]
  have G := critical_scale_transfer a b σ ha hb hfit H'
  refine G.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun z ↦ ?_)
  · ext i
    fin_cases i
    · rfl
    · simp [a,b,σ]
      field_simp [hp.1.ne']
      ring <;> simp
  · rfl

end GED
section SGED
open SgedRegular

/-- Full critical mixed-rate law in the actual reported mean and
standard deviation, with the fast join contrast explicitly corrected. -/
theorem sged_critical_joint_reported {p : V} (hσ : 0<p 1) (hv : p 2=1/2)
    (hξ : 0<p 3) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample
      (fun x q ↦ logDensity x (WithLp.toLp 2 ![q.1,q.2,p 2,p 3])) {q | 0<q.2} m) :
    TendstoInDistribution (fun n w ↦ WithLp.toLp 2 ![
      Endpoint.criticalRate n*((m.estimate n w).1-p 0-joinOffset (p 2) (p 3)*((m.estimate n w).2-p 1)),
      sqrt (n:ℝ)*((m.estimate n w).2-p 1)])
      atTop (fun z : V2 ↦ WithLp.toLp 2 ![z 0/SgedSubunit.joinCriticalI (chart p) 1,2*p 1*z 1])
      (fun _ ↦ P) (multivariateGaussian 0 (Matrix.diagonal ![SgedSubunit.joinCriticalI (chart p) 1,p 2])) := by
  let q := chart p
  let k := fixedSkewKernelEstimate p m
  have hq := chart_mem_positive hσ (show 0<p 2 by rw [hv]; norm_num) hξ
  have hk := fixed_skew_kernel_maximizes hσ sample m hm
  let a (n : ℕ) (w : Ω) := Endpoint.criticalRate n*((k.estimate n w).1-q.2.1)
  let b (n : ℕ) (w : Ω) := (k.estimate n w).2
  have hfit : Tendsto (fun n ↦ P {w | b n w<0}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hk
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw h
    have hpos : 0<b n w := h.1
    exact (not_lt_of_ge hpos.le) hw
  have hb (n : ℕ) : Measurable (b n) := (k.measurable_estimate n).snd
  have ha (n : ℕ) : Measurable (a n) := ((k.measurable_estimate n).fst.sub_const _).const_mul _
  have H := RateupSgedJoint.critical_joint_mle_power hq (show q.1=1/2 from hv) sample k hk
  have H' : TendstoInDistribution (fun n w ↦ WithLp.toLp 2 ![a n w,sqrt (n:ℝ)*(sqrt (b n w)-1)])
      atTop (fun z : V2 ↦ WithLp.toLp 2 ![z 0/SgedSubunit.joinCriticalI q 1,z 1])
      (fun _ ↦ P) (multivariateGaussian 0 (Matrix.diagonal ![SgedSubunit.joinCriticalI q 1,p 2])) := by
    refine H.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
    ext i
    fin_cases i
    · rfl
    · change sqrt (n:ℝ)*((k.estimate n w).2^(chart p).1-1) = sqrt (n:ℝ)*(sqrt (b n w)-1)
      rw [show (chart p).1=1/2 from hv,← sqrt_eq_rpow]
  have G := critical_scale_transfer a b (p 1) ha hb hfit H'
  refine G.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun z ↦ rfl)
  ext i
  fin_cases i
  · simp [a,k,q,fixedSkewKernelEstimate,chart_join_eq]
    ring <;> simp
  · simp [b,k,fixedSkewKernelEstimate]
    field_simp [hσ.ne'] <;> simp

end SGED

end Asymptotics.RateupReportedJoint
end
