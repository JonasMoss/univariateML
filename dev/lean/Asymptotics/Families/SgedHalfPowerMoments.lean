module
public import Asymptotics.Families.SgedSubunitMoments
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter width loss logDensity density law density_pos density_measurable)

noncomputable def halfPower (p : Parameter) (left : Bool) (k : ℝ) (x : ℝ) :=
  if left then (Iio p.2.1).indicator (fun x ↦ ((p.2.1-x)/p.2.2.1)^k) x
  else (Ioi p.2.1).indicator (fun x ↦ ((x-p.2.1)/p.2.2.2)^k) x

theorem halfPower_measurable (p : Parameter) (left : Bool) (k : ℝ) : Measurable (halfPower p left k) := by
  cases left
  · exact (by fun_prop : Measurable (fun x : ℝ ↦ ((x-p.2.1)/p.2.2.2)^k)).indicator measurableSet_Ioi
  · exact (by fun_prop : Measurable (fun x : ℝ ↦ ((p.2.1-x)/p.2.2.1)^k)).indicator measurableSet_Iio

theorem halfPower_nonneg (p : Parameter) (hp : p∈domain) (left : Bool) (k x : ℝ) : 0≤halfPower p left k x := by
  cases left
  · by_cases hx : x∈Ioi p.2.1
    · simpa [halfPower,indicator_of_mem hx] using rpow_nonneg (div_nonneg (sub_nonneg.mpr hx.le) hp.2.2.le) k
    · simp [halfPower,indicator_of_notMem hx]
  · by_cases hx : x∈Iio p.2.1
    · simpa [halfPower,indicator_of_mem hx] using rpow_nonneg (div_nonneg (sub_nonneg.mpr hx.le) hp.2.1.le) k
    · simp [halfPower,indicator_of_notMem hx]

/-- Half-line moments in standardized kernel units. The shape may be any
positive number and the order may be negative down to -1. -/
theorem halfPower_moment {p : Parameter} (hp : p∈domain) (left : Bool) {k : ℝ} (hk : -1<k) :
    (∫ x,halfPower p left k x ∂law p)=
      ((if left then p.2.2.1 else p.2.2.2)/width p)*Gamma ((k+1)/p.1)/Gamma (1/p.1) := by
  rw [law,integral_withDensity_eq_integral_toReal_smul (density_measurable p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_pos p _).le,smul_eq_mul]
  have ht := (measurePreserving_add_right (volume : Measure ℝ) p.2.1).integral_comp
    (Homeomorph.addRight p.2.1).measurableEmbedding (fun x ↦ density p x*halfPower p left k x)
  rw [← ht]
  have he (y : ℝ) : density p (y+p.2.1)*halfPower p left k (y+p.2.1)=
      (width p*Gamma (1+1/p.1))⁻¹*(if left then
        (Iio (0:ℝ)).indicator (fun z ↦ ((-z)/p.2.2.1)^k*exp (-((-z)/p.2.2.1)^p.1)) y
      else (Ioi (0:ℝ)).indicator (fun z ↦ (z/p.2.2.2)^k*exp (-(z/p.2.2.2)^p.1)) y) := by
    rw [density_eq hp]
    cases left
    · by_cases hy : 0<y
      · have h : p.2.1<y+p.2.1 := by linarith
        simp only [halfPower,Bool.false_eq_true,ite_false,indicator_of_mem (show y+p.2.1∈Ioi p.2.1 from h),
          indicator_of_mem (show y∈Ioi 0 from hy)]
        rw [loss_right hp h.le,add_sub_cancel_right]
        ring
      · have h : y+p.2.1∉Ioi p.2.1 := by intro hh; apply hy; linarith [show p.2.1<y+p.2.1 from hh]
        simp [halfPower,indicator_of_notMem h,indicator_of_notMem (show y∉Ioi 0 from hy)]
    · by_cases hy : y<0
      · have h : y+p.2.1<p.2.1 := by linarith
        simp only [halfPower,ite_true,indicator_of_mem (show y+p.2.1∈Iio p.2.1 from h),
          indicator_of_mem (show y∈Iio 0 from hy)]
        rw [loss_left hp h.le,show p.2.1-(y+p.2.1)= -y by ring]
        ring
      · have h : y+p.2.1∉Iio p.2.1 := by intro hh; apply hy; linarith [show y+p.2.1<p.2.1 from hh]
        simp [halfPower,indicator_of_notMem h,indicator_of_notMem (show y∉Iio 0 from hy)]
  change (∫ y,density p (y+p.2.1)*halfPower p left k (y+p.2.1))=_
  simp_rw [he]
  rw [integral_const_mul]
  cases left
  · simp only [Bool.false_eq_true,ite_false]
    rw [integral_indicator measurableSet_Ioi,right_standardized_moment hp.1 hp.2.2 hk]
    rw [add_comm 1 _,Gamma_add_one (one_div_ne_zero hp.1.ne')]
    field_simp [(width_pos hp).ne',hp.1.ne',(Gamma_pos_of_pos (one_div_pos.mpr hp.1)).ne']
  · simp only [ite_true]
    rw [integral_indicator measurableSet_Iio]
    have hn : MeasurePreserving (fun x : ℝ ↦ -x) volume volume :=
      ⟨measurable_neg,Measure.map_neg_eq_self volume⟩
    have hpre : (fun x : ℝ ↦ -x) ⁻¹' Ioi (0:ℝ)=Iio 0 := by ext x;simp
    have hh := hn.setIntegral_preimage_emb (Homeomorph.neg ℝ).measurableEmbedding
      (s := Ioi (0:ℝ)) (fun y ↦ ((-(-y))/p.2.2.1)^k*exp (-((-(-y))/p.2.2.1)^p.1))
    rw [hpre] at hh
    simp only [neg_neg] at hh
    have hh' := hn.setIntegral_preimage_emb (Homeomorph.neg ℝ).measurableEmbedding
      (s := Ioi (0:ℝ)) (fun y ↦ (y/p.2.2.1)^k*exp (-(y/p.2.2.1)^p.1))
    rw [hpre] at hh'
    rw [hh',right_standardized_moment hp.1 hp.2.1 hk]
    rw [add_comm 1 _,Gamma_add_one (one_div_ne_zero hp.1.ne')]
    field_simp [(width_pos hp).ne',hp.1.ne',(Gamma_pos_of_pos (one_div_pos.mpr hp.1)).ne']

theorem halfPower_integrable {p : Parameter} (hp : p∈domain) (left : Bool) {k : ℝ} (hk : -1<k) :
    Integrable (halfPower p left k) (law p) := by
  apply Integrable.of_integral_ne_zero
  rw [halfPower_moment hp left hk]
  have h : 0<(if left then p.2.2.1 else p.2.2.2) := by cases left <;> simp [hp.2.1,hp.2.2]
  exact (div_pos (mul_pos (div_pos h (width_pos hp)) (Gamma_pos_of_pos (div_pos (by linarith) hp.1)))
    (Gamma_pos_of_pos (one_div_pos.mpr hp.1))).ne'

theorem halfPower_mul (p : Parameter) (hp : p∈domain) (left : Bool) (k j x : ℝ) :
    halfPower p left k x*halfPower p left j x=halfPower p left (k+j) x := by
  cases left
  · by_cases hx : x∈Ioi p.2.1
    · simp [halfPower,indicator_of_mem hx,rpow_add (div_pos (sub_pos.mpr hx) hp.2.2)]
    · simp [halfPower,indicator_of_notMem hx]
  · by_cases hx : x∈Iio p.2.1
    · simp [halfPower,indicator_of_mem hx,rpow_add (div_pos (sub_pos.mpr hx) hp.2.1)]
    · simp [halfPower,indicator_of_notMem hx]

theorem halfPower_cross (p : Parameter) (k j x : ℝ) :
    halfPower p true k x*halfPower p false j x=0 := by
  by_cases hx : x∈Iio p.2.1
  · have hn : x∉Ioi p.2.1 := fun h ↦ lt_asymm (show x<p.2.1 from hx) h
    simp [halfPower,indicator_of_notMem hn]
  · simp [halfPower,indicator_of_notMem hx]

theorem halfPower_memLp {p : Parameter} (hp : p∈domain) (left : Bool) {k : ℝ} (hk : -1<2*k) :
    MemLp (halfPower p left k) 2 (law p) := by
  apply (memLp_two_iff_integrable_sq (halfPower_measurable p left k).aestronglyMeasurable).mpr
  have he (x : ℝ) : halfPower p left k x^2=halfPower p left (2*k) x := by
    rw [pow_two,halfPower_mul p hp,show k+k=2*k by ring]
  simp_rw [he]
  exact halfPower_integrable hp left hk

noncomputable def leftFraction (p : Parameter) := p.2.2.1/width p
noncomputable def rightFraction (p : Parameter) := p.2.2.2/width p
noncomputable def halfLoss (p : Parameter) (left : Bool) := halfPower p left p.1
noncomputable def halfRateScore (p : Parameter) (left : Bool) (x : ℝ) :=
  (if left then leftFraction p else rightFraction p)/p.1-halfLoss p left x

theorem halfLoss_mean {p : Parameter} (hp : p∈domain) (left : Bool) :
    (∫ x,halfLoss p left x ∂law p)=(if left then leftFraction p else rightFraction p)/p.1 := by
  unfold halfLoss leftFraction rightFraction
  rw [halfPower_moment hp left (by linarith [hp.1])]
  rw [show (p.1+1)/p.1=1/p.1+1 by field_simp [hp.1.ne'];ring,
    Gamma_add_one (one_div_ne_zero hp.1.ne')]
  have hg : Gamma (1/p.1)≠0 := (Gamma_pos_of_pos (one_div_pos.mpr hp.1)).ne'
  cases left <;> simp <;> field_simp [hg,hp.1.ne',(width_pos hp).ne']

theorem halfLoss_second {p : Parameter} (hp : p∈domain) (left : Bool) :
    (∫ x,halfLoss p left x^2 ∂law p)=
      (if left then leftFraction p else rightFraction p)*(1/p.1+1)*(1/p.1) := by
  have he (x : ℝ) : halfLoss p left x^2=halfPower p left (2*p.1) x := by
    unfold halfLoss
    rw [pow_two,halfPower_mul p hp,show p.1+p.1=2*p.1 by ring]
  simp_rw [he]
  rw [halfPower_moment hp left (by linarith [hp.1])]
  rw [show (2*p.1+1)/p.1=(1/p.1+1)+1 by field_simp [hp.1.ne'];ring,
    Gamma_add_one (by have := hp.1; positivity : 1/p.1+1≠0),
    Gamma_add_one (one_div_ne_zero hp.1.ne')]
  have hg : Gamma (1/p.1)≠0 := (Gamma_pos_of_pos (one_div_pos.mpr hp.1)).ne'
  unfold leftFraction rightFraction
  cases left <;> simp <;> field_simp [hg,hp.1.ne',(width_pos hp).ne']

theorem halfRateScore_memLp {p : Parameter} (hp : p∈domain) (left : Bool) :
    MemLp (halfRateScore p left) 2 (law p) := by
  let := probability hp
  exact (memLp_const _).sub (halfPower_memLp hp left (by linarith [hp.1]))

theorem halfRateScore_mean {p : Parameter} (hp : p∈domain) (left : Bool) :
    (∫ x,halfRateScore p left x ∂law p)=0 := by
  let := probability hp
  unfold halfRateScore
  have h : Integrable (halfLoss p left) (law p) := halfPower_integrable hp left (by linarith [hp.1])
  rw [integral_sub (integrable_const _) h,
    integral_const,halfLoss_mean hp]
  simp

theorem joinScore_halfPower {p : Parameter} (hp : p∈domain) (left : Bool) (k x : ℝ) :
    joinScore p x*halfPower p left k x =
      (if left then -(p.1/p.2.2.1) else p.1/p.2.2.2)*halfPower p left (k+p.1-1) x := by
  cases left
  · by_cases hx : x∈Ioi p.2.1
    · have h : p.2.1<x := hx
      simp only [halfPower,Bool.false_eq_true,ite_false,indicator_of_mem hx,joinScore,ite_eq_right (not_lt_of_ge h.le),ite_eq_left h]
      rw [mul_assoc,show (k+p.1-1)= (p.1-1)+k by ring,
        rpow_add (div_pos (sub_pos.mpr h) hp.2.2)]
    · simp [halfPower,indicator_of_notMem hx]
  · by_cases hx : x∈Iio p.2.1
    · have h : x<p.2.1 := hx
      simp only [halfPower,ite_true,indicator_of_mem hx,joinScore,ite_eq_left h]
      rw [mul_assoc,show (k+p.1-1)= (p.1-1)+k by ring,
        rpow_add (div_pos (sub_pos.mpr h) hp.2.1)]
    · simp [halfPower,indicator_of_notMem hx]

theorem joinScore_halfLoss_integral {p : Parameter} (hp : p∈domain) (left : Bool) :
    (∫ x,joinScore p x*halfLoss p left x ∂law p)=
      (if left then -p.1 else p.1)/(width p*Gamma (1/p.1)) := by
  simp_rw [halfLoss,joinScore_halfPower hp]
  rw [integral_const_mul,halfPower_moment hp left (by linarith [hp.1])]
  rw [show (p.1+p.1-1+1)/p.1=2 by field_simp [hp.1.ne'];ring]
  norm_num [Gamma_nat_eq_factorial]
  have hG : Gamma (1/p.1)≠0 := (Gamma_pos_of_pos (one_div_pos.mpr hp.1)).ne'
  cases left <;> simp <;> field_simp [hG,(width_pos hp).ne',hp.2.1.ne',hp.2.2.ne']
end Asymptotics.SgedSubunit
end
