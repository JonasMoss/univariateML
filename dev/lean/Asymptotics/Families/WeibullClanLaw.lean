module

public import Asymptotics.Families.ExpWeibull
public import Asymptotics.Families.PGW
import Mathlib.MeasureTheory.Integral.IntegralEqImproper
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics
import Mathlib.MeasureTheory.Integral.Bochner.Set

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics.ExpWeibull

@[expose] noncomputable def cdf (x : ℝ) (p : Param) : ℝ :=
  (1-Real.exp (-((x/p.2.1)^p.1)))^p.2.2

theorem cdf_zero {p : Param} (hp : p ∈ domain) : cdf 0 p = 0 := by
  simp [cdf,Real.zero_rpow hp.1.ne',Real.zero_rpow hp.2.2.ne']

theorem cdf_continuous {p : Param} (hp : p ∈ domain) : Continuous (fun x ↦ cdf x p) := by
  unfold cdf
  fun_prop (disch := first | exact hp.1.le | exact hp.2.2.le)

theorem cdf_derivative {p : Param} (hp : p ∈ domain) {x : ℝ} (hx : 0<x) :
    HasDerivAt (fun x ↦ cdf x p) (Real.exp (logDensity x p)) x := by
  have hxs := div_pos hx hp.2.1
  have hQ : 0<1-Real.exp (-((x/p.2.1)^p.1)) :=
    sub_pos.mpr (Real.exp_lt_one_iff.mpr (neg_lt_zero.mpr (Real.rpow_pos_of_pos hxs _)))
  have hd := ((hasDerivAt_id x).div_const p.2.1).rpow_const (p:=p.1) (Or.inl hxs.ne')
  have h := ((hd.neg.exp.const_sub 1).rpow_const (p:=p.2.2) (Or.inl hQ.ne'))
  convert h using 1
  · rfl
  · rw [logDensity_eq hp hx]
    have hbase := Real.rpow_pos_of_pos hxs p.1
    have hpow : (x/p.2.1)^(p.1-1) = (x/p.2.1)^p.1/(x/p.2.1) := by
      rw [Real.rpow_sub hxs,Real.rpow_one]
    simp only [id_eq,Pi.neg_apply]
    rw [hpow]
    rw [show Real.exp (Real.log p.1+Real.log p.2.2-Real.log x+
         p.1*Real.log (x/p.2.1)-Real.exp (Real.log (x/p.2.1)*p.1)+
         (p.2.2-1)*Real.log (1-Real.exp (-Real.exp (Real.log (x/p.2.1)*p.1)))) =
       p.1*p.2.2/x*(x/p.2.1)^p.1*Real.exp (-((x/p.2.1)^p.1))*
         (1-Real.exp (-((x/p.2.1)^p.1)))^(p.2.2-1) by
      rw [Real.exp_add,Real.exp_sub,Real.exp_add,Real.exp_sub,Real.exp_add,Real.exp_log hp.1,
        Real.exp_log hp.2.2,Real.exp_log hx,← Real.rpow_def_of_pos hxs]
      rw [show Real.exp (p.1*Real.log (x/p.2.1)) = (x/p.2.1)^p.1 by
        rw [mul_comm,← Real.rpow_def_of_pos hxs],
        show Real.exp ((p.2.2-1)*Real.log (1-Real.exp (-((x/p.2.1)^p.1)))) =
          (1-Real.exp (-((x/p.2.1)^p.1)))^(p.2.2-1) by rw [mul_comm,← Real.rpow_def_of_pos hQ],
        Real.exp_neg]
      ring]
    field_simp [hx.ne',hp.2.1.ne']
    <;> ring

theorem cdf_atTop {p : Param} (hp : p ∈ domain) :
    Tendsto (fun x ↦ cdf x p) atTop (𝓝 1) := by
  have ht : Tendsto (fun x : ℝ ↦ (x/p.2.1)^p.1) atTop atTop :=
    (tendsto_rpow_atTop hp.1).comp (tendsto_id.atTop_div_const hp.2.1)
  have h := (Real.tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp ht)).const_sub 1
  simp only [sub_zero] at h
  have H := (Real.continuousAt_rpow_const (x:=1) (q:=p.2.2) (Or.inl one_ne_zero)).tendsto.comp h
  simpa [cdf,Function.comp_def] using H

theorem density_integral {p : Param} (hp : p ∈ domain) :
    (∫ x in Ioi (0:ℝ), Real.exp (logDensity x p))=1 := by
  have h := integral_Ioi_of_hasDerivAt_of_nonneg (a:=0)
    ((cdf_continuous hp).continuousAt.continuousWithinAt)
    (fun x hx ↦ cdf_derivative hp hx) (fun x _ ↦ (Real.exp_pos _).le) (cdf_atTop hp)
  simpa [cdf_zero hp] using h

@[expose] noncomputable def law (p : Param) : Measure ℝ :=
  (volume.restrict (Ioi (0:ℝ))).withDensity (fun x ↦ ENNReal.ofReal (Real.exp (logDensity x p)))

theorem law_probability {p : Param} (hp : p ∈ domain) : IsProbabilityMeasure (law p) := by
  have hi : IntegrableOn (fun x ↦ Real.exp (logDensity x p)) (Ioi (0:ℝ)) :=
    Integrable.of_integral_ne_zero (by rw [density_integral hp]; norm_num)
  constructor
  rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ fun _ ↦ (Real.exp_pos _).le),
    density_integral hp,ENNReal.ofReal_one]

end Asymptotics.ExpWeibull

namespace Asymptotics.PGW

@[expose] noncomputable def cdf (x : ℝ) (p : Param) : ℝ :=
  1-Real.exp (1-(1+(x/p.2.1)^p.1)^p.2.2)

theorem cdf_zero {p : Param} (hp : p ∈ domain) : cdf 0 p=0 := by
  simp [cdf,Real.zero_rpow hp.1.ne']

theorem cdf_continuous {p : Param} (hp : p ∈ domain) : Continuous (fun x ↦ cdf x p) := by
  unfold cdf
  fun_prop (disch := first | exact hp.1.le | exact hp.2.2.le)

theorem cdf_derivative {p : Param} (hp : p ∈ domain) {x : ℝ} (hx : 0<x) :
    HasDerivAt (fun x ↦ cdf x p) (Real.exp (logDensity x p)) x := by
  have hxs := div_pos hx hp.2.1
  have hQ : 0<1+(x/p.2.1)^p.1 := by positivity
  have hd := ((hasDerivAt_id x).div_const p.2.1).rpow_const (p:=p.1) (Or.inl hxs.ne')
  have h := (((hd.const_add 1).rpow_const (p:=p.2.2) (Or.inl hQ.ne')).const_sub 1).exp.const_sub 1
  convert h using 1
  · rfl
  · unfold logDensity UnivariateML.ShapeFacesPGW.logDensity
    have hpow : (x/p.2.1)^(p.1-1)=(x/p.2.1)^p.1/(x/p.2.1) := by
      rw [Real.rpow_sub hxs,Real.rpow_one]
    simp only [id_eq,Pi.neg_apply]
    rw [hpow]
    rw [Real.exp_sub,Real.exp_add,Real.exp_add,Real.exp_sub,Real.exp_add,Real.exp_log hp.1,
      Real.exp_log hp.2.2,Real.exp_log hx,
      show Real.exp (p.1*Real.log (x/p.2.1))=(x/p.2.1)^p.1 by rw [mul_comm,← Real.rpow_def_of_pos hxs],
      show Real.exp ((p.2.2-1)*Real.log (1+(x/p.2.1)^p.1))=(1+(x/p.2.1)^p.1)^(p.2.2-1) by
        rw [mul_comm,← Real.rpow_def_of_pos hQ],
      show 1-(1+(x/p.2.1)^p.1)^p.2.2 = -((1+(x/p.2.1)^p.1)^p.2.2-1) by ring,Real.exp_neg]
    field_simp [hx.ne',hp.2.1.ne']
    <;> ring

theorem cdf_atTop {p : Param} (hp : p ∈ domain) :
    Tendsto (fun x ↦ cdf x p) atTop (𝓝 1) := by
  have ht : Tendsto (fun x : ℝ ↦ (x/p.2.1)^p.1) atTop atTop :=
    (tendsto_rpow_atTop hp.1).comp (tendsto_id.atTop_div_const hp.2.1)
  have H := (tendsto_rpow_atTop hp.2.2).comp (tendsto_atTop_add_const_left _ 1 ht)
  have he := Real.tendsto_exp_atBot.comp (tendsto_atBot_add_const_left _ 1 (tendsto_neg_atTop_atBot.comp H))
  simpa [cdf,Function.comp_def,sub_eq_add_neg] using he.const_sub 1

theorem density_integral {p : Param} (hp : p ∈ domain) :
    (∫ x in Ioi (0:ℝ), Real.exp (logDensity x p))=1 := by
  have h := integral_Ioi_of_hasDerivAt_of_nonneg (a:=0)
    ((cdf_continuous hp).continuousAt.continuousWithinAt)
    (fun x hx ↦ cdf_derivative hp hx) (fun x _ ↦ (Real.exp_pos _).le) (cdf_atTop hp)
  simpa [cdf_zero hp] using h

@[expose] noncomputable def law (p : Param) : Measure ℝ :=
  (volume.restrict (Ioi (0:ℝ))).withDensity (fun x ↦ ENNReal.ofReal (Real.exp (logDensity x p)))

theorem law_probability {p : Param} (hp : p ∈ domain) : IsProbabilityMeasure (law p) := by
  have hi : IntegrableOn (fun x ↦ Real.exp (logDensity x p)) (Ioi (0:ℝ)) :=
    Integrable.of_integral_ne_zero (by rw [density_integral hp]; norm_num)
  constructor
  rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ fun _ ↦ (Real.exp_pos _).le),
    density_integral hp,ENNReal.ofReal_one]

end Asymptotics.PGW

end
