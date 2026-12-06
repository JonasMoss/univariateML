module
public import Asymptotics.Families.HalfNormalSelectionConfine
public import Asymptotics.Families.HalfNormalSelectionCoupling

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HalfNormalSelectionMargin
open UnivariateML.SkewLSGaussian (Φ cdf_pos cdf_lt_one cdf_continuous cdf_reflect cdf_strictMono cdf_zero)

noncomputable def defect (d a x : ℝ) := 1-Φ ((x-d)/a)
noncomputable def mark (d a x : ℝ) := defect d a x+(defect d a x)^2/4

theorem defect_bounds (d a x : ℝ) : 0≤defect d a x ∧ defect d a x≤1 :=
  ⟨sub_nonneg.mpr (cdf_lt_one _).le,by unfold defect; linarith [cdf_pos ((x-d)/a)]⟩

theorem mark_cont (d a : ℝ) : Continuous (mark d a) := by
  unfold mark defect
  exact (continuous_const.sub (cdf_continuous.comp (by fun_prop))).add
    (((continuous_const.sub (cdf_continuous.comp (by fun_prop))).pow 2).div_const 4)

theorem mark_nonneg (d a x : ℝ) : 0≤mark d a x :=
  add_nonneg (defect_bounds d a x).1 (div_nonneg (sq_nonneg _) (by norm_num))
theorem mark_lower (d a x : ℝ) : defect d a x≤mark d a x := by
  unfold mark
  linarith [sq_nonneg (defect d a x)]

/-- The bounded minorant captures the strictly positive logarithmic
loss gap without integrating the unbounded log CDF near an inward join. -/
theorem mark_le_loss (d a x : ℝ) : mark d a x≤ -log (Φ ((x-d)/a)) := by
  let y := Φ ((x-d)/a)
  let z := sqrt y
  have hy : 0<y := cdf_pos _
  have hz : 0<z := sqrt_pos.mpr hy
  have hz1 : z≤1 := sqrt_le_one.mpr (cdf_lt_one _).le
  have hsq : z^2=y := sq_sqrt hy.le
  have hl := log_le_sub_one_of_pos hz
  have hh : 2*log z=log y := by unfold z; rw [log_sqrt hy.le]; ring
  have hq : (1-y)^2≤4*(1-z)^2 := by
    have h : 0≤1-z := sub_nonneg.mpr hz1
    have h' : 0≤1+z := by positivity
    have h'' : 1+z≤2 := by linarith
    have hmul := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ h' h'' 2) (sq_nonneg (1-z))
    rw [← mul_pow] at hmul
    have he : (1-z)*(1+z)=1-y := by nlinarith
    rw [he] at hmul
    linarith
  change (1-y)+(1-y)^2/4≤ -log y
  nlinarith [sq_nonneg (1-z)]

theorem defect_cont (d a : ℝ) : Continuous (defect d a) :=
  continuous_const.sub (cdf_continuous.comp (by fun_prop))

theorem defect_reflection (d a x : ℝ) :
    defect d a (2*d-x)=1-defect d a x := by
  unfold defect
  rw [show (2*d-x-d)/a= -((x-d)/a) by ring,cdf_reflect]

theorem defect_integral {d a : ℝ} (hd : 0≤d) :
    (∫ x in 0..2*d,defect d a x)=d := by
  have h := intervalIntegral.integral_comp_sub_left (f:=defect d a) (a:=0) (b:=2*d) (2*d)
  have he : (∫ x in 0..2*d,defect d a (2*d-x))=∫ x in 0..2*d,defect d a x := by
    simpa only [sub_self,sub_zero] using h
  simp_rw [defect_reflection] at he
  rw [intervalIntegral.integral_sub (continuous_const.intervalIntegrable _ _) ((defect_cont d a).intervalIntegrable _ _),
    intervalIntegral.integral_const] at he
  simp only [sub_zero,smul_eq_mul,mul_one] at he
  linarith

theorem mark_integral_inward {d a : ℝ} (hd : 0≤d) (ha : 0<a) :
    (17/16)*d≤∫ x in 0..2*d,mark d a x := by
  have h0 := defect_integral (a:=a) hd
  have hi : IntervalIntegrable (defect d a) volume 0 (2*d) := (defect_cont d a).intervalIntegrable (0:ℝ) (2*d)
  have hsq : Continuous (fun x ↦ (defect d a x)^2/4) := ((defect_cont d a).pow 2).div_const 4
  have hlow : (1/16)*d≤∫ x in 0..d,(defect d a x)^2/4 := by
    have h := intervalIntegral.integral_mono_on (μ:=volume) hd (continuous_const.intervalIntegrable 0 d)
      (hsq.intervalIntegrable 0 d) (f:=fun _ : ℝ ↦ (1/16:ℝ)) (fun x hx ↦ by
        have hh : (x-d)/a≤0 := div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr hx.2) ha.le
        have hcdf := cdf_strictMono.monotone hh
        rw [UnivariateML.SkewLSGaussian.cdf_zero] at hcdf
        have hdef : 1/2≤defect d a x := by unfold defect; linarith
        nlinarith [pow_le_pow_left₀ (by norm_num : (0:ℝ)≤1/2) hdef 2])
    rw [intervalIntegral.integral_const] at h
    simp only [sub_zero,smul_eq_mul] at h
    simpa [mul_comm] using h
  have htail : 0≤∫ x in d..2*d,(defect d a x)^2/4 :=
    intervalIntegral.integral_nonneg_of_forall (by linarith) (fun _ ↦ by positivity)
  have hsum := intervalIntegral.integral_add_adjacent_intervals (hsq.intervalIntegrable (μ:=volume) 0 d) (hsq.intervalIntegrable (μ:=volume) d (2*d))
  unfold mark
  rw [intervalIntegral.integral_add hi (hsq.intervalIntegrable _ _),h0]
  linarith

theorem mark_integral_width {d a : ℝ} (hd : 0≤d) (ha : 0<a) :
    (1-Φ 1)*a≤∫ x in 0..a,mark d a x := by
  have h := intervalIntegral.integral_mono_on (μ:=volume) ha.le (continuous_const.intervalIntegrable 0 a)
    ((mark_cont d a).intervalIntegrable 0 a) (f:=fun _ : ℝ ↦ 1-Φ 1) (fun x hx ↦ by
      have hh : (x-d)/a≤1 := (div_le_iff₀ ha).mpr (by linarith [hx.2])
      have hcdf := cdf_strictMono.monotone hh
      exact (show 1-Φ 1≤defect d a x by unfold defect; linarith).trans (mark_lower _ _ _))
  simp [intervalIntegral.integral_const,smul_eq_mul,mul_comm] at h
  linarith

/-- A compact-window population margin uniform in the ratio of
inward join to transition width. This is the coercivity inequality
required by the selection-edge peeling argument. -/
theorem uniform_population_margin {d a : ℝ} (hd : 0≤d) (ha : 0<a) :
    d+((1-Φ 1)/32)*max d a≤∫ x in 0..2*max d a,mark d a x := by
  let p := 1-Φ 1
  let w := max d a
  have hp : 0<p := sub_pos.mpr (cdf_lt_one _)
  have hp1 : p≤1 := by unfold p; linarith [cdf_pos 1]
  have hw : 0<w := ha.trans_le (le_max_right _ _)
  have htail (x : ℝ) (hx : x≤2*w) : 0≤∫ u in x..2*w,mark d a u :=
    intervalIntegral.integral_nonneg_of_forall hx (mark_nonneg _ _)
  have hsum (x : ℝ) : (∫ u in 0..x,mark d a u)+(∫ u in x..2*w,mark d a u)=∫ u in 0..2*w,mark d a u :=
    intervalIntegral.integral_add_adjacent_intervals ((mark_cont d a).intervalIntegrable _ _) ((mark_cont d a).intervalIntegrable _ _)
  change d+p/32*w≤_
  by_cases h : p*w/2≤d
  · have h1 := mark_integral_inward hd ha
    have h2 := htail (2*d) (by unfold w; gcongr; exact le_max_left _ _)
    have h3 := hsum (2*d)
    linarith
  · have hwd : d<w := by
      apply lt_of_lt_of_le (lt_of_not_ge h)
      have hmul := mul_le_mul_of_nonneg_right hp1 hw.le
      linarith
    have hwa : w=a := max_eq_right (by
      by_contra! hh
      have he : w=d := max_eq_left hh.le
      exact (lt_irrefl _ (he ▸ hwd)))
    have h1 := mark_integral_width hd ha
    have h2 := htail a (by rw [hwa]; linarith)
    have h3 := hsum a
    have hpw : p*w=p*a := congrArg (fun x : ℝ ↦ p*x) hwa
    change p*a≤_ at h1
    change d+p/32*w≤∫ x in 0..2*w,mark d a x
    linarith

#print axioms uniform_population_margin
#print axioms mark_le_loss
end Asymptotics.HalfNormalSelectionMargin
end
