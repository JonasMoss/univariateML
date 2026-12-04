module

public import Asymptotics.Families.ShiftedGompertz
public import Asymptotics.Confine.Basic
public import Mathlib.MeasureTheory.Integral.Bochner.Set
import Mathlib.MeasureTheory.Measure.OpenPos
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.ShiftedGompertz

@[expose] noncomputable def law (p : Param) : Measure ℝ :=
  (volume.restrict (Ioi (0:ℝ))).withDensity (fun x ↦ ENNReal.ofReal (Real.exp (logDensity x p)))

theorem measurable_logDensity (p : Param) : Measurable (fun x ↦ logDensity x p) := by
  unfold logDensity
  fun_prop

theorem law_probability {p : Param} (hp : p ∈ domain) : IsProbabilityMeasure (law p) := by
  have hi : IntegrableOn (fun x ↦ Real.exp (logDensity x p)) (Ioi (0:ℝ)) :=
    Integrable.of_integral_ne_zero (show (∫ x in Ioi (0:ℝ),Real.exp (logDensity x p)) ≠ 0 by
      rw [density_integral hp.1 hp.2]; norm_num)
  constructor
  rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ fun _ ↦ (Real.exp_pos _).le),
    density_integral hp.1 hp.2,ENNReal.ofReal_one]

theorem law_ae_pos (p : Param) : ∀ᵐ x ∂law p, 0 < x :=
  (withDensity_absolutelyContinuous _ _).ae_le (ae_restrict_mem measurableSet_Ioi)

theorem factor_bounds {p : Param} (hp : p ∈ domain) {x : ℝ} (hx : 0 ≤ x) :
    1 ≤ 1+p.2*(1-Real.exp (-p.1*x)) ∧ 1+p.2*(1-Real.exp (-p.1*x)) ≤ 1+p.2 := by
  have hη : 0 ≤ p.2 := hp.2
  have hb : 0 < p.1 := hp.1
  have hE : Real.exp (-p.1*x) ≤ 1 :=
    Real.exp_le_one_iff.mpr (by nlinarith)
  constructor
  · nlinarith [mul_nonneg hη (sub_nonneg.mpr hE)]
  · nlinarith [mul_nonneg hη (Real.exp_pos (-p.1*x)).le]

theorem logDensity_upper {p : Param} (hp : p ∈ domain) {x : ℝ} (hx : 0 ≤ x) :
    logDensity x p ≤ Real.log p.1 + Real.log (1+p.2) - p.1*x := by
  obtain ⟨h1,h2⟩ := factor_bounds hp hx
  have hl := Real.log_le_log (zero_lt_one.trans_le h1) h2
  unfold logDensity
  linarith [mul_nonneg hp.2 (Real.exp_pos (-p.1*x)).le]

theorem logDensity_lower {p : Param} (hp : p ∈ domain) {x : ℝ} (hx : 0 ≤ x) :
    Real.log p.1-p.1*x-p.2 ≤ logDensity x p := by
  have hb : 0 < p.1 := hp.1
  have hη : 0 ≤ p.2 := hp.2
  have hE : Real.exp (-p.1*x) ≤ 1 := Real.exp_le_one_iff.mpr (by nlinarith)
  have hl := Real.log_nonneg (factor_bounds hp hx).1
  unfold logDensity
  nlinarith [mul_le_mul_of_nonneg_left hE hη]

/-- Laplace-type envelope in the moving center log(1+eta)/b.
This is uniform over the entire shape domain including its zero face. -/
theorem logDensity_center_bound {p : Param} (hp : p ∈ domain) {x : ℝ} (hx : 0 ≤ x) :
    logDensity x p ≤ Real.log p.1 + 1 - |Real.log (1+p.2)-p.1*x| := by
  have hη : 0 ≤ p.2 := hp.2
  have hb : 0 < p.1 := hp.1
  let z := Real.log (1+p.2)-p.1*x
  have hz : Real.exp z = (1+p.2)*Real.exp (-p.1*x) := by
    rw [show z = Real.log (1+p.2)+(-p.1*x) by dsimp [z]; ring,
      Real.exp_add,Real.exp_log (by linarith)]
  have he : Real.exp (-p.1*x) ≤ 1 :=
    Real.exp_le_one_iff.mpr (by nlinarith)
  have hl := Real.log_le_log (zero_lt_one.trans_le (factor_bounds hp hx).1)
    (factor_bounds hp hx).2
  have hbase : logDensity x p ≤ Real.log p.1+z-Real.exp z+1 := by
    rw [hz]
    unfold logDensity z
    linarith
  have h : z - Real.exp z ≤ -|z| := by
    rcases le_total z 0 with h | h
    · rw [abs_of_nonpos h]
      linarith [Real.exp_pos z]
    · rw [abs_of_nonneg h]
      have he := Real.add_one_le_exp (z-Real.log 2)
      rw [Real.exp_sub,Real.exp_log two_pos] at he
      have hl := Real.log_le_sub_one_of_pos two_pos
      linarith
  linarith

theorem exp_tilt_integrable {p : Param} (hp : p ∈ domain) {R : ℝ} (hR : R < p.1) :
    Integrable (fun x ↦ Real.exp (R*x)) (law p) := by
  have hb : 0 < p.1 := hp.1
  let C := p.1*(1+p.2)
  have hi : IntegrableOn (fun x : ℝ ↦ C*Real.exp (-(p.1-R)*x)) (Ioi 0) := by
    apply Integrable.const_mul
    exact integrableOn_exp_mul_Ioi (a:= -(p.1-R)) (by linarith) 0
  rw [law,integrable_withDensity_iff_integrable_smul'
    (measurable_logDensity p).exp.ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  refine hi.mono' ?_ ?_
  · exact ((measurable_logDensity p).exp.ennreal_ofReal.ennreal_toReal.smul
      (by fun_prop : Measurable (fun x : ℝ ↦ Real.exp (R*x)))).aestronglyMeasurable
  · filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
    change 0 < x at hx
    simp only [ENNReal.toReal_ofReal (Real.exp_pos _).le,smul_eq_mul,
      Real.norm_eq_abs,abs_of_nonneg (mul_nonneg (Real.exp_pos _).le (Real.exp_pos _).le)]
    rw [← Real.exp_add]
    calc
      _ ≤ Real.exp (Real.log p.1+Real.log (1+p.2)-p.1*x+R*x) :=
        Real.exp_le_exp.mpr (by linarith [logDensity_upper hp hx.le])
      _ = _ := by
        rw [show Real.log p.1+Real.log (1+p.2)-p.1*x+R*x =
          Real.log p.1+Real.log (1+p.2)+(-(p.1-R)*x) by ring,
          Real.exp_add,Real.exp_add,Real.exp_log hb,Real.exp_log (show 0 < 1+p.2 by have hη : 0 ≤ p.2 := hp.2; linarith)]

theorem obs_integrable {p : Param} (hp : p ∈ domain) : Integrable (fun x : ℝ ↦ x) (law p) := by
  have hb : 0 < p.1 := hp.1
  have hi := (exp_tilt_integrable hp (show p.1/2 < p.1 by linarith)).const_mul (2/p.1)
  refine hi.mono' measurable_id.aestronglyMeasurable ?_
  filter_upwards [law_ae_pos p] with x hx
  rw [Real.norm_eq_abs,abs_of_pos hx]
  have he := Real.add_one_le_exp (p.1/2*x)
  have h := mul_le_mul_of_nonneg_left (show p.1/2*x ≤ Real.exp (p.1/2*x) by linarith) (show 0 ≤ 2/p.1 by positivity)
  convert h using 1 <;> field_simp [hb.ne']

theorem logDensity_integrable {p q : Param} (hp : p ∈ domain) (hq : q ∈ domain) :
    Integrable (fun x ↦ logDensity x q) (law p) := by
  let := law_probability hp
  have hi := (integrable_const (|Real.log q.1|+q.2+Real.log (1+q.2))).add
    ((obs_integrable hp).const_mul q.1)
  refine hi.mono' (measurable_logDensity q).aestronglyMeasurable ?_
  filter_upwards [law_ae_pos p] with x hx
  have hη : 0 ≤ q.2 := hq.2
  have hb : 0 < q.1 := hq.1
  have hl : 0 ≤ Real.log (1+q.2) := Real.log_nonneg (by linarith)
  rw [Real.norm_eq_abs]
  apply abs_le.mpr
  change -(|Real.log q.1|+q.2+Real.log (1+q.2)+q.1*x) ≤ logDensity x q ∧ logDensity x q ≤ |Real.log q.1|+q.2+Real.log (1+q.2)+q.1*x
  constructor <;> linarith [logDensity_upper hq hx.le,logDensity_lower hq hx.le,
    le_abs_self (Real.log q.1),neg_abs_le (Real.log q.1),mul_nonneg hb.le hx.le]

theorem tail_intercept {p : Param} (hp : p ∈ domain) :
    Tendsto (fun x : ℝ ↦ logDensity x p+p.1*x) atTop
      (𝓝 (Real.log p.1+Real.log (1+p.2))) := by
  have hb : 0 < p.1 := hp.1
  have hη : 0 ≤ p.2 := hp.2
  have h := Real.tendsto_exp_atBot.comp (tendsto_id.const_mul_atTop_of_neg (neg_neg_of_pos hb))
  have hv : Tendsto (fun x : ℝ ↦ 1+p.2*(1-Real.exp (-p.1*x))) atTop (𝓝 (1+p.2)) := by
    simpa [Function.comp_def] using
      ((tendsto_const_nhds (x:=(1:ℝ))).add (((tendsto_const_nhds (x:=(1:ℝ))).sub h).const_mul p.2))
  have hl := (Real.continuousAt_log (show 1+p.2 ≠ 0 by linarith)).tendsto.comp hv
  have H := ((tendsto_const_nhds (x:=Real.log p.1)).sub (h.const_mul p.2)).add hl
  simp only [mul_zero,sub_zero] at H
  apply H.congr'
  exact Eventually.of_forall fun x ↦ by unfold logDensity; simp only [Function.comp_apply,id_eq]; ring

theorem tail_slope {p : Param} (hp : p ∈ domain) :
    Tendsto (fun x : ℝ ↦ logDensity x p / x) atTop (𝓝 (-p.1)) := by
  have H := (tail_intercept hp).mul tendsto_inv_atTop_zero
  simp only [mul_zero] at H
  have H' := H.sub_const p.1
  simp only [zero_sub] at H'
  apply H'.congr'
  filter_upwards [eventually_gt_atTop (0:ℝ)] with x hx
  field_simp [hx.ne']; ring

theorem logDensity_identifiable {p q : Param} (hp : p ∈ domain) (hq : q ∈ domain)
    (he : EqOn (fun x ↦ logDensity x p) (fun x ↦ logDensity x q) (Ioi 0)) : p=q := by
  have he' : (fun x ↦ logDensity x p / x) =ᶠ[atTop]
      (fun x ↦ logDensity x q / x) := by
    filter_upwards [eventually_gt_atTop (0:ℝ)] with x hx
    rw [show logDensity x p = logDensity x q from he hx]
  have hb : p.1=q.1 := neg_injective (tendsto_nhds_unique
    ((tail_slope hp).congr' he') (tail_slope hq))
  have he'' : (fun x ↦ logDensity x p+p.1*x) =ᶠ[atTop]
      (fun x ↦ logDensity x q+q.1*x) := by
    filter_upwards [eventually_gt_atTop (0:ℝ)] with x hx
    rw [show logDensity x p = logDensity x q from he hx,hb]
  have H := tendsto_nhds_unique ((tail_intercept hp).congr' he'') (tail_intercept hq)
  rw [hb,add_right_inj] at H
  have hpη : 0 ≤ p.2 := hp.2
  have hqη : 0 ≤ q.2 := hq.2
  have h := congrArg Real.exp H
  rw [Real.exp_log (show 0<1+p.2 by linarith),Real.exp_log (show 0<1+q.2 by linarith)] at h
  exact Prod.ext hb (by linarith)

theorem logDensity_x_continuousOn {p : Param} (hp : p ∈ domain) :
    ContinuousOn (fun x ↦ logDensity x p) (Ioi 0) := by
  intro x hx
  have hpos : 0 < 1+p.2*(1-Real.exp (-p.1*x)) :=
    zero_lt_one.trans_le (factor_bounds hp hx.le).1
  unfold logDensity
  apply ContinuousAt.continuousWithinAt
  fun_prop (disch := exact hpos.ne')

theorem likelihood_ratio_integral {p q : Param} (hp : p ∈ domain) (hq : q ∈ domain) :
    Integrable (fun x ↦ Real.exp (logDensity x q-logDensity x p)) (law p) ∧
      (∫ x,Real.exp (logDensity x q-logDensity x p) ∂law p) = 1 := by
  have hm := (measurable_logDensity p).exp.ennreal_ofReal
  have hmul : (fun x ↦ (ENNReal.ofReal (Real.exp (logDensity x p))).toReal •
      Real.exp (logDensity x q-logDensity x p)) =
        fun x ↦ Real.exp (logDensity x q) := by
    funext x
    rw [ENNReal.toReal_ofReal (Real.exp_pos _).le,smul_eq_mul,← Real.exp_add]
    congr 1
    ring
  constructor
  · rw [law,integrable_withDensity_iff_integrable_smul' hm
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top),hmul]
    exact Integrable.of_integral_ne_zero (by rw [density_integral hq.1 hq.2]; norm_num)
  · rw [law,integral_withDensity_eq_integral_toReal_smul hm
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top),hmul,density_integral hq.1 hq.2]

theorem expected_logDensity_lt {p q : Param} (hp : p ∈ domain) (hq : q ∈ domain) (hne : q ≠ p) :
    (∫ x,logDensity x q ∂law p) < ∫ x,logDensity x p ∂law p := by
  let := law_probability hp
  let L (x : ℝ) := logDensity x q-logDensity x p
  let U (x : ℝ) := Real.exp (L x)-1-L x
  have hL : Integrable L (law p) := (logDensity_integrable hp hq).sub (logDensity_integrable hp hp)
  have hr := likelihood_ratio_integral hp hq
  have hU : Integrable U (law p) := (hr.1.sub (integrable_const _)).sub hL
  have hUnn (x : ℝ) : 0 ≤ U x := by
    have h := Real.log_le_sub_one_of_pos (Real.exp_pos (L x))
    rw [Real.log_exp] at h
    dsimp [U]; linarith
  have hUint : (∫ x,U x ∂law p) =
      (∫ x,logDensity x p ∂law p) - ∫ x,logDensity x q ∂law p := by
    have hA : Integrable (fun x ↦ Real.exp (L x)-1) (law p) :=
      hr.1.sub (integrable_const (1:ℝ))
    calc
      (∫ x,U x ∂law p) = (∫ x,Real.exp (L x)-1 ∂law p) - ∫ x,L x ∂law p :=
        integral_sub hA hL
      _ = _ := by
        have he : (∫ x,Real.exp (L x)-1 ∂law p) =
            (∫ x,Real.exp (L x) ∂law p) - ∫ _ : ℝ,(1:ℝ) ∂law p :=
          integral_sub hr.1 (integrable_const (1:ℝ))
        have hl : (∫ x,L x ∂law p) =
            (∫ x,logDensity x q ∂law p) - ∫ x,logDensity x p ∂law p :=
          integral_sub (logDensity_integrable hp hq) (logDensity_integrable hp hp)
        rw [he,hl]
        change (∫ x,Real.exp (logDensity x q-logDensity x p) ∂law p) - _ - _ = _
        simp [hr.2]
  have hpos : 0 < ∫ x,U x ∂law p := by
    apply lt_of_le_of_ne' (integral_nonneg hUnn)
    intro hzero
    have hae := (integral_eq_zero_iff_of_nonneg_ae (ae_of_all _ hUnn) hU).mp hzero
    have hEq : (fun x ↦ logDensity x q) =ᵐ[law p] (fun x ↦ logDensity x p) := by
      filter_upwards [hae] with x hx
      by_contra hne'
      have hz : L x ≠ 0 := sub_ne_zero.mpr hne'
      have he : Real.exp (L x) ≠ 1 := by simpa using hz
      have hh := Real.log_lt_sub_one_of_pos (Real.exp_pos (L x)) he
      rw [Real.log_exp] at hh
      change U x = 0 at hx
      dsimp [U] at hx
      linarith
    have hac : volume.restrict (Ioi (0:ℝ)) ≪ law p := by
      unfold law
      apply withDensity_absolutelyContinuous' (measurable_logDensity p).exp.ennreal_ofReal.aemeasurable
      exact ae_of_all _ fun x ↦ (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne'
    have he := Measure.eqOn_open_of_ae_eq (hac.ae_eq hEq) isOpen_Ioi
      (logDensity_x_continuousOn hq) (logDensity_x_continuousOn hp)
    exact hne (logDensity_identifiable hq hp he)
  rw [hUint] at hpos
  linarith

@[expose] noncomputable def clippedLog (x : ℝ) (p : Param) : ℝ := logDensity (max x 0) p

theorem clippedLog_ae_eq (p q : Param) :
    (fun x ↦ clippedLog x q) =ᵐ[law p] (fun x ↦ logDensity x q) := by
  filter_upwards [law_ae_pos p] with x hx
  simp [clippedLog,max_eq_left hx.le]

theorem clippedLog_continuousOn (x : ℝ) : ContinuousOn (clippedLog x) domain := by
  intro p hp
  have hb : p.1 ≠ 0 := (show 0 < p.1 from hp.1).ne'
  have hv : 1+p.2*(1-Real.exp (-p.1*max x 0)) ≠ 0 :=
    (zero_lt_one.trans_le (factor_bounds hp (le_max_right x 0)).1).ne'
  unfold clippedLog logDensity
  apply ContinuousAt.continuousWithinAt
  fun_prop (disch := assumption)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Deterministic two-moment coercive bound. The center is not bounded in
advance. In particular this handles joint divergence of both parameters. -/
theorem empirical_center_bound {p q : Param} (hq : q ∈ domain)
    (s : IIDSample P (law p)) {n : ℕ} (hn : 0 < n) (w : Ω)
    (hx : ∀ i < n, 0 ≤ s.obs i w) (a : ℝ) :
    empiricalMean s (fun x ↦ clippedLog x q) n w ≤
      Real.log q.1+1-q.1/2 *
        (empiricalMean s (fun x ↦ |x-a|) n w -
          |empiricalMean s id n w-a|) := by
  have hb : 0 < q.1 := hq.1
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  let z := Real.log (1+q.2)
  let S := ∑ i ∈ Finset.range n, |z-q.1*s.obs i w|
  let T := ∑ i ∈ Finset.range n, |s.obs i w-a|
  let X := ∑ i ∈ Finset.range n, s.obs i w
  have hsum : (∑ i ∈ Finset.range n, clippedLog (s.obs i w) q) ≤
      n*(Real.log q.1+1)-S := by
    have h := Finset.sum_le_sum (s:=Finset.range n) (f:=fun i ↦ clippedLog (s.obs i w) q)
      (g:=fun i ↦ Real.log q.1+1-|z-q.1*s.obs i w|) (fun i hi ↦ by
        rw [clippedLog,max_eq_left (hx i (Finset.mem_range.mp hi))]
        exact logDensity_center_bound hq (hx i (Finset.mem_range.mp hi)))
    simpa [Finset.sum_sub_distrib,S,nsmul_eq_mul,mul_add] using h
  have htri : q.1*T ≤ S+n*|z-q.1*a| := by
    have h (i : ℕ) : q.1*|s.obs i w-a| ≤ |z-q.1*s.obs i w|+|z-q.1*a| := by
      calc
        _ = |q.1*(s.obs i w-a)| := by rw [abs_mul,abs_of_pos hb]
        _ = |(z-q.1*a)-(z-q.1*s.obs i w)| := by congr 1; ring
        _ ≤ _ := by
          have h := abs_sub_le (z-q.1*a) 0 (z-q.1*s.obs i w)
          simpa [abs_sub_comm,add_comm] using h
    have hh := Finset.sum_le_sum (s:=Finset.range n) (fun i _ ↦ h i)
    simpa [T,S,Finset.sum_add_distrib,Finset.mul_sum,nsmul_eq_mul] using hh
  have hJ : |n*z-q.1*X| ≤ S := by
    have h := Finset.abs_sum_le_sum_abs (s:=Finset.range n) (f:=fun i ↦ z-q.1*s.obs i w)
    simpa [X,S,Finset.sum_sub_distrib,Finset.mul_sum,nsmul_eq_mul] using h
  have htri2 : n*|z-q.1*a| ≤ S+q.1*|X-n*a| := by
    calc
      _ = |(n:ℝ)*(z-q.1*a)| := by rw [abs_mul,abs_of_pos hn']
      _ = |(n*z-q.1*X)+q.1*(X-n*a)| := by congr 1; ring
      _ ≤ |n*z-q.1*X|+|q.1*(X-n*a)| := abs_add_le _ _
      _ ≤ _ := by rw [abs_mul,abs_of_pos hb]; linarith
  have hD : q.1*(T-|X-n*a|) ≤ 2*S := by linarith
  unfold empiricalMean
  simp only [smul_eq_mul,id_eq]
  change (n:ℝ)⁻¹ * (∑ i ∈ Finset.range n, clippedLog (s.obs i w) q) ≤
    Real.log q.1+1-q.1/2*((n:ℝ)⁻¹*T-|((n:ℝ)⁻¹*X-a)|)
  have he : |(n:ℝ)⁻¹*X-a| = (n:ℝ)⁻¹*|X-n*a| := by
    calc
      _ = |(n:ℝ)⁻¹*(X-n*a)| := by congr 1; field_simp
      _ = _ := by rw [abs_mul,abs_of_nonneg (inv_nonneg.mpr hn'.le)]
  rw [he]
  -- Rescale the two sum inequalities by the sample size.
  have h1 := mul_le_mul_of_nonneg_left hsum (inv_nonneg.mpr hn'.le)
  have h2 := mul_le_mul_of_nonneg_left hD (inv_nonneg.mpr hn'.le)
  have hN : (n:ℝ)⁻¹*n=1 := inv_mul_cancel₀ hn'.ne'
  nlinarith [congrArg (fun y : ℝ ↦ y*(Real.log q.1+1)) hN]

theorem empirical_shape_bound {p q : Param} (hq : q ∈ domain)
    (s : IIDSample P (law p)) {n : ℕ} (hn : 0 < n) (w : Ω)
    (hx : ∀ i < n, 0 ≤ s.obs i w) :
    empiricalMean s (fun x ↦ clippedLog x q) n w ≤
      Real.log q.1+1-Real.log (1+q.2)+q.1*empiricalMean s id n w := by
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have hh := Finset.sum_le_sum (s:=Finset.range n)
    (f:=fun i ↦ clippedLog (s.obs i w) q)
    (g:=fun i ↦ Real.log q.1+1-Real.log (1+q.2)+q.1*s.obs i w)
    (fun i hi ↦ by
      have hx := hx i (Finset.mem_range.mp hi)
      rw [clippedLog,max_eq_left hx]
      linarith [logDensity_center_bound hq hx,le_abs_self (Real.log (1+q.2)-q.1*s.obs i w)])
  simp only [Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,← Finset.mul_sum] at hh
  unfold empiricalMean
  simp only [smul_eq_mul,id_eq]
  have h := mul_le_mul_of_nonneg_left hh (inv_nonneg.mpr hn'.le)
  have hN : (n:ℝ)⁻¹*n=1 := inv_mul_cancel₀ hn'.ne'
  nlinarith [congrArg (fun y : ℝ ↦ y*(Real.log q.1+1-Real.log (1+q.2))) hN]

theorem law_singleton (p : Param) (a : ℝ) : law p {a} = 0 := by
  exact ((withDensity_absolutelyContinuous
    (volume.restrict (Ioi (0:ℝ))) _).trans (Measure.restrict_le_self.absolutelyContinuous))
      (measure_singleton a)

theorem abs_dev_pos {p : Param} (hp : p ∈ domain) (a : ℝ) :
    0 < ∫ x,|x-a| ∂law p := by
  let := law_probability hp
  have hi : Integrable (fun x : ℝ ↦ |x-a|) (law p) :=
    ((obs_integrable hp).sub (integrable_const a)).abs
  apply lt_of_le_of_ne' (integral_nonneg fun _ ↦ abs_nonneg _)
  intro h
  have hzero := (integral_eq_zero_iff_of_nonneg_ae
    (ae_of_all _ fun x ↦ abs_nonneg (x-a)) hi).mp h
  have he : ∀ᵐ x ∂law p, x=a := hzero.mono (fun x hx ↦ sub_eq_zero.mp (abs_eq_zero.mp hx))
  have hn : ∀ᵐ x ∂law p, x≠a := by
    rw [ae_iff]
    simpa using law_singleton p a
  have hfalse : ∀ᵐ x ∂law p, False := (he.and hn).mono fun x h ↦ h.2 h.1
  have hz : law p = 0 := by simpa using hfalse
  have h := congrArg (fun m : Measure ℝ ↦ m univ) hz
  simpa using h

theorem empirical_measurable {p : Param} (s : IIDSample P (law p))
    {f : ℝ → ℝ} (hf : Measurable f) (n : ℕ) :
    AEMeasurable (empiricalMean s f n) P := by
  unfold empiricalMean
  exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hf.comp_aemeasurable
    (s.law i).aemeasurable).const_smul (n:ℝ)⁻¹

/-- Compact confinement, uniformly over the full fit domain (including
the exponential face). The event uses only three LLNs. -/
theorem compact_confinement {p : Param} (hp : p ∈ domain) (s : IIDSample P (law p)) :
    ∃ K : Set Param, IsCompact K ∧ K ⊆ domain ∧
      ∃ δ > 0, Excludes P (meanGap s clippedLog p) (domain \ K) δ := by
  let := law_probability hp
  let a := ∫ x,x ∂law p
  let D := ∫ x,|x-a| ∂law p
  have hD : 0 < D := abs_dev_pos hp a
  let M := (∫ x,clippedLog x p ∂law p)-2
  let A := |a|+1
  let d := D/2
  have hd : 0 < d := by dsimp [d]; positivity
  let lo := Real.exp (M-1)
  let hi := max 1 ((1-Real.log (d/4)-M)/(d/4))
  let H := Real.exp (Real.log hi+1+hi*A-M)
  let K := Icc lo hi ×ˢ Icc 0 H
  have hhi : 0 < hi := zero_lt_one.trans_le (le_max_left _ _)
  let G (n : ℕ) : Set Ω :=
    {w | 0<n ∧ M+1 < empiricalMean s (fun x ↦ clippedLog x p) n w ∧
      d < empiricalMean s (fun x ↦ |x-a|) n w -
        |empiricalMean s id n w-a| ∧ empiricalMean s id n w < A}
  have hmL : Measurable (fun x ↦ clippedLog x p) :=
    (measurable_logDensity p).comp (by fun_prop)
  have hiL := (logDensity_integrable hp hp).congr (clippedLog_ae_eq p p).symm
  have hmD : Measurable (fun x : ℝ ↦ |x-a|) := by fun_prop
  have hiD : Integrable (fun x : ℝ ↦ |x-a|) (law p) :=
    ((obs_integrable hp).sub (integrable_const a)).abs
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      have h1 := nullMeasurableSet_lt (aemeasurable_const (b:=M+1)) (empirical_measurable s hmL n)
      have h2 := nullMeasurableSet_lt (aemeasurable_const (b:=d))
        ((empirical_measurable s hmD n).sub (continuous_abs.measurable.comp_aemeasurable ((empirical_measurable s measurable_id n).sub_const a)))
      have h3 := nullMeasurableSet_lt (empirical_measurable s measurable_id n) (aemeasurable_const (b:=A))
      by_cases hn : 0<n
      · simpa [G,hn,← Set.setOf_and] using h1.inter (h2.inter h3)
      · simp [G,hn]
    · filter_upwards [s.empiricalMean_tendsto_ae hmL hiL,
        s.empiricalMean_tendsto_ae hmD hiD,
        s.empiricalMean_tendsto_ae measurable_id (obs_integrable hp)] with w hL hmad hmean
      have ht : Tendsto (fun n ↦ |empiricalMean s id n w-a|) atTop (𝓝 0) := by
        have h := (hmean.sub_const a).abs
        simpa [a,id] using h
      have hlim := hmad.sub ht
      simp only [sub_zero] at hlim
      filter_upwards [eventually_gt_atTop (0:ℕ),
        hL.eventually (Ioi_mem_nhds (show M+1 < ∫ x,clippedLog x p ∂law p by dsimp [M]; linarith)),
        hlim.eventually (Ioi_mem_nhds (show d < D by dsimp [d]; linarith)),
        hmean.eventually (Iio_mem_nhds (show a < A by dsimp [A]; linarith [le_abs_self a]))] with n hn hL' hD' hA'
      exact ⟨hn,hL',hD',hA'⟩
  let E : Set Ω := {w | ∀ i, 0 < s.obs i w}
  have hE : P Eᶜ = 0 := by
    apply mem_ae_iff.mp
    apply ae_all_iff.mpr
    intro i
    have h := law_ae_pos p
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  refine ⟨K,isCompact_Icc.prod isCompact_Icc,?_,1,one_pos,fun n ↦ G n ∩ E,?_,?_⟩
  · intro q hq
    exact ⟨(Real.exp_pos _).trans_le hq.1.1,hq.2.1⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ by rw [compl_inter]; exact (measure_union_le _ _).trans_eq (by rw [hE,add_zero])
  · intro n w hw q hq
    have hg := hw.1
    change 0<n ∧ _ at hg
    have hpos (i : ℕ) (_ : i<n) : 0 ≤ s.obs i w := (hw.2 i).le
    have hb : 0 < q.1 := hq.1.1
    have hη : 0 ≤ q.2 := hq.1.2
    by_contra! hbad
    have hL : M ≤ empiricalMean s (fun x ↦ clippedLog x q) n w := by
      unfold meanGap at hbad
      linarith [hg.2.1]
    have hC := empirical_center_bound hq.1 s hg.1 w hpos a
    have hU : M ≤ Real.log q.1+1-q.1/2*d :=
      hL.trans (hC.trans (by gcongr; exact hg.2.2.1.le))
    have hlo : lo ≤ q.1 := by
      rw [← Real.exp_log hb]
      apply Real.exp_le_exp.mpr
      linarith [mul_nonneg (show 0 ≤ q.1/2 by positivity) hd.le]
    have hhi' : q.1 ≤ hi := by
      apply le_max_of_le_right
      apply (le_div_iff₀ (show 0 < d/4 by positivity)).mpr
      have hlog := Real.log_le_sub_one_of_pos (show 0 < (d/4)*q.1 by positivity)
      rw [Real.log_mul (by positivity) hb.ne'] at hlog
      linarith [hU,hlog]
    have hshape := empirical_shape_bound hq.1 s hg.1 w hpos
    have hA : 0 ≤ A := by dsimp [A]; positivity
    have hlog := Real.log_le_log hb hhi'
    have hmean : q.1*empiricalMean s id n w ≤ hi*A :=
      (mul_le_mul_of_nonneg_left hg.2.2.2.le hb.le).trans (mul_le_mul_of_nonneg_right hhi' hA)
    have hH : q.2 ≤ H := by
      have hh : Real.log (1+q.2) ≤ Real.log hi+1+hi*A-M := by linarith
      have he := Real.exp_le_exp.mpr hh
      rw [Real.exp_log (show 0<1+q.2 by linarith)] at he
      dsimp [H]
      linarith
    exact hq.2 ⟨⟨hlo,hhi'⟩,hη,hH⟩

theorem compact_separation {p : Param} (hp : p ∈ domain)
    (s : IIDSample P (law p)) {K : Set Param} (hK : IsCompact K) (hdom : K ⊆ domain)
    {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap s clippedLog p) (K ∩ {q | ε ≤ dist q p}) δ := by
  let := law_probability hp
  have hm (q : Param) : Measurable (fun x ↦ clippedLog x q) :=
    (measurable_logDensity q).comp (by fun_prop)
  have hi (q : Param) (hq : q ∈ domain) : Integrable (fun x ↦ clippedLog x q) (law p) :=
    (logDensity_integrable hp hq).congr (clippedLog_ae_eq p q).symm
  have hA : IsCompact (K ∩ {q | ε ≤ dist q p}) :=
    hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  apply compact_excludes_of_continuous s hA inter_subset_left (by simp [hε.not_ge])
    (hm p) (hi p hp) (fun q _ ↦ hm q) (fun q hq ↦ hi q (hdom hq))
    (fun x ↦ (clippedLog_continuousOn x).mono hdom) ?_ ?_
  · intro z hz
    let W := {q : Param | q.1 < z.1+1}
    refine ⟨W,fun _ ↦ Real.log (z.1+1)+1,isOpen_lt continuous_fst continuous_const,
      by simp [W],integrable_const _,?_⟩
    exact ae_of_all _ fun x q hq ↦ by
      have h := logDensity_center_bound (hdom hq.1) (le_max_right x 0)
      have hb : 0 < q.1 := (hdom hq.1).1
      have hl := Real.log_le_log hb (show q.1 ≤ z.1+1 from hq.2.le)
      unfold clippedLog
      linarith [abs_nonneg (Real.log (1+q.2)-q.1*max x 0)]
  · intro q hq hne
    rw [integral_congr_ae (clippedLog_ae_eq p q),integral_congr_ae (clippedLog_ae_eq p p)]
    exact expected_logDensity_lt hp (hdom hq) hne

theorem full_domain_excludes {p : Param} (hp : p ∈ domain) (s : IIDSample P (law p))
    {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap s clippedLog p) (domain ∩ {q | ε ≤ dist q p}) δ := by
  obtain ⟨K,hK,hdom,δ,hδ,hconf⟩ := compact_confinement hp s
  obtain ⟨d,hd,hsep⟩ := compact_separation hp s hK hdom hε
  refine ⟨min δ d,lt_min hδ hd,(hconf.union hsep).mono ?_ le_rfl⟩
  intro q hq
  by_cases h : q ∈ K
  · exact Or.inr ⟨h,hq.2⟩
  · exact Or.inl ⟨hq.1,h⟩

theorem consistent_of_gap {p : Param} (hp : p ∈ domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param) {slack : ℕ → Ω → ℝ}
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {w | ¬ (m.estimate n w ∈ domain ∧
      meanGap s clippedLog p n w (m.estimate n w) ≤ slack n w)}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  apply consistent_of_positive_excludes m (K:=domain) _ _ hs hfit
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · intro ε hε
    exact full_domain_excludes hp s hε

end Asymptotics.ShiftedGompertz

end
