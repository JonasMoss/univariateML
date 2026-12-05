module

public import Asymptotics.Families.SkewStudentConfine
public import Asymptotics.Families.SkewNormalInterior
public import Asymptotics.Families.BetaPrimeCommon
import all UnivariateML.Family.StudentSkew
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false

/-! # Closed inverse-df chart for skew Student -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal ContDiff

namespace Asymptotics.SkewStudentCDF

open UnivariateML.StudentSkew (studentCDF cdf_pos cdf_reflect cdf_strictMono cdf_normal_moving)
open UnivariateML.SkewLSGaussian (Φ φ phi_pos cdf_lt_one)
open scoped Topology

/-- Semicontinuous shape extension is in fact continuous at inverse df zero. -/
noncomputable def cdfInv (t z : ℝ) : ℝ :=
  if t=0 then Φ z else studentCDF (t⁻¹+1) z

def cdfDomain : Set (ℝ×ℝ) := {q | 0 ≤ q.1}

theorem cdfInv_pos {t : ℝ} (ht : 0 ≤ t) (z : ℝ) : 0 < cdfInv t z := by
  by_cases h : t=0
  · simp [cdfInv,h,UnivariateML.SkewLSGaussian.cdf_pos]
  · rw [cdfInv,if_neg h]
    exact cdf_pos (by positivity [lt_of_le_of_ne ht (Ne.symm h)]) _

theorem cdfInv_le_one {t : ℝ} (ht : 0 ≤ t) (z : ℝ) : cdfInv t z ≤ 1 := by
  by_cases h : t=0
  · simpa [cdfInv,h] using (cdf_lt_one z).le
  · rw [cdfInv,if_neg h]
    exact cdf_le_one (by positivity [lt_of_le_of_ne ht (Ne.symm h)]) _

theorem cdfInv_continuousOn : ContinuousOn (fun q : ℝ×ℝ ↦ cdfInv q.1 q.2) cdfDomain := by
  intro q hq
  by_cases h : q.1=0
  · let A : Set (ℝ×ℝ) := {w | w.1=0}
    let B : Set (ℝ×ℝ) := {w | 0<w.1}
    have hdecomp : cdfDomain=A∪B := by
      ext w
      change 0 ≤ w.1 ↔ w.1=0 ∨ 0<w.1
      exact ⟨fun h ↦ h.eq_or_lt.elim (fun h ↦ Or.inl h.symm) Or.inr,
        fun h ↦ h.elim (fun h ↦ h ▸ le_rfl) le_of_lt⟩
    rw [hdecomp,continuousWithinAt_union]
    constructor
    · have hc : Continuous (fun w : ℝ×ℝ ↦ Φ w.2) :=
        UnivariateML.SkewLSGaussian.cdf_continuous.comp continuous_snd
      apply hc.continuousAt.continuousWithinAt.congr
      · intro w hw
        rw [cdfInv,if_pos (show w.1=0 from hw)]
      · rw [cdfInv,if_pos h]
    · have ht : Tendsto (Prod.fst : ℝ×ℝ → ℝ) (𝓝[B] q) (𝓝[>] 0) := by
        apply tendsto_nhdsWithin_of_tendsto_nhds_of_eventually_within
        · simpa [h] using (continuous_fst.continuousAt (x := q)).tendsto.mono_left nhdsWithin_le_nhds
        · exact self_mem_nhdsWithin
      have hv := tendsto_atTop_add_const_right _ (1:ℝ) (tendsto_inv_nhdsGT_zero.comp ht)
      have hz := (continuous_snd.continuousAt (x := q)).tendsto.mono_left
        (show 𝓝[B] q ≤ 𝓝 q from nhdsWithin_le_nhds)
      have hh := cdf_normal_moving hv hz
      rw [ContinuousWithinAt,cdfInv,if_pos h]
      refine hh.congr' ?_
      filter_upwards [self_mem_nhdsWithin (s := B) (a := q)] with w hw
      have hw' : 0<w.1 := hw
      rw [cdfInv,if_neg hw'.ne']
      rfl
  · have hpos : 0 < q.1 := lt_of_le_of_ne hq (Ne.symm h)
    have hf : ContinuousAt (fun w : ℝ×ℝ ↦ (w.1⁻¹+1,w.2)) q :=
      ((continuous_fst.continuousAt.inv₀ h).add continuousAt_const).prodMk continuous_snd.continuousAt
    have hg := (cdf_contDiff (n := 0)).continuousOn
      (q.1⁻¹+1,q.2) (by change 0 < q.1⁻¹+1; positivity)
    have hc := (hg.continuousAt (domain_open.mem_nhds (show (q.1⁻¹+1,q.2)∈domain from by
      change 0 < q.1⁻¹+1; positivity))).comp' (f := fun w : ℝ×ℝ ↦ (w.1⁻¹+1,w.2)) hf
    apply hc.continuousWithinAt.congr_of_eventuallyEq
    · filter_upwards [(continuous_fst.continuousAt.eventually_ne h).filter_mono (show 𝓝[cdfDomain] q ≤ 𝓝 q from nhdsWithin_le_nhds)] with w hw
      rw [cdfInv,if_neg hw]
    · rw [cdfInv,if_neg h]

/-- Coordinates (location, log ordinary scale, slant, inverse df). -/
abbrev Chart := StudentCommon.V × ℝ

def chartDomain (T : ℝ) : Set Chart := {q | q.1 ∈ StudentSmallDf.closedDomain T}

variable {T : ℝ}

noncomputable def chartArg (x : ℝ) (q : Chart) : ℝ :=
  let z := StudentCommon.residual x q.1
  q.2*z*sqrt ((1+q.1 2)/(1+q.1 2*z^2))

noncomputable def chartDensity (x : ℝ) (q : Chart) : ℝ :=
  StudentCommon.density q.1 x*(2*cdfInv (q.1 2) (chartArg x q))

noncomputable def chartLog (x : ℝ) (q : Chart) : ℝ := log (chartDensity x q)

theorem chartDensity_pos (x : ℝ) {q : Chart} (hq : q ∈ (chartDomain T)) : 0 < chartDensity x q :=
  mul_pos (exp_pos _) (mul_pos two_pos (cdfInv_pos hq.1 _))

theorem chartArg_continuousOn (x : ℝ) : ContinuousOn (chartArg x) (chartDomain T) := by
  have hc (i : Fin 3) := (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) i).comp
    (continuous_fst : Continuous (Prod.fst : Chart → StudentCommon.V))
  have hz : Continuous (fun q : Chart ↦ StudentCommon.residual x q.1) :=
    (continuous_const.sub (hc 0)).mul (hc 1).neg.rexp
  have hD : ContinuousOn (fun q : Chart ↦ 1+q.1 2*(StudentCommon.residual x q.1)^2) (chartDomain T) :=
    (continuous_const.add ((hc 2).mul (hz.pow 2))).continuousOn
  have h := ((continuous_const (y := (1:ℝ))).add (hc 2)).continuousOn.div hD (fun q hq ↦ by
    change 1+q.1 2*(StudentCommon.residual x q.1)^2 ≠ 0
    positivity [hq.1])
  exact (continuous_snd.mul hz).continuousOn.mul h.sqrt

theorem chartDensity_continuousOn (x : ℝ) : ContinuousOn (chartDensity x) (chartDomain T) := by
  have hstudent : ContinuousOn (fun q : Chart ↦ StudentCommon.density q.1 x) (chartDomain T) :=
    ((StudentSmallDf.logDensity_continuousOn x T).rexp).comp continuous_fst.continuousOn
      (fun q hq ↦ hq)
  have harg := chartArg_continuousOn (T := T) x
  have ht : Continuous (fun q : Chart ↦ q.1 2) :=
    (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2).comp continuous_fst
  have hcdf := cdfInv_continuousOn.comp (ht.continuousOn.prodMk harg)
    (fun q hq ↦ hq.1)
  exact hstudent.mul (hcdf.const_mul 2)

theorem chartLog_continuousOn (x : ℝ) : ContinuousOn (chartLog x) (chartDomain T) :=
  (chartDensity_continuousOn x).log (fun q hq ↦ (chartDensity_pos x hq).ne')

noncomputable def chart (p : V) : Chart := (studentProject p,p 2)

theorem chart_mem {p : V} (hp : p ∈ boundedFitDomain T) : chart p ∈ (chartDomain T) := by
  change 0 ≤ (p 3)⁻¹ ∧ (p 3)⁻¹ ≤ T
  exact ⟨(inv_pos.mpr hp.1.2).le,hp.2⟩

theorem chartArg_eq (x : ℝ) {p : V} (hp : p ∈ physicalDomain) :
    chartArg x (chart p) = arg (p 3) (p 2) ((x-p 0)/p 1) := by
  have hs := hp.1
  have hv := hp.2
  unfold chartArg StudentCommon.residual chart studentProject arg
  change p 2*((x-p 0)*exp (-log (p 1)))*sqrt
      ((1+(p 3)⁻¹)/(1+(p 3)⁻¹*((x-p 0)*exp (-log (p 1)))^2)) = _
  rw [exp_neg,exp_log hs,← div_eq_mul_inv]
  congr 2
  field_simp [hv.ne',show p 3+((x-p 0)/p 1)^2 ≠ 0 by positivity]
  <;> ring

theorem chartDensity_eq (x : ℝ) {p : V} (hp : p ∈ physicalDomain) :
    chartDensity x (chart p)=density x p := by
  unfold chartDensity
  rw [chartArg_eq x hp]
  change StudentCommon.density (studentProject p) x *
    (2*cdfInv (p 3)⁻¹ (arg (p 3) (p 2) ((x-p 0)/p 1))) = density x p
  rw [cdfInv,if_neg (inv_pos.mpr hp.2).ne',inv_inv,density_eq_student x hp]

theorem chartLog_eq (x : ℝ) {p : V} (hp : p ∈ physicalDomain) :
    chartLog x (chart p)=logDensity x p := by rw [chartLog,chartDensity_eq x hp,logDensity]

noncomputable def report (q : Chart) : V :=
  WithLp.toLp 2 ![q.1 0,exp (q.1 1),q.2,(q.1 2)⁻¹]

theorem report_interior {q : Chart} (hq : 0 < q.1 2) : report q ∈ physicalDomain :=
  ⟨exp_pos _,inv_pos.mpr hq⟩

theorem chart_report {q : Chart} (hq : 0 < q.1 2) : chart (report q)=q := by
  apply Prod.ext
  · ext i
    fin_cases i <;> simp [chart,studentProject,report,log_exp,inv_inv]
  · rfl

theorem report_chart {p : V} (hp : p ∈ physicalDomain) : report (chart p)=p := by
  ext i
  fin_cases i <;> simp [chart,studentProject,report,exp_log hp.1,inv_inv]

theorem chartDensity_normal (x : ℝ) {q : Chart} (hq : q.1 2=0) :
    chartDensity x q = Singular.SkewNormal.density x
      (WithLp.toLp 2 ![q.1 0,exp (q.1 1),q.2]) := by
  unfold chartDensity chartArg cdfInv
  rw [if_pos hq]
  have hz : StudentCommon.density q.1 x =
      exp (-q.1 1)*φ (StudentCommon.residual x q.1) := by
    unfold StudentCommon.density Face.StudentT.logDensity
    rw [if_pos hq,UnivariateML.SkewLSGaussian.phi_formula]
    change exp (-q.1 1-log (2*π)/2-(StudentCommon.residual x q.1)^2/2)=_
    rw [show -q.1 1-log (2*π)/2-(StudentCommon.residual x q.1)^2/2 =
      -q.1 1+(-(log (2*π)/2))+(-((StudentCommon.residual x q.1)^2/2)) by ring]
    rw [← log_sqrt (by positivity : 0 ≤ 2*π),exp_add,exp_add,exp_neg (log _),
      exp_log (sqrt_pos.mpr (by positivity))]
    ring
  rw [hz,hq]
  norm_num
  unfold StudentCommon.residual Singular.SkewNormal.density
  change exp (-q.1 1)*φ ((x-q.1 0)*exp (-q.1 1)) *
      (2*Φ (q.2*((x-q.1 0)*exp (-q.1 1)))) =
    2/exp (q.1 1)*φ ((x-q.1 0)/exp (q.1 1))*Φ (q.2*((x-q.1 0)/exp (q.1 1)))
  rw [exp_neg,div_eq_mul_inv]
  ring

theorem chartDensity_integral {q : Chart} (hq : q ∈ (chartDomain T)) :
    (∫ x,chartDensity x q)=1 := by
  by_cases h : q.1 2=0
  · simp_rw [chartDensity_normal _ h]
    exact Singular.SkewNormal.density_integral (show (0:ℝ)<exp (q.1 1) from exp_pos _)
  · have ht : 0 < q.1 2 := lt_of_le_of_ne hq.1 (Ne.symm h)
    have hp := report_interior ht
    have he (x : ℝ) : chartDensity x q=density x (report q) := by
      rw [← chartDensity_eq x hp,chart_report ht]
    simp_rw [he]
    exact density_integral hp

theorem chartDensity_upper (x : ℝ) {q : Chart} (hq : q ∈ (chartDomain T)) :
    chartDensity x q ≤ 2*StudentCommon.density q.1 x := by
  unfold chartDensity
  have h := cdfInv_le_one hq.1 (chartArg x q)
  have hD : 0 ≤ StudentCommon.density q.1 x := (exp_pos _).le
  nlinarith [mul_nonneg hD (sub_nonneg.mpr h)]

theorem direct_log_formula (x : ℝ) {p : V} (hp : p ∈ physicalDomain) :
    logDensity x p =
      log 2+UnivariateML.TDist.logNormalizer (p 3)-log (p 1)-
        (p 3+1)/2*log (1+(x-p 0)^2/(p 3*(p 1)^2))+
        log (studentCDF (p 3+1) (arg (p 3) (p 2) ((x-p 0)/p 1))) := by
  unfold logDensity density kernel UnivariateML.TDist.density
  rw [log_mul (div_pos two_pos hp.1).ne' (mul_pos (exp_pos _) (cdf_pos (by linarith [hp.2]) _)).ne',
    log_mul (exp_pos _).ne'
      (cdf_pos (by linarith [hp.2]) _).ne',log_div two_ne_zero hp.1.ne']
  rw [log_exp]
  simp only [sub_zero,log_one,one_pow,mul_one,sub_zero]
  rw [show ((x-p 0)/p 1)^2/p 3=(x-p 0)^2/(p 3*(p 1)^2) by ring]
  ring

theorem arg_tail_eq (p : V) (hp : p ∈ physicalDomain) (d : ℝ) {t : ℝ} (ht : 0 < t) :
    arg (p 3) (p 2) ((d*t-p 0)/p 1) = extendedArg (p,(t⁻¹,d)) := by
  have hs := hp.1
  have hv := hp.2
  let y := (d*t-p 0)/p 1
  let k := p 1/t
  have hk : 0 < k := div_pos hs ht
  have hres : d-p 0*t⁻¹=k*y := by
    dsimp [k,y]
    field_simp
  have hden : denominator (p,(t⁻¹,d)) = k^2*(p 3+y^2) := by
    unfold denominator
    change p 3*(p 1*t⁻¹)^2+(d-p 0*t⁻¹)^2=_
    rw [hres]
    simp only [k,div_eq_mul_inv]
    ring
  unfold extendedArg arg
  change p 2*y*sqrt ((p 3+1)/(p 3+y^2)) =
    p 2*(d-p 0*t⁻¹)*sqrt ((p 3+1)/denominator (p,(t⁻¹,d)))
  rw [hres,hden,show (p 3+1)/(k^2*(p 3+y^2)) =
      (k⁻¹)^2*((p 3+1)/(p 3+y^2)) by field_simp [hk.ne',show p 3+y^2 ≠ 0 by positivity] <;> ring]
  rw [sqrt_mul (sq_nonneg _),sqrt_sq (inv_pos.mpr hk).le]
  field_simp [hk.ne']
  <;> ring

noncomputable def tailFun (p : V) (d u : ℝ) : ℝ :=
  UnivariateML.TDist.logNormalizer (p 3)-log (p 1)-
    (p 3+1)/2*log (u^2+(d-p 0*u)^2/(p 3*(p 1)^2))+
    correction (p,(u,d))

theorem tailFun_continuous {p : V} (hp : p ∈ physicalDomain) {d : ℝ} (hd : d^2=1) :
    ContinuousAt (tailFun p d) 0 := by
  have hs := hp.1
  have hv := hp.2
  have hD : Continuous (fun u : ℝ ↦ u^2+(d-p 0*u)^2/(p 3*(p 1)^2)) := by fun_prop
  have hpos : 0 < (0:ℝ)^2+(d-p 0*0)^2/(p 3*(p 1)^2) := by
    rw [mul_zero,sub_zero,hd]
    positivity
  have hcor : ContinuousAt (fun u : ℝ ↦ correction (p,(u,d))) 0 := by
    have hmem : (p,((0:ℝ),d)) ∈ extendedDomain := by
      refine ⟨hp,denominator_pos hp ?_⟩
      change (0:ℝ)^2+d^2=1
      simp [hd]
    have hc := ((correction_contDiff (n := 0)).continuousOn _ hmem).continuousAt
      (extendedDomain_open.mem_nhds hmem)
    exact hc.comp' (f := fun u : ℝ ↦ (p,(u,d))) (by fun_prop)
  exact ((continuousAt_const.sub ((hD.continuousAt.log hpos.ne').const_mul ((p 3+1)/2)))).add hcor

theorem tailFun_eq (p : V) (hp : p ∈ physicalDomain) (d : ℝ) {t : ℝ} (ht : 0 < t) :
    logDensity (d*t) p+(p 3+1)*log t = tailFun p d t⁻¹ := by
  have hs := hp.1
  have hv := hp.2
  have he : 1+(d*t-p 0)^2/(p 3*(p 1)^2) =
      t^2*((t⁻¹)^2+(d-p 0*t⁻¹)^2/(p 3*(p 1)^2)) := by
    field_simp [ht.ne',hs.ne',hv.ne'] <;> ring
  have hpos : 0 < (t⁻¹)^2+(d-p 0*t⁻¹)^2/(p 3*(p 1)^2) := by positivity
  rw [direct_log_formula _ hp,he,log_mul (pow_ne_zero 2 ht.ne') hpos.ne',log_pow,
    arg_tail_eq p hp d ht]
  unfold tailFun correction
  push_cast
  ring

theorem tail_limit {p : V} (hp : p ∈ physicalDomain) {d : ℝ} (hd : d^2=1) :
    Tendsto (fun t : ℝ ↦ logDensity (d*t) p+(p 3+1)*log t) atTop (𝓝 (tailFun p d 0)) := by
  have hh := (tailFun_continuous hp hd).tendsto.comp tendsto_inv_atTop_zero
  apply hh.congr'
  filter_upwards [eventually_gt_atTop (0:ℝ)] with t ht
  exact (tailFun_eq p hp d ht).symm

theorem tailFun_zero {p : V} (hp : p ∈ physicalDomain) {d : ℝ} (hd : d^2=1) :
    tailFun p d 0 = UnivariateML.TDist.logNormalizer (p 3) + (p 3+1)/2*log (p 3) +
      p 3*log (p 1)+log 2+log (studentCDF (p 3+1) (p 2*d*sqrt (p 3+1))) := by
  have hs := hp.1
  have hv := hp.2
  unfold tailFun correction extendedArg denominator
  simp only [zero_pow (by decide : (2:ℕ)≠0),mul_zero,sub_zero,zero_mul,zero_add,add_zero,hd,div_one]
  rw [log_div one_ne_zero (by positivity),log_one,zero_sub,
    log_mul hv.ne' (pow_ne_zero 2 hs.ne'),log_pow]
  push_cast
  ring

theorem tail_log_ratio {p : V} (hp : p ∈ physicalDomain) {d : ℝ} (hd : d^2=1) :
    Tendsto (fun t : ℝ ↦ logDensity (d*t) p/log t) atTop (𝓝 (-(p 3+1))) := by
  have hh := (tail_limit hp hd).div_atTop tendsto_log_atTop
  have h := hh.sub_const (p 3+1)
  rw [zero_sub] at h
  refine h.congr' ?_
  filter_upwards [eventually_gt_atTop (1:ℝ)] with t ht
  have hl : log t ≠ 0 := (log_pos ht).ne'
  field_simp [hl]
  <;> ring

theorem log_atTop_atBot {p : V} (hp : p ∈ physicalDomain) :
    Tendsto (fun x : ℝ ↦ logDensity x p) atTop atBot := by
  have hh := tail_limit hp (d := 1) (by norm_num)
  have h : Tendsto (fun t : ℝ ↦ (p 3+1)*log t) atTop atTop := by
    simpa [mul_comm] using tendsto_log_atTop.atTop_mul_const (show 0 < p 3+1 by linarith [hp.2])
  apply tendsto_atBot.mpr
  intro b
  filter_upwards [hh.eventually (Iio_mem_nhds (show tailFun p 1 0 < tailFun p 1 0+1 by linarith)),
    h.eventually_gt_atTop (tailFun p 1 0+1-b)] with t ht ht'
  simp only [one_mul] at ht
  linarith

noncomputable def tailCoefficient (p : V) : ℝ :=
  exp (UnivariateML.TDist.logNormalizer (p 3)+(p 3+1)/2*log (p 3)+p 3*log (p 1))

theorem tail_exp {p : V} (hp : p ∈ physicalDomain) {d : ℝ} (hd : d^2=1) :
    exp (tailFun p d 0) = tailCoefficient p * (2*studentCDF (p 3+1) (p 2*d*sqrt (p 3+1))) := by
  rw [tailFun_zero hp hd,exp_add,exp_add,exp_log two_pos,exp_log (cdf_pos (by linarith [hp.2]) _)]
  unfold tailCoefficient
  ring

theorem physical_identifiable {p q : V} (hp : p ∈ physicalDomain) (hq : q ∈ physicalDomain)
    (he : ∀ x, logDensity x p=logDensity x q) : p=q := by
  have hdf : p 3=q 3 := by
    have h1 := tail_log_ratio hp (d := 1) (by norm_num)
    have h2 := tail_log_ratio hq (d := 1) (by norm_num)
    simp_rw [he] at h1
    have h := tendsto_nhds_unique h1 h2
    linarith
  have htail {d : ℝ} (hd : d^2=1) : tailFun p d 0=tailFun q d 0 := by
    have h1 := tail_limit hp hd
    have h2 := tail_limit hq hd
    simp_rw [he,hdf] at h1
    exact tendsto_nhds_unique h1 h2
  have hplus := congrArg exp (htail (d := 1) (by norm_num))
  have hminus := congrArg exp (htail (d := -1) (by norm_num))
  rw [tail_exp hp (by norm_num),tail_exp hq (by norm_num)] at hplus hminus
  simp only [mul_one,mul_neg,neg_mul,hdf] at hplus hminus
  rw [cdf_reflect (by linarith [hq.2]),cdf_reflect (by linarith [hq.2])] at hminus
  have hC : tailCoefficient p=tailCoefficient q := by nlinarith only [hplus,hminus]
  have hs : p 1=q 1 := by
    unfold tailCoefficient at hC
    have h := exp_injective hC
    rw [hdf] at h
    have hh : log (p 1)=log (q 1) := by
      have hz : q 3*(log (p 1)-log (q 1))=0 := by linarith only [h]
      exact sub_eq_zero.mp ((mul_eq_zero.mp hz).resolve_left hq.2.ne')
    exact log_injOn_pos hp.1 hq.1 hh
  have ha : p 2=q 2 := by
    rw [hC] at hplus
    have h := mul_left_cancel₀ (show tailCoefficient q ≠ 0 from (exp_pos _).ne') hplus
    have hh := mul_left_cancel₀ two_ne_zero h
    have harg := (cdf_strictMono (by linarith [hq.2] : 0 < q 3+1)).injective hh
    exact mul_right_cancel₀ (sqrt_pos.mpr (by linarith [hq.2])).ne' harg
  have hm : p 0=q 0 := by
    by_contra hne
    let c := q 0-p 0
    have hc : c≠0 := sub_ne_zero.mpr (Ne.symm hne)
    have hper (x : ℝ) : logDensity (x+c) q=logDensity x q := by
      rw [← he x,direct_log_formula _ hq,direct_log_formula _ hp]
      have hh : x+c-q 0=x-p 0 := by dsimp [c]; ring
      rw [hh,hdf,hs,ha]
    have hperiod : Function.Periodic (fun x ↦ logDensity x q) |c| := by
      rcases le_or_gt 0 c with h | h
      · rw [abs_of_nonneg h]
        exact hper
      · rw [abs_of_neg h]
        intro x
        have hh := hper (x-c)
        rw [sub_add_cancel] at hh
        simpa [sub_eq_add_neg] using hh.symm
    have hconst (n : ℕ) : logDensity ((n:ℝ)*|c|) q=logDensity 0 q := by
      induction n with
      | zero => simp
      | succ n ih =>
        rw [Nat.cast_succ,add_mul,one_mul]
        exact (hperiod ((n:ℝ)*|c|)).trans ih
    have ht : Tendsto (fun n : ℕ ↦ (n:ℝ)*|c|) atTop atTop :=
      tendsto_natCast_atTop_atTop.atTop_mul_const (abs_pos.mpr hc)
    have hlim := (log_atTop_atBot hq).comp ht
    obtain ⟨n,hn⟩ := eventually_atTop.mp (hlim.eventually_lt_atBot (logDensity 0 q))
    have hh : logDensity ((n:ℝ)*|c|) q < logDensity 0 q := hn n le_rfl
    rw [hconst] at hh
    exact (lt_irrefl _) hh
  ext i
  fin_cases i <;> assumption

theorem normal_face_distinct {p : V} (hp : p ∈ physicalDomain) {q : Chart} (hq : q.1 2=0) :
    ¬ ∀ x, chartDensity x q=density x p := by
  intro he
  let r : EuclideanSpace ℝ (Fin 3) := WithLp.toLp 2 ![q.1 0,exp (q.1 1),q.2]
  have hr : r ∈ Singular.SkewNormal.directDomain := exp_pos _
  have hEq (x : ℝ) : logDensity x p=Singular.SkewNormal.directLogDensity x r := by
    rw [logDensity,← he x,chartDensity_normal x hq,Singular.SkewNormal.directLogDensity]
  have hlim := tail_limit hp (d := 1) (by norm_num)
  let L := tailFun p 1 0-1
  have hL : L<tailFun p 1 0 := by dsimp [L]; linarith
  let S := r 1
  have hS : 0<S := hr
  let C := Singular.SkewNormal.logConstant-log S
  let R := 1+2*|r 0|+8*S^2*(|C|+|L|+p 3+2)
  have hR : 0<R := by
    dsimp [R]
    positivity [hp.2]
  obtain ⟨T,hT⟩ := eventually_atTop.mp (hlim.eventually (Ioi_mem_nhds hL))
  let t := max R T+1
  have ht : R≤t := by dsimp [t]; linarith [le_max_left R T]
  have htT : T≤t := by dsimp [t]; linarith [le_max_right R T]
  have ht1 : 1≤t := by
    have h : 0≤8*S^2*(|C|+|L|+p 3+2) := by positivity [hp.2]
    dsimp [R] at ht
    linarith [abs_nonneg (r 0)]
  have hlower := hT t htT
  simp only [one_mul] at hlower
  rw [hEq] at hlower
  have hupper := Singular.SkewNormal.directLogDensity_upper t hr
  rw [show ((t-r 0)/r 1)^2/2=(t-r 0)^2/(2*S^2) by dsimp [S]; ring] at hupper
  change Singular.SkewNormal.directLogDensity t r ≤ C-(t-r 0)^2/(2*S^2) at hupper
  have ht2 : t/2≤t-r 0 := by
    have h : 0≤8*S^2*(|C|+|L|+p 3+2) := by positivity [hp.2]
    dsimp [R] at ht
    linarith [le_abs_self (r 0)]
  have hsq := pow_le_pow_left₀ (by linarith : 0≤t/2) ht2 2
  have hquad : t^2/(8*S^2) ≤ (t-r 0)^2/(2*S^2) := by
    have hs := div_le_div_of_nonneg_right hsq (show 0≤2*S^2 by positivity)
    convert hs using 1 <;> ring
  have hbig : |C|+|L|+p 3+2 ≤ t/(8*S^2) := by
    apply (le_div_iff₀ (by positivity : 0<8*S^2)).mpr
    dsimp [R] at ht
    nlinarith only [ht,abs_nonneg (r 0)]
  have hbig' := mul_le_mul_of_nonneg_right hbig (show 0≤t by linarith)
  have hbig'' : (|C|+|L|+p 3+2)*t ≤ t^2/(8*S^2) := by
    convert hbig' using 1 <;> ring
  have hlog := log_le_sub_one_of_pos (show 0<t by linarith)
  have hlog' := mul_le_mul_of_nonneg_left hlog (show 0≤p 3+1 by linarith [hp.2])
  have hCL : C-L+1 ≤ (|C|+|L|+1)*t := by
    have h := le_mul_of_one_le_right (show 0≤|C|+|L|+1 by positivity) ht1
    linarith [le_abs_self C,neg_abs_le L]
  nlinarith only [hlower,hupper,hquad,hbig'',hlog',hCL,show 0<t by linarith, hp.2]

theorem chart_identifiable {p : V} (hp : p ∈ boundedFitDomain T) {q : Chart} (hq : q ∈ (chartDomain T))
    (he : ∀ x,chartDensity x q=chartDensity x (chart p)) : q=chart p := by
  have hp' := hp.1
  by_cases h : q.1 2=0
  · exact False.elim (normal_face_distinct hp' h (fun x ↦ (he x).trans (chartDensity_eq x hp')))
  · have ht : 0 < q.1 2 := lt_of_le_of_ne hq.1 (Ne.symm h)
    have hr := report_interior ht
    have hEq (x : ℝ) : logDensity x (report q)=logDensity x p := by
      rw [← chartLog_eq x hr,chart_report ht,chartLog,he,chartDensity_eq x hp',logDensity]
    have hparam := physical_identifiable hr hp' hEq
    rw [← chart_report ht,hparam]

theorem chartDensity_continuous {q : Chart} (hq : q ∈ (chartDomain T)) :
    Continuous (fun x ↦ chartDensity x q) := by
  by_cases h : q.1 2=0
  · simp_rw [chartDensity_normal _ h]
    exact SkewNormalInterior.density_continuous _
  · have ht : 0<q.1 2 := lt_of_le_of_ne hq.1 (Ne.symm h)
    have hr := report_interior ht
    have he (x : ℝ) : chartDensity x q=density x (report q) := by
      rw [← chartDensity_eq x hr,chart_report ht]
    simp_rw [he]
    exact density_continuous hr

theorem chartLog_continuous {q : Chart} (hq : q ∈ (chartDomain T)) :
    Continuous (fun x ↦ chartLog x q) :=
  (chartDensity_continuous hq).log (fun x ↦ (chartDensity_pos x hq).ne')

theorem chart_density_envelope (hT : 1≤T) {K : Set Chart} (hK : IsCompact K)
    (hKD : K ⊆ (chartDomain T)) :
    ∃ C > (0:ℝ), ∀ x q, q ∈ K → chartDensity x q≤C*(1+x^2)^(-((T⁻¹+1)/2)) := by
  have hK' := hK.image continuous_fst
  obtain ⟨C,hC,hD⟩ := StudentSmallDf.compact_density_closed hT hK'
    (show Prod.fst '' K ⊆ StudentSmallDf.closedDomain T from by
      rintro _ ⟨q,hq,rfl⟩; exact hKD hq)
  refine ⟨2*C,by positivity,fun x q hq ↦ ?_⟩
  have h := hD x q.1 ⟨q,hq,rfl⟩
  calc
    _ ≤ 2*StudentCommon.density q.1 x := chartDensity_upper x (hKD hq)
    _ ≤ 2*(C*(1+x^2)^(-((T⁻¹+1)/2))) := mul_le_mul_of_nonneg_left h (by norm_num)
    _ = _ := by ring

open BetaPrimeCommon (rootRatio)

theorem chart_ratio_sq (x : ℝ) {p : V} (hp : p ∈ boundedFitDomain T) {q : Chart} (hq : q ∈ (chartDomain T)) :
    (rootRatio chartLog (chart p) q x)^2 = chartDensity x q/density x p := by
  unfold rootRatio
  rw [← exp_nat_mul]
  norm_num only [Nat.cast_ofNat]
  rw [show (2:ℝ)*((chartLog x q-chartLog x (chart p))/2)=
    chartLog x q-chartLog x (chart p) by ring,exp_sub,chartLog_eq x (hp.1)]
  rw [chartLog,logDensity,exp_log (chartDensity_pos x hq),exp_log (density_pos x (hp.1))]

theorem chart_ratio_sq_integrable {p : V} (hp : p ∈ boundedFitDomain T) {q : Chart} (hq : q ∈ (chartDomain T)) :
    Integrable (fun x ↦ (rootRatio chartLog (chart p) q x)^2) (law p) := by
  rw [integrable_law_iff (hp.1)]
  apply (Integrable.of_integral_ne_zero ((chartDensity_integral hq).trans_ne one_ne_zero)).congr
  filter_upwards [] with x
  rw [chart_ratio_sq x hp hq]
  field_simp [(density_pos x (hp.1)).ne']

theorem chart_ratio_sq_mean {p : V} (hp : p ∈ boundedFitDomain T) {q : Chart} (hq : q ∈ (chartDomain T)) :
    (∫ x,(rootRatio chartLog (chart p) q x)^2 ∂law p)=1 := by
  rw [law,integral_withDensity_eq_integral_toReal_smul (density_measurable (hp.1)).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (density_pos _ (hp.1)).le,smul_eq_mul]
  simp_rw [chart_ratio_sq _ hp hq]
  have he (x : ℝ) : density x p*(chartDensity x q/density x p)=chartDensity x q := by
    field_simp [(density_pos x (hp.1)).ne']
  simp_rw [he]
  exact chartDensity_integral hq

theorem chart_ratio_measurable {p : V} (hp : p ∈ boundedFitDomain T) {q : Chart} (hq : q ∈ (chartDomain T)) :
    Measurable (rootRatio chartLog (chart p) q) :=
  (((chartLog_continuous hq).sub (chartLog_continuous (chart_mem hp))).div_const 2).rexp.measurable

theorem chart_ratio_integrable {p : V} (hp : p ∈ boundedFitDomain T) {q : Chart} (hq : q ∈ (chartDomain T)) :
    Integrable (rootRatio chartLog (chart p) q) (law p) := by
  letI := probability (hp.1)
  apply ((integrable_const 1).add (chart_ratio_sq_integrable hp hq)).mono'
    (chart_ratio_measurable hp hq).aestronglyMeasurable
  filter_upwards [] with x
  change ‖rootRatio chartLog (chart p) q x‖≤1+(rootRatio chartLog (chart p) q x)^2
  rw [Real.norm_of_nonneg (show 0≤rootRatio chartLog (chart p) q x from (exp_pos _).le)]
  nlinarith [sq_nonneg (rootRatio chartLog (chart p) q x-1)]

theorem chart_ratio_strict {p : V} (hp : p ∈ boundedFitDomain T) {q : Chart} (hq : q ∈ (chartDomain T))
    (hne : q≠chart p) : (∫ x,rootRatio chartLog (chart p) q x ∂law p)<1 := by
  letI := probability (hp.1)
  apply BetaPrimeCommon.rootRatio_integral_lt_one (chart_ratio_integrable hp hq)
    (chart_ratio_sq_integrable hp hq) (chart_ratio_sq_mean hp hq)
  intro he
  have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (law_null_iff (hp.1) A).mp hA
  have hc := (chartLog_continuous hq).ae_eq_iff_eq (μ := volume) (chartLog_continuous (chart_mem hp))
  have hEq := hc.mp (hac.ae_eq he)
  apply hne
  apply chart_identifiable hp hq
  intro x
  exact log_injOn_pos (chartDensity_pos x hq) (chartDensity_pos x (chart_mem hp)) (congrFun hEq x)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem compact_chart_excludes (hT : 1≤T) {p : V} (hp : p ∈ boundedFitDomain T) (sample : IIDSample P (law p))
    {K A : Set Chart} (hK : IsCompact K) (hA : IsCompact A) (hAK : A⊆K)
    (hKD : K⊆(chartDomain T)) (hpA : chart p∉A) :
    ∃ δ>0, Excludes P (meanGap sample chartLog (chart p)) A δ := by
  letI := probability (hp.1)
  obtain ⟨C,hC,hD⟩ := chart_density_envelope hT hK hKD
  let a := (T⁻¹+1)/2
  have ha : 1/2<a := by dsimp [a]; linarith [inv_pos.mpr (show 0<T by linarith)]
  let g (x : ℝ) := C*(1+x^2)^(-a)
  have hgi : Integrable g := by
    simpa [g,StudentSmallDf.weight,rpow_zero] using
      (StudentSmallDf.weighted_kernel_integrable (a := a) (b := 0) (by linarith)).const_mul C
  have hratio : Integrable (fun x ↦ g x/density x p) (law p) := by
    rw [integrable_law_iff (hp.1)]
    apply hgi.congr
    filter_upwards [] with x
    field_simp [(density_pos x (hp.1)).ne']
  let R (x : ℝ) (q : Chart) := rootRatio chartLog (chart p) q x
  have htruth (x : ℝ) : R x (chart p)=1 := by simp [R,rootRatio]
  obtain ⟨δ,hδ,hE⟩ := compact_excludes_of_continuous sample hA hAK hpA
    (chart_ratio_measurable hp (chart_mem hp)) (chart_ratio_integrable hp (chart_mem hp))
    (fun q hq ↦ chart_ratio_measurable hp (hKD hq)) (fun q hq ↦ chart_ratio_integrable hp (hKD hq))
    (fun x ↦ (((chartLog_continuousOn x).sub continuousOn_const).div_const 2).rexp.mono hKD)
    (by
      intro q hq
      refine ⟨univ,fun x ↦ 1+g x/density x p,isOpen_univ,mem_univ q,
        (integrable_const 1).add hratio,?_⟩
      filter_upwards [] with x
      intro u hu
      have hh := div_le_div_of_nonneg_right (hD x u hu.1) (density_pos x (hp.1)).le
      rw [← chart_ratio_sq x hp (hKD hu.1)] at hh
      nlinarith [sq_nonneg (rootRatio chartLog (chart p) u x-1)])
    (fun q hq hn ↦ by
      have h := chart_ratio_strict hp (hKD hq) hn
      change (∫ x,R x q ∂law p)<∫ x,R x (chart p) ∂law p
      simp only [htruth,integral_const,probReal_univ,one_smul]
      exact h)
  refine ⟨2*δ,by positivity,?_⟩
  obtain ⟨G,hG,hE⟩ := hE
  refine ⟨G,hG,fun n w hw q hq ↦ ?_⟩
  have h := hE n w hw q hq
  have hs : ∑ i ∈ Finset.range n, (chartLog (sample.obs i w) q-chartLog (sample.obs i w) (chart p))
      ≤ ∑ i ∈ Finset.range n, 2*(R (sample.obs i w) q-R (sample.obs i w) (chart p)) :=
    Finset.sum_le_sum fun i _ ↦ by
      have hh := add_one_le_exp ((chartLog (sample.obs i w) q-chartLog (sample.obs i w) (chart p))/2)
      unfold R rootRatio
      rw [sub_self,zero_div,exp_zero]
      linarith
  rw [← Finset.mul_sum,Finset.sum_sub_distrib,Finset.sum_sub_distrib] at hs
  have hb := mul_le_mul_of_nonneg_left hs (by positivity : 0 ≤ (n:ℝ)⁻¹)
  unfold meanGap empiricalMean at h ⊢
  simp only [smul_eq_mul] at h ⊢
  nlinarith only [hb,h]

theorem report_continuousAt {q : Chart} (hq : 0<q.1 2) : ContinuousAt report q := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).continuousAt.comp'
  apply continuousAt_pi.mpr
  have hc (i : Fin 3) : ContinuousAt (fun w : Chart ↦ w.1 i) q :=
    ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) i).comp continuous_fst).continuousAt
  intro i
  fin_cases i
  · exact hc 0
  · exact (hc 1).rexp
  · exact continuous_snd.continuousAt
  · exact (hc 2).inv₀ hq.ne'

theorem excludes_outside_ball_bounded (hT : 1≤T) {p : V} (hp : p ∈ boundedFitDomain T) (sample : IIDSample P (law p))
    {r : ℝ} (hr : 0<r) :
    ∃ δ>0, Excludes P (meanGap sample logDensity p) (boundedFitDomain T \ Metric.ball p r) δ := by
  have hp' := hp.1
  obtain ⟨M,H,hM,hH,hE⟩ := nuisance_excludes hT hp' sample
  obtain ⟨A,hA,hslant⟩ := slant_exclusion hT hp' sample hM hH
  let R := sqrt (M^2+H^2+T^2)
  let K : Set Chart :=
    (StudentSmallDf.closedDomain T ∩ Metric.closedBall (0:StudentCommon.V) R) ×ˢ Icc (-A) A
  have hK : IsCompact K :=
    ((isCompact_closedBall _ _).inter_left (StudentSmallDf.closedDomain_closed T)).prod isCompact_Icc
  have hKD : K⊆(chartDomain T) := fun q hq ↦ hq.1.1
  have hpc : 0<(chart p).1 2 := inv_pos.mpr hp'.2
  have hcont := (report_continuousAt hpc).tendsto
  have hpre := hcont (Metric.ball_mem_nhds (report (chart p)) hr)
  obtain ⟨s,hs,hsball⟩ := Metric.mem_nhds_iff.mp hpre
  let S := K ∩ {q | s≤dist q (chart p)}
  have hS : IsCompact S := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hpS : chart p∉S := by
    intro h
    have hh : s≤dist (chart p) (chart p) := h.2
    simpa [not_le.mpr hs] using hh
  obtain ⟨δ,hδ,hsep⟩ := compact_chart_excludes hT hp sample hK hS inter_subset_left hKD hpS
  obtain ⟨G,hG,hsep⟩ := hsep
  have hcompact : Excludes P (meanGap sample logDensity p) {q ∈ boundedFitDomain T | chart q∈S} δ := by
    refine ⟨G,hG,fun n w hw q hq ↦ ?_⟩
    have hh := hsep n w hw (chart q) hq.2
    unfold meanGap at hh ⊢
    simp_rw [chartLog_eq _ hp',chartLog_eq _ (hq.1.1)] at hh
    exact hh
  refine ⟨min (min 1 1) δ,lt_min (lt_min one_pos one_pos) hδ,
    ((hE.union hslant).union hcompact).mono ?_ le_rfl⟩
  intro q hq
  by_cases h : |q 0|≤M ∧ |log (q 1)|≤H
  · by_cases ht : |q 2|≤A
    · apply Or.inr
      refine ⟨hq.1,?_⟩
      have hdom := chart_mem hq.1
      have hq' := hq.1.1
      have hnorm : ‖(chart q).1‖≤R := by
        apply (Real.le_sqrt (norm_nonneg _) (by positivity)).mpr
        rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_three]
        change (q 0)^2+(log (q 1))^2+((q 3)⁻¹)^2≤_
        have h0 := pow_le_pow_left₀ (abs_nonneg _) h.1 2
        have h1 := pow_le_pow_left₀ (abs_nonneg _) h.2 2
        have h2 := pow_le_pow_left₀ (inv_pos.mpr hq'.2).le hq.1.2 2
        simp only [sq_abs] at h0 h1
        linarith
      have hk : chart q∈K := ⟨⟨hdom,by simpa [Metric.mem_closedBall,dist_zero_right] using hnorm⟩,abs_le.mp ht⟩
      refine ⟨hk,?_⟩
      by_contra! hlt
      have hh := hsball (show chart q∈Metric.ball (chart p) s from lt_of_not_ge (show ¬ s≤dist (chart q) (chart p) from hlt))
      have hphys : report (chart q)∈Metric.ball (report (chart p)) r := hh
      rw [report_chart hq',report_chart hp'] at hphys
      exact hq.2 hphys
    · exact Or.inl (Or.inr ⟨hq.1,h.1,h.2,lt_of_not_ge ht⟩)
  · exact Or.inl (Or.inl ⟨hq.1,h⟩)

theorem excludes_outside_ball {p : V} (hp : p ∈ fitDomain) (sample : IIDSample P (law p))
    {r : ℝ} (hr : 0<r) :
    ∃ δ>0, Excludes P (meanGap sample logDensity p) (fitDomain \ Metric.ball p r) δ := by
  rw [fitDomain_eq_bounded] at hp ⊢
  exact excludes_outside_ball_bounded le_rfl hp sample hr

end Asymptotics.SkewStudentCDF
