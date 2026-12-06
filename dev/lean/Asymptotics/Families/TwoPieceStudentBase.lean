module

public import Asymptotics.Families.StudentNuisance
public import Asymptotics.Families.TwoPieceNormalBase
public import UnivariateML.Family.SS3HeldMomentsShape
import all UnivariateML.Family.SS3HeldMomentsShape
import all Asymptotics.Families.StudentCommon
import all Asymptotics.Face.StudentTUnconditional
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.SpecialFunctions.Sqrt
import Mathlib.MeasureTheory.Integral.IntegralEqImproper
import all Asymptotics.Families.TrGammaLocal

set_option linter.style.header false

/-! # Standardized two-piece Student: closed inverse-shape and reported charts -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.TwoPieceStudentRegular

open UnivariateML.TwoPieceStudent (halfMoment)
open UnivariateML.SS3HeldMomentsShape (varianceFraction varianceFraction_pos)

abbrev V := EuclideanSpace ℝ (Fin 4)
abbrev S := StudentCommon.V

-- Reported order: mean, sd, skew, degrees of freedom.
def domain : Set V := {p | 0<p 1 ∧ 0<p 2 ∧ 2<p 3}

def chartDomain : Set V := {q | 0<q 1 ∧ 0<q 2 ∧ 0≤q 3 ∧ q 3≤1/2}

def localDomain : Set V := {q | 0<q 1 ∧ 0<q 2 ∧ 0<q 3 ∧ q 3<1/2}

theorem domain_open : IsOpen domain :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)).inter
    ((isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 2)).inter
      (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 3)))

theorem localDomain_open : IsOpen localDomain :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)).inter
    ((isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 2)).inter
      ((isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 3)).inter
        (isOpen_lt (PiLp.continuous_apply 2 _ 3) continuous_const)))

theorem local_subset : localDomain⊆chartDomain := fun _ h ↦ ⟨h.1,h.2.1,h.2.2.1.le,h.2.2.2.le⟩

noncomputable def w (s : ℝ) := (1+s^2)⁻¹

theorem w_mem {s : ℝ} (hs : 0<s) : w s∈Ioo (0:ℝ) 1 := by
  unfold w
  exact ⟨by positivity,inv_lt_one_of_one_lt₀ (by nlinarith)⟩

noncomputable def factor (v u : ℝ) := sqrt v * sqrt (varianceFraction v u)

theorem factor_pos {v u : ℝ} (hv : 2<v) (hu : u∈Icc (0:ℝ) 1) : 0<factor v u :=
  mul_pos (sqrt_pos.2 (by linarith)) (sqrt_pos.2 (varianceFraction_pos hv hu))

noncomputable def total (p : V) := p 1/factor (p 3) (w (p 2))
noncomputable def halfOrd (v : ℝ) := sqrt v*halfMoment v

noncomputable def chart (p : V) : V :=
  WithLp.toLp 2 ![p 0-halfOrd (p 3)*(1-2*w (p 2))*total p,
    w (p 2)*total p,(1-w (p 2))*total p,(p 3)⁻¹]

noncomputable def report (q : V) : V :=
  WithLp.toLp 2 ![q 0+halfOrd ((q 3)⁻¹)*(q 2-q 1),
    (q 1+q 2)*factor ((q 3)⁻¹) (q 1/(q 1+q 2)),sqrt (q 2/q 1),(q 3)⁻¹]

theorem total_pos {p : V} (hp : p∈domain) : 0<total p :=
  div_pos hp.1 (factor_pos hp.2.2 ⟨(w_mem hp.2.1).1.le,(w_mem hp.2.1).2.le⟩)

theorem chart_mem {p : V} (hp : p∈domain) : chart p∈localDomain := by
  have hv : 0<p 3 := by linarith [hp.2.2]
  exact ⟨mul_pos (w_mem hp.2.1).1 (total_pos hp),
    mul_pos (sub_pos.mpr (w_mem hp.2.1).2) (total_pos hp),inv_pos.mpr hv,
    (inv_lt_inv₀ hv (by norm_num : (0:ℝ)<2)).2 hp.2.2 |>.trans_eq (by norm_num)⟩

theorem report_mem {q : V} (hq : q∈localDomain) : report q∈domain := by
  have hsum := add_pos hq.1 hq.2.1
  have ht : q 1/(q 1+q 2)∈Icc (0:ℝ) 1 :=
    ⟨(div_pos hq.1 hsum).le,(div_lt_one hsum).2 (by linarith [hq.2.1]) |>.le⟩
  have hv : 2<(q 3)⁻¹ := by
    rw [← one_div]
    exact (lt_div_iff₀ hq.2.2.1).2 (by linarith [hq.2.2.2])
  exact ⟨mul_pos hsum (factor_pos hv ht),sqrt_pos.2 (div_pos hq.2.1 hq.1),hv⟩

theorem chart_width {p : V} (hp : p∈domain) :
    chart p 1+chart p 2=total p := by
  change w (p 2)*total p+(1-w (p 2))*total p=total p
  ring

theorem chart_fraction {p : V} (hp : p∈domain) :
    chart p 1/(chart p 1+chart p 2)=w (p 2) := by
  rw [chart_width hp]
  exact mul_div_cancel_right₀ _ (total_pos hp).ne'

theorem report_chart {p : V} (hp : p∈domain) : report (chart p)=p := by
  have ht := total_pos hp
  have hw := w_mem hp.2.1
  ext i
  fin_cases i
  · change p 0-halfOrd (p 3)*(1-2*w (p 2))*total p+
      halfOrd ((p 3)⁻¹⁻¹)*((1-w (p 2))*total p-w (p 2)*total p)=p 0
    rw [inv_inv]
    ring
  · change (chart p 1+chart p 2)*factor ((p 3)⁻¹⁻¹) (chart p 1/(chart p 1+chart p 2))=p 1
    rw [inv_inv,chart_fraction hp,chart_width hp]
    unfold total
    exact div_mul_cancel₀ _ (factor_pos hp.2.2 ⟨hw.1.le,hw.2.le⟩).ne'
  · change sqrt (((1-w (p 2))*total p)/(w (p 2)*total p))=p 2
    rw [mul_div_mul_right _ _ ht.ne']
    have he : (1-w (p 2))/w (p 2)=(p 2)^2 := by
      unfold w
      have h : (1+(p 2)^2)≠0 := by positivity
      field_simp [h] <;> ring
    rw [he,sqrt_sq hp.2.1.le]
  · exact inv_inv _

theorem report_fraction {q : V} (hq : q∈localDomain) :
    w (report q 2)=q 1/(q 1+q 2) := by
  change (1+(sqrt (q 2/q 1))^2)⁻¹=_
  rw [sq_sqrt (div_nonneg hq.2.1.le hq.1.le)]
  field_simp [hq.1.ne',(add_pos hq.1 hq.2.1).ne'] <;> ring

theorem report_total {q : V} (hq : q∈localDomain) :
    total (report q)=q 1+q 2 := by
  unfold total
  rw [report_fraction hq]
  change (q 1+q 2)*factor ((q 3)⁻¹) (q 1/(q 1+q 2)) /
    factor ((q 3)⁻¹) (q 1/(q 1+q 2))=_
  have hv : 2<(q 3)⁻¹ := (report_mem hq).2.2
  have ht : q 1/(q 1+q 2)∈Icc (0:ℝ) 1 :=
    ⟨(div_pos hq.1 (add_pos hq.1 hq.2.1)).le,
      ((div_lt_one (add_pos hq.1 hq.2.1)).2 (by linarith [hq.2.1])).le⟩
  exact mul_div_cancel_right₀ _ (factor_pos hv ht).ne'

theorem chart_report {q : V} (hq : q∈localDomain) : chart (report q)=q := by
  ext i
  fin_cases i
  · change q 0+halfOrd ((q 3)⁻¹)*(q 2-q 1)-
      halfOrd ((q 3)⁻¹)*(1-2*w (report q 2))*total (report q)=q 0
    rw [report_fraction hq,report_total hq]
    field_simp [(add_pos hq.1 hq.2.1).ne'] <;> ring
  · change w (report q 2)*total (report q)=q 1
    rw [report_fraction hq,report_total hq,div_mul_cancel₀ _ (add_pos hq.1 hq.2.1).ne']
  · change (1-w (report q 2))*total (report q)=q 2
    rw [report_fraction hq,report_total hq]
    field_simp [(add_pos hq.1 hq.2.1).ne'] <;> ring
  · exact inv_inv _

noncomputable def sideParam (i : Fin 4) (q : V) : S :=
  WithLp.toLp 2 ![q 0,log (q i),q 3]

noncomputable def sideLog (i : Fin 4) (x : ℝ) (q : V) :=
  Face.StudentT.logDensity x (sideParam i q)+log (2*q i/(q 1+q 2))

noncomputable def chartLog (x : ℝ) (q : V) :=
  if x<q 0 then sideLog 1 x q else sideLog 2 x q

noncomputable def chartDensity (x : ℝ) (q : V) := exp (chartLog x q)
noncomputable def logDensity (x : ℝ) (p : V) := chartLog x (chart p)
noncomputable def density (x : ℝ) (p : V) := chartDensity x (chart p)

theorem density_pos (x : ℝ) (p : V) : 0<density x p := exp_pos _

theorem sideLog_formula {q : V} (hq : q∈chartDomain) (i : Fin 4)
    (hi : i=1 ∨ i=2) (x : ℝ) :
    sideLog i x q =
      -log (q 1+q 2)+log 2+
        (if q 3=0 then -log (2*π)/2-((x-q 0)/q i)^2/2
        else StudentCommon.normalizer (q 3)-((q 3)⁻¹+1)/2*log (1+q 3*((x-q 0)/q i)^2)) := by
  have hs : 0<q i := by rcases hi with rfl|rfl; exact hq.1; exact hq.2.1
  have hsum := add_pos hq.1 hq.2.1
  unfold sideLog Face.StudentT.logDensity StudentCommon.normalizer
  change (if q 3=0 then -log (q i)-log (2*π)/2-((x-q 0)*exp (-log (q i)))^2/2
    else -log (q i)-log (2*π)/2 +log (Gamma (((q 3)⁻¹+1)/2))-
      log (Gamma ((q 3)⁻¹/2))-log ((q 3)⁻¹/2)/2-
      ((q 3)⁻¹+1)*log (1+q 3*((x-q 0)*exp (-log (q i)))^2)/2) + _ = _
  rw [log_div (mul_pos two_pos hs).ne' hsum.ne',log_mul two_ne_zero hs.ne',exp_neg,exp_log hs]
  by_cases h : q 3=0 <;> simp only [h,ite_true,ite_false,div_eq_mul_inv] <;> ring

noncomputable def kernel (t : ℝ) (x : ℝ) := StudentCommon.density (WithLp.toLp 2 ![0,0,t]) x

theorem kernel_even (t x : ℝ) : kernel t (-x)=kernel t x := by
  unfold kernel StudentCommon.density Face.StudentT.logDensity
  change exp (if t=0 then -0-log (2*π)/2-((-x-0)*exp (-0))^2/2 else _) =
    exp (if t=0 then -0-log (2*π)/2-((x-0)*exp (-0))^2/2 else _)
  simp [neg_sq]

theorem kernel_half {t : ℝ} (ht : 0≤t) : (∫ x in Ioi (0:ℝ),kernel t x)=1/2 := by
  have h := Face.StudentT.shape_density_integral ht
  change (∫ x,kernel t x)=1 at h
  have hi := Integrable.of_integral_ne_zero (h.trans_ne one_ne_zero)
  have hs := integral_add_compl (s:=Iic (0:ℝ)) measurableSet_Iic hi
  rw [compl_Iic] at hs
  have he := integral_comp_neg_Iic (0:ℝ) (kernel t)
  simp_rw [kernel_even,neg_zero] at he
  rw [he,h] at hs
  linarith

theorem sideDensity_eq {q : V} (hq : q∈chartDomain) (i : Fin 4)
    (hi : i=1 ∨ i=2) (x : ℝ) :
    exp (sideLog i x q)=2/(q 1+q 2)*kernel (q 3) ((x-q 0)/q i) := by
  have hs : 0<q i := by rcases hi with rfl|rfl; exact hq.1; exact hq.2.1
  have hsum := add_pos hq.1 hq.2.1
  rw [sideLog_formula hq i hi]
  unfold kernel StudentCommon.density Face.StudentT.logDensity StudentCommon.normalizer
  change _ = 2/(q 1+q 2)*exp (if q 3=0 then -0-log (2*π)/2-
      (((x-q 0)/q i-0)*exp (-0))^2/2 else -0-log (2*π)/2+
      log (Gamma (((q 3)⁻¹+1)/2))-log (Gamma ((q 3)⁻¹/2))-log ((q 3)⁻¹/2)/2-
      ((q 3)⁻¹+1)*log (1+q 3*(((x-q 0)/q i-0)*exp (-0))^2)/2)
  simp only [neg_zero,zero_sub,sub_zero,exp_zero,mul_one]
  rw [exp_add,exp_add,exp_neg,exp_log hsum,exp_log two_pos]
  congr 1
  · ring
  · congr 1
    split <;> ring

theorem chart_integral {q : V} (hq : q∈chartDomain) :
    (∫ x,chartDensity x q)=1 := by
  let f (x : ℝ) := kernel (q 3) (x/(if x<0 then q 1 else q 2))
  have he (x : ℝ) : chartDensity x q=2/(q 1+q 2)*f (x-q 0) := by
    unfold chartDensity chartLog f
    by_cases h : x<q 0
    · rw [if_pos h,if_pos (sub_neg.mpr h),sideDensity_eq hq 1 (Or.inl rfl)]
    · rw [if_neg h,if_neg (not_lt_of_ge (sub_nonneg.mpr (le_of_not_gt h))),sideDensity_eq hq 2 (Or.inr rfl)]
  simp_rw [he]
  rw [integral_const_mul,integral_sub_right_eq_self f (q 0)]
  have hhalf (b : ℝ) (hb : 0<b) : (∫ x in Ioi (0:ℝ), kernel (q 3) (x/b))=b/2 := by
    simp_rw [div_eq_mul_inv]
    rw [integral_comp_mul_right_Ioi _ _ (inv_pos.mpr hb),zero_mul,inv_inv,smul_eq_mul,kernel_half hq.2.2.1]
    ring
  have hL : (∫ x in Iio (0:ℝ), f x)=q 1/2 := by
    rw [setIntegral_congr_fun measurableSet_Iio (fun x hx ↦ by unfold f; rw [if_pos (show x<0 from hx)])]
    rw [← integral_Iic_eq_integral_Iio,← hhalf (q 1) hq.1]
    have h := integral_comp_neg_Ioi 0 (fun x : ℝ ↦ kernel (q 3) (x/q 1))
    simpa [neg_div,kernel_even] using h.symm
  have hR : (∫ x in Ioi (0:ℝ), f x)=q 2/2 := by
    rw [setIntegral_congr_fun measurableSet_Ioi (fun x hx ↦ by unfold f; rw [if_neg (not_lt_of_ge hx.le)])]
    exact hhalf (q 2) hq.2.1
  have hiL : IntegrableOn f (Iio 0) :=
    Integrable.of_integral_ne_zero (by rw [hL]; positivity [hq.1])
  have hiR : IntegrableOn f (Ioi 0) :=
    Integrable.of_integral_ne_zero (by rw [hR]; positivity [hq.2.1])
  have hiR' : IntegrableOn f (Ici 0) := (integrableOn_Ici_iff_integrableOn_Ioi).2 hiR
  have hi : Integrable f := by
    rw [← integrableOn_univ,← union_compl_self (Iio (0:ℝ)),integrableOn_union,compl_Iio]
    exact ⟨hiL,hiR'⟩
  rw [← integral_add_compl measurableSet_Iio hi,compl_Iio,integral_Ici_eq_integral_Ioi,hL,hR]
  field_simp [(add_pos hq.1 hq.2.1).ne'] <;> ring

theorem density_integral {p : V} (hp : p∈domain) : (∫ x,density x p)=1 :=
  chart_integral (local_subset (chart_mem hp))

theorem halfMoment_smooth : ContDiffOn ℝ 3 halfMoment (Ioi (2:ℝ)) := by
  intro v hv
  have h1 : AnalyticAt ℝ (fun v : ℝ ↦ Gamma ((v-1)/2)) v :=
    (TrGamma.analyticAt_Gamma (by linarith [show 2<v from hv])).comp
      ((analyticAt_id.sub analyticAt_const).div_const (c:=2))
  have h2 : AnalyticAt ℝ (fun v : ℝ ↦ sqrt π*Gamma (v/2)) v :=
    analyticAt_const.mul ((TrGamma.analyticAt_Gamma (by linarith [show 2<v from hv])).comp
      (analyticAt_id.div_const (c:=2)))
  exact (h1.div h2 (mul_ne_zero (sqrt_pos.2 pi_pos).ne'
    (Gamma_pos_of_pos (by linarith [show 2<v from hv])).ne')).contDiffAt.contDiffWithinAt

theorem halfOrd_smooth : ContDiffOn ℝ 3 halfOrd (Ioi (2:ℝ)) :=
  (contDiffOn_id.sqrt (fun v hv ↦ by change v≠0; linarith [show 2<v from hv])).mul halfMoment_smooth

theorem factor_smooth {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    {D : Set E} {v u : E → ℝ} (hv : ContDiffOn ℝ 3 v D) (hu : ContDiffOn ℝ 3 u D)
    (hvD : ∀ q∈D,2<v q) (huD : ∀ q∈D,u q∈Icc (0:ℝ) 1) :
    ContDiffOn ℝ 3 (fun q ↦ factor (v q) (u q)) D := by
  have hv1 : ContDiffOn ℝ 3 (fun q ↦ 1/(v q-2)) D :=
    contDiffOn_const.div (hv.sub contDiffOn_const) (fun q hq ↦ (sub_pos.mpr (hvD q hq)).ne')
  have hv2 : ContDiffOn ℝ 3 (fun q ↦ halfMoment (v q)) D :=
    halfMoment_smooth.comp hv hvD
  have hA : ContDiffOn ℝ 3 (fun q ↦ 1-2*u q) D :=
    contDiffOn_const.sub (contDiffOn_const.mul hu)
  have hB : ContDiffOn ℝ 3 (fun q ↦ u q*(1-u q)/(v q-2)) D :=
    (hu.mul (contDiffOn_const.sub hu)).div (hv.sub contDiffOn_const)
      (fun q hq ↦ (sub_pos.mpr (hvD q hq)).ne')
  have hV : ContDiffOn ℝ 3 (fun q ↦ varianceFraction (v q) (u q)) D :=
    ((hv1.sub (hv2.pow 2)).mul (hA.pow 2)).add hB
  exact (hv.sqrt (fun q hq ↦ by linarith [hvD q hq])).mul
    (hV.sqrt (fun q hq ↦ (varianceFraction_pos (hvD q hq) (huD q hq)).ne'))

theorem chart_smooth : ContDiffOn ℝ 3 chart domain := by
  have h (i : Fin 4) : ContDiff ℝ 3 (fun p : V ↦ p i) :=
    (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 4 ↦ ℝ) i).contDiff
  have hw : ContDiff ℝ 3 w := by
    unfold w
    exact (contDiff_const.add (contDiff_id.pow 2)).inv (fun t ↦ by positivity)
  have hW : ContDiff ℝ 3 (fun p : V ↦ w (p 2)) := hw.comp (h 2)
  have hF := factor_smooth ((h 3).contDiffOn (s:=domain)) hW.contDiffOn
    (fun p hp ↦ hp.2.2) (fun p hp ↦ Ioo_subset_Icc_self (w_mem hp.2.1))
  have hT : ContDiffOn ℝ 3 total domain :=
    (h 1).contDiffOn.div hF (fun p hp ↦ (factor_pos hp.2.2 (Ioo_subset_Icc_self (w_mem hp.2.1))).ne')
  have hH : ContDiffOn ℝ 3 (fun p : V ↦ halfOrd (p 3)) domain :=
    halfOrd_smooth.comp (h 3).contDiffOn (fun p hp ↦ hp.2.2)
  apply (PiLp.continuousLinearEquiv 2 ℝ (fun _ : Fin 4 ↦ ℝ)).symm.contDiff.comp_contDiffOn
  apply contDiffOn_pi.mpr
  intro i
  fin_cases i
  · exact (h 0).contDiffOn.sub ((hH.mul (contDiffOn_const.sub (contDiffOn_const.mul hW.contDiffOn))).mul hT)
  · exact hW.contDiffOn.mul hT
  · exact (contDiffOn_const.sub hW.contDiffOn).mul hT
  · exact (h 3).contDiffOn.inv (fun p hp ↦ by linarith [hp.2.2])

theorem report_smooth : ContDiffOn ℝ 3 report localDomain := by
  have h (i : Fin 4) : ContDiff ℝ 3 (fun q : V ↦ q i) :=
    (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 4 ↦ ℝ) i).contDiff
  have hs := (h 1).add (h 2)
  have hW : ContDiffOn ℝ 3 (fun q : V ↦ q 1/(q 1+q 2)) localDomain :=
    (h 1).contDiffOn.div hs.contDiffOn (fun q hq ↦ (add_pos hq.1 hq.2.1).ne')
  have hv : ContDiffOn ℝ 3 (fun q : V ↦ (q 3)⁻¹) localDomain :=
    (h 3).contDiffOn.inv (fun q hq ↦ hq.2.2.1.ne')
  have hnu (q : V) (hq : q∈localDomain) : 2<(q 3)⁻¹ := (report_mem hq).2.2
  have hF := factor_smooth hv hW hnu (fun q hq ↦
    ⟨(div_pos hq.1 (add_pos hq.1 hq.2.1)).le,
      ((div_lt_one (add_pos hq.1 hq.2.1)).2 (by linarith [hq.2.1])).le⟩)
  have hH : ContDiffOn ℝ 3 (fun q : V ↦ halfOrd ((q 3)⁻¹)) localDomain :=
    halfOrd_smooth.comp hv hnu
  apply (PiLp.continuousLinearEquiv 2 ℝ (fun _ : Fin 4 ↦ ℝ)).symm.contDiff.comp_contDiffOn
  apply contDiffOn_pi.mpr
  intro i
  fin_cases i
  · exact (h 0).contDiffOn.add (hH.mul ((h 2).sub (h 1)).contDiffOn)
  · exact hs.contDiffOn.mul hF
  · exact ((h 2).contDiffOn.div ((h 1).contDiffOn (s:=localDomain)) (fun q hq ↦ hq.1.ne')).sqrt
      (fun q hq ↦ (div_pos hq.2.1 hq.1).ne')
  · exact hv

theorem side_mem {q : V} (hq : q∈chartDomain) (i : Fin 4) :
    sideParam i q∈ Face.StudentT.domain :=
  ⟨hq.2.2.1,hq.2.2.2.trans (by norm_num)⟩

theorem sideParam_continuousOn (i : Fin 4) (hi : i=1 ∨ i=2) :
    ContinuousOn (sideParam i) chartDomain := by
  have h (j : Fin 4) : Continuous (fun q : V ↦ q j) := PiLp.continuous_apply 2 _ j
  have hs (q : V) (hq : q∈chartDomain) : 0<q i := by rcases hi with rfl|rfl; exact hq.1; exact hq.2.1
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp_continuousOn
  apply continuousOn_pi.mpr
  intro j
  fin_cases j
  · exact (h 0).continuousOn
  · exact (h i).continuousOn.log (fun q hq ↦ (hs q hq).ne')
  · exact (h 3).continuousOn

theorem sideLog_continuousOn (x : ℝ) (i : Fin 4) (hi : i=1 ∨ i=2) :
    ContinuousOn (sideLog i x) chartDomain := by
  have h (j : Fin 4) : Continuous (fun q : V ↦ q j) := PiLp.continuous_apply 2 _ j
  have hs (q : V) (hq : q∈chartDomain) : 0<q i := by rcases hi with rfl|rfl; exact hq.1; exact hq.2.1
  have hA : ContinuousOn (fun q : V ↦ Face.StudentT.logDensity x (sideParam i q)) chartDomain :=
    (Face.StudentT.logDensity_continuousOn x).comp (sideParam_continuousOn i hi) (fun q hq ↦ side_mem hq i)
  have hB : ContinuousOn (fun q : V ↦ log (2*q i/(q 1+q 2))) chartDomain :=
    ((((continuous_const.mul (h i)).continuousOn).div (((h 1).add (h 2)).continuousOn (s:=chartDomain))
      (fun q hq ↦ (add_pos hq.1 hq.2.1).ne'))).log
      (fun q hq ↦ (div_pos (mul_pos two_pos (hs q hq)) (add_pos hq.1 hq.2.1)).ne')
  exact hA.add hB

theorem sideLog_at_mode {q : V} (hq : q∈chartDomain) :
    sideLog 1 (q 0) q=sideLog 2 (q 0) q := by
  rw [sideLog_formula hq 1 (Or.inl rfl),sideLog_formula hq 2 (Or.inr rfl)]
  simp

theorem chartLog_continuousOn (x : ℝ) : ContinuousOn (chartLog x) chartDomain := by
  -- Glue two closed halves using their equal values at the join.
  have h0 := PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 0
  let A := chartDomain ∩ {q | x≤q 0}
  let B := chartDomain ∩ {q | q 0≤x}
  have hU : chartDomain=A∪B := by
    ext q; simp [A,B]; constructor
    · intro h; exact (le_total x (q 0)).elim (fun h' ↦ Or.inl ⟨h,h'⟩) (fun h' ↦ Or.inr ⟨h,h'⟩)
    · rintro (⟨h,_⟩|⟨h,_⟩) <;> exact h
  intro q hq
  by_cases hqL : x<q 0
  · apply ((sideLog_continuousOn x 1 (Or.inl rfl) q hq)).congr_of_eventuallyEq
    · filter_upwards [(h0.continuousAt.eventually (Ioi_mem_nhds hqL)).filter_mono
        (show 𝓝[chartDomain] q ≤ 𝓝 q from nhdsWithin_le_nhds)] with u hu
      simp [chartLog,hu]
    · simp [chartLog,hqL]
  by_cases hqR : q 0<x
  · apply ((sideLog_continuousOn x 2 (Or.inr rfl) q hq)).congr_of_eventuallyEq
    · filter_upwards [(h0.continuousAt.eventually (Iio_mem_nhds hqR)).filter_mono
        (show 𝓝[chartDomain] q ≤ 𝓝 q from nhdsWithin_le_nhds)] with u hu
      simp [chartLog,not_lt_of_ge hu.le]
    · simp [chartLog,hqL]
  have he : x=q 0 := le_antisymm (le_of_not_gt hqR) (le_of_not_gt hqL)
  rw [hU,continuousWithinAt_union]
  constructor
  · apply (sideLog_continuousOn x 1 (Or.inl rfl) q hq).mono inter_subset_left |>.congr
    · intro u hu
      unfold chartLog
      have hle : x≤u 0 := hu.2
      rcases hle.eq_or_lt with heu|heu
      · rw [if_neg (by linarith : ¬x<u 0),heu,sideLog_at_mode hu.1]
      · rw [if_pos heu]
    · rw [chartLog,if_neg hqL,he,sideLog_at_mode hq]
  · apply (sideLog_continuousOn x 2 (Or.inr rfl) q hq).mono inter_subset_left |>.congr
    · intro u hu
      rw [chartLog,if_neg (not_lt_of_ge (show u 0≤x from hu.2))]
    · rw [chartLog,if_neg hqL]

theorem chartLog_continuous {q : V} (hq : q∈chartDomain) : Continuous (fun x ↦ chartLog x q) := by
  have hc (i : Fin 4) : Continuous (fun x ↦ sideLog i x q) :=
    (StudentCommon.continuous_logDensity _ (side_mem hq i)).add continuous_const
  rw [← continuousOn_univ,← Iic_union_Ici (a:=q 0)]
  apply ContinuousOn.union_of_isClosed _ _ isClosed_Iic isClosed_Ici
  · apply (hc 1).continuousOn.congr
    intro x hx
    have hx' : x≤q 0 := hx
    rcases hx'.eq_or_lt with h|h
    · rw [h]
      change chartLog (q 0) q=sideLog 1 (q 0) q
      rw [chartLog,if_neg (lt_irrefl _),sideLog_at_mode hq]
    · change chartLog x q=sideLog 1 x q
      rw [chartLog,if_pos h]
  · apply (hc 2).continuousOn.congr
    intro x hx
    change chartLog x q=sideLog 2 x q
    rw [chartLog,if_neg (not_lt_of_ge (show q 0≤x from hx))]

theorem logDensity_continuous {p : V} (hp : p∈domain) : Continuous (fun x ↦ logDensity x p) :=
  chartLog_continuous (local_subset (chart_mem hp))

theorem density_continuous {p : V} (hp : p∈domain) : Continuous (fun x ↦ density x p) :=
  (logDensity_continuous hp).rexp

theorem chartDensity_pos (x : ℝ) (q : V) : 0<chartDensity x q := exp_pos _

noncomputable def law (p : V) : Measure ℝ := volume.withDensity (fun x ↦ ENNReal.ofReal (density x p))

theorem density_integrable {p : V} (hp : p∈domain) : Integrable (fun x ↦ density x p) :=
  Integrable.of_integral_ne_zero ((density_integral hp).trans_ne one_ne_zero)

theorem probability {p : V} (hp : p∈domain) : IsProbabilityMeasure (law p) := by
  constructor
  rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal (density_integrable hp)
      (ae_of_all _ fun x ↦ (density_pos x p).le),density_integral hp,ENNReal.ofReal_one]

theorem law_null_iff {p : V} (hp : p∈domain) (S : Set ℝ) : law p S=0 ↔ volume S=0 := by
  rw [law,withDensity_apply_eq_zero (density_continuous hp).measurable.ennreal_ofReal]
  have he : {x | ENNReal.ofReal (density x p)≠0}=univ := by
    ext x
    simp [density_pos x p]
  rw [he,univ_inter]

theorem integrable_law_iff {p : V} (hp : p∈domain) (f : ℝ → ℝ) :
    Integrable f (law p) ↔ Integrable (fun x ↦ density x p*f x) := by
  rw [law,integrable_withDensity_iff_integrable_smul' (density_continuous hp).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_pos _ p).le,smul_eq_mul]

theorem sideDensity_upper (x : ℝ) {q : V} (hq : q∈chartDomain) (i : Fin 4)
    (hi : i=1 ∨ i=2) :
    exp (sideLog i x q)≤2*StudentCommon.density (sideParam i q) x := by
  have hs : 0<q i := by rcases hi with rfl|rfl; exact hq.1; exact hq.2.1
  have hside : q i≤q 1+q 2 := by rcases hi with rfl|rfl; linarith [hq.2.1]; linarith [hq.1]
  have hsum := add_pos hq.1 hq.2.1
  rw [sideLog,exp_add,exp_log (div_pos (mul_pos two_pos hs) hsum)]
  have h : 2*q i/(q 1+q 2)≤2 := (div_le_iff₀ hsum).2 (by linarith)
  unfold StudentCommon.density
  nlinarith only [mul_le_mul_of_nonneg_left h (exp_pos (Face.StudentT.logDensity x (sideParam i q))).le]

theorem compact_chart_density {K : Set V} (hK : IsCompact K) (hKD : K⊆chartDomain) :
    ∃ C>0, ∀ x q,q∈K → chartDensity x q≤C*(1+x^2)^(-1:ℝ) := by
  have hside (i : Fin 4) (hi : i=1 ∨ i=2) :
      sideParam i '' K⊆StudentSmallDf.closedDomain 1 := by
    rintro _ ⟨q,hq,rfl⟩
    exact side_mem (hKD hq) i
  obtain ⟨A,hA,hL⟩ := StudentSmallDf.compact_density_closed (T:=1) le_rfl
    (hK.image_of_continuousOn ((sideParam_continuousOn 1 (Or.inl rfl)).mono hKD)) (hside 1 (Or.inl rfl))
  obtain ⟨B,hB,hR⟩ := StudentSmallDf.compact_density_closed (T:=1) le_rfl
    (hK.image_of_continuousOn ((sideParam_continuousOn 2 (Or.inr rfl)).mono hKD)) (hside 2 (Or.inr rfl))
  refine ⟨2*(A+B),by positivity,fun x q hq ↦ ?_⟩
  unfold chartDensity chartLog
  split
  · have h := (sideDensity_upper x (hKD hq) 1 (Or.inl rfl)).trans
      (mul_le_mul_of_nonneg_left (hL x _ (mem_image_of_mem _ hq)) two_pos.le)
    norm_num at h
    nlinarith only [h,show 0≤B*(1+x^2)^(-1:ℝ) by positivity]
  · have h := (sideDensity_upper x (hKD hq) 2 (Or.inr rfl)).trans
      (mul_le_mul_of_nonneg_left (hR x _ (mem_image_of_mem _ hq)) two_pos.le)
    norm_num at h
    nlinarith only [h,show 0≤A*(1+x^2)^(-1:ℝ) by positivity]

theorem compact_density_envelope {K : Set V} (hK : IsCompact K) (hKD : K⊆domain) :
    ∃ a>(1/2:ℝ), ∃ C>0, ∀ x q,q∈K → density x q≤C*(1+x^2)^(-a) := by
  let U := chart '' K
  have hU : IsCompact U := hK.image_of_continuousOn (chart_smooth.continuousOn.mono hKD)
  have hUD : U⊆localDomain := by rintro _ ⟨q,hq,rfl⟩; exact chart_mem (hKD hq)
  have hUC : U⊆chartDomain := fun _ h ↦ local_subset (hUD h)
  have hside (i : Fin 4) : sideParam i '' U⊆StudentSmallDf.posDomain := by
    rintro _ ⟨q,hq,rfl⟩
    exact (hUD hq).2.2.1
  obtain ⟨a,ha,A,hA,hL⟩ := StudentSmallDf.compact_density_envelope
    (hU.image_of_continuousOn ((sideParam_continuousOn 1 (Or.inl rfl)).mono hUC)) (hside 1)
  obtain ⟨b,hb,B,hB,hR⟩ := StudentSmallDf.compact_density_envelope
    (hU.image_of_continuousOn ((sideParam_continuousOn 2 (Or.inr rfl)).mono hUC)) (hside 2)
  refine ⟨min a b,lt_min ha hb,2*(A+B),by positivity,fun x q hq ↦ ?_⟩
  have hqU : chart q∈U := mem_image_of_mem _ hq
  have hw (c : ℝ) (hc : min a b≤c) :
      (1+x^2)^(-c)≤(1+x^2)^(-min a b) :=
    rpow_le_rpow_of_exponent_le (by nlinarith [sq_nonneg x]) (neg_le_neg hc)
  unfold density chartDensity chartLog
  split
  · have h := (sideDensity_upper x (hUC hqU) 1 (Or.inl rfl)).trans
      (mul_le_mul_of_nonneg_left (hL x _ (mem_image_of_mem _ hqU)) two_pos.le)
    have hh := mul_le_mul_of_nonneg_left (hw a (min_le_left _ _)) hA.le
    nlinarith only [h,hh,show 0≤B*(1+x^2)^(-min a b) by positivity]
  · have h := (sideDensity_upper x (hUC hqU) 2 (Or.inr rfl)).trans
      (mul_le_mul_of_nonneg_left (hR x _ (mem_image_of_mem _ hqU)) two_pos.le)
    have hh := mul_le_mul_of_nonneg_left (hw b (min_le_right _ _)) hB.le
    nlinarith only [h,hh,show 0≤A*(1+x^2)^(-min a b) by positivity]

open StudentSmallDf (weight weighted_kernel_integrable weight_continuous weight_one)

theorem truth_density_envelope {p : V} (hp : p∈domain) :
    ∃ a>(1/2:ℝ), ∃ C>0, ∀ x,density x p≤C*(1+x^2)^(-a) := by
  obtain ⟨a,ha,C,hC,hD⟩ := compact_density_envelope (K:={p}) isCompact_singleton
    (singleton_subset_iff.mpr hp)
  exact ⟨a,ha,C,hC,fun x ↦ hD x p (mem_singleton p)⟩

theorem weight_integrable {p : V} (hp : p∈domain) {a C b : ℝ}
    (hC : 0<C) (hab : 1/2<a-b) (hD : ∀ x,density x p≤C*(1+x^2)^(-a)) :
    Integrable (weight b) (law p) := by
  rw [integrable_law_iff hp]
  apply ((weighted_kernel_integrable hab).const_mul C).mono'
    ((density_continuous hp).mul (weight_continuous b)).aestronglyMeasurable
  filter_upwards [] with x
  change ‖density x p*weight b x‖≤_
  rw [Real.norm_of_nonneg (mul_nonneg (density_pos x p).le (show 0≤weight b x from rpow_nonneg (by positivity) _))]
  calc
    _ ≤ (C*(1+x^2)^(-a))*weight b x := mul_le_mul_of_nonneg_right (hD x) (rpow_nonneg (by positivity) _)
    _ = _ := by ring

theorem side_log_bound {q : V} (hq : q∈localDomain) {b : ℝ} (hb : 0<b)
    (i : Fin 4) (hi : i=1 ∨ i=2) :
    ∃ C>0, ∀ x,|sideLog i x q|≤C*weight b x := by
  have hs : 0<q i := by rcases hi with rfl|rfl; exact hq.1; exact hq.2.1
  let D := 1+2*q 3/(q i)^2*(1+(q 0)^2)
  have hD : 0<D := by dsimp [D]; positivity [hq.2.2.1]
  let N := -log (q 1+q 2)+log 2+StudentCommon.normalizer (q 3)
  let v := ((q 3)⁻¹+1)/2
  have hv : 0<v := by dsimp [v]; positivity [hq.2.2.1]
  refine ⟨|N|+v*(D^b/b)+1,by positivity,fun x ↦ ?_⟩
  rw [sideLog_formula (local_subset hq) i hi,if_neg hq.2.2.1.ne']
  rw [show -log (q 1+q 2)+log 2+(StudentCommon.normalizer (q 3)-((q 3)⁻¹+1)/2*log (1+q 3*((x-q 0)/q i)^2))=N-v*log (1+q 3*((x-q 0)/q i)^2) by dsimp [N,v]; ring]
  have hB : 1+q 3*((x-q 0)/q i)^2≤D*(1+x^2) := by
    have h := mul_le_mul_of_nonneg_left (show (x-q 0)^2≤2*(x^2+(q 0)^2) by nlinarith [sq_nonneg (x+q 0)])
      (show 0≤q 3/(q i)^2 by positivity [hq.2.2.1])
    have h' : 0≤2*q 3/(q i)^2*((q 0)^2*x^2) := by positivity [hq.2.2.1]
    unfold D
    rw [div_pow]
    simp only [div_eq_mul_inv] at h h' ⊢
    have hc : 0≤q 3*((q i)^2)⁻¹ := by positivity [hq.2.2.1]
    nlinarith only [h,h',sq_nonneg x,hc, mul_nonneg hc (sq_nonneg x)]
  have hpos : 0<1+q 3*((x-q 0)/q i)^2 := by positivity [hq.2.2.1]
  have hl := (log_le_rpow_div hpos.le hb).trans (div_le_div_of_nonneg_right
    (rpow_le_rpow hpos.le hB hb.le) hb.le)
  rw [mul_rpow hD.le (by positivity : 0≤1+x^2)] at hl
  have he : D^b*(1+x^2)^b/b=(D^b/b)*weight b x := by unfold weight; ring
  rw [he] at hl
  have hn : 0≤log (1+q 3*((x-q 0)/q i)^2) := log_nonneg (le_add_of_nonneg_right (mul_nonneg hq.2.2.1.le (sq_nonneg _)))
  refine (abs_sub _ _).trans ?_
  rw [abs_of_nonneg (mul_nonneg hv.le hn)]
  have h1 := mul_le_mul_of_nonneg_left hl hv.le
  have h2 := mul_le_mul_of_nonneg_left (weight_one hb.le x) (abs_nonneg N)
  nlinarith only [h1,h2,weight_one hb.le x]

theorem cross_log_integrable {p q : V} (hp : p∈domain) (hq : q∈domain) :
    Integrable (fun x ↦ logDensity x q) (law p) := by
  obtain ⟨a,ha,C,hC,hD⟩ := truth_density_envelope hp
  let b := (a-1/2)/2
  have hb : 0<b := by dsimp [b]; linarith
  have hi := weight_integrable hp hC (b:=b) (by dsimp [b]; linarith) hD
  obtain ⟨A,hA,hL⟩ := side_log_bound (chart_mem hq) hb 1 (Or.inl rfl)
  obtain ⟨B,hB,hR⟩ := side_log_bound (chart_mem hq) hb 2 (Or.inr rfl)
  apply (hi.const_mul (A+B)).mono' (logDensity_continuous hq).aestronglyMeasurable
  filter_upwards [] with x
  rw [Real.norm_eq_abs,logDensity,chartLog]
  split
  · exact (hL x).trans (mul_le_mul_of_nonneg_right (by linarith) (rpow_nonneg (by positivity) _))
  · exact (hR x).trans (mul_le_mul_of_nonneg_right (by linarith) (rpow_nonneg (by positivity) _))

theorem truth_log_integrable {p : V} (hp : p∈domain) :
    Integrable (fun x ↦ logDensity x p) (law p) := cross_log_integrable hp hp

theorem interval_bound {p : V} (hp : p∈domain) {C : ℝ}
    (hC : ∀ x,density x p≤C) (m d : ℝ) (hd : 0<d) :
    (law p (Icc (m-2*d) (m+2*d))).toReal≤C*(4*d) := by
  let S : Set ℝ := Icc (m-2*d) (m+2*d)
  have hm : MeasurableSet S := measurableSet_Icc
  haveI : IsFiniteMeasure (volume.restrict S) := isFiniteMeasure_restrict.mpr (by simp [S])
  have hi := (density_integrable hp).restrict (s := S)
  have hn : 0≤ᵐ[volume.restrict S] fun x ↦ density x p := ae_of_all _ fun x ↦ (density_pos x p).le
  change (law p S).toReal≤_
  rw [law,withDensity_apply _ hm,← ofReal_integral_eq_lintegral_ofReal hi hn,
    ENNReal.toReal_ofReal (integral_nonneg_of_ae hn)]
  calc
    _ ≤ ∫ x in S,C := integral_mono hi (integrable_const C) hC
    _ = _ := by simp [S,Real.volume_Icc,show m+2*d-(m-2*d)=4*d by ring,hd.le,mul_comm] <;> ring <;> simp


end Asymptotics.TwoPieceStudentRegular
