module

public import Asymptotics.Families.StudentNuisance
public import Asymptotics.Families.HuberRegularBase
public import UnivariateML.Family.TwoPieceNormal
import all UnivariateML.Family.TwoPieceNormal
import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false

/-! # Two-piece normal in mode/side-width and reported coordinates -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal InnerProductSpace Interval

namespace Asymptotics.TwoPieceNormalRegular

open UnivariateML.TwoPieceNormal (halfMean varianceFraction)

abbrev V := EuclideanSpace ℝ (Fin 3)

def domain : Set V := {p | 0<p 1 ∧ 0<p 2}

theorem domain_open : IsOpen domain :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)).inter
    (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 2))

theorem half_pos : 0<halfMean := sqrt_pos.2 (div_pos (by norm_num) pi_pos)

noncomputable def leftPart (x : ℝ) (p : V) := max (p 0-x) 0
noncomputable def rightPart (x : ℝ) (p : V) := max (x-p 0) 0

noncomputable def naturalLog (x : ℝ) (p : V) :=
  log (halfMean/(p 1+p 2)) - (leftPart x p)^2/(2*(p 1)^2) -
    (rightPart x p)^2/(2*(p 2)^2)

noncomputable def naturalDensity (x : ℝ) (p : V) := exp (naturalLog x p)

theorem naturalDensity_pos (x : ℝ) (p : V) : 0<naturalDensity x p := exp_pos _

theorem naturalLog_eq (x : ℝ) (p : V) :
    naturalLog x p=log (halfMean/(p 1+p 2))-
      (x-p 0)^2/(2*(if x<p 0 then p 1 else p 2)^2) := by
  unfold naturalLog leftPart rightPart
  by_cases h : x<p 0
  · rw [if_pos h,max_eq_left (by linarith),max_eq_right (by linarith)]
    ring
  · rw [if_neg h,max_eq_right (by linarith [le_of_not_gt h]),max_eq_left (by linarith [le_of_not_gt h])]
    ring

theorem naturalLog_continuous (p : V) : Continuous (fun x ↦ naturalLog x p) := by
  unfold naturalLog leftPart rightPart
  fun_prop

theorem naturalDensity_continuous (p : V) : Continuous (fun x ↦ naturalDensity x p) :=
  (naturalLog_continuous p).rexp

theorem naturalDensity_eq (x : ℝ) {p : V} (hp : p∈domain) :
    naturalDensity x p=halfMean/(p 1+p 2)*
      exp (-(x-p 0)^2/(2*(if x<p 0 then p 1 else p 2)^2)) := by
  rw [naturalDensity,naturalLog_eq,exp_sub,exp_log (div_pos half_pos (add_pos hp.1 hp.2)),
    neg_div,exp_neg,div_eq_mul_inv]

theorem half_gaussian_integral {b : ℝ} (hb : 0<b) :
    (∫ x in Ioi (0:ℝ),exp (-x^2/(2*b^2)))=b/halfMean := by
  have h := integral_gaussian_Ioi (1/(2*b^2))
  have he : (fun x : ℝ ↦ exp (- (1/(2*b^2))*x^2))=
      fun x ↦ exp (-x^2/(2*b^2)) := by funext x; congr 1; ring
  rw [he] at h
  rw [h]
  have hpi : 0<π := pi_pos
  have hE : π/(1/(2*b^2))=(b/halfMean*2)^2 := by
    unfold halfMean
    have hh := sq_sqrt (show 0≤2/π by positivity)
    have hhp := (eq_div_iff pi_pos.ne').mp hh
    field_simp [hb.ne',(sqrt_pos.2 (show 0<2/π by positivity)).ne']
    nlinarith only [hhp]
  rw [hE,Real.sqrt_sq (by positivity [half_pos])]
  ring

theorem natural_integral {p : V} (hp : p∈domain) :
    (∫ x,naturalDensity x p)=1 := by
  let f (x : ℝ) := exp (-x^2/(2*(if x<0 then p 1 else p 2)^2))
  have he (x : ℝ) : naturalDensity x p=halfMean/(p 1+p 2)*f (x-p 0) := by
    rw [naturalDensity_eq x hp]
    unfold f
    by_cases h : x<p 0
    · rw [if_pos h,if_pos (sub_neg.mpr h)]
    · rw [if_neg h,if_neg (not_lt_of_ge (sub_nonneg.mpr (le_of_not_gt h)))]
  simp_rw [he]
  rw [integral_const_mul,integral_sub_right_eq_self f (p 0)]
  have hL : (∫ x in Iio (0:ℝ), f x)=p 1/halfMean := by
    rw [setIntegral_congr_fun measurableSet_Iio (fun x hx ↦ by unfold f; rw [if_pos (show x<0 from hx)])]
    rw [← integral_Iic_eq_integral_Iio,← half_gaussian_integral hp.1]
    have h := integral_comp_neg_Ioi 0 (fun x : ℝ ↦ exp (-x^2/(2*(p 1)^2)))
    simpa [neg_sq] using h.symm
  have hR : (∫ x in Ioi (0:ℝ), f x)=p 2/halfMean := by
    rw [setIntegral_congr_fun measurableSet_Ioi (fun x hx ↦ by unfold f; rw [if_neg (not_lt_of_ge hx.le)])]
    exact half_gaussian_integral hp.2
  have hiL : IntegrableOn f (Iio 0) :=
    Integrable.of_integral_ne_zero (by rw [hL]; positivity [half_pos,hp.1])
  have hiR : IntegrableOn f (Ioi 0) :=
    Integrable.of_integral_ne_zero (by rw [hR]; positivity [half_pos,hp.2])
  have hiR' : IntegrableOn f (Ici 0) :=
    (integrableOn_Ici_iff_integrableOn_Ioi).2 hiR
  have hi : Integrable f := by
    rw [← integrableOn_univ,← union_compl_self (Iio (0:ℝ)),integrableOn_union,compl_Iio]
    exact ⟨hiL,hiR'⟩
  rw [← integral_add_compl measurableSet_Iio hi,compl_Iio,integral_Ici_eq_integral_Ioi,hL,hR]
  field_simp [half_pos.ne', (add_pos hp.1 hp.2).ne']
  <;> ring

noncomputable def w (s : ℝ) := (1+s^2)⁻¹

theorem w_mem {s : ℝ} (hs : 0<s) : w s∈Ioo (0:ℝ) 1 := by
  unfold w
  exact ⟨by positivity,inv_lt_one_of_one_lt₀ (by nlinarith)⟩

noncomputable def total (p : V) := p 1/sqrt (varianceFraction (w (p 2)))

noncomputable def chart (p : V) : V :=
  WithLp.toLp 2 ![p 0-halfMean*(1-2*w (p 2))*total p,
    w (p 2)*total p,(1-w (p 2))*total p]

noncomputable def report (q : V) : V :=
  WithLp.toLp 2 ![q 0+halfMean*(q 2-q 1),
    (q 1+q 2)*sqrt (varianceFraction (q 1/(q 1+q 2))),sqrt (q 2/q 1)]

theorem variance_pos {t : ℝ} (ht : t∈Ioo (0:ℝ) 1) : 0<varianceFraction t := by
  unfold varianceFraction
  have h : halfMean^2=2/π := sq_sqrt (by positivity)
  have h₀ : 0≤1-halfMean^2 := by rw [h]; exact sub_nonneg.mpr ((div_le_iff₀ pi_pos).2 (by linarith [pi_gt_three]))
  exact add_pos_of_nonneg_of_pos (mul_nonneg h₀ (sq_nonneg _)) (mul_pos ht.1 (sub_pos.mpr ht.2))

theorem total_pos {p : V} (hp : p∈domain) : 0<total p :=
  div_pos hp.1 (sqrt_pos.2 (variance_pos (w_mem hp.2)))

theorem chart_mem {p : V} (hp : p∈domain) : chart p∈domain :=
  ⟨mul_pos (w_mem hp.2).1 (total_pos hp),mul_pos (sub_pos.mpr (w_mem hp.2).2) (total_pos hp)⟩

theorem report_mem {q : V} (hq : q∈domain) : report q∈domain := by
  have hsum := add_pos hq.1 hq.2
  have ht : q 1/(q 1+q 2)∈Ioo (0:ℝ) 1 :=
    ⟨div_pos hq.1 hsum,(div_lt_one hsum).2 (by linarith [hq.2])⟩
  exact ⟨mul_pos hsum (sqrt_pos.2 (variance_pos ht)),sqrt_pos.2 (div_pos hq.2 hq.1)⟩

noncomputable def logDensity (x : ℝ) (p : V) := naturalLog x (chart p)
noncomputable def density (x : ℝ) (p : V) := naturalDensity x (chart p)

theorem density_pos (x : ℝ) (p : V) : 0<density x p := naturalDensity_pos _ _
theorem density_integral {p : V} (hp : p∈domain) : (∫ x,density x p)=1 := natural_integral (chart_mem hp)
theorem logDensity_continuous (p : V) : Continuous (fun x ↦ logDensity x p) := naturalLog_continuous _
theorem density_continuous (p : V) : Continuous (fun x ↦ density x p) := naturalDensity_continuous _

theorem chart_width {p : V} (hp : p∈domain) :
    chart p 1+chart p 2=total p := by
  change w (p 2)*total p+(1-w (p 2))*total p=total p
  ring

theorem chart_fraction {p : V} (hp : p∈domain) :
    chart p 1/(chart p 1+chart p 2)=w (p 2) := by
  rw [chart_width hp]
  exact mul_div_cancel_right₀ _ (total_pos hp).ne'

theorem report_chart {p : V} (hp : p∈domain) : report (chart p)=p := by
  have htot := total_pos hp
  have hw := w_mem hp.2
  ext i
  fin_cases i
  · change p 0-halfMean*(1-2*w (p 2))*total p+
      halfMean*((1-w (p 2))*total p-w (p 2)*total p)=p 0
    ring
  · change (chart p 1+chart p 2)*sqrt (varianceFraction (chart p 1/(chart p 1+chart p 2)))=p 1
    rw [chart_fraction hp,chart_width hp]
    unfold total
    exact div_mul_cancel₀ _ (sqrt_pos.2 (variance_pos hw)).ne'
  · change sqrt (((1-w (p 2))*total p)/(w (p 2)*total p))=p 2
    rw [mul_div_mul_right _ _ htot.ne']
    have he : (1-w (p 2))/w (p 2)=(p 2)^2 := by
      unfold w
      have h : (1+(p 2)^2)≠0 := by positivity
      field_simp [h]
      <;> ring
    rw [he,sqrt_sq hp.2.le]

theorem report_fraction {q : V} (hq : q∈domain) :
    w (report q 2)=q 1/(q 1+q 2) := by
  change (1+(sqrt (q 2/q 1))^2)⁻¹=_
  rw [sq_sqrt (div_nonneg hq.2.le hq.1.le)]
  field_simp [hq.1.ne',(add_pos hq.1 hq.2).ne']
  <;> ring

theorem report_total {q : V} (hq : q∈domain) :
    total (report q)=q 1+q 2 := by
  unfold total
  rw [report_fraction hq]
  change (q 1+q 2)*sqrt (varianceFraction (q 1/(q 1+q 2))) /
    sqrt (varianceFraction (q 1/(q 1+q 2)))=_
  have ht : q 1/(q 1+q 2)∈Ioo (0:ℝ) 1 :=
    ⟨div_pos hq.1 (add_pos hq.1 hq.2),(div_lt_one (add_pos hq.1 hq.2)).2 (by linarith [hq.2])⟩
  exact mul_div_cancel_right₀ _ (sqrt_pos.2 (variance_pos ht)).ne'

theorem chart_report {q : V} (hq : q∈domain) : chart (report q)=q := by
  ext i
  fin_cases i
  · change q 0+halfMean*(q 2-q 1)-halfMean*(1-2*w (report q 2))*total (report q)=q 0
    rw [report_fraction hq,report_total hq]
    field_simp [(add_pos hq.1 hq.2).ne']
    <;> ring
  · change w (report q 2)*total (report q)=q 1
    rw [report_fraction hq,report_total hq,div_mul_cancel₀ _ (add_pos hq.1 hq.2).ne']
  · change (1-w (report q 2))*total (report q)=q 2
    rw [report_fraction hq,report_total hq]
    field_simp [(add_pos hq.1 hq.2).ne']
    <;> ring

theorem chart_smooth : ContDiffOn ℝ 3 chart domain := by
  have h (i : Fin 3) : ContDiff ℝ 3 (fun p : V ↦ p i) :=
    (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i).contDiff
  have hw : ContDiff ℝ 3 w := by
    unfold w
    exact (contDiff_const.add (contDiff_id.pow 2)).inv (fun t ↦ by positivity)
  have hv : ContDiff ℝ 3 varianceFraction := by unfold varianceFraction; fun_prop
  have hW : ContDiff ℝ 3 (fun p : V ↦ w (p 2)) := hw.comp (h 2)
  have hV := hv.comp hW
  have hS : ContDiffOn ℝ 3 (fun p : V ↦ sqrt (varianceFraction (w (p 2)))) domain :=
    hV.contDiffOn.sqrt (fun p hp ↦ (variance_pos (w_mem hp.2)).ne')
  have hT : ContDiffOn ℝ 3 total domain :=
    (h 1).contDiffOn.div hS (fun p hp ↦ (sqrt_pos.2 (variance_pos (w_mem hp.2))).ne')
  apply (PiLp.continuousLinearEquiv 2 ℝ (fun _ : Fin 3 ↦ ℝ)).symm.contDiff.comp_contDiffOn
  apply contDiffOn_pi.mpr
  intro i
  fin_cases i
  · exact (h 0).contDiffOn.sub ((contDiffOn_const.mul (contDiffOn_const.sub (contDiffOn_const.mul hW.contDiffOn))).mul hT)
  · exact hW.contDiffOn.mul hT
  · exact (contDiffOn_const.sub hW.contDiffOn).mul hT

theorem report_smooth : ContDiffOn ℝ 3 report domain := by
  have h (i : Fin 3) : ContDiff ℝ 3 (fun p : V ↦ p i) :=
    (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i).contDiff
  have hs := (h 1).add (h 2)
  have hW : ContDiffOn ℝ 3 (fun q : V ↦ q 1/(q 1+q 2)) domain :=
    (h 1).contDiffOn.div hs.contDiffOn (fun q hq ↦ (add_pos hq.1 hq.2).ne')
  have hv : ContDiff ℝ 3 varianceFraction := by unfold varianceFraction; fun_prop
  have hV := hv.comp_contDiffOn hW
  have hS : ContDiffOn ℝ 3 (fun p : V ↦ sqrt (varianceFraction (p 1/(p 1+p 2)))) domain :=
    hV.sqrt (fun p hp ↦ (variance_pos ⟨div_pos hp.1 (add_pos hp.1 hp.2),
      (div_lt_one (add_pos hp.1 hp.2)).2 (by linarith [hp.2])⟩).ne')
  apply (PiLp.continuousLinearEquiv 2 ℝ (fun _ : Fin 3 ↦ ℝ)).symm.contDiff.comp_contDiffOn
  apply contDiffOn_pi.mpr
  intro i
  fin_cases i
  · exact (h 0).contDiffOn.add (contDiffOn_const.mul ((h 2).sub (h 1)).contDiffOn)
  · exact hs.contDiffOn.mul hS
  · exact ((h 2).contDiffOn.div ((h 1).contDiffOn (s:=domain)) (fun q hq ↦ hq.1.ne')).sqrt
      (fun q hq ↦ (div_pos hq.2 hq.1).ne')

noncomputable def project (p : V) : V :=
  WithLp.toLp 2 ![chart p 0,log (chart p 1+chart p 2),0]

theorem project_continuousOn : ContinuousOn project domain := by
  have hc := chart_smooth.continuousOn
  have h (i : Fin 3) : ContinuousOn (fun p : V ↦ chart p i) domain :=
    (PiLp.continuous_apply 2 _ i).comp_continuousOn hc
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp_continuousOn
  apply continuousOn_pi.mpr
  intro i
  fin_cases i
  · exact h 0
  · exact ((h 1).add (h 2)).log (fun p hp ↦ (add_pos (chart_mem hp).1 (chart_mem hp).2).ne')
  · exact continuousOn_const

theorem log_upper {p : V} (hp : p∈domain) (x : ℝ) :
    logDensity x p≤log halfMean-(project p) 1-((x-(project p) 0)*exp (-(project p) 1))^2/2 := by
  let q := chart p
  have hq := chart_mem hp
  have hwidth := add_pos hq.1 hq.2
  have hside : 0<(if x<q 0 then q 1 else q 2) ∧
      (if x<q 0 then q 1 else q 2)≤q 1+q 2 := by split <;> constructor <;> linarith [hq.1,hq.2]
  change naturalLog x q≤log halfMean-log (q 1+q 2)-((x-q 0)*exp (-log (q 1+q 2)))^2/2
  rw [naturalLog_eq,log_div half_pos.ne' hwidth.ne',exp_neg,exp_log hwidth]
  have h := div_le_div_of_nonneg_left (sq_nonneg (x-q 0))
    (mul_pos (by norm_num) (sq_pos_of_pos hside.1) : 0<2*(if x<q 0 then q 1 else q 2)^2)
    (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hside.1.le hside.2 2) (by norm_num : (0:ℝ)≤2))
  have he : ((x-q 0)*(q 1+q 2)⁻¹)^2/2=(x-q 0)^2/(2*(q 1+q 2)^2) := by field_simp [hwidth.ne'] <;> ring
  rw [he]
  linarith only [h]

theorem nuisance_upper {p : V} (hp : p∈domain) (x : ℝ) :
    logDensity x p≤log halfMean-(project p) 1-StudentSmallDf.tailPenalty x (project p) := by
  have h := log_upper hp x
  have hu := log_le_sub_one_of_pos (show 0<1+((x-(project p) 0)*exp (-(project p) 1))^2/2 by positivity)
  unfold StudentSmallDf.tailPenalty
  linarith

theorem compact_density_envelope {K : Set V} (hK : IsCompact K) (hKD : K⊆domain) :
    ∃ C a : ℝ,0<C ∧ 0<a ∧ ∀ x q,q∈K → density x q≤C*exp (-a*|x|) := by
  obtain ⟨R₀,hR₀⟩ := (hK.image_of_continuousOn (project_continuousOn.mono hKD)).isBounded.exists_norm_le
  let R := |R₀|
  let a := exp (-R)
  let C := exp (R+log halfMean+1/2+exp R*R)
  refine ⟨C,a,exp_pos _,exp_pos _,fun x q hq ↦ ?_⟩
  have hn := (hR₀ (project q) (mem_image_of_mem _ hq)).trans (le_abs_self R₀)
  have h0 := (PiLp.norm_apply_le (project q) 0).trans hn
  have h1 := (PiLp.norm_apply_le (project q) 1).trans hn
  rw [Real.norm_eq_abs] at h0 h1
  have hlo := exp_le_exp.mpr (show -R≤ -(project q) 1 by linarith [(abs_le.mp h1).2])
  have hhi := exp_le_exp.mpr (show -(project q) 1≤ R by linarith [(abs_le.mp h1).1])
  have hdiff : exp (-R)*|x| - exp R*R ≤ |x-(project q) 0| * exp (-(project q) 1) := by
    have h := abs_sub_abs_le_abs_sub x ((project q) 0)
    have h' := mul_le_mul_of_nonneg_right h (exp_pos (-(project q) 1)).le
    have hh := mul_le_mul_of_nonneg_left hlo (abs_nonneg x)
    have hh' := mul_le_mul h0 hhi (exp_pos _).le (abs_nonneg R₀)
    nlinarith only [h',hh,hh']
  have h := log_upper (hKD hq) x
  let z := (x-(project q) 0)*exp (-(project q) 1)
  have hz : |z|≤z^2/2+1/2 := by nlinarith [sq_nonneg (|z|-1),sq_abs z]
  rw [show |z|=|x-(project q) 0| * exp (-(project q) 1) by unfold z; rw [abs_mul,abs_of_pos (exp_pos _)] ] at hz
  change exp (logDensity x q)≤_
  unfold C a
  rw [← exp_add,exp_le_exp]
  change logDensity x q≤_
  nlinarith only [h,hz,hdiff,(abs_le.mp h1).1]

noncomputable def law (p : V) : Measure ℝ := volume.withDensity (fun x ↦ ENNReal.ofReal (density x p))

theorem density_integrable {p : V} (hp : p∈domain) : Integrable (fun x ↦ density x p) :=
  Integrable.of_integral_ne_zero ((density_integral hp).trans_ne one_ne_zero)

theorem probability {p : V} (hp : p∈domain) : IsProbabilityMeasure (law p) := by
  constructor
  rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal (density_integrable hp)
      (ae_of_all _ fun x ↦ (density_pos x p).le),density_integral hp,ENNReal.ofReal_one]

theorem law_null_iff (p : V) (S : Set ℝ) : law p S=0 ↔ volume S=0 := by
  rw [law,withDensity_apply_eq_zero (density_continuous p).measurable.ennreal_ofReal]
  have he : {x | ENNReal.ofReal (density x p)≠0}=univ := by
    ext x
    simp [density_pos x p]
  rw [he,univ_inter]

theorem integrable_law_iff (p : V) (f : ℝ → ℝ) :
    Integrable f (law p) ↔ Integrable (fun x ↦ density x p*f x) := by
  rw [law,integrable_withDensity_iff_integrable_smul' (density_continuous p).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_pos _ p).le,smul_eq_mul]

theorem density_exp_upper {p : V} (hp : p∈domain) :
    ∃ C a : ℝ,0<C ∧ 0<a ∧ ∀ x,density x p≤C*exp (-a*|x|) := by
  obtain ⟨C,a,hC,ha,hD⟩ := compact_density_envelope (K:={p}) isCompact_singleton
    (singleton_subset_iff.mpr hp)
  exact ⟨C,a,hC,ha,fun x ↦ hD x p (mem_singleton p)⟩

theorem weight_integrable {p : V} (hp : p∈domain) (k : ℕ) :
    Integrable (fun x : ℝ ↦ (1+|x|)^k) (law p) := by
  obtain ⟨C,a,hC,ha,hD⟩ := density_exp_upper hp
  rw [integrable_law_iff]
  apply ((Asymptotics.Burr.integrable_tail_pow k ha).const_mul C).mono'
    ((density_continuous p).mul ((continuous_const.add continuous_abs).pow k)).aestronglyMeasurable
  filter_upwards [] with x
  change ‖density x p*(1+|x|)^k‖≤C*((1+|x|)^k*exp (-a*|x|))
  rw [Real.norm_of_nonneg (mul_nonneg (density_pos x p).le (by positivity))]
  calc
    _ ≤ (C*exp (-a*|x|))*(1+|x|)^k := mul_le_mul_of_nonneg_right (hD x) (by positivity)
    _ = _ := by ring


theorem cross_log_integrable {p q : V} (hp : p∈domain) (hq : q∈domain) :
    Integrable (fun x ↦ logDensity x q) (law p) := by
  letI := probability hp
  let t := chart q
  have ht := chart_mem hq
  let C := |log (halfMean/(t 1+t 2))|+(1+|t 0|)^2*((2*(t 1)^2)⁻¹+(2*(t 2)^2)⁻¹)
  apply ((weight_integrable hp 2).const_mul C).mono' (logDensity_continuous q).aestronglyMeasurable
  filter_upwards [] with x
  change |naturalLog x t|≤C*(1+|x|)^2
  have hres : |x-t 0|≤(1+|t 0|)*(1+|x|) := by
    have h:=abs_sub x (t 0)
    nlinarith [abs_nonneg x,abs_nonneg (t 0),mul_nonneg (abs_nonneg x) (abs_nonneg (t 0))]
  have hsq := pow_le_pow_left₀ (abs_nonneg _) hres 2
  rw [sq_abs,mul_pow] at hsq
  have hW : 1≤(1+|x|)^2 := by nlinarith [abs_nonneg x]
  rw [naturalLog_eq]
  refine (abs_sub _ _).trans ?_
  have hi : 0≤(x-t 0)^2/(2*(if x<t 0 then t 1 else t 2)^2) := by positivity
  rw [abs_of_nonneg hi]
  unfold C
  by_cases hx : x<t 0
  · rw [if_pos hx]
    simp only [div_eq_mul_inv]
    have h := mul_le_mul_of_nonneg_right hsq (show 0≤(2*(t 1)^2)⁻¹ by positivity)
    nlinarith only [h,mul_le_mul_of_nonneg_left hW (abs_nonneg (log (halfMean*(t 1+t 2)⁻¹))),
      show 0≤(1+|t 0|)^2*((2*(t 2)^2)⁻¹)*(1+|x|)^2 by positivity]
  · rw [if_neg hx]
    simp only [div_eq_mul_inv]
    have h := mul_le_mul_of_nonneg_right hsq (show 0≤(2*(t 2)^2)⁻¹ by positivity)
    nlinarith only [h,mul_le_mul_of_nonneg_left hW (abs_nonneg (log (halfMean*(t 1+t 2)⁻¹))),
      show 0≤(1+|t 0|)^2*((2*(t 1)^2)⁻¹)*(1+|x|)^2 by positivity]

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


end Asymptotics.TwoPieceNormalRegular
