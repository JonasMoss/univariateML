module

public import Asymptotics.Families.ParetoClanEdge
public import Asymptotics.Families.ParetoClanThresholdScore
public import Asymptotics.Families.NSBetaEdge
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal NNReal

namespace Asymptotics.ParetoClanEdgeScore

open ParetoClanThreshold
local notation "V" => GB2.Parameter

/-- The first Bartlett identity needs only alpha>1, not a square
integrable threshold score. -/
theorem score_integrable {p : V} (hp : p∈GB2.domain) (ha : 1<p 0*p 1) :
    Integrable (fun y ↦ score y p) (GB2.law p) := by
  let C := 1+p 0*(p 1+p 2)
  have hi := (exp_integrable hp (t:= -1) (by linarith)
    (by have := mul_pos hp.1 hp.2.2.1; linarith)).const_mul C
  apply hi.mono' (score_continuous p).aestronglyMeasurable
  filter_upwards [] with y
  rw [Real.norm_eq_abs,score,abs_mul,abs_of_pos (exp_pos _)]
  simpa [C] using mul_le_mul_of_nonneg_right (coefficient_bound hp y) (exp_pos (-y)).le

theorem score_centered {p : V} (hp : p∈GB2.domain) (ha : 1<p 0*p 1) :
    (∫ y,score y p ∂GB2.law p)=0 := by
  have hder (y : ℝ) : HasDerivAt (weightedDensity p (-1))
      (-(exp (GB2.logDensity y p)*score y p)) y := by
    convert weightedDensity_deriv p (-1) y using 1
    unfold weightedDensity score
    rw [exp_add]
    ring
  have hi := ((integrable_density_mul p _).mp (score_integrable hp ha)).neg
  have hbot := weightedDensity_bot hp (t:= -1) (by linarith)
  have htop := weightedDensity_top hp (t:= -1) (by
    have h := mul_pos hp.1 hp.2.2.1
    linarith)
  have he := integral_of_hasDerivAt_of_tendsto hder hi hbot htop
  rw [integral_neg,sub_self,neg_eq_zero] at he
  rw [integral_density_mul]
  exact he

noncomputable def residual (p : V) (y : ℝ) :=
  p 0*(p 1+p 2)*sigmoid (p 0*(y-log (p 3)))*exp (-y)

theorem residual_continuous (p : V) : Continuous (residual p) := by
  unfold residual
  fun_prop

theorem score_decompose (p : V) (y : ℝ) :
    -score y p = (p 0*p 1-1)*exp (-y)-residual p y := by
  unfold score GB2.obsDerivative residual
  ring

theorem sigmoid_le_exp' (z : ℝ) : sigmoid z≤exp z := by
  have he : sigmoid z=exp z/(1+exp z) := by
    rw [sigmoid_def,exp_neg]
    field_simp [exp_ne_zero]
    ring
  rw [he]
  exact div_le_self (exp_pos _).le (by linarith [exp_pos z])

theorem residual_memLp {p : V} (hp : p∈GB2.domain) (hα : 0<p 0*p 1+2*p 0-2) :
    MemLp (residual p) 2 (GB2.law p) := by
  let := GB2.law_isProbabilityMeasure hp
  let C : ℝ := p 0*(p 1+p 2)
  let A : ℝ := C*exp (-(p 0*log (p 3)))
  let t : ℝ := min (2*p 0-2) 0
  have hC : 0<C := mul_pos hp.1 (add_pos hp.2.1 hp.2.2.1)
  have hA : 0<A := mul_pos hC (exp_pos _)
  have ht : -p 0*p 1<t := by
    dsimp [t]
    exact lt_min (by linarith) (by nlinarith [mul_pos hp.1 hp.2.1])
  have ht' : t<p 0*p 2 := (min_le_right _ _).trans_lt (mul_pos hp.1 hp.2.2.1)
  have hi := ((exp_integrable hp ht ht').const_mul (A^2)).add (integrable_const (C^2))
  apply (memLp_two_iff_integrable_sq (residual_continuous p).aestronglyMeasurable).mpr
  apply hi.mono' ((residual_continuous p).pow 2).aestronglyMeasurable
  filter_upwards [] with y
  change ‖(residual p y)^2‖ ≤ A^2*exp (t*y)+C^2
  rw [Real.norm_of_nonneg (sq_nonneg _)]
  have hnon : 0≤residual p y := mul_nonneg
    (mul_nonneg hC.le (sigmoid_pos _).le) (exp_pos _).le
  by_cases hy : y≤0
  · have h : residual p y≤A*exp ((p 0-1)*y) := by
      unfold residual
      calc
        _ ≤ C*exp (p 0*(y-log (p 3)))*exp (-y) :=
          mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left (sigmoid_le_exp' _) hC.le) (exp_pos _).le
        _ = _ := by
          change C*exp (p 0*(y-log (p 3)))*exp (-y)=C*exp (-(p 0*log (p 3)))*exp ((p 0-1)*y)
          calc
            _ = C*exp (p 0*(y-log (p 3))-y) := by rw [Real.exp_sub,Real.exp_neg]; ring
            _ = C*exp (-(p 0*log (p 3))+(p 0-1)*y) := by congr 2; ring
            _ = _ := by rw [exp_add]; ring
    have hsq := pow_le_pow_left₀ hnon h 2
    rw [mul_pow,← exp_nat_mul] at hsq
    have hpow : exp ((2:ℕ)*((p 0-1)*y))≤exp (t*y) := by
      apply exp_le_exp.mpr
      change (2:ℝ)*((p 0-1)*y)≤t*y
      have h' := mul_le_mul_of_nonpos_right (min_le_left (2*p 0-2) 0) hy
      dsimp [t]
      linarith
    exact hsq.trans ((mul_le_mul_of_nonneg_left hpow (sq_nonneg _)).trans
      (le_add_of_nonneg_right (sq_nonneg C)))
  · have h : residual p y≤C := by
      have he : exp (-y)≤1 := exp_le_one_iff.mpr (by linarith)
      unfold residual
      calc
        _ ≤ C*1*1 := mul_le_mul (mul_le_mul_of_nonneg_left (sigmoid_lt_one _).le hC.le)
          he (exp_pos _).le (by positivity)
        _ = C := by ring
    exact (pow_le_pow_left₀ hnon h 2).trans
      (le_add_of_nonneg_left (mul_nonneg (sq_nonneg _) (exp_pos _).le))

noncomputable def distanceLaw (p : V) :=
  ParetoClanMoving.law 0 (p 3) (p 0) (p 1) (p 2)

theorem distanceLaw_map (p : V) : distanceLaw p=(GB2.law p).map exp := by
  rw [distanceLaw,ParetoClanMoving.law_eq_map]
  simp [GB2.law,zero_add]

noncomputable def distanceResidual (p : V) (d : ℝ) := residual p (log d)

noncomputable def outwardScore (p : V) (d : ℝ) := -score (log d) p

theorem outwardScore_deriv (p : V) {d : ℝ} (hd : 0<d) :
    HasDerivAt (fun v ↦ log (ParetoClanMoving.density (-v) (p 3) (p 0) (p 1) (p 2) d))
      (outwardScore p d) 0 := by
  have ht := (hasDerivAt_id (0:ℝ)).const_add d
  have hlog := ht.log (by simpa using hd.ne')
  have hd' := (GB2.hasDerivAt_observation (log (d+id (0:ℝ))) p).comp 0 hlog
  have h := hd'.sub hlog
  have he : (fun v ↦ GB2.logDensity (log (d+v)) p-log (d+v)) =ᶠ[𝓝 0]
      (fun v ↦ log (ParetoClanMoving.density (-v) (p 3) (p 0) (p 1) (p 2) d)) := by
    filter_upwards [Ioi_mem_nhds (show -d<0 by linarith)] with v hv
    have hh : -v<d := by linarith [show -d<v from hv]
    rw [ParetoClanMoving.density,ite_eq_left hh,log_exp,sub_neg_eq_add]
    rfl
  refine (h.congr_of_eventuallyEq he.symm).congr_deriv ?_
  simp only [outwardScore,score,id_eq,exp_neg,exp_log hd]
  ring

theorem distanceResidual_memLp {p : V} (hp : p∈GB2.domain) (ha : 0<p 0*p 1+2*p 0-2) :
    MemLp (distanceResidual p) 2 (distanceLaw p) := by
  rw [distanceLaw_map]
  unfold distanceResidual
  change MemLp (residual p ∘ log) 2 ((GB2.law p).map exp)
  rw [memLp_map_measure_iff
    ((residual_continuous p).measurable.comp measurable_log).aestronglyMeasurable
    measurable_exp.aemeasurable]
  simpa [Function.comp_def,distanceResidual,Real.log_exp] using residual_memLp hp ha

theorem outwardScore_centered {p : V} (hp : p∈GB2.domain) (ha : 1<p 0*p 1) :
    ∫ d,outwardScore p d ∂distanceLaw p=0 := by
  rw [distanceLaw_map]
  unfold outwardScore
  change (∫ d, ((-(fun y ↦ score y p)) ∘ log) d ∂(GB2.law p).map exp)=0
  rw [integral_map measurable_exp.aemeasurable
    ((score_continuous p).neg.measurable.comp measurable_log).aestronglyMeasurable]
  change (∫ y, -score (log (exp y)) p ∂GB2.law p)=0
  simp only [Real.log_exp,integral_neg,score_centered hp ha,neg_zero]

theorem outwardScore_decompose (p : V) {d : ℝ} (hd : 0<d) :
    outwardScore p d = (p 0*p 1-1)*d⁻¹-distanceResidual p d := by
  unfold outwardScore distanceResidual
  rw [score_decompose,exp_neg,exp_log hd]

theorem residual_mean {p : V} (hp : p∈GB2.domain) (ha : 1<p 0*p 1)
    (ha2 : 0<p 0*p 1+2*p 0-2) :
    ∫ d,distanceResidual p d ∂distanceLaw p =
      (p 0*p 1-1)*(∫ d,d⁻¹ ∂distanceLaw p) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3) hp.1 hp.2.1 hp.2.2.1
  have hl := ParetoClanEdge.edge_law hp.2.2.2 hp.1 hp.2.1 hp.2.2.1
  have hpos : ∀ᵐ d ∂distanceLaw p,0<d := hl.distance_pos
  have hi : Integrable (fun d : ℝ ↦ d⁻¹) (distanceLaw p) := by
    rw [distanceLaw_map,integrable_map_measure measurable_inv.aestronglyMeasurable measurable_exp.aemeasurable]
    simpa [Function.comp_def,exp_neg] using
      (exp_integrable hp (t:= -1) (by linarith) (by linarith [mul_pos hp.1 hp.2.2.1]))
  have h := outwardScore_centered hp ha
  have he : outwardScore p =ᵐ[distanceLaw p] fun d ↦
      (p 0*p 1-1)*d⁻¹-distanceResidual p d := hpos.mono fun d hd ↦ outwardScore_decompose p hd
  rw [integral_congr_ae he,integral_sub (hi.const_mul _) ((distanceResidual_memLp hp ha2).integrable one_le_two),
    integral_const_mul,sub_eq_zero] at h
  exact h.symm

theorem critical_truth_score {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2)
    (sample : IIDSample P (distanceLaw p)) :
    TendstoInDistribution (fun n w ↦ (∑ i ∈ Finset.range n,outwardScore p (sample.obs i w))/
      Endpoint.criticalRate n) atTop id (fun _ ↦ P)
      (gaussianReal 0 (ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2)/2).toNNReal) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3)
    hp.1 hp.2.1 hp.2.2.1
  let c := ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2)/2
  have hα : p 1*p 0=2 := by rw [mul_comm,ha]
  have he : Edge.EdgeLaw (distanceLaw p) c 2 := by
    have he := ParetoClanEdge.edge_law hp.2.2.2 hp.1 hp.2.1 hp.2.2.1
    rwa [hα] at he
  have hd : Edge.EdgeDensity (distanceLaw p) c 2
      (ParetoClanMoving.density 0 (p 3) (p 0) (p 1) (p 2)) := by
    have he := ParetoClanEdge.edge_density (q:=p 2) hp.2.2.2 hp.1 hp.2.1
    rwa [hα] at he
  have h := Edge.Gaussian.critical_truth_clt he hd sample
  have hr : 0<p 0*p 1+2*p 0-2 := by rw [ha]; linarith [hp.1]
  have hR : TendstoInMeasure P (fun n w ↦ (∑ i ∈ Finset.range n, (distanceResidual p (sample.obs i w)-
      ∫ x,distanceResidual p x ∂distanceLaw p))/Endpoint.criticalRate n) atTop (fun _ ↦ 0) :=
    SupportEdge.centered_l2_negligible sample
    ((residual_continuous p).measurable.comp measurable_log) (distanceResidual_memLp hp hr)
    NSBetaEdge.critical_negligible
  have hR' : TendstoInMeasure P (fun n w ↦ -((∑ i ∈ Finset.range n, (distanceResidual p (sample.obs i w)-
      ∫ x,distanceResidual p x ∂distanceLaw p))/Endpoint.criticalRate n)) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm] at hR ⊢
    simpa only [sub_zero,norm_neg] using hR
  have hmean := residual_mean hp (by rw [ha]; norm_num) hr
  rw [ha] at hmean
  simp only [show (2:ℝ)-1=1 by norm_num,one_mul] at hmean
  have hpos : ∀ᵐ w ∂P, ∀ i, 0<sample.obs i w := ae_all_iff.mpr fun i ↦
    ((sample.law i).ae_iff (by fun_prop : Measurable (fun d : ℝ ↦ 0<d))).mpr he.distance_pos
  apply limit_of_sub_tendstoInMeasure h
  · intro n
    have hm (i : ℕ) : AEMeasurable (fun w ↦ outwardScore p (sample.obs i w)) P :=
      ((score_continuous p).neg.measurable.comp measurable_log).comp_aemeasurable (sample.law i).aemeasurable
    exact (Finset.aemeasurable_fun_sum _ (fun i _ ↦ hm i)).div_const _
  · apply TendstoInMeasure.congr' _ EventuallyEq.rfl hR'
    filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
    filter_upwards [hpos] with w hw
    symm
    change (∑ i ∈ Finset.range n,outwardScore p (sample.obs i w))/Endpoint.criticalRate n-
      Edge.score (distanceLaw p) 2 (Endpoint.criticalRate n) n (fun i ↦ sample.obs i w) 0 =
        -((∑ i ∈ Finset.range n, (distanceResidual p (sample.obs i w)-
          ∫ x,distanceResidual p x ∂distanceLaw p))/Endpoint.criticalRate n)
    simp_rw [outwardScore_decompose p (hw _),ha,show (2:ℝ)-1=1 by norm_num,one_mul]
    unfold Edge.score
    simp only [show (2:ℝ)-1=1 by norm_num,one_mul,add_zero]
    rw [hmean,Finset.sum_sub_distrib,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
    simp_rw [mul_inv,← Finset.mul_sum]
    ring

noncomputable def edgePower (p : V) : ℝ := min (p 0) 1

noncomputable def residualDerivative (p : V) (d : ℝ) :=
  p 0*(p 1+p 2)*sigmoid (p 0*(log d-log (p 3)))*
    (p 0*(1-sigmoid (p 0*(log d-log (p 3))))-1)*d⁻¹^2

theorem distanceResidual_deriv (p : V) {d : ℝ} (hd : 0<d) :
    HasDerivAt (distanceResidual p) (residualDerivative p d) d := by
  have hlog := Real.hasDerivAt_log hd.ne'
  have hz := (hlog.sub_const (log (p 3))).const_mul (p 0)
  have hu := (hasDerivAt_sigmoid (p 0*(log d-log (p 3)))).comp d hz
  have he := hlog.neg.exp
  have H := ((hu.const_mul (p 0*(p 1+p 2))).mul he)
  convert H using 1
  · rfl
  · unfold residualDerivative
    simp only [Pi.neg_apply,Function.comp_apply,Real.exp_neg,Real.exp_log hd]
    ring

theorem edgePower_pos {p : V} (hp : p∈GB2.domain) :
    0<edgePower p ∧ edgePower p≤1 ∧ edgePower p≤p 0 :=
  ⟨lt_min hp.1 one_pos,min_le_right _ _,min_le_left _ _⟩

theorem sigmoid_gap_bound {p : V} (hp : p∈GB2.domain) {d : ℝ} (hd : 0<d) :
    sigmoid (p 0*(log d-log (p 3)))≤
      (1+exp (-(p 0*log (p 3))))*d^(edgePower p) := by
  have hb := edgePower_pos hp
  by_cases h : d≤1
  · have he : exp (p 0*(log d-log (p 3)))=exp (-(p 0*log (p 3)))*d^(p 0) := by
      rw [Real.rpow_def_of_pos hd,← exp_add]
      congr 1
      ring
    have hpow : d^(p 0)≤d^(edgePower p) :=
      Real.rpow_le_rpow_of_exponent_ge hd h hb.2.2
    calc
      _ ≤ exp (p 0*(log d-log (p 3))) := sigmoid_le_exp' _
      _ = _ := he
      _ ≤ _ := by
        apply le_trans (mul_le_mul_of_nonneg_left hpow (exp_pos _).le)
        exact mul_le_mul_of_nonneg_right (by linarith) (Real.rpow_nonneg hd.le _)
  · have hpow : 1≤d^(edgePower p) := Real.one_le_rpow (le_of_not_ge h) hb.1.le
    exact (sigmoid_lt_one _).le.trans (by
      have hc : 1≤1+exp (-(p 0*log (p 3))) := by linarith [exp_pos (-(p 0*log (p 3)))]
      exact (le_mul_of_one_le_left (by positivity) hc).trans' hpow)

noncomputable def derivativeBound (p : V) :=
  p 0*(p 1+p 2)*(p 0+1)*(1+exp (-(p 0*log (p 3))))

theorem derivativeBound_pos {p : V} (hp : p∈GB2.domain) :
    0<derivativeBound p := by
  unfold derivativeBound
  exact mul_pos (mul_pos (mul_pos hp.1 (add_pos hp.2.1 hp.2.2.1))
    (by linarith [hp.1])) (by positivity)

theorem residualDerivative_bound {p : V} (hp : p∈GB2.domain) {d : ℝ} (hd : 0<d) :
    |residualDerivative p d|≤derivativeBound p*d^(edgePower p-2) := by
  let u := sigmoid (p 0*(log d-log (p 3)))
  let C := p 0*(p 1+p 2)
  have hu : 0<u := sigmoid_pos _
  have hu' : u≤1 := (sigmoid_lt_one _).le
  have hc : 0<C := mul_pos hp.1 (add_pos hp.2.1 hp.2.2.1)
  have hb : |p 0*(1-u)-1|≤p 0+1 := by
    apply abs_le.mpr
    have h1 := mul_nonneg hp.1.le (sub_nonneg.mpr hu')
    have h2 := mul_le_mul_of_nonneg_left (show 1-u≤1 by linarith) hp.1.le
    constructor <;> linarith [h1,h2]
  change |C*u*(p 0*(1-u)-1)*d⁻¹^2|≤_
  simp only [abs_mul,abs_of_pos hc,abs_of_pos hu,abs_of_nonneg (sq_nonneg (d⁻¹))]
  calc
    _ ≤ C*u*(p 0+1)*d⁻¹^2 :=
      mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hb (mul_pos hc hu).le) (sq_nonneg _)
    _ ≤ C*((1+exp (-(p 0*log (p 3))))*d^(edgePower p))*(p 0+1)*d⁻¹^2 :=
      mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_right
        (mul_le_mul_of_nonneg_left (sigmoid_gap_bound hp hd) hc.le) (by linarith [hp.1])) (sq_nonneg _)
    _ = _ := by
      unfold derivativeBound
      rw [Real.rpow_sub hd,Real.rpow_two,div_eq_mul_inv,inv_pow]
      ring

theorem derivative_majorant_integrable {p : V} (hp : p∈GB2.domain)
    (ha : 0<p 0*p 1+edgePower p-2) :
    Integrable (fun d : ℝ ↦ d^(edgePower p-2)) (distanceLaw p) := by
  rw [distanceLaw_map,integrable_map_measure
    (show Measurable (fun d : ℝ ↦ d^(edgePower p-2)) from by fun_prop).aestronglyMeasurable measurable_exp.aemeasurable]
  have h := exp_integrable hp (t:=edgePower p-2) (by linarith)
    (by have hb := (edgePower_pos hp).2.1; linarith [mul_pos hp.1 hp.2.2.1])
  simpa [Function.comp_def,Real.rpow_def_of_pos (exp_pos _),Real.log_exp,mul_comm] using h

noncomputable def shiftBound (p : V) :=
  derivativeBound p*(2:ℝ)^(2-edgePower p)

theorem shiftBound_pos {p : V} (hp : p∈GB2.domain) : 0<shiftBound p :=
  mul_pos (derivativeBound_pos hp) (Real.rpow_pos_of_pos (by norm_num) _)

theorem derivative_shift_bound {p : V} (hp : p∈GB2.domain) {d u : ℝ}
    (hd : 0<d) (hu : |u|≤d/2) :
    |residualDerivative p (d+u)|≤shiftBound p*d^(edgePower p-2) := by
  have hl : d/2≤d+u := by linarith [neg_abs_le u]
  have hd' : 0<d+u := by linarith
  apply (residualDerivative_bound hp hd').trans
  have hpow : (d+u)^(edgePower p-2)≤(d/2)^(edgePower p-2) :=
    Real.rpow_le_rpow_of_nonpos (by linarith) hl (by linarith [(edgePower_pos hp).2.1])
  apply (mul_le_mul_of_nonneg_left hpow (derivativeBound_pos hp).le).trans_eq
  unfold shiftBound
  rw [Real.div_rpow hd.le (by norm_num : (0:ℝ)≤2),div_eq_mul_inv,
    ← Real.rpow_neg (by norm_num : (0:ℝ)≤2),neg_sub]
  ring

theorem residual_shift_bound {p : V} (hp : p∈GB2.domain) {d u : ℝ}
    (hd : 0<d) (hu : |u|≤d/2) :
    |distanceResidual p (d+u)-distanceResidual p d|≤
      shiftBound p*d^(edgePower p-2)*|u| := by
  have hD : ∀ x∈Icc (d/2) (3*d/2), DifferentiableAt ℝ (distanceResidual p) x := by
    intro x hx
    exact (distanceResidual_deriv p (by linarith [hx.1])).differentiableAt
  have hB : ∀ x∈Icc (d/2) (3*d/2), ‖deriv (distanceResidual p) x‖≤
      shiftBound p*d^(edgePower p-2) := by
    intro x hx
    rw [(distanceResidual_deriv p (by linarith [hx.1])).deriv,Real.norm_eq_abs]
    have ha : |x-d|≤d/2 := abs_le.mpr ⟨by linarith [hx.1],by linarith [hx.2]⟩
    simpa only [show d+(x-d)=x by ring] using derivative_shift_bound hp hd ha
  have h := Convex.norm_image_sub_le_of_norm_deriv_le hD hB (convex_Icc _ _)
    (show d∈Icc (d/2) (3*d/2) from ⟨by linarith,by linarith⟩)
    (show d+u∈Icc (d/2) (3*d/2) from ⟨by linarith [neg_abs_le u],by linarith [le_abs_self u]⟩)
  simpa only [Real.norm_eq_abs,add_sub_cancel_left] using h

theorem critical_shifted_residual {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2)
    (sample : IIDSample P (distanceLaw p)) (v : ℝ) :
    TendstoInMeasure P (fun n w ↦ (∑ i ∈ Finset.range n,
      (distanceResidual p (sample.obs i w+v/Endpoint.criticalRate n)-
        distanceResidual p (sample.obs i w)))/Endpoint.criticalRate n) atTop (fun _ ↦ 0) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3)
    hp.1 hp.2.1 hp.2.2.1
  let r := Endpoint.criticalRate
  let K := 2*|v|+1
  have hK : 0<K := by dsimp [K]; positivity
  have he : Edge.EdgeLaw (distanceLaw p)
      (ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2)/2) 2 := by
    have h := ParetoClanEdge.edge_law hp.2.2.2 hp.1 hp.2.1 hp.2.2.1
    rwa [mul_comm (p 1) (p 0),ha] at h
  have hclear := Edge.Gaussian.critical_clearance he sample K hK
  let g (d : ℝ) := d^(edgePower p-2)
  have hg : Measurable g := by unfold g; fun_prop
  have hi : Integrable g (distanceLaw p) :=
    derivative_majorant_integrable hp (by rw [ha]; linarith [(edgePower_pos hp).1])
  let B (n : ℕ) (w : Ω) := shiftBound p*|v| *((n:ℝ)/(r n)^2)*empiricalMean sample g n w
  have hB : TendstoInMeasure P B atTop (fun _ ↦ 0) := by
    apply tendstoInMeasure_of_tendsto_ae
    · intro n
      have hm (i : ℕ) : AEMeasurable (fun w ↦ g (sample.obs i w)) P :=
        hg.comp_aemeasurable (sample.law i).aemeasurable
      unfold B empiricalMean
      exact (((Finset.aemeasurable_fun_sum _ (fun i _ ↦ hm i)).const_mul _).const_mul _).aestronglyMeasurable
    · filter_upwards [sample.empiricalMean_tendsto_ae hg hi] with w hw
      have h := ((NSBetaEdge.critical_negligible).const_mul (shiftBound p * |v|)).mul hw
      simpa only [B,mul_zero,zero_mul] using h
  rw [tendstoInMeasure_iff_measureReal_norm]
  intro ε hε
  let E (n : ℕ) := {w | ε≤‖B n w‖}
  let F (n : ℕ) := {w | ∃ i : Fin n,sample.obs i w≤K/r n}
  have hE : Tendsto (fun n ↦ P.real (E n)) atTop (𝓝 0) := by
    simpa only [E,sub_zero] using (tendstoInMeasure_iff_measureReal_norm.mp hB ε hε)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using hE.add hclear)
  · exact Eventually.of_forall fun _ ↦ measureReal_nonneg
  · filter_upwards [Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop 0),
      eventually_gt_atTop (0:ℕ)] with n hr hn
    apply le_trans (measureReal_mono (show {w | ε≤‖(∑ i ∈ Finset.range n,
        (distanceResidual p (sample.obs i w+v/r n)-distanceResidual p (sample.obs i w)))/r n-0‖}
        ⊆ E n ∪ F n from ?_)) (measureReal_union_le _ _)
    intro w hw
    by_contra hbad
    have hF (i : ℕ) (hi : i ∈ Finset.range n) : K/r n<sample.obs i w :=
      lt_of_not_ge fun h ↦ hbad (Or.inr ⟨⟨i,Finset.mem_range.mp hi⟩,h⟩)
    have hD (i : ℕ) (hi : i ∈ Finset.range n) : 0<sample.obs i w :=
      (div_pos hK hr).trans (hF i hi)
    have hb (i : ℕ) (hi : i ∈ Finset.range n) : |v/r n|≤sample.obs i w/2 := by
      rw [abs_div,abs_of_pos hr]
      have h := (div_lt_iff₀ hr).mp (hF i hi)
      apply (div_le_iff₀ hr).mpr
      dsimp [K] at h
      linarith
    have hs : |(∑ i ∈ Finset.range n,(distanceResidual p (sample.obs i w+v/r n)-
      distanceResidual p (sample.obs i w)))/r n|≤B n w := by
      rw [abs_div,abs_of_pos hr]
      have H := (Finset.abs_sum_le_sum_abs (s:=Finset.range n)
        (fun i ↦ distanceResidual p (sample.obs i w+v/r n)-distanceResidual p (sample.obs i w))).trans
        (Finset.sum_le_sum (fun i hi ↦ residual_shift_bound hp (hD i hi) (hb i hi)))
      apply (div_le_div_of_nonneg_right H hr.le).trans_eq
      simp only [abs_div,abs_of_pos (show 0<r n from hr)]
      have heq : (∑ i ∈ Finset.range n, shiftBound p*sample.obs i w^(edgePower p-2)*(|v|/r n)) =
          (shiftBound p*(|v|/r n))*(∑ i ∈ Finset.range n, g (sample.obs i w)) := by
        rw [Finset.mul_sum]
        apply Finset.sum_congr rfl
        intro i hi
        dsimp [g]
        ring
      rw [heq]
      unfold B empiricalMean
      change (shiftBound p*(|v|/r n))*(∑ i ∈ Finset.range n,g (sample.obs i w))/r n = _
      simp only [smul_eq_mul]
      field_simp [hr.ne',Nat.cast_ne_zero.mpr hn.ne']
    have hE' : ‖B n w‖<ε := lt_of_not_ge fun h ↦ hbad (Or.inl h)
    have hbe : B n w<ε := (le_abs_self _).trans_lt (by simpa [Real.norm_eq_abs] using hE')
    change ε≤‖(∑ i ∈ Finset.range n,(distanceResidual p (sample.obs i w+v/r n)-
      distanceResidual p (sample.obs i w)))/r n-0‖ at hw
    rw [sub_zero,Real.norm_eq_abs] at hw
    linarith

theorem critical_local_score {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2)
    (sample : IIDSample P (distanceLaw p)) (v : ℝ) :
    TendstoInDistribution (fun n w ↦ (∑ i ∈ Finset.range n,
      outwardScore p (sample.obs i w+v/Endpoint.criticalRate n))/Endpoint.criticalRate n)
      atTop id (fun _ ↦ P)
      (gaussianReal (-(ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2)/2)*v)
        (ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2)/2).toNNReal) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3)
    hp.1 hp.2.1 hp.2.2.1
  let c := ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2)/2
  let r := Endpoint.criticalRate
  have he : Edge.EdgeLaw (distanceLaw p) c 2 := by
    have h := ParetoClanEdge.edge_law hp.2.2.2 hp.1 hp.2.1 hp.2.2.1
    rwa [mul_comm (p 1) (p 0),ha] at h
  have hd : Edge.EdgeDensity (distanceLaw p) c 2
      (ParetoClanMoving.density 0 (p 3) (p 0) (p 1) (p 2)) := by
    have h := ParetoClanEdge.edge_density (q:=p 2) hp.2.2.2 hp.1 hp.2.1
    rwa [mul_comm (p 1) (p 0),ha] at h
  have h := Edge.critical_score he hd sample v
  have hr : 0<p 0*p 1+2*p 0-2 := by rw [ha]; linarith [hp.1]
  let R (n : ℕ) (w : Ω) := (∑ i ∈ Finset.range n, (distanceResidual p (sample.obs i w)-
      ∫ x,distanceResidual p x ∂distanceLaw p))/r n
  let D (n : ℕ) (w : Ω) := (∑ i ∈ Finset.range n,
      (distanceResidual p (sample.obs i w+v/r n)-distanceResidual p (sample.obs i w)))/r n
  have hR : TendstoInMeasure P R atTop (fun _ ↦ 0) :=
    SupportEdge.centered_l2_negligible sample
      ((residual_continuous p).measurable.comp measurable_log) (distanceResidual_memLp hp hr)
      NSBetaEdge.critical_negligible
  have hD : TendstoInMeasure P D atTop (fun _ ↦ 0) := critical_shifted_residual hp ha sample v
  have hmean := residual_mean hp (by rw [ha]; norm_num) hr
  rw [ha] at hmean
  simp only [show (2:ℝ)-1=1 by norm_num,one_mul] at hmean
  apply limit_of_sub_tendstoInMeasure h
  · intro n
    have hm (i : ℕ) : AEMeasurable (fun w ↦ outwardScore p (sample.obs i w+v/r n)) P :=
      ((score_continuous p).neg.measurable.comp measurable_log).comp_aemeasurable
        ((sample.law i).aemeasurable.add_const _)
    exact (Finset.aemeasurable_fun_sum _ (fun i _ ↦ hm i)).div_const _
  · rw [tendstoInMeasure_iff_measureReal_norm]
    intro ε hε
    let K := |v|+1
    have hK : 0<K := by dsimp [K]; positivity
    let F (n : ℕ) := {w | ∃ i : Fin n, sample.obs i w≤K/r n}
    let E (n : ℕ) := {w | ε/2≤‖R n w‖}
    let H (n : ℕ) := {w | ε/2≤‖D n w‖}
    have hF := Edge.Gaussian.critical_clearance he sample K hK
    have hE : Tendsto (fun n ↦ P.real (E n)) atTop (𝓝 0) := by
      simpa only [E,sub_zero] using (tendstoInMeasure_iff_measureReal_norm.mp hR (ε/2) (by linarith))
    have hH : Tendsto (fun n ↦ P.real (H n)) atTop (𝓝 0) := by
      simpa only [H,sub_zero] using (tendstoInMeasure_iff_measureReal_norm.mp hD (ε/2) (by linarith))
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa only [add_zero] using (hE.add hH).add hF)
    · exact Eventually.of_forall fun _ ↦ measureReal_nonneg
    · filter_upwards [Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop 0)] with n hn
      have hsub : {w | ε≤‖(∑ i ∈ Finset.range n,
        outwardScore p (sample.obs i w+v/r n))/r n-
          Edge.score (distanceLaw p) 2 (r n) n (fun i ↦ sample.obs i w) v-0‖}
        ⊆ (E n∪H n)∪F n := by
        intro w hw
        by_contra hb
        have hgap (i : ℕ) (hi : i ∈ Finset.range n) : 0<sample.obs i w+v/r n := by
          have hh : K/r n<sample.obs i w :=
            lt_of_not_ge fun h ↦ hb (Or.inr ⟨⟨i,Finset.mem_range.mp hi⟩,h⟩)
          have hn' : 0<r n := hn
          have hK' : K+v>0 := by dsimp [K]; linarith [neg_abs_le v]
          linarith [(div_pos hK' hn'),show (K+v)/r n=K/r n+v/r n by ring]
        have hsum : (∑ i ∈ Finset.range n, outwardScore p (sample.obs i w+v/r n)) =
            ∑ i ∈ Finset.range n, ((sample.obs i w+v/r n)⁻¹-
              distanceResidual p (sample.obs i w+v/r n)) := by
          apply Finset.sum_congr rfl
          intro i hi
          rw [outwardScore_decompose p (hgap i hi),ha]
          norm_num
        have heq (i : ℕ) : (sample.obs i w+v/r n)⁻¹ =
            r n*(r n*sample.obs i w+v)⁻¹ := by
          rw [show sample.obs i w+v/r n=(r n*sample.obs i w+v)/r n by
            have hr' : r n≠0 := ne_of_gt hn
            field_simp [hr'],inv_div,div_eq_mul_inv]
        change ε≤‖(∑ i ∈ Finset.range n,outwardScore p (sample.obs i w+v/r n))/r n-
          Edge.score (distanceLaw p) 2 (r n) n (fun i ↦ sample.obs i w) v-0‖ at hw
        have herr : (∑ i ∈ Finset.range n,outwardScore p (sample.obs i w+v/r n))/r n-
            Edge.score (distanceLaw p) 2 (r n) n (fun i ↦ sample.obs i w) v= -(R n w+D n w) := by
          rw [hsum,Finset.sum_sub_distrib]
          simp_rw [heq,← Finset.mul_sum]
          unfold Edge.score R D
          rw [Finset.sum_sub_distrib,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,hmean]
          simp only [show (2:ℝ)-1=1 by norm_num,one_mul]
          have hr' : r n≠0 := ne_of_gt hn
          field_simp [hr']
          ring
        rw [herr,sub_zero,norm_neg] at hw
        have h1 : ‖R n w‖<ε/2 := lt_of_not_ge fun h ↦ hb (Or.inl (Or.inl h))
        have h2 : ‖D n w‖<ε/2 := lt_of_not_ge fun h ↦ hb (Or.inl (Or.inr h))
        linarith [norm_add_le (R n w) (D n w)]
      exact (measureReal_mono hsub).trans
        ((measureReal_union_le _ _).trans (add_le_add_left (measureReal_union_le _ _) _))

theorem outwardScore_deriv_at (p : V) {d v : ℝ} (hd : 0<d+v) :
    HasDerivAt (fun u ↦ log (ParetoClanMoving.density (-u) (p 3) (p 0) (p 1) (p 2) d))
      (outwardScore p (d+v)) v := by
  have hg : HasDerivAt (fun u : ℝ ↦ u-v) 1 v := (hasDerivAt_id v).sub_const v
  have h' : HasDerivAt (fun u ↦ log (ParetoClanMoving.density (-u) (p 3) (p 0) (p 1) (p 2) (d+v)))
      (outwardScore p (d+v)) (v-v) := by
    rw [sub_self]
    exact outwardScore_deriv p hd
  have H := h'.comp v (h:=fun u : ℝ ↦ u-v) hg
  simp only [mul_one] at H
  convert H using 1
  funext u
  simp only [Function.comp_apply]
  congr 1
  unfold ParetoClanMoving.density
  have he : -u<d ↔ -(u-v)<d+v := by constructor <;> intro h <;> linarith
  rw [if_congr he]
  · 
    rw [show d- -u=d+v- -(u-v) by ring]
  · 
    rfl

noncomputable def localLogLikelihood {n : ℕ} (p : V) (x : Fin n → ℝ) (v : ℝ) :=
  ∑ i, log (ParetoClanMoving.density (-v) (p 3) (p 0) (p 1) (p 2) (x i))

theorem localLogLikelihood_deriv {n : ℕ} (p : V) (x : Fin n → ℝ) {v : ℝ}
    (h : ∀ i,0<x i+v) :
    HasDerivAt (localLogLikelihood p x) (∑ i,outwardScore p (x i+v)) v :=
  HasDerivAt.fun_sum (fun i _ ↦ outwardScore_deriv_at p (h i))

/-- Strict bracketing of the score at two feasible points gives an
actual local maximum and score root in the open interval. -/
theorem local_max_of_bracket {n : ℕ} (p : V) (x : Fin n → ℝ) {a b : ℝ}
    (hab : a<b) (h : ∀ i,0<x i+a)
    (hsa : 0<∑ i,outwardScore p (x i+a))
    (hsb : (∑ i,outwardScore p (x i+b))<0) :
    ∃ t∈Ioo a b, IsLocalMax (localLogLikelihood p x) t ∧
      (∑ i,outwardScore p (x i+t))=0 := by
  have hD (t : ℝ) (ht : t∈Icc a b) :=
    localLogLikelihood_deriv p x (v:=t) (fun i ↦ by linarith [h i,ht.1])
  obtain ⟨t,ht,hm⟩ := isCompact_Icc.exists_isMaxOn (nonempty_Icc.mpr hab.le)
    (fun t ht ↦ (hD t ht).continuousAt.continuousWithinAt)
  have hta : a<t := by
    by_contra! hbad
    have he : t=a := le_antisymm hbad ht.1
    subst t
    have hs := ((hasDerivAt_iff_tendsto_slope_left_right.mp (hD a ⟨le_rfl,hab.le⟩)).2).eventually
      (Ioi_mem_nhds hsa)
    have hleft : ∀ᶠ u in 𝓝[>] a, a<u := self_mem_nhdsWithin
    have hright : ∀ᶠ u in 𝓝[>] a, u<b := mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds hab)
    obtain ⟨u,hu,ha',hb'⟩ := (hs.and (hleft.and hright)).exists
    have hlt : a<u := ha'
    have hgt : localLogLikelihood p x a<localLogLikelihood p x u := by
      change 0<slope (localLogLikelihood p x) a u at hu
      rw [slope_fun_def_field] at hu
      exact sub_pos.mp ((div_pos_iff_of_pos_right (sub_pos.mpr hlt)).mp hu)
    exact hgt.not_ge (hm ⟨hlt.le,hb'.le⟩)
  have htb : t<b := by
    by_contra! hbad
    have he : t=b := le_antisymm ht.2 hbad
    subst t
    have hs := ((hasDerivAt_iff_tendsto_slope_left_right.mp (hD b ⟨hab.le,le_rfl⟩)).1).eventually
      (Iio_mem_nhds hsb)
    have hleft : ∀ᶠ u in 𝓝[<] b, a<u := mem_nhdsWithin_of_mem_nhds (Ioi_mem_nhds hab)
    have hright : ∀ᶠ u in 𝓝[<] b, u<b := self_mem_nhdsWithin
    obtain ⟨u,hu,ha',hb'⟩ := (hs.and (hleft.and hright)).exists
    have hgt : localLogLikelihood p x b<localLogLikelihood p x u := by
      change slope (localLogLikelihood p x) b u<0 at hu
      rw [slope_fun_def_field] at hu
      have hx : u<b := hb'
      exact sub_pos.mp ((div_neg_iff.mp hu).resolve_right (fun h ↦ (sub_neg.mpr hx).not_gt h.2)).1
    exact hgt.not_ge (hm ⟨ha'.le,hb'.le⟩)
  have hl : IsLocalMax (localLogLikelihood p x) t :=
    hm.isLocalMaxOn.isLocalMax (Icc_mem_nhds hta htb)
  exact ⟨t,⟨hta,htb⟩,hl, (hl.hasDerivAt_eq_zero (hD t ht))⟩

theorem gaussian_norm_tail_small (c : ℝ≥0) {η : ℝ≥0∞} (hη : 0<η) :
    ∃ R : ℝ, 0<R ∧ gaussianReal 0 c {z : ℝ | R≤‖z‖}<η := by
  let C (n : ℕ) : Set ℝ := {x | (n:ℝ)≤‖x‖}
  have hC (n : ℕ) : IsClosed (C n) := isClosed_le continuous_const continuous_norm
  have he : (⋂ n,C n)=∅ := by
    ext x
    simp only [mem_iInter,mem_empty_iff_false,iff_false]
    obtain ⟨n,hn⟩ := exists_nat_gt ‖x‖
    exact fun h ↦ hn.not_ge (h n)
  have ht := tendsto_measure_iInter_atTop (μ:=gaussianReal 0 c)
    (fun n ↦ (hC n).measurableSet.nullMeasurableSet)
    (show Antitone C from fun n m hnm x hx ↦
      show (n:ℝ)≤‖x‖ from (Nat.cast_le.mpr hnm).trans hx)
    ⟨0,measure_ne_top _ _⟩
  rw [he,measure_empty] at ht
  obtain ⟨n,hn,hN⟩ := ((eventually_gt_atTop (0:ℕ)).and
    (ht.eventually (Iio_mem_nhds hη))).exists
  exact ⟨n,Nat.cast_pos.mpr hn,hN⟩

theorem eventual_norm_tail_of_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {Q : Measure ℝ} [IsProbabilityMeasure Q]
    {X : ℕ → Ω → ℝ} (h : TendstoInDistribution X atTop id (fun _ ↦ P) Q)
    {R : ℝ} {η : ℝ≥0∞} (hη : Q {z | R≤‖z‖}<η) :
    ∀ᶠ n in atTop, P {w | R≤‖X n w‖}<η := by
  let C : Set ℝ := {z | R≤‖z‖}
  have hc : IsClosed C := isClosed_le continuous_const continuous_norm
  have hlim := ProbabilityMeasure.limsup_measure_closed_le_of_tendsto h.tendsto hc
  simp only [ProbabilityMeasure.coe_mk,Measure.map_id] at hlim
  have he := eventually_lt_of_limsup_lt (hlim.trans_lt hη)
    (show atTop.IsBoundedUnder (·≤·) (fun n ↦ (P.map (X n)) C) from
      ⟨⊤,Eventually.of_forall fun _ ↦ le_top⟩)
  filter_upwards [he] with n hn
  change (P.map (X n)) C<η at hn
  rw [Measure.map_apply_of_aemeasurable (h.forall_aemeasurable n) hc.measurableSet] at hn
  exact hn

/-- For every error tolerance the actual held-nuisance likelihood has
a feasible local maximizer in a fixed multiple of the critical scale,
with probability eventually above one minus that tolerance. -/
theorem critical_local_existence {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2)
    (sample : IIDSample P (distanceLaw p)) (η : ℝ≥0∞) (hη : 0<η) :
    ∃ M : ℝ, 0<M ∧ ∀ᶠ n : ℕ in atTop,
      P {w | ¬ ∃ t∈Ioo (-M/Endpoint.criticalRate n) (M/Endpoint.criticalRate n),
        (∀ i : Fin n,0<sample.obs i w+t) ∧
        IsLocalMax (localLogLikelihood p (fun i : Fin n ↦ sample.obs i w)) t ∧
        (∑ i : Fin n,outwardScore p (sample.obs i w+t))=0}<η := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3)
    hp.1 hp.2.1 hp.2.2.1
  let c := ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2)/2
  let r := Endpoint.criticalRate
  have he : Edge.EdgeLaw (distanceLaw p) c 2 := by
    have h := ParetoClanEdge.edge_law hp.2.2.2 hp.1 hp.2.1 hp.2.2.1
    rwa [mul_comm (p 1) (p 0),ha] at h
  have hc := he.coefficient_pos
  have hsmall : 0<η/3 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by norm_num⟩
  obtain ⟨R,hR,hG⟩ := gaussian_norm_tail_small c.toNNReal hsmall
  let M := R/c+1
  have hV : 0<M := by dsimp [M]; positivity
  have hRV : R<c*M := by dsimp [M]; rw [mul_add,mul_one,mul_div_cancel₀ _ hc.ne']; linarith
  let S (v : ℝ) (n : ℕ) (w : Ω) := (∑ i ∈ Finset.range n,
    outwardScore p (sample.obs i w+v/r n))/r n
  have H (v : ℝ) : TendstoInDistribution (fun n w ↦ S v n w+c*v) atTop id (fun _ ↦ P)
      (gaussianReal 0 c.toNNReal) := by
    have hS : TendstoInDistribution (S v) atTop id (fun _ ↦ P) (gaussianReal (-c*v) c.toNNReal) := critical_local_score hp ha sample v
    have h := hS.continuous_comp
      (show Continuous (fun x : ℝ ↦ x+c*v) by fun_prop)
    refine ⟨h.forall_aemeasurable,aemeasurable_id,?_⟩
    have hm : (gaussianReal (-c*v) c.toNNReal).map (fun x : ℝ ↦ x+c*v)=gaussianReal 0 c.toNNReal := by
      rw [gaussianReal_map_add_const,show -c*v+c*v=0 by ring]
    simpa only [Function.comp_def,id_eq,Measure.map_id,hm] using h.tendsto
  have hp' := eventual_norm_tail_of_clt (H M) hG
  have hm' := eventual_norm_tail_of_clt (H (-M)) hG
  have hclr := Edge.Gaussian.critical_clearance he sample M hV
  have hclear : ∀ᶠ n in atTop, P {w | ∃ i : Fin n,sample.obs i w≤M/r n}<η/3 := by
    have ht : Tendsto (fun n ↦ P {w | ∃ i : Fin n,sample.obs i w≤M/r n}) atTop (𝓝 0) := by
      have h := ENNReal.continuous_ofReal.continuousAt.tendsto.comp hclr
      rw [ENNReal.ofReal_zero] at h
      refine h.congr fun n ↦ ?_
      exact ENNReal.ofReal_toReal (measure_ne_top _ _)
    exact ht.eventually (Iio_mem_nhds hsmall)
  refine ⟨M,hV,?_⟩
  filter_upwards [hp',hm',hclear,Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop 0)] with n hP hM hC hrn
  let A := {w | R≤‖S M n w+c*M‖}
  let B := {w | R≤‖S (-M) n w+c*(-M)‖}
  let C := {w | ∃ i : Fin n,sample.obs i w≤M/r n}
  have hsub : {w | ¬ ∃ t∈Ioo (-M/r n) (M/r n),
      (∀ i : Fin n,0<sample.obs i w+t) ∧
      IsLocalMax (localLogLikelihood p (fun i : Fin n ↦ sample.obs i w)) t ∧
      (∑ i : Fin n,outwardScore p (sample.obs i w+t))=0} ⊆ (A∪B)∪C := by
    intro w hw
    by_contra hb
    have hpa : ‖S M n w+c*M‖<R := lt_of_not_ge fun h ↦ hb (Or.inl (Or.inl h))
    have hma : ‖S (-M) n w+c*(-M)‖<R := lt_of_not_ge fun h ↦ hb (Or.inl (Or.inr h))
    have hsP : S M n w<0 := by rw [Real.norm_eq_abs] at hpa; linarith [(abs_lt.mp hpa).2]
    have hsM : 0<S (-M) n w := by rw [Real.norm_eq_abs] at hma; linarith [(abs_lt.mp hma).1]
    have hf (i : Fin n) : 0<sample.obs i w+(-M/r n) := by
      have h := lt_of_not_ge (fun h ↦ hb (Or.inr ⟨i,h⟩) : ¬sample.obs i w≤M/r n)
      linarith [show -M/r n=-(M/r n) by ring]
    have hsP' : (∑ i : Fin n,outwardScore p (sample.obs i w+M/r n))<0 := by
      have hh := (div_lt_iff₀ hrn).mp hsP
      rw [zero_mul] at hh
      rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ outwardScore p (sample.obs i w+M/r n))]
      exact hh
    have hsM' : 0<∑ i : Fin n,outwardScore p (sample.obs i w+(-M/r n)) := by
      have hh := (div_pos_iff_of_pos_right hrn).mp hsM
      rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ outwardScore p (sample.obs i w+(-M/r n)))]
      exact hh
    have hab : -M/r n<M/r n := div_lt_div_of_pos_right (by linarith) hrn
    obtain ⟨t,ht,hm,hroot⟩ := local_max_of_bracket p (fun i : Fin n ↦ sample.obs i w) hab hf hsM' hsP'
    exact hw ⟨t,ht,fun i ↦ by linarith [hf i,ht.1],hm,hroot⟩
  apply (measure_mono hsub).trans_lt
  calc
    _ ≤ P A+P B+P C := (measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)
    _ < η/3+η/3+η/3 := ENNReal.add_lt_add (ENNReal.add_lt_add hP hM) hC
    _ = η := by
      rw [← ENNReal.add_div,← ENNReal.add_div,← two_mul,← add_one_mul]
      norm_num
      rw [mul_comm (3:ℝ≥0∞) η,ENNReal.mul_div_cancel_right (by norm_num) (by norm_num)]

theorem outwardScore_hasDeriv {p : V} {d : ℝ} (hd : 0<d) :
    HasDerivAt (outwardScore p) (-(p 0*p 1-1)*d⁻¹^2-residualDerivative p d) d := by
  have hi := (hasDerivAt_inv hd.ne').const_mul (p 0*p 1-1)
  have H := hi.sub (distanceResidual_deriv p hd)
  have he : outwardScore p =ᶠ[𝓝 d] fun x ↦ (p 0*p 1-1)*x⁻¹-distanceResidual p x := by
    filter_upwards [Ioi_mem_nhds hd] with x hx
    exact outwardScore_decompose p hx
  convert H.congr_of_eventuallyEq he using 1
  ring

theorem inverse_shift_lower {d u : ℝ} (hd : 0<d) (hu : |u|≤d/2) :
    d⁻¹^2/4≤(d+u)⁻¹^2 := by
  have hpos : 0<d+u := by linarith [neg_abs_le u]
  have hle : d+u≤2*d := by linarith [le_abs_self u]
  have h := (inv_le_inv₀ (by positivity : 0<2*d) hpos).mpr hle
  have hsq := pow_le_pow_left₀ (inv_nonneg.mpr (by positivity : 0≤2*d)) h 2
  convert hsq using 1
  rw [mul_inv]
  ring

theorem critical_score_strictAnti {n : ℕ} {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2)
    (x : Fin n → ℝ) {δ : ℝ} (hδ : 0<δ)
    (hx : ∀ i,2*δ<x i)
    (hcurv : shiftBound p*(∑ i,(x i)^(edgePower p-2)) <
      (∑ i,(x i)⁻¹^2)/4) :
    StrictAntiOn (fun t ↦ ∑ i,outwardScore p (x i+t)) (Icc (-δ) δ) := by
  apply strictAntiOn_of_deriv_neg (convex_Icc _ _)
  · intro t ht
    have hder := HasDerivAt.fun_sum (u:=(Finset.univ : Finset (Fin n)))
      (fun i _ ↦ (outwardScore_hasDeriv (p:=p) (d:=x i+t) (by linarith [hx i,ht.1])).comp t
        ((hasDerivAt_id t).const_add (x i)))
    exact hder.continuousAt.continuousWithinAt
  · intro t ht
    have ht' : t∈Icc (-δ) δ := interior_subset ht
    have hh (i : Fin n) : 0<x i+t := by linarith [hx i,ht'.1]
    have hder := HasDerivAt.fun_sum (u:=(Finset.univ : Finset (Fin n)))
      (fun i _ ↦ (outwardScore_hasDeriv (p:=p) (hh i)).comp t ((hasDerivAt_id t).const_add (x i)))
    have he : deriv (fun t ↦ ∑ i,outwardScore p (x i+t)) t =
        ∑ i, (-(p 0*p 1-1)*(x i+t)⁻¹^2-residualDerivative p (x i+t)) := by
      simpa only [Function.comp_def,id_eq,mul_one] using hder.deriv
    rw [he,ha]
    simp only [show (2:ℝ)-1=1 by norm_num,neg_mul,one_mul,Finset.sum_sub_distrib,Finset.sum_neg_distrib]
    have hB (i : Fin n) : |t|≤x i/2 := abs_le.mpr ⟨by linarith [hx i,ht'.1],by linarith [hx i,ht'.2]⟩
    have hInv := Finset.sum_le_sum (s:=Finset.univ) (fun i _ ↦ inverse_shift_lower
      (show 0<x i by linarith [hx i]) (hB i))
    rw [← Finset.sum_div] at hInv
    have hRes := Finset.sum_le_sum (s:=Finset.univ) (fun i _ ↦ (neg_le_abs _).trans
      (derivative_shift_bound hp (show 0<x i by linarith [hx i]) (hB i)))
    rw [Finset.sum_neg_distrib,← Finset.mul_sum] at hRes
    linarith

theorem critical_curvature_event {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2)
    (sample : IIDSample P (distanceLaw p)) (M : ℝ) (hM : 0<M) :
    Tendsto (fun n : ℕ ↦ P.real {w | ¬ ((∀ i : Fin n,2*M/Endpoint.criticalRate n<sample.obs i w) ∧
      shiftBound p*(∑ i : Fin n,(sample.obs i w)^(edgePower p-2)) <
        (∑ i : Fin n,(sample.obs i w)⁻¹^2)/4)}) atTop (𝓝 0) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3)
    hp.1 hp.2.1 hp.2.2.1
  let c := ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2)/2
  let r := Endpoint.criticalRate
  have he : Edge.EdgeLaw (distanceLaw p) c 2 := by
    have h := ParetoClanEdge.edge_law hp.2.2.2 hp.1 hp.2.1 hp.2.2.1
    rwa [mul_comm (p 1) (p 0),ha] at h
  have hd : Edge.EdgeDensity (distanceLaw p) c 2
      (ParetoClanMoving.density 0 (p 3) (p 0) (p 1) (p 2)) := by
    have h := ParetoClanEdge.edge_density (q:=p 2) hp.2.2.2 hp.1 hp.2.1
    rwa [mul_comm (p 1) (p 0),ha] at h
  have hc := he.coefficient_pos
  let g (d : ℝ) := d^(edgePower p-2)
  have hg : Measurable g := by unfold g; fun_prop
  have hi : Integrable g (distanceLaw p) :=
    derivative_majorant_integrable hp (by rw [ha]; linarith [(edgePower_pos hp).1])
  let B (n : ℕ) (w : Ω) := shiftBound p*((n:ℝ)/(r n)^2)*empiricalMean sample g n w
  let A (n : ℕ) (w : Ω) := (∑ i ∈ Finset.range n,(sample.obs i w)⁻¹^2)/(r n)^2
  have hB : TendstoInMeasure P B atTop (fun _ ↦ 0) := by
    apply tendstoInMeasure_of_tendsto_ae
    · intro n
      have hm (i : ℕ) : AEMeasurable (fun w ↦ g (sample.obs i w)) P :=
        hg.comp_aemeasurable (sample.law i).aemeasurable
      exact (((Finset.aemeasurable_fun_sum _ (fun i _ ↦ hm i)).const_mul _).const_mul _).aestronglyMeasurable
    · filter_upwards [sample.empiricalMean_tendsto_ae hg hi] with w hw
      have h := (NSBetaEdge.critical_negligible.const_mul (shiftBound p)).mul hw
      simpa only [B,mul_zero,zero_mul] using h
  have hA : TendstoInMeasure P A atTop (fun _ ↦ c) := Edge.Gaussian.critical_square_lln he hd sample
  have hE := (tendstoInMeasure_iff_measureReal_norm.mp hB (c/16) (by positivity))
  have hF := (tendstoInMeasure_iff_measureReal_norm.mp hA (c/2) (by positivity))
  have hG := Edge.Gaussian.critical_clearance he sample (2*M) (by positivity)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (by simpa only [add_zero] using (hE.add hF).add hG)
  · exact Eventually.of_forall fun _ ↦ measureReal_nonneg
  · filter_upwards [Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop 0),eventually_gt_atTop (0:ℕ)] with n hn hn0
    let E := {w | c/16≤‖B n w-0‖}
    let F := {w | c/2≤‖A n w-c‖}
    let G := {w | ∃ i : Fin n, sample.obs i w≤2*M/r n}
    have hsub : {w | ¬ ((∀ i : Fin n,2*M/r n<sample.obs i w) ∧
        shiftBound p*(∑ i : Fin n,(sample.obs i w)^(edgePower p-2)) <
          (∑ i : Fin n,(sample.obs i w)⁻¹^2)/4)}⊆(E∪F)∪G := by
      intro w hw
      by_contra hbad
      have hE' : ‖B n w‖<c/16 := by
        apply lt_of_not_ge
        intro h
        exact hbad (Or.inl (Or.inl (by change c/16≤‖B n w-0‖; simpa only [sub_zero] using h)))
      have hF' : ‖A n w-c‖<c/2 := lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inr h))
      have hb : B n w<c/16 := (le_abs_self _).trans_lt (by simpa only [Real.norm_eq_abs] using hE')
      have ha' : c/2<A n w := by rw [Real.norm_eq_abs] at hF'; linarith [(abs_lt.mp hF').1]
      have hBA : B n w<A n w/4 := by linarith
      have hb' : B n w=shiftBound p*(∑ i ∈ Finset.range n,g (sample.obs i w))/(r n)^2 := by
        unfold B empiricalMean
        simp only [smul_eq_mul]
        have hn' : r n≠0 := ne_of_gt hn
        field_simp [hn',Nat.cast_ne_zero.mpr hn0.ne']
      rw [hb'] at hBA
      unfold A at hBA
      have hcurv : shiftBound p*(∑ i ∈ Finset.range n,g (sample.obs i w)) <
          (∑ i ∈ Finset.range n,(sample.obs i w)⁻¹^2)/4 := by
        have hr' : 0<(r n)^2 := sq_pos_of_pos hn
        have h := mul_lt_mul_of_pos_right hBA hr'
        rw [div_mul_cancel₀ _ hr'.ne'] at h
        have heq : ((∑ i ∈ Finset.range n,(sample.obs i w)⁻¹^2)/(r n)^2/4)*(r n)^2 =
            (∑ i ∈ Finset.range n,(sample.obs i w)⁻¹^2)/4 := by
          have hne : r n≠0 := ne_of_gt hn
          field_simp [hr'.ne',hne]
        rwa [heq] at h
      apply hw
      refine ⟨fun i ↦ lt_of_not_ge fun h ↦ hbad (Or.inr ⟨i,h⟩),?_⟩
      rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (sample.obs i w)^(edgePower p-2)),
        Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (sample.obs i w)⁻¹^2)]
      exact hcurv
    exact (measureReal_mono hsub).trans
      ((measureReal_union_le _ _).trans (add_le_add_left (measureReal_union_le _ _) _))

end Asymptotics.ParetoClanEdgeScore
