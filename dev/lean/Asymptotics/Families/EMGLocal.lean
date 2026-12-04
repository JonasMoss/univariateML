module

public import Asymptotics.Families.EMGRegular
public import Asymptotics.Local.Gaussian
public import Asymptotics.Held.CoordinateGeneral
import Mathlib.Analysis.Calculus.Gradient.Basic
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Tactic.FinCases

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory Real ProbabilityTheory Matrix RealInnerProductSpace InnerProductSpace
open scoped ENNReal NNReal InnerProductSpace BigOperators

namespace Asymptotics.EMGRegular

open UnivariateML.SkewLSGaussian

local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)

theorem isOpen_domain : IsOpen domain :=
  (isOpen_lt continuous_const (pr 1).continuous).inter (isOpen_lt continuous_const (pr 2).continuous)

def interior (p : Parameter) (hp : p ∈ domain) : InteriorPoint Parameter :=
  ⟨domain,isOpen_domain,p,hp⟩

noncomputable def radius (p : Parameter) := min (p 1/2) (p 2/2)

theorem radius_pos {p : Parameter} (hp : p ∈ domain) : 0 < radius p :=
  lt_min (half_pos hp.1) (half_pos hp.2)

theorem ball_box {p q : Parameter} (hp : p ∈ domain) (hq : q ∈ Metric.closedBall p (radius p)) :
    |q 0| ≤ |p 0|+radius p ∧ p 1/2 ≤ q 1 ∧ q 1 ≤ 2*p 1 ∧
      p 2/2 ≤ q 2 ∧ q 2 ≤ 2*p 2 := by
  have hd := Metric.mem_closedBall.mp hq
  rw [dist_eq_norm] at hd
  have h (i : Fin 3) : |q i-p i| ≤ radius p := (PiLp.norm_apply_le (q-p) i).trans hd
  have h1 := abs_le.mp ((h 1).trans (min_le_left _ _ : radius p ≤ p 1/2))
  have h2 := abs_le.mp ((h 2).trans (min_le_right _ _ : radius p ≤ p 2/2))
  refine ⟨?_,by linarith [h1.1],by linarith [h1.2,hp.1],by linarith [h2.1],by linarith [h2.2,hp.2]⟩
  have hh := abs_sub_le (q 0) (p 0) 0
  simp only [sub_zero] at hh
  linarith [h 0]

theorem ball_subset {p : Parameter} (hp : p ∈ domain) : Metric.closedBall p (radius p) ⊆ domain :=
  fun q hq ↦ ⟨(half_pos hp.1).trans_le (ball_box hp hq).2.1,
    (half_pos hp.2).trans_le (ball_box hp hq).2.2.2.1⟩

noncomputable def Acoef (p : Parameter) := intercept p
noncomputable def Bcoef (p : Parameter) := -p 2
noncomputable def Ccoef (p : Parameter) := (p 1)⁻¹
noncomputable def Dcoef (p : Parameter) := -(p 0)/(p 1)-p 2*p 1
noncomputable def zarg (x : ℝ) (p : Parameter) := x*Ccoef p+Dcoef p

theorem coef_contDiff :
    ContDiffOn ℝ 2 Acoef domain ∧ ContDiffOn ℝ 2 Bcoef domain ∧
      ContDiffOn ℝ 2 Ccoef domain ∧ ContDiffOn ℝ 2 Dcoef domain := by
  have h0 : ContDiffOn ℝ 2 (fun p : Parameter ↦ p 0) domain := (pr 0).contDiff.contDiffOn
  have h1 : ContDiffOn ℝ 2 (fun p : Parameter ↦ p 1) domain := (pr 1).contDiff.contDiffOn
  have h2 : ContDiffOn ℝ 2 (fun p : Parameter ↦ p 2) domain := (pr 2).contDiff.contDiffOn
  have hc := h1.inv (fun p hp ↦ hp.1.ne')
  have ha : ContDiffOn ℝ 2 Acoef domain := by
    unfold Acoef intercept
    exact ((h2.log (fun p hp ↦ hp.2.ne')).add ((h2.mul h1).pow 2 |>.div_const 2)).add (h2.mul h0)
  exact ⟨ha,h2.neg,hc,(h0.neg.div h1 (fun p hp ↦ hp.1.ne')).sub (h2.mul h1)⟩

theorem log_eq_coefficients {p : Parameter} (hp : p ∈ domain) (x : ℝ) :
    logDensity x p = Acoef p+x*Bcoef p+log (Φ (zarg x p)) := by
  rw [logDensity_formula hp]
  unfold Acoef Bcoef zarg Ccoef Dcoef intercept
  have he : (x-p 0)/p 1-p 2*p 1 = x*(p 1)⁻¹+(-p 0/p 1-p 2*p 1) := by ring
  rw [he]
  ring

noncomputable def scalarGrad (f : Parameter → ℝ) : Parameter → Parameter := fun p ↦ (toDual ℝ Parameter).symm (fderiv ℝ f p)
noncomputable def hess (f : Parameter → ℝ) (p : Parameter) := fderiv ℝ (scalarGrad f) p

theorem grad_contDiff {f : Parameter → ℝ} (hf : ContDiffOn ℝ 2 f domain) :
    ContDiffOn ℝ 1 (scalarGrad f) domain := by
  have h := hf.fderiv_of_isOpen isOpen_domain (m := 1) (by norm_num)
  unfold scalarGrad
  exact ((toDual ℝ Parameter).symm.toContinuousLinearEquiv.toContinuousLinearMap.contDiff.contDiffOn
    (s := Set.univ)).comp h (fun _ _ ↦ Set.mem_univ _)

theorem grad_deriv {f : Parameter → ℝ} (hf : ContDiffOn ℝ 2 f domain) {p : Parameter} (hp : p ∈ domain) :
    HasFDerivAt f (innerSL ℝ (scalarGrad f p)) p := by
  have h := (hf.differentiableOn (by norm_num) |>.differentiableAt (isOpen_domain.mem_nhds hp)).hasFDerivAt
  refine h.congr_fderiv ?_
  ext v
  rw [show (innerSL ℝ (scalarGrad f p)) v = ⟪scalarGrad f p,v⟫_ℝ from rfl]
  unfold scalarGrad
  rw [toDual_symm_apply]

theorem hess_deriv {f : Parameter → ℝ} (hf : ContDiffOn ℝ 2 f domain) {p : Parameter} (hp : p ∈ domain) :
    HasFDerivAt (scalarGrad f) (hess f p) p :=
  ((grad_contDiff hf).differentiableOn (by norm_num) |>.differentiableAt (isOpen_domain.mem_nhds hp)).hasFDerivAt

theorem hess_continuous {f : Parameter → ℝ} (hf : ContDiffOn ℝ 2 f domain) :
    ContinuousOn (hess f) domain :=
  (grad_contDiff hf).continuousOn_fderiv_of_isOpen isOpen_domain (by norm_num)


noncomputable def zGrad (x : ℝ) (p : Parameter) : Parameter :=
  x • scalarGrad Ccoef p+scalarGrad Dcoef p

noncomputable def zHess (x : ℝ) (p : Parameter) : Parameter →L[ℝ] Parameter :=
  x • hess Ccoef p+hess Dcoef p

noncomputable def score (x : ℝ) (p : Parameter) : Parameter :=
  scalarGrad Acoef p+x • scalarGrad Bcoef p+R (zarg x p) • zGrad x p

noncomputable def hessian (x : ℝ) (p : Parameter) : Parameter →L[ℝ] Parameter :=
  hess Acoef p+x • hess Bcoef p+R (zarg x p) • zHess x p+
    (T (zarg x p) • innerSL ℝ (zGrad x p)).smulRight (zGrad x p)

theorem zarg_deriv {p : Parameter} (hp : p ∈ domain) (x : ℝ) :
    HasFDerivAt (zarg x) (innerSL ℝ (zGrad x p)) p := by
  obtain ⟨ha,hb,hc,hd⟩ := coef_contDiff
  have h := ((grad_deriv hc hp).const_mul x).add (grad_deriv hd hp)
  refine h.congr_fderiv ?_
  ext v
  simp [zGrad,smul_apply]

theorem logDensity_deriv {p : Parameter} (hp : p ∈ domain) (x : ℝ) :
    HasFDerivAt (logDensity x) (innerSL ℝ (score x p)) p := by
  obtain ⟨ha,hb,hc,hd⟩ := coef_contDiff
  have hlog := (cdf_hasDerivAt (zarg x p)).log (cdf_pos _).ne'
  have h := ((grad_deriv ha hp).add ((grad_deriv hb hp).const_mul x)).add
    (hlog.comp_hasFDerivAt p (zarg_deriv hp x))
  refine (h.congr_of_eventuallyEq (Filter.Eventually.mono (isOpen_domain.mem_nhds hp)
    (fun q hq ↦ log_eq_coefficients hq x))).congr_fderiv ?_
  ext v
  simp [score,R,smul_apply]

theorem zGrad_deriv {p : Parameter} (hp : p ∈ domain) (x : ℝ) :
    HasFDerivAt (zGrad x) (zHess x p) p := by
  obtain ⟨ha,hb,hc,hd⟩ := coef_contDiff
  exact ((hess_deriv hc hp).const_smul x).add (hess_deriv hd hp)

theorem score_deriv {p : Parameter} (hp : p ∈ domain) (x : ℝ) :
    HasFDerivAt (score x) (hessian x p) p := by
  obtain ⟨ha,hb,hc,hd⟩ := coef_contDiff
  have h := ((hess_deriv ha hp).add ((hess_deriv hb hp).const_smul x)).add
    (((R_deriv (zarg x p)).comp_hasFDerivAt p (zarg_deriv hp x)).smul (zGrad_deriv hp x))
  refine h.congr_fderiv ?_
  ext v
  simp [hessian,smul_apply,add_assoc]

theorem R_contDiff : ContDiff ℝ 1 R := by
  apply contDiff_one_iff_deriv.mpr
  have ht : Continuous T := R_continuous.neg.mul (continuous_id.add R_continuous)
  exact ⟨fun z ↦ (R_deriv z).differentiableAt, ht.congr fun z ↦ (R_deriv z).deriv.symm⟩

theorem hessian_continuousOn (x : ℝ) : ContinuousOn (hessian x) domain := by
  obtain ⟨ha,hb,hc,hd⟩ := coef_contDiff
  have hz : ContDiffOn ℝ 1 (zarg x) domain := by
    unfold zarg
    exact ((contDiffOn_const (c := x)).mul (hc.of_le (by norm_num))).add (hd.of_le (by norm_num))
  have hR : ContDiffOn ℝ 1 (fun p ↦ R (zarg x p)) domain := R_contDiff.comp_contDiffOn hz
  have hZ : ContDiffOn ℝ 1 (zGrad x) domain := by
    unfold zGrad
    exact ((contDiffOn_const (c := x)).smul (grad_contDiff hc)).add (grad_contDiff hd)
  have hB : ContDiffOn ℝ 1 (fun p ↦ x • scalarGrad Bcoef p) domain :=
    (contDiffOn_const (c := x)).smul (grad_contDiff hb)
  have hS : ContDiffOn ℝ 1 (score x) domain := by
    unfold score
    exact ((grad_contDiff ha).add hB).add (hR.smul hZ)
  exact (hS.continuousOn_fderiv_of_isOpen isOpen_domain (by norm_num)).congr
    (fun p hp ↦ (score_deriv hp x).fderiv.symm)

noncomputable def sizeBound (p : Parameter) :=
  1+RC+|Ccoef p|+|Dcoef p|+
    ‖scalarGrad Acoef p‖+‖scalarGrad Bcoef p‖+‖scalarGrad Ccoef p‖+‖scalarGrad Dcoef p‖+
    ‖hess Acoef p‖+‖hess Bcoef p‖+‖hess Ccoef p‖+‖hess Dcoef p‖

theorem sizeBound_continuous : ContinuousOn sizeBound domain := by
  obtain ⟨ha,hb,hc,hd⟩ := coef_contDiff
  have h : ContinuousOn (fun p ↦ 1+RC+|Ccoef p|+|Dcoef p|) domain :=
    ((continuousOn_const (c := 1+RC)).add hc.continuousOn.abs).add hd.continuousOn.abs
  exact (((((((h.add (grad_contDiff ha).continuousOn.norm).add
    (grad_contDiff hb).continuousOn.norm).add (grad_contDiff hc).continuousOn.norm).add
    (grad_contDiff hd).continuousOn.norm).add (hess_continuous ha).norm).add (hess_continuous hb).norm).add
    (hess_continuous hc).norm).add (hess_continuous hd).norm

theorem exists_sizeBound (p : Parameter) (hp : p ∈ domain) :
    ∃ M : ℝ, 1 ≤ M ∧ ∀ q ∈ Metric.closedBall p (radius p), sizeBound q ≤ M := by
  obtain ⟨M,hM⟩ := (isCompact_closedBall p (radius p)).bddAbove_image
    (sizeBound_continuous.mono (ball_subset hp))
  exact ⟨max M 1,le_max_right _ _,fun q hq ↦ (hM ⟨q,hq,rfl⟩).trans (le_max_left _ _)⟩

noncomputable def M (p : Parameter) : ℝ := by
  classical
  exact if hp : p ∈ domain then (exists_sizeBound p hp).choose else 1

theorem M_spec {p : Parameter} (hp : p ∈ domain) :
    1 ≤ M p ∧ ∀ q ∈ Metric.closedBall p (radius p), sizeBound q ≤ M p := by
  unfold M
  rw [dif_pos hp]
  exact (exists_sizeBound p hp).choose_spec

theorem all_bounds {p q : Parameter} (hp : p ∈ domain) (hq : q ∈ Metric.closedBall p (radius p)) :
    RC ≤ M p ∧ |Ccoef q| ≤ M p ∧ |Dcoef q| ≤ M p ∧
    ‖scalarGrad Acoef q‖ ≤ M p ∧ ‖scalarGrad Bcoef q‖ ≤ M p ∧
    ‖scalarGrad Ccoef q‖ ≤ M p ∧ ‖scalarGrad Dcoef q‖ ≤ M p ∧
    ‖hess Acoef q‖ ≤ M p ∧ ‖hess Bcoef q‖ ≤ M p ∧
    ‖hess Ccoef q‖ ≤ M p ∧ ‖hess Dcoef q‖ ≤ M p := by
  have h := (M_spec hp).2 q hq
  unfold sizeBound at h
  have hRC := RC_spec.1
  have hC := abs_nonneg (Ccoef q)
  have hD := abs_nonneg (Dcoef q)
  have ha := norm_nonneg (scalarGrad Acoef q)
  have hb := norm_nonneg (scalarGrad Bcoef q)
  have hc := norm_nonneg (scalarGrad Ccoef q)
  have hd := norm_nonneg (scalarGrad Dcoef q)
  have ha' := norm_nonneg (hess Acoef q)
  have hb' := norm_nonneg (hess Bcoef q)
  have hc' := norm_nonneg (hess Ccoef q)
  have hd' := norm_nonneg (hess Dcoef q)
  refine ⟨?_,?_,?_,?_,?_,?_,?_,?_,?_,?_,?_⟩ <;> linarith

noncomputable def U (x : ℝ) := 1+|x|
noncomputable def B (p : Parameter) (x : ℝ) := 3*(M p)^3*(U x)^2
noncomputable def D (p : Parameter) (x : ℝ) := 9*(M p)^6*(U x)^4

theorem U_ge_one (x : ℝ) : 1 ≤ U x := by unfold U; linarith [abs_nonneg x]

theorem R_local_bound {p q : Parameter} (hp : p ∈ domain) (hq : q ∈ Metric.closedBall p (radius p)) (x : ℝ) :
    R (zarg x q) ≤ 2*(M p)^2*U x ∧ |T (zarg x q)| ≤ 6*(M p)^4*(U x)^2 := by
  obtain ⟨hRC,hC,hD,ha,hb,hc,hd,ha',hb',hc',hd'⟩ := all_bounds hp hq
  have hM := (M_spec hp).1
  have hU := U_ge_one x
  have hMp : 0 ≤ M p := by linarith
  have hUp : 0 ≤ U x := by linarith
  have hMU : 1 ≤ M p*U x := by nlinarith [mul_nonneg (sub_nonneg.mpr hM) (sub_nonneg.mpr hU)]
  have hZ : |zarg x q| ≤ M p*U x := by
    unfold zarg U
    refine (abs_add_le _ _).trans ?_
    rw [abs_mul]
    linarith [mul_le_mul_of_nonneg_left hC (abs_nonneg x)]
  have hR0 := R_pos (zarg x q)
  have hR : R (zarg x q) ≤ 2*(M p)^2*U x := by
    calc
      _ ≤ RC*(1+|zarg x q|) := RC_spec.2 _
      _ ≤ M p*(1+M p*U x) := mul_le_mul hRC (add_le_add_right hZ 1)
        (by positivity) hMp
      _ ≤ _ := by nlinarith [mul_le_mul_of_nonneg_left hMU hMp]
  have hZM : M p*U x ≤ (M p)^2*U x := by
    nlinarith [mul_nonneg (mul_nonneg hMp hUp) (sub_nonneg.mpr hM)]
  have hZsum : |zarg x q|+R (zarg x q) ≤ 3*(M p)^2*U x := by linarith
  have hT : |T (zarg x q)| ≤ 6*(M p)^4*(U x)^2 := by
    unfold T
    rw [abs_mul,abs_neg,abs_of_pos hR0]
    have hh : |zarg x q+R (zarg x q)| ≤ 3*(M p)^2*U x :=
      (abs_add_le _ _).trans (by simpa only [abs_of_pos hR0] using hZsum)
    exact (mul_le_mul hR hh (abs_nonneg _) (by positivity)).trans_eq (by ring)
  exact ⟨hR,hT⟩

theorem grad_sum_bound {p q : Parameter} (hp : p ∈ domain) (hq : q ∈ Metric.closedBall p (radius p)) (x : ℝ) :
    ‖scalarGrad Acoef q+x • scalarGrad Bcoef q‖ ≤ M p*U x ∧ ‖zGrad x q‖ ≤ M p*U x ∧
      ‖hess Acoef q+x • hess Bcoef q‖ ≤ M p*U x ∧ ‖zHess x q‖ ≤ M p*U x := by
  obtain ⟨hRC,hC,hD,ha,hb,hc,hd,ha',hb',hc',hd'⟩ := all_bounds hp hq
  have aux {V : Type} [NormedAddCommGroup V] [NormedSpace ℝ V] (v w : V)
      (hv : ‖v‖ ≤ M p) (hw : ‖w‖ ≤ M p) : ‖v+x • w‖ ≤ M p*U x := by
    refine (norm_add_le _ _).trans ?_
    rw [norm_smul,Real.norm_eq_abs]
    unfold U
    linarith [mul_le_mul_of_nonneg_left hw (abs_nonneg x)]
  have aux' {V : Type} [NormedAddCommGroup V] [NormedSpace ℝ V] (v w : V)
      (hv : ‖v‖ ≤ M p) (hw : ‖w‖ ≤ M p) : ‖x • v+w‖ ≤ M p*U x := by
    rw [add_comm]
    exact aux w v hw hv
  exact ⟨aux _ _ ha hb,aux' _ _ hc hd,aux _ _ ha' hb',aux' _ _ hc' hd'⟩

theorem norm_score_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (x : ℝ) : ‖score x q‖ ≤ B p x := by
  obtain ⟨hA,hZ,hB,hH⟩ := grad_sum_bound hp hq x
  obtain ⟨hR,hT⟩ := R_local_bound hp hq x
  have hM := (M_spec hp).1
  have hU := U_ge_one x
  have hMU : 1 ≤ M p*U x := by nlinarith [mul_nonneg (sub_nonneg.mpr hM) (sub_nonneg.mpr hU)]
  have hM2U : 1 ≤ (M p)^2*U x := by nlinarith [mul_nonneg (sub_nonneg.mpr hM) (mul_nonneg (by linarith : 0 ≤ M p) (by linarith : 0 ≤ U x))]
  unfold score B
  refine (norm_add_le _ _).trans ?_
  rw [norm_smul,Real.norm_of_nonneg (R_pos _).le]
  have hprod := mul_le_mul hR hZ (norm_nonneg _) (by positivity : 0 ≤ 2*(M p)^2*U x)
  nlinarith [mul_le_mul_of_nonneg_left hM2U (show 0 ≤ M p*U x by positivity)]

theorem norm_hessian_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (x : ℝ) : ‖hessian x q‖ ≤ D p x := by
  obtain ⟨hA,hZ,hB,hH⟩ := grad_sum_bound hp hq x
  obtain ⟨hR,hT⟩ := R_local_bound hp hq x
  have hM := (M_spec hp).1
  have hU := U_ge_one x
  have hMp : 0 ≤ M p := by linarith
  have hUp : 0 ≤ U x := by linarith
  have hMU : 1 ≤ M p*U x := by nlinarith [mul_nonneg (sub_nonneg.mpr hM) (sub_nonneg.mpr hU)]
  have hM2U : 1 ≤ (M p)^2*U x := by nlinarith [mul_nonneg (sub_nonneg.mpr hM) (mul_nonneg hMp hUp)]
  have h3 : M p*U x ≤ (M p)^3*(U x)^2 := by
    nlinarith [mul_le_mul_of_nonneg_left hM2U (show 0 ≤ M p*U x by positivity)]
  have h31 : 1 ≤ (M p)^3*(U x)^2 := by linarith
  have h6 : (M p)^3*(U x)^2 ≤ (M p)^6*(U x)^4 := by
    nlinarith [mul_nonneg (sub_nonneg.mpr h31) (show 0 ≤ (M p)^3*(U x)^2 by positivity)]
  unfold hessian D
  refine (norm_add_le _ _).trans ?_
  have hfirst := norm_add_le (hess Acoef q+x • hess Bcoef q) (R (zarg x q) • zHess x q)
  rw [norm_smul,Real.norm_of_nonneg (R_pos _).le] at hfirst
  rw [ContinuousLinearMap.norm_smulRight_apply,norm_smul,innerSL_apply_norm,Real.norm_eq_abs]
  have hprod := mul_le_mul hR hH (norm_nonneg _) (by positivity : 0 ≤ 2*(M p)^2*U x)
  have hprod' := mul_le_mul (mul_le_mul hT hZ (norm_nonneg _) (by positivity)) hZ (norm_nonneg _) (by positivity)
  nlinarith only [hB,hfirst,hprod,hprod',h3,h6]

theorem U_pow_bound (x : ℝ) (k : ℕ) : (U x)^k ≤ (2:ℝ)^k*(1+|x|^k) := by
  have hU : 0 ≤ U x := by linarith [U_ge_one x]
  have h : U x ≤ 2*max 1 |x| := by unfold U; linarith [le_max_left (1:ℝ) |x|,le_max_right (1:ℝ) |x|]
  refine (pow_le_pow_left₀ hU h k).trans ?_
  rw [mul_pow]
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  rcases le_total |x| (1:ℝ) with h|h
  · rw [max_eq_left h,one_pow]
    linarith [pow_nonneg (abs_nonneg x) k]
  · rw [max_eq_right h]
    linarith

theorem U_pow_integrable {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    Integrable (fun x ↦ (U x)^k) (law p) := by
  letI := law_probability hp
  refine (((integrable_const (1:ℝ)).add (law_moment hp k)).const_mul ((2:ℝ)^k)).mono'
    ((continuous_const.add continuous_abs).pow k).aestronglyMeasurable
    (ae_of_all _ fun x ↦ ?_)
  rw [Real.norm_of_nonneg (pow_nonneg (by linarith [U_ge_one x]) _)]
  exact U_pow_bound x k

theorem U_pow_exp_integrable {c : ℝ} (hc : 0 < c) (k : ℕ) :
    Integrable (fun x : ℝ ↦ (U x)^k*exp (-c* |x|)) := by
  have h0 := integrable_abs_pow_exp hc 0
  have hk := integrable_abs_pow_exp hc k
  have h : Integrable (fun x : ℝ ↦ (2:ℝ)^k*(1+|x|^k)*exp (-c* |x|)) := by
    apply ((h0.add hk).const_mul ((2:ℝ)^k)).congr
    exact ae_of_all _ fun x ↦ by simp [Pi.add_apply]; ring
  refine h.mono' (((continuous_const.add continuous_abs).pow k).mul
    (Real.continuous_exp.comp (continuous_const.mul continuous_abs))).aestronglyMeasurable
    (ae_of_all _ fun x ↦ ?_)
  rw [Real.norm_of_nonneg (mul_nonneg (pow_nonneg (by linarith [U_ge_one x]) _) (exp_pos _).le)]
  exact mul_le_mul_of_nonneg_right (U_pow_bound x k) (exp_pos _).le

theorem B_memLp (p u : Parameter) (hu : u ∈ domain) : MemLp (B p) 2 (law u) := by
  have h : Integrable (fun x ↦ (B p x)^2) (law u) := by
    apply ((U_pow_integrable hu 4).const_mul ((3*(M p)^3)^2)).congr
    exact ae_of_all _ fun x ↦ by unfold B; ring
  exact (memLp_two_iff_integrable_sq
    ((continuous_const.mul ((continuous_const.add continuous_abs).pow 2)).aestronglyMeasurable)).mpr h

theorem D_integrable (p u : Parameter) (hu : u ∈ domain) : Integrable (D p) (law u) :=
  (U_pow_integrable hu 4).const_mul _

theorem zarg_continuous_x (p : Parameter) : Continuous (fun x ↦ zarg x p) := by unfold zarg; fun_prop
theorem zGrad_continuous_x (p : Parameter) : Continuous (fun x ↦ zGrad x p) := by unfold zGrad; fun_prop
theorem zHess_continuous_x (p : Parameter) : Continuous (fun x ↦ zHess x p) := by unfold zHess; fun_prop

theorem score_continuous_x (p : Parameter) : Continuous (fun x ↦ score x p) := by
  unfold score
  exact ((continuous_const.add (continuous_id.smul continuous_const))).add
    ((R_continuous.comp (zarg_continuous_x p)).smul (zGrad_continuous_x p))

theorem T_continuous : Continuous T := R_continuous.neg.mul (continuous_id.add R_continuous)

theorem hessian_continuous_x (p : Parameter) : Continuous (fun x ↦ hessian x p) := by
  have hL : Continuous (fun x ↦ T (zarg x p) • innerSL ℝ (zGrad x p)) :=
    (T_continuous.comp (zarg_continuous_x p)).smul
      ((innerSL ℝ : Parameter →L[ℝ] (Parameter →L[ℝ] ℝ)).continuous.comp (zGrad_continuous_x p))
  let sr : (Parameter →L[ℝ] ℝ) →L[ℝ] Parameter →L[ℝ] Parameter →L[ℝ] Parameter :=
    ContinuousLinearMap.smulRightL ℝ Parameter Parameter
  have hc : Continuous (fun x ↦ sr (T (zarg x p) • innerSL ℝ (zGrad x p))) := sr.continuous.comp hL
  have hR : Continuous (fun x ↦ (T (zarg x p) • innerSL ℝ (zGrad x p)).smulRight (zGrad x p)) := by
    apply (hc.clm_apply (zGrad_continuous_x p)).congr
    intro x
    rfl
  unfold hessian
  exact (((continuous_const.add (continuous_id.smul continuous_const))).add
    ((R_continuous.comp (zarg_continuous_x p)).smul (zHess_continuous_x p))).add hR

noncomputable def localLikelihood {p : Parameter} (hp : p ∈ domain) :
    LocalLikelihood (ν := law p) (interior p hp) logDensity score hessian :=
  ⟨radius p,radius_pos hp,ball_subset hp,fun x q hq ↦ logDensity_deriv (ball_subset hp hq) x,
    fun x q hq ↦ score_deriv (ball_subset hp hq) x,
    fun x ↦ (hessian_continuousOn x).mono (ball_subset hp),
    fun q _ ↦ (hessian_continuous_x q).measurable,D p,D_integrable p p hp,
    fun x q hq ↦ norm_hessian_bound hp hq x⟩

noncomputable def densityConst (p : Parameter) : ℝ :=
  (φ 0/(p 1/2)*exp (1/2)+2*p 2*exp ((2*p 2*(2*p 1))^2/2))*
    exp (min (p 2/2) (1/(2*p 1))*(|p 0|+radius p))
noncomputable def densityRate (p : Parameter) : ℝ := min (p 2/2) (1/(2*p 1))

theorem densityConst_pos {p : Parameter} (hp : p ∈ domain) : 0 < densityConst p := by
  have hφ := phi_pos 0
  have h1 := hp.1
  have h2 := hp.2
  unfold densityConst
  positivity

theorem densityRate_pos {p : Parameter} (hp : p ∈ domain) : 0 < densityRate p := by
  unfold densityRate
  exact lt_min (half_pos hp.2) (by have h := hp.1; positivity)

theorem density_local_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (x : ℝ) :
    density q x ≤ densityConst p*exp (-densityRate p* |x|) :=
  density_box_bound (half_pos hp.1) (half_pos hp.2)
    (add_nonneg (abs_nonneg _) (radius_pos hp).le) (ball_box hp hq) x

noncomputable def densityDeriv (p : Parameter) (x : ℝ) : Parameter →L[ℝ] ℝ :=
  density p x • innerSL ℝ (score x p)
noncomputable def weightedDeriv (p : Parameter) (x : ℝ) (i : Fin 3) : Parameter →L[ℝ] ℝ :=
  density p x • (score x p i • innerSL ℝ (score x p)+(pr i).comp (hessian x p))

theorem density_deriv {p : Parameter} (hp : p ∈ domain) (x : ℝ) :
    HasFDerivAt (fun q ↦ density q x) (densityDeriv p x) p := by
  have h := (logDensity_deriv hp x).exp
  have he : exp (logDensity x p) = density p x := exp_log (density_pos hp x)
  rw [he] at h
  exact h.congr_of_eventuallyEq (Filter.Eventually.mono (isOpen_domain.mem_nhds hp)
    (fun q hq ↦ (exp_log (density_pos hq x)).symm))

theorem weighted_deriv {p : Parameter} (hp : p ∈ domain) (x : ℝ) (i : Fin 3) :
    HasFDerivAt (fun q ↦ density q x*score x q i) (weightedDeriv p x i) p := by
  have h := (density_deriv hp x).mul ((pr i).hasFDerivAt.comp p (score_deriv hp x))
  apply h.congr_fderiv
  ext v
  simp [densityDeriv,weightedDeriv,smul_apply,ContinuousLinearMap.comp_apply]
  ring

theorem densityDeriv_continuous (p : Parameter) : Continuous (densityDeriv p) := by
  unfold densityDeriv
  exact (density_continuous p).smul ((innerSL ℝ : Parameter →L[ℝ] (Parameter →L[ℝ] ℝ)).continuous.comp
    (score_continuous_x p))

theorem weightedDeriv_continuous (p : Parameter) (i : Fin 3) :
    Continuous (fun x ↦ weightedDeriv p x i) := by
  unfold weightedDeriv
  have hS := (score_continuous_x p)
  have hs : Continuous (fun x ↦ score x p i) := (pr i).continuous.comp hS
  have hi : Continuous (fun x ↦ innerSL ℝ (score x p)) :=
    (innerSL ℝ : Parameter →L[ℝ] (Parameter →L[ℝ] ℝ)).continuous.comp hS
  have hh : Continuous (fun x ↦ (pr i).comp (hessian x p)) :=
    (ContinuousLinearMap.compL ℝ Parameter Parameter ℝ (pr i)).continuous.comp (hessian_continuous_x p)
  exact (density_continuous p).smul ((hs.smul hi).add hh)

theorem densityDeriv_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (x : ℝ) :
    ‖densityDeriv q x‖ ≤ densityConst p*exp (-densityRate p* |x|)*B p x := by
  unfold densityDeriv
  rw [norm_smul,Real.norm_of_nonneg (density_pos (ball_subset hp hq) x).le,innerSL_apply_norm]
  exact mul_le_mul (density_local_bound hp hq x) (norm_score_bound hp hq x) (norm_nonneg _) (by
    have h := densityConst_pos hp; positivity)

theorem weightedDeriv_bound {p q : Parameter} (hp : p ∈ domain)
    (hq : q ∈ Metric.closedBall p (radius p)) (x : ℝ) (i : Fin 3) :
    ‖weightedDeriv q x i‖ ≤ densityConst p*exp (-densityRate p* |x|)*((B p x)^2+D p x) := by
  have hS := (PiLp.norm_apply_le (score x q) i).trans (norm_score_bound hp hq x)
  have hN := norm_score_bound hp hq x
  have hH := norm_hessian_bound hp hq x
  have hprod := mul_le_mul hS hN (norm_nonneg _) (le_trans (norm_nonneg _) hS)
  have hproj : ‖pr i‖ ≤ 1 := by
    apply ContinuousLinearMap.opNorm_le_bound _ zero_le_one
    intro v
    simpa using PiLp.norm_apply_le v i
  have hc : ‖(pr i).comp (hessian x q)‖ ≤ D p x :=
    (ContinuousLinearMap.opNorm_comp_le _ _).trans (by simpa using mul_le_mul hproj hH (norm_nonneg _) zero_le_one)
  have hsum : ‖score x q i • innerSL ℝ (score x q)+(pr i).comp (hessian x q)‖ ≤
      (B p x)^2+D p x := by
    refine (norm_add_le _ _).trans ?_
    rw [norm_smul,innerSL_apply_norm]
    nlinarith only [hprod,hc]
  unfold weightedDeriv
  rw [norm_smul,Real.norm_of_nonneg (density_pos (ball_subset hp hq) x).le]
  exact mul_le_mul (density_local_bound hp hq x) hsum (norm_nonneg _) (by have h := densityConst_pos hp; positivity)

theorem density_bound_integrable {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun x ↦ densityConst p*exp (-densityRate p* |x|)*B p x) := by
  apply ((U_pow_exp_integrable (densityRate_pos hp) 2).const_mul (densityConst p*(3*(M p)^3))).congr
  exact ae_of_all _ fun x ↦ by unfold B; ring

theorem weighted_bound_integrable {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun x ↦ densityConst p*exp (-densityRate p* |x|)*((B p x)^2+D p x)) := by
  apply ((U_pow_exp_integrable (densityRate_pos hp) 4).const_mul
    (densityConst p*((3*(M p)^3)^2+9*(M p)^6))).congr
  exact ae_of_all _ fun x ↦ by unfold B D; ring

theorem densityDeriv_integrable {p : Parameter} (hp : p ∈ domain) :
    Integrable (densityDeriv p) :=
  (density_bound_integrable hp).mono' (densityDeriv_continuous p).aestronglyMeasurable
    (ae_of_all _ fun x ↦ densityDeriv_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) x)

theorem weightedDeriv_integrable {p : Parameter} (hp : p ∈ domain) (i : Fin 3) :
    Integrable (fun x ↦ weightedDeriv p x i) :=
  (weighted_bound_integrable hp).mono' (weightedDeriv_continuous p i).aestronglyMeasurable
    (ae_of_all _ fun x ↦ weightedDeriv_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) x i)

theorem densityDeriv_integral_zero {p : Parameter} (hp : p ∈ domain) :
    (∫ x, densityDeriv p x) = 0 := by
  let S := Metric.closedBall p (radius p)
  have hS : S ∈ 𝓝 p := Metric.closedBall_mem_nhds _ (radius_pos hp)
  have h := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (μ := volume) (F := fun q x ↦ density q x) (F' := densityDeriv)
    (bound := fun x ↦ densityConst p*exp (-densityRate p* |x|)*B p x) hS
    (Eventually.of_forall fun q ↦ (density_continuous q).aestronglyMeasurable)
    (density_integrable hp) (densityDeriv_continuous p).aestronglyMeasurable
    (ae_of_all _ fun x q hq ↦ densityDeriv_bound hp hq x) (density_bound_integrable hp)
    (ae_of_all _ fun x q hq ↦ density_deriv (ball_subset hp hq) x)
  have he : (fun q ↦ ∫ x, density q x) =ᶠ[𝓝 p] fun _ ↦ (1:ℝ) := by
    filter_upwards [hS] with q hq
    exact density_normalized (ball_subset hp hq)
  exact (h.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const 1 p)

def axis (i : Fin 3) : Parameter := WithLp.toLp 2 (fun j ↦ if j=i then 1 else 0)

theorem inner_axis (v : Parameter) (i : Fin 3) : ⟪v,axis i⟫_ℝ = v i := by
  simp [PiLp.inner_apply,axis,Finset.sum_ite_eq]

theorem score_mean_coord {p : Parameter} (hp : p ∈ domain) (i : Fin 3) :
    (∫ x, score x p i ∂law p) = 0 := by
  have h := congrArg (fun f : Parameter →L[ℝ] ℝ ↦ f (axis i)) (densityDeriv_integral_zero hp)
  rw [ContinuousLinearMap.integral_apply (densityDeriv_integrable hp)] at h
  rw [law_integral hp]
  simpa [densityDeriv,smul_apply,inner_axis] using h

theorem weightedDeriv_integral_zero {p : Parameter} (hp : p ∈ domain) (i : Fin 3) :
    (∫ x, weightedDeriv p x i) = 0 := by
  let S := Metric.closedBall p (radius p)
  have hS : S ∈ 𝓝 p := Metric.closedBall_mem_nhds _ (radius_pos hp)
  have hi : Integrable (fun x ↦ density p x*score x p i) := by
    apply (density_bound_integrable hp).mono'
      ((density_continuous p).mul ((pr i).continuous.comp (score_continuous_x p))).aestronglyMeasurable
    refine ae_of_all _ fun x ↦ ?_
    change ‖density p x*score x p i‖ ≤ _
    rw [norm_mul,Real.norm_of_nonneg (density_pos hp x).le]
    exact mul_le_mul (density_local_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) x)
      ((PiLp.norm_apply_le _ _).trans (norm_score_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) x))
      (norm_nonneg _) (by have h := densityConst_pos hp; positivity)
  have h := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (μ := volume) (F := fun q x ↦ density q x*score x q i)
    (F' := fun q x ↦ weightedDeriv q x i)
    (bound := fun x ↦ densityConst p*exp (-densityRate p* |x|)*((B p x)^2+D p x)) hS
    (Eventually.of_forall fun q ↦ ((density_continuous q).mul
      ((pr i).continuous.comp (score_continuous_x q))).aestronglyMeasurable)
    hi (weightedDeriv_continuous p i).aestronglyMeasurable
    (ae_of_all _ fun x q hq ↦ weightedDeriv_bound hp hq x i) (weighted_bound_integrable hp)
    (ae_of_all _ fun x q hq ↦ weighted_deriv (ball_subset hp hq) x i)
  have he : (fun q ↦ ∫ x, density q x*score x q i) =ᶠ[𝓝 p] fun _ ↦ (0:ℝ) := by
    filter_upwards [hS] with q hq
    rw [← law_integral (ball_subset hp hq),score_mean_coord (ball_subset hp hq)]
  exact (h.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const 0 p)

theorem score_memLp {p : Parameter} (hp : p ∈ domain) (i : Fin 3) :
    MemLp (fun x ↦ score x p i) 2 (law p) :=
  (B_memLp p p hp).mono' (((pr i).continuous.comp (score_continuous_x p)).aestronglyMeasurable)
    (ae_of_all _ fun x ↦ (PiLp.norm_apply_le _ _).trans (norm_score_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) x))

theorem score_projection_memLp {p : Parameter} (hp : p ∈ domain) (v : Parameter) :
    MemLp (fun x ↦ ⟪score x p,v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (score_memLp hp i).mul_const (v i)

noncomputable def information (p : Parameter) : Matrix (Fin 3) (Fin 3) ℝ :=
  fun i j ↦ cov[fun x ↦ score x p i,fun x ↦ score x p j; law p]

theorem score_variance {p : Parameter} (hp : p ∈ domain) (v : Parameter) :
    Var[fun x ↦ ⟪score x p,v⟫_ℝ;law p] = ⟪op (information p) v,v⟫_ℝ := by
  letI := law_probability hp
  have h := score_memLp hp
  rw [← covariance_self (score_projection_memLp hp v).aemeasurable,
    real_inner_comm v (op (information p) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem score_mean {p : Parameter} (hp : p ∈ domain) (v : Parameter) :
    (∫ x, ⟪score x p,v⟫_ℝ ∂law p) = 0 := by
  letI := law_probability hp
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [integral_finsetSum]
  · simp_rw [integral_mul_const,score_mean_coord hp,zero_mul]
    simp
  · exact fun i _ ↦ ((score_memLp hp i).integrable (by norm_num)).mul_const _

theorem R_times_tendsto : Tendsto (fun z : ℝ ↦ z*R z) atTop (𝓝 0) := by
  have h := tendsto_inv_atTop_zero.const_mul (4*φ 0)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (show Tendsto (fun z : ℝ ↦ 4*φ 0/z) atTop (𝓝 0) by simpa [div_eq_mul_inv] using h)
  · filter_upwards [eventually_gt_atTop (0:ℝ)] with z hz
    exact mul_nonneg hz.le (R_pos z).le
  · filter_upwards [eventually_gt_atTop (0:ℝ)] with z hz
    have hc : 1/2 ≤ Φ z := by rw [← cdf_zero]; exact cdf_strictMono.monotone hz.le
    have hφ := phi_pos 0
    have hh : R z ≤ 2*φ 0*exp (-(z^2/2)) := by
      unfold R
      apply (div_le_iff₀ (cdf_pos z)).mpr
      rw [show φ z = φ 0*exp (-(z^2/2)) by simp [phi_formula]]
      nlinarith [mul_le_mul_of_nonneg_left hc (show 0 ≤ 2*φ 0*exp (-(z^2/2)) by positivity)]
    apply (le_div_iff₀ hz).mpr
    have h2 := mul_le_mul_of_nonneg_left hh (sq_nonneg z)
    have h3 := mul_le_mul_of_nonneg_left (gaussian_pow2 z) (show 0 ≤ 2*φ 0 by positivity)
    nlinarith only [h2,h3]

theorem R_tendsto : Tendsto R atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds R_times_tendsto
    (Eventually.of_forall fun z ↦ (R_pos z).le)
  filter_upwards [eventually_ge_atTop (1:ℝ)] with z hz
  nlinarith [mul_nonneg (sub_nonneg.mpr hz) (R_pos z).le]

theorem R_zarg_tendsto {p : Parameter} (hp : p ∈ domain) :
    Tendsto (fun x : ℝ ↦ R (zarg x p)) atTop (𝓝 0) := by
  have hc : 0 < Ccoef p := inv_pos.mpr hp.1
  have hz : Tendsto (fun x : ℝ ↦ zarg x p) atTop atTop :=
    tendsto_atTop_add_const_right _ _ (tendsto_id.atTop_mul_const hc)
  exact R_tendsto.comp hz

theorem x_R_zarg_tendsto {p : Parameter} (hp : p ∈ domain) :
    Tendsto (fun x : ℝ ↦ x*R (zarg x p)) atTop (𝓝 0) := by
  have hc : 0 < Ccoef p := inv_pos.mpr hp.1
  have hz : Tendsto (fun x : ℝ ↦ zarg x p) atTop atTop :=
    tendsto_atTop_add_const_right _ _ (tendsto_id.atTop_mul_const hc)
  have h := ((R_times_tendsto.comp hz).sub ((R_zarg_tendsto hp).const_mul (Dcoef p))).div_const (Ccoef p)
  simp only [mul_zero,sub_zero,zero_div] at h
  apply h.congr
  intro x
  simp only [Function.comp_apply]
  unfold zarg
  field_simp [hc.ne']
  ring

theorem score_projection_constant {p : Parameter} (hp : p ∈ domain) {v : Parameter} {e : ℝ}
    (h : ∀ x : ℝ, ⟪score x p,v⟫_ℝ = e) : v = 0 := by
  let a := ⟪scalarGrad Acoef p,v⟫_ℝ
  let b := ⟪scalarGrad Bcoef p,v⟫_ℝ
  let c := ⟪scalarGrad Ccoef p,v⟫_ℝ
  let d := ⟪scalarGrad Dcoef p,v⟫_ℝ
  have he (x : ℝ) : a+x*b+R (zarg x p)*(x*c+d) = e := by
    have hh := h x
    simp [score,zGrad,inner_add_left,real_inner_smul_left] at hh
    dsimp [a,b,c,d]
    linarith only [hh]
  have hR : Tendsto (fun x : ℝ ↦ R (zarg x p)*(x*c+d)) atTop (𝓝 0) := by
    have hh := ((x_R_zarg_tendsto hp).mul_const c).add ((R_zarg_tendsto hp).mul_const d)
    simp only [zero_mul,add_zero] at hh
    apply hh.congr
    intro x
    ring
  have hB : Tendsto (fun x : ℝ ↦ x*b) atTop (𝓝 (e-a)) := by
    have hh := hR.const_sub (e-a)
    simp only [sub_zero] at hh
    apply hh.congr
    intro x
    linarith [he x]
  have hb : b = 0 := by
    by_contra hne
    rcases lt_or_gt_of_ne hne with hn|hn
    · exact not_tendsto_nhds_of_tendsto_atBot (tendsto_id.atTop_mul_const_of_neg hn) _ hB
    · exact not_tendsto_nhds_of_tendsto_atTop (tendsto_id.atTop_mul_const hn) _ hB
  have ha : a = e := by
    have hh := tendsto_nhds_unique hB (show Tendsto (fun x : ℝ ↦ x*b) atTop (𝓝 0) by simp [hb])
    linarith
  have hh (x : ℝ) : x*c+d=0 := by
    have he' := he x
    rw [ha,hb,mul_zero,add_zero] at he'
    exact (mul_eq_zero.mp (by linarith only [he'] : R (zarg x p)*(x*c+d)=0)).resolve_left (R_pos _).ne'
  have hd : d = 0 := by simpa using hh 0
  have hc : c = 0 := by simpa [hd] using hh 1
  obtain ⟨haC,hbC,hcC,hdC⟩ := coef_contDiff
  have hB' := (grad_deriv hbC hp).unique ((pr 2).hasFDerivAt (x := p)).neg
  have hBv := congrArg (fun L : Parameter →L[ℝ] ℝ ↦ L v) hB'
  have hv2 : v 2=0 := by
    change b = -(v 2) at hBv
    linarith
  have hC' := (grad_deriv hcC hp).unique
    ((hasDerivAt_inv hp.1.ne').comp_hasFDerivAt p ((pr 1).hasFDerivAt))
  have hCv := congrArg (fun L : Parameter →L[ℝ] ℝ ↦ L v) hC'
  have hv1 : v 1=0 := by
    change c = -(p 1^2)⁻¹*v 1 at hCv
    rw [hc] at hCv
    exact (mul_eq_zero.mp hCv.symm).resolve_left (neg_ne_zero.mpr (inv_ne_zero (pow_ne_zero _ hp.1.ne')))
  have h0 := (pr 0).hasFDerivAt (x := p)
  have h1 := (pr 1).hasFDerivAt (x := p)
  have h2 := (pr 2).hasFDerivAt (x := p)
  have hD' := (h0.neg.mul ((hasDerivAt_inv hp.1.ne').comp_hasFDerivAt p h1)).sub (h2.mul h1)
  have hD'' := hD'.congr_of_eventuallyEq (show Dcoef =ᶠ[𝓝 p] _ from
    Eventually.of_forall fun q ↦ by simp [Dcoef,div_eq_mul_inv,Function.comp_apply])
  have hDv := congrArg (fun L : Parameter →L[ℝ] ℝ ↦ L v) ((grad_deriv hdC hp).unique hD'')
  have hv0 : v 0 = 0 := by
    change d = (-p 0)*(-(p 1^2)⁻¹*v 1)+(p 1)⁻¹*(-v 0)-(p 2*v 1+p 1*v 2) at hDv
    simp [hd,hv1,hv2] at hDv
    exact hDv.resolve_left hp.1.ne'
  ext i
  fin_cases i <;> assumption

theorem information_posDef {p : Parameter} (hp : p ∈ domain) : (information p).PosDef := by
  letI := law_probability hp
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let v : Parameter := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun t ↦ ⟪score t p,v⟫_ℝ;law p] by
    rw [score_variance hp v,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp hp v) hzero
  have hac : volume ≪ law p := by
    unfold law
    exact withDensity_absolutelyContinuous' (density_continuous p).measurable.ennreal_ofReal.aemeasurable
      (ae_of_all _ fun x ↦ (ENNReal.ofReal_pos.mpr (density_pos hp x)).ne')
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    ((score_continuous_x p).inner continuous_const) continuous_const
  have h (t : ℝ) : ⟪score t p,v⟫_ℝ = ∫ x, ⟪score x p,v⟫_ℝ ∂law p := congrFun he t
  exact hx (congrArg WithLp.ofLp (score_projection_constant hp h))

theorem scoreMoments {p : Parameter} (hp : p ∈ domain) :
    ScoreMoments (law p) (fun x ↦ score x p) (information p) :=
  ⟨information_posDef hp,(score_continuous_x p).measurable,score_projection_memLp hp,score_mean hp,score_variance hp⟩

noncomputable def hessianMatrix (x : ℝ) (p : Parameter) : Matrix (Fin 3) (Fin 3) ℝ :=
  fun i j ↦ hessian x p (axis j) i

theorem axis_norm (j : Fin 3) : ‖axis j‖ = 1 := by
  fin_cases j <;> simp [axis,EuclideanSpace.norm_eq,Fin.sum_univ_three]

theorem hessian_entry_integrable {p : Parameter} (hp : p ∈ domain) (i j : Fin 3) :
    Integrable (fun x ↦ hessianMatrix x p i j) (law p) := by
  have hc : Continuous (fun x ↦ hessianMatrix x p i j) :=
    (pr i).continuous.comp ((ContinuousLinearMap.apply ℝ Parameter (axis j)).continuous.comp
      (hessian_continuous_x p))
  apply (D_integrable p p hp).mono' hc.aestronglyMeasurable
  refine ae_of_all _ fun x ↦ ?_
  exact (PiLp.norm_apply_le _ _).trans ((ContinuousLinearMap.le_opNorm _ _).trans
    (by rw [axis_norm,mul_one]; exact norm_hessian_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) x))

theorem hessian_entry_mean {p : Parameter} (hp : p ∈ domain) (i j : Fin 3) :
    (∫ x, hessianMatrix x p i j ∂law p) = -(information p i j) := by
  letI := law_probability hp
  have h := congrArg (fun f : Parameter →L[ℝ] ℝ ↦ f (axis j)) (weightedDeriv_integral_zero hp i)
  rw [ContinuousLinearMap.integral_apply (weightedDeriv_integrable hp i)] at h
  have he (x : ℝ) : weightedDeriv p x i (axis j) =
      density p x*(score x p i*score x p j+hessianMatrix x p i j) := by
    change density p x*(score x p i*⟪score x p,axis j⟫_ℝ + hessian x p (axis j) i) = _
    rw [inner_axis,hessianMatrix]
  simp_rw [he] at h
  rw [← law_integral hp] at h
  have hc := covariance_eq_sub (score_memLp hp i) (score_memLp hp j)
  rw [score_mean_coord hp i,score_mean_coord hp j,zero_mul,sub_zero] at hc
  change information p i j = (∫ x, score x p i * score x p j ∂law p) at hc
  have hsum : (∫ x, score x p i * score x p j + hessianMatrix x p i j ∂law p) =
      (∫ x, score x p i * score x p j ∂law p) + ∫ x, hessianMatrix x p i j ∂law p :=
    integral_add ((score_memLp hp i).integrable_mul (score_memLp hp j))
      (hessian_entry_integrable hp i j)
  rw [hsum,← hc] at h
  change information p i j + (∫ x, hessianMatrix x p i j ∂law p) = 0 at h
  linarith

theorem hessian_coord (p : Parameter) (x : ℝ) (v : Parameter) (i : Fin 3) :
    hessian x p v i = ∑ j : Fin 3, hessianMatrix x p i j*v j := by
  have hv : v = ∑ j : Fin 3, v j • axis j := by
    ext j
    simp [axis,Finset.sum_apply,Finset.sum_ite_eq]
  conv_lhs => rw [hv]
  simp [hessianMatrix,mul_comm,Finset.sum_apply]

theorem op_apply (A : Matrix (Fin 3) (Fin 3) ℝ) (v : Parameter) (i : Fin 3) :
    (op A v) i = ∑ j : Fin 3, A i j*v j := by
  rw [show (op A v) i = (A *ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
  rfl

theorem mean_hessian {p : Parameter} (hp : p ∈ domain) :
    (∫ x, hessian x p ∂law p) = -op (information p) := by
  have hi : Integrable (fun x ↦ hessian x p) (law p) :=
    (D_integrable p p hp).mono' (hessian_continuous_x p).aestronglyMeasurable
      (ae_of_all _ fun x ↦ norm_hessian_bound hp (Metric.mem_closedBall_self (radius_pos hp).le) x)
  apply ContinuousLinearMap.ext
  intro v
  ext i
  let ev : (Parameter →L[ℝ] Parameter) →L[ℝ] ℝ := (pr i).comp (ContinuousLinearMap.apply ℝ Parameter v)
  change ev (∫ x, hessian x p ∂law p) = _
  rw [← ev.integral_comp_comm hi]
  change (∫ x, hessian x p v i ∂law p) = _
  simp_rw [hessian_coord]
  rw [integral_finsetSum _ (fun j _ ↦ (hessian_entry_integrable hp i j).mul_const _)]
  simp_rw [integral_mul_const,hessian_entry_mean hp]
  simp [op_apply,Finset.sum_neg_distrib,neg_mul]

theorem confined {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p)) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      (domain \ Metric.closedBall p (radius p)) δ := by
  obtain ⟨δ,hδ,h⟩ := excludes_away hp sample (radius p) (radius_pos hp)
  refine ⟨δ,hδ,h.mono ?_ le_rfl⟩
  intro q hq
  exact ⟨hq.1,le_of_lt (lt_of_not_ge hq.2)⟩

theorem compact_separation {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      (Metric.closedBall p (radius p) ∩ {q | ε ≤ dist q p}) δ := by
  obtain ⟨δ,hδ,h⟩ := excludes_away hp sample ε hε
  exact ⟨δ,hδ,h.mono (fun q hq ↦ ⟨ball_subset hp hq.1,hq.2⟩) le_rfl⟩

theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter) (hm : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p := by
  apply consistent_of_positive_excludes m (K := Metric.closedBall p (radius p))
    (slack := fun _ _ ↦ 0) (confined hp sample) (compact_separation hp sample)
    (by rw [tendstoInMeasure_iff_dist]; intro ε hε; simp [not_le.mpr hε])
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ measure_mono ?_
  intro ω hω hfit
  apply hω
  refine ⟨hfit.1,?_⟩
  unfold meanGap empiricalMean
  change (n:ℝ)⁻¹ * sampleLogLikelihood sample logDensity n ω p -
    (n:ℝ)⁻¹ * sampleLogLikelihood sample logDensity n ω (m.estimate n ω) ≤ _
  exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left (hfit.2 hp) (by positivity))

/-- All-free EMG at every finite interior truth, in reported location,
Gaussian scale and positive exponential rate. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter) (hm : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  letI := law_probability hp
  have hc := consistent hp sample m hm
  have hs := scoreMoments hp
  have h := (localLikelihood hp).efficient m hs.posDef (mean_hessian hp)
    hs.measurable_score hs.square_integrable hs.centered hs.variance hc hm.tendsto_failure_isMaxOn
  exact ⟨hc,h.2⟩

theorem held_mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p)) (e : Fin k ↪ Fin 3)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  letI := law_probability hp
  exact Held.coordinate_mle_limit_confined (localLikelihood hp) (mean_hessian hp) (scoreMoments hp)
    (confined hp sample) (compact_separation hp sample) e m hm


end Asymptotics.EMGRegular
end
