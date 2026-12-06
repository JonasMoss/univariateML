module
public import Asymptotics.Families.LeftEMGNormalMgf
public import Asymptotics.Families.LeftHuberNormalMoments
import Mathlib.Analysis.Calculus.MeanValue
import Mathlib.MeasureTheory.Integral.Gamma
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftEMGMillsRefined
open UnivariateML.SkewLSGaussian

theorem exp_neg_quad (u : ℝ) (hu : 0≤u) :
    0≤exp (-u)-1+u ∧ exp (-u)-1+u≤u^2/2 := by
  have hl := add_one_le_exp (-u)
  refine ⟨by linarith,?_⟩
  let f (t : ℝ) := t^2/2-(exp (-t)-1+t)
  have hd (t : ℝ) : HasDerivAt f (t+exp (-t)-1) t := by
    have H := ((hasDerivAt_pow 2 t).div_const 2).sub
      ((((hasDerivAt_id t).neg.exp).sub_const 1).add (hasDerivAt_id t))
    convert H using 1
    · rfl
    · simp; ring
  have hm : MonotoneOn f (Ici 0) := by
    apply monotoneOn_of_deriv_nonneg (convex_Ici _) (fun t _ ↦ (hd t).continuousAt.continuousWithinAt)
    · intro t ht
      exact (hd t).differentiableAt.differentiableWithinAt
    · intro t ht
      rw [(hd t).deriv]
      linarith [add_one_le_exp (-t)]
  have H := hm (show (0:ℝ)∈Ici 0 from le_rfl) hu hu
  simp [f] at H
  linarith

noncomputable def millsRatio (y : ℝ) := y*exp (y^2/2)*Φ (-y)*sqrt (2*π)

theorem mills_integral {y : ℝ} (hy : 0<y) :
    millsRatio y=∫ u in Ioi (0:ℝ),exp (-u-u^2/(2*y^2)) := by
  rw [millsRatio,cdf_integral]
  have hneg := integral_comp_neg_Ioi y φ
  have hφ (x : ℝ) : φ (-x)=φ x := by rw [phi_formula,phi_formula,neg_sq]
  simp_rw [hφ] at hneg
  rw [← hneg]
  have hshift : (∫ x in Ioi y,φ x)=∫ t in Ioi (0:ℝ),φ (t+y) := by
    have H := (measurePreserving_add_right (volume : Measure ℝ) y).integral_comp
      (Homeomorph.addRight y).measurableEmbedding ((Ioi y).indicator φ)
    rw [← integral_indicator measurableSet_Ioi,← integral_indicator measurableSet_Ioi,← H]
    apply integral_congr_ae
    apply ae_of_all
    intro t
    change (Ioi y).indicator φ (t+y)=(Ioi (0:ℝ)).indicator (fun t ↦ φ (t+y)) t
    by_cases ht : 0<t
    · rw [indicator_of_mem (show t+y∈Ioi y from lt_add_of_pos_left _ ht),indicator_of_mem ht]
    · rw [indicator_of_notMem (show t+y∉Ioi y from fun h ↦ ht (by linarith [show y<t+y from h])),indicator_of_notMem ht]
  rw [hshift]
  let f (u : ℝ) := exp (-u-u^2/(2*y^2))
  have H := integral_comp_mul_left_Ioi f 0 hy
  simp only [mul_zero,smul_eq_mul] at H
  have he (t : ℝ) : φ (t+y)=exp (-y^2/2)/sqrt (2*π)*f (y*t) := by
    rw [phi_formula]
    unfold f
    rw [div_mul_eq_mul_div,one_mul,div_mul_eq_mul_div,← exp_add]
    congr 2
    field_simp [hy.ne']
    ring
  simp_rw [he,integral_const_mul,H]
  have hS : sqrt (2*π)≠0 := (sqrt_pos.mpr (by positivity [Real.pi_pos])).ne'
  rw [show exp (-y^2/2)=(exp (y^2/2))⁻¹ by rw [← exp_neg]; congr 1 <;> ring]
  have hE : (∫ x in Ioi (0:ℝ),f x)=∫ u in Ioi (0:ℝ),exp (-u-u^2/(2*y^2)) := rfl
  rw [← hE]
  field_simp [hy.ne',hS,exp_ne_zero _]

theorem refined_bound {y : ℝ} (hy : 0<y) :
    0≤millsRatio y-1+y⁻¹^2 ∧ millsRatio y-1+y⁻¹^2≤3*y⁻¹^4 := by
  let μ := volume.restrict (Ioi (0:ℝ))
  let f (u : ℝ) := exp (-u-u^2/(2*y^2))
  let g (u : ℝ) := exp (-u)
  let e (u : ℝ) := u^2/(2*y^2)
  have hg : Integrable g μ := by
    simpa [g,μ,IntegrableOn] using integrableOn_exp_mul_Ioi (a:=(-1:ℝ)) (by norm_num) 0
  have hf : Integrable f μ := hg.mono' (by unfold f; exact (show Continuous (fun u : ℝ ↦ exp (-u-u^2/(2*y^2))) by fun_prop).aestronglyMeasurable)
    (ae_of_all _ fun u ↦ by unfold f g; rw [Real.norm_of_nonneg (exp_pos _).le]; exact exp_le_exp.mpr (sub_le_self _ (by positivity)))
  have hk (k : ℕ) : Integrable (fun u : ℝ ↦ u^k*exp (-u)) μ := by
    apply ((Burr.integrable_abs_pow_exp k (by norm_num : 0<(1:ℝ))).integrableOn
      (s:=Ioi (0:ℝ))).congr_fun _ measurableSet_Ioi
    intro u hu
    simp [abs_of_pos hu]
  have hE : Integrable (fun u ↦ g u*e u) μ := by
    apply ((hk 2).const_mul (1/(2*y^2))).congr
    exact ae_of_all _ fun _ ↦ by unfold g e; ring
  have hQ : Integrable (fun u ↦ g u*(e u)^2/2) μ := by
    apply ((hk 4).const_mul (1/(8*y^4))).congr
    exact ae_of_all _ fun _ ↦ by unfold g e; ring
  let R (u : ℝ) := f u-g u+g u*e u
  have hR : Integrable R μ := (hf.sub hg).add hE
  have hpoint (u : ℝ) : 0≤R u ∧ R u≤g u*(e u)^2/2 := by
    have H := exp_neg_quad (e u) (by unfold e; positivity)
    have he : R u=g u*(exp (-e u)-1+e u) := by unfold R f g e; rw [sub_eq_add_neg (-u),exp_add]; ring
    rw [he]
    exact ⟨mul_nonneg (exp_pos _).le H.1,(mul_le_mul_of_nonneg_left H.2 (exp_pos _).le).trans_eq (by ring)⟩
  have h0 : 0≤∫ u,R u ∂μ := integral_nonneg fun u ↦ (hpoint u).1
  have h1 := integral_mono hR hQ (fun u ↦ (hpoint u).2)
  have hgval : (∫ u,g u ∂μ)=1 := by simpa [g,μ] using integral_exp_mul_Ioi (a:=(-1:ℝ)) (by norm_num) 0
  have hEval : (∫ u,g u*e u ∂μ)=y⁻¹^2 := by
    have H := integral_rpow_mul_exp_neg_rpow (p:=1) (q:=2) (by norm_num) (by norm_num)
    norm_num [Real.Gamma_nat_eq_factorial] at H
    simp_rw [show ∀ u:ℝ,g u*e u=(1/(2*y^2))*(u^2*exp (-u)) by intro u; unfold g e; ring,integral_const_mul]
    change 1/(2*y^2)*(∫ u in Ioi (0:ℝ),u^2*exp (-u))=_
    rw [H]
    ring
  have hQval : (∫ u,g u*(e u)^2/2 ∂μ)=3*y⁻¹^4 := by
    have H := integral_rpow_mul_exp_neg_rpow (p:=1) (q:=4) (by norm_num) (by norm_num)
    norm_num [Real.Gamma_nat_eq_factorial] at H
    simp_rw [show ∀ u:ℝ,g u*(e u)^2/2=(1/(8*y^4))*(u^4*exp (-u)) by intro u; unfold g e; ring,integral_const_mul]
    change 1/(8*y^4)*(∫ u in Ioi (0:ℝ),u^4*exp (-u))=_
    rw [H]
    ring
  have hRval : (∫ u,R u ∂μ)=millsRatio y-1+y⁻¹^2 := by
    unfold R
    rw [integral_add (f:=fun u ↦ f u-g u) (hf.sub hg) hE,integral_sub hf hg,hgval,hEval,mills_integral hy]
  rw [hRval] at h0 h1
  rw [hQval] at h1
  exact ⟨h0,h1⟩

#print axioms refined_bound
end Asymptotics.LeftEMGMillsRefined
