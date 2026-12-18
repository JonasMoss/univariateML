module

public import Asymptotics.Families.TukeyFractionalFixed
public import Asymptotics.Edge.TwoEndpoint
import all Asymptotics.Families.TukeyBoundedCap
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyShapeTransfer
import all Asymptotics.Families.TukeyFractionalLocation
import all Asymptotics.Families.TukeyLambdaBase
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian
import all Asymptotics.Endpoint.PowerBeta
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint physical likelihood ratios for fractional Tukey trials

The support decision and the two log increments give a multiplicative
comparison, also when the proxy vanishes. Tightness transfers this to
an additive error for each coordinate of a finite list.

## Deviations

Endpoint tests are fixed and shape coordinates may converge deterministically.
The sample follows the normalized truth on (0,2). Invalid parameter
trials are assigned zero, which affects only finitely many sample sizes
for these tests. This is finite-dimensional convergence.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.Endpoint Asymptotics.Edge.Window
namespace Asymptotics.TukeyLambdaRegular.Fractional
open MovingShape

attribute [local instance] poissonLaw_probability
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {l : ℝ} {m : ℕ}

open Classical in
/-- Physical likelihood ratio on observations from the true support.
A contact has zero likelihood in the fractional family. -/
def trial (l t L R : ℝ) {n : ℕ} (x : Fin n → ℝ) :=
  if (t ∈ Ioo (0 : ℝ) 1 ∧ 0 < 1 + (L + R) / 2) ∧ (∀ i, x i ∈ Ioo (-L) (2 + R)) then
    exp (∑ i, (log (density (x i) (param L R t)) - log (density (x i) (subuniformParam l))))
  else 0

/-- Inverse affine coordinates with a root-n shape perturbation. -/
def physicalRatio (s : IIDSample P (law (subuniformParam l))) (u v z : ℝ) (n : ℕ) (w : Ω) :=
  let r := Edge.scale 1 (1 / l) n
  let a := 1 - (u + v) / 2 / r
  trial l (l + z / √(n : ℝ)) (u / (r * a)) (v / (r * a)) (fun i : Fin n ↦ s.obs i w)

private theorem trial_measurable (h0 : 0 < l) (h1 : l < 1) (t L R : ℝ) (n : ℕ) :
    Measurable (trial l t L R (n:=n)) := by
  classical
  unfold trial
  by_cases h : t ∈ Ioo (0 : ℝ) 1 ∧ 0 < 1+(L+R)/2
  · have hp : param L R t ∈ wideDomain := ⟨mul_pos h.1.1 h.2,h.1.2.le⟩
    have ht := fitted_density_measurable hp
    have hs := fitted_density_measurable (subuniformParam_cap h0 h1).1
    have hm : MeasurableSet {x : Fin n → ℝ | ∀ i, x i ∈ Ioo (-L) (2+R)} := by
      simp only [ofPred_forall]
      exact MeasurableSet.iInter fun i ↦ (measurable_pi_apply i) measurableSet_Ioo
    simp only [h,true_and]
    apply Measurable.ite hm _ measurable_const
    exact (Finset.measurable_fun_sum _ fun i _ ↦
      (ht.comp (measurable_pi_apply i)).log.sub (hs.comp (measurable_pi_apply i)).log).exp
  · simp only [h,false_and,ite_false]
    exact measurable_const

private theorem scaled_shift (h0 : 0 < l) (h1 : l < 1) (D u : ℝ) {δ : ℝ} (hd : 0 < δ) :
    let r := Edge.scale 1 (1/l)
    ∀ᶠ n in atTop, |r n * (u/(r n*(1-D/r n))) - u| ≤ δ := by
  intro r
  let := boundedCap_probability h1 (subuniformParam_cap h0 h1)
  have h := (subuniform_edge_law h0 h1).1
  have ha : Tendsto (fun n ↦ 1-D/r n) atTop (𝓝 1) := by
    simpa [r,div_eq_mul_inv] using
      (tendsto_const_nhds (x:=(1:ℝ))).sub ((Edge.scale_tendsto h).inv_tendsto_atTop.const_mul D)
  have hu : Tendsto (fun n ↦ u/(1-D/r n)) atTop (𝓝 u) := by
    simpa using! (tendsto_const_nhds (x:=u)).div ha one_ne_zero
  filter_upwards [Metric.tendsto_nhds.mp hu δ hd,eventually_gt_atTop (0:ℕ)] with n hn hn'
  have hr : 0 < r n := Edge.scale_pos h hn'
  rw [div_mul_eq_div_div,←mul_div_assoc,mul_div_cancel₀ _ hr.ne']
  simpa [Real.dist_eq] using hn.le

omit [IsProbabilityMeasure P] in
private theorem trial_split (s : IIDSample P (law (subuniformParam l))) (u v z : ℝ)
    (n : ℕ) (w : Ω) :
    let r := Edge.scale 1 (1/l) n
    let a := 1-(u+v)/2/r
    let L := u/(r*a)
    let R := v/(r*a)
    let t := l+z/√(n:ℝ)
    let x := fun i : Fin n ↦ s.obs i w
    (∑ i, (log (density (x i) (param L R t)) - log (density (x i) (subuniformParam l)))) =
      fixedGain s u v n w + gain l t L R x := by
  intro r a L R t x
  have he : fixedGain s u v n w =
      ∑ i, (log (density (x i) (param L R l)) - log (density (x i) (subuniformParam l))) :=
    (Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ log (density (s.obs i w) (param L R l)) -
      log (density (s.obs i w) (subuniformParam l))) n).symm
  rw [he,gain,←Finset.sum_add_distrib]
  exact Finset.sum_congr rfl fun i _ ↦ by ring


private theorem physical_comparison (hl : 1 / 2 < l) (h1 : l < 1)
    (s : IIDSample P (law (subuniformParam l))) (u v z : Fin m → ℝ) (q : ℕ → Fin m → ℝ)
    (hq : Tendsto q atTop (𝓝 z)) (i : Fin m) (ε : ℝ) (hε : 0 < ε) :
    let h0 : 0 < l := by linarith
    Tendsto (fun n ↦ P {w | ¬ ∃ e : ℝ, |e| < ε ∧ physicalRatio s (u i) (v i) (q n i) n w =
      factor h0 (q n) (data h0 h1 s u v n w) i * exp e}) atTop (𝓝 0) := by
  classical
  intro h0
  suffices h : Tendsto (fun n ↦ P.real {w | ¬ ∃ e : ℝ, |e| < ε ∧
      physicalRatio s (u i) (v i) (q n i) n w =
      factor h0 (q n) (data h0 h1 s u v n w) i * exp e}) atTop (𝓝 0) by
    have ht := ENNReal.tendsto_ofReal h
    rw [ENNReal.ofReal_zero] at ht
    exact ht.congr fun _ ↦ ofReal_measureReal (measure_ne_top _ _)
  let r := Edge.scale 1 (1/l)
  let D := (u i+v i)/2
  let t := subuniformReflectedSample h0 h1 s
  rw [tendsto_order]
  refine ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le measureReal_nonneg,?_⟩
  intro ρ hρ
  have hp : 0 < ρ/3 := by positivity
  have he : 0 < ε/3 := by positivity
  obtain ⟨δ,hd,hshape⟩ :=
    test_probability hl h1 s (u i) (v i) (K:=|z i|+1) (by positivity) he hp
  have hzi := ((tendsto_pi_nhds.mp hq) i).abs
  filter_upwards [hshape,(fixed_remainder hl h1 s (u i) (v i) he).eventually (gt_mem_nhds hp),
    scaled_shift h0 h1 D (u i) hd.1,scaled_shift h0 h1 D (v i) hd.1,
    hzi.eventually (gt_mem_nhds (show |z i| < |z i| + 1 by linarith))]
    with n hS hF hL hR hz
  refine lt_of_le_of_lt ?_ ((add_le_add hS hF.le).trans_lt (by linarith))
  refine le_trans (measureReal_mono ?_) (measureReal_union_le _ _)
  intro w hw
  by_contra hh
  obtain ⟨hT,hE⟩ := not_or.mp hh
  have ht : Test h0 s (u i) (v i) (|z i|+1) δ (ε/3) n w := not_not.mp hT
  let L := u i/(r n*(1-D/r n))
  let R := v i/(r n*(1-D/r n))
  let b := l + q n i/√(n:ℝ)
  let x := fun j : Fin n ↦ s.obs j w
  obtain ⟨hb,hmem,hg⟩ := ht (q n i) L R hz.le hL hR
  let ok := Edge.feasible (r n) n (fun j ↦ s.obs j w) (u i) ∧
    Edge.feasible (r n) n (fun j ↦ 2-s.obs j w) (v i)
  apply hw
  rw [factor_eq]
  change ∃ e : ℝ, |e| < ε ∧ trial l b L R x =
    (if ok then exp (sampleLog 1 (1/l) s (u i) n w + sampleLog 1 (1/l) t (v i) n w +
      shapeQuadratic h0 s n w (q n i)) else 0) * exp e
  by_cases hok : ok
  · have he' : |fixedGain s (u i) (v i) n w - sampleLog 1 (1/l) s (u i) n w -
        sampleLog 1 (1/l) t (v i) n w| < ε/3 :=
      lt_of_not_ge fun h ↦ hE ⟨hok,h⟩
    have hg' := hg hok
    refine ⟨(fixedGain s (u i) (v i) n w - sampleLog 1 (1/l) s (u i) n w -
      sampleLog 1 (1/l) t (v i) n w) + (gain l b L R x - shapeQuadratic h0 s n w (q n i)),
      (abs_add_le _ _).trans_lt ((add_lt_add_of_lt_of_le he' hg').trans (by linarith)),?_⟩
    rw [trial,ite_eq_left ⟨hb,hmem.mpr hok⟩,ite_eq_left hok,← exp_add,
      trial_split s (u i) (v i) (q n i) n w]
    change exp (fixedGain s (u i) (v i) n w + gain l b L R x) = _
    congr 1
    ring
  · exact ⟨0,by simpa using hε,by
      rw [trial,ite_eq_right (fun h ↦ hok (hmem.mp h.2)),ite_eq_right hok,zero_mul]⟩

/-- Joint physical likelihood ratios for converging sequences of
root-n shape coordinates, including those forced by holding scale. -/
theorem physical_likelihood_moving (hl : 1 / 2 < l) (h1 : l < 1)
    (s : IIDSample P (law (subuniformParam l))) (u v z : Fin m → ℝ)
    (q : ℕ → Fin m → ℝ) (hq : Tendsto q atTop (𝓝 z)) :
    let h0 : 0 < l := by linarith
    TendstoInDistribution (fun n w i ↦ physicalRatio s (u i) (v i) (q n i) n w) atTop
      (fun w : Space ↦ fun i ↦ poissonLikelihoodLimit (1/l) w.1 (u i) *
        poissonLikelihoodLimit (1/l) w.2.1 (v i) *
        exp (z i*w.2.2 - info l h0*(z i)^2/2))
      (fun _ ↦ P) (experiment h0) := by
  intro h0
  let g := fun p : Record (Fin m) × (Fin m → ℝ) ↦ factor h0 p.2 p.1
  have hg : Continuous g := by
    unfold g factor Edge.Window.ratio
    fun_prop
  have hq' : TendstoInMeasure P (fun n _ ↦ q n) atTop (fun _ ↦ z) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const) (ae_of_all _ fun _ ↦ hq)
  have h := (records_joint hl h1 s u v).continuous_comp_prodMk_of_tendstoInMeasure_const
    hg hq' (fun _ ↦ aemeasurable_const)
  have heq : (fun w ↦ g (limit l u v w,z)) = fun w : Space ↦ fun i ↦
      poissonLikelihoodLimit (1/l) w.1 (u i) * poissonLikelihoodLimit (1/l) w.2.1 (v i) *
        exp (z i*w.2.2 - info l h0*(z i)^2/2) := by
    funext w i
    simp only [g,factor,limit,ratio_limit]
  change TendstoInDistribution (fun n w ↦ factor h0 (q n) (data h0 h1 s u v n w))
    atTop (fun w ↦ g (limit l u v w,z)) (fun _ ↦ P) (experiment h0) at h
  rw [heq] at h
  refine tendstoInDistribution_of_tendstoInMeasure_sub _ _ h ?_ ?_
  · apply Edge.TwoEndpoint.finite_error
    intro i
    exact Edge.TwoEndpoint.ratio_error
      (boundedInProbability_of_limit (h.continuous_comp (continuous_apply i)))
      (physical_comparison hl h1 s u v z q hq i)
  · intro n
    apply AEMeasurable.of_eval
    intro i
    have hx : AEMeasurable (fun w (j : Fin n) ↦ s.obs j w) P :=
      AEMeasurable.of_eval fun j ↦ (s.law j).aemeasurable
    exact (trial_measurable h0 h1 _ _ _ n).comp_aemeasurable hx

/-- Finite lists of actual likelihood ratios converge jointly to two
independent compensated Poisson factors times a common Gaussian factor. -/
theorem physical_likelihood (hl : 1 / 2 < l) (h1 : l < 1)
    (s : IIDSample P (law (subuniformParam l))) (u v z : Fin m → ℝ) :
    let h0 : 0 < l := by linarith
    TendstoInDistribution (fun n w i ↦ physicalRatio s (u i) (v i) (z i) n w) atTop
      (fun w : Space ↦ fun i ↦ poissonLikelihoodLimit (1/l) w.1 (u i) *
        poissonLikelihoodLimit (1/l) w.2.1 (v i) *
        exp (z i*w.2.2 - info l h0*(z i)^2/2))
      (fun _ ↦ P) (experiment h0) := by
  exact physical_likelihood_moving hl h1 s u v z (fun _ ↦ z) tendsto_const_nhds

/-- Holding scale forces the trial shape to be l times the affine slope.
Only the two Poisson factors survive on this plane. -/
theorem held_scale_likelihood (hl : 1 / 2 < l) (h1 : l < 1)
    (s : IIDSample P (law (subuniformParam l))) (u v : Fin m → ℝ) :
    let h0 : 0 < l := by linarith
    TendstoInDistribution (fun n w i ↦
      let r := Edge.scale 1 (1/l) n
      let a := 1 - (u i + v i) / 2 / r
      trial l (l*a) (u i / (r*a)) (v i / (r*a)) (fun j : Fin n ↦ s.obs j w)) atTop
      (fun w : Space ↦ fun i ↦ poissonLikelihoodLimit (1/l) w.1 (u i) *
        poissonLikelihoodLimit (1/l) w.2.1 (v i))
      (fun _ ↦ P) (experiment h0) := by
  intro h0
  let D := fun i ↦ (u i + v i) / 2
  let r := Edge.scale 1 (1/l)
  let q := fun (n : ℕ) i ↦ √(n : ℝ) * ((-l*D i)/r n)
  have hq : Tendsto q atTop (𝓝 0) := by
    apply tendsto_pi_nhds.mpr
    intro i
    have h : Tendsto (fun n ↦ |q n i|) atTop (𝓝 0) := by
      simp only [q,abs_mul (√(_ : ℝ)),abs_of_nonneg (sqrt_nonneg _)]
      exact speed hl (-l*D i)
    have h' := h.neg
    rw [neg_zero] at h'
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le h' h
      (fun _ ↦ neg_abs_le _) (fun _ ↦ le_abs_self _)
  have ht (n : ℕ) (i : Fin m) : l + q n i / √(n : ℝ) = l * (1-D i/r n) := by
    by_cases hn : n = 0
    · subst n
      have hr : r 0 = 0 := by
        simp [r,Edge.scale,Real.zero_rpow h0.ne']
      simp [q,hr]
    have hs : 0 < √(n : ℝ) := by positivity
    unfold q
    rw [mul_div_cancel_left₀ _ hs.ne']
    ring
  have h := physical_likelihood_moving hl h1 s u v 0 q hq
  simp only [physicalRatio,Pi.zero_apply,zero_mul,zero_pow (by decide : 2 ≠ 0),mul_zero,
    zero_div,sub_zero,exp_zero,mul_one,ht] at h
  exact h

end Asymptotics.TukeyLambdaRegular.Fractional
