module

public import Asymptotics.Basic.ScoreCovariance
public import Asymptotics.Families.TukeySeamMoments
public import Asymptotics.Families.TukeySeamLikelihood
public import Asymptotics.Families.TukeyLambdaHeld
import all Asymptotics.Families.TukeyBoundedCap

set_option linter.style.header false

/-! # Fisher information and the Tukey score CLT through shape zero

The ambient derivative exists at every interior observation. Its covariance
is positive definite below shape one half, even at the fitted lower bound.
Every coordinate restriction inherits the corresponding principal block.

## Deviations

This is the CLT for the score at truth. A limit for a fitted parameter
also needs a likelihood approximation and control of its maximizers.
In particular, a binding shape constraint affects the fit, not this CLT.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped InnerProductSpace
namespace Asymptotics.TukeyLambdaRegular.Seam

variable {p : V}

theorem log_fderiv_physical (hs : 0 < p 1) (hl : p 2 < 1) {u : ℝ} (hu : u ∈ Ioo (0 : ℝ) 1) :
    HasFDerivAt (fun q ↦ log (density (physical p u) q))
      (innerSL ℝ (gradient p (physical p u))) p := by
  have h : DifferentiableAt ℝ (fun q ↦ log (density (physical p u) q)) p := by
    have hpair : DifferentiableAt ℝ (fun q : V ↦ (q, physical p u)) p :=
      differentiableAt_id.prodMk (differentiableAt_const _)
    exact (log_joint_analytic hs hl hu).differentiableAt.comp p hpair
  apply h.hasFDerivAt.congr_fderiv
  ext v
  have hd : HasDerivAt (fun t : ℝ ↦ p + t • v) v 0 := by
    simpa using ((hasDerivAt_id (0 : ℝ)).smul_const v).const_add p
  rw [innerSL_apply_apply,gradient_physical hs hl v hu]
  exact (h.hasFDerivAt.comp_hasDerivAt_of_eq 0 hd (by simp)).unique (score_deriv hs hl v hu)

theorem log_fderiv_ae (hs : 0 < p 1) (hl : p 2 < 1) :
    ∀ᵐ x ∂law p, HasFDerivAt (fun q ↦ log (density x q)) (innerSL ℝ (gradient p x)) p := by
  apply ae_of_physical ⟨hs,hl.le⟩ hl
  exact fun _ hu ↦ log_fderiv_physical hs hl hu

/-- Agreement with the earlier score on the full-support negative interval. -/
theorem gradient_eq (hp : p ∈ domain) (x : ℝ) :
    gradient p x = TukeyLambdaRegular.gradient x p := by
  have hl : p 2 < 1 := by linarith [hp.2.2]
  obtain ⟨u,hu,rfl⟩ := (show x ∈ physical p '' Ioo 0 1 by
    rw [physical_covers hp.1 hp.2.2.le]
    trivial)
  have he : logDensity (physical p u) =ᶠ[𝓝 p] fun q ↦ log (density (physical p u) q) := by
    filter_upwards [domain_open.mem_nhds hp] with q hq
    exact logDensity_eq hq _
  have hd := (log_fderiv_physical hp.1 hl hu).congr_of_eventuallyEq he
  apply ext_inner_right ℝ
  intro v
  exact DFunLike.congr_fun (hd.unique (log_deriv hp _)) v

noncomputable def information (p : V) := scoreCovariance (law p) (gradient p)

theorem information_eq (hp : p ∈ domain) :
    information p = TukeyLambdaRegular.information p := by
  unfold information
  rw [show gradient p = (fun x ↦ TukeyLambdaRegular.gradient x p) from funext (gradient_eq hp)]
  rfl

theorem scoreMoments (hs : 0 < p 1) (hl : p 2 < 1 / 2) :
    ScoreMoments (law p) (gradient p) (information p) := by
  have h : p 2 < 1 := by linarith
  let _ := boundedCap_probability h (show p ∈ boundedCap (p 2) from ⟨⟨hs,h.le⟩,le_rfl⟩)
  exact ScoreMoments.of_projections (gradient_measurable hs) (gradient_memLp hs hl)
    (gradient_centered hs hl) (gradient_rank hs h)

theorem information_posDef (hs : 0 < p 1) (hl : p 2 < 1 / 2) :
    (information p).PosDef := (scoreMoments hs hl).posDef

theorem held_scoreMoments (hs : 0 < p 1) (hl : p 2 < 1 / 2)
    {k : ℕ} (e : Fin k ↪ Fin 3) :
    ScoreMoments (law p) (fun x ↦ (Held.includeCoordinates e).adjoint (gradient p x))
      ((information p).submatrix e e) := by
  have h := Held.scoreMoments_restrict (scoreMoments hs hl) (Held.includeCoordinates e)
    (Held.includeCoordinates_isometry e).injective
  rwa [Held.includeCoordinates_information] at h

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem score_clt (hs : 0 < p 1) (hl : p 2 < 1 / 2) (s : IIDSample P (law p)) :
    TendstoInDistribution (normalizedScore s (gradient p)) atTop id (fun _ ↦ P)
      (multivariateGaussian 0 (information p)) :=
  (scoreMoments hs hl).clt s

theorem held_score_clt (hs : 0 < p 1) (hl : p 2 < 1 / 2) (s : IIDSample P (law p))
    {k : ℕ} (e : Fin k ↪ Fin 3) :
    TendstoInDistribution
      (normalizedScore s (fun x ↦ (Held.includeCoordinates e).adjoint (gradient p x)))
      atTop id (fun _ ↦ P) (multivariateGaussian 0 ((information p).submatrix e e)) :=
  (held_scoreMoments hs hl e).clt s

end Asymptotics.TukeyLambdaRegular.Seam
