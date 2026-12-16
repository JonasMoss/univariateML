module

public import Asymptotics.Families.BroadGradient
public import Asymptotics.Basic.ScoreNorm
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.InnerProductSpace.LinearMap

set_option linter.style.header false

/-! # The second information identity for broad half-line models

Differentiate unit mass on the positive half-line, then differentiate
the vanishing integral of density times score. At truth this gives the
negative mean Hessian as the second moment of the score vector. The
centered scale and shape scores identify this operator with their covariance.

## Deviations

The local log likelihood data and an integrable bound for the first two
derivatives of the density are hypotheses. No differentiation of a moving
endpoint is involved.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped InnerProductSpace

namespace Asymptotics.ThinEdge

local notation "E" => JointParam
local notation "op" => Matrix.toEuclideanCLM (n := Fin 2) (𝕜 := ℝ)
local notation "ρ" => volume.restrict (Ioi (0 : ℝ))
local notation "outer" => InnerProductSpace.rankOne ℝ

/-- One integrable envelope on a neighborhood, relative to Lebesgue
measure on the open half-line. -/
structure JointDomination (v : ℝ) (A : ℝ → ℝ) (φ : ℝ → ℝ → ℝ)
    (S : ℝ → E → E) (H : ℝ → E → E →L[ℝ] E) : Prop where
  measurable : ∀ᶠ q in 𝓝 (jointPoint v).truth, Measurable (fun x ↦ S x q)
  bound : ∃ B : ℝ → ℝ, IntegrableOn B (Ioi 0) ∧
    ∀ᶠ q in 𝓝 (jointPoint v).truth, ∀ x, 0 < x →
      exp (jointLog A φ x q) * (‖S x q‖ + ‖S x q‖ ^ 2 + ‖H x q‖) ≤ B x

variable {v : ℝ} {A : ℝ → ℝ} {φ : ℝ → ℝ → ℝ} {ν : Measure ℝ}
  {S : ℝ → E → E} {H : ℝ → E → E →L[ℝ] E}

/-- Dilation cancels the scale normalizer. -/
theorem joint_mass {C : ℝ → ℝ} (hc : ∀ u, 0 < u → 0 < C u)
    (hm : ∀ u, 0 < u → (∫ x in Ioi (0 : ℝ), exp (-φ u x)) = (C u)⁻¹)
    {q : E} (hq : 0 < q 1) :
    (∫ x in Ioi (0 : ℝ), exp (jointLog (fun u ↦ log (C u)) φ x q)) = 1 := by
  have he (x : ℝ) (hx : x ∈ Ioi (0 : ℝ)) :
      exp (jointLog (fun u ↦ log (C u)) φ x q) =
        (C (q 1) / exp (q 0)) * exp (-φ (q 1) (x * (exp (q 0))⁻¹)) := by
    rw [jointLog, max_eq_left (le_of_lt hx), sub_eq_add_neg _ (φ _ _), exp_add,
      exp_sub, exp_log (hc _ hq), div_eq_mul_inv x]
  rw [setIntegral_congr_fun measurableSet_Ioi he, integral_const_mul,
    integral_comp_mul_right_Ioi (fun x ↦ exp (-φ (q 1) x)) 0 (inv_pos.mpr (exp_pos _)),
    zero_mul, inv_inv, hm _ hq, smul_eq_mul]
  field_simp [(hc _ hq).ne']

private theorem density_hessian_zero (h : JointLoss ν v A φ S H)
    (hd : JointDomination v A φ S H)
    (hm : ∀ᶠ q in 𝓝 (jointPoint v).truth, (∫ x, exp (jointLog A φ x q) ∂ρ) = 1) :
    let p := (jointPoint v).truth
    (∫ x, exp (jointLog A φ x p) • (H x p + outer (S x p) (S x p)) ∂ρ) = 0 := by
  intro p
  let F (q : E) (x : ℝ) := exp (jointLog A φ x q)
  let G (q : E) (x : ℝ) := F q x • S x q
  let D (q : E) (x : ℝ) := F q x • (H x q + outer (S x q) (S x q))
  obtain ⟨B,hi,hb⟩ := hd.bound
  have hnb : ∀ᶠ q in 𝓝 p, q ∈ Metric.closedBall p h.radius :=
    Metric.closedBall_mem_nhds _ h.radius_pos
  obtain ⟨r,hr,hsub⟩ := Metric.eventually_nhds_iff.mp
    (hm.and (hd.measurable.and (hb.and hnb)))
  let K := Metric.ball p r
  have hK : K ∈ 𝓝 p := Metric.ball_mem_nhds _ hr
  have hp : p ∈ K := Metric.mem_ball_self hr
  have hF (q : E) (hq : q ∈ K) : Integrable (F q) ρ :=
    Integrable.of_integral_ne_zero ((hsub hq).1.trans_ne one_ne_zero)
  have hGb (x : ℝ) (hx : 0 < x) (q : E) (hq : q ∈ K) : ‖G q x‖ ≤ B x := by
    simp only [G, F, norm_smul, Real.norm_eq_abs, abs_of_pos (exp_pos _)]
    exact le_trans (mul_le_mul_of_nonneg_left
      ((le_add_of_nonneg_right (sq_nonneg _)).trans (le_add_of_nonneg_right (norm_nonneg _)))
      (exp_pos _).le) ((hsub hq).2.2.1 x hx)
  have hG (q : E) (hq : q ∈ K) : Integrable (G q) ρ := by
    apply hi.mono' ((hF q hq).aestronglyMeasurable.smul
      (hsub hq).2.1.aestronglyMeasurable)
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
    exact hGb x hx q hq
  have hder (x : ℝ) (q : E) (hq : q ∈ K) :
      HasFDerivAt (fun w ↦ F w x) (innerSL ℝ (G q x)) q := by
    simp only [G, map_smul]
    exact (h.deriv_log x q (hsub hq).2.2.2).exp
  have hzero (q : E) (hq : q ∈ K) : (∫ x, G q x ∂ρ) = 0 := by
    have hn : K ∈ 𝓝 q := Metric.isOpen_ball.mem_nhds hq
    have hdF := hasFDerivAt_integral_of_dominated_of_fderiv_le
      (F := F) (F' := fun w x ↦ innerSL ℝ (G w x)) (μ := ρ) (bound := B) hn
      (eventually_of_mem hn fun w hw ↦ (hF w hw).aestronglyMeasurable)
      (hF q hq) ((innerSL ℝ).continuous.comp_aestronglyMeasurable (hG q hq).1)
      (by
        filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx w hw
        rw [innerSL_apply_norm]
        exact hGb x hx w hw)
      hi (ae_of_all _ hder)
    have he : (fun w ↦ ∫ x, F w x ∂ρ) =ᶠ[𝓝 q] fun _ ↦ 1 :=
      eventually_of_mem hn fun _ hw ↦ (hsub hw).1
    have hz := (hdF.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const (1 : ℝ) q)
    rw [(innerSL ℝ).integral_comp_comm (hG q hq)] at hz
    exact inner_self_eq_zero.mp (DFunLike.congr_fun hz (∫ x, G q x ∂ρ))
  have hD : AEStronglyMeasurable (D p) ρ := by
    have hs := (hsub hp).2.1
    have hh := h.measurable_hessian p (hsub hp).2.2.2
    have ho : Continuous (fun y : E ↦ outer y y) :=
      (outer).continuous.clm_apply continuous_id
    exact (hF p hp).1.smul (hh.add (ho.measurable.comp hs)).aestronglyMeasurable
  have hdG := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (F := G) (F' := D) (μ := ρ) (bound := B) hK
    (eventually_of_mem hK fun w hw ↦ (hG w hw).1) (hG p hp) hD
    (by
      filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx w hw
      simp only [D, norm_smul, F, Real.norm_eq_abs, abs_of_pos (exp_pos _)]
      refine le_trans (mul_le_mul_of_nonneg_left ?_ (exp_pos _).le) ((hsub hw).2.2.1 x hx)
      refine (norm_add_le _ _).trans ?_
      rw [InnerProductSpace.norm_rankOne, ← pow_two, add_comm]
      gcongr
      exact le_add_of_nonneg_left (norm_nonneg _))
    hi (by
      filter_upwards with x w hw
      refine ((hder x w hw).smul (h.deriv_gradient x w (hsub hw).2.2.2)).congr_fderiv ?_
      ext u
      simp [D, G, InnerProductSpace.rankOne_def, ContinuousLinearMap.smulRight_apply,
        smul_smul, smul_add])
  have he : (fun w ↦ ∫ x, G w x ∂ρ) =ᶠ[𝓝 p] fun _ ↦ 0 := eventually_of_mem hK hzero
  exact (hdG.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const (0 : E) p)

private theorem score_outer [IsProbabilityMeasure ν] {f : ℝ → E}
    (hf : ScoreMoments ν f (scoreCovariance ν f)) :
    Integrable (fun x ↦ outer (f x) (f x)) ν ∧
      (∫ x, outer (f x) (f x) ∂ν) = op (scoreCovariance ν f) := by
  have ho : Continuous (fun y : E ↦ outer y y) := (outer).continuous.clm_apply continuous_id
  have hi : Integrable (fun x ↦ outer (f x) (f x)) ν := by
    have hn := (memLp_two_iff_integrable_sq_norm
      hf.measurable_score.aestronglyMeasurable).mp hf.memLp
    refine hn.mono' (ho.measurable.comp hf.measurable_score).aestronglyMeasurable ?_
    filter_upwards with x
    simp [InnerProductSpace.norm_rankOne, sq]
  refine ⟨hi, ?_⟩
  have h₂ (i : Fin 2) : MemLp (fun x ↦ f x i) 2 ν := by
    simpa [EuclideanSpace.inner_single_right] using hf.square_integrable (EuclideanSpace.single i 1)
  have hm (i : Fin 2) : (∫ x, f x i ∂ν) = 0 := by
    simpa [EuclideanSpace.inner_single_right] using hf.centered (EuclideanSpace.single i 1)
  apply ContinuousLinearMap.ext
  intro w
  apply WithLp.ofLp_injective
  funext i
  let ev := (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ) i).comp
    (ContinuousLinearMap.apply ℝ E w)
  change ev (∫ x, outer (f x) (f x) ∂ν) = (op (scoreCovariance ν f) w) i
  rw [← ev.integral_comp_comm hi]
  have hrow (x : ℝ) : ev (outer (f x) (f x)) = ∑ j, f x i * f x j * w j := by
    change outer (f x) (f x) w i = _
    simp only [InnerProductSpace.rankOne_def, ContinuousLinearMap.smulRight_apply,
      innerSL_apply_apply, PiLp.smul_apply, PiLp.inner_apply, Real.inner_apply, smul_eq_mul,
      Finset.sum_mul]
    exact Finset.sum_congr rfl fun j _ ↦ by ring
  simp_rw [hrow]
  have hij' (j : Fin 2) : Integrable (fun x ↦ f x i * f x j) ν :=
    (h₂ i).integrable_mul (h₂ j)
  rw [integral_finsetSum _ (fun j _ ↦ (hij' j).mul_const (w j))]
  have hij (j : Fin 2) : (∫ x, f x i * f x j ∂ν) = scoreCovariance ν f i j := by
    rw [scoreCovariance, covariance_eq_sub (h₂ i) (h₂ j), hm i, zero_mul, sub_zero]
    rfl
  simp_rw [integral_mul_const, hij]
  exact (congrFun (Matrix.ofLp_toEuclideanCLM (scoreCovariance ν f) w) i).symm

theorem joint_mean_hessian {L C : ℝ → ℝ} {f : ℝ → E} (hv : 0 < v)
    (hc : ∀ u, 0 < u → 0 < C u)
    (hm : ∀ u, 0 < u → (∫ x in Ioi (0 : ℝ), exp (-φ u x)) = (C u)⁻¹)
    (hdens : ∀ x, halfDensity L (C v) x = C v * exp (-φ v x))
    (hL : Continuous L) [IsProbabilityMeasure (halfLaw L (C v))]
    (h : JointLoss (halfLaw L (C v)) v (fun u ↦ log (C u)) φ S H)
    (hd : JointDomination v (fun u ↦ log (C u)) φ S H)
    (hf : ScoreMoments (halfLaw L (C v)) f (scoreCovariance (halfLaw L (C v)) f))
    (hgrad : ∀ x, 0 < x →
      HasFDerivAt (jointLog (fun u ↦ log (C u)) φ x) (innerSL ℝ (f x)) (jointPoint v).truth) :
    (∫ x, H x (jointPoint v).truth ∂halfLaw L (C v)) =
      -op (scoreCovariance (halfLaw L (C v)) f) := by
  let p := (jointPoint v).truth
  have hp : p ∈ Metric.closedBall p h.radius := Metric.mem_closedBall_self h.radius_pos.le
  have h1 : 0 < p 1 := hv
  have hz := density_hessian_zero h hd
    (((PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1).continuousAt.eventually
      (lt_mem_nhds h1)).mono fun _ hq ↦ joint_mass hc hm hq)
  have hs (x : ℝ) (hx : 0 < x) : S x p = f x := by
    apply ext_inner_right ℝ
    intro w
    exact DFunLike.congr_fun ((h.deriv_log x p hp).unique (hgrad x hx)) w
  have hD : Continuous (halfDensity L (C v)) :=
    continuous_const.mul (continuous_exp.comp
      (hL.comp (continuous_const.mul continuous_id)).neg)
  have he : (∫ x, H x p + outer (f x) (f x) ∂halfLaw L (C v)) = 0 := by
    rw [halfLaw, integral_withDensity_eq_integral_toReal_smul hD.measurable.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    refine Eq.trans (integral_congr_ae ?_) hz
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
    change 0 < x at hx
    change _ = exp (jointLog _ φ x p) • (H x p + outer (S x p) (S x p))
    rw [hs x hx, hdens, ENNReal.toReal_ofReal (mul_pos (hc v hv) (exp_pos _)).le,
      jointLog, max_eq_left hx.le, show p 0 = 0 from rfl, show p 1 = v from rfl, exp_zero,
      div_one, sub_zero, sub_eq_add_neg, exp_add, exp_log (hc _ hv)]
  have hi : Integrable (fun x ↦ H x p) (halfLaw L (C v)) :=
    h.integrable_envelope.mono' (h.measurable_hessian p hp).aestronglyMeasurable
      (ae_of_all _ fun x ↦ h.bound x p hp)
  obtain ⟨ho, hcov⟩ := score_outer hf
  rw [integral_add hi ho, hcov] at he
  exact eq_neg_of_add_eq_zero_left he

theorem power_mean_hessian (hv : 0 < v)
    (h : JointLoss (halfLaw (power (powerScale v) v) (powerScale v))
      v (fun u ↦ log (powerScale u)) powPhi S H)
    (hd : JointDomination v (fun u ↦ log (powerScale u)) powPhi S H) :
    let μ := halfLaw (power (powerScale v) v) (powerScale v)
    let f := jointScore μ (fun x ↦ powScore v x 0) (powShape v)
    (∫ x, H x (jointPoint v).truth ∂μ) = -op (scoreCovariance μ f) := by
  let _ := power_probability hv
  exact joint_mean_hessian hv (fun _ hu ↦ powerScale_pos hu) (fun _ hu ↦ power_inv_mass hu)
    (power_density (powerScale_pos hv) v) (power_cont (powerScale_pos hv) hv) h hd
    (power_joint_moments hv) (fun _ hx ↦ power_gradient hv hx)

theorem student_mean_hessian (hv : 0 < v)
    (h : JointLoss (halfLaw (student (studentScale v) v) (studentScale v))
      v (fun u ↦ log (studentScale u)) stuPhi S H)
    (hd : JointDomination v (fun u ↦ log (studentScale u)) stuPhi S H) :
    let μ := halfLaw (student (studentScale v) v) (studentScale v)
    let f := jointScore μ (fun x ↦ stuScore v x 0) (stuShape v)
    (∫ x, H x (jointPoint v).truth ∂μ) = -op (scoreCovariance μ f) := by
  let _ := student_probability hv
  exact joint_mean_hessian hv (fun _ hu ↦ studentScale_pos hu) (fun _ hu ↦ student_inv_mass hu)
    (student_density (studentScale_pos hv) v) (student_cont (studentScale_pos hv) hv) h hd
    (student_joint_moments hv) (fun _ hx ↦ student_gradient hv hx)

end Asymptotics.ThinEdge
