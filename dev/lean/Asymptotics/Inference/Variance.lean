module

public import Asymptotics.Uniform.ExpMoments
public import Mathlib.Topology.Instances.Matrix
import Mathlib.Analysis.InnerProductSpace.Dual
import Mathlib.Probability.Moments.MGFAnalytic
import Mathlib.Analysis.Calculus.IteratedDeriv.Lemmas

set_option linter.style.header false

public section

open Filter Topology MeasureTheory Set Matrix ProbabilityTheory
  RealInnerProductSpace InnerProductSpace
open scoped ENNReal Matrix.Norms.Elementwise

namespace Asymptotics

variable {Ω E F : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  [PseudoMetricSpace E] [PseudoMetricSpace F]

/-- Continuous mapping at a constant probability limit; no global continuity is needed. -/
theorem consistent_map {m : ℕ → Ω → E} {p : E} {f : E → F}
    (hm : TendstoInMeasure P m atTop (fun _ ↦ p)) (hf : ContinuousAt f p) :
    TendstoInMeasure P (fun n ω ↦ f (m n ω)) atTop (fun _ ↦ f p) := by
  rw [tendstoInMeasure_iff_dist] at hm ⊢
  intro ε hε
  obtain ⟨δ, hδ, h⟩ := Metric.continuousAt_iff.mp hf ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hm δ hδ)
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
  intro ω hw
  exact le_of_not_gt fun hn ↦ (not_lt_of_ge hw) (h hn)

/-- Strong consistency means pointwise convergence for almost every sample path. -/
@[expose] def StronglyConsistent (P : Measure Ω) (m : ℕ → Ω → E) (p : E) : Prop :=
  ∀ᵐ ω ∂P, Tendsto (fun n ↦ m n ω) atTop (𝓝 p)

theorem StronglyConsistent.map {m : ℕ → Ω → E} {p : E} {f : E → F}
    (hm : StronglyConsistent P m p) (hf : ContinuousAt f p) :
    StronglyConsistent P (fun n ω ↦ f (m n ω)) (f p) := by
  filter_upwards [hm] with ω hω
  exact hf.tendsto.comp hω

variable {d : ℕ}

theorem inverse_information_continuousAt {I : E → Matrix (Fin d) (Fin d) ℝ} {p : E}
    (hI : ContinuousAt I p) (hp : (I p).PosDef) :
    ContinuousAt (fun q ↦ (I q)⁻¹) p := by
  apply (continuousAt_matrix_inv (I p) ?_).comp hI
  rw [show (Ring.inverse : ℝ → ℝ) = Inv.inv from funext Ring.inverse_eq_inv]
  exact continuousAt_inv₀ ((Matrix.isUnit_iff_isUnit_det _).mp hp.isUnit).ne_zero

theorem inverse_information_consistent {I : E → Matrix (Fin d) (Fin d) ℝ} {p : E}
    {m : ℕ → Ω → E} (hm : TendstoInMeasure P m atTop (fun _ ↦ p))
    (hI : ContinuousAt I p) (hp : (I p).PosDef) :
    TendstoInMeasure P (fun n ω ↦ (I (m n ω))⁻¹) atTop (fun _ ↦ (I p)⁻¹) :=
  consistent_map (f := fun q ↦ (I q)⁻¹) hm (inverse_information_continuousAt hI hp)

theorem inverse_information_stronglyConsistent {I : E → Matrix (Fin d) (Fin d) ℝ} {p : E}
    {m : ℕ → Ω → E} (hm : StronglyConsistent P m p)
    (hI : ContinuousAt I p) (hp : (I p).PosDef) :
    StronglyConsistent P (fun n ω ↦ (I (m n ω))⁻¹) (I p)⁻¹ :=
  hm.map (inverse_information_continuousAt hI hp)


namespace ExpFamily.Model

variable {X : Type*} [MeasurableSpace X] (D : Model X d)
local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ)

/-- Continuity of the information covariance throughout the open natural domain. -/
theorem information_continuousAt {p : V} (hp : p ∈ D.domain) :
    ContinuousAt D.information p := by
  rw [ContinuousAt, tendsto_iff_seq_tendsto]
  intro q hq
  have hquad (t : V) : Tendsto (fun n ↦ ⟪op (D.information (q n)) t, t⟫) atTop
      (𝓝 ⟪op (D.information p) t, t⟫) := by
    have he (u : V) (hu : u ∈ D.domain) :
        (∫ x, ⟪D.score u x, t⟫ ^ 2 ∂D.law u) = ⟪op (D.information u) t, t⟫ := by
      simp_rw [D.score_projection hu]
      rw [← variance_eq_integral (D.directional_partition_moments hu t).1.aemeasurable,
        ← D.information_form hu]
    have hh := D.score_second_moment_tendsto hp hq t
    rw [he p hp] at hh
    exact hh.congr' ((hq.eventually (D.isOpen_domain.mem_nhds hp)).mono fun n hn ↦ he _ hn)
  have hsym (u x y : V) : ⟪op (D.information u) x, y⟫ = ⟪op (D.information u) y, x⟫ := by
    rw [information, StarAlgEquiv.apply_symm_apply, continuousLinearMapOfBilin_apply,
      continuousLinearMapOfBilin_apply, covarianceBilin_comm]
  change Tendsto (fun n i j ↦ D.information (q n) i j) atTop
    (@nhds (Fin d → Fin d → ℝ) Pi.topologicalSpace (fun i j ↦ D.information p i j))
  rw [tendsto_pi_nhds]
  intro i
  rw [tendsto_pi_nhds]
  intro j
  let x := EuclideanSpace.basisFun (Fin d) ℝ j
  let y := EuclideanSpace.basisFun (Fin d) ℝ i
  have he (u : V) : D.information u i j =
      (⟪op (D.information u) (x + y), x + y⟫ - ⟪op (D.information u) x, x⟫ -
        ⟪op (D.information u) y, y⟫) / 2 := by
    simp only [map_add, inner_add_left, inner_add_right, hsym u y x]
    have hh : ⟪op (D.information u) x, y⟫ = D.information u i j := by
      rw [real_inner_comm, Matrix.inner_toEuclideanCLM]
      simp [x, y, Matrix.mulVec, dotProduct, EuclideanSpace.basisFun_apply]
    linarith
  rw [he p]
  exact (((hquad (x+y)).sub (hquad x)).sub (hquad y)).div_const 2 |>.congr (fun n ↦ (he (q n)).symm)

theorem inverse_information_consistent {p : V} (hp : p ∈ D.domain) (hmin : D.MinimalAt p)
    {m : ℕ → Ω → V} (hm : Consistent P m p) :
    TendstoInMeasure P (fun n ω ↦ (D.information (m n ω))⁻¹) atTop
      (fun _ ↦ (D.information p)⁻¹) :=
  Asymptotics.inverse_information_consistent hm (D.information_continuousAt hp) hmin

theorem inverse_information_stronglyConsistent {p : V} (hp : p ∈ D.domain) (hmin : D.MinimalAt p)
    {m : ℕ → Ω → V} (hm : StronglyConsistent P m p) :
    StronglyConsistent P (fun n ω ↦ (D.information (m n ω))⁻¹) (D.information p)⁻¹ :=
  Asymptotics.inverse_information_stronglyConsistent hm (D.information_continuousAt hp) hmin


/-- The information covariance is also the negative directional sample
Hessian per observation in natural coordinates. -/
theorem observed_directional_eq {p : V} (hp : p ∈ D.domain)
    {ν : Measure X} (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n) (ω : Ω) (h : V) :
    -(n : ℝ)⁻¹ * iteratedDeriv 2
      (fun t : ℝ ↦ sampleLogLikelihood sample D.logDensity n ω (p + t • h)) 0 =
      ⟪op (D.information p) h, h⟫ := by
  have hline : Continuous (fun t : ℝ ↦ p + t • h) := by fun_prop
  have hmem : ∀ᶠ t : ℝ in 𝓝 0, p + t • h ∈ D.domain :=
    (D.isOpen_domain.preimage hline).mem_nhds (by simpa using hp)
  have hi : 0 ∈ interior (integrableExpSet (D.projection h) (D.law p)) :=
    mem_interior_iff_mem_nhds.mpr (hmem.mono fun _ ht ↦ (D.exponential_tilt ht).1)
  have he : (fun t : ℝ ↦ D.partition (p + t • h)) =ᶠ[𝓝 0]
      (fun t ↦ cgf (D.projection h) (D.law p) t + D.partition p) := by
    filter_upwards [hmem] with t ht
    rw [cgf, (D.exponential_tilt ht).2, Real.log_exp, sub_add_cancel]
  have hc : ContDiffAt ℝ 2 (fun t : ℝ ↦ D.partition (p + t • h)) 0 :=
    ((analyticAt_cgf hi).add analyticAt_const).contDiffAt.congr_of_eventuallyEq he
  let a := ∑ i ∈ Finset.range n, ⟪D.statistic (sample.obs i ω), p⟫
  let b := ∑ i ∈ Finset.range n, ⟪D.statistic (sample.obs i ω), h⟫
  have heq : (fun t : ℝ ↦ sampleLogLikelihood sample D.logDensity n ω (p + t • h)) =
      (fun t : ℝ ↦ a + t * b - (n : ℝ) * D.partition (p + t • h)) := by
    funext t
    simp [sampleLogLikelihood, logDensity, inner_add_right, real_inner_smul_right,
      Finset.sum_sub_distrib, Finset.sum_add_distrib, ← Finset.mul_sum, a, b]
  have ha : iteratedDeriv 2 (fun t : ℝ ↦ a + t * b) 0 = 0 := by
    rw [iteratedDeriv_succ', iteratedDeriv_one]
    have hd : deriv (fun t : ℝ ↦ a + t * b) = fun _ ↦ b := by
      funext t
      simp
    rw [hd, deriv_const]
  rw [heq, iteratedDeriv_fun_sub (by fun_prop) (contDiffAt_const.mul hc), ha,
    iteratedDeriv_const_mul_field, (D.partition_derivatives hp h).2]
  field_simp [show (n : ℝ) ≠ 0 by exact_mod_cast hn.ne']
  ring


/-- In natural coordinates the observed information matrix, represented by
the partition covariance, is consistent. The exact directional derivative
identity is `observed_directional_eq`. -/
theorem observed_information_consistent {p : V} (hp : p ∈ D.domain)
    {m : ℕ → Ω → V} (hm : Consistent P m p) :
    TendstoInMeasure P (fun n ω ↦ D.information (m n ω)) atTop (fun _ ↦ D.information p) :=
  consistent_map (f := D.information) hm (D.information_continuousAt hp)

/-- Consistency for the actual directional second derivative of the sample
log likelihood, even allowing estimates outside the natural domain on a
vanishing-probability event. -/
theorem observed_directional_consistent {p : V} (hp : p ∈ D.domain)
    {ν : Measure X} (sample : IIDSample P ν) {m : ℕ → Ω → V}
    (hm : Consistent P m p) (h : V) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ -(n : ℝ)⁻¹ * iteratedDeriv 2
      (fun t : ℝ ↦ sampleLogLikelihood sample D.logDensity n ω (m n ω + t • h)) 0)
      atTop (fun _ ↦ ⟪op (D.information p) h, h⟫) := by
  have hc : Continuous (fun J : Matrix (Fin d) (Fin d) ℝ ↦ ⟪op J h, h⟫) := by
    fun_prop
  have hu := consistent_map (f := fun J : Matrix (Fin d) (Fin d) ℝ ↦ ⟪op J h, h⟫)
    (D.observed_information_consistent hp hm) hc.continuousAt
  obtain ⟨δ, hδ, hball⟩ := Metric.mem_nhds_iff.mp (D.isOpen_domain.mem_nhds hp)
  rw [Consistent, tendstoInMeasure_iff_dist] at hm
  rw [tendstoInMeasure_iff_dist] at hu ⊢
  intro ε hε
  have hh := (hu ε hε).add (hm δ hδ)
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using hh) (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  refine (measure_mono (t := {ω | ε ≤ dist ⟪op (D.information (m n ω)) h, h⟫
      ⟪op (D.information p) h, h⟫} ∪ {ω | δ ≤ dist (m n ω) p}) ?_).trans (measure_union_le _ _)
  intro ω hw
  by_cases hnear : dist (m n ω) p < δ
  · apply Or.inl
    simp only [Set.mem_ofPred_eq] at hw ⊢
    rw [D.observed_directional_eq (hball hnear) sample hn ω h] at hw
    exact hw
  · exact Or.inr (le_of_not_gt hnear)

end ExpFamily.Model
end Asymptotics
end
