module

public import Asymptotics.Families.ParetoClanThresholdLimit
public import Asymptotics.Families.ParetoThresholdGlobal
public import Asymptotics.Basic.Limit

set_option linter.style.header false

/-!
# The regular Pareto threshold on the full real line

Pull physical observations back along the log excess, on a single
probability-one event for all threshold trials. A near fit in the
localized interval then satisfies the compact vector limit theorem.
Projection gives the inverse-information law for the scalar estimate.

## Deviations

All parameters except the physical lower threshold are held at truth.
The lower power is strictly above two. The approximation error concerns
the total log likelihood and must tend to zero in probability.
-/

public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real

namespace Asymptotics.ParetoThresholdGlobal

open ParetoClanThreshold

local notation "V" => GB2.Parameter
local notation "U" => EuclideanSpace ℝ (Fin 1)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem continuous_truth : Continuous (fun u : ℝ ↦ (truth u).truth) := by
  apply (PiLp.continuous_toLp 2 _).comp
  apply continuous_pi
  intro i
  fin_cases i
  exact continuous_id

private noncomputable def vectorFit (m : EstimatorSequence Ω ℝ) : EstimatorSequence Ω U where
  estimate n ω := (truth (m.estimate n ω)).truth
  measurable_estimate n := continuous_truth.measurable.comp (m.measurable_estimate n)

/-- The one-coordinate efficient limit yields the scalar Gaussian law
in physical units. -/
theorem scalar_of_efficient (p : V) (m : EstimatorSequence Ω ℝ) (t : ℝ)
    (h : Efficient P (fun n ω ↦ (truth (m.estimate n ω)).truth) (truth t).truth
      (information p)) :
    TendstoInDistribution (rootNError m.estimate t) atTop id (fun _ ↦ P)
      (gaussianReal 0 ((informationScalar p)⁻¹).toNNReal) := by
  have hn : TendstoInDistribution (rootNError (vectorFit m).estimate (truth t).truth)
      atTop id (fun _ ↦ P) (multivariateGaussian 0 (information p)⁻¹) := h.2
  have hh := hn.continuous_comp (g := fun z : U ↦ z 0) (PiLp.continuous_apply 2 _ 0)
  have he : (multivariateGaussian (0 : U) (information p)⁻¹).map (fun z ↦ z 0) =
      gaussianReal 0 ((informationScalar p)⁻¹).toNNReal := by
    have hev := measurePreserving_eval_multivariateGaussian (μ := (0 : U))
      (Matrix.posDef_inv_iff.mpr h.1).posSemidef (i := (0 : Fin 1))
    have hinv : (information p)⁻¹ 0 0 = (informationScalar p)⁻¹ := by
      have hmul := congrArg (fun A : Matrix (Fin 1) (Fin 1) ℝ ↦ A 0 0)
        (Matrix.mul_nonsing_inv (information p)
          ((Matrix.isUnit_iff_isUnit_det _).mp h.1.isUnit))
      simp only [Matrix.mul_apply, Fin.sum_univ_one, Matrix.one_apply_eq] at hmul
      exact (inv_eq_of_mul_eq_one_right hmul).symm
    rw [hev.map_eq, hinv, PiLp.zero_apply]
  have hh' : TendstoInDistribution (rootNError m.estimate t) atTop (fun z : U ↦ z 0)
      (fun _ ↦ P) (multivariateGaussian 0 (information p)⁻¹) := hh
  refine ⟨hh'.forall_aemeasurable, measurable_id.aemeasurable, ?_⟩
  have ht := hh'.tendsto
  rw! [he] at ht
  rw! [Measure.map_id]
  exact ht

omit [IsProbabilityMeasure P] in
private theorem lift_threshold_sample {p : V} (t : ℝ)
    (s : IIDSample P (ParetoClanMoving.law t (p 3) (p 0) (p 1) (p 2))) :
    ∃ v : IIDSample P (GB2.law p), ∀ᵐ ω ∂P, ∀ n,
      extendedTotal s (criterion p) n ω =
        (fun u ↦ extendedTotal v (fitLog t p) n ω (truth u).truth) := by
  have hf : Measurable (fun y : ℝ ↦ t + exp y) := by fun_prop
  have hg : Measurable (fun x : ℝ ↦ log (x - t)) := by fun_prop
  obtain ⟨v, hv⟩ := IIDSample.lift_map (ν := GB2.law p) hf hg
    (by intro y; simp) (ParetoClanMoving.law_eq_map _ _ _ _ _) s
  refine ⟨v, ?_⟩
  filter_upwards [hv] with ω hw
  intro n
  funext u
  apply Finset.sum_congr rfl
  intro i _
  rw [← hw i]
  exact (fitLog_eq t p (v.obs i ω) (truth u).truth).symm

/-- Any physical near fit over the full threshold line has the regular
inverse-information limit when the lower power exceeds two. -/
theorem regular_near_limit {p : V} (hp : p ∈ GB2.domain) (ha : 2 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (ParetoClanMoving.law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω ℝ) (slack : ℕ → Ω → ℝ)
    (hs0 : ∀ n ω, 0 ≤ slack n ω) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : NearMaximum P (extendedTotal s (criterion p)) univ m slack) :
    Consistent P m.estimate t ∧
    Efficient P (fun n ω ↦ (truth (m.estimate n ω)).truth) (truth t).truth (information p) ∧
    TendstoInDistribution (rootNError m.estimate t) atTop id (fun _ ↦ P)
      (gaussianReal 0 ((informationScalar p)⁻¹).toNNReal) := by
  obtain ⟨R, hR, hfit⟩ := restrict_global hp t s m slack hs hm
  obtain ⟨v, hv⟩ := lift_threshold_sample t s
  let K := (fun u : ℝ ↦ (truth u).truth) '' Icc (t - R) (t + R)
  have hK : IsCompact K := isCompact_Icc.image continuous_truth
  have ht : (truth t).truth ∈ interior K := by
    let f (z : U) := z 0
    have hcont : Continuous f := PiLp.continuous_apply 2 _ 0
    have hnb : Ioo (t - R) (t + R) ∈ 𝓝 (f (truth t).truth) :=
      Ioo_mem_nhds (show t - R < t by linarith) (show t < t + R by linarith)
    refine mem_interior_iff_mem_nhds.mpr (Filter.mem_of_superset
      (hcont.continuousAt hnb) ?_)
    intro z hz
    refine ⟨z 0, Ioo_subset_Icc_self hz, ?_⟩
    ext i
    fin_cases i
    rfl
  have hm' : Frechet.ExtendedNearMaximizes v (fitLog t p) K (vectorFit m) slack := by
    have h := hfit.congr_ae hv
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ measure_mono ?_
    intro ω hbad hgood
    apply hbad
    refine ⟨⟨m.estimate n ω, hgood.1, rfl⟩, ?_⟩
    rintro _ ⟨u, hu, rfl⟩
    exact hgood.2 u hu
  have he := (compact_limit hp ha t v hK ht (vectorFit m) slack hs0 hs hm').2.1
  have hg := scalar_of_efficient p m t he
  exact ⟨consistent_of_rootN_limit hg, he, hg⟩

/-- Every measurable global maximizer has the same regular limit. -/
theorem regular_limit {p : V} (hp : p ∈ GB2.domain) (ha : 2 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (ParetoClanMoving.law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω ℝ)
    (hm : ExactMaximum P (extendedTotal s (criterion p)) univ m) :
    Consistent P m.estimate t ∧
    Efficient P (fun n ω ↦ (truth (m.estimate n ω)).truth) (truth t).truth (information p) ∧
    TendstoInDistribution (rootNError m.estimate t) atTop id (fun _ ↦ P)
      (gaussianReal 0 ((informationScalar p)⁻¹).toNNReal) :=
  regular_near_limit hp ha t s m (fun _ _ ↦ 0) (fun _ _ ↦ le_rfl)
    (by rw [tendstoInMeasure_iff_norm]; intro ε hε; simp [hε.not_ge])
    (Frechet.ExtendedMaximizes.near_zero
      (show Frechet.ExtendedMaximizes s (criterion p) univ m from hm))

end Asymptotics.ParetoThresholdGlobal
end
