module

public import Asymptotics.Families.HalfTMinFiniteBounds
public import Asymptotics.Families.HalfTMinFiniteGlobal
public import Asymptotics.Families.HalfTMinFiniteGradient
public import Asymptotics.Families.HalfTMinFiniteLimitPhysical

set_option linter.style.header false

/-! # From global half-t fits to the projected score at finite shape

The normalized minimum and the projected score are jointly tight.
On a bounded event the two gradient errors are at most a small multiple
of the full fitted displacement. The projection bound absorbs both
errors and determines exact contact away from a small interval of
efficient scores.

## Deviations

The free-endpoint fit restricts degrees of freedom to at least one.
Finite truth must satisfy that bound. The scale, if held, is true.
-/

public section
open Set Real Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.HalfTMin
open Threshold

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "E" => EuclideanSpace ℝ (Fin 2)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {μ σ ν : ℝ} {hold : Bool}

theorem finiteChoice.approx (hσ : 0 < σ) (hν : 1 ≤ ν)
    (s : IIDSample P (jumpLaw μ (htDensity μ σ ν)))
    (m : EstimatorSequence Ω V) (hm : finiteChoice hold σ s m) :
    finiteApprox hold s m := by
  have hv : 0 < ν := by linarith
  let := isProbabilityMeasure_expMeasure (finite_rate_pos hσ hν μ)
  let I := finiteInfo μ σ ν
  let A := decide (ν = 1)
  let f (z : ℝ × E) := (z.1, projected hold A I z.2)
  have hf : Continuous f :=
    continuous_fst.prodMk ((continuous_projected hold A I).comp continuous_snd)
  obtain ⟨C,hC,hproj⟩ := finite_projection_bound hold A (finite_info_pos hσ hv μ)
  obtain ⟨r0,hr0,hsign⟩ := finiteWins.near_signs (μ := μ) (σ := σ) hν
  intro ε hε
  refine tendsto_order.mpr ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le zero_le, ?_⟩
  intro η hη
  have hη' : 0 < η / 2 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
  obtain ⟨B,hB,hb⟩ := boundedInProbability_of_limit
    ((finite_nuisance_joint hσ hν s).continuous_comp hf) _ hη'
  obtain ⟨δ,hd,hab⟩ := absorb_pair hε hC (show 0 < B + 1 by positivity)
  obtain ⟨r1,hr1,G,hG,hrowE⟩ := finite_paired_block hσ hv s hd
  let r := min r0 r1
  have hG' := (finite_consistent hσ hν s m hm r (lt_min hr0 hr1)).add hG
  rw [zero_add] at hG'
  filter_upwards [hb, hG'.eventually (Iio_mem_nhds hη'), eventually_gt_atTop (0 : ℕ)]
    with n htail hgood hn
  let F := {ω | ¬ (finiteWins hold σ n (fun j ↦ s.obs j ω) (m.estimate n ω) ∧
    ‖m.estimate n ω - finitePoint μ σ ν‖ ≤ r)}
  let T := {ω | B < ‖f ((n : ℝ) * (sampleMin s n ω - μ), finiteSampleScore s n ω)‖}
  have hsmall : P (F ∪ (G n)ᶜ) < η / 2 := (measure_union_le _ _).trans_lt hgood
  have hT : P T < η / 2 := htail
  refine (measure_mono ?_).trans_lt ((measure_union_le _ _).trans_lt
    ((ENNReal.add_lt_add hsmall hT).trans_eq (ENNReal.add_halves η)))
  intro ω hbad
  by_contra hnot
  simp only [mem_union, mem_compl_iff, not_or, not_not] at hnot
  let p := m.estimate n ω
  let q := p - finitePoint μ σ ν
  have hh : finiteWins hold σ n (fun j ↦ s.obs j ω) p ∧ ‖q‖ ≤ r := not_not.mp hnot.1.1
  have he := finiteWins.endpoint s hh.1 hn
  obtain ⟨hg,ht,hi,ha,hl⟩ := hsign hh.1 (hh.2.trans (min_le_left _ _))
  have hrow := hrowE n ω hnot.1.2 p hh.1.1.1.1 (hh.2.trans (min_le_right _ _)) he
  let z := finiteSampleScore s n ω
  let u := sqrt n * (p 1 - log σ)
  let v := sqrt n * (p 2 - ν⁻¹)
  let d := δ * (sqrt n * ‖q‖)
  let g := gradSum n (fun j ↦ s.obs j ω) p 1 / sqrt n
  let t := gradSum n (fun j ↦ s.obs j ω) p 2 / sqrt n
  have hres := hproj z u v g t d (by unfold d; positivity)
    (fun h ↦ by unfold u; rw [hh.1.1.2 h, sub_self, mul_zero])
    (fun h ↦ by unfold g; rw [hg h, zero_div])
    (div_nonneg ht (sqrt_nonneg _))
    (fun h ↦ by unfold t; rw [hi (of_decide_eq_false h), zero_div])
    (fun h ↦ mul_nonpos_of_nonneg_of_nonpos (sqrt_nonneg _)
      (sub_nonpos.mpr (ha (of_decide_eq_true h))))
    (fun h ↦ by
      have hv' := neg_of_mul_neg_right h (sqrt_nonneg _)
      unfold t
      rw [hl (sub_neg.mp hv'), zero_div]) (hrow 0) (hrow 1)
  have htight : ‖((n : ℝ) * q 0, projected hold A I z)‖ ≤ B := by
    have he' : q 0 = sampleMin s n ω - μ := congrArg (fun t ↦ t - μ) he
    rw [he']
    exact le_of_not_gt hnot.2
  have hd' : C * d ≤ ε :=
    hab n q _ hn (htight.trans (le_add_of_nonneg_right zero_le_one)) hres.1
  apply hbad
  refine ⟨he, hres.1.trans hd', ?_⟩
  intro hν' hz
  have hs := hres.2 (decide_eq_true hν') (hd'.trans_lt hz)
  have hv' : v = 0 ↔ p 2 = 1 := by
    have hn' : 0 < sqrt n := by positivity
    simp [v, hν', hn'.ne', sub_eq_zero]
  exact hv'.symm.trans hs

/-- Both scale masks, in physical coordinates. The normal face is
negligible and exact contact at the Cauchy bound is decided by the
efficient score. -/
theorem finiteChoice.law (hσ : 0 < σ) (hν : 1 ≤ ν)
    (s : IIDSample P (jumpLaw μ (htDensity μ σ ν)))
    (m : EstimatorSequence Ω V) (hm : finiteChoice hold σ s m) :
    let := isProbabilityMeasure_expMeasure (finite_rate_pos hσ hν μ)
    TendstoInDistribution (fun n ω ↦ finitePhysical μ σ ν n (m.estimate n ω)) atTop
      (finitePhysicalTarget hold μ σ ν) (fun _ ↦ P)
      ((expMeasure (htDensity μ σ ν μ)).prod (multivariateGaussian 0 (finiteInfo μ σ ν))) ∧
    Tendsto (fun n ↦ P {ω | (m.estimate n ω) 2 = 0}) atTop (𝓝 0) ∧
    (1 < ν → Tendsto (fun n ↦ P {ω | (m.estimate n ω) 2 = 1}) atTop (𝓝 0)) ∧
    (ν = 1 →
      Tendsto (fun n ↦ P {ω | ¬ ((m.estimate n ω) 2 = 1 ↔
        0 ≤ efficient hold (finiteInfo μ σ ν) (finiteSampleScore s n ω))}) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ P {ω | (m.estimate n ω) 2 = 1}) atTop (𝓝 (1 / 2))) := by
  have ha := hm.approx hσ hν s m
  exact ⟨finite_physical_limit hσ hν s m ha, finite_no_normal hσ hν s m ha,
    fun hv ↦ finite_no_floor hσ hv s m ha,
    fun hv ↦ ⟨finite_decision hσ hv s m ha, finite_floor_probability hσ hv s m ha⟩⟩

#print axioms finiteChoice.law
end Asymptotics.HalfTMin
