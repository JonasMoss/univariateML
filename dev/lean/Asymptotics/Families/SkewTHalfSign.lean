module

public import Asymptotics.Face.ExactSelection
public import Asymptotics.Face.BoundProbability
public import Asymptotics.Families.SkewTHalfDecisionBound
public import Asymptotics.Families.SkewTHalfProxy

set_option linter.style.header false

/-! # The sign of the efficient inverse-df score on a skew-t half

The residual after projection on scale has nonzero Gaussian variance.
Thus the limiting score gives equal probability to either sign and
a vanishingly small strip around zero can be discarded.

## Deviations

The contact predicate only describes a physical boundary decision at
the two endpoints. The score law and the strip bound hold throughout
the compact inverse-df interval.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal
namespace Asymptotics.SkewTHalfSign
open HalfStudentFiniteTruth (Q)
open TwoPieceStudentRegular (V)
open SkewTHalfAttainment (globalFit)
open SkewTHalfDecisionBound (eff contact)
open SkewTHalfLaw (limitLaw)
open SkewTHalfMoments (info scoreMoments)
open SkewTHalfProxy (raw)

local notation "E" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (n := Fin 2) (𝕜 := ℝ)

theorem continuous_eff (t : ℝ) : Continuous (eff t) := by
  unfold eff
  fun_prop

theorem contact_measurable (t : ℝ) : MeasurableSet {z | contact t z} := by
  by_cases h : t = 0
  · simp only [contact,h,ite_true]
    exact measurableSet_le (continuous_eff 0).measurable measurable_const
  · simp only [contact,h,ite_false]
    exact measurableSet_le measurable_const (continuous_eff t).measurable

variable {b t : ℝ}

theorem law (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) :
    ∃ v : ℝ≥0, v ≠ 0 ∧ HasLaw (eff t) (gaussianReal 0 v)
      (multivariateGaussian 0 (info b t)) := by
  let w : E := WithLp.toLp 2 ![-(info 1 t 1 0 / info 1 t 0 0), 1]
  have hw : w ≠ 0 := by
    intro h
    have he := congrArg (fun p : E ↦ p 1) h
    norm_num [w] at he
  have hI := (scoreMoments hb ht).posDef
  refine ⟨⟪w, op (info b t) w⟫.toNNReal, ?_, ?_⟩
  · apply ne_of_gt
    apply Real.toNNReal_pos.mpr
    rw [Matrix.inner_toEuclideanCLM]
    exact hI.dotProduct_mulVec_pos
      (show WithLp.ofLp w ≠ 0 from fun h ↦ hw (WithLp.ofLp_injective 2 h))
  · apply (Face.gaussian_information_coordinate hI.posSemidef w).congr
    refine ae_of_all _ fun z ↦ ?_
    simp [w, eff, PiLp.inner_apply, Fin.sum_univ_two]
    ring

theorem no_atom (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) :
    multivariateGaussian 0 (info b t) {z | eff t z = 0} = 0 := by
  obtain ⟨v,hv,hl⟩ := law hb ht
  let := nullSingletonClass_gaussianReal (μ := 0) hv
  change multivariateGaussian 0 (info b t) (eff t ⁻¹' {0}) = 0
  rw [← Measure.map_apply (continuous_eff t).measurable (measurableSet_singleton _), hl.map_eq]
  exact measure_singleton _

theorem half (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) :
    multivariateGaussian 0 (info b t) {z | contact t z} = 1 / 2 := by
  obtain ⟨v,hv,hl⟩ := law hb ht
  by_cases h : t = 0
  · simp only [contact,ite_eq_left h]
    change multivariateGaussian 0 (info b t) (eff t ⁻¹' Iic 0) = _
    rw [← Measure.map_apply (continuous_eff t).measurable measurableSet_Iic, hl.map_eq]
    exact Face.gaussian_half_nonpositive v hv
  · simp only [contact,ite_eq_right h]
    change multivariateGaussian 0 (info b t) (eff t ⁻¹' Ici 0) = _
    rw [← Measure.map_apply (continuous_eff t).measurable measurableSet_Ici, hl.map_eq]
    rw [show Ici 0 = (fun x : ℝ ↦ -x) ⁻¹' Iic 0 by ext; simp,
      ← Measure.map_apply (by fun_prop) measurableSet_Iic, gaussianReal_map_neg, neg_zero]
    exact Face.gaussian_half_nonpositive v hv

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem margin (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (s : IIDSample P (Q b t)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0))
    (A : ℕ → Ω → Prop)
    (ha : ∀ ε > (0 : ℝ), ∀ᶠ w in Face.highProbability P,
      ε < |eff t (raw s w.1 w.2)| → A w.1 w.2) :
    ∀ᶠ w in Face.highProbability P, A w.1 w.2 := by
  obtain ⟨v,hv,hl⟩ := law hb ht
  let := nullSingletonClass_gaussianReal (μ := 0) hv
  have hs : HasLaw Prod.snd (multivariateGaussian 0 (info b t)) (limitLaw b t) :=
    ⟨measurable_snd.aemeasurable, by
      unfold limitLaw
      rw [Measure.map_snd_prod, measure_univ, one_smul]⟩
  have hlim : TendstoInDistribution (fun n ω ↦ eff t (raw s n ω)) atTop id
      (fun _ ↦ P) (gaussianReal 0 v) := by
    have h := (SkewTHalfLaw.joint hb ht s m hf).continuous_comp
      ((continuous_eff t).comp continuous_snd)
    refine ⟨h.forall_aemeasurable, aemeasurable_id, ?_⟩
    convert! h.tendsto using 2
    congr 1
    apply Subtype.ext
    exact Measure.map_id.trans (hl.comp hs).map_eq.symm
  rw [Face.highProbability_iff]
  refine tendsto_order.mpr ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le zero_le, ?_⟩
  intro η hη
  have hhalf : 0 < η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨ε,hε,hstrip⟩ := Face.ExactSelection.small_strip hlim (measure_singleton _) hhalf
  have hg := Face.highProbability_iff.mp (ha ε hε)
  filter_upwards [hstrip,hg.eventually (Iio_mem_nhds hhalf)] with n ht' hg'
  have hsub : {ω | ¬ A n ω} ⊆ {ω | |eff t (raw s n ω)| ≤ ε} ∪
      {ω | ¬ (ε < |eff t (raw s n ω)| → A n ω)} := by
    intro ω hw
    rcases le_or_gt |eff t (raw s n ω)| ε with h | h
    · exact Or.inl h
    · exact Or.inr fun k ↦ hw (k h)
  apply lt_of_le_of_lt ((measure_mono hsub).trans (measure_union_le _ _))
  exact (ENNReal.add_lt_add ht' hg').trans_eq (ENNReal.add_halves η)

end Asymptotics.SkewTHalfSign
end
