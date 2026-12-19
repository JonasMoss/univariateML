module

public import Asymptotics.Families.GB2CubicFaces
import all Asymptotics.Families.GB2CubicProfile
import all Asymptotics.Families.GB2CubicSharp

set_option linter.style.header false

/-! # Uniform separation at the double Pareto corner

The log-concave likelihood comparison gives a fixed loss in empirical
mean for every finite GB2 trial outside a prescribed neighborhood.
Continuity in reciprocal power passes the same bound to the sharp face.
A second comparison excludes the remaining faces, including a moving
support endpoint in contact with the sample.

## Deviations

The sample is iid from the centered double Pareto law on log excesses.
Only trials whose support includes the data need to be compared.
-/

public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GB2Cubic
open GB2DoubleParetoEnvelope LeftGB2DoubleParetoDrift SgedSubunit LogConcaveFit Face
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {A B : ℝ}

private theorem gap (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B))
    {α : Type*} {D : α → Set ℝ} {g : α → ℝ → ℝ}
    (hg : ∀ p, GB2Normal.ClosedTrial (D p) (g p))
    (hsep : ∀ p : ℕ → α, (∀ y, Tendsto (fun n ↦ g (p n) y) atTop
      (𝓝 (limitLog A B 0 y))) → False) :
    ∃ η > (0:ℝ), ∀ᶠ i in highProbability P, ∀ p : α,
      (∀ j : Fin i.1, s.obs j i.2 ∈ D p) →
      empiricalMean s (g p) i.1 i.2 < empiricalMean s (limitLog A B 0) i.1 i.2 - η := by
  let := LeftGB2DoubleParetoDrift.probability hA hB
  let : NullSingletonClass (law A B) := by
    unfold law
    infer_instance
  have hi : Integrable (limitLog A B 0) (law A B) := by
    have he : limitLog A B 0 = fun x ↦ SgedKernel.logDensity x (sharpModel A B) :=
      funext fun x ↦ sharp_density hA hB x 0
    rw [he,sharp_law hA hB]
    exact SgedSubunit.integrable_logDensity (sharp_mem hA hB) (sharp_mem hA hB)
  have hac : (volume : Measure ℝ) ≪ law A B := by
    apply withDensity_absolutelyContinuous'
      ((continuous_limit A B 0).measurable.exp.ennreal_ofReal.aemeasurable)
    exact ae_of_all _ fun y ↦ (ENNReal.ofReal_pos.mpr (exp_pos _)).ne'
  refine uniform_gap s (continuous_limit A B 0) hi rfl ?_
    (fun p ↦ closed_density (hg p)) hsep
  intro a b hab
  exact pos_iff_ne_zero.mpr fun hz ↦ (ENNReal.ofReal_pos.mpr (sub_pos.mpr hab)).ne'
    (Real.volume_Ioo ▸ hac hz)

omit [IsProbabilityMeasure P] in
theorem mean_model (s : IIDSample P (law A B)) (n : ℕ) (ω : Ω) (q : Triple) (t : ℝ) :
    empiricalMean s (model A B q t) n ω =
      (n:ℝ)⁻¹ * jointLog n (data s ω) t (regular A B q) := rfl

omit [IsProbabilityMeasure P] in
theorem mean_truth (s : IIDSample P (law A B)) (n : ℕ) (ω : Ω) :
    empiricalMean s (limitLog A B 0) n ω =
      (n:ℝ)⁻¹ * jointLog n (data s ω) 0 (0,A,B) := by
  simpa only [model_truth,regular_center] using mean_model s n ω center 0

theorem away_gap (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B))
    {b : ℝ} (hb : 0 < b) :
    ∃ η > (0:ℝ), ∀ᶠ i in highProbability P, ∀ q ∈ fixedRateDomain, ∀ t : ℝ,
      0 ≤ t → b ≤ energy q t →
      empiricalMean s (model A B q t) i.1 i.2 ≤ empiricalMean s (limitLog A B 0) i.1 i.2 - η := by
  let Z := {z : Triple × ℝ // z.1 ∈ fixedRateDomain ∧ 0 < z.2 ∧ b ≤ energy z.1 z.2}
  have hsep (p : ℕ → Z) (hl : ∀ y, Tendsto (fun n ↦
      model A B (p n).val.1 (p n).val.2 y) atTop (𝓝 (limitLog A B 0 y))) : False := by
    obtain ⟨hq,ht⟩ := model_identified hA hB (fun n ↦ (p n).property.1)
      (fun n ↦ (p n).property.2.1) hl
    have he : Tendsto (fun n ↦ energy (p n).val.1 (p n).val.2) atTop (𝓝 0) := by
      simpa [energy] using (((hq.sub_const center).norm.pow 2).add (ht.pow 3))
    exact hb.not_ge (ge_of_tendsto he (.of_forall fun n ↦ (p n).property.2.2))
  obtain ⟨η,hη,H⟩ := gap hA hB s (D := fun _ : Z ↦ univ)
    (g := fun z ↦ model A B z.val.1 z.val.2)
    (fun z ↦ model_closed hA hB z.property.1 z.property.2.1.le) hsep
  refine ⟨η,hη,?_⟩
  filter_upwards [H] with i hi
  intro q hq t ht he
  rcases ht.eq_or_lt with rfl|ht
  · have hc := joint_cont (x := fun _ : ℝ ↦ data s i.2) (u := fun u ↦ max u 0)
      (p := fun _ ↦ regular A B q) i.1 continuous_const
      (continuous_id.max continuous_const) continuous_const (fun _ ↦ le_max_right _ _)
      (fun _ ↦ ⟨mul_pos hA hq.1,mul_pos hB hq.2⟩)
    rw [mean_model]
    have hu := ((hc.const_mul (i.1:ℝ)⁻¹).tendsto 0).mono_left
      (nhdsWithin_le_nhds (s := Ioi 0))
    simp only [max_self] at hu
    apply le_of_tendsto hu
    filter_upwards [self_mem_nhdsWithin] with u hu'
    have hp : 0 < u := hu'
    rw [max_eq_left hp.le,← mean_model]
    exact (hi ⟨(q,u),hq,hp,he.trans (by unfold energy; gcongr)⟩
      (fun _ ↦ mem_univ _)).le
  · exact (hi ⟨(q,t),hq,ht,he⟩ (fun _ ↦ mem_univ _)).le

theorem other_gap (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B)) :
    ∃ η > (0:ℝ), ∀ᶠ i in highProbability P, ∀ D g, GB2Normal.ClosedTrial D g →
      GeometricBends g → (∀ j : Fin i.1, s.obs j i.2 ∈ D) →
      empiricalMean s g i.1 i.2 < empiricalMean s (limitLog A B 0) i.1 i.2 - η := by
  let Z := {z : Set ℝ × (ℝ → ℝ) // GB2Normal.ClosedTrial z.1 z.2 ∧ GeometricBends z.2}
  obtain ⟨η,hη,H⟩ := gap hA hB s (D := fun z : Z ↦ z.val.1) (g := fun z ↦ z.val.2)
    (fun z ↦ z.property.1) (fun p ↦ no_bend_limit hA hB (fun n ↦ (p n).property.2))
  exact ⟨η,hη,H.mono fun _ hi D g hg he ↦ hi ⟨(D,g),hg,he⟩⟩

end Asymptotics.GB2Cubic
end
