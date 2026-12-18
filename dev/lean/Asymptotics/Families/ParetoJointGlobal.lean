module

public import Asymptotics.Families.ParetoJointCompact
public import Asymptotics.Families.ParetoJointCurvature
public import Asymptotics.Families.ParetoJointLocal
public import Asymptotics.Families.ParetoJointUnique
public import Asymptotics.Families.ParetoScaleExterior
public import Asymptotics.Families.ParetoScaleRegular
public import Asymptotics.Families.ParetoScaleRule

set_option linter.style.header false

/-!
# Global Pareto fits with a free threshold and one free nuisance coordinate

Three family inputs drive the argument: a deterministic exterior bound
under one occupancy condition, an integrable density envelope on compact
sets, and negative mean curvature in the pure nuisance direction. They
give attainment, consistency, localization of all maximizers, uniqueness
with probability tending to one, the joint Gaussian law above exponent
two and the two mixed-rate laws for exponents in (1, 2]. The scale and
upper-shape fits supply the inputs.

## Deviations

The power, the lower shape and the coordinate that is not free are held.
The lower exponent exceeds one. Maximization is required on events of
probability tending to one, and the regular law allows a total log
likelihood loss tending to zero in probability. Uniqueness holds with
probability tending to one.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real

namespace Asymptotics.ParetoJointTransfer

local notation "F" => EuclideanSpace ℝ (Fin 1)
local notation "U" => EuclideanSpace ℝ (Fin 2)

section Regular

open ParetoClanJoint

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

/-- Threshold and the free coordinate in the full joint information matrix. -/
@[expose] def Free.jointCoords : Free → (Fin 2 ↪ Fin 5)
  | .scale => ⟨![0, 4], by intro a b; fin_cases a <;> fin_cases b <;> decide⟩
  | .shape => ⟨![0, 3], by intro a b; fin_cases a <;> fin_cases b <;> decide⟩

@[expose] def jointVector (z : ℝ × ℝ) : U := !₂[z.1, z.2]

theorem jointVector_continuous : Continuous jointVector := by
  apply (PiLp.continuous_toLp 2 _).comp
  apply continuous_pi
  intro i
  fin_cases i
  · exact continuous_fst
  · exact continuous_snd

private theorem jointVector_truth (j : Free) (t : ℝ) (p : GB2.Parameter) :
    jointVector (t, p j.index) = Held.freeTruth j.jointCoords (report t p) := by
  cases j <;> ext i <;> fin_cases i <;> rfl

private theorem param_joint (j : Free) (t : ℝ) (p : GB2.Parameter) (z : U) :
    param (freeChart t p j.jointCoords z) = (z 0, j.params p (z 1)) := by
  cases j
  · refine Prod.ext (Held.chart_free (Free.jointCoords .scale) (report t p) z 0) ?_
    ext i
    fin_cases i
    · exact Held.chart_held (Free.jointCoords .scale) (report t p) z (i := 1)
        (by rintro ⟨k, hk⟩; fin_cases k <;> contradiction)
    · exact Held.chart_held (Free.jointCoords .scale) (report t p) z (i := 2)
        (by rintro ⟨k, hk⟩; fin_cases k <;> contradiction)
    · exact Held.chart_held (Free.jointCoords .scale) (report t p) z (i := 3)
        (by rintro ⟨k, hk⟩; fin_cases k <;> contradiction)
    · exact Held.chart_free (Free.jointCoords .scale) (report t p) z 1
  · refine Prod.ext (Held.chart_free (Free.jointCoords .shape) (report t p) z 0) ?_
    ext i
    fin_cases i
    · exact Held.chart_held (Free.jointCoords .shape) (report t p) z (i := 1)
        (by rintro ⟨k, hk⟩; fin_cases k <;> contradiction)
    · exact Held.chart_held (Free.jointCoords .shape) (report t p) z (i := 2)
        (by rintro ⟨k, hk⟩; fin_cases k <;> contradiction)
    · exact Held.chart_free (Free.jointCoords .shape) (report t p) z 1
    · exact Held.chart_held (Free.jointCoords .shape) (report t p) z (i := 4)
        (by rintro ⟨k, hk⟩; fin_cases k <;> contradiction)

private theorem fitLog_joint (j : Free) (t y : ℝ) (p : GB2.Parameter) (z : ℝ × ℝ) :
    fitLog t y (freeChart t p j.jointCoords (jointVector z)) =
      criterion (Free.params j) p (t + exp y) z := by
  rw [fitLog_eq, param_joint]
  rfl

private theorem regular_slice_region (j : Free) {p : GB2.Parameter} (hp : p ∈ GB2.domain)
    (ha : 2 < p 0 * p 1) (t : ℝ) :
    Metric.closedBall (Held.freeTruth j.jointCoords (report t p)) (regularRadius hp ha t)
      ⊆ jointVector '' region := by
  intro z hz
  have h : freeChart t p j.jointCoords z ∈ ParetoClanJoint.domain := by
    apply (regularRadius_spec hp ha t).2.1
    rw [Metric.mem_closedBall, ← freeChart_truth t p j.jointCoords,
      (freeChart_isometry t p j.jointCoords).dist_eq]
    exact Metric.mem_closedBall.mp hz
  have hd := param_domain h
  rw [param_joint] at hd
  refine ⟨(z 0, z 1), ?_, by ext i; fin_cases i <;> rfl⟩
  cases j
  exacts [hd.1.2.2.2, hd.1.2.2.1]

/-- Regular joint asymptotics in the two physical free coordinates.
Any consistent global near maximizer has the inverse-information limit. -/
theorem regular_near_of_consistent [IsProbabilityMeasure P] (j : Free)
    {p : GB2.Parameter} (hp : p ∈ GB2.domain) (ha : 2 < p 0 * p 1) (t : ℝ)
    (s : IIDSample P (ParetoClanMoving.law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω (ℝ × ℝ)) (slack : ℕ → Ω → ℝ)
    (hs0 : ∀ n ω, 0 ≤ slack n ω) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : NearMaximum P (extendedTotal s (criterion (Free.params j) p)) region m slack)
    (hc : Consistent P m.estimate (t, p j.index)) :
    Efficient P (fun n ω ↦ jointVector (m.estimate n ω)) (jointVector (t, p j.index))
      ((information p).submatrix j.jointCoords j.jointCoords) :=
  regular_slice_of_consistent hp ha t j.jointCoords jointVector jointVector_continuous
    (jointVector_truth j t p) (regular_slice_region j hp ha t) (fun y ↦ fitLog_joint j t y p)
    s m slack hs0 hs hm hc

end Regular

open ParetoClanMoving ParetoClanMixed ParetoClanCriticalJoint ParetoClanFractionalScore
open ParetoThresholdGlobal (excesses)
open ParetoJointLocal (project_product)

/-- The free coordinate as a one-coordinate embedding. -/
@[expose] def Free.embedding (j : Free) : Fin 1 ↪ Fin 4 :=
  ⟨fun _ ↦ j.index, fun _ _ _ ↦ Subsingleton.elim _ _⟩

theorem Free.coordinates (j : Free) (p : GB2.Parameter) (n : ℕ) (v : F) :
    scaledNuisance p j.embedding n v =
      j.params p (p (j.embedding 0) + (sqrt (n : ℝ))⁻¹ * v 0) := by
  have he : j.embedding 0 = j.index := rfl
  cases j <;> ext i <;> fin_cases i <;>
    simp [scaledNuisance, Held.includeCoordinates_apply, he, Free.index, Free.params, Free.pick]

/-- The family inputs for a threshold with free coordinate `j`. -/
structure Inputs (j : Free) : Prop where
  /-- Outside a deterministic rectangle every trial scores at most a given
  benchmark once few observations lie near the sample minimum. -/
  box : ∀ {p : GB2.Parameter}, p ∈ GB2.domain → 1 < p 0 * p 1 → ∃ ε > (0 : ℝ),
    ∀ (t B : ℝ) {δ : ℝ}, 0 < δ → ∃ K : Set (ℝ × ℝ), IsCompact K ∧ K ⊆ region ∧
      (t, p j.index) ∈ K ∧ ∀ n (d : ℕ → ℝ), (∀ i, t < d i) →
        (∃ i ∈ Finset.range n, d i ≤ t + δ) →
        (∑ i ∈ Finset.range n, if d i ≤ t + 2 * δ then (1 : ℝ) else 0) ≤ (n : ℝ) * ε →
        ∀ z ∈ region \ K, ∑ i ∈ Finset.range n, criterion (Free.params j) p (d i) z ≤
          (((n : ℝ) * B : ℝ) : EReal)
  /-- An integrable envelope for the densities on every compact set of trials. -/
  envelope : ∀ {p : GB2.Parameter}, p ∈ GB2.domain → 1 < p 0 * p 1 →
    ∀ {K : Set (ℝ × ℝ)}, IsCompact K → K ⊆ region → K.Nonempty →
      ∃ G : ℝ → ℝ, Measurable G ∧ (∀ x, 0 ≤ G x) ∧ Integrable G ∧
        ∀ x z, z ∈ K → D x (z.1, j.params p z.2) ≤ G x
  /-- Negative mean curvature in the pure nuisance direction. -/
  curvature : ∀ {p : GB2.Parameter}, p ∈ GB2.domain → ∀ {w : ℝ × ℝ},
    w ∈ Metric.sphere (0 : ℝ × ℝ) 1 → w.1 = 0 →
    Integrable (fun x ↦ ParetoJointCurvature.curv j p x (0, p j.index) w)
      (law 0 (p 3) (p 0) (p 1) (p 2)) →
    (∫ x, ParetoJointCurvature.curv j p x (0, p j.index) w ∂law 0 (p 3) (p 0) (p 1) (p 2)) < 0

namespace Inputs

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {j : Free} {p : GB2.Parameter}

/-- At truth the criterion is finite, so the exterior bound gives a compact
comparison with an empirical gap. -/
theorem exterior (H : Inputs j) (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) :
    ∃ K : Set (ℝ × ℝ), IsCompact K ∧ K ⊆ region ∧ (t, p j.index) ∈ K ∧
      ExteriorGap P (extendedTotal s (criterion (Free.params j) p)) region K 1 := by
  obtain ⟨ε, he, box⟩ := H.box hp ha
  exact ParetoScaleGlobal.exterior_of_box hp t s he (b := p j.index)
    (L := criterion (Free.params j) p)
    (fun x ↦ congrArg (fun q ↦ LocalRootExtended.densityLog (D x (t, q))) (j.params_truth p))
    (box t)

/-- The measurable data rule maximizes with probability tending to one. -/
theorem exists_global_fit (H : Inputs j) (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1) (t : ℝ)
    (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) :
    ∃ m, ExactMaximum P (extendedTotal s (criterion (Free.params j) p)) region m := by
  obtain ⟨K, hK, hKD, ht, hg⟩ := H.exterior hp ha t s
  obtain ⟨a, h⟩ := exists_global_rule (Free.params j) (joint_continuous j hp ha)
  obtain ⟨m, hm, _⟩ := global_fit_of_rule (Free.params j) s (joint_continuous j hp ha) hg hK hKD
    ⟨_, ht⟩ h
  exact ⟨m, hm⟩

theorem global_near_consistent (H : Inputs j) (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω (ℝ × ℝ)) (slack : ℕ → Ω → ℝ)
    (hs0 : ∀ n ω, 0 ≤ slack n ω) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : NearMaximum P (extendedTotal s (criterion (Free.params j) p)) region m slack) :
    Consistent P m.estimate (t, p j.index) := by
  obtain ⟨K, hK, hKD, ht, hg⟩ := H.exterior hp ha t s
  exact compact_consistent j hp ha t hK hKD ht (H.envelope hp ha hK hKD ⟨_, ht⟩) s m slack hs0 hs
    (hg.restrict one_pos hKD hs hm)

omit [IsProbabilityMeasure P] in
private theorem zero_slack :
    TendstoInMeasure P (fun _ : ℕ ↦ fun _ ↦ (0 : ℝ)) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  simp [hε.not_ge]

theorem global_consistent (H : Inputs j) (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ExactMaximum P (extendedTotal s (criterion (Free.params j) p)) region m) :
    Consistent P m.estimate (t, p j.index) :=
  H.global_near_consistent hp ha t s m (fun _ _ ↦ 0) (fun _ _ ↦ le_rfl) zero_slack
    (Frechet.ExtendedMaximizes.near_zero
      (show Frechet.ExtendedMaximizes s (criterion (Free.params j) p) region m from hm))

theorem regular_near_limit (H : Inputs j) (hp : p ∈ GB2.domain) (ha : 2 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω (ℝ × ℝ)) (slack : ℕ → Ω → ℝ)
    (hs0 : ∀ n ω, 0 ≤ slack n ω) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : NearMaximum P (extendedTotal s (criterion (Free.params j) p)) region m slack) :
    Efficient P (fun n ω ↦ jointVector (m.estimate n ω)) (jointVector (t, p j.index))
      ((ParetoClanJoint.information p).submatrix j.jointCoords j.jointCoords) :=
  regular_near_of_consistent j hp ha t s m slack hs0 hs hm
    (H.global_near_consistent hp (one_lt_two.trans ha) t s m slack hs0 hs hm)

theorem regular_limit (H : Inputs j) (hp : p ∈ GB2.domain) (ha : 2 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ExactMaximum P (extendedTotal s (criterion (Free.params j) p)) region m) :
    Efficient P (fun n ω ↦ jointVector (m.estimate n ω)) (jointVector (t, p j.index))
      ((ParetoClanJoint.information p).submatrix j.jointCoords j.jointCoords) :=
  H.regular_near_limit hp ha t s m (fun _ _ ↦ 0) (fun _ _ ↦ le_rfl) zero_slack
    (Frechet.ExtendedMaximizes.near_zero
      (show Frechet.ExtendedMaximizes s (criterion (Free.params j) p) region m from hm))

/-- A single event controls the entire set of maximizers. -/
theorem localizes_all (H : Inputs j) (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) {r : ℝ} (hr : 0 < r) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → (∀ i, t < s.obs i ω) ∧
        ∀ q ∈ region, IsMaxOn (extendedTotal s (criterion (Free.params j) p) n ω) region q →
          dist q (t, p j.index) < r := by
  obtain ⟨K, hK, hKD, ht, hg⟩ := H.exterior hp ha t s
  obtain ⟨δ, hδ, hex⟩ := compact_exclusion j hp ha t hK hKD ht
    (H.envelope hp ha hK hKD ⟨_, ht⟩) s r hr
  exact ParetoJointTransfer.localizes_all (fun z : ℝ × ℝ ↦ (z.1, Free.params j p z.2))
    (θ := (t, p j.index)) (congrArg (Prod.mk t) (j.params_truth p)) s hKD ht hg hδ hex

/-- One event of asymptotically full probability gives both existence and
uniqueness over the entire open half-plane. -/
theorem global_unique (H : Inputs j) (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) :
    Tendsto (fun n ↦ P {ω | ¬ ∃! q, q ∈ region ∧
      IsMaxOn (extendedTotal s (criterion (Free.params j) p) n ω) region q}) atTop (𝓝 0) := by
  obtain ⟨r, hr, A, hA, _, hc⟩ :=
    ParetoJointCurvature.strictConcave_event_all hp ha (H.curvature hp) (excesses t p s)
  obtain ⟨B, hB, hl⟩ := H.localizes_all hp ha t s hr
  exact ParetoJointTransfer.global_unique (Free.params j) (p j.index) (j.index_pos hp) t s
    (H.exists_global_fit hp ha t s) (A := A) (B := B) hA hc hB hl

/-- At exponent two the endpoint and the free coordinate have independent
Gaussian limits with different normalizations. -/
theorem critical_limit (H : Inputs j) (hp : p ∈ GB2.domain) (ha : p 0 * p 1 = 2)
    {v : ℝ} (hv : (freeInformation p j.embedding)⁻¹ 0 0 = v)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ExactMaximum P (extendedTotal s (criterion (Free.params j) p)) region m) :
    TendstoInDistribution (fun n ω ↦
      (Endpoint.criticalRate n * ((m.estimate n ω).1 - t),
        sqrt (n : ℝ) * ((m.estimate n ω).2 - p j.index))) atTop id (fun _ ↦ P)
      ((gaussianReal 0 (critCoefficient p)⁻¹.toNNReal).prod (gaussianReal 0 v.toNNReal)) := by
  have ha1 : 1 < p 0 * p 1 := by linarith
  obtain ⟨x, hl, hx⟩ := ParetoJointLocal.critical_local j.embedding (j.params p)
    (j.coordinates p) hp ha (excesses t p s)
  have h := reflected_limit (Free.params j) (p j.index) p t s m hm
    (H.global_consistent hp ha1 t s m hm)
    (ParetoJointCurvature.outward_agreement hp ha1 (H.curvature hp) (excesses t p s))
    Endpoint.criticalRate_atTop hl hx
  simpa only [gaussianReal_map_neg, neg_zero, hv] using
    project_product (freeMoments hp j.embedding).posDef h

/-- The Poisson root changes sign for the lower endpoint. The free
coordinate uses the information for a fixed endpoint and is independent
of the root. -/
theorem fractional_limit (H : Inputs j) (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (ha2 : p 0 * p 1 < 2) {v : ℝ} (hv : (freeInformation p j.embedding)⁻¹ 0 0 = v)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ExactMaximum P (extendedTotal s (criterion (Free.params j) p)) region m) :
    let := Endpoint.poissonLaw_probability (exponent p)
    TendstoInDistribution (fun n ω ↦
      (rate p n * ((m.estimate n ω).1 - t), sqrt (n : ℝ) * ((m.estimate n ω).2 - p j.index)))
      atTop id (fun _ ↦ P)
      (((Endpoint.poissonLaw (exponent p)).map (fun z ↦ -Endpoint.poissonRoot (exponent p) z)).prod
        (gaussianReal 0 v.toNNReal)) := by
  let := Endpoint.poissonLaw_probability (exponent p)
  let := (Measure.isProbabilityMeasure_map_iff
    (Endpoint.measurable_poissonRoot (exponent p)).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (Endpoint.poissonLaw (exponent p)))
  obtain ⟨x, hl, hx⟩ := ParetoJointLocal.fractional_local j.embedding (j.params p)
    (j.coordinates p) hp ha ha2 (excesses t p s)
  have h := reflected_limit (Free.params j) (p j.index) p t s m hm
    (H.global_consistent hp ha t s m hm)
    (ParetoJointCurvature.outward_agreement hp ha (H.curvature hp) (excesses t p s))
    (Edge.scale_tendsto (edge_law hp)) hl hx
  have h' := project_product (freeMoments hp j.embedding).posDef h
  rw! [Measure.map_map continuous_neg.measurable
    (Endpoint.measurable_poissonRoot (exponent p))] at h'
  rw! [hv] at h'
  exact h'

end Inputs

end Asymptotics.ParetoJointTransfer
end
