module

public import Asymptotics.Families.SichelRegular
public import Asymptotics.Families.SichelAttainment
public import Asymptotics.Families.PoilogRegular

set_option linter.style.header false

/-!
# Measurable selection in the two mixed count families

Each data vector takes values in a countable set. We can therefore choose
a maximizer on every sample admitting one, without assuming a measurable
argmax correspondence. Closed affine slices give every coordinate hold.

## Deviations

The positive-scale lognormal and proper Sichel models have efficient limits.
On the Poisson face the lognormal model's selection theorem still applies,
but the interior efficiency theorem does not apply.
-/

@[expose] public section

open Filter Topology Set MeasureTheory

namespace Asymptotics.CountSelection

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℕ} {X : Type*} {d k : ℕ}

local notation "E" => EuclideanSpace ℝ (Fin d)
local notation "F" => EuclideanSpace ℝ (Fin k)

def Attains (s : IIDSample P ν) (L : ℕ → X → ℝ) (D : Set X) :=
  Tendsto (fun n ↦ P {ω | ¬ ∃ q ∈ D, IsMaxOn (sampleLogLikelihood s L n ω) D q})
    atTop (𝓝 0)

omit [IsProbabilityMeasure P] in
theorem choose_estimator (s : IIDSample P ν) {L : ℕ → F → ℝ} {D : Set F}
    (h : Attains s L D) : ∃ m : EstimatorSequence Ω F, MaximizesInProbability s L D m := by
  classical
  let fits (n : ℕ) (x : Fin n → ℕ) (q : F) :=
    q ∈ D ∧ IsMaxOn (finLogLikelihood L x) D q
  let pick (n : ℕ) (x : Fin n → ℕ) := if h : ∃ q, fits n x q then h.choose else 0
  let Y (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  let X (n : ℕ) (ω : Ω) (i : Fin n) := Y i ω
  have hX (n : ℕ) : Measurable (X n) :=
    Measurable.of_eval fun i ↦ (s.law i).aemeasurable.measurable_mk
  let m : EstimatorSequence Ω F := ⟨fun n ↦ pick n ∘ X n,fun n ↦
    (measurable_of_countable (f := pick n)).comp (hX n)⟩
  refine ⟨m,tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h
    (fun _ ↦ bot_le) (fun n ↦ measure_mono_ae ?_)⟩
  have he : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = Y i ω :=
    ae_all_iff.mpr (fun i ↦ (s.law i).aemeasurable.ae_eq_mk)
  filter_upwards [he] with ω hw
  intro hb hgood
  have hl : sampleLogLikelihood s L n ω = finLogLikelihood L (X n ω) := by
    funext q
    rw [sampleLogLikelihood_eq_fin]
    exact congrArg (fun x ↦ finLogLikelihood L x q) (funext fun i : Fin n ↦ hw i)
  apply hb
  rw [hl] at hgood ⊢
  have hex : ∃ q, fits n (X n ω) q := hgood
  change fits n (X n ω) (pick n (X n ω))
  unfold pick
  rw [dite_eq_left hex]
  exact hex.choose_spec

omit [IsProbabilityMeasure P] in
theorem coordinate_estimator [TopologicalSpace X] (s : IIDSample P ν)
    (L : ℕ → X → ℝ) (D : Set X) (p : E)
    (c : E → X) (v : X → E) (hv : Continuous v)
    (hc : ∀ z, c (v z) = z) (ht : ∀ z, v (c z) = z)
    (h : ∀ S : Set X, IsClosed S → c p ∈ S → Attains s L (S ∩ D))
    (e : Fin k ↪ Fin d) :
    ∃ m : EstimatorSequence Ω F, MaximizesInProbability s
      (fun n z ↦ L n (c (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z)))
      ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' (c ⁻¹' D)) m := by
  let g := Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)
  have hi : Isometry g := Held.chart_isometry _ (Held.includeCoordinates_isometry e) _ _
  let S := v ⁻¹' range g
  have hS : IsClosed S := hi.isClosedEmbedding.isClosed_range.preimage hv
  have hp : c p ∈ S := ⟨Held.freeTruth e p,by simp [ht,g,Held.chart]⟩
  apply choose_estimator
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds (h S hS hp)
    (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
  rintro ω hb ⟨q,hq,hm⟩
  obtain ⟨z,hz⟩ := hq.1
  have he : c (g z) = q := (congrArg c hz).trans (hc q)
  apply hb
  refine ⟨z,show c (g z) ∈ D from he.symm ▸ hq.2, fun w hw ↦ ?_⟩
  change sampleLogLikelihood s L n ω (c (g w)) ≤ sampleLogLikelihood s L n ω (c (g z))
  rw [he]
  exact hm (show c (g w) ∈ S ∩ D from ⟨⟨w,(ht _).symm⟩,hw⟩)

end Asymptotics.CountSelection

namespace Asymptotics.PoilogRegular

open CountSelection UnivariateML.Poilog

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : E} {k : ℕ}

local notation "F" => EuclideanSpace ℝ (Fin k)

theorem attains_restricted (hp : p ∈ admissible) (s : IIDSample P (law (coeff p)))
    (S : Set Parameter) (hS : IsClosed S) (ht : coeff p ∈ S) :
    Attains s Poilog.logDensity (S ∩ domain) := by
  let D := S ∩ domain
  have hd : IsClosed D := hS.inter (isClosed_le continuous_const continuous_snd)
  let Y (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  let X (n : ℕ) (ω : Ω) (i : Fin n) := Y i ω
  let A (n : ℕ) := {x : Fin n → ℕ | ∃ q ∈ D, IsMaxOn (finLogLikelihood Poilog.logDensity x) D q}
  have hX (n : ℕ) : Measurable (X n) :=
    Measurable.of_eval fun i ↦ (s.law i).aemeasurable.measurable_mk
  have hG (n : ℕ) : MeasurableSet (X n ⁻¹' A n) := hX n (A n).to_countable.measurableSet
  have he : ∀ᵐ ω ∂P, ∀ n,
      sampleLogLikelihood s Poilog.logDensity n ω = finLogLikelihood Poilog.logDensity (X n ω) := by
    have hobs : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = Y i ω :=
      ae_all_iff.mpr (fun i ↦ (s.law i).aemeasurable.ae_eq_mk)
    filter_upwards [hobs] with ω hw
    intro n
    funext q
    rw [sampleLogLikelihood_eq_fin]
    exact congrArg (fun x ↦ finLogLikelihood Poilog.logDensity x q) (funext fun i : Fin n ↦ hw i)
  have hg : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ X n ⁻¹' A n := by
    filter_upwards [he,Poilog.ae_eventually_exists_mle s] with ω hw ha
    filter_upwards [ha] with n hn
    have hex := hn D hd ⟨coeff p,ht,hp⟩
    rw [hw] at hex
    exact hex
  refine (tendsto_measure_compl_of_ae_eventually hG hg).congr (fun n ↦ measure_congr ?_)
  filter_upwards [he] with ω hw
  simp only [hw,mem_compl_iff,mem_preimage,A,mem_ofPred_eq,D]

theorem exists_estimator (hp : p ∈ admissible)
    (s : IIDSample P (law (coeff p))) (e : Fin k ↪ Fin 2) :
    ∃ m : EstimatorSequence Ω F, MaximizesInProbability s
      (fun n z ↦ logDensity n (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' admissible) m :=
  coordinate_estimator s Poilog.logDensity domain p coeff vector continuous_vector
    (fun _ ↦ rfl) vector_coeff (attains_restricted hp s) e

theorem exists_held_limit (hp : p ∈ interiorSet)
    (s : IIDSample P (law (coeff p))) (e : Fin k ↪ Fin 2) :
    ∃ m : EstimatorSequence Ω F, MaximizesInProbability s
      (fun n z ↦ logDensity n (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' admissible) m ∧
      Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  obtain ⟨m,hm⟩ := exists_estimator (show p ∈ admissible from (show 0 < p 1 from hp).le) s e
  exact ⟨m,hm,held_mle_limit hp s e m hm⟩

end Asymptotics.PoilogRegular

namespace Asymptotics.SichelRegular

open CountSelection UnivariateML.Sichel

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : E} {k : ℕ}

local notation "F" => EuclideanSpace ℝ (Fin k)

theorem exists_estimator (hp : p ∈ admissible)
    (s : IIDSample P (law (parameter p))) (e : Fin k ↪ Fin 3) :
    ∃ m : EstimatorSequence Ω F, MaximizesInProbability s
      (fun n z ↦ logDensity n (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' admissible) m :=
  coordinate_estimator s Sichel.logDensity (param ⁻¹' domain) p coeff vector continuous_vector
    (fun _ ↦ rfl) vector_coeff (fun _ hS ht ↦
      Sichel.attainment hS (show coeff p ∈ _ from ⟨ht,hp⟩) s) e

theorem exists_held_limit (hp : p ∈ admissible)
    (s : IIDSample P (law (parameter p))) (e : Fin k ↪ Fin 3) :
    ∃ m : EstimatorSequence Ω F, MaximizesInProbability s
      (fun n z ↦ logDensity n (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' admissible) m ∧
      Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  obtain ⟨m,hm⟩ := exists_estimator hp s e
  exact ⟨m,hm,held_mle_limit hp s e m hm⟩

end Asymptotics.SichelRegular

end
