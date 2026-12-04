module

public import Asymptotics.Families.BNBinomLocal
import Mathlib.Tactic.FinCases

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace BigOperators

namespace Asymptotics.BNBinomLocal

/-- The labelled domain used when at least one of the exchangeable
coordinates is held. Holding a shape does not enforce the order. -/
def positiveDomain : Set Parameter := {p | 0 < p 0 ∧ 0 < p 1 ∧ 0 < p 2}

def swap (p : Parameter) : Parameter := WithLp.toLp 2 ![p 2,p 1,p 0]

theorem swap_swap (p : Parameter) : swap (swap p) = p := by
  ext i
  fin_cases i <;> rfl

theorem swap_pos {p : Parameter} (hp : p ∈ positiveDomain) : swap p ∈ positiveDomain :=
  ⟨hp.2.2,hp.2.1,hp.1⟩

theorem domain_pos {p : Parameter} (hp : p ∈ domain) : p ∈ positiveDomain :=
  ⟨hp.1,hp.2.1,hp.1.trans_le hp.2.2⟩

theorem swap_logDensity (k : ℕ) (p : Parameter) : logDensity k (swap p) = logDensity k p := by
  have he : chart (swap p) = ((chart p).2.2,(chart p).2.1,(chart p).1) := rfl
  unfold logDensity BNBinomOrdered.logDensity BNBinomOrdered.mass
  rw [he]
  congr 1
  unfold UnivariateML.Base8bBNBinom.gammaMass
  congr 1
  · ring_nf
  · apply Finset.prod_congr rfl
    intro j _
    ring_nf

noncomputable def canonical (p : Parameter) : Parameter :=
  if p 0 ≤ p 2 then p else swap p

theorem canonical_mem {p : Parameter} (hp : p ∈ positiveDomain) : canonical p ∈ domain := by
  unfold canonical
  split
  · rename_i h
    exact ⟨hp.1,hp.2.1,h⟩
  · rename_i h
    exact ⟨hp.2.2,hp.2.1,le_of_lt (lt_of_not_ge h)⟩

theorem canonical_logDensity (k : ℕ) (p : Parameter) : logDensity k (canonical p) = logDensity k p := by
  unfold canonical
  split
  · rfl
  · exact swap_logDensity k p

/-- If size or beta is held at the true labelled value, a swapped fit
cannot approach the ordered truth in the wrong labelling. -/
theorem canonical_separation {p q : Parameter} (hp : p ∈ regular)
    (i : Fin 3) (hi : i = 0 ∨ i = 2) (hhold : q i = p i)
    {ε : ℝ} (hε : ε ≤ dist q p) :
    min ε (p 2-p 0) ≤ dist (canonical q) p := by
  unfold canonical
  split
  · exact (min_le_left _ _).trans hε
  · apply (min_le_right _ _).trans
    rcases hi with rfl | rfl
    · have h := PiLp.dist_apply_le (swap q) p 2
      change |q 0-p 2| ≤ dist (swap q) p at h
      rw [hhold,abs_of_nonpos (sub_nonpos.mpr hp.2.2.le)] at h
      linarith
    · have h := PiLp.dist_apply_le (swap q) p 0
      change |q 2-p 0| ≤ dist (swap q) p at h
      rw [hhold,abs_of_nonneg (sub_nonneg.mpr hp.2.2.le)] at h
      exact h

theorem labelled_excludes {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ regular) (sample : IIDSample P (law p))
    (i : Fin 3) (hi : i = 0 ∨ i = 2) (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p)
       {q | q ∈ positiveDomain ∧ q i = p i ∧ ε ≤ dist q p} δ := by
  obtain ⟨δ,hδ,G,hG,hE⟩ := excludes_away (regular_domain hp) sample
    (min ε (p 2-p 0)) (lt_min hε (sub_pos.mpr hp.2.2))
  refine ⟨δ,hδ,G,hG,fun n ω hω q hq ↦ ?_⟩
  have h := hE n ω hω (canonical q) ⟨canonical_mem hq.1,canonical_separation hp i hi hq.2.1 hq.2.2⟩
  have he : meanGap sample logDensity p n ω (canonical q) = meanGap sample logDensity p n ω q := by
    unfold meanGap empiricalMean
    simp_rw [canonical_logDensity]
  rwa [he] at h

/-- Actual labelled held fit domain, for ordered regular truths, provided
one of the two shape labels is fixed. -/
theorem labelled_held_mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ regular) (sample : IIDSample P (law p))
    (e : Fin k ↪ Fin 3) (i : Fin 3) (hi : i = 0 ∨ i = 2) (hi' : i ∉ range e)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' positiveDomain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  let A := Held.includeCoordinates e
  let t := Held.freeTruth e p
  let f := Held.chart A p t
  have hf : Isometry f := Held.chart_isometry A (Held.includeCoordinates_isometry e) p t
  have hft : f t = p := by simp [f,Held.chart]
  let D := {q ∈ positiveDomain | q i = p i}
  have hslice : f ⁻¹' D = f ⁻¹' positiveDomain := by
    ext z
    exact ⟨fun hz ↦ hz.1,fun hz ↦ ⟨hz,Held.chart_held e p z hi'⟩⟩
  have ht : f t ∈ D := by rw [hft]; exact ⟨domain_pos (regular_domain hp),rfl⟩
  have hm' : MaximizesInProbability sample (fun x z ↦ logDensity x (f z)) (f ⁻¹' D) m := by
    rw [hslice]
    exact hm
  have hc : Consistent P m.estimate t := by
    let R := (neighborhood hp).radius
    apply Held.consistent_of_excludes sample hf ht (K := Metric.closedBall p R ∩ D)
      ?_ ?_ m hm'
    · rw [hft]
      obtain ⟨δ,hδ,h⟩ := labelled_excludes hp sample i hi R (neighborhood hp).radius_pos
      refine ⟨δ,hδ,h.mono ?_ le_rfl⟩
      intro q hq
      refine ⟨hq.1.1,hq.1.2,?_⟩
      by_contra! hn
      exact hq.2 ⟨hn.le,hq.1⟩
    · rw [hft]
      intro ε hε
      obtain ⟨δ,hδ,h⟩ := labelled_excludes hp sample i hi ε hε
      exact ⟨δ,hδ,h.mono (fun q hq ↦ ⟨hq.1.2.1,hq.1.2.2,hq.2⟩) le_rfl⟩
  have hmax := restrict_maximizers hp sample hf hft
    (fun _ h ↦ domain_pos (regular_domain h)) m hc hm
  have h := Held.mle_limit_of_consistent (localLikelihood hp) (mean_hessian hp) (scoreMoments hp)
    A (Held.includeCoordinates_isometry e) t m hc hmax
  simpa [A,Held.includeCoordinates_information] using h


def labelSwap : Fin 3 ≃ Fin 3 := Equiv.swap 0 2

theorem swap_apply (p : Parameter) (i : Fin 3) : swap p i = p (labelSwap i) := by
  fin_cases i <;> rfl

theorem labelSwap_involutive (i : Fin 3) : labelSwap (labelSwap i) = i :=
  Equiv.swap_apply_self _ _ _

def swappedEmbedding {k : ℕ} (e : Fin k ↪ Fin 3) : Fin k ↪ Fin 3 := e.trans labelSwap.toEmbedding

theorem swappedEmbedding_apply {k : ℕ} (e : Fin k ↪ Fin 3) (j : Fin k) :
    swappedEmbedding e j = labelSwap (e j) := rfl

theorem swap_freeTruth {k : ℕ} (e : Fin k ↪ Fin 3) (p : Parameter) :
    Held.freeTruth (swappedEmbedding e) (swap p) = Held.freeTruth e p := by
  ext j
  change swap p (labelSwap (e j)) = p (e j)
  rw [swap_apply,labelSwap_involutive]

theorem swap_chart {k : ℕ} (e : Fin k ↪ Fin 3) (p : Parameter)
    (z : EuclideanSpace ℝ (Fin k)) :
    Held.chart (Held.includeCoordinates (swappedEmbedding e)) (swap p)
       (Held.freeTruth (swappedEmbedding e) (swap p)) z =
      swap (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z) := by
  ext i
  rw [swap_apply]
  by_cases h : i ∈ range (swappedEmbedding e)
  · obtain ⟨j,rfl⟩ := h
    rw [Held.chart_free,swappedEmbedding_apply,labelSwap_involutive,Held.chart_free]
  · have h' : labelSwap i ∉ range e := by
      rintro ⟨j,hj⟩
      apply h
      exact ⟨j,by rw [swappedEmbedding_apply,hj,labelSwap_involutive]⟩
    rw [Held.chart_held (swappedEmbedding e) (swap p) z h,Held.chart_held e p z h',swap_apply]

theorem swap_positive_iff (p : Parameter) : swap p ∈ positiveDomain ↔ p ∈ positiveDomain :=
  ⟨fun h ↦ by simpa only [swap_swap] using swap_pos h,swap_pos⟩

/-- Reversed labels are treated by an exact coordinate permutation, not
by imposing ordering on a held coefficient. The free vector is unchanged:
only its index embedding in the full chart is permuted. -/
theorem reversed_held_mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ positiveDomain) (hrev : p 2 < p 0)
    (sample : IIDSample P (law (swap p)))
    (e : Fin k ↪ Fin 3) (i : Fin 3) (hi : i = 0 ∨ i = 2) (hi' : i ∉ range e)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      ((Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' positiveDomain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p)
        ((information (swap p)).submatrix (swappedEmbedding e) (swappedEmbedding e)) := by
  have hr : swap p ∈ regular := ⟨hp.2.2,hp.2.1,hrev⟩
  have hi0 : labelSwap i = 0 ∨ labelSwap i = 2 := by
    rcases hi with rfl | rfl
    · exact Or.inr rfl
    · exact Or.inl rfl
  have hi1 : labelSwap i ∉ range (swappedEmbedding e) := by
    rintro ⟨j,hj⟩
    exact hi' ⟨j,labelSwap.injective hj⟩
  have hm' : MaximizesInProbability sample
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates (swappedEmbedding e))
        (swap p) (Held.freeTruth (swappedEmbedding e) (swap p)) z))
      ((Held.chart (Held.includeCoordinates (swappedEmbedding e))
        (swap p) (Held.freeTruth (swappedEmbedding e) (swap p))) ⁻¹' positiveDomain) m := by
    have hd : (Held.chart (Held.includeCoordinates (swappedEmbedding e))
        (swap p) (Held.freeTruth (swappedEmbedding e) (swap p))) ⁻¹' positiveDomain =
        (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) ⁻¹' positiveDomain := by
      ext z
      change Held.chart (Held.includeCoordinates (swappedEmbedding e)) (swap p)
        (Held.freeTruth (swappedEmbedding e) (swap p)) z ∈ positiveDomain ↔
        Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z ∈ positiveDomain
      rw [swap_chart,swap_positive_iff]
    have hl : (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates (swappedEmbedding e))
        (swap p) (Held.freeTruth (swappedEmbedding e) (swap p)) z)) =
        (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z)) := by
      funext x z
      rw [swap_chart,swap_logDensity]
    rw [hd,hl]
    exact hm
  have h := labelled_held_mle_limit hr sample (swappedEmbedding e) (labelSwap i) hi0 hi1 m hm'
  rwa [swap_freeTruth] at h

end Asymptotics.BNBinomLocal
