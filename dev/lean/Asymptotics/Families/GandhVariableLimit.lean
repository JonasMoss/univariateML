module

public import Asymptotics.Families.GandhVariableBase
public import Asymptotics.Families.GandhSkewShapes
import Mathlib.LinearAlgebra.Matrix.Notation

/-!
# The Tukey coordinate laws when skew is free

The central limit theorem is applied in the positive-tail interior.
The estimator may maximize over the nonnegative-tail set, since
consistency localizes it to the interior with probability tending to one.

## Deviations

The estimator is measurable and maximizes with probability tending
to one. Consistency is stated separately for arbitrary held slices.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport

open Asymptotics.GandhSkew

namespace Asymptotics.GandhVariable

noncomputable section

variable {g x z : ℝ}

variable {p q : P4}

open Asymptotics.Held
open scoped Matrix

variable {d : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {S : Set P4}

abbrev Block (d : ℕ) := EuclideanSpace ℝ (Fin d)

def unpack (p : P4) : E := !₂[p.1.1.1, p.1.1.2, p.1.2, p.2]

theorem pack_unpack (p : P4) : pack (unpack p) = p := rfl

theorem cont_unpack : Continuous unpack := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i
  · exact continuous_fst.fst.fst
  · exact continuous_fst.fst.snd
  · exact continuous_fst.snd
  · exact continuous_snd

def extract (e : Fin d ↪ Fin 4) (q : P4) : Block d := freeTruth e (unpack q)

theorem cont_extract (e : Fin d ↪ Fin 4) : Continuous (extract e) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin d ↦ ℝ)).comp
  exact continuous_pi fun i ↦ (pr (e i)).continuous.comp cont_unpack

def projected (e : Fin d ↪ Fin 4) (m : EstimatorSequence Ω P4) : EstimatorSequence Ω (Block d) :=
  ⟨fun n ω ↦ extract e (m.estimate n ω),
    fun n ↦ (cont_extract e).measurable.comp (m.measurable_estimate n)⟩

def liftBlock (e : Fin d ↪ Fin 4) (p : P4) :=
  chart (includeCoordinates e) (unpack p) (extract e p)

structure Slice (p : P4) (S : Set P4) (e : Fin d ↪ Fin 4) : Prop where
  held : ∀ z, pack (liftBlock e p z) ∈ domain → pack (liftBlock e p z) ∈ S
  recover : ∀ q ∈ S, liftBlock e p (extract e q) = unpack q

theorem as_sum {n : ℕ} (x : Fin n → ℝ) (hu : unpack q ∈ O) :
    likelihood n x q = exp (∑ i, ell (x i) (unpack q)) := by
  rw [Real.exp_sum]
  exact Finset.prod_congr rfl (fun i _ ↦ (exp_ell hu _).symm)

omit [IsProbabilityMeasure P] in
theorem projected_consistent (e : Fin d ↪ Fin 4) (m : EstimatorSequence Ω P4)
    (hc : Consistent P m.estimate p) :
    Consistent P (projected e m).estimate (extract e p) := by
  rw [Consistent, tendstoInMeasure_iff_dist] at hc ⊢
  intro ε hε
  obtain ⟨δ, hδ, ht⟩ := Metric.continuousAt_iff.mp
    ((cont_extract e).continuousAt (x := p)) ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds (hc δ hδ)
    (fun _ ↦ bot_le) (fun _ ↦ measure_mono ?_)
  exact fun _ h ↦ le_of_not_gt fun h' ↦ (not_lt.mpr h) (ht h')

omit [IsProbabilityMeasure P] in
theorem projected_max (hp : unpack p ∈ O) (e : Fin d ↪ Fin 4) (hs : Slice p S e)
    (s : IIDSample P (ν p)) (m : EstimatorSequence Ω P4)
    (hc : Consistent P m.estimate p) (hm : StrongCriterion.Maximizes s likelihood S m) :
    MaximizesInProbability s (fun x z ↦ ell x (liftBlock e p z))
      (liftBlock e p ⁻¹' O) (projected e m) := by
  obtain ⟨δ, hδ, ht⟩ := Metric.isOpen_iff.mp (open_O.preimage cont_unpack) p hp
  rw [Consistent, tendstoInMeasure_iff_dist] at hc
  have hb := (hc δ hδ).add hm
  rw [zero_add] at hb
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hb
    (fun _ ↦ bot_le) (fun n ↦ le_trans (measure_mono ?_) (measure_union_le _ _))
  intro ω hbad
  by_contra h
  have hmem : unpack (m.estimate n ω) ∈ O := ht (Metric.mem_ball.mpr
    (lt_of_not_ge (fun h' ↦ h (Or.inl h'))))
  have hmax : m.estimate n ω ∈ S ∧
      IsMaxOn (likelihood n (fun i : Fin n ↦ s.obs i ω)) S (m.estimate n ω) :=
    Classical.byContradiction fun h' ↦ h (Or.inr h')
  apply hbad
  have he : liftBlock e p ((projected e m).estimate n ω) = unpack (m.estimate n ω) :=
    hs.recover _ hmax.1
  refine ⟨show liftBlock e p _ ∈ O by rw [he]; exact hmem, fun z hz ↦ ?_⟩
  let x : Fin n → ℝ := fun i ↦ s.obs i ω
  have h' : likelihood n x (pack (liftBlock e p z)) ≤ likelihood n x (m.estimate n ω) :=
    hmax.2 (hs.held z (pack_mem hz))
  have eqv (w : Block d) (hw : liftBlock e p w ∈ O) :
      likelihood n x (pack (liftBlock e p w)) = exp (∑ i, ell (x i) (liftBlock e p w)) := by
    rw [Real.exp_sum]
    exact Finset.prod_congr rfl (fun i _ ↦ (exp_ell hw _).symm)
  rw [eqv z hz, as_sum x hmem, exp_le_exp] at h'
  change (∑ i ∈ Finset.range n, ell (s.obs i ω) (liftBlock e p z)) ≤
    ∑ i ∈ Finset.range n, ell (s.obs i ω) (liftBlock e p ((projected e m).estimate n ω))
  rw [he, ← Fin.sum_univ_eq_sum_range, ← Fin.sum_univ_eq_sum_range]
  exact h'

theorem limit (hp : unpack p ∈ O) (e : Fin d ↪ Fin 4) (hs : Slice p S e)
    (s : IIDSample P (ν p)) (m : EstimatorSequence Ω P4)
    (hc : Consistent P m.estimate p) (hm : StrongCriterion.Maximizes s likelihood S m) :
    Efficient P (projected e m).estimate (extract e p)
      ((information (unpack p)).submatrix e e) := by
  let _ : IsProbabilityMeasure (ν (pack (unpack p))) :=
    GandhTail.prob (p := p.1) ⟨hp.1, hp.2.le⟩ p.2
  obtain ⟨⟨loc⟩, mom, mean⟩ := local_data hp
  exact (coordinate_mle_limit_of_consistent (sample := s) loc mean mom (subset_refl _) e
    (projected_consistent e m hc) (projected_max hp e hs s m hc hm)).2

def skewOnly : Fin 1 ↪ Fin 4 := ⟨![3], by decide⟩

def medianSkew : Fin 2 ↪ Fin 4 := ⟨![0, 3], by decide⟩

def scaleSkew : Fin 2 ↪ Fin 4 := ⟨![1, 3], by decide⟩

def tailSkew : Fin 2 ↪ Fin 4 := ⟨![2, 3], by decide⟩

theorem recover (p q : P4) (e : Fin d ↪ Fin 4)
    (h : ∀ i ∉ range e, unpack q i = unpack p i) :
    liftBlock e p (extract e q) = unpack q := by
  ext i
  by_cases hi : i ∈ range e
  · obtain ⟨j, rfl⟩ := hi
    exact chart_free e (unpack p) _ j
  · exact (chart_held e (unpack p) _ hi).trans (h i hi).symm

theorem slice_skew (p : P4) : Slice p (allowed p {p.1.2}) skewOnly := by
  constructor
  · intro z hz
    have h (i : Fin 4) (hi : i ≠ 3) : liftBlock skewOnly p z i = unpack p i :=
      chart_held skewOnly (unpack p) z (i := i) (by
        rintro ⟨j, rfl⟩
        fin_cases j
        exact hi rfl)
    exact ⟨⟨hz, Prod.ext (h 0 (by decide)) (h 1 (by decide))⟩, h 2 (by decide)⟩
  · intro q hq
    apply recover
    intro i hi
    fin_cases i
    · exact congrArg Prod.fst hq.1.2
    · exact congrArg Prod.snd hq.1.2
    · exact hq.2
    · exact (hi ⟨0, rfl⟩).elim

theorem slice_shapes (p : P4) : Slice p (allowed p univ) tailSkew := by
  constructor
  · intro z hz
    refine ⟨⟨hz, Prod.ext ?_ ?_⟩, trivial⟩
    · exact chart_held tailSkew (unpack p) z (i := 0) (by
        rintro ⟨j, hj⟩
        fin_cases j <;> contradiction)
    · exact chart_held tailSkew (unpack p) z (i := 1) (by
        rintro ⟨j, hj⟩
        fin_cases j <;> contradiction)
  · intro q hq
    apply recover
    intro i hi
    fin_cases i
    · exact congrArg Prod.fst hq.1.2
    · exact congrArg Prod.snd hq.1.2
    · exact (hi ⟨0, rfl⟩).elim
    · exact (hi ⟨1, rfl⟩).elim

def GaussianFit (_s : IIDSample P (ν p)) (e : Fin d ↪ Fin 4)
    (m : EstimatorSequence Ω P4) : Prop :=
  Consistent P m.estimate p ∧
    Efficient P (projected e m).estimate (extract e p)
      ((information (unpack p)).submatrix e e)

theorem skew_only_limit (hp : p ∈ domain) (ht : 0 < p.1.2) (s : IIDSample P (ν p))
    (m : EstimatorSequence Ω P4)
    (hm : StrongCriterion.Maximizes s likelihood (allowed p {p.1.2}) m) :
    GaussianFit s skewOnly m := by
  have hc := GandhSkew.consistent hp s isClosed_singleton rfl m hm
  exact ⟨hc, limit ⟨hp.1, ht⟩ _ (slice_skew p) s m hc hm⟩

theorem shapes_limit (hp : p ∈ domain) (ht : 0 < p.1.2) (s : IIDSample P (ν p))
    (m : EstimatorSequence Ω P4)
    (hm : StrongCriterion.Maximizes s likelihood (allowed p univ) m) :
    GaussianFit s tailSkew m := by
  have hc := GandhSkew.consistent hp s isClosed_univ trivial m hm
  exact ⟨hc, limit ⟨hp.1, ht⟩ _ (slice_shapes p) s m hc hm⟩

def medianSkewDomain (p : P4) :=
  {q : P4 | q.1.1.2 = p.1.1.2 ∧ q.1.2 = p.1.2}

def scaleSkewDomain (p : P4) :=
  {q : P4 | q.1.1.1 = p.1.1.1 ∧ 0 < q.1.1.2 ∧ q.1.2 = p.1.2}

theorem slice_median (p : P4) : Slice p (medianSkewDomain p) medianSkew := by
  constructor
  · intro z _
    constructor
    · exact chart_held medianSkew (unpack p) z (i := 1) (by
        rintro ⟨j, hj⟩
        fin_cases j <;> contradiction)
    · exact chart_held medianSkew (unpack p) z (i := 2) (by
        rintro ⟨j, hj⟩
        fin_cases j <;> contradiction)
  · intro q hq
    apply recover
    intro i hi
    fin_cases i
    · exact (hi ⟨0, rfl⟩).elim
    · exact hq.1
    · exact hq.2
    · exact (hi ⟨1, rfl⟩).elim

theorem slice_scale (p : P4) : Slice p (scaleSkewDomain p) scaleSkew := by
  constructor
  · intro z hz
    refine ⟨?_, hz.1, ?_⟩
    · exact chart_held scaleSkew (unpack p) z (i := 0) (by
        rintro ⟨j, hj⟩
        fin_cases j <;> contradiction)
    · exact chart_held scaleSkew (unpack p) z (i := 2) (by
        rintro ⟨j, hj⟩
        fin_cases j <;> contradiction)
  · intro q hq
    apply recover
    intro i hi
    fin_cases i
    · exact hq.1
    · exact (hi ⟨0, rfl⟩).elim
    · exact hq.2.2
    · exact (hi ⟨1, rfl⟩).elim

theorem median_skew_limit (hp : p ∈ domain) (ht : 0 < p.1.2) (s : IIDSample P (ν p))
    (m : EstimatorSequence Ω P4)
    (hm : StrongCriterion.Maximizes s likelihood (medianSkewDomain p) m)
    (hc : Consistent P m.estimate p) :
    GaussianFit s medianSkew m :=
  ⟨hc, limit ⟨hp.1, ht⟩ _ (slice_median p) s m hc hm⟩

theorem scale_skew_limit (hp : p ∈ domain) (ht : 0 < p.1.2) (s : IIDSample P (ν p))
    (m : EstimatorSequence Ω P4)
    (hm : StrongCriterion.Maximizes s likelihood (scaleSkewDomain p) m)
    (hc : Consistent P m.estimate p) :
    GaussianFit s scaleSkew m :=
  ⟨hc, limit ⟨hp.1, ht⟩ _ (slice_scale p) s m hc hm⟩
end
end Asymptotics.GandhVariable
end
