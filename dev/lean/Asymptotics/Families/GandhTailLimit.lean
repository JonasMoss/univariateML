module

public import Asymptotics.Families.GandhTailInformation
public import Asymptotics.Held.CoordinateGeneral
import Mathlib.LinearAlgebra.Matrix.Notation

/-!
# Efficient limits for free coordinates of the Tukey model

Apply the interior score theorem after restricting to a neighborhood
with positive tail. The estimator itself may be chosen by maximizing
the product of densities over the entire nonnegative-tail model.

## Deviations

The estimator is assumed consistent here. The concrete coordinate
holds discharge this requirement using the global consistency theorem.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport

namespace Asymptotics.GandhTail

noncomputable section

variable {p q : Param} {g z : ℝ}

open Asymptotics.Held
open scoped Matrix

variable {d : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {S : Hold}

abbrev Block (d : ℕ) := EuclideanSpace ℝ (Fin d)

def unpack (p : Param) : E := !₂[p.1.1,p.1.2,p.2]

theorem pack_unpack (p : Param) : pack (unpack p) = p := rfl

theorem cont_unpack : Continuous unpack := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i
  · exact continuous_fst.fst
  · exact continuous_fst.snd
  · exact continuous_snd

def extract (e : Fin d ↪ Fin 3) (q : Param) : Block d := freeTruth e (unpack q)

theorem cont_extract (e : Fin d ↪ Fin 3) : Continuous (extract e) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin d ↦ ℝ)).comp
  exact continuous_pi fun i ↦ (pr (e i)).continuous.comp cont_unpack

def projected (e : Fin d ↪ Fin 3) (m : EstimatorSequence Ω Param) : EstimatorSequence Ω (Block d) :=
  ⟨fun n ω ↦ extract e (m.estimate n ω),
    fun n ↦ (cont_extract e).measurable.comp (m.measurable_estimate n)⟩

def liftBlock (e : Fin d ↪ Fin 3) (p : Param) :=
  chart (includeCoordinates e) (unpack p) (extract e p)

structure Slice (p : Param) (S : Hold) (e : Fin d ↪ Fin 3) : Prop where
  held : ∀ z, (pack (liftBlock e p z)).1 ∈ S
  recover : ∀ q ∈ adm S, liftBlock e p (extract e q) = unpack q

theorem as_sum {n : ℕ} (x : Fin n → ℝ) (hu : unpack q ∈ O) (g : ℝ) :
    lik g x q = exp (∑ i, ell g (x i) (unpack q)) := by
  rw [Real.exp_sum]
  exact Finset.prod_congr rfl (fun i _ ↦ (exp_ell hu g _).symm)

omit [IsProbabilityMeasure P] in
theorem projected_consistent (e : Fin d ↪ Fin 3) (m : EstimatorSequence Ω Param)
    (hc : Consistent P m.estimate p) :
    Consistent P (projected e m).estimate (extract e p) := by
  rw [Consistent,tendstoInMeasure_iff_dist] at hc ⊢
  intro ε hε
  obtain ⟨δ,hδ,ht⟩ := Metric.continuousAt_iff.mp
    ((cont_extract e).continuousAt (x := p)) ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds (hc δ hδ)
    (fun _ ↦ bot_le) (fun _ ↦ measure_mono ?_)
  exact fun _ h ↦ le_of_not_gt fun h' ↦ (not_lt.mpr h) (ht h')

omit [IsProbabilityMeasure P] in
theorem projected_max (hp : unpack p ∈ O) (e : Fin d ↪ Fin 3) (hs : Slice p S e)
    (s : IIDSample P (μ g p)) (m : EstimatorSequence Ω Param)
    (hc : Consistent P m.estimate p) (hm : Fits s g (adm S) m) :
    MaximizesInProbability s (fun x z ↦ ell g x (liftBlock e p z))
      (liftBlock e p ⁻¹' O) (projected e m) := by
  obtain ⟨δ,hδ,ht⟩ := Metric.isOpen_iff.mp (open_O.preimage cont_unpack) p hp
  rw [Consistent,tendstoInMeasure_iff_dist] at hc
  have hb := (hc δ hδ).add hm
  rw [zero_add] at hb
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hb
    (fun _ ↦ bot_le) (fun n ↦ le_trans (measure_mono ?_) (measure_union_le _ _))
  intro ω hbad
  by_contra h
  have hmem : unpack (m.estimate n ω) ∈ O := ht (Metric.mem_ball.mpr
    (lt_of_not_ge (fun h' ↦ h (Or.inl h'))))
  have hmax : m.estimate n ω ∈ adm S ∧
      IsMaxOn (lik g (fun i : Fin n ↦ s.obs i ω)) (adm S) (m.estimate n ω) :=
    Classical.byContradiction fun h' ↦ h (Or.inr h')
  apply hbad
  have he : liftBlock e p ((projected e m).estimate n ω) = unpack (m.estimate n ω) :=
    hs.recover _ hmax.1
  refine ⟨show liftBlock e p _ ∈ O by rw [he]; exact hmem,fun z hz ↦ ?_⟩
  let x : Fin n → ℝ := fun i ↦ s.obs i ω
  have h' : lik g x (pack (liftBlock e p z)) ≤ lik g x (m.estimate n ω) :=
    hmax.2 ⟨pack_mem hz,hs.held z⟩
  have eqv (w : Block d) (hw : liftBlock e p w ∈ O) :
      lik g x (pack (liftBlock e p w)) = exp (∑ i, ell g (x i) (liftBlock e p w)) := by
    rw [Real.exp_sum]
    exact Finset.prod_congr rfl (fun i _ ↦ (exp_ell hw g _).symm)
  rw [eqv z hz,as_sum x hmem,exp_le_exp] at h'
  change (∑ i ∈ Finset.range n, ell g (s.obs i ω) (liftBlock e p z)) ≤
    ∑ i ∈ Finset.range n, ell g (s.obs i ω) (liftBlock e p ((projected e m).estimate n ω))
  rw [he,← Fin.sum_univ_eq_sum_range,← Fin.sum_univ_eq_sum_range]
  exact h'

theorem limit (hp : unpack p ∈ O) (e : Fin d ↪ Fin 3) (hs : Slice p S e)
    (s : IIDSample P (μ g p)) (m : EstimatorSequence Ω Param)
    (hc : Consistent P m.estimate p) (hm : Fits s g (adm S) m) :
    Efficient P (projected e m).estimate (extract e p)
      ((information g (unpack p)).submatrix e e) := by
  let _ : IsProbabilityMeasure (μ g (pack (unpack p))) := prob (pack_mem hp) g
  obtain ⟨⟨loc⟩,mom,mean⟩ := local_data hp g
  exact (coordinate_mle_limit_of_consistent (sample := s) loc mean mom (subset_refl _) e
    (projected_consistent e m hc) (projected_max hp e hs s m hc hm)).2

end
end Asymptotics.GandhTail
end
