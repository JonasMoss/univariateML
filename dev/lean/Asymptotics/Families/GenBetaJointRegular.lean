module

public import Asymptotics.Families.GenBetaMovingLimit
public import Asymptotics.Confine.Restriction
public import Asymptotics.Basic.ExtendedArgmax

set_option linter.style.header false

/-!
# Global regular limits on held-coordinate beta slices

A continuous recovery map returns the free coordinates from endpoint
displacement and the three shapes. An exterior likelihood gap around
truth therefore allows restriction to a compact neighborhood where the
joint information theorem applies. The reported endpoint is exp(-t).

## Deviations

The regular limit assumes the moving edge shape exceeds two. The exterior
gap is an input for the given slice. The near-maximizer version assumes
a total log likelihood loss tending to zero in probability.
-/

@[expose] public section

open Set Filter Topology MeasureTheory

namespace Asymptotics.GenBetaJointRegular

open GenBetaPowerLocal GenBetaMoving

variable {k : ℕ}

local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "W" => EuclideanSpace ℝ (Fin 4)

noncomputable def chart (t : ℝ) (p : V) (e : Fin k ↪ Fin 4) (z : F) : ℝ × V :=
  (freeChart t p e z 0 - t, tail (freeChart t p e z))

noncomputable def recover (t : ℝ) (e : Fin k ↪ Fin 4) (z : ℝ × V) : F :=
  Held.freeTruth e (report (t + z.1) z.2)

def region (t : ℝ) (p : V) (e : Fin k ↪ Fin 4) : Set F :=
  {z | tail (freeChart t p e z) ∈ positiveDomain}

noncomputable def criterion (t : ℝ) (p : V) (e : Fin k ↪ Fin 4) (y : ℝ) (z : F) : EReal :=
  fitLog t y (freeChart t p e z)

theorem chart_continuous (t : ℝ) (p : V) (e : Fin k ↪ Fin 4) :
    Continuous (chart t p e) := by
  have h := (freeChart_isometry t p e).continuous
  exact (((PiLp.continuous_apply 2 _ 0).comp h).sub continuous_const).prodMk
    (tail_continuous.comp h)

theorem chart_truth (t : ℝ) (p : V) (e : Fin k ↪ Fin 4) :
    chart t p e (Held.freeTruth e (report t p)) = (0, p) := by
  rw [chart, freeChart_truth, report_zero, sub_self, report_tail]

theorem recover_continuous (t : ℝ) (e : Fin k ↪ Fin 4) : Continuous (recover t e) := by
  have h : Continuous (fun z : ℝ × V ↦ report (t + z.1) z.2) := by
    apply (PiLp.continuous_toLp 2 _).comp
    apply continuous_pi
    intro i
    refine Fin.cases ?_ (fun j ↦ ?_) i
    · exact continuous_const.add continuous_fst
    · exact (PiLp.continuous_apply 2 _ j).comp continuous_snd
  apply (PiLp.continuous_toLp 2 _).comp
  exact continuous_pi fun i ↦ (PiLp.continuous_apply 2 _ (e i)).comp h

theorem left_inverse (t : ℝ) (p : V) (e : Fin k ↪ Fin 4) :
    Function.LeftInverse (recover t e) (chart t p e) := by
  intro z
  have h (x : W) : report (t + (x 0 - t)) (tail x) = x := by
    rw [add_sub_cancel]
    ext i
    refine Fin.cases ?_ (fun _ ↦ ?_) i <;> rfl
  change Held.freeTruth e (report (t + (freeChart t p e z 0 - t))
    (tail (freeChart t p e z))) = z
  rw [h]
  ext i
  exact Held.chart_free e (report t p) z i

theorem held_shape (t : ℝ) (p : V) (e : Fin k ↪ Fin 4) (he : (3 : Fin 4) ∉ range e) (z : F) :
    (chart t p e z).2 2 = p 2 := by
  change freeChart t p e z 3 = report t p 3
  exact Held.chart_held e (report t p) z he

theorem criterion_chart (t : ℝ) (p : V) (e : Fin k ↪ Fin 4) (y : ℝ) (z : F) :
    criterion t p e y z = LocalRootExtended.densityLog
      (density (chart t p e z).1 (chart t p e z).2 (Real.exp y)) := by
  rw [criterion, fitLog_eq, chart]
  simp only [density, sub_lt_iff_lt_add, add_comm (Real.exp y) t,
    show Real.exp y - (freeChart t p e z 0 - t) = t + Real.exp y - freeChart t p e z 0 by ring]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V}

omit [IsProbabilityMeasure P] in
private theorem compact_restriction (hp : p ∈ positiveDomain) (hreg : 2 < p 2)
    (t : ℝ) (e : Fin k ↪ Fin 4) (s : IIDSample P (law p))
    (hg : ∀ K ∈ 𝓝 (Held.freeTruth e (report t p)), ∃ δ > 0,
      ExteriorGap P (extendedTotal s (criterion t p e)) (region t p e) K δ)
    (m : EstimatorSequence Ω F) (slack : ℕ → Ω → ℝ)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : NearMaximum P (extendedTotal s (criterion t p e)) (region t p e) m slack) :
    ∃ K : Set F, IsCompact K ∧ K ⊆ Metric.closedBall (Held.freeTruth e (report t p))
      (regularRadius hp hreg t) ∧ Held.freeTruth e (report t p) ∈ interior K ∧
      NearMaximum P (extendedTotal s (criterion t p e)) K m slack := by
  obtain ⟨K, hK, hKD, ht⟩ := exists_compact_slice hp hreg t e
  obtain ⟨δ, hδ, hgK⟩ := hg K (mem_interior_iff_mem_nhds.mp ht)
  refine ⟨K, hK, hKD, ht, hgK.restrict hδ ?_ hs hm⟩
  intro z hz
  have hb : freeChart t p e z ∈ Metric.closedBall (report t p) (regularRadius hp hreg t) := by
    rw [Metric.mem_closedBall, ← freeChart_truth t p e, (freeChart_isometry t p e).dist_eq]
    exact Metric.mem_closedBall.mp (hKD hz)
  exact ((regularRadius_spec hp hreg t).2.1 hb).1

theorem regular_near_limit (hp : p ∈ positiveDomain) (hreg : 2 < p 2)
    (t : ℝ) (e : Fin k ↪ Fin 4) (s : IIDSample P (law p))
    (hg : ∀ K ∈ 𝓝 (Held.freeTruth e (report t p)), ∃ δ > 0,
      ExteriorGap P (extendedTotal s (criterion t p e)) (region t p e) K δ)
    (m : EstimatorSequence Ω F) (slack : ℕ → Ω → ℝ)
    (hs0 : ∀ n ω, 0 ≤ slack n ω) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : NearMaximum P (extendedTotal s (criterion t p e)) (region t p e) m slack) :
    Efficient P m.estimate (Held.freeTruth e (report t p))
      ((jointInformation p).submatrix e e) := by
  obtain ⟨K, hK, hKD, ht, h⟩ := compact_restriction hp hreg t e s hg m slack hs hm
  exact (compact_slice_limit hp hreg t e s hK hKD ht m slack hs0 hs h).2.1

theorem reported_regular_near_limit (hp : p ∈ positiveDomain) (hreg : 2 < p 2)
    (t : ℝ) (e : Fin k ↪ Fin 4) (s : IIDSample P (law p))
    (hg : ∀ K ∈ 𝓝 (Held.freeTruth e (report t p)), ∃ δ > 0,
      ExteriorGap P (extendedTotal s (criterion t p e)) (region t p e) K δ)
    (m : EstimatorSequence Ω F) (slack : ℕ → Ω → ℝ)
    (hs0 : ∀ n ω, 0 ≤ slack n ω) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : NearMaximum P (extendedTotal s (criterion t p e)) (region t p e) m slack) :
    Efficient P (fun n ↦ reportedMap e ∘ m.estimate n)
      (reportedMap e (Held.freeTruth e (report t p)))
      (Reparam.targetInformation (reportedJacobian e (Held.freeTruth e (report t p)))
        ((jointInformation p).submatrix e e)) := by
  obtain ⟨K, hK, hKD, ht, h⟩ := compact_restriction hp hreg t e s hg m slack hs hm
  exact reported_compact_slice_limit hp hreg t e s hK hKD ht m slack hs0 hs h

theorem regular_limit (hp : p ∈ positiveDomain) (hreg : 2 < p 2)
    (t : ℝ) (e : Fin k ↪ Fin 4) (s : IIDSample P (law p))
    (hg : ∀ K ∈ 𝓝 (Held.freeTruth e (report t p)), ∃ δ > 0,
      ExteriorGap P (extendedTotal s (criterion t p e)) (region t p e) K δ)
    (m : EstimatorSequence Ω F)
    (hm : ExactMaximum P (extendedTotal s (criterion t p e)) (region t p e) m) :
    Efficient P m.estimate (Held.freeTruth e (report t p))
      ((jointInformation p).submatrix e e) := by
  apply regular_near_limit hp hreg t e s hg m (fun _ _ ↦ 0) (fun _ _ ↦ le_rfl)
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  · exact Frechet.ExtendedMaximizes.near_zero
      (show Frechet.ExtendedMaximizes s (criterion t p e) (region t p e) m from hm)

theorem reported_regular_limit (hp : p ∈ positiveDomain) (hreg : 2 < p 2)
    (t : ℝ) (e : Fin k ↪ Fin 4) (s : IIDSample P (law p))
    (hg : ∀ K ∈ 𝓝 (Held.freeTruth e (report t p)), ∃ δ > 0,
      ExteriorGap P (extendedTotal s (criterion t p e)) (region t p e) K δ)
    (m : EstimatorSequence Ω F)
    (hm : ExactMaximum P (extendedTotal s (criterion t p e)) (region t p e) m) :
    Efficient P (fun n ↦ reportedMap e ∘ m.estimate n)
      (reportedMap e (Held.freeTruth e (report t p)))
      (Reparam.targetInformation (reportedJacobian e (Held.freeTruth e (report t p)))
        ((jointInformation p).submatrix e e)) := by
  apply reported_regular_near_limit hp hreg t e s hg m (fun _ _ ↦ 0) (fun _ _ ↦ le_rfl)
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  · exact Frechet.ExtendedMaximizes.near_zero
      (show Frechet.ExtendedMaximizes s (criterion t p e) (region t p e) m from hm)

end Asymptotics.GenBetaJointRegular
end
