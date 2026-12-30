module

public import Asymptotics.Families.GKTailRegular
import Mathlib.LinearAlgebra.Matrix.Notation

set_option linter.style.header false

/-!
# Pointwise laws for all three free-tail fits with held skew

In the two-coordinate fits the order is the free location or scale
followed by the tail. In the one-coordinate fit the only coordinate
is the tail. The covariance in each case is inverse Fisher information
in those same coordinates. At zero the Gaussian is projected onto
nonnegative tail using that information and the asymptotic probability
of exact contact is one half.

## Deviations

These pointwise results concern measurable fits attaining the global
maximum with probability tending to one. The existence results supply
such fits, without a guarantee for a particular numerical algorithm.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open Asymptotics.GQuantileBounds RealInnerProductSpace
open scoped Matrix ENNReal InnerProductSpace

namespace Asymptotics.GKTail.Regular

noncomputable section


variable {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
variable {C : Chart d} {g x : ℝ} {q : EuclideanSpace ℝ (Fin d)}
  {K : Set (EuclideanSpace ℝ (Fin d))}


variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : Param} {H : Hold} {report : Param → EuclideanSpace ℝ (Fin d)}

structure Coordinates (C : Chart d) (H : Hold) (report : Param → V) : Prop where
  cont : Continuous report
  independent : Independent C
  active : C.c ≠ 0
  held : ∀ q, (par C q).1 ∈ H
  reconstruct : ∀ p ∈ adm H, par C (report p) = p

private theorem transfer (h : Coordinates C H report) (hp : p ∈ adm H)
    (s : IIDSample P (μ g p)) (m : EstimatorSequence Ω Param)
    (hc : Consistent P m.estimate p)
    (hm : MaximizesInProbability s (L g) (adm H) m) :
    Limit P C g (report p) (fun n ω ↦ report (m.estimate n ω)) := by
  let r : EstimatorSequence Ω V :=
    ⟨fun n ω ↦ report (m.estimate n ω), fun n ↦ h.cont.measurable.comp (m.measurable_estimate n)⟩
  have hr : Consistent P r.estimate (report p) := by
    rw [Consistent, tendstoInMeasure_iff_dist] at hc ⊢
    intro ε hε
    obtain ⟨δ, hδ, he⟩ := Metric.continuousAt_iff.mp (h.cont.continuousAt (x := p)) ε hε
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hc δ hδ)
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    exact fun _ hw ↦ le_of_not_gt (fun hlt ↦ not_lt_of_ge hw (he hlt))
  have he (n : ℕ) (ω : Ω) (q : V) (hq : q ∈ fit C) :
      sampleLogLikelihood s (ell C g) n ω q =
        sampleLogLikelihood s (L g) n ω (par C q) :=
    Finset.sum_congr rfl fun i _ ↦ logD_eq hq g (s.obs i ω)
  have hm' : MaximizesInProbability s (ell C g) (fit C) r := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro ω hbad hg
    apply hbad
    have hh : par C (r.estimate n ω) = m.estimate n ω := h.reconstruct _ hg.1
    have hh' : r.estimate n ω ∈ fit C := show par C (r.estimate n ω) ∈ D by rw [hh]; exact hg.1.1
    refine ⟨hh', isMaxOn_iff.mpr fun q hq ↦ ?_⟩
    rw [he n ω q hq, he n ω _ hh', hh]
    exact hg.2 ⟨hq, h.held q⟩
  have hq : report p ∈ fit C := show par C (report p) ∈ D by rw [h.reconstruct p hp]; exact hp.1
  have hmext : μ g p = μ g (par C (report p)) := congrArg (μ g) (h.reconstruct p hp).symm
  clear hm he
  revert s
  rw [hmext]
  exact fun s hm' ↦ limit h.independent h.active hq s r hr hm'

def mChart (u : ℝ) : Chart 2 := ⟨u, 0, 0, !₂[1, 0], !₂[0, 1]⟩
def sChart (s : ℝ) : Chart 2 := ⟨0, s, !₂[1, 0], 0, !₂[0, 1]⟩
def kChart (a : ℝ × ℝ) : Chart 1 := ⟨a.1, a.2, 0, 0, !₂[1]⟩

def reportM (p : Param) : EuclideanSpace ℝ (Fin 2) := !₂[p.1.2, p.2]
def reportS (p : Param) : EuclideanSpace ℝ (Fin 2) := !₂[p.1.1, p.2]
def reportK (p : Param) : EuclideanSpace ℝ (Fin 1) := !₂[p.2]

theorem median_coordinates (u : ℝ) : Coordinates (mChart u) (fixedMedian u) reportM := by
  constructor
  · apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
      (f := fun p : Param ↦ ![p.1.2, p.2])
    apply continuous_pi
    intro i
    fin_cases i
    · exact continuous_fst.snd
    · exact continuous_snd
  · intro v _ hb hc
    simp [mChart, PiLp.inner_apply, Fin.sum_univ_two] at hb hc
    ext i
    fin_cases i <;> assumption
  · intro h
    have h' := congrArg (fun v : EuclideanSpace ℝ (Fin 2) ↦ v 1) h
    simp [mChart] at h'
  · intro q
    simp [par, mChart, fixedMedian]
  · intro p hp
    have he : p.1.1 = u := hp.2
    simp [par, mChart, reportM, PiLp.inner_apply, Fin.sum_univ_two, ← he]

theorem scale_coordinates (s : ℝ) : Coordinates (sChart s) (fixedScale s) reportS := by
  constructor
  · apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
      (f := fun p : Param ↦ ![p.1.1, p.2])
    apply continuous_pi
    intro i
    fin_cases i
    · exact continuous_fst.fst
    · exact continuous_snd
  · intro v ha _ hc
    simp [sChart, PiLp.inner_apply, Fin.sum_univ_two] at ha hc
    ext i
    fin_cases i <;> assumption
  · intro h
    have h' := congrArg (fun v : EuclideanSpace ℝ (Fin 2) ↦ v 1) h
    simp [sChart] at h'
  · intro q
    simp [par, sChart, fixedScale]
  · intro p hp
    have he : p.1.2 = s := hp.2
    simp [par, sChart, reportS, PiLp.inner_apply, Fin.sum_univ_two, ← he]

theorem tail_coordinates (a : ℝ × ℝ) : Coordinates (kChart a) {a} reportK := by
  constructor
  · apply (PiLp.continuous_toLp 2 (fun _ : Fin 1 ↦ ℝ)).comp
      (f := fun p : Param ↦ ![p.2])
    apply continuous_pi
    intro i
    fin_cases i
    exact continuous_snd
  · intro v _ _ hc
    ext i
    fin_cases i
    simpa [kChart, PiLp.inner_apply] using hc
  · intro h
    have h' := congrArg (fun v : EuclideanSpace ℝ (Fin 1) ↦ v 0) h
    simp [kChart] at h'
  · intro q
    simp [par, kChart]
  · intro p hp
    have he : p.1 = a := hp.2
    simp [par, kChart, reportK, PiLp.inner_apply, ← he]

variable (s : IIDSample P (μ g p)) (m : EstimatorSequence Ω Param)

/-- Scale and exponent free, median and skew held. -/
theorem median_held (hp : p ∈ D)
    (hm : MaximizesInProbability s (L g) (adm (fixedMedian p.1.1)) m) :
    Limit P (mChart p.1.1) g (reportM p) (fun n ω ↦ reportM (m.estimate n ω)) :=
  transfer (median_coordinates p.1.1) ⟨hp, rfl⟩ s m
    (GKTail.median_held s (S := adm (fixedMedian p.1.1)) m
      ⟨hp, rfl⟩ (subset_refl _) hm) hm

/-- Median and exponent free, scale and skew held. -/
theorem scale_held (hp : p ∈ D)
    (hm : MaximizesInProbability s (L g) (adm (fixedScale p.1.2)) m) :
    Limit P (sChart p.1.2) g (reportS p) (fun n ω ↦ reportS (m.estimate n ω)) :=
  transfer (scale_coordinates p.1.2) ⟨hp, rfl⟩ s m
    (GKTail.scale_held s (S := adm (fixedScale p.1.2)) m
      ⟨hp, rfl⟩ (subset_refl _) hm) hm

/-- Exponent as the only fitted parameter. -/
theorem tail_only (hp : p ∈ D)
    (hm : MaximizesInProbability s (L g) (adm {p.1}) m) :
    Limit P (kChart p.1) g (reportK p) (fun n ω ↦ reportK (m.estimate n ω)) := by
  have hs : adm {p.1} ⊆ adm (fixedScale p.1.2) :=
    fun u h ↦ ⟨h.1, congrArg Prod.snd (show u.1 = p.1 from h.2)⟩
  exact transfer (tail_coordinates p.1) ⟨hp, rfl⟩ s m
    (GKTail.scale_held s (S := adm {p.1}) m ⟨hp, rfl⟩ hs hm) hm

/-- The coordinate-free bound event is exact contact at zero in the
original exponent coordinate. -/
theorem Limit.contact {e : ℕ → Ω → V} (h : Limit P C g q e) (hz : (par C q).2 = 0) :
    Tendsto (fun n ↦ P {ω | (par C (e n ω)).2 = 0}) atTop (𝓝 (1 / 2)) := by
  have h0 : ⟪C.c, q⟫ = 0 := hz
  simpa only [inner_sub_right, h0, sub_zero, par] using (h.2.2.2 hz).2.2.2

/-- Existence of a measurable sequence which attains almost surely at
each positive sample size and satisfies the pointwise limit theorem. -/
def AttainedLaw (s : IIDSample P (μ g p)) (H : Hold) (C : Chart d) (report : Param → V) :=
  ∃ m : EstimatorSequence Ω Param,
    (∀ n, 0 < n → ∀ᵐ ω ∂P, m.estimate n ω ∈ adm H ∧
      IsMaxOn (sampleLogLikelihood s (L g) n ω) (adm H) (m.estimate n ω)) ∧
    Limit P C g (report p) (fun n ω ↦ report (m.estimate n ω))

theorem exists_median_held (hp : p ∈ D) :
    AttainedLaw s (fixedMedian p.1.1) (mChart p.1.1) reportM := by
  obtain ⟨m, hm, hm', _⟩ := median_fit s hp
  exact ⟨m, hm, median_held s m hp hm'⟩

theorem exists_scale_held (hp : p ∈ D) :
    AttainedLaw s (fixedScale p.1.2) (sChart p.1.2) reportS := by
  obtain ⟨m, hm, hm', _⟩ := scale_fit s hp
  exact ⟨m, hm, scale_held s m hp hm'⟩

theorem exists_tail_only (hp : p ∈ D) :
    AttainedLaw s {p.1} (kChart p.1) reportK := by
  obtain ⟨m, hm, hm', _⟩ := tail_fit s hp
  exact ⟨m, hm, tail_only s m hp hm'⟩

end
end Asymptotics.GKTail.Regular
end
