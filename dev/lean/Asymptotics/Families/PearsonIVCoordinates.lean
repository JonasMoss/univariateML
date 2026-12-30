module

public import Asymptotics.Families.PearsonIVAttainment
public import Asymptotics.Held.CoordinateGeneral
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The implemented Pearson IV fitting domains

Coordinates 0, 1, 2, 3 denote location, scale, power and skew.
A fitted power is restricted to at least one precisely when location
and scale are both fitted. With either held, every power above one half
is allowed. The coordinate order is chosen by the injection.

## Deviations

The truth belongs to the fitting domain. This rules out misspecification
when the power bound excludes the generating law.
-/

@[expose] public section

open Set Filter Topology MeasureTheory

namespace Asymptotics.PearsonIV.Mixed.Slice

noncomputable section

variable {k : ℕ} {p : V}
local notation "F" => EuclideanSpace ℝ (Fin k)

def bounded (e : Fin k ↪ Fin 4) := (0 : Fin 4) ∈ range e ∧ 1 ∈ range e ∧ 2 ∈ range e

def chart (e : Fin k ↪ Fin 4) (p : V) :=
  Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)

def holds (e : Fin k ↪ Fin 4) (p : V) := range (chart e p) ∩ {q : V | bounded e → 1 ≤ q 2}

def domain (e : Fin k ↪ Fin 4) (p : V) := chart e p ⁻¹' (proper ∩ holds e p)

def ℓ (e : Fin k ↪ Fin 4) (p : V) (x : ℝ) (z : F) := L x (chart e p z)

theorem iso (e : Fin k ↪ Fin 4) (p : V) : Isometry (chart e p) :=
  Held.chart_isometry _ (Held.includeCoordinates_isometry e) _ _

theorem chart_truth (e : Fin k ↪ Fin 4) (p : V) : chart e p (Held.freeTruth e p) = p := by
  simp [chart,Held.chart]

theorem left (e : Fin k ↪ Fin 4) (p : V) (z : F) :
    Held.freeTruth e (chart e p z) = z := by
  ext i
  exact Held.chart_free e p z i

theorem closed (e : Fin k ↪ Fin 4) (p : V) : IsClosed (holds e p) := by
  apply (iso e p).isClosedEmbedding.isClosed_range.inter
  by_cases h : bounded e
  · simp only [h,true_implies]
    exact isClosed_le continuous_const (EuclideanSpace.proj 2).continuous
  · simp [h]

theorem valid (e : Fin k ↪ Fin 4) (p : V) : allowed p (proper ∩ holds e p) := by
  have hv {i : Fin 4} (hi : i ∉ range e) : ∀ q ∈ proper ∩ holds e p, q i = p i := by
    rintro _ ⟨_,⟨z,rfl⟩,_⟩
    exact Held.chart_held e p z hi
  by_cases hl : (0 : Fin 4) ∈ range e
  · by_cases hs : (1 : Fin 4) ∈ range e
    · by_cases hm : (2 : Fin 4) ∈ range e
      · exact Or.inl fun _ h ↦ h.2.2 ⟨hl,hs,hm⟩
      · exact Or.inr (Or.inl (hv hm))
    · exact Or.inr (Or.inr (Or.inr (hv hs)))
  · exact Or.inr (Or.inr (Or.inl (hv hl)))

theorem mem (e : Fin k ↪ Fin 4) (hb : bounded e → 1 ≤ p 2) : p ∈ holds e p :=
  ⟨⟨_,chart_truth e p⟩,hb⟩

theorem mem_domain (e : Fin k ↪ Fin 4) (p : V) (z : F) :
    z ∈ domain e p ↔ chart e p z ∈ proper ∧ (bounded e → 1 ≤ chart e p z 2) :=
  ⟨fun h ↦ ⟨h.1,h.2.2⟩,fun h ↦ ⟨h.1,⟨z,rfl⟩,h.2⟩⟩

theorem interior (hp : p ∈ proper) (e : Fin k ↪ Fin 4) (hb : bounded e → 1 < p 2) :
    domain e p ∈ 𝓝 (Held.freeTruth e p) := by
  have ht : Tendsto (chart e p) (𝓝 (Held.freeTruth e p)) (𝓝 p) := by
    simpa only [chart_truth] using ((iso e p).continuous.tendsto (Held.freeTruth e p))
  by_cases h : bounded e
  · have hu : ∀ᶠ q in 𝓝 p, 1 < q 2 :=
      ((EuclideanSpace.proj 2 : V →L[ℝ] ℝ).continuous.tendsto p).eventually (lt_mem_nhds (hb h))
    filter_upwards [ht.eventually (open_proper.mem_nhds hp),ht.eventually hu] with z hz hz'
    exact (mem_domain e p z).mpr ⟨hz,fun _ ↦ hz'.le⟩
  · filter_upwards [ht.eventually (open_proper.mem_nhds hp)] with z hz
    exact (mem_domain e p z).mpr ⟨hz,fun hb' ↦ False.elim (h hb')⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem consistent (hp : p ∈ proper) (s : IIDSample P (law p)) (e : Fin k ↪ Fin 4)
    (hb : bounded e → 1 ≤ p 2) (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability s (ℓ e p) (domain e p) m) :
    Consistent P m.estimate (Held.freeTruth e p) := by
  let u : EstimatorSequence Ω V := ⟨fun n ω ↦ chart e p (m.estimate n ω),
    fun n ↦ (iso e p).continuous.measurable.comp (m.measurable_estimate n)⟩
  have hm' : MaximizesInProbability s L (proper ∩ holds e p) u := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hm
      (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
    rintro ω hbad ⟨hmem,hmax⟩
    apply hbad
    refine ⟨hmem,fun v hv ↦ ?_⟩
    obtain ⟨z,hz⟩ := hv.2.1
    subst v
    exact hmax (show z ∈ domain e p from hv)
  have hc := Mixed.consistent hp s (closed e p) (mem e hb) (valid e p) u hm'
  rw [Consistent,tendstoInMeasure_iff_dist] at hc ⊢
  intro ε hε
  have hd (z : F) : dist (chart e p z) p = dist z (Held.freeTruth e p) := by
    simpa only [chart_truth] using (iso e p).dist_eq z (Held.freeTruth e p)
  simpa only [u,hd] using hc ε hε

theorem selection (hp : p ∈ proper) (s : IIDSample P (law p)) (e : Fin k ↪ Fin 4)
    (hb : bounded e → 1 ≤ p 2) :
    ∃ m : EstimatorSequence Ω F,
      (∀ᵐ ω ∂P, ∀ᶠ n in atTop, m.estimate n ω ∈ domain e p ∧
        IsMaxOn (sampleLogLikelihood s (ℓ e p) n ω) (domain e p) (m.estimate n ω)) ∧
      (∀ᵐ ω ∂P, Tendsto (fun n ↦ m.estimate n ω) atTop (𝓝 (Held.freeTruth e p))) ∧
      MaximizesInProbability s (ℓ e p) (domain e p) m ∧
      Consistent P m.estimate (Held.freeTruth e p) := by
  obtain ⟨u,hu,hs,hm,_⟩ := Mixed.selection hp s (closed e p) (mem e hb) (valid e p)
  have hf : Continuous (Held.freeTruth e) := by
    have he : Held.freeTruth e = (Held.includeCoordinates e).adjoint := by
      ext z i
      exact (Held.includeCoordinates_adjoint_apply e z i).symm
    rw [he]
    exact ContinuousLinearMap.continuous _
  let m : EstimatorSequence Ω F := ⟨fun n ω ↦ Held.freeTruth e (u.estimate n ω),
    fun n ↦ hf.measurable.comp (u.measurable_estimate n)⟩
  have hev (n : ℕ) (ω : Ω) (h : u.estimate n ω ∈ proper ∩ holds e p ∧
      IsMaxOn (sampleLogLikelihood s L n ω) (proper ∩ holds e p) (u.estimate n ω)) :
      m.estimate n ω ∈ domain e p ∧
        IsMaxOn (sampleLogLikelihood s (ℓ e p) n ω) (domain e p) (m.estimate n ω) := by
    have he : chart e p (m.estimate n ω) = u.estimate n ω := by
      change chart e p (Held.freeTruth e (u.estimate n ω)) = _
      obtain ⟨z,hz⟩ := h.1.2.1
      rw [← hz,left]
    constructor
    · change chart e p (m.estimate n ω) ∈ proper ∩ holds e p
      rw [he]
      exact h.1
    · intro z hz
      change sampleLogLikelihood s L n ω (chart e p z) ≤
        sampleLogLikelihood s L n ω (chart e p (m.estimate n ω))
      rw [he]
      exact h.2 (show chart e p z ∈ proper ∩ holds e p from hz)
  have hm' : MaximizesInProbability s (ℓ e p) (domain e p) m := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hm
      (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
    exact fun ω hbad h ↦ hbad (hev n ω h)
  refine ⟨m,?_,?_,hm',consistent hp s e hb m hm'⟩
  · filter_upwards [hu] with ω h
    exact h.mono fun n hn ↦ hev n ω hn
  · filter_upwards [hs] with ω h
    exact (hf.tendsto p).comp h

theorem domain_convex (e : Fin k ↪ Fin 4) (p : V) : Convex ℝ (domain e p) := by
  intro x hx y hy a b ha hb hab
  rw [mem_domain] at hx hy ⊢
  have hc (i : Fin 4) : chart e p (a • x + b • y) i =
      a • (chart e p x i) + b • (chart e p y i) := by
    by_cases hi : i ∈ range e
    · obtain ⟨j,rfl⟩ := hi
      simp only [chart,Held.chart_free,PiLp.add_apply,PiLp.smul_apply]
    · simp only [chart,Held.chart_held e p _ hi,← add_smul,hab,one_smul]
  refine ⟨⟨?_,?_⟩,fun h ↦ ?_⟩
  · rw [hc]
    exact convex_Ioi (0 : ℝ) hx.1.1 hy.1.1 ha hb hab
  · rw [hc]
    exact convex_Ioi (1 / 2 : ℝ) hx.1.2 hy.1.2 ha hb hab
  · rw [hc]
    exact convex_Ici (1 : ℝ) (hx.2 h) (hy.2 h) ha hb hab

theorem truth (hp : p ∈ proper) (e : Fin k ↪ Fin 4) (hb : bounded e → 1 ≤ p 2) :
    Held.freeTruth e p ∈ domain e p := by
  rw [mem_domain,chart_truth]
  exact ⟨hp,hb⟩

end
end Asymptotics.PearsonIV.Mixed.Slice
end
