module

public import Asymptotics.Basic.Empirical
public import UnivariateML.Family.Powbend

set_option linter.style.header false

/-!
# Selection for the power-bend model with an admissible zeta face

A positive-cutoff maximizer strictly dominates every point on the face:
the midpoint with any competing face point still has positive cutoff.
Almost sure eventual existence of such maximizers permits a probability
statement even for estimators allowed to fail on rare samples.

## Deviations

The implication uses a measurable sequence of estimators and the
probability of failing global maximization must tend to zero.
-/

@[expose] public section

open Set MeasureTheory ProbabilityTheory Filter Topology
open UnivariateML.Powbend

namespace Asymptotics.Powbend

variable {E Ω : Type*} [MeasurableSpace Ω]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure ℕ}

/-- On a countable sample space, any event defined by the first n observations
is null-measurable. No measurability of the argmax correspondence is needed. -/
theorem mass_failure (sample : IIDSample P ν) (A : (n : ℕ) → Set (Fin n → ℕ))
    (h : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, (fun i : Fin n ↦ sample.obs i ω) ∈ A n) :
    Tendsto (fun n ↦ P {ω | (fun i : Fin n ↦ sample.obs i ω) ∉ A n}) atTop (𝓝 0) := by
  let Y (i : ℕ) := (sample.law i).aemeasurable.mk (sample.obs i)
  have he : ∀ᵐ ω ∂P, ∀ i, sample.obs i ω = Y i ω :=
    ae_all_iff.mpr (fun i ↦ (sample.law i).aemeasurable.ae_eq_mk)
  let G (n : ℕ) := {ω | (fun i : Fin n ↦ Y i ω) ∈ A n}
  have hm (n : ℕ) : MeasurableSet (G n) :=
    (show Measurable (fun ω (i : Fin n) ↦ Y i ω) from
      Measurable.of_eval (fun i ↦ (sample.law i).aemeasurable.measurable_mk))
      ((A n).to_countable.measurableSet)
  have hg : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
    filter_upwards [he,h] with ω he' h'
    simpa only [G,mem_ofPred_eq,he'] using h'
  refine (tendsto_measure_compl_of_ae_eventually hm hg).congr (fun n ↦ measure_congr ?_)
  filter_upwards [he] with ω he'
  simp only [G, mem_compl_iff, mem_ofPred_eq, he']

variable [AddCommGroup E] [Module ℝ E]

/-- `C` embeds the free coordinates in the two reported parameters. -/
def positive (C : E → Param) : Set E := {p | 0 < (C p).2}

def fitted (C : E → Param) : Set E := {p | C p ∈ domain}

noncomputable def density (C : E → Param) (k : ℕ) (p : E) : ℝ := logMass k (C p)

theorem strict_global {C : E → Param} (hi : Function.Injective C)
    (ha : ∀ p q : E, C ((1/2 : ℝ) • p + (1/2 : ℝ) • q) =
      (1/2 : ℝ) • C p + (1/2 : ℝ) • C q)
    {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) {p : E} (hp : p ∈ positive C)
    (hm : IsMaxOn (finLogLikelihood (density C) x) (positive C) p)
    (q : E) (hq : q ∈ fitted C) (hne : q ≠ p) :
    finLogLikelihood (density C) x q < finLogLikelihood (density C) x p := by
  have hw : 0 < (C p).2 := hp
  have hw' := ((mem_domain (p := C q)).mp hq).1
  have ht : (1/2 : ℝ) • p + (1/2 : ℝ) • q ∈ positive C := by
    change 0 < (C _).2
    rw [ha]
    change 0 < 1/2 * (C p).2 + 1/2 * (C q).2
    linarith
  have hu := (strict_logLik x hn).2 (show C p ∈ domain from Or.inl hp) hq
    (hi.ne hne.symm) (by norm_num : (0:ℝ)<1/2) (by norm_num : (0:ℝ)<1/2) (by norm_num)
  have hh := hm ht
  change logLik x (C _) ≤ logLik x (C p) at hh
  rw [ha] at hh
  change logLik x (C q) < logLik x (C p)
  simp only [smul_eq_mul] at hu
  linarith

theorem positive_maximization [MeasurableSpace E] (sample : IIDSample P ν)
    {C : E → Param} (hi : Function.Injective C)
    (ha : ∀ p q : E, C ((1/2 : ℝ) • p + (1/2 : ℝ) • q) =
      (1/2 : ℝ) • C p + (1/2 : ℝ) • C q)
    (hex : ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      ∃ q ∈ positive C, IsMaxOn (sampleLogLikelihood sample (density C) n ω) (positive C) q)
    (m : EstimatorSequence Ω E) (hm : MaximizesInProbability sample (density C) (fitted C) m) :
    MaximizesInProbability sample (density C) (positive C) m := by
  let A (n : ℕ) := {x : Fin n → ℕ |
    0 < n ∧ ∃ q ∈ positive C, IsMaxOn (finLogLikelihood (density C) x) (positive C) q}
  have hf := mass_failure sample A (by
    filter_upwards [hex] with ω hω
    filter_upwards [hω, eventually_gt_atTop (0:ℕ)] with n hn hpos
    have he := funext (sampleLogLikelihood_eq_fin sample (density C) n ω)
    rw [he] at hn
    exact ⟨hpos,hn⟩)
  unfold MaximizesInProbability at hm ⊢
  have hub := hm.add hf
  rw [add_zero] at hub
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hub
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ ?_)
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro ω hbad
  by_contra h
  obtain ⟨⟨hmem,hmax⟩,hgood⟩ := not_or.mp h |>.imp not_not.mp not_not.mp
  obtain ⟨hn,q,hq,hqmax⟩ := hgood
  have he := funext (sampleLogLikelihood_eq_fin sample (density C) n ω)
  rw [he] at hmax
  have heq : m.estimate n ω = q := by
    by_contra hne
    exact (strict_global hi ha hn _ hq hqmax _ hmem hne).not_ge
      (hmax (show q ∈ fitted C from Or.inl hq))
  apply hbad
  rw [heq,he]
  exact ⟨hq,hqmax⟩

end Asymptotics.Powbend

end
