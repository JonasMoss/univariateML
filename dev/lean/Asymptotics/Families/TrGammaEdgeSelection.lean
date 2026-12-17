module

public import Asymptotics.Families.TrGammaEdgeLaw
public import Asymptotics.Families.TrGammaPriority

set_option linter.style.header false

/-! # Attainment on both physical transformed-gamma samples

Apply the two tie preferences on oriented log distances. The event
of ordinary attainment is stated directly on the observed data.
The same comparison excludes the normal face on the log scale.

## Deviations

The normal face uses the zero-shape generalized gamma chart on
negative exponential distances. This is the full normal family in
both orientations. The log-data Jacobian cancels in all comparisons.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.TrGammaEdgeSelection
open TrGammaEdgeLaw LeftGammaRace
open Twopiece4GedPathLaw (law)
open Twopiece4GedGlobalPoisson (globalShape)
open GenGammaFreePowerConfine

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {inverse : Bool} {s₀ a : ℝ}

def ordinary (inverse : Bool) {n : ℕ} (x : Fin n → ℝ) : Prop :=
  ∃ p ∈ TrGamma.domain, IsMaxOn (score inverse x) TrGamma.domain p

omit [IsProbabilityMeasure P] in
theorem ordinary_iff (ha : 0 < a) (s : IIDSample P (truth inverse s₀ a))
    {n : ℕ} (hn : 0 < n) (w : Ω) :
    ordinary inverse (fun i : Fin n ↦ s.obs i w) ↔ TrGammaPreference.finite (unit s) n w := by
  unfold ordinary
  rw [score_eq inverse s₀]
  change TrGammaEdgeChart.finiteMLE inverse s₀ (fun i : Fin n ↦ (unit s).obs i w) ↔ _
  rw [TrGammaEdgeChart.finite_iff inverse s₀ hn ha]
  exact ⟨fun ⟨q,hq,hm,ht⟩ ↦ ⟨hn,q,hq,ht,hm⟩, fun ⟨_,q,hq,ht,hm⟩ ↦ ⟨q,hq,hm,ht⟩⟩

noncomputable def sharpProbability := law {z | globalShape z = 0}

theorem probabilities (ha : 0 < a) (s : IIDSample P (truth inverse s₀ a)) :
    Tendsto (fun n ↦ P {w | TrGammaPreference.hard (unit s) n w})
      atTop (𝓝 sharpProbability) ∧
    Tendsto (fun n ↦ P {w | ordinary inverse (fun i : Fin n ↦ s.obs i w)})
      atTop (𝓝 (1 - sharpProbability)) ∧
    Tendsto (fun n ↦ P {w | TrGammaPreference.hard (unit s) n w ∧
      ordinary inverse (fun i : Fin n ↦ s.obs i w)}) atTop (𝓝 0) := by
  obtain ⟨hh,hf,ht⟩ := TrGammaPriority.limits ha (unit s)
  refine ⟨hh,hf.congr' ?_,ht.congr' ?_⟩ <;>
    filter_upwards [eventually_gt_atTop 0] with n hn <;>
    simp_rw [ordinary_iff ha s hn]

/-- Every profile maximizer strictly beats every normal competitor with
probability tending to one, even allowing a choice among tied maxima. -/
theorem normal_excluded (ha : 0 < a) (s : IIDSample P (truth inverse s₀ a)) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w (hn : 0 < n), w ∈ G n →
        let d := fun i : Fin n ↦ (unit s).obs i w
        ∀ q, IsMaxOn (profiled hn a d) profileDomain q →
          ∀ p ∈ GenGamma.domain, p 2 = 0 →
            (∑ i, GenGamma.logDensity (-d i) p) < profiled hn a d q := by
  obtain ⟨G,hG,hb⟩ := free_competitors_near ha (unit s) 1 1 one_pos one_pos
  obtain ⟨H,hH,ho⟩ := mean_event ha (unit s) (e := 1) one_pos
  refine ⟨fun n ↦ G n ∩ H n, failure_inter hG hH, ?_⟩
  intro n w hn hw d q hf p hp hzero
  have hc := profiled_competitive hn ha d (fun i ↦ ((ho n w hw.2).1 i).le) hf
  apply lt_of_not_ge
  intro h
  have hpos := (hb n w hn hw.1 p hp (hc.trans h)).1
  exact (zero_lt_one.trans hpos).ne' hzero

end Asymptotics.TrGammaEdgeSelection
