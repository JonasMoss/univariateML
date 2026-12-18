module

public import Asymptotics.Families.TukeyAliasCoordinates
import all Asymptotics.Families.TukeyAliasGlobal
import all Asymptotics.Families.TukeyAliasScore
import Mathlib.Tactic

set_option linter.style.header false

/-!
# High probability clearance bounds at the global Tukey fit

## Deviations

The deterministic tolerance shrinks without a specified rate. The only
estimator assumptions are measurability and global maximization with
probability tending to one.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias
open Threshold TukeyUniformShapeScore

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {μ σ l : ℝ} {k : ℕ}

open Face

theorem Balance.enlarge {k r a b s t ε : ℝ} (h : Balance k r a s b t) (ha : a ≤ ε) :
    Balance k r ε s b t :=
  ⟨h.contact, h.interior, fun hs ↦ (h.derivative hs).trans ha⟩

variable (hσ : 0 < σ) (hl : l = 1 ∨ l = 2) (X : IIDSample P (boundedQuantileLaw μ σ l))
    (e : Fin k ↪ Fin 3) (q : ℕ → Ω → V)

variable (he : 1 ∈ range e) (he' : 2 ∈ range e) (hm : ∀ n, Measurable (q n))
    (hq : successful e X q)

def controlled (ε : ℝ) (nw : ℕ × Ω) :=
  Bounds (tied e) (normalizedScore (unitSample hσ hl X) score nw.1 nw.2)
    (√(nw.1:ℝ)) ε (fitted hσ hl X e q nw.1 nw.2)

include he he' hq in
theorem truncated {K ε : ℝ} (hk : 0 ≤ K) (heps : 0 < ε) :
    ∀ᶠ nw in highProbability P, localShape nw.1 (q nw.1 nw.2 2) ≤ K →
      controlled hσ hl X e q ε nw := by
  let U := unitSample hσ hl X
  let a := min (1/2) (ε/(4+8*K))
  have ha : 0 < a := by unfold a; positivity
  have ha' : a ≤ 1/2 := min_le_left _ _
  have hε : (4+8*K)*a ≤ ε :=
    (le_div_iff₀' (by positivity : 0 < 4+8*K)).mp (min_le_right _ _)
  have hsmall : a ≤ ε := by nlinarith
  let W (nw : ℕ × Ω) := wins e μ (σ/l) (fun i ↦ X.obs i nw.2) nw.1
  have hw : ∀ᶠ nw in highProbability P, W nw (q nw.1 nw.2) := hq
  have hg : ∀ᶠ nw in highProbability P, (∃ z, W nw z) ∧ ∀ z, W nw z →
      Localized μ (σ/l) a nw.1 (fun i ↦ X.obs i nw.2) z ∧
        (z 2 = 1 → Contacts e nw.1 (fun i ↦ X.obs i nw.2) z) :=
    all_global hσ hl X e he ha
  have hc : ∀ᶠ nw in highProbability P,
      Compared e μ (σ/l) (fun i ↦ X.obs i nw.2) (centered U nw.2) nw.1
        (normalizedScore U score nw.1 nw.2) ε :=
    comparisons_fixed hσ hl X e he he' heps
  have hsp : ∀ᶠ nw in highProbability P, ∀ right,
      Sparse nw.1 (fun i ↦ distance (tied e) right (U.obs i nw.2))
        (sampleMin (distances U (tied e) right) nw.1 nw.2) a :=
    eventually_all.mpr fun right ↦ sparse (distances U (tied e) right) ha
  filter_upwards [hw, hg, hc, hsp, highProbability_atTop P (eventually_gt_atTop 0)]
    with nw hw' hg' hc' hsp' hn hv
  obtain ⟨hloc, ht⟩ := hg'.2 _ hw'
  have hU (i) : 2 * U.obs i nw.2 - 1 = (X.obs i nw.2 - μ) / (σ/l) := by
    change 2*((1+(X.obs i nw.2-μ)/(σ/l))/2)-1 = _
    ring
  have hb (right : Bool) := (binding he he' (positive_radius hσ hl) hU hn ha ha'
    hw' hloc ht hv (hsp' right)).enlarge hε
  refine ⟨hloc.shape, hloc.radius.le.trans hsmall, ?_, hb false, hb true⟩
  have h := hc'.bound hw'
  rw [← twiceGain_eq hσ hl X e q hn hw'] at h
  exact h

include he he' hm hq in
theorem controls {ε : ℝ} (heps : 0 < ε) :
    ∀ᶠ nw in highProbability P, controlled hσ hl X e q ε nw := by
  have ht := (profile_limit hσ hl X e he he' hm hq).continuous_comp
    (g := fun z ↦ z.2.1) (by fun_prop)
  have hb : BoundedInProbability P (fun n ω ↦ localShape n (q n ω 2)) :=
    boundedInProbability_of_limit ht
  rw [highProbability_iff]
  refine tendsto_order.mpr ⟨fun η hη ↦ (not_lt_of_ge bot_le hη).elim, ?_⟩
  intro η hη
  have hp : 0 < η/2 := ENNReal.div_pos hη.ne' (by norm_num)
  obtain ⟨K, hk, hK⟩ := hb (η/2) hp
  have hg := highProbability_iff.mp (truncated hσ hl X e q he he' hq hk heps)
  filter_upwards [hK, hg.eventually (gt_mem_nhds hp)] with n hn hh
  refine lt_of_le_of_lt ?_ (show _ < η by
    simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hn hh)
  apply le_trans _ (measure_union_le _ _)
  apply measure_mono
  intro ω hw
  by_contra hout
  obtain ⟨hsmall,hgood⟩ := not_or.mp hout
  have hv : ‖localShape n (q n ω 2)‖ ≤ K := le_of_not_gt hsmall
  exact hw (not_not.mp hgood ((le_abs_self _).trans hv))

include he he' hm hq in
theorem fitted_limit :
    TendstoInDistribution (fittedReport hσ hl X e q) atTop
      (target (tied e) ∘ scaleGaps) (fun _ ↦ P) source := by
  obtain ⟨a, ha, hc⟩ := vanishing_tolerance
    (fun n ε ↦ P {ω | ¬ controlled hσ hl X e q ε (n,ω)})
    (fun _ hε ↦ highProbability_iff.mp (controls hσ hl X e q he he' hm hq hε))
  exact transfer (tied e) (unitSample hσ hl X) (f := fitted hσ hl X e q) ha
    (fitted_measurable hσ hl X e q hm) hc

include he he' in
/-- The full joint law at either generating alias. Location is free if
coordinate zero lies in the fitted slice, and held at truth otherwise.
Success means global maximization with probability tending to one. -/
theorem global_limit :
    (∃ f : ℕ → Ω → V, (∀ n, Measurable (f n)) ∧ successful e X f) ∧
    ∀ f : ℕ → Ω → V, (∀ n, Measurable (f n)) → successful e X f →
      TendstoInDistribution (fittedReport hσ hl X e f) atTop
        (target (tied e) ∘ scaleGaps) (fun _ ↦ P) source ∧
      Tendsto (fun n ↦ P {ω | f n ω 2 = 1}) atTop (𝓝 (1/2)) := by
  have hp := global_profile hσ hl X e he he'
  exact ⟨hp.1, fun f hf hs ↦ ⟨fitted_limit hσ hl X e f he he' hf hs, (hp.2 f hf hs).2⟩⟩

end Asymptotics.TukeyLambdaRegular.Alias
end
end
