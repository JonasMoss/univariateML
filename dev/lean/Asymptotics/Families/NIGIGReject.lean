module

public import Asymptotics.Families.NIGIGChord
public import Asymptotics.Families.NIGIGMargin
public import Asymptotics.Families.NIGIGFaceClose
import all Asymptotics.Families.NIGIGComparison
import Mathlib.Tactic

set_option linter.style.header false

/-! # Strict exclusion of finite fits on the negative IG branch

We first compare a fixed positive noise increment against zero using
the quadratic margin. The chord bound carries the strict inequality to
every smaller positive noise, with the other three coordinates fixed.

## Deviations

This is a pathwise comparison in bounded root-n windows. The inverse
score must stay a fixed distance below zero. The proof needs no lower
bound on the positive noise of a competing finite trial.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGIGSelect
open NIGContinuationIGLaw NIGContinuationIGScoreMoments NIGIGExpansion NIGNoiseDecision
open NIGIGApprox NIGIGCompetitor NIGDistinctEscape NIGSecondIGTrace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {h t R a : ℝ}

noncomputable def signal (s : IIDSample P (law h t)) (n : ℕ) (ω : Ω) :=
  inward (information h t) 3 (normalizedScore s (score h t) n ω)

def TopFinite (s : IIDSample P (law h t)) (n : ℕ) (ω : Ω) (p : Param) :=
  p ∈ feasible ∧ ∀ q ∈ feasible, sampleLogLikelihood s nigLog n ω q ≤
    sampleLogLikelihood s nigLog n ω p

def TopIG (s : IIDSample P (law h t)) (n : ℕ) (ω : Ω) (H T u : ℝ) :=
  0 < H ∧ 0 < T ∧ (∀ i < n, u < s.obs i ω) ∧ ∀ p ∈ feasible,
    sampleLogLikelihood s nigLog n ω p ≤
      ∑ i ∈ Finset.range n, log (UnivariateML.NIGFaces.igDensity H T (s.obs i ω - u))

private theorem noise_bound (R : ℝ) :
    ∃ B > (0:ℝ), ∀ v : V, ‖v‖ ≤ R → ∀ d ∈ Icc (0:ℝ) 1, ‖setNoise v d‖ ≤ B := by
  obtain ⟨M,hM⟩ := ((isCompact_closedBall (0:V) R).prod
    (isCompact_Icc (a := (0:ℝ)) (b := 1))).exists_bound_of_continuousOn
      continuous_setNoise.continuousOn
  refine ⟨max 1 M,lt_of_lt_of_le one_pos (le_max_left _ _),?_⟩
  intro v hv d hd
  exact (hM (v,d) ⟨by simpa using hv,hd⟩).trans (le_max_right _ _)

theorem reject (hh : 0 < h) (ht : 0 < t) (hR : 0 < R) (ha : 0 < a)
    (s : IIDSample P (law h t)) :
    ∃ δ > 0, ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, signal s n ω ≤ -a →
      ∀ p : Param, 0 ≤ p.2.1 →
      let v := √(n:ℝ) • shift h t (chart p)
      ‖v‖ ≤ R → ‖v - projected s n ω‖ < δ → ¬TopFinite s n ω p := by
  obtain ⟨C,hC,hc⟩ := chord hh ht hR s
  obtain ⟨δ,hδ,d,hd,b,hb,hm⟩ := margin (scoreMoments hh ht).posDef ha hC
  obtain ⟨B,hB,hu⟩ := noise_bound R
  refine ⟨δ,hδ,?_⟩
  filter_upwards [hc,lan hh ht s hB,support_window hh ht s] with ω hc hl hs
  filter_upwards [hc,hl b hb,hs B hB,trial_window hh ht hB,eventually_gt_atTop 0]
    with n hc hl hs hw hn hz p hp v hv he hwins
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  have hv3 : 0 < v 3 :=
    mul_pos (sqrt_pos.mpr hn') (inv_pos.mpr ((abs_nonneg _).trans_lt hwins.1.2))
  obtain ⟨hv',hg⟩ := hm (normalizedScore s (score h t) n ω) v hz he
  change C*d^2 + 2*b < loss s n ω (setNoise v d) - loss s n ω (setNoise v 0) at hg
  let L := fun u ↦ ll s n ω ((√(n:ℝ))⁻¹ • u)
  have he0 := hu v hv 0 ⟨le_rfl,zero_le_one⟩
  have h0 := hl _ he0 le_rfl
  have h1 := hl _ (hu v hv d ⟨hd.1.le,hd.2⟩) hd.1.le
  have hg' : L (setNoise v d) - L (setNoise v 0) + C*d^2 < 0 := by
    unfold L
    linarith only [hg,(abs_le.mp h0).1,(abs_le.mp h1).2]
  have hch := (hc v d hv hv3 hv' hd.2).trans_lt (mul_neg_of_pos_of_neg hv3 hg')
  have hlt : L v < L (setNoise v 0) :=
    sub_neg.mp (neg_of_mul_neg_right hch hd.1.le)
  have hvL : L v = sampleLogLikelihood s nigLog n ω p := by
    unfold L v
    rw [inv_smul_smul₀ (by positivity : √(n:ℝ) ≠ 0),reexpress s hwins.1 hp]
  obtain ⟨hH,hT,hr,hrt,hx⟩ := hw _ he0 le_rfl
  rw [hvL] at hlt
  exact hlt.not_ge (likelihood_le hH hT hr hrt (fun i ↦ s.obs i ω)
    (fun i hi ↦ hx.trans_lt (hs i hi)) hwins.2)

end Asymptotics.NIGIGSelect
