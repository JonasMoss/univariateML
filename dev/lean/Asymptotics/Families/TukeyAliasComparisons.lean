module

public import Asymptotics.Families.TukeyAliasSample
import all Asymptotics.Families.TukeyAliasGlobal
import all Asymptotics.Families.TukeyAliasScore
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Simultaneous likelihood comparisons at both Tukey uniform aliases

## Deviations

The profile statement concerns all global maximizers on the principal
fitting branch, with free scale and shape. The error is deterministic
and can be chosen to tend to zero without a specified rate.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias
open Threshold TukeyUniformShapeScore

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {μ σ l : ℝ} {k : ℕ}

/-- The radius and center of the reference interval work for all winners. -/
def Compared (e : Fin k ↪ Fin 3) (μ b : ℝ) (X w : ℕ → ℝ) (n : ℕ) (z ε : ℝ) : Prop :=
  (∃ q, wins e μ b X n q) ∧
    ∃ c h, Hull (0 ∈ range e) w n c h ∧ 0 < h ∧
      ∀ q, wins e μ b X n q → ∃ L : ℝ, value X n q = (L : EReal) ∧
        Comparison z ε (localShape n (q 2)) (2*(L-base n b h))

variable (hσ : 0 < σ) (hl : l = 1 ∨ l = 2) (X : IIDSample P (boundedQuantileLaw μ σ l))
    (e : Fin k ↪ Fin 3) (he : 1 ∈ range e) (he' : 2 ∈ range e)

include he he' in
theorem comparisons_fixed {ε : ℝ} (hε : 0 < ε) :
    let U := unitSample hσ hl X
    Tendsto (fun n ↦ P {ω | ¬ Compared e μ (σ/l) (fun i ↦ X.obs i ω) (centered U ω) n
      (normalizedScore U score n ω) ε}) atTop (𝓝 0) := by
  intro U
  refine tendsto_order.mpr ⟨fun η hη ↦ (not_lt_of_ge bot_le hη).elim, ?_⟩
  intro η hη
  have hp : 0 < η/2 := ENNReal.div_pos hη.ne' (by norm_num)
  obtain ⟨R, _, hR⟩ := boundedInProbability_of_limit (joint U) (η/2) hp
  let K := max (max 1 R) (max (R/information) (edgeMean+1))
  have hK : 1 ≤ K ∧ R ≤ K ∧ R/information ≤ K ∧ edgeMean+1 ≤ K := by
    unfold K
    exact ⟨(le_max_left _ _).trans (le_max_left _ _), (le_max_right _ _).trans (le_max_left _ _),
      (le_max_left _ _).trans (le_max_right _ _), (le_max_right _ _).trans (le_max_right _ _)⟩
  obtain ⟨a, ha, ha', haε⟩ := choose_tolerance hK.1 hε
  obtain ⟨δ, hd, hd', hs, G, hG, hg⟩ := prepare U hK.1 ha
  have hlim := hG.add (all_global hσ hl X e he hd)
  rw [zero_add] at hlim
  filter_upwards [hR, large_n (K := K) hd, hlim.eventually (gt_mem_nhds hp)] with n ht hn hb
  refine lt_of_le_of_lt ?_ (show _ < η by
    simpa only [ENNReal.add_halves] using ENNReal.add_lt_add ht hb)
  apply le_trans _ (add_le_add (le_refl _) (measure_union_le _ _))
  apply le_trans _ (measure_union_le _ _)
  apply measure_mono
  intro ω hbad
  by_contra hout
  obtain ⟨hsmall, hrest⟩ := not_or.mp hout
  obtain ⟨hw, hall⟩ := not_or.mp hrest
  obtain ⟨hex, hloc⟩ := not_not.mp hall
  obtain ⟨c, h, H⟩ := hull_exists (0 ∈ range e) (centered U ω) hn.1
  have H' := data_from_input U hn.1 hK.1 hK.2.1 hK.2.2.1 hK.2.2.2 ha ha' hd hd' hs
    hn.2.1 hn.2.2 (le_of_not_gt hsmall) H (hg n ω (not_not.mp hw))
  apply hbad
  refine ⟨hex, c, h, H, by linarith [H'.radius.1], ?_⟩
  intro q hq
  have heq (i) : centered U ω i = (X.obs i ω - μ) / (σ/l) := by
    change 2*((1+(X.obs i ω-μ)/(σ/l))/2)-1 = _
    ring
  obtain ⟨L, hL, hc⟩ := H'.compare (positive_radius hσ hl) heq he he' hq (hloc q hq).1
  exact ⟨L, hL, hc.enlarge haε⟩

/-- Choose a single deterministic sequence of tolerances. No monotonicity
or measurability of the underlying failure events is needed. -/
theorem vanishing_tolerance (p : ℕ → ℝ → ℝ≥0∞)
    (h : ∀ ε > 0, Tendsto (fun n ↦ p n ε) atTop (𝓝 0)) :
    ∃ a : ℕ → ℝ, Tendsto a atTop (𝓝 0) ∧ Tendsto (fun n ↦ p n (a n)) atTop (𝓝 0) := by
  classical
  let b (j : ℕ) := 1 / ((j:ℝ)+1)
  have hb : Tendsto b atTop (𝓝 0) := tendsto_one_div_add_atTop_nhds_zero_nat
  let ok (n j : ℕ) := p n (b j) ≤ ENNReal.ofReal (b j)
  have ho (j) : ∀ᶠ n in atTop, ok n j := by
    have hj : 0 < b j := by unfold b; positivity
    exact ((h _ hj).eventually (gt_mem_nhds (ENNReal.ofReal_pos.mpr hj))).mono fun _ hh ↦ hh.le
  let k (n : ℕ) := Nat.findGreatest (ok n) n
  have hk : Tendsto k atTop atTop := by
    apply tendsto_atTop.mpr
    intro j
    filter_upwards [eventually_ge_atTop j, ho j] with n hn hh using Nat.le_findGreatest hn hh
  have ht := hb.comp hk
  refine ⟨b ∘ k, ht, ?_⟩
  have he := ENNReal.tendsto_ofReal ht
  rw [ENNReal.ofReal_zero] at he
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds he
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [ho 0] with n hn using Nat.findGreatest_spec (Nat.zero_le n) hn

include he he' in
theorem comparisons :
    let U := unitSample hσ hl X
    ∃ a : ℕ → ℝ, Tendsto a atTop (𝓝 0) ∧
      Tendsto (fun n ↦ P {ω | ¬ Compared e μ (σ/l) (fun i ↦ X.obs i ω) (centered U ω) n
        (normalizedScore U score n ω) (a n)}) atTop (𝓝 0) := by
  intro U
  exact vanishing_tolerance (fun n ε ↦ P {ω | ¬ Compared e μ (σ/l)
    (fun i ↦ X.obs i ω) (centered U ω) n (normalizedScore U score n ω) ε})
    (fun _ hε ↦ comparisons_fixed hσ hl X e he he' hε)

end Asymptotics.TukeyLambdaRegular.Alias
end
end
