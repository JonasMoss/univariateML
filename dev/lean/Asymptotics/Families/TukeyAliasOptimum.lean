module

public import Asymptotics.Families.TukeyAliasDecision
import all Asymptotics.Families.TukeyAliasScore
import all Asymptotics.Families.TukeyLambdaHeld
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform quadratic approximation for actual Tukey winners

## Deviations

The approximation is simultaneous over global maximizers. The reference
radius is the uniquely determined radius of the smallest admissible
uniform interval. No measurability of a supremum over fits is required.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias
open Threshold TukeyUniformShapeScore

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {μ σ l : ℝ} {k : ℕ}

def bestRadius (F : Prop) (w : ℕ → ℝ) (n : ℕ) :=
  sInf {r : ℝ | ∃ m, (¬ F → m = 0) ∧ encloses w n m r}

theorem Hull.best {F : Prop} {w : ℕ → ℝ} {n : ℕ} {c h : ℝ} (H : Hull F w n c h) :
    bestRadius F w n = h := by
  apply IsLeast.csInf_eq
  refine ⟨⟨c, H.center, H.cover⟩, ?_⟩
  rintro r ⟨m, hm, hr⟩
  exact (le_add_of_nonneg_right (abs_nonneg _)).trans (H.least m r hm hr)

def gainOverUniform (e : Fin k ↪ Fin 3) (b : ℝ) (X w : ℕ → ℝ) (n : ℕ) (q : V) :=
  2*((value X n q).toReal - base n b (bestRadius (0 ∈ range e) w n))

theorem Compared.bound {e : Fin k ↪ Fin 3} {b : ℝ} {X w : ℕ → ℝ} {n : ℕ}
    {z a : ℝ} {q : V} (hc : Compared e μ b X w n z a) (hq : wins e μ b X n q) :
    Comparison z a (localShape n (q 2)) (gainOverUniform e b X w n q) := by
  obtain ⟨c, h, H, _, hh⟩ := hc.2
  obtain ⟨L, hL, hl⟩ := hh _ hq
  rw [gainOverUniform, H.best, hL, EReal.toReal_coe]
  exact hl

theorem comparison_accuracy (R : ℝ) {ε : ℝ} (he : 0 < ε) :
    ∃ a > 0, ∀ z v d, |z| ≤ R → Comparison z a v d →
      |v-peak z| < ε ∧ |d-height z| < ε := by
  by_contra! hh
  let a (n : ℕ) := 1 / ((n:ℝ)+1)
  have ha : Tendsto a atTop (𝓝 0) := tendsto_one_div_add_atTop_nhds_zero_nat
  choose z v d hz hc hbad using fun n ↦ hh (a n) (by unfold a; positivity)
  have hb : ∀ n, z n ∈ Icc (-R) R := fun n ↦ abs_le.mp (hz n)
  obtain ⟨x, _, u, hu, hx⟩ := isCompact_Icc.tendsto_subseq hb
  obtain ⟨hv, hd⟩ := shape_gain (v := v ∘ u) (d := d ∘ u) hx (ha.comp hu.tendsto_atTop)
    (Eventually.of_forall fun j ↦ hc (u j))
  have hp : Continuous peak := by unfold peak; fun_prop
  have hg : Continuous height := by unfold height; fun_prop
  have h1 := hv.sub ((hp.tendsto x).comp hx)
  have h2 := hd.sub ((hg.tendsto x).comp hx)
  rw [sub_self] at h1 h2
  obtain ⟨j,hj,hj'⟩ := ((Metric.tendsto_nhds.mp h1 ε he).and
    (Metric.tendsto_nhds.mp h2 ε he)).exists
  simp only [Real.dist_eq, sub_zero, Function.comp_apply] at hj hj'
  exact (hbad (u j) hj).not_gt hj'

variable (hσ : 0 < σ) (hl : l = 1 ∨ l = 2) (X : IIDSample P (boundedQuantileLaw μ σ l))
    (e : Fin k ↪ Fin 3) (he : 1 ∈ range e) (he' : 2 ∈ range e)

include he he' in
theorem all_optimal {ε : ℝ} (hε : 0 < ε) :
    let U := unitSample hσ hl X
    let W := fun n ω ↦ wins e μ (σ/l) (fun i ↦ X.obs i ω) n
    let D := fun n ω ↦ gainOverUniform e (σ/l) (fun i ↦ X.obs i ω) (centered U ω) n
    let Z := normalizedScore U score
    Tendsto (fun n ↦ P {ω | ¬ ((∃ q, W n ω q) ∧ ∀ q, W n ω q →
      |localShape n (q 2) - peak (Z n ω)| < ε ∧ |D n ω q - height (Z n ω)| < ε)})
      atTop (𝓝 0) := by
  intro U W D Z
  refine tendsto_order.mpr ⟨fun η hη ↦ (not_lt_of_ge bot_le hη).elim, ?_⟩
  intro η hη
  have hp : 0 < η/2 := ENNReal.div_pos hη.ne' (by norm_num)
  obtain ⟨R, _, hR⟩ := boundedInProbability_of_limit (clt U) (η/2) hp
  obtain ⟨a, ha, hacc⟩ := comparison_accuracy R hε
  have hc := comparisons_fixed hσ hl X e he he' ha
  filter_upwards [hR, hc.eventually (gt_mem_nhds hp)] with n ht hb
  refine lt_of_le_of_lt ?_ (show _ < η by
    simpa only [ENNReal.add_halves] using ENNReal.add_lt_add ht hb)
  apply le_trans _ (measure_union_le _ _)
  apply measure_mono
  intro ω hw
  by_contra hout
  obtain ⟨hz, hg⟩ := not_or.mp hout
  have hh := not_not.mp hg
  have hh' : |Z n ω| ≤ R := by rw [← Real.norm_eq_abs]; exact le_of_not_gt hz
  exact hw ⟨hh.1, fun _ hq ↦ hacc _ _ _ hh' (hh.bound hq)⟩

end Asymptotics.TukeyLambdaRegular.Alias
end
end
