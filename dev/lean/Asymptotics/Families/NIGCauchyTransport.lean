module

public import Asymptotics.Families.NIGCauchyCoupling
public import Asymptotics.Families.NIGCauchySample
public import Asymptotics.Families.NIGCauchySelector
import Asymptotics.Families.NIGSideConfine
import TauCeti.Data.Fin.Tuple.OrderStatistic
import Mathlib.Tactic

set_option linter.style.header false

/-! # Consistent joint maximizing choices on Cauchy race rows

The maximizing relation is closed relative to the feasible sample-parameter
space. Therefore it is measurable, even if the likelihood supremum is infinite
for some samples. Conditional transport preserves this relation and convergence
in probability of both selected parameters.

## Deviations

The original rules must be measurable. They may break ties using the
observation order and use arbitrary fallbacks on exceptional samples.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGCauchy
open Face (highProbability)
open NIGDistinctEscape (nigLog)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem couple [IsProbabilityMeasure P] {B : Type*} [MeasurableSpace B]
    [StandardBorelSpace B] [Nonempty B] (s : IIDSample P (cauchyMeasure 0 1))
    {m : ℕ → Ω → B} (hm : ∀ n, Measurable (m n)) : ∃ W, Coupled s m W := by
  have he (n : ℕ) : P.map (sorted ∘ data s n) = BhattRace.law.map (sorted ∘ obs n) := by
    rcases n.eq_zero_or_pos with rfl | hn
    · rw [show sorted ∘ data s 0 = fun _ ↦ (0 : Fin 0 → ℝ) from Subsingleton.elim _ _,
        show sorted ∘ obs 0 = fun _ ↦ (0 : Fin 0 → ℝ) from Subsingleton.elim _ _]
      simp [Measure.map_const]
    exact iid_law s hn (sorted_measurable n) (fun _ _ ↦ Tuple.comp_perm_comp_sort_eq_comp_sort)
  have h (n : ℕ) := ConditionalCoupling.couple
    ((sorted_measurable n).comp_aemeasurable (aemeasurable_data s n))
    (hm n).aemeasurable ((sorted_measurable n).comp (obs_measurable n)) (he n)
  choose W hw hl using h
  exact ⟨W, hw, hm, hl⟩

theorem win_measurable (n : ℕ) (U : Submodule ℝ V) (held apex : Bool) :
    MeasurableSet {z : (Fin n → ℝ) × Param | Win z.1 U held apex z.2} := by
  let D := feasibleSet U held apex
  let S : Set ((Fin n → ℝ) × Param) := univ ×ˢ D
  have hS : MeasurableSet S := MeasurableSet.univ.prod (feasibleSet_measurable U held apex)
  let L (z : S) (q : Param) := ∑ i, nigLog (z.val.1 i) q
  have hc {u : S → Param} (hu : Continuous u) (hm : ∀ z, u z ∈ D) :
      Continuous (fun z ↦ L z (u z)) := by
    apply continuous_finsetSum
    intro i _
    exact NIGSide.log_continuousOn.comp_continuous
      (((continuous_apply i).comp continuous_subtype_val.fst).prodMk hu)
      (fun z ↦ ⟨trivial, (hm z).1,(hm z).2.1⟩)
  let A := {z : S | IsMaxOn (L z) D z.val.2}
  have hA : IsClosed A := by
    have he : A = ⋂ r ∈ D, {z : S | L z r ≤ L z z.val.2} := by
      ext z
      simp only [A, mem_ofPred_eq, isMaxOn_iff, mem_iInter]
    rw [he]
    exact isClosed_iInter fun r ↦ isClosed_iInter fun hr ↦ isClosed_le
      (hc (u := fun _ ↦ r) continuous_const (fun _ ↦ hr))
      (hc continuous_subtype_val.snd (fun z ↦ z.2.2))
  convert (MeasurableEmbedding.subtype_coe hS).measurableSet_image.mpr hA.measurableSet using 1
  ext z
  constructor
  · rintro ⟨hd,hw⟩
    exact ⟨⟨z,mem_univ _,hd⟩,hw,rfl⟩
  · rintro ⟨w,hw,rfl⟩
    exact ⟨w.2.2,hw⟩

variable {s : IIDSample P (cauchyMeasure 0 1)} {U : Submodule ℝ V} {held apex : Bool}
  {f b : ℕ → Ω → Param} {W : ℕ → Z → Param × Param}

theorem Coupled.win (h : Coupled s (fun n ω ↦ (f n ω, b n ω)) W)
    (hf : ∀ᶠ i in highProbability P, Wins s U held false i.1 i.2 (f i.1 i.2))
    (hb : ∀ᶠ i in highProbability P, Wins s U held true i.1 i.2 (b i.1 i.2)) :
    ∀ᶠ i in highProbability R,
      Win (obs i.1 i.2.1) U held false (W i.1 i.2).1 ∧
      Win (obs i.1 i.2.1) U held true (W i.1 i.2).2 := by
  apply h.transfer (A := fun _ y q ↦ Win y U held false q.1 ∧ Win y U held true q.2)
  · intro n
    exact ((win_measurable n U held false).preimage
      (measurable_fst.prodMk measurable_snd.fst)).inter
      ((win_measurable n U held true).preimage (measurable_fst.prodMk measurable_snd.snd))
  · exact fun _ σ y q ↦ and_congr (win_perm U held false σ y q.1) (win_perm U held true σ y q.2)
  · filter_upwards [hf,hb] with i h₁ h₂
    exact ⟨(win_data _ _ _ _ _ _ _).mpr h₁,(win_data _ _ _ _ _ _ _).mpr h₂⟩

variable [IsProbabilityMeasure P]

theorem wins_consistent
    (hf : ∀ᶠ i in highProbability P, Wins s U held apex i.1 i.2 (f i.1 i.2)) :
    Tendsto (fun i : ℕ × Ω ↦ f i.1 i.2) (highProbability P) (𝓝 truth) := by
  apply Metric.tendsto_nhds.mpr
  intro δ hd
  filter_upwards [hf,localize s hd] with i hw h
  exact h _ hw.1.1 hw.1.2.1
    ((hw.2 (truth_mem U held apex)).trans (le_add_of_nonneg_right zero_le_one))

theorem Coupled.consistent (h : Coupled s (fun n ω ↦ (f n ω, b n ω)) W)
    (hf : ∀ᶠ i in highProbability P, Wins s U held false i.1 i.2 (f i.1 i.2))
    (hb : ∀ᶠ i in highProbability P, Wins s U held true i.1 i.2 (b i.1 i.2)) :
    Tendsto (fun i : ℕ × Z ↦ W i.1 i.2) (highProbability R) (𝓝 (truth,truth)) :=
  h.tendsto ((wins_consistent hf).prodMk_nhds (wins_consistent hb))

end Asymptotics.NIGCauchy
