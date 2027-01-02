module

public import Asymptotics.Uniform.AnyFunction
import Mathlib.Algebra.Order.Floor.Semiring
import Mathlib.Topology.Algebra.Order.Floor
import Mathlib.Tactic

set_option linter.style.header false

/-! # Visibility is needed in Theorem 27

A family with one observation `ω`, uniform on `[0, 1]`, and a limit with a peak at a random point:
`ℓ ω t = 1` if `t = ω`, `0` at the other points of `[0, 1]` and `-∞` outside. The
functions are the same for every `n`. All conditions (H1) to (H3) hold (`familyLimit_spike`). A
constant function and the indicator of the grid `ℤ / (n + 1)` both have level
sets that converge to `[0, 1]`, but the statistic is `0` for the first and almost surely `2` for the
second. So the pair `(ℓ, F)` does not determine the limit law, and `[0, 1]` is not visible
(`not_visible_spike`).

## Deviations

The written example is the spike model, where the narrow peak has height `log 10` on top of the
continuous function `t`. This one keeps only the mechanism. It is a log likelihood ratio in the
weak sense only: each `exp (ℓ ω t)` is almost surely `1`, so the members of the family have one
law and differ in the version of the density.
-/

public section

open Filter Set Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics.Uniform

open Classical in
/-- A peak of height one at the random point `ω` of `[0, 1]`. -/
@[expose] noncomputable def spike (ω t : ℝ) : EReal :=
  if t ∈ Icc (0 : ℝ) 1 then if t = ω then 1 else 0 else ⊥

/-- The uniform law on `[0, 1]`. -/
@[expose] noncomputable def unitLaw : Measure ℝ := volume.restrict (Icc 0 1)

instance : IsProbabilityMeasure unitLaw := ⟨by simp [unitLaw]⟩

theorem spike_le_one (ω t : ℝ) : spike ω t ≤ 1 := by
  unfold spike
  split_ifs <;> simp

theorem spike_of_ne {ω t : ℝ} (ht : t ∈ Icc (0 : ℝ) 1) (h : t ≠ ω) : spike ω t = 0 := by
  simp only [spike, ite_eq_left ht, ite_eq_right h]

theorem spike_self {ω : ℝ} (h : ω ∈ Icc (0 : ℝ) 1) : spike ω ω = 1 := by
  simp only [spike, ite_eq_left h, ite_true]

theorem spike_of_notMem {ω t : ℝ} (ht : t ∉ Icc (0 : ℝ) 1) : spike ω t = ⊥ := by
  simp only [spike, ite_eq_right ht]

theorem ae_unitLaw_mem : ∀ᵐ ω ∂unitLaw, ω ∈ Icc (0 : ℝ) 1 := ae_restrict_mem measurableSet_Icc

theorem ae_unitLaw_notMem {C : Set ℝ} (hC : C.Countable) : ∀ᵐ ω ∂unitLaw, ω ∉ C :=
  ae_restrict_of_ae (hC.ae_notMem _)

theorem hypoTendsto_spike (ω : ℝ) : HypoTendsto (fun _ : ℕ ↦ spike ω) (spike ω) atTop where
  lower t c hc V hV := .of_forall fun _ ↦ ⟨t, mem_of_mem_nhds hV, hc⟩
  upper t c hc := by
    suffices ∀ᶠ x in 𝓝 t, spike ω x < c from tendsto_snd.eventually this
    by_cases ht : t ∈ Icc (0 : ℝ) 1
    · by_cases he : t = ω
      · subst he
        rw [spike_self ht] at hc
        exact .of_forall fun x ↦ (spike_le_one _ _).trans_lt hc
      · rw [spike_of_ne ht he] at hc
        filter_upwards [isOpen_ne.mem_nhds he] with x hx
        by_cases hxI : x ∈ Icc (0 : ℝ) 1
        · rwa [spike_of_ne hxI hx]
        · rw [spike_of_notMem hxI]
          exact bot_le.trans_lt hc
    · rw [spike_of_notMem ht] at hc
      filter_upwards [isClosed_Icc.isOpen_compl.mem_nhds ht] with x hx
      rwa [spike_of_notMem hx]

/-- The family satisfies (H1) to (H3). -/
theorem familyLimit_spike : FamilyLimit (fun _ ↦ unitLaw) (fun _ ↦ spike) (fun _ ↦ (0 : ℝ))
    (fun _ ↦ Icc (0 : ℝ) 1) (fun _ ↦ id) (fun _ ↦ (0 : ℝ)) 0 unitLaw spike where
  truth_mem _ := by simp
  chart_truth _ := rfl
  truth_tendsto := tendsto_const_nhds
  self _ := by
    filter_upwards [ae_unitLaw_notMem (countable_singleton 0)] with ω hω
    exact spike_of_ne (by simp) fun h ↦ hω h.symm
  measurable _ t ht := by
    classical
    refine Measurable.aemeasurable ?_
    simp only [spike, id, ite_eq_left ht]
    exact Measurable.ite (measurableSet_eq_fun measurable_const measurable_id) measurable_const
      measurable_const
  lt_top := .of_forall fun ω t ↦ (spike_le_one ω t).trans_lt (EReal.coe_lt_top 1)
  hypo := by
    refine ⟨fun _ ↦ id, fun _ ↦ .id _, .of_forall fun ω ↦ ?_⟩
    convert hypoTendsto_spike ω using 2 with k
    ext1 t
    by_cases ht : t ∈ Icc (0 : ℝ) 1
    · rw [chartFn_of_mem ht]
      rfl
    · simp only [chartFn, ite_eq_right ht, spike_of_notMem ht]
  points t s ht hs := by
    have hsI : s ∈ Icc (0 : ℝ) 1 := isClosed_Icc.mem_of_tendsto hs (.of_forall ht)
    have h (x : ℝ) (hx : x ∈ Icc (0 : ℝ) 1) : (fun ω ↦ spike ω x) =ᵐ[unitLaw] fun _ ↦ 0 := by
      filter_upwards [ae_unitLaw_notMem (countable_singleton x)] with ω hω
      exact spike_of_ne hx fun h ↦ hω h.symm
    exact (tendstoInDistribution_const aemeasurable_const).congr (fun k ↦ (h _ (ht k)).symm)
      (h s hsI).symm
  tight δ _ := by
    refine ⟨Icc 0 1, isCompact_Icc, ?_⟩
    have he : {ω | ∃ θ ∉ id '' (Icc (0 : ℝ) 1 ∩ Icc 0 1), 0 ≤ spike ω θ} = ∅ := by
      refine eq_empty_of_forall_notMem fun ω ⟨θ, hθ, h⟩ ↦ ?_
      rw [image_id, inter_self] at hθ
      rw [spike_of_notMem hθ] at h
      simp at h
    simp only [he, measure_empty, limsup_const, zero_le]

/-- The indicator of the grid with mesh `1 / (k + 1)`. -/
@[expose] def onGrid (k : ℕ) (t : ℝ) : Prop := ∃ m : ℤ, t * (k + 1) = m

theorem onGrid_zero (k : ℕ) : onGrid k 0 := ⟨0, by simp⟩

/-- The level sets of a constant function converge to `[0, 1]`. -/
theorem setTendsto_const_level : SetTendsto
    (fun _ : ℕ ↦ {t ∈ Icc (0 : ℝ) 1 | (fun _ : ℝ ↦ ()) (id t) = (fun _ ↦ ()) 0}) (Icc 0 1)
    atTop where
  upper t ht := by
    filter_upwards [tendsto_snd.eventually (isClosed_Icc.isOpen_compl.mem_nhds ht)] with q hq hq'
    exact hq hq'.1
  lower t ht V hV := .of_forall fun _ ↦ ⟨t, ⟨ht, rfl⟩, mem_of_mem_nhds hV⟩

/-- The level sets of the grid indicators converge to the same set. -/
theorem setTendsto_grid_level : SetTendsto
    (fun k : ℕ ↦ {t ∈ Icc (0 : ℝ) 1 | onGrid k (id t) = onGrid k 0}) (Icc 0 1) atTop where
  upper t ht := by
    filter_upwards [tendsto_snd.eventually (isClosed_Icc.isOpen_compl.mem_nhds ht)] with q hq hq'
    exact hq hq'.1
  lower t ht V hV := by
    have h := (tendsto_nat_floor_mul_div_atTop ht.1).comp
      (tendsto_atTop_add_const_right _ (1 : ℝ) (tendsto_natCast_atTop_atTop (R := ℝ)))
    filter_upwards [h.eventually hV] with k hk
    have hk1 : (0 : ℝ) < k + 1 := by positivity
    refine ⟨_, ⟨⟨by simp only [Function.comp_apply]; positivity, ?_⟩, ?_⟩, hk⟩
    · exact (div_le_iff₀ hk1).mpr ((Nat.floor_le (mul_nonneg ht.1 hk1.le)).trans (by
        gcongr
        exact ht.2))
    · refine eq_true (?_ : onGrid k _) |>.trans (eq_true (onGrid_zero k)).symm
      exact ⟨(⌊t * (k + 1)⌋₊ : ℤ), by simp [div_mul_cancel₀ _ hk1.ne']⟩

private theorem iSup_spike {ω : ℝ} (h : ω ∈ Icc (0 : ℝ) 1) :
    (⨆ t ∈ (univ : Set ℝ), spike ω t) = 1 :=
  le_antisymm (iSup₂_le fun t _ ↦ spike_le_one ω t)
    (spike_self h ▸ le_biSup (spike ω) (mem_univ ω))

/-- For a constant function the statistic is zero. -/
theorem lrStat_spike_const : ∀ᵐ ω ∂unitLaw,
    lrStat (spike ω) univ {t | (fun _ : ℝ ↦ ()) t = (fun _ ↦ ()) 0} = 0 := by
  filter_upwards [ae_unitLaw_mem] with ω hω
  have he : {t | (fun _ : ℝ ↦ ()) t = (fun _ ↦ ()) 0} = univ := by simp
  rw [he, lrStat_eq_zero_iff Subset.rfl, iSup_spike hω]
  exact ⟨EReal.coe_ne_top 1, EReal.coe_ne_bot 1, rfl⟩

/-- For the grid indicators the statistic is two, for every `k`. -/
theorem lrStat_spike_grid : ∀ᵐ ω ∂unitLaw, ∀ k,
    lrStat (spike ω) univ {t | onGrid k t = onGrid k 0} = 2 := by
  have hc : (⋃ k : ℕ, {t : ℝ | onGrid k t}).Countable := by
    refine countable_iUnion fun k ↦ (countable_range fun m : ℤ ↦ (m : ℝ) / (k + 1)).mono ?_
    rintro t ⟨m, hm⟩
    exact ⟨m, by
      change (m : ℝ) / (k + 1) = t
      rw [← hm]
      field_simp⟩
  filter_upwards [ae_unitLaw_mem, ae_unitLaw_notMem hc] with ω hω hg k
  have hN : (⨆ t ∈ {t | onGrid k t = onGrid k 0}, spike ω t) = 0 := by
    refine le_antisymm (iSup₂_le fun t ht ↦ ?_) ?_
    · have htg : onGrid k t := by
        rw [show onGrid k t = onGrid k 0 from ht]
        exact onGrid_zero k
      by_cases hI : t ∈ Icc (0 : ℝ) 1
      · refine (spike_of_ne hI ?_).le
        rintro rfl
        exact hg (mem_iUnion.mpr ⟨k, htg⟩)
      · simp [spike_of_notMem hI]
    · have h0 : (0 : ℝ) ≠ ω := by
        rintro rfl
        exact hg (mem_iUnion.mpr ⟨k, onGrid_zero k⟩)
      rw [← spike_of_ne (by simp) h0]
      exact le_biSup (spike ω) (show (0 : ℝ) ∈ {t | onGrid k t = onGrid k 0} from rfl)
  have h1 : (1 : EReal).toENNReal = 1 := by rw [← EReal.coe_ennreal_one, EReal.toENNReal_coe]
  rw [lrStat, hN, iSup_spike hω]
  simp [h1]

/-- `[0, 1]` is not visible to the peak. -/
theorem not_visible_spike : ¬ Visible unitLaw spike (Icc 0 1) := by
  rintro ⟨F', hsub, hcount, hae⟩
  obtain ⟨ω, hω, h1, h2⟩ := (ae_unitLaw_mem.and ((ae_unitLaw_notMem hcount).and hae)).exists
  have hle : (⨆ t ∈ F', spike ω t) ≤ 0 := iSup₂_le fun t ht ↦ by
    refine (spike_of_ne (hsub ht) ?_).le
    rintro rfl
    exact h1 ht
  have hge : 1 ≤ ⨆ t ∈ Icc (0 : ℝ) 1, spike ω t :=
    spike_self hω ▸ le_biSup (spike ω) hω
  exact absurd (hge.trans (h2 ▸ hle)) (by simp)

end Asymptotics.Uniform

end
