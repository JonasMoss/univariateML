module

public import Asymptotics.Families.LeftEMGEdgeLaw
public import Asymptotics.Families.LeftEMGEdgeTruth

set_option linter.style.header false

/-! # From exponential spacings to events on the original sample

## Deviations

Only permutation-invariant events are transferred. Estimators used on
these events need not themselves be permutation invariant.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftEMGEdgeTransfer
open LeftEMGEdgeSample Twopiece4GedPathLaw Twopiece4GedProfilePath

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {e c : ℝ}

noncomputable def data (s : IIDSample P (translated e c)) (n : ℕ) (ω : Ω) : Fin n → ℝ :=
  fun i ↦ s.obs i.val ω

theorem transfer (hc : 0 < c) (s : IIDSample P (translated e c))
    (A : ∀ n : ℕ, 0 < n → Set (Fin n → ℝ))
    (hm : ∀ n hn, MeasurableSet (A n hn))
    (hs : ∀ n hn (σ : Equiv.Perm (Fin n)) y, y ∘ σ ∈ A n hn ↔ y ∈ A n hn)
    (ha : ∀ᵐ x ∂stdExpSpace, ∀ᶠ n in atTop, ∀ hn : 0 < n, obs e c n x ∈ A n hn) :
    Tendsto (fun n ↦ P {ω | ¬ ∀ hn : 0 < n, data s n ω ∈ A n hn}) atTop (𝓝 0) := by
  let G (n : ℕ) := {x | ∀ hn : 0 < n, obs e c n x ∈ A n hn}
  have hG (n : ℕ) : MeasurableSet (G n) := by
    unfold G
    rw [ofPred_forall]
    exact MeasurableSet.iInter fun hn ↦ (obs_measurable e c n) (hm n hn)
  refine (tendsto_measure_compl_of_ae_eventually hG ha).congr' ?_
  filter_upwards [eventually_gt_atTop 0] with n hn
  let f := (A n hn)ᶜ.indicator (fun _ ↦ (1 : ℝ))
  have hf : Measurable f := measurable_const.indicator (hm n hn).compl
  have h := iid_law hc s hf (fun σ y ↦ by
    by_cases hy : y ∈ (A n hn)ᶜ
    · have ht : y ∘ σ ∈ (A n hn)ᶜ := fun h ↦ hy ((hs n hn σ y).mp h)
      exact (indicator_of_mem ht _).trans (indicator_of_mem hy (fun _ ↦ (1 : ℝ))).symm
    · have ht : y ∘ σ ∉ (A n hn)ᶜ := fun h ↦ hy (fun k ↦ h ((hs n hn σ y).mpr k))
      exact (indicator_of_notMem ht _).trans (indicator_of_notMem hy _).symm)
  have hd : AEMeasurable (data s n) P := AEMeasurable.of_eval fun i ↦ (s.law i.val).aemeasurable
  have hi : IdentDistrib (f ∘ data s n) (f ∘ obs e c n) P stdExpSpace :=
    ⟨hf.comp_aemeasurable hd, (hf.comp (obs_measurable e c n)).aemeasurable, h⟩
  have he := hi.measure_mem_eq (measurableSet_singleton (1 : ℝ))
  change stdExpSpace {x | ¬ ∀ h : 0 < n, obs e c n x ∈ A n h} = _
  simpa [hn, f, indicator, preimage, mem_compl_iff] using he.symm

/-- Both the support and the mean condition needed for the exact
finite-sample profile hold with probability tending to one. -/
theorem sample_conditions (hc : 0 < c) (s : IIDSample P (translated e c)) :
    Tendsto (fun n ↦ P {ω | ¬ ∀ hn : 0 < n,
      e < first hn (data s n ω) ∧ 19 / 20 ≤ mean c hn (data s n ω)}) atTop (𝓝 0) := by
  refine transfer hc s (fun _ hn ↦ {y | e < first hn y ∧ 19 / 20 ≤ mean c hn y})
    (fun _ hn ↦ (measurableSet_lt measurable_const (first_continuous hn).measurable).inter
      (measurableSet_le measurable_const (mean_continuous c hn).measurable))
    (fun _ hn σ y ↦ by simp only [mem_ofPred_eq, first_perm, mean_perm]) ?_
  filter_upwards [raw_positive, centered_ae] with x hx hm
  filter_upwards [hm.eventually (le_mem_nhds (by norm_num : (19 : ℝ) / 20 < 1))] with n h hn
  rw [mean_obs e hc hn hx]
  have ht := obs_min hn e hc hx
  exact ⟨sub_pos.mp (pos_of_mul_pos_right (ht.symm ▸ hx 0) (by positivity)), h⟩

end Asymptotics.LeftEMGEdgeTransfer
