module

public import Asymptotics.Basic.ExtendedArgmax

set_option linter.style.header false

/-! # A measurable maximizer of a product likelihood

Upper semicontinuity of the one-observation density passes to the
product by perturbing each factor upward by the same small amount.
The product can vanish on a moving support.

## Deviations

The parameter set is fixed and nonempty. Outside compact sets,
selection requires sigma compactness and the optimality claim is
conditional on attainment.
-/

public section

open MeasureTheory Set Filter Topology

namespace Asymptotics

variable {X Θ : Type*}
    [TopologicalSpace X] [TopologicalSpace Θ]
    {K : Set Θ} {q : X → Θ → ℝ}

/-- Joint upper semicontinuity of a nonnegative product criterion. -/
theorem upperSemicontinuousOn_product
    (hq : ∀ z ∈ K, ∀ x, 0 ≤ q x z)
    (hu : UpperSemicontinuousOn (Function.uncurry q) (univ ×ˢ K)) (n : ℕ) :
    UpperSemicontinuousOn (fun w : (Fin n → X) × Θ ↦ ((∏ i, q (w.1 i) w.2 : ℝ) : EReal))
      (univ ×ˢ K) := by
  intro w hw b hb
  let f (t : ℝ) := ∏ i, (q (w.1 i) w.2 + t)
  have ht : Continuous f := by unfold f; fun_prop
  have he : ∀ᶠ t in 𝓝[>] (0 : ℝ), (f t : EReal) < b :=
    (continuous_coe_real_ereal.comp ht).continuousWithinAt.tendsto.eventually
      (gt_mem_nhds (by simpa [f] using hb))
  obtain ⟨t, ht', hpos⟩ := (he.and self_mem_nhdsWithin).exists
  have hv : ∀ᶠ v in 𝓝[univ ×ˢ K] w, ∀ i, q (v.1 i) v.2 < q (w.1 i) w.2 + t := by
    refine eventually_all.mpr fun i ↦ ?_
    let g := fun v : (Fin n → X) × Θ ↦ (v.1 i, v.2)
    have hg : Continuous g := by unfold g; fun_prop
    exact (hu.comp hg.continuousOn
      (show MapsTo g (univ ×ˢ K) (univ ×ˢ K) from
        fun _ hy ↦ ⟨mem_univ _, hy.2⟩)) w hw _ (lt_add_of_pos_right _ hpos)
  filter_upwards [hv, self_mem_nhdsWithin] with y hy hK
  apply lt_of_le_of_lt _ ht'
  exact EReal.coe_le_coe_iff.mpr (Finset.prod_le_prod₀
    (fun _ _ ↦ hq _ hK.2 _) (fun i _ ↦ (hy i).le))

variable [SecondCountableTopology X] [MeasurableSpace X] [OpensMeasurableSpace X]
    [PolishSpace Θ] [MeasurableSpace Θ] [BorelSpace Θ]

theorem exists_measurable_product_argmax (hc : IsCompact K) (hne : K.Nonempty)
    (hq : ∀ z ∈ K, ∀ x, 0 ≤ q x z)
    (hu : UpperSemicontinuousOn (Function.uncurry q) (univ ×ˢ K)) (n : ℕ) :
    ∃ a : (Fin n → X) → Θ, Measurable a ∧ ∀ x, a x ∈ K ∧
      IsMaxOn (fun z ↦ ∏ i, q (x i) z) K (a x) := by
  obtain ⟨a, ha, hm⟩ := exists_measurable_extended_argmax hc hne
    (F := fun (x : Fin n → X) z ↦ (∏ i, q (x i) z : ℝ))
    (upperSemicontinuousOn_product hq hu n)
  exact ⟨a, ha, fun x ↦ ⟨(hm x).1, isMaxOn_iff.mpr fun _ hz ↦
    EReal.coe_le_coe_iff.mp ((hm x).2 hz)⟩⟩

theorem exists_measurable_product_argmax_when_attained
    (hc : IsSigmaCompact K) (hne : K.Nonempty) (hq : ∀ z ∈ K, ∀ x, 0 ≤ q x z)
    (hu : UpperSemicontinuousOn (Function.uncurry q) (univ ×ˢ K)) (n : ℕ) :
    ∃ a : (Fin n → X) → Θ, Measurable a ∧ ∀ x, a x ∈ K ∧
      ((∃ y ∈ K, IsMaxOn (fun z ↦ ∏ i, q (x i) z) K y) →
        IsMaxOn (fun z ↦ ∏ i, q (x i) z) K (a x)) := by
  obtain ⟨a, ha, hm⟩ := exists_measurable_argmax_when_attained hc hne
    (F := fun (x : Fin n → X) z ↦ (∏ i, q (x i) z : ℝ))
    (fun _ hs _ _ ↦ (upperSemicontinuousOn_product hq hu n).mono
      (fun _ hz ↦ ⟨hz.1, hs hz.2⟩))
  refine ⟨a, ha, ?_⟩
  simpa only [IsMaxOn, IsMaxFilter, eventually_principal, EReal.coe_le_coe_iff] using hm

end Asymptotics
