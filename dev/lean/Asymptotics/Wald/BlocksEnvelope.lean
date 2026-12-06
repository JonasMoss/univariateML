module

public import Asymptotics.Wald.Consistency
public import Mathlib.MeasureTheory.Integral.DominatedConvergence

set_option linter.style.header false

/-! # Constructing a Wald envelope from a local limit and a global bound -/

public section

open Filter Topology MeasureTheory Set

namespace Asymptotics

/-- A neighbourhood envelope with expectation arbitrarily close to an
integrable limiting upper bound. The floor makes the envelope real even
for neighbourhoods that miss the model, and supplies the lower domination. -/
theorem exists_integrable_neighborhood_envelope
    {X Θ K : Type*} [MeasurableSpace X] [TopologicalSpace Θ]
    [SecondCountableTopology Θ] [TopologicalSpace K] [FirstCountableTopology K]
    {ν : Measure X} {z : K} {domain : Set Θ} {embed : Θ → K} {L : X → Θ → ℝ}
    {floor upper : X → ℝ} {target : ℝ}
    (hm : ∀ θ ∈ domain, Measurable (fun x ↦ L x θ))
    (hc : ∀ x, ContinuousOn (L x) domain)
    (hf : Measurable floor) (hfi : Integrable floor ν) (hui : Integrable upper ν)
    (hbound : ∀ᵐ x ∂ν, ∀ θ ∈ domain, L x θ ≤ upper x)
    (hlimit : ∀ᵐ x ∂ν, ∀ ε > (0 : ℝ), ∃ W ∈ 𝓝 z,
      ∀ θ ∈ domain ∩ embed ⁻¹' W, L x θ ≤ floor x + ε)
    (hgap : (∫ x, floor x ∂ν) < target) :
    ∃ (U : Set K) (g : X → ℝ), IsOpen U ∧ z ∈ U ∧ Measurable g ∧ Integrable g ν ∧
      (∀ᵐ x ∂ν, ∀ θ ∈ domain ∩ embed ⁻¹' U, L x θ ≤ g x) ∧
      (∫ x, g x ∂ν) < target := by
  obtain ⟨V, hanti, hbase⟩ := (𝓝 z).exists_antitone_seq
  let S (n : ℕ) := domain ∩ embed ⁻¹' V n
  let e (n : ℕ) (x : X) : EReal := max (floor x : EReal) (⨆ θ : S n, (L x θ : EReal))
  let g (n : ℕ) (x : X) := (e n x).toReal
  have hme (n : ℕ) : Measurable (e n) :=
    (continuous_coe_real_ereal.measurable.comp hf).max
      (measurable_logEnvelope (S n) L (fun θ hθ ↦ hm θ hθ.1)
        (fun x ↦ (hc x).mono inter_subset_left))
  have hmg (n : ℕ) : Measurable (g n) := measurable_ereal_toReal.comp (hme n)
  have hb (n : ℕ) (x : X) (hx : ∀ θ ∈ domain, L x θ ≤ upper x) :
      floor x ≤ g n x ∧ g n x ≤ max (floor x) (upper x) ∧
        ∀ θ ∈ S n, L x θ ≤ g n x := by
    have hl : (floor x : EReal) ≤ e n x := le_max_left _ _
    have hu : e n x ≤ ((max (floor x) (upper x) : ℝ) : EReal) := by
      apply max_le
      · exact EReal.coe_le_coe_iff.mpr (le_max_left _ _)
      · exact iSup_le fun θ ↦ EReal.coe_le_coe_iff.mpr ((hx θ θ.prop.1).trans (le_max_right _ _))
    have eq : (g n x : EReal) = e n x :=
      EReal.coe_toReal (ne_top_of_le_ne_top (EReal.coe_ne_top _) hu)
        (ne_bot_of_le_ne_bot (EReal.coe_ne_bot _) hl)
    refine ⟨EReal.coe_le_coe_iff.mp (eq ▸ hl), EReal.coe_le_coe_iff.mp (eq ▸ hu), ?_⟩
    intro θ hθ
    apply EReal.coe_le_coe_iff.mp
    rw [eq]
    exact (le_iSup (fun u : S n ↦ (L x u : EReal)) ⟨θ, hθ⟩).trans (le_max_right _ _)
  have hdom (n : ℕ) : ∀ᵐ x ∂ν, ‖g n x‖ ≤ |floor x| + |upper x| := by
    filter_upwards [hbound] with x hx
    obtain ⟨hl, hu, _⟩ := hb n x hx
    rw [Real.norm_eq_abs, abs_le]
    constructor
    · linarith [neg_abs_le (floor x), abs_nonneg (upper x)]
    · exact hu.trans (max_le (by linarith [le_abs_self (floor x), abs_nonneg (upper x)])
        (by linarith [le_abs_self (upper x), abs_nonneg (floor x)]))
  have hlim : ∀ᵐ x ∂ν, Tendsto (fun n ↦ g n x) atTop (𝓝 (floor x)) := by
    filter_upwards [hbound, hlimit] with x hxb hxl
    apply Metric.tendsto_atTop.mpr
    intro ε hε
    obtain ⟨W, hW, hw⟩ := hxl (ε / 2) (by positivity)
    obtain ⟨N, hN⟩ := hbase.mp hW
    refine ⟨N, fun n hn ↦ ?_⟩
    have ht : e n x ≤ ((floor x + ε / 2 : ℝ) : EReal) := by
      apply max_le
      · exact EReal.coe_le_coe_iff.mpr (by linarith)
      · exact iSup_le fun θ ↦ EReal.coe_le_coe_iff.mpr
          (hw θ ⟨θ.prop.1, hN (hanti hn θ.prop.2)⟩)
    have hl := (hb n x hxb).1
    have hu : g n x ≤ floor x + ε / 2 := by
      have hbot := ne_bot_of_le_ne_bot (EReal.coe_ne_bot (floor x)) (le_max_left _ _ : _ ≤ e n x)
      simpa only [g, EReal.toReal_coe] using EReal.toReal_le_toReal ht hbot (EReal.coe_ne_top _)
    rw [Real.dist_eq, abs_of_nonneg (sub_nonneg.mpr hl)]
    linarith
  have hdi := hfi.abs.add hui.abs
  have ht := tendsto_integral_filter_of_dominated_convergence _
    (Eventually.of_forall fun n ↦ (hmg n).aestronglyMeasurable)
    (Eventually.of_forall hdom) hdi hlim
  obtain ⟨n, hn⟩ := (ht.eventually_lt_const hgap).exists
  have hnV : V n ∈ 𝓝 z := hbase.mpr ⟨n, Subset.rfl⟩
  obtain ⟨U, hUV, hU, hzU⟩ := mem_nhds_iff.mp hnV
  refine ⟨U, g n, hU, hzU, hmg n, hdi.mono' (hmg n).aestronglyMeasurable (hdom n), ?_, hn⟩
  filter_upwards [hbound] with x hx θ hθ
  exact (hb n x hx).2.2 θ ⟨hθ.1, hUV hθ.2⟩

end Asymptotics

end
