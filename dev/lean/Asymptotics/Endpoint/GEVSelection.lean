module

public import Asymptotics.Endpoint.GEVModel
public import Asymptotics.Basic.ExtendedArgmax
import Mathlib.Topology.Instances.EReal.Lemmas

set_option linter.style.header false

/-!
# Sample size and measurable selection for GEV products

An arbitrary fixed shape admits a scale collapse at one observation.
For larger samples a single measurable rule selects an optimum whenever
one exists, including at the closed endpoint of shape minus one.

## Deviations

The input is the distance sample used by fitLikelihood. The lifting
lemma assumes almost sure attainment at each size from two onwards.
It supplies measurability, leaving finite-sample attainment separate.
-/

public section

open Set Filter Topology MeasureTheory

namespace Asymptotics.Endpoint.GEV

/-- A scale collapse at the observation rules out even a shape-restricted
maximum, provided the slice allows every location and positive scale. -/
theorem singleton_no_max (d : Fin 1 → ℝ) {S : Set Param} {ξ : ℝ}
    (h : ∀ σ > 0, (-d 0, σ, ξ) ∈ S) (p : Param) :
    ¬ IsMaxOn (fitLikelihood d) S p := by
  intro hp
  let M := |fitLikelihood d p| + 1
  have hM : 0 < M := by unfold M; positivity
  let σ := Real.exp (-1) / M
  have hs : 0 < σ := div_pos (Real.exp_pos _) hM
  have he : fitLikelihood d (-d 0, σ, ξ) = M := by
    have hq : Real.exp (-1) / σ = M := by
      unfold σ
      field_simp
    by_cases hx : ξ = 0 <;> simp [fitLikelihood, density, hx, hq]
  have hb : fitLikelihood d (-d 0, σ, ξ) ≤ fitLikelihood d p := hp (h σ hs)
  rw [he] at hb
  exact ((le_abs_self _).trans_lt (lt_add_one _)).not_ge hb

/-- Products retain joint upper semicontinuity at support changes. -/
theorem product_usc {n : ℕ} {K : Set Param} (hK : K ⊆ fitDomain) :
    UpperSemicontinuousOn
      (fun w : (Fin n → ℝ) × Param ↦ (fitLikelihood w.1 w.2 : EReal)) (univ ×ˢ K) := by
  intro w hw b hb
  let f (t : ℝ) := ∏ i, (density (w.1 i) w.2 + t)
  have hc : Continuous f := by unfold f; fun_prop
  have he : ∀ᶠ t in 𝓝[>] (0 : ℝ), (f t : EReal) < b :=
    ((continuous_coe_real_ereal.comp hc).continuousWithinAt.tendsto.eventually
      (gt_mem_nhds (by simpa [f, fitLikelihood] using hb)))
  obtain ⟨t, ht, ht'⟩ := (he.and self_mem_nhdsWithin).exists
  have hu : ∀ᶠ v in 𝓝[univ ×ˢ K] w, ∀ i, density (v.1 i) v.2 < density (w.1 i) w.2 + t := by
    refine eventually_all.mpr fun i ↦ ?_
    let g := fun v : (Fin n → ℝ) × Param ↦ (v.1 i, v.2)
    have hg : Continuous g := by unfold g; fun_prop
    have h := density_usc.comp hg.continuousOn
      (show MapsTo g (univ ×ˢ K) (univ ×ˢ fitDomain) from
        fun _ hv ↦ ⟨mem_univ _, hK hv.2⟩)
    exact h w hw _ (lt_add_of_pos_right _ ht')
  filter_upwards [hu,self_mem_nhdsWithin] with v hv hvK
  apply lt_of_le_of_lt _ ht
  exact EReal.coe_le_coe_iff.mpr (Finset.prod_le_prod₀
    (fun _ _ ↦ density_nonnegative_on_domain (hK hvK.2)) (fun i _ ↦ (hv i).le))

theorem domain_locallyClosed : IsLocallyClosed fitDomain :=
  (isOpen_lt (continuous_const (y := (0 : ℝ)))
    (show Continuous (fun p : Param ↦ p.2.1) by fun_prop)).isLocallyClosed.inter
    ((isClosed_Icc (a := (-1 : ℝ)) (b := 1)).preimage
      (show Continuous (fun p : Param ↦ p.2.2) by fun_prop)).isLocallyClosed

/-- A data-only rule on any locally closed restriction. -/
theorem product_rule {S : Set Param} (hS : S ⊆ fitDomain) (hc : IsLocallyClosed S)
    (hne : S.Nonempty) (n : ℕ) :
    ∃ a : (Fin n → ℝ) → Param, Measurable a ∧ ∀ x, a x ∈ S ∧
      ((∃ p ∈ S, IsMaxOn (fitLikelihood x) S p) → IsMaxOn (fitLikelihood x) S (a x)) := by
  let := hc.locallyCompactSpace
  have hσ : IsSigmaCompact S := isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  obtain ⟨a,ha,hm⟩ := exists_measurable_argmax_when_attained
    (F := fun x : Fin n → ℝ ↦ fun p ↦ (fitLikelihood x p : EReal)) hσ hne
    (fun _ h _ _ ↦ product_usc (h.trans hS))
  refine ⟨a, ha, ?_⟩
  simpa only [IsMaxOn, IsMaxFilter, eventually_principal, EReal.coe_le_coe_iff] using hm

/-- A measurable sequence can be chosen whenever each sample from size
two onwards has an optimizer almost surely. -/
theorem fits_of_attainment {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
    (s : IIDSample P ν) {S : Set Param} (hS : S ⊆ fitDomain) (hc : IsLocallyClosed S)
    (hne : S.Nonempty) (e : ℝ)
    (h : ∀ n > 1, ∀ᵐ ω ∂P, ∃ p ∈ S,
      IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω - e)) S p) :
    ∃ m : EstimatorSequence Ω Param, ∀ n > 1, ∀ᵐ ω ∂P, m.estimate n ω ∈ S ∧
      IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω - e)) S (m.estimate n ω) := by
  choose a ha hm using product_rule hS hc hne
  let obs (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  have ho (i : ℕ) : Measurable (obs i) := (s.law i).aemeasurable.measurable_mk
  refine ⟨⟨fun n ω ↦ a n (fun i ↦ obs i ω - e),
    fun n ↦ (ha n).comp (Measurable.of_eval fun i : Fin n ↦ (ho i).sub_const e)⟩, ?_⟩
  intro n hn
  have he : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = obs i ω :=
    ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
  filter_upwards [he,h n hn] with ω hw hh
  simp only [hw] at hh ⊢
  exact ⟨(hm n _).1, (hm n _).2 hh⟩

end Asymptotics.Endpoint.GEV
end
