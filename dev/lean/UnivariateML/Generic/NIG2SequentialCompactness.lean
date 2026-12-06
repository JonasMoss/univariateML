module

public import Mathlib.Topology.Sequences
public import Mathlib.Topology.Algebra.Order.Floor
public import Mathlib.Topology.Instances.Real.Lemmas

import Mathlib.Tactic

set_option linter.style.header false

/-! Compactness and boundary values from a competitive subsequence theorem. -/

@[expose] public section

namespace UnivariateML.NIG2SequentialCompactness

open Set Filter Topology TopologicalSpace
open scoped Topology

variable {Θ : Type*} [TopologicalSpace Θ]

/-- No subsequence has a limit in the feasible set. -/
def escapes (D : Set Θ) (u : ℕ → Θ) : Prop :=
  ¬ ∃ p ∈ D, ∃ φ : ℕ → ℕ, StrictMono φ ∧ Tendsto (u ∘ φ) atTop (𝓝 p)

/-- Finite reachable escaping likelihood values, with zero to cover a
vanishing or empty positive boundary. -/
def boundaryValues (L : Θ → ℝ) (D : Set Θ) : Set ℝ :=
  insert 0 {v | ∃ u : ℕ → Θ, (∀ᶠ k in atTop, u k ∈ D) ∧ escapes D u ∧
    Tendsto (L ∘ u) atTop (𝓝 v)}

/-- Every competitive escaping sequence has a convergent real likelihood
subsequence. -/
def finiteCompetitiveEscapes (L : Θ → ℝ) (D : Set Θ) : Prop :=
  ∀ (u : ℕ → Θ) (ε : ℝ), 0 < ε → (∀ᶠ k in atTop, u k ∈ D) →
    (∀ᶠ k in atTop, ε ≤ L (u k)) → escapes D u →
    ∃ φ : ℕ → ℕ, StrictMono φ ∧ ∃ v : ℝ, Tendsto (L ∘ u ∘ φ) atTop (𝓝 v)

private theorem along_feasible {L : Θ → ℝ} {D : Set Θ} (hL : ContinuousOn L D)
    {u : ℕ → Θ} {p : Θ} (hp : p ∈ D) (hu : ∀ᶠ k in atTop, u k ∈ D)
    (ht : Tendsto u atTop (𝓝 p)) :
    Tendsto (L ∘ u) atTop (𝓝 (L p)) :=
  (hL p hp).tendsto.comp (tendsto_nhdsWithin_of_tendsto_nhds_of_eventually_within u ht hu)

private theorem escapes_subseq {D : Set Θ} {u : ℕ → Θ} (hu : escapes D u)
    {φ : ℕ → ℕ} (hφ : StrictMono φ) : escapes D (u ∘ φ) := by
  rintro ⟨p,hp,ψ,hψ,ht⟩
  exact hu ⟨p,hp,φ ∘ ψ,hφ.comp hψ,ht⟩

/-- A continuous likelihood with finite competitive escapes is bounded
above on its feasible set. -/
theorem bddAbove_of_finiteCompetitiveEscapes {L : Θ → ℝ} {D : Set Θ}
    (hL : ContinuousOn L D) (hescape : finiteCompetitiveEscapes L D) :
    BddAbove (L '' D) := by
  classical
  by_contra hbad
  have hchoose (k : ℕ) : ∃ p ∈ D, (k : ℝ) < L p := by
    by_contra! h
    apply hbad
    refine ⟨k,?_⟩
    rintro _ ⟨p,hp,rfl⟩
    exact h p hp
  choose u hu hgt using hchoose
  have hU : ∀ᶠ k in atTop, u k ∈ D := Eventually.of_forall hu
  have hinf : Tendsto (L ∘ u) atTop atTop :=
    tendsto_atTop_mono (fun k ↦ (hgt k).le) tendsto_natCast_atTop_atTop
  have hex : escapes D u := by
    rintro ⟨p,hp,φ,hφ,hp'⟩
    have hf := hφ.tendsto_atTop
    have hlt := along_feasible hL hp (hf.eventually hU) hp'
    have hbig := (hinf.comp hf).eventually (eventually_ge_atTop (L p+1))
    linarith only [ge_of_tendsto hlt hbig]
  obtain ⟨φ,hφ,v,hv⟩ := hescape u 1 zero_lt_one hU (hinf.eventually (eventually_ge_atTop 1)) hex
  have hbig := (hinf.comp hφ.tendsto_atTop).eventually (eventually_ge_atTop (v+1))
  linarith only [ge_of_tendsto hv hbig]

/-- The best reachable boundary likelihood is at most the feasible
supremum. -/
theorem boundary_le_sup {L : Θ → ℝ} {D : Set Θ} (hB : BddAbove (L '' D))
    (h₀ : 0 ≤ sSup (L '' D)) :
    sSup (boundaryValues L D) ≤ sSup (L '' D) := by
  refine csSup_le ⟨0,mem_insert _ _⟩ ?_
  intro v hv
  rcases mem_insert_iff.mp hv with rfl | hv
  · exact h₀
  · obtain ⟨u,hu,_,ht⟩ := hv
    exact le_of_tendsto ht (hu.mono fun k hk ↦ le_csSup hB (mem_image_of_mem L hk))

/-- A bounded feasible likelihood has a bounded set of finite boundary values. -/
theorem boundary_bddAbove {L : Θ → ℝ} {D : Set Θ} (hB : BddAbove (L '' D)) :
    BddAbove (boundaryValues L D) := by
  obtain ⟨B,hB⟩ := hB
  refine ⟨max 0 B,?_⟩
  intro v hv
  rcases mem_insert_iff.mp hv with rfl | hv
  · exact le_max_left _ _
  · obtain ⟨u,hu,_,ht⟩ := hv
    exact (le_of_tendsto ht (hu.mono fun k hk ↦ hB (mem_image_of_mem L hk))).trans
      (le_max_right _ _)

/-- Every strict superlevel above the reachable boundary supremum is
compact when competitive escaping likelihoods have finite subsequences. -/
theorem strict_superlevel_compact [PseudoMetrizableSpace Θ] {L : Θ → ℝ} {D : Set Θ}
    (hL : ContinuousOn L D) (hescape : finiteCompetitiveEscapes L D)
    {c : ℝ} (hc : sSup (boundaryValues L D) < c) :
    IsCompact {p ∈ D | c ≤ L p} := by
  classical
  have hB := boundary_bddAbove (bddAbove_of_finiteCompetitiveEscapes hL hescape)
  have hc₀ : 0 < c := (le_csSup hB (mem_insert _ _)).trans_lt hc
  apply IsSeqCompact.isCompact
  intro u hu
  have hD : ∀ᶠ k in atTop, u k ∈ D := Eventually.of_forall fun k ↦ (hu k).1
  have hLev : ∀ᶠ k in atTop, c ≤ L (u k) := Eventually.of_forall fun k ↦ (hu k).2
  by_cases hx : escapes D u
  · obtain ⟨φ,hφ,v,hv⟩ := hescape u c hc₀ hD hLev hx
    have hf := hφ.tendsto_atTop
    have hm : v ∈ boundaryValues L D := mem_insert_of_mem _
      ⟨u ∘ φ,hf.eventually hD,escapes_subseq hx hφ,hv⟩
    exact (hc.not_ge ((ge_of_tendsto hv (hf.eventually hLev)).trans (le_csSup hB hm))).elim
  · obtain ⟨p,hp,φ,hφ,ht⟩ := Classical.not_not.mp hx
    exact ⟨p,⟨hp,ge_of_tendsto (along_feasible hL hp (hφ.tendsto_atTop.eventually hD) ht)
      (hφ.tendsto_atTop.eventually hLev)⟩,φ,hφ,ht⟩

end UnivariateML.NIG2SequentialCompactness
end
