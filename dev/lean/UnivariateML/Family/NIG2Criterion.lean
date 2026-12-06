module

public import UnivariateML.Family.NIG2Escape
public import UnivariateML.Generic.NIG2SequentialCompactness

import Mathlib.Tactic

set_option linter.style.header false

/-! Exact strict mass tests and compact-superlevel attainment for all-free NIG. -/

@[expose] public section

namespace UnivariateML.NIG2Criterion

open Real Set Filter Finset
open scoped Topology
open UnivariateML.NIG2Escape UnivariateML.NIG2SequentialCompactness
open UnivariateML.NIGCollapse UnivariateML.NIGExponent UnivariateML.NIGBessel

noncomputable section

/-- The supremum of the finite reachable escaping likelihoods, with zero
when there is no positive boundary value. -/
def bestBoundary {n : ℕ} (x : Fin n → ℝ) : ℝ :=
  sSup (boundaryValues (joint x) feasible)

private theorem feasiblePoint : ((1,0,1,0) : Param) ∈ feasible := by
  change (0:ℝ) < 1 ∧ |(0:ℝ)| < 1
  norm_num

private theorem feasible_nonempty : feasible.Nonempty := ⟨_,feasiblePoint⟩

private theorem joint_nonneg {n : ℕ} (x : Fin n → ℝ) {p : Param} (hp : p ∈ feasible) :
    0 ≤ joint x p := by
  have hd : 0 < p.2.2.1 := hp.1
  have ha : 0 < p.1 := (abs_nonneg _).trans_lt hp.2
  unfold joint likelihood
  apply prod_nonneg
  intro i hi
  let Q := q p.2.2.1 (x i-p.2.2.2)
  have hQ : 0 < Q := by dsimp [Q,q]; positivity
  have hs := zero_le_one.trans (scaled_small_bounds (mul_nonneg ha.le hQ.le)).1
  unfold density prefactor
  change 0 ≤ (p.2.2.1*scaled (p.1*Q)/(π*Q^2))*exp _
  positivity

/-- The joint density is continuous everywhere in the open parameter cone. -/
theorem joint_continuousOn {n : ℕ} (x : Fin n → ℝ) : ContinuousOn (joint x) feasible := by
  intro p hp
  let l := 𝓝[feasible] p
  have hI : Tendsto (id : Param → Param) l (𝓝 p) := tendsto_id'.mpr nhdsWithin_le_nhds
  have hα : Tendsto (fun a : Param ↦ a.1) l (𝓝 p.1) :=
    continuous_fst.continuousAt.tendsto.comp hI
  have hβ : Tendsto (fun a : Param ↦ a.2.1) l (𝓝 p.2.1) :=
    (continuous_fst.comp continuous_snd).continuousAt.tendsto.comp hI
  have hδ : Tendsto (fun a : Param ↦ a.2.2.1) l (𝓝 p.2.2.1) :=
    (continuous_fst.comp (continuous_snd.comp continuous_snd)).continuousAt.tendsto.comp hI
  have hμ : Tendsto (fun a : Param ↦ a.2.2.2) l (𝓝 p.2.2.2) :=
    (continuous_snd.comp (continuous_snd.comp continuous_snd)).continuousAt.tendsto.comp hI
  have hm : ∀ᶠ a : Param in l, a ∈ feasible := self_mem_nhdsWithin
  have hA : ∀ᶠ a : Param in l, 0 ≤ a.1 := hm.mono
    fun _ ha ↦ (abs_nonneg _).trans ha.2.le
  have h (i : Fin n) :=
    NIGFaces.bounded_shape_face ((abs_nonneg _).trans hp.2.le) hp.1 hα hβ hδ
      (tendsto_const_nhds.sub hμ (f := fun _ ↦ x i)) hA
  exact tendsto_finsetProd univ fun i _ ↦ h i

private theorem finite_competitive {n : ℕ} (x : Fin n → ℝ) {i j : Fin n}
    (hij : x i < x j) (hm : massSafe x) :
    finiteCompetitiveEscapes (joint x) feasible := by
  intro u ε he hp hL hx
  obtain ⟨φ,hφ,L,_,hT,_⟩ := competitive_escape_subsequence x hij hm he hp hL hx
  exact ⟨φ,hφ,L,hT⟩

private theorem unbounded_of_mass_excess {n : ℕ} (x : Fin n → ℝ)
    (hm : ¬ massSafe x) : ¬ BddAbove (joint x '' feasible) := by
  rintro ⟨B,hB⟩
  by_cases hhalf : ∀ z, 2*NIGCollapse.multiplicity x z ≤ n
  · have hex : ∃ z, extreme x z ∧ n < 3*NIGCollapse.multiplicity x z := by
      by_contra! h
      exact hm ⟨hhalf,h⟩
    obtain ⟨z,hz,hmz⟩ := hex
    obtain ⟨s,hs,side⟩ : ∃ s : ℝ, (s = 1 ∨ s = -1) ∧ ∀ i, 0 ≤ s*(x i-z) := by
      rcases hz with hz | hz
      · exact ⟨1,Or.inl rfl,fun i ↦ by simpa only [one_mul,sub_nonneg] using hz i⟩
      · exact ⟨-1,Or.inr rfl,fun i ↦ by simpa only [neg_one_mul,neg_nonneg,sub_nonpos] using hz i⟩
    obtain ⟨r,hr,hcone,hgt⟩ := extreme_mass_collapse x z s hs side hmz B
    let p : Param := ((r^2)⁻¹,s*((r^2)⁻¹-r^2),r^2,z)
    have hp : p ∈ feasible := ⟨pow_pos hr.1 _,hcone⟩
    exact hgt.not_ge (hB (mem_image_of_mem (joint x) hp))
  · push Not at hhalf
    obtain ⟨z,hz⟩ := hhalf
    have hcone : |(0:ℝ)| < 1 := by norm_num
    obtain ⟨δ,hδ,hgt⟩ := half_mass_collapse x z 1 0 hcone hz B
    let p : Param := (1,0,δ,z)
    have hp : p ∈ feasible := ⟨hδ.1,hcone⟩
    exact hgt.not_ge (hB (mem_image_of_mem (joint x) hp))

/-- The two strict mass tests are necessary and sufficient for
unboundedness on nonconstant data. -/
theorem bounded_iff_massSafe {n : ℕ} (x : Fin n → ℝ) {i j : Fin n} (hij : x i < x j) :
    BddAbove (joint x '' feasible) ↔ massSafe x := by
  constructor
  · intro h
    by_contra hbad
    exact unbounded_of_mass_excess x hbad h
  · intro hm
    exact bddAbove_of_finiteCompetitiveEscapes (joint_continuousOn x) (finite_competitive x hij hm)

/-- The strict mass tests cover all nonempty samples, including the
constant case in which every observation belongs to one atom. -/
theorem nonempty_bounded_iff_massSafe {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) :
    BddAbove (joint x '' feasible) ↔ massSafe x := by
  by_cases hnon : ∃ i j, x i < x j
  · obtain ⟨i,j,hij⟩ := hnon
    exact bounded_iff_massSafe x hij
  let z := x ⟨0,hn⟩
  have hconst (i : Fin n) : x i = z := by
    apply le_antisymm
    · exact le_of_not_gt (fun h ↦ hnon ⟨⟨0,hn⟩,i,h⟩)
    · exact le_of_not_gt (fun h ↦ hnon ⟨i,⟨0,hn⟩,h⟩)
  have hm : NIGCollapse.multiplicity x z = n := by
    classical
    simp [NIGCollapse.multiplicity,hconst]
  have hu : ¬ massSafe x := fun hs ↦ by have h := hs.1 z; omega
  exact ⟨fun h ↦ (unbounded_of_mass_excess x hu h).elim, fun h ↦ (hu h).elim⟩

/-- Every strict superlevel above the best reachable boundary value is
compact when the two strict mass tests both fail. -/
theorem strict_superlevel_compact {n : ℕ} (x : Fin n → ℝ) {i j : Fin n} (hij : x i < x j)
    (hm : massSafe x) {c : ℝ} (hc : bestBoundary x < c) :
    IsCompact {p ∈ feasible | c ≤ joint x p} :=
  NIG2SequentialCompactness.strict_superlevel_compact (joint_continuousOn x)
    (finite_competitive x hij hm) hc

/-- The joint maximum exists precisely when neither strict mass test
fires and a finite feasible parameter reaches the best boundary value. -/
theorem attainment_iff {n : ℕ} (x : Fin n → ℝ) {i j : Fin n} (hij : x i < x j) :
    (∃ p ∈ feasible, IsMaxOn (joint x) feasible p) ↔
      massSafe x ∧ ∃ p ∈ feasible, bestBoundary x ≤ joint x p := by
  have hsafe (hm : massSafe x) :
      (∃ p ∈ feasible, IsMaxOn (joint x) feasible p) ↔
        ∃ p ∈ feasible, bestBoundary x ≤ joint x p := by
    have hB := (bounded_iff_massSafe x hij).2 hm
    have h₀ : 0 ≤ sSup (joint x '' feasible) :=
      (joint_nonneg x feasiblePoint).trans
        (le_csSup hB (mem_image_of_mem (joint x) feasiblePoint))
    exact NIGFaces.compact_superlevel_attainment_iff (joint x) feasible (bestBoundary x)
      feasible_nonempty (joint_continuousOn x) (boundary_le_sup hB h₀)
      (fun _ hc ↦ strict_superlevel_compact x hij hm hc)
  constructor
  · rintro ⟨p,hp,hmax⟩
    have hB : BddAbove (joint x '' feasible) := by
      refine ⟨joint x p,?_⟩
      rintro _ ⟨q,hq,rfl⟩
      exact hmax hq
    have hm := (bounded_iff_massSafe x hij).1 hB
    exact ⟨hm,(hsafe hm).1 ⟨p,hp,hmax⟩⟩
  · rintro ⟨hm,hp⟩
    exact (hsafe hm).2 hp

end
end UnivariateML.NIG2Criterion
end
