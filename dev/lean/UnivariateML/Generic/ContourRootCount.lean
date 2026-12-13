module

public import UnivariateML.Generic.HankelRootCount
public import TauCeti.Analysis.Contour.Argument.PowerSum
public import Mathlib.Data.Set.Card

import Mathlib.Analysis.Analytic.Constructions
import Mathlib.Analysis.Complex.CauchyIntegral
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Distinct zeros in a disc for a holomorphic family

The argument principle gives the moments of the zeros with multiplicity.
Each Hankel matrix uses these moments without choosing continuous root
labels. Its last nonzero determinant counts the distinct zeros.

## Deviations

At a regular parameter only analyticity on the closed disc and absence of
boundary zeros are required. At a singular parameter the contour determinant
expansions are hypotheses. All counts refer to complex zeros in the open disc.
-/

@[expose] public section

namespace UnivariateML.ContourRootCount

open Filter Metric Set Complex Real
open scoped Topology
open HankelRootCount TauCeti.Contour

noncomputable section

/-- The roots of a slice, repeated according to their orders of vanishing. -/
def roots (f : ℂ × ℂ → ℂ) (c : ℂ) (R : ℝ) (x : ℂ) : Multiset ℂ :=
  AnalyticOnNhd.zeroMultiset (fun z ↦ f (x, z)) (ball c R)

/-- The conditions needed on a single slice, including joint analyticity. -/
def Regular (f : ℂ × ℂ → ℂ) (c : ℂ) (R : ℝ) (x : ℂ) : Prop :=
  (∀ z ∈ closedBall c R, AnalyticAt ℂ f (x, z)) ∧ (∀ z ∈ sphere c R, f (x, z) ≠ 0)

/-- The moment sequence of a multiset, including the total multiplicity at zero. -/
def moments (Z : Multiset ℂ) (k : ℕ) : ℂ := (Z.map (· ^ k)).sum

open Classical in
/-- Group repeated roots together for the Hankel matrix. -/
theorem represents_moments (Z : Multiset ℂ) :
    Represents (moments Z) Z.toFinset.card := by
  let e := Z.toFinset.equivFin.symm
  refine ⟨fun i ↦ (e i).1, fun i ↦ Z.count (e i).1,
    fun _ _ h ↦ e.injective (Subtype.ext h),
    fun i ↦ Multiset.count_ne_zero.mpr (Multiset.mem_toFinset.mp (e i).2), ?_⟩
  funext k
  rw [moments, Finset.sum_multiset_map_count, ← Finset.sum_coe_sort]
  simp only [nsmul_eq_mul]
  exact (e.sum_comp (fun z ↦ (Z.count z.val : ℂ) * z.val ^ k)).symm

theorem moments_zero (Z : Multiset ℂ) : moments Z 0 = (Z.card : ℂ) := by
  simp [moments]

variable {f : ℂ × ℂ → ℂ} {c x : ℂ} {R : ℝ}

/-- Boundary nonvanishing rules out infinite-order zeros. -/
theorem Regular.mem_roots_iff (h : Regular f c R x) {z : ℂ} :
    z ∈ roots f c R x ↔ z ∈ ball c R ∧ f (x, z) = 0 := by
  have hg : AnalyticOnNhd ℂ (fun z ↦ f (x, z)) (closedBall c R) :=
    fun z hz ↦ (h.1 z hz).curry_right
  exact hg.mem_zeroMultiset_iff h.2

/-- The multiset counts exactly the actual zero set, after removing repetitions. -/
theorem Regular.represents (h : Regular f c R x) :
    Represents (moments (roots f c R x)) {z | z ∈ ball c R ∧ f (x, z) = 0}.ncard := by
  classical
  have he : {z | z ∈ ball c R ∧ f (x, z) = 0} = (↑(roots f c R x).toFinset : Set ℂ) := by
    ext z
    exact h.mem_roots_iff.symm.trans Multiset.mem_toFinset.symm
  rw [he, Set.ncard_coe_finset]
  exact represents_moments _

/-- Compactness makes the slice conditions persist on a parameter neighborhood. -/
theorem Regular.eventually (h : Regular f c R x) : ∀ᶠ y in 𝓝 x, Regular f c R y := by
  have ha : ∀ᶠ y in 𝓝 x, ∀ z ∈ closedBall c R, AnalyticAt ℂ f (y, z) :=
    (isCompact_closedBall c R).eventually_forall_of_forall_eventually fun z hz ↦
      (isOpen_analyticAt ℂ f).eventually_mem (h.1 z hz)
  have hn : ∀ᶠ y in 𝓝 x, ∀ z ∈ sphere c R, f (y, z) ≠ 0 :=
    (isCompact_sphere c R).eventually_forall_of_forall_eventually fun z hz ↦
      (h.1 z (sphere_subset_closedBall hz)).continuousAt.eventually_ne (h.2 z hz)
  exact ha.and hn

/-- Near a regular slice, total multiplicity stays fixed and all moments are analytic. -/
theorem Regular.stable (h : Regular f c R x) :
    (∀ᶠ y in 𝓝 x, (roots f c R y).card = (roots f c R x).card) ∧
      ∀ k, AnalyticAt ℂ (fun y ↦ moments (roots f c R y) k) x := by
  obtain ⟨ε, hε, hb⟩ := Metric.mem_nhds_iff.mp h.eventually
  have hgood : ∀ y ∈ ball x ε, Regular f c R y := fun _ hy ↦ hb hy
  have ha := fun y hy ↦ (hgood y hy).1
  have hn := fun y hy ↦ (hgood y hy).2
  constructor
  · filter_upwards [ball_mem_nhds x hε] with y hy
    exact card_zeroMultiset_eq_of_isPreconnected (convex_ball x ε).isPreconnected
      ha hn hy (mem_ball_self hε)
  · intro k
    exact (differentiableOn_sum_map_pow_zeroMultiset ha hn k).analyticAt (ball_mem_nhds x hε)

/-- A local analytic root formula, valid even with multiplicity. -/
def meanRoot (f : ℂ × ℂ → ℂ) (c : ℂ) (R : ℝ) (x : ℂ) : ℂ :=
  moments (roots f c R x) 1 / moments (roots f c R x) 0

/-- As long as a disc still contains just one distinct root, the ratio of
the first two moments gives its position. The ratio itself remains analytic
even off a parameter set on which uniqueness holds. -/
theorem Regular.analytic_single_root (h : Regular f c R x)
    (ha : ∃ a ∈ ball c R, f (x, a) = 0) :
    AnalyticAt ℂ (meanRoot f c R) x ∧
      ∀ᶠ y in 𝓝 x, {z | z ∈ ball c R ∧ f (y, z) = 0}.Subsingleton →
        ∀ z, z ∈ ball c R ∧ f (y, z) = 0 ↔ z = meanRoot f c R y := by
  obtain ⟨a, ha, hfa⟩ := ha
  have hpos : 0 < (roots f c R x).card :=
    Multiset.card_pos_iff_exists_mem.mpr ⟨a, h.mem_roots_iff.mpr ⟨ha, hfa⟩⟩
  obtain ⟨hc, hm⟩ := h.stable
  refine ⟨(hm 1).fun_div (hm 0) ?_, ?_⟩
  · rw [moments_zero]
    exact Nat.cast_ne_zero.mpr hpos.ne'
  filter_upwards [hc, h.eventually] with y hy hreg
  intro hu z
  have hp : 0 < (roots f c R y).card := hy.symm ▸ hpos
  obtain ⟨w, hw⟩ := Multiset.card_pos_iff_exists_mem.mp hp
  have hw' := hreg.mem_roots_iff.mp hw
  have he : roots f c R y = Multiset.replicate (roots f c R y).card w :=
    Multiset.eq_replicate_card.mpr fun _ hz ↦ hu (hreg.mem_roots_iff.mp hz) hw'
  have hwmean : meanRoot f c R y = w := by
    rw [meanRoot, moments_zero, moments, he, Multiset.map_replicate, Multiset.sum_replicate,
      Multiset.card_replicate, pow_one, nsmul_eq_mul, mul_comm, mul_div_cancel_right₀]
    exact Nat.cast_ne_zero.mpr hp.ne'
  rw [hwmean]
  exact ⟨fun hz ↦ hu hz hw', fun hz ↦ hz.symm ▸ hw'⟩

/-- Analyticity on a single closed disc and no zeros on its boundary suffice
for the distinct count to stabilize as the parameter approaches zero from above. -/
theorem eventually_count_of_regular (h : Regular f c R 0) :
    ∃ d ≤ (roots f c R 0).card, ∀ᶠ t : ℝ in 𝓝[>] 0,
      {z | z ∈ ball c R ∧ f (t, z) = 0}.ncard = d := by
  have ht : Tendsto Complex.ofReal (𝓝[>] (0 : ℝ)) (𝓝 0) := by
    simpa using (Complex.continuous_ofReal.tendsto (0 : ℝ)).mono_left
      (nhdsWithin_le_nhds (s := Ioi (0 : ℝ)))
  obtain ⟨hc, ha⟩ := h.stable
  refine eventually_count_constant_of_analytic
    (s := fun t : ℝ ↦ moments (roots f c R t))
    ((ht.eventually h.eventually).mono fun _ hy ↦ hy.represents) ?_ ?_
  · filter_upwards [ht.eventually hc] with t he
    rw [moments_zero, he]
  · intro k
    exact ((ha k).restrictScalars (𝕜 := ℝ)).comp_of_eq
      (Complex.ofRealCLM.analyticAt 0) (by simp)

/-- Joint analyticity is needed only at positive parameters for the constancy
of the total count on a sufficiently short positive interval. -/
theorem eventually_total (h : ∀ᶠ t : ℝ in 𝓝[>] 0, Regular f c R t) :
    ∃ D : ℕ, ∀ᶠ t : ℝ in 𝓝[>] 0, (roots f c R t).card = D := by
  obtain ⟨ε, hε, he⟩ := (nhdsGT_basis (0 : ℝ)).eventually_iff.mp h
  let U := Complex.ofReal '' Ioo 0 ε
  have hu : IsPreconnected U :=
    (convex_Ioo (0 : ℝ) ε).isPreconnected.image _ Complex.continuous_ofReal.continuousOn
  have hgood : ∀ y ∈ U, Regular f c R y := by
    rintro _ ⟨y, hy, rfl⟩
    exact he hy
  obtain ⟨a, ha⟩ := exists_between hε
  refine ⟨(roots f c R a).card, (nhdsGT_basis (0 : ℝ)).eventually_iff.mpr ⟨ε, hε, ?_⟩⟩
  intro t ht
  exact card_zeroMultiset_eq_of_isPreconnected hu (fun y hy ↦ (hgood y hy).1)
    (fun y hy ↦ (hgood y hy).2) ⟨t, ht, rfl⟩ ⟨a, ha, rfl⟩

/-- Contour moments can be estimated without enumerating the roots. -/
def contour (f : ℂ × ℂ → ℂ) (c : ℂ) (R : ℝ) (x : ℂ) (k : ℕ) : ℂ :=
  (2 * π * I)⁻¹ * ∮ z in C(c, R), z ^ k * (fderiv ℂ f (x, z) (0, 1) / f (x, z))

theorem Regular.moments_eq_contour (h : Regular f c R x) (hR : 0 ≤ R) :
    moments (roots f c R x) = contour f c R x :=
  funext (sum_map_pow_zeroMultiset_eq_circleIntegral_fderiv hR h.1 h.2)

/-- At a singular endpoint only finitely many contour determinants need
expansions, up to the eventual total multiplicity. -/
theorem eventually_count_of_expansions {D : ℕ} (hR : 0 ≤ R)
    (h : ∀ᶠ t : ℝ in 𝓝[>] 0, Regular f c R t)
    (hc : ∀ᶠ t : ℝ in 𝓝[>] 0, (roots f c R t).card = D)
    (he : ∀ k, 1 ≤ k → k ≤ D →
      FlatExpansion.Expansion (fun t ↦ (hankel (contour f c R t) k).det)) :
    ∃ d ≤ D, ∀ᶠ t : ℝ in 𝓝[>] 0, {z | z ∈ ball c R ∧ f (t, z) = 0}.ncard = d := by
  refine eventually_count_constant_of_expansions (s := contour f c R) ?_ ?_ he
  · filter_upwards [h] with t ht
    rw [← ht.moments_eq_contour hR]
    exact ht.represents
  · filter_upwards [h, hc] with t ht hcard
    rw [← ht.moments_eq_contour hR, moments_zero, hcard]

/-- If every positive order has an expansion, no prior count is needed. -/
theorem eventually_counts (hR : 0 ≤ R) (h : ∀ᶠ t : ℝ in 𝓝[>] 0, Regular f c R t)
    (he : ∀ k, 1 ≤ k → FlatExpansion.Expansion (fun t ↦ (hankel (contour f c R t) k).det)) :
    ∃ D d : ℕ, d ≤ D ∧ ∀ᶠ t : ℝ in 𝓝[>] 0,
      (roots f c R t).card = D ∧ {z | z ∈ ball c R ∧ f (t, z) = 0}.ncard = d := by
  obtain ⟨D, hD⟩ := eventually_total h
  obtain ⟨d, hd, hd'⟩ :=
    eventually_count_of_expansions hR h hD (fun k hk _ ↦ he k hk)
  exact ⟨D, d, hd, hD.and hd'⟩

end

end UnivariateML.ContourRootCount

end
