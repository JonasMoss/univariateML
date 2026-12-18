module

public import Asymptotics.Convex.Argmin
public import Asymptotics.Basic.FiniteTests
import Mathlib.Analysis.Normed.Affine.Convex
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Concave likelihoods on random domains from finite-dimensional laws

A fixed countable collection of small simplices and interior test points
works for every open limit domain. Concavity turns convergence at the
feasible tests into uniform convergence on each compact interior set,
including eventual feasibility. A comparison on a small sphere then
localizes the maximum and recovers its height.

## Deviations

The finite dimensional chart can already incorporate linear restrictions.
The sample criterion only needs to be concave on a convex region containing
the chosen fit with high probability. Getting a global fit into this region
(e.g. by ordinary consistency) is an input. The limit maximum must be
unique and interior. No tightness of the rescaled fit is assumed.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory FiniteDimensional
namespace Asymptotics.RandomDomain

variable {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E] [FiniteDimensional ℝ E]

/-- A countable collection of tests surrounding every point at arbitrarily
fine scales. Both a nearby point and its reflection are in the hull. -/
def Surrounds (p : ℕ → E) : Prop :=
  ∀ x : E, ∀ U ∈ 𝓝 x, ∃ (a : E) (T : Set E) (V : Set E),
    T.Finite ∧ a ∈ T ∧ T ⊆ range p ∩ U ∧ V ∈ 𝓝 x ∧
    ∀ y ∈ V, y ∈ convexHull ℝ T ∧ a + a - y ∈ convexHull ℝ T

theorem exists_surrounds (E : Type*) [NormedAddCommGroup E] [NormedSpace ℝ E]
    [FiniteDimensional ℝ E] : ∃ p : ℕ → E, Surrounds p := by
  classical
  let r (k : ℕ) := 1 / ((k : ℝ) + 1)
  have small (k : ℕ) (a : E) : ∃ (T : Set E) (s : ℝ), T.Finite ∧ a ∈ T ∧
      T ⊆ Metric.ball a (r k) ∧ 0 < s ∧ Metric.ball a s ⊆ convexHull ℝ T := by
    have ha : 0 < r k := by unfold r; positivity
    obtain ⟨b, hb, hs⟩ := exists_mem_interior_convexHull_affineBasis (Metric.ball_mem_nhds a ha)
    obtain ⟨s, hpos, ht⟩ := Metric.mem_nhds_iff.mp (mem_interior_iff_mem_nhds.mp hb)
    exact ⟨insert a (range b), s, (finite_range b).insert _, mem_insert _ _,
      insert_subset (Metric.mem_ball_self ha) ((subset_convexHull ℝ _).trans hs),
      hpos, ht.trans (convexHull_mono (subset_insert _ _))⟩
  choose T s hfin hmem hsub hpos hball using small
  choose S _ hcov using fun k : ℕ ↦ (isCompact_closedBall (0 : E) (k : ℝ)).elim_nhds_subcover
    (fun a ↦ Metric.ball a (s k a)) (fun a _ ↦ Metric.ball_mem_nhds a (hpos k a))
  let A := insert (0 : E) (⋃ k, ⋃ a ∈ S k, T k a)
  have hA : A.Countable := (countable_iUnion fun k ↦ (S k).countable_toSet.biUnion
    (fun a _ ↦ (hfin k a).countable)).insert _
  obtain ⟨p, hp⟩ := hA.exists_eq_range ⟨0, mem_insert _ _⟩
  refine ⟨p, ?_⟩
  intro x U hU
  obtain ⟨δ, hδ, hux⟩ := Metric.mem_nhds_iff.mp hU
  obtain ⟨k,hk,hr⟩ := ((tendsto_natCast_atTop_atTop (R := ℝ)).eventually
    (eventually_ge_atTop (dist x 0)) |>.and
    (tendsto_one_div_add_atTop_nhds_zero_nat (𝕜 := ℝ) |>.eventually
      (gt_mem_nhds (half_pos hδ)))).exists
  obtain ⟨a, ha, hx⟩ := mem_iUnion₂.mp (hcov k (Metric.mem_closedBall.mpr hk))
  refine ⟨a, T k a, Metric.ball a (s k a), hfin k a, hmem k a, ?_,
    Metric.isOpen_ball.mem_nhds hx, ?_⟩
  · intro z hz
    rw [← hp]
    have hx' := (convexHull_min (hsub k a) (convex_ball a (r k))) (hball k a hx)
    have hx'' := Metric.mem_ball.mp hx'
    have hz' := Metric.mem_ball.mp (hsub k a hz)
    change r k < δ / 2 at hr
    exact ⟨mem_insert_of_mem _ (mem_iUnion.mpr ⟨k, mem_iUnion₂.mpr ⟨a, ha, hz⟩⟩),
      hux (Metric.mem_ball.mpr (by linarith [dist_triangle z a x, dist_comm a x]))⟩
  intro y hy
  refine ⟨hball k a hy, hball k a ?_⟩
  rw [Metric.mem_ball, dist_eq_norm, show a + a - y - a = a - y by abel,
    ← dist_eq_norm, dist_comm]
  exact hy

omit [FiniteDimensional ℝ E] in
/-- Uniform convergence, with feasibility, on every compact interior
window. Values of the criteria outside their own domains are irrelevant. -/
theorem uniform {p : ℕ → E} (hp : Surrounds p) {D : ℕ → Set E} {S : Set E}
    {f : ℕ → E → ℝ} {F : E → ℝ} (hc : ∀ n, ConcaveOn ℝ (D n) (f n))
    (ho : IsOpen S) (hf : ContinuousOn F S)
    (ht : ∀ i, p i ∈ S → (∀ᶠ n in atTop, p i ∈ D n) ∧
      Tendsto (fun n ↦ f n (p i)) atTop (𝓝 (F (p i))))
    {K : Set E} (hk : IsCompact K) (hs : K ⊆ S) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ n in atTop, ∀ x ∈ K, x ∈ D n ∧ |f n x - F x| < ε := by
  classical
  have loc (x : E) (hx : x ∈ K) : ∃ V ∈ 𝓝 x,
      ∀ᶠ n in atTop, ∀ y ∈ V, y ∈ D n ∧ |f n y - F y| < ε := by
    let U := S ∩ {z | |F z - F x| < ε / 8}
    have hU : U ∈ 𝓝 x := by
      have h := (hf x (hs hx)).continuousAt (ho.mem_nhds (hs hx))
      exact inter_mem (ho.mem_nhds (hs hx)) (by
        change ∀ᶠ z in 𝓝 x, |F z - F x| < ε / 8
        simpa only [Real.dist_eq] using Metric.tendsto_nhds.mp h (ε / 8) (by positivity))
    obtain ⟨a,T,V,hfin,ha,hT,hV,hh⟩ := hp x U hU
    refine ⟨V ∩ U, inter_mem hV hU, ?_⟩
    have test : ∀ᶠ n in atTop, ∀ z ∈ T, z ∈ D n ∧ |f n z - F x| < ε / 4 := by
      apply (eventually_all_finite hfin).mpr
      intro z hz
      obtain ⟨⟨i, rfl⟩, hz'⟩ := hT hz
      obtain ⟨hm, hv⟩ := ht i hz'.1
      filter_upwards [hm, Metric.tendsto_nhds.mp hv (ε / 8) (by positivity)] with n hn h
      rw [Real.dist_eq] at h
      have hu := abs_lt.mp (show |F (p i) - F x| < ε / 8 from hz'.2)
      exact ⟨hn, abs_lt.mpr (by constructor <;> linarith [abs_lt.mp h])⟩
    filter_upwards [test] with n hn y hy
    have low : convexHull ℝ T ⊆ {z ∈ D n | F x - ε / 4 ≤ f n z} := by
      apply convexHull_min _ ((hc n).convex_ge _)
      exact fun z hz ↦ ⟨(hn z hz).1, by linarith [(abs_lt.mp (hn z hz).2).1]⟩
    obtain ⟨h1,h2⟩ := hh y hy.1
    have h := (hc n).2 (low h1).1 (low h2).1 (show (0:ℝ) ≤ 1/2 by norm_num)
      (show (0:ℝ) ≤ 1/2 by norm_num) (show (1:ℝ)/2 + 1/2 = 1 by norm_num)
    rw [show (1/2:ℝ) • y + (1/2:ℝ) • (a+a-y) = a by module, smul_eq_mul, smul_eq_mul] at h
    have hy' := abs_lt.mp (show |F y - F x| < ε/8 from hy.2.2)
    exact ⟨(low h1).1, abs_lt.mpr ⟨by linarith [(low h1).2],
      by linarith [(low h2).2, (abs_lt.mp (hn a ha).2).2]⟩⟩
  choose V hV ht' using loc
  let W (x : E) := if h : x ∈ K then V x h else ∅
  obtain ⟨s, hsk, hcov⟩ := hk.elim_nhds_subcover W (fun x hx ↦ by simpa [W,hx] using hV x hx)
  have hgood := (eventually_all_finset s).mpr fun x hx ↦
    (show ∀ᶠ n in atTop, ∀ y ∈ W x, y ∈ D n ∧ |f n y - F y| < ε by
      simpa [W,hsk x hx] using ht' x (hsk x hx))
  filter_upwards [hgood] with n hn y hy
  obtain ⟨x,hx,hy'⟩ := mem_iUnion₂.mp (hcov hy)
  exact hn x hx y hy'


/-- Localization and convergence of the optimized log likelihood. -/
theorem maximize {p : ℕ → E} (hp : Surrounds p) {D : ℕ → Set E} {S : Set E}
    {f : ℕ → E → ℝ} {F : E → ℝ} (hc : ∀ n, ConcaveOn ℝ (D n) (f n))
    (ho : IsOpen S) (hf : ContinuousOn F S)
    (ht : ∀ i, p i ∈ S → (∀ᶠ n in atTop, p i ∈ D n) ∧
      Tendsto (fun n ↦ f n (p i)) atTop (𝓝 (F (p i))))
    {a : ℕ → E} {b : E} (ha : ∀ n, a n ∈ D n ∧ IsMaxOn (f n) (D n) (a n))
    (hb : b ∈ S) (hu : ∀ x ∈ S, x ≠ b → F x < F b) :
    Tendsto (fun n ↦ (a n, f n (a n))) atTop (𝓝 (b, F b)) := by
  obtain ⟨R,hR,hsub⟩ := Metric.nhds_basis_closedBall.mem_iff.mp (ho.mem_nhds hb)
  have hmax : Tendsto a atTop (𝓝 b) := by
    apply Metric.tendsto_nhds.mpr
    intro ε he
    let r := min R ε
    have hr : 0 < r := lt_min hR he
    have hs : Metric.sphere b r ⊆ S :=
      Metric.sphere_subset_closedBall.trans ((Metric.closedBall_subset_closedBall
        (min_le_left R ε)).trans hsub)
    suffices ∀ᶠ n in atTop, dist (a n) b < r from
      this.mono fun n hn ↦ hn.trans_le (min_le_right _ _)
    have hb' : b ∈ Metric.closedBall b R := Metric.mem_closedBall_self hR.le
    have gap : ∃ δ > 0, ∀ x ∈ Metric.sphere b r, F x ≤ F b - δ := by
      by_cases h : (Metric.sphere b r).Nonempty
      · obtain ⟨x,hx,hm⟩ := (isCompact_sphere b r).exists_isMaxOn h (hf.mono hs)
        have hne : x ≠ b := by
          rintro rfl
          exact hr.ne (by simpa using Metric.mem_sphere.mp hx)
        exact ⟨F b - F x, sub_pos.mpr (hu x (hs hx) hne), fun y hy ↦ by
          rw [sub_sub_cancel]; exact hm hy⟩
      exact ⟨1, one_pos, fun x hx ↦ (h ⟨x,hx⟩).elim⟩
    obtain ⟨δ,hδ,hgap⟩ := gap
    filter_upwards [uniform hp hc ho hf ht (isCompact_closedBall _ _) hsub
      (show 0 < δ / 3 by positivity)] with n hn
    have hm : IsMinOn (-(f n)) (D n) (a n) := fun _ hx ↦ neg_le_neg ((ha n).2 hx)
    apply dist_lt_of_min_on_of_sphere_lt (hc n).neg (hn b hb').1 (ha n).1 hm hr
    intro x hx _
    have h1 := abs_lt.mp (hn b hb').2
    have h2 := abs_lt.mp (hn x (Metric.closedBall_subset_closedBall
      (min_le_left R ε) (Metric.sphere_subset_closedBall hx))).2
    simp only [Pi.neg_apply]
    linarith [hgap x hx]
  have hval := ((hf b hb).continuousAt (ho.mem_nhds hb)).tendsto.comp hmax
  refine hmax.prodMk_nhds (Metric.tendsto_nhds.mpr ?_)
  intro ε he
  filter_upwards [hmax.eventually (Metric.closedBall_mem_nhds b hR),
    uniform hp hc ho hf ht (isCompact_closedBall _ _) hsub (half_pos he),
    Metric.tendsto_nhds.mp hval _ (half_pos he)] with n hn hu' hv
  have h1 := (hu' (a n) hn).2
  change dist (F (a n)) (F b) < ε / 2 at hv
  rw [← Real.dist_eq] at h1
  exact (dist_triangle _ (F (a n)) _).trans_lt (by linarith)

open scoped Classical in
/-- The likelihood ratio is encoded by zero off the feasible set. -/
noncomputable def ratio (D : Set E) (f : E → ℝ) (x : E) : ℝ :=
  if x ∈ D then Real.exp (f x) else 0

/-- Joint weak convergence of the maximizer and optimized log likelihood
from finite-dimensional likelihood-ratio laws alone, given concavity on
a region containing the selected maximum with high probability. -/
theorem law [MeasurableSpace E] [BorelSpace E]
    {Ω Ξ : Type*} [MeasurableSpace Ω] [MeasurableSpace Ξ]
    {P : Measure Ω} {Q : Measure Ξ} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
    {D : ℕ → Ω → Set E} {S : Ξ → Set E} {f : ℕ → Ω → E → ℝ} {F : Ξ → E → ℝ}
    {a : ℕ → Ω → E} {b : Ξ → E}
    (hfinite : ∀ (m : ℕ) (t : Fin m → E), TendstoInDistribution
      (fun n ω i ↦ ratio (D n ω) (f n ω) (t i)) atTop
      (fun z i ↦ ratio (S z) (F z) (t i)) (fun _ ↦ P) Q)
    (ha : ∀ n, AEMeasurable (fun ω ↦ (a n ω, f n ω (a n ω))) P)
    (hb : AEMeasurable (fun z ↦ (b z, F z (b z))) Q)
    (hs : Tendsto (fun n ↦ P {ω | ¬ (ConcaveOn ℝ (D n ω) (f n ω) ∧
      a n ω ∈ D n ω ∧ IsMaxOn (f n ω) (D n ω) (a n ω))}) atTop (𝓝 0))
    (hl : ∀ᵐ z ∂Q, IsOpen (S z) ∧ ContinuousOn (F z) (S z) ∧ b z ∈ S z ∧
      ∀ x ∈ S z, x ≠ b z → F z x < F z (b z)) :
    TendstoInDistribution (fun n ω ↦ (a n ω, f n ω (a n ω))) atTop
      (fun z ↦ (b z, F z (b z))) (fun _ ↦ P) Q := by
  classical
  obtain ⟨p,hp⟩ := exists_surrounds E
  refine limit_of_finite_tests
    (X := fun n ω i ↦ ratio (D n ω) (f n ω) (p i))
    (Z := fun z i ↦ ratio (S z) (F z) (p i))
    (fun m ↦ hfinite m fun i ↦ p i) ha hb hs ?_
  filter_upwards [hl] with z hz u ω _ hg hv
  refine maximize hp (D := fun n ↦ D (u n) (ω n)) (f := fun n ↦ f (u n) (ω n))
    (a := fun n ↦ a (u n) (ω n)) (fun n ↦ (hg n).1) hz.1 hz.2.1 ?_
    (fun n ↦ (hg n).2) hz.2.2.1 hz.2.2.2
  intro i hi
  have h := hv i
  rw [ratio, ite_eq_left hi] at h
  have hmem : ∀ᶠ n in atTop, p i ∈ D (u n) (ω n) := by
    filter_upwards [h.eventually (lt_mem_nhds (Real.exp_pos _))] with n hn
    by_contra hn'
    simp [ratio, hn'] at hn
  refine ⟨hmem, ?_⟩
  have ht := (Real.continuousAt_log (Real.exp_pos _).ne').tendsto.comp h
  rw [Real.log_exp] at ht
  exact ht.congr' (hmem.mono fun n hn ↦ by simp [ratio, hn])

end Asymptotics.RandomDomain
