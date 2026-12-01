module

public import Mathlib.Analysis.Convex.Continuous
public import Mathlib.MeasureTheory.Function.ConvergenceInMeasure
import Mathlib.Analysis.Normed.Affine.Convex

set_option linter.style.header false

/-! # Uniform convergence of random convex criteria on compact subsets

The bad event is written with a point witness and measured directly. This
avoids imposing separate measurability hypotheses for a supremum.
-/

public section

open Set Filter Topology MeasureTheory FiniteDimensional
open scoped ENNReal

namespace Asymptotics

variable {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E] [FiniteDimensional ℝ E]

private theorem local_test {D : Set E} (hD : IsOpen D) {f : E → ℝ}
    (hf : ConvexOn ℝ D f) {x : E} (hx : x ∈ D) {ε : ℝ} (hε : 0 < ε) :
    ∃ (V : Set E) (T : Set E), V ∈ 𝓝 x ∧ T.Finite ∧ T ⊆ D ∧
      ∀ {G : Set E} {g : E → ℝ}, ConvexOn ℝ G g → T ⊆ G →
      (∀ z ∈ T, |g z - f z| < ε / 8) →
      ∀ y ∈ V, |g y - f y| < ε := by
  have hsmall : {z | |f z - f x| < ε / 8} ∩ D ∈ 𝓝 x := by
    have hc := (hf.continuousOn hD x hx).continuousAt (hD.mem_nhds hx)
    have ht : ∀ᶠ z in 𝓝 x, |f z - f x| < ε / 8 :=
      by
        have hh : ContinuousAt (fun z ↦ |f z - f x|) x :=
          (hc.sub (continuousAt_const (y := f x))).abs
        refine hh.eventually (p := fun u : ℝ ↦ u < ε / 8) ?_
        simpa only [sub_self, abs_zero] using
          (show ∀ᶠ u : ℝ in 𝓝 0, u < ε / 8 from Iio_mem_nhds (by positivity))
    exact inter_mem ht (hD.mem_nhds hx)
  obtain ⟨b, hb, hsub⟩ := exists_mem_interior_convexHull_affineBasis hsmall
  have vertices : range b ⊆ {z | |f z - f x| < ε / 8} ∩ D :=
    (subset_convexHull ℝ _).trans hsub
  obtain ⟨r, hr, hball⟩ := Metric.mem_nhds_iff.mp (isOpen_interior.mem_nhds hb)
  refine ⟨Metric.ball x r, insert x (range b), Metric.ball_mem_nhds _ hr,
    (finite_range b).insert _, insert_subset hx (vertices.trans inter_subset_right), ?_⟩
  intro G g hg hTG ht y hy
  have hupper : convexHull ℝ (range b) ⊆ {z ∈ G | g z ≤ f x + ε / 4} := by
    apply convexHull_min _ (hg.convex_le _)
    intro z hz
    have hm : z ∈ insert x (range b) := mem_insert_of_mem _ hz
    have h₁ := (abs_lt.mp (ht z hm)).2
    have h₂ := (abs_lt.mp (show |f z - f x| < ε / 8 from (vertices hz).1)).2
    exact ⟨hTG hm, by linarith⟩
  let y' := x + x - y
  have hy' : y' ∈ Metric.ball x r := by
    rw [Metric.mem_ball, dist_eq_norm]
    have he : y' - x = x - y := by dsimp [y']; abel
    rw [he, ← dist_eq_norm, dist_comm]
    exact hy
  have hyG := hupper (interior_subset (hball hy))
  have hy'G := hupper (interior_subset (hball hy'))
  have hm := hg.2 hyG.1 hy'G.1 (show (0 : ℝ) ≤ 1 / 2 by norm_num)
    (show (0 : ℝ) ≤ 1 / 2 by norm_num) (show (1 : ℝ) / 2 + 1 / 2 = 1 by norm_num)
  have hmid : (1 / 2 : ℝ) • y + (1 / 2 : ℝ) • y' = x := by
    dsimp [y']
    module
  rw [hmid, smul_eq_mul, smul_eq_mul] at hm
  have hxg := (abs_lt.mp (ht x (mem_insert _ _))).1
  have hyf := abs_lt.mp (show |f y - f x| < ε / 8 from (hsub (interior_subset (hball hy))).1)
  exact abs_lt.mpr ⟨by linarith [hy'G.2], by linarith [hyG.2]⟩

/-- Hjort–Pollard Lemma 1. The convex domains may vary with sample size,
provided each point of the open limit domain eventually belongs to them. -/
theorem convex_uniform_in_probability {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {D : Set E} (hD : IsOpen D) {Dₙ : ℕ → Set E}
    (hdom : ∀ x ∈ D, ∀ᶠ n in atTop, x ∈ Dₙ n)
    {A : ℕ → Ω → E → ℝ} {f : E → ℝ} (hf : ConvexOn ℝ D f)
    (hA : ∀ n ω, ConvexOn ℝ (Dₙ n) (A n ω))
    (hpoint : ∀ x ∈ D, TendstoInMeasure P (fun n ω ↦ A n ω x) atTop (fun _ ↦ f x))
    {K : Set E} (hK : IsCompact K) (hKD : K ⊆ D) {ε : ℝ} (hε : 0 < ε) :
    Tendsto (fun n ↦ P {ω | ∃ x ∈ K, ε ≤ |A n ω x - f x|}) atTop (𝓝 0) := by
  classical
  choose V T hV hfin hTD hlocal using fun x : D ↦ local_test hD hf x.property hε
  let U (x : E) : Set E := if h : x ∈ D then V ⟨x, h⟩ else ∅
  obtain ⟨s, hsK, hs⟩ := hK.elim_nhds_subcover U (fun x hx ↦ by
    simpa [U, hKD hx] using hV ⟨x, hKD hx⟩)
  let F := s.attach.biUnion fun x ↦
    (hfin ⟨x, hKD (hsK x x.property)⟩).toFinset
  have hFD (x : E) (hx : x ∈ F) : x ∈ D := by
    obtain ⟨y, _, hy⟩ := Finset.mem_biUnion.mp hx
    exact hTD ⟨y, hKD (hsK y y.property)⟩ ((hfin _).mem_toFinset.mp hy)
  have hmem : ∀ᶠ n in atTop, ∀ x ∈ F, x ∈ Dₙ n :=
    (Filter.eventually_all_finset F).2 fun x hx ↦ hdom x (hFD x hx)
  let B (n : ℕ) (x : E) : Set Ω := {ω | ε / 8 ≤ |A n ω x - f x|}
  have hsum : Tendsto (fun n ↦ ∑ x ∈ F, P (B n x)) atTop (𝓝 0) := by
    have hxlim (x : E) (hx : x ∈ F) : Tendsto (fun n ↦ P (B n x)) atTop (𝓝 (0 : ℝ≥0∞)) := by
      simpa [B, Real.norm_eq_abs] using
        (tendstoInMeasure_iff_norm.mp (hpoint x (hFD x hx))) (ε / 8) (by positivity)
    have hs0 : (∑ x ∈ F, (0 : ℝ≥0∞)) = 0 := Finset.sum_const_zero
    rw [← hs0]
    exact tendsto_finsetSum F hxlim
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hsum
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [hmem] with n hn
  refine (measure_mono (t := ⋃ x ∈ F, B n x) ?_).trans (measure_biUnion_finset_le _ _)
  intro ω hω
  by_contra hout
  obtain ⟨y, hy, hybad⟩ := hω
  obtain ⟨x, hxs, hxy⟩ := mem_iUnion₂.mp (hs hy)
  have hxD := hKD (hsK x hxs)
  have hTF : T ⟨x, hxD⟩ ⊆ ↑F := fun z hz ↦ Finset.mem_biUnion.mpr
    ⟨⟨x, hxs⟩, Finset.mem_attach _ _, (hfin _).mem_toFinset.mpr hz⟩
  exact (not_lt_of_ge hybad) (hlocal ⟨x, hxD⟩ (hA n ω)
    (fun z hz ↦ hn z (hTF hz))
    (fun z hz ↦ lt_of_not_ge (fun h ↦ hout (mem_iUnion₂.mpr ⟨z, hTF hz, h⟩)))
    y (by simpa [U, hxD] using hxy))

end Asymptotics

end
