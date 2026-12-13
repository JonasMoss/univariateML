module

public import UnivariateML.Generic.RootPersistence
public import UnivariateML.Generic.PlanarCover
import Mathlib.Analysis.Calculus.FDeriv.Star
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Finite real covers from the sector dichotomy

Reality on the real slice gives conjugation symmetry throughout each
disc by the identity principle. A fixed transverse slice then meets all
connected components, even in the presence of multiple roots.
-/

@[expose] public section

namespace UnivariateML.PlanarCover
open Set Metric Topology Filter ContourRootCount SectorSeries

variable {c R ε : ℝ} {F : ℂ × ℂ → ℂ} {f : ℝ × ℝ → ℝ} {d : ℕ}

private lemma cast_mem {y : ℝ} :
    (y : ℂ) ∈ ball (c : ℂ) R ↔ y ∈ ball c R := by
  rw [mem_ball, Complex.isometry_ofReal.dist_eq, mem_ball]

private lemma reflection {g : ℂ → ℂ} (hR : 0 < R)
    (hg : AnalyticOnNhd ℂ g (ball (c : ℂ) R))
    (hr : ∀ y ∈ ball c R, star (g y) = g y) :
    ∀ z ∈ ball (c : ℂ) R, g z = 0 → g (star z) = 0 := by
  have ha : DifferentiableOn ℂ (star ∘ g ∘ star) (ball (c : ℂ) R) := by
    intro z hz
    have hz' : star z ∈ ball (c : ℂ) R := by
      rwa [mem_ball, Complex.star_def, Complex.dist_conj_comm, Complex.conj_ofReal, ← mem_ball]
    have h := (hg _ hz').differentiableAt.star_star
    rw [star_star] at h
    exact h.differentiableWithinAt
  have he : ∃ᶠ z in 𝓝[≠] (c : ℂ), (star ∘ g ∘ star) z = g z := by
    intro h
    have ht : Tendsto (fun y : ℝ ↦ (y : ℂ)) (𝓝[≠] c) (𝓝[≠] (c : ℂ)) :=
      Complex.continuous_ofReal.continuousWithinAt.tendsto_nhdsWithin
        (fun _ hy ↦ fun he ↦ hy (Complex.ofReal_injective he))
    have hb : ∀ᶠ y in 𝓝[≠] c, y ∈ ball c R :=
      mem_nhdsWithin_of_mem_nhds (ball_mem_nhds c hR)
    obtain ⟨y, hy, hy'⟩ := ((ht.eventually h).and hb).exists
    apply hy
    simpa only [Function.comp_apply, Complex.star_def, Complex.conj_ofReal] using hr y hy'
  have heq := (ha.analyticOnNhd isOpen_ball).eqOn_of_preconnected_of_frequently_eq
    hg (convex_ball _ _).isPreconnected (mem_ball_self hR) he
  intro z hz h
  exact star_eq_zero.mp ((heq hz).trans h)

private theorem regular_cover (hR : 0 < R) (hε : 0 < ε)
    (h : ∀ t ∈ Ioo 0 ε, Regular F c R t ∧
      {z : ℂ | z ∈ ball (c : ℂ) R ∧ F (t, z) = 0}.ncard = d)
    (hr : ∀ t ∈ Ioo 0 ε, ∀ y ∈ ball c R, F (t, y) = (f (t, y) : ℂ)) :
    Covered {z : ℝ × ℝ | z.1 ∈ Ioo 0 ε ∧ z.2 ∈ ball c R ∧ f z = 0} := by
  classical
  have he (t) (ht : t ∈ Ioo 0 ε) (y) (hy : y ∈ ball c R) :
      F (t, y) = 0 ↔ f (t, y) = 0 := by rw [hr t ht y hy, Complex.ofReal_eq_zero]
  have hs (t) (ht : t ∈ Ioo 0 ε) : ∀ z ∈ ball (c : ℂ) R, F (t, z) = 0 → F (t, star z) = 0 :=
    reflection (g := fun z ↦ F (t, z)) hR
      (fun z hz ↦ ((h t ht).1.1 z (ball_subset_closedBall hz)).curry_right)
      (fun y hy ↦ by rw [hr t ht y hy, Complex.star_def, Complex.conj_ofReal])
  obtain ⟨t, ht⟩ := exists_between hε
  refine of_sections isOpen_Ioo isPreconnected_Ioo (isCompact_closedBall c R)
    (fun _ hz ↦ ⟨hz.1, ball_subset_closedBall hz.2.1⟩) ?_ ?_ (t := t) ht ?_
  · rintro ⟨u, y⟩ ⟨hcl, hu, hy⟩
    have hy' : (y : ℂ) ∈ closedBall (c : ℂ) R := by
      rw [mem_closedBall, Complex.isometry_ofReal.dist_eq]
      exact mem_closedBall.mp hy
    have hzero : F (u, y) = 0 := by
      by_contra hn
      have hc : ContinuousAt (fun z : ℝ × ℝ ↦ F (z.1, z.2)) (u, y) :=
        ((h u hu).1.1 y hy').continuousAt.comp (x := (u, y))
          (f := fun z : ℝ × ℝ ↦ ((z.1 : ℂ), (z.2 : ℂ))) (by fun_prop)
      obtain ⟨p, hp, hp'⟩ := ((hc.eventually_ne hn).and_frequently
        (mem_closure_iff_frequently.mp hcl)).exists
      exact hp ((he _ hp'.1 _ hp'.2.1).mpr hp'.2.2)
    have hyb : y ∈ ball c R := by
      apply cast_mem.mp
      exact (mem_closedBall.mp hy').lt_of_ne
        (fun h' ↦ (h u hu).1.2 _ (mem_sphere.mpr h') hzero)
    exact ⟨hu, hyb, (he _ hu _ hyb).mp hzero⟩
  · rintro ⟨u, y⟩ ⟨hu, hy, hy'⟩
    obtain ⟨g, hg, U, hU, hg', hg''⟩ := RootPersistence.section_through hR h hs hu
      (cast_mem.mpr hy) ((he _ hu _ hy).mpr hy')
    refine ⟨g, hg, U, hU, hg', fun v hv ↦ ?_⟩
    obtain ⟨hb, hv'⟩ := hg'' v hv
    exact ⟨hv.1, cast_mem.mp hb, (he _ hv.1 _ (cast_mem.mp hb)).mp hv'⟩
  · refine ((roots F c R t).toFinset.finite_toSet.image Complex.re).subset ?_
    intro y hy
    exact ⟨y, Multiset.mem_toFinset.mpr ((h t ht).1.mem_roots_iff.mpr
      ⟨cast_mem.mpr hy.2.1, (he _ ht _ hy.2.1).mpr hy.2.2⟩), Complex.ofReal_re _⟩

/-- Small positive half-boxes of the real zero set have finite connected
covers. The radius is chosen first, then the width can decrease arbitrarily. -/
theorem sector {r : ℕ} (hr : 0 < r) (h : Germ r (3 / (2 * (r : ℝ))) c F)
    (hf : ∀ᶠ z : ℝ × ℝ in 𝓝 (0, c), 0 < z.1 → F (z.1, z.2) = (f z : ℂ)) :
    ∀ᶠ R : ℝ in 𝓝[>] 0, ∀ᶠ ε : ℝ in 𝓝[>] 0,
      Covered {z : ℝ × ℝ | z.1 ∈ Ioo 0 ε ∧ z.2 ∈ ball c R ∧ f z = 0} := by
  have hr' : (1 : ℝ) ≤ r := by exact_mod_cast hr
  have hd := h.dichotomy hr (by positivity)
    (by rw [div_le_iff₀ (by positivity)]; linarith)
    (by rw [div_mul_eq_mul_div, lt_div_iff₀ (by positivity)]; linarith)
  obtain ⟨δ, hδ, hbox⟩ := Metric.mem_nhds_iff.mp hf
  have agree {t y : ℝ} (ht : t ∈ Ioo 0 δ) (hy : y ∈ ball c δ) :
      F (t, y) = (f (t, y) : ℂ) := by
    refine @hbox (t, y) ?_ ht.1
    rw [mem_ball, Prod.dist_eq, max_lt_iff, Real.dist_eq, sub_zero, abs_of_pos ht.1]
    exact ⟨ht.2, hy⟩
  rcases hd with ⟨ρ, hρ, hflat⟩ | hst
  · obtain ⟨b, hb, hb'⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp hflat
    filter_upwards [Ioo_mem_nhdsGT (lt_min hδ hρ)] with R hR
    filter_upwards [Ioo_mem_nhdsGT (lt_min hδ hb)] with ε hε
    have hzero (t y : ℝ) (ht : t ∈ Ioo 0 ε) (hy : y ∈ ball c R) : f (t, y) = 0 := by
      have ha := agree ⟨ht.1, ht.2.trans (lt_min_iff.mp hε.2).1⟩
        (ball_subset_ball (lt_min_iff.mp hR.2).1.le hy)
      exact Complex.ofReal_eq_zero.mp (ha.symm.trans
        (hb' ⟨ht.1, ht.2.trans (lt_min_iff.mp hε.2).2⟩ _
          (ball_subset_ball (lt_min_iff.mp hR.2).2.le (cast_mem.mpr hy))))
    have heq : {z : ℝ × ℝ | z.1 ∈ Ioo 0 ε ∧ z.2 ∈ ball c R ∧ f z = 0} =
        Ioo (0 : ℝ) ε ×ˢ ball c R :=
      Set.ext fun z ↦ ⟨fun hz ↦ ⟨hz.1, hz.2.1⟩, fun hz ↦ ⟨hz.1, hz.2, hzero _ _ hz.1 hz.2⟩⟩
    rw [heq]
    exact Covered.of_preconnected (isPreconnected_Ioo.prod (convex_ball _ _).isPreconnected)
  · filter_upwards [hst, Ioo_mem_nhdsGT hδ] with R hR hR'
    obtain ⟨d, hd'⟩ := hR
    obtain ⟨b, hb, hb'⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp hd'
    filter_upwards [Ioo_mem_nhdsGT (lt_min hδ hb)] with ε hε
    exact regular_cover (d := d) (F := F) hR'.1 hε.1
      (fun _ ht ↦ hb' ⟨ht.1, ht.2.trans (lt_min_iff.mp hε.2).2⟩)
      (fun _ ht _ hy ↦ agree ⟨ht.1, ht.2.trans (lt_min_iff.mp hε.2).1⟩
        (ball_subset_ball hR'.2.le hy))

end UnivariateML.PlanarCover
