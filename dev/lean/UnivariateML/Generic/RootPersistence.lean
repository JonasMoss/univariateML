module

public import UnivariateML.Generic.SectorLeading
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Real root sections under a stable distinct complex count

Each distinct root persists in its own small disc by constancy of the
total multiplicity there. Equality of the global distinct counts leaves
exactly one distinct root in each such disc. Conjugation fixes the one
in a disc centered at a real root. The moments give a continuous local
section even when the root has higher multiplicity.

## Deviations

This is a local statement on a parameter set. It assumes a regular
counting disc, constant distinct root count and conjugation symmetry.
-/

@[expose] public section

namespace UnivariateML.RootPersistence

open Set Metric Filter Topology ContourRootCount

noncomputable section

variable {f : ℂ × ℂ → ℂ} {c x : ℂ} {R : ℝ}

private def zeros (f : ℂ × ℂ → ℂ) (c : ℂ) (R : ℝ) (x : ℂ) : Set ℂ :=
  {z | z ∈ ball c R ∧ f (x, z) = 0}

private lemma finite_zeros (h : Regular f c R x) : (zeros f c R x).Finite := by
  classical
  apply (roots f c R x).toFinset.finite_toSet.subset
  intro z hz
  exact Multiset.mem_toFinset.mpr (h.mem_roots_iff.mpr hz)

private lemma discs (h : Regular f c R x) :
    ∃ r : ℝ, 0 < r ∧
      (∀ z ∈ zeros f c R x, closedBall z r ⊆ ball c R ∧ Regular f z r x) ∧
      ∀ z ∈ zeros f c R x, ∀ w ∈ zeros f c R x, z ≠ w → r + r < dist z w := by
  have hf := finite_zeros h
  have h₁ : ∀ᶠ r : ℝ in 𝓝[>] 0, ∀ z ∈ zeros f c R x, r < R - dist z c := by
    apply hf.eventually_all.mpr
    intro z hz
    exact (gt_mem_nhds (sub_pos.mpr (mem_ball.mp hz.1))).filter_mono nhdsWithin_le_nhds
  have h₂ : ∀ᶠ r : ℝ in 𝓝[>] 0, ∀ z ∈ zeros f c R x,
      ∀ w ∈ zeros f c R x, z ≠ w → r + r < dist z w := by
    apply hf.eventually_all.mpr
    intro z _
    apply hf.eventually_all.mpr
    intro w _
    by_cases he : z = w
    · exact Eventually.of_forall fun _ hne ↦ (hne he).elim
    filter_upwards [(gt_mem_nhds (half_pos (dist_pos.mpr he))).filter_mono
      (nhdsWithin_le_nhds : 𝓝[>] (0 : ℝ) ≤ 𝓝 0)] with r hr
    intro _
    change r < dist z w / 2 at hr
    linarith
  have hpos : ∀ᶠ r : ℝ in 𝓝[>] 0, 0 < r := self_mem_nhdsWithin
  obtain ⟨r, hr, hu, hsep⟩ := (hpos.and (h₁.and h₂)).exists
  refine ⟨r, hr, ?_, hsep⟩
  intro z hz
  have hsub := closedBall_subset_ball' (lt_sub_iff_add_lt.mp (hu z hz))
  refine ⟨hsub, fun w hw ↦ h.1 w (ball_subset_closedBall (hsub hw)), ?_⟩
  intro w hw hzero
  have hd := mem_sphere.mp hw
  have hne : w ≠ z := dist_pos.mp (hd.symm ▸ hr : 0 < dist w z)
  have hw' : w ∈ zeros f c R x := ⟨hsub (sphere_subset_closedBall hw), hzero⟩
  linarith [hsep w hw' z hz hne]

private lemma unique_per_disc {r : ℝ} {t : ℂ} (ht : Regular f c R t)
    (he : (zeros f c R t).ncard = (zeros f c R x).ncard)
    (hb : ∀ z ∈ zeros f c R x, closedBall z r ⊆ ball c R ∧ Regular f z r x)
    (hsep : ∀ z ∈ zeros f c R x, ∀ w ∈ zeros f c R x, z ≠ w → r + r < dist z w)
    (hp : ∀ z ∈ zeros f c R x, ∃ u ∈ ball z r, f (t, u) = 0)
    (y : ℂ) (hy : y ∈ zeros f c R x) : (zeros f y r t).Subsingleton := by
  classical
  have hdis (z) (hz : z ∈ zeros f c R x) (w) (hw : w ∈ zeros f c R x)
      (u : ℂ) (huz : u ∈ ball z r) (huw : u ∈ ball w r) : z = w := by
    by_contra hne
    linarith [hsep z hz w hw hne, dist_triangle_left z w u, mem_ball.mp huz, mem_ball.mp huw]
  choose! v hv hfv using hp
  have hinj : InjOn v (zeros f c R x) := by
    intro z hz w hw heq
    exact hdis z hz w hw _ (hv z hz) (heq.symm ▸ hv w hw)
  have hsub : v '' zeros f c R x ⊆ zeros f c R t := by
    rintro _ ⟨z, hz, rfl⟩
    exact ⟨(hb z hz).1 (ball_subset_closedBall (hv z hz)), hfv z hz⟩
  have hall := eq_of_subset_of_ncard_le hsub (he.trans hinj.ncard_image.symm).le (finite_zeros ht)
  have hone (u) (hu : u ∈ zeros f y r t) : u = v y := by
    have hu' : u ∈ zeros f c R t := ⟨(hb y hy).1 (ball_subset_closedBall hu.1), hu.2⟩
    obtain ⟨z, hz, rfl⟩ := (show u ∈ v '' zeros f c R x by rw [hall]; exact hu')
    exact congrArg v (hdis z hz y hy _ (hv z hz) hu.1)
  exact fun u hu w hw ↦ (hone u hu).trans (hone w hw).symm

private lemma branch (h : Regular f c R x) {y : ℂ} (hy : y ∈ zeros f c R x) :
    ∃ r : ℝ, 0 < r ∧ closedBall y r ⊆ ball c R ∧
      AnalyticAt ℂ (meanRoot f y r) x ∧
      ∀ᶠ t in 𝓝 x, Regular f c R t → (zeros f c R t).ncard = (zeros f c R x).ncard →
        ∀ z, z ∈ zeros f y r t ↔ z = meanRoot f y r t := by
  obtain ⟨r, hr, hb, hsep⟩ := discs h
  have hp : ∀ᶠ t in 𝓝 x, ∀ z ∈ zeros f c R x, ∃ u ∈ ball z r, f (t, u) = 0 := by
    apply (finite_zeros h).eventually_all.mpr
    intro z hz
    have ha := (hb z hz).2
    have hpos : 0 < (roots f z r x).card :=
      Multiset.card_pos_iff_exists_mem.mpr ⟨z, ha.mem_roots_iff.mpr ⟨mem_ball_self hr, hz.2⟩⟩
    filter_upwards [ha.stable.1, ha.eventually] with t ht hreg
    obtain ⟨u, hu⟩ := Multiset.card_pos_iff_exists_mem.mp
      (ht.symm ▸ hpos : 0 < (roots f z r t).card)
    exact ⟨u, hreg.mem_roots_iff.mp hu⟩
  obtain ⟨ha, hm⟩ := (hb y hy).2.analytic_single_root ⟨y, mem_ball_self hr, hy.2⟩
  exact ⟨r, hr, (hb y hy).1, ha, (hp.and hm).mono fun _ ht hreg he ↦
    ht.2 (unique_per_disc hreg he hb hsep ht.1 y hy)⟩

/-- Through each real root on a regular slice there is a continuous local
section of real roots over the parameter set, with no simplicity assumption. -/
theorem section_through {f : ℂ × ℂ → ℂ} {c R : ℝ} {I : Set ℝ} {x : ℝ} {d : ℕ}
    (_hR : 0 < R)
    (h : ∀ t ∈ I, Regular f c R t ∧ {z : ℂ | z ∈ ball (c : ℂ) R ∧ f (t, z) = 0}.ncard = d)
    (hs : ∀ t ∈ I, ∀ z ∈ ball (c : ℂ) R, f (t, z) = 0 → f (t, star z) = 0)
    (hx : x ∈ I) {y : ℝ} (hy : (y : ℂ) ∈ ball (c : ℂ) R) (he : f (x, y) = 0) :
    ∃ g : ℝ → ℝ, g x = y ∧ ∃ U ∈ 𝓝 x, ContinuousOn g (I ∩ U) ∧
      ∀ t ∈ I ∩ U, (g t : ℂ) ∈ ball (c : ℂ) R ∧ f (t, g t) = 0 := by
  obtain ⟨r, hr, hb, ha, hm⟩ := branch (h x hx).1 (y := (y : ℂ)) ⟨hy, he⟩
  let m := meanRoot f y r
  have h₀ : (y : ℂ) = m x :=
    (hm.self_of_nhds (h x hx).1 rfl y).mp ⟨mem_ball_self hr, he⟩
  refine ⟨fun t ↦ (m t).re, congrArg Complex.re h₀.symm, ?_⟩
  have hn := (Complex.continuous_ofReal.tendsto x).eventually (ha.eventually_analyticAt.and hm)
  refine ⟨_, hn, ?_, ?_⟩
  · intro t ht
    have hat : AnalyticAt ℂ m t := ht.2.1
    exact (Complex.continuous_re.continuousAt.comp
      (hat.continuousAt.comp Complex.continuous_ofReal.continuousAt)).continuousWithinAt
  intro t ht
  have ht' := h t ht.1
  have hall : ∀ z, z ∈ zeros f y r t ↔ z = m t :=
    ht.2.2 ht'.1 (ht'.2.trans (h x hx).2.symm)
  have hv := (hall (m t)).mpr rfl
  have hv' := hb (ball_subset_closedBall hv.1)
  have hstar : star (m t) = m t := by
    apply (hall _).mp
    refine ⟨?_, hs t ht.1 _ hv' hv.2⟩
    rw [mem_ball, Complex.star_def, Complex.dist_conj_comm, Complex.conj_ofReal]
    exact hv.1
  obtain ⟨u, hu⟩ := Complex.conj_eq_iff_real.mp hstar
  have hm' : ((m t).re : ℂ) = m t := by rw [hu, Complex.ofReal_re]
  change ((m t).re : ℂ) ∈ ball (c : ℂ) R ∧ f (t, ((m t).re : ℂ)) = 0
  rw [hm']
  exact ⟨hv', hv.2⟩

end
end UnivariateML.RootPersistence
