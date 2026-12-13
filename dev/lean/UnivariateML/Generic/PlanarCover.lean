module

public import UnivariateML.Generic.ComponentCover
public import Mathlib.Analysis.Normed.Module.Convex
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Finite covers of planar sets by connected pieces

A continuous local section through each point makes the projection of
each component open. Compact transverse bounds and relative closedness
make it relatively closed. Every component therefore meets any fixed
slice of the interval. No global choice of root labels is necessary.
-/

@[expose] public section

namespace UnivariateML.PlanarCover
open Set Filter Topology Metric

def Covered (S : Set (ℝ × ℝ)) : Prop := ComponentCover.pieces S id univ

variable {S T : Set (ℝ × ℝ)}

lemma Covered.of_preconnected (h : IsPreconnected S) : Covered S :=
  ⟨{S}, finite_singleton _, by simpa, by simp⟩

lemma Covered.union (h : Covered S) (g : Covered T) : Covered (S ∪ T) := by
  obtain ⟨A,hA,hA',ha⟩ := h
  obtain ⟨B,hB,hB',hb⟩ := g
  refine ⟨A ∪ B, hA.union hB, ?_, ?_⟩
  · rintro s (hs | hs)
    · exact ⟨(hA' s hs).1, (hA' s hs).2.trans subset_union_left⟩
    · exact ⟨(hB' s hs).1, (hB' s hs).2.trans subset_union_right⟩
  · rw [sUnion_union]
    rintro z ⟨hz,hu⟩
    exact hz.imp (fun h ↦ ha ⟨h,hu⟩) (fun h ↦ hb ⟨h,hu⟩)

lemma Covered.image (h : Covered S) {g : ℝ × ℝ → ℝ × ℝ} (hg : Continuous g) :
    Covered (g '' S) := by
  obtain ⟨A,hA,hA',ha⟩ := h
  refine ⟨(fun s ↦ g '' s) '' A, hA.image _, ?_, ?_⟩
  · rintro _ ⟨s,hs,rfl⟩
    exact ⟨(hA' s hs).1.image g hg.continuousOn, image_mono (hA' s hs).2⟩
  · rintro _ ⟨⟨z,hz,rfl⟩,_⟩
    obtain ⟨s,hs,hzs⟩ := mem_sUnion.mp (ha ⟨hz,mem_univ _⟩)
    exact mem_sUnion.mpr ⟨_,⟨s,hs,rfl⟩,z,hzs,rfl⟩

lemma Covered.pieces (h : Covered S) {W : Set (ℝ × ℝ)} (hs : S ⊆ T) (ht : T ∩ W ⊆ S) :
    ComponentCover.pieces T id W := by
  obtain ⟨A,hA,hA',ha⟩ := h
  exact ⟨A,hA,fun s h ↦ ⟨(hA' s h).1,(hA' s h).2.trans hs⟩,fun _ h ↦ ha ⟨ht h,mem_univ _⟩⟩

/-- Every component meets the chosen transverse fiber. -/
theorem of_sections {I K : Set ℝ} (ho : IsOpen I) (hi : IsPreconnected I)
    (hk : IsCompact K) (hs : S ⊆ I ×ˢ K) (hc : closure S ∩ (I ×ˢ K) ⊆ S)
    (hsec : ∀ z ∈ S, ∃ g : ℝ → ℝ, g z.1 = z.2 ∧ ∃ U ∈ 𝓝 z.1,
      ContinuousOn g (I ∩ U) ∧ ∀ t ∈ I ∩ U, (t, g t) ∈ S)
    {t : ℝ} (ht : t ∈ I) (hfin : {y | (t,y) ∈ S}.Finite) : Covered S := by
  have hall (z) (hz : z ∈ S) : I ⊆ Prod.fst '' connectedComponentIn S z := by
    let C := connectedComponentIn S z
    have hsub : C ⊆ S := connectedComponentIn_subset S z
    have hz' : z ∈ C := mem_connectedComponentIn hz
    refine hi.subset_of_closure_inter_subset ?_ ⟨z.1,(hs hz).1,z,hz',rfl⟩ ?_
    · apply isOpen_iff_mem_nhds.mpr
      rintro _ ⟨p,hp,rfl⟩
      obtain ⟨g,hg,U,hU,hg',hmem⟩ := hsec p (hsub hp)
      obtain ⟨r,hr,hr'⟩ := Metric.mem_nhds_iff.mp (inter_mem (ho.mem_nhds (hs (hsub hp)).1) hU)
      let L (u : ℝ) := (u,g u)
      have hpL : p ∈ L '' ball p.1 r := ⟨p.1,mem_ball_self hr, by simp [L,hg]⟩
      have hL := (convex_ball p.1 r).isPreconnected.image L
        (continuousOn_id.prodMk (hg'.mono hr'))
      have hm := hL.subset_connectedComponentIn hpL (F := S) (image_subset_iff.mpr
        (fun _ hu ↦ hmem _ (hr' hu)))
      rw [← connectedComponentIn_eq hp] at hm
      exact mem_of_superset (ball_mem_nhds _ hr) fun u hu ↦ ⟨_,hm ⟨u,hu,rfl⟩,rfl⟩
    · rintro x ⟨hcl,hx⟩
      by_contra hn
      have hno (y) (hy : y ∈ K) : (x,y) ∉ closure C := by
        intro hxy
        have hS := hc ⟨closure_mono hsub hxy,hx,hy⟩
        have hpre : IsPreconnected (closure C ∩ S) :=
          isPreconnected_connectedComponentIn.subset_closure
            (subset_inter subset_closure hsub) inter_subset_left
        exact hn ⟨_,hpre.subset_connectedComponentIn ⟨subset_closure hz',hz⟩
          inter_subset_right ⟨hxy,hS⟩,rfl⟩
      have he : ∀ᶠ u in 𝓝 x, ∀ y ∈ K, (u,y) ∉ closure C :=
        hk.eventually_forall_of_forall_eventually fun y hy ↦
          isClosed_closure.isOpen_compl.eventually_mem (hno y hy)
      obtain ⟨u,hu,p,hp,rfl⟩ := (he.and_frequently
        (mem_closure_iff_frequently.mp hcl)).exists
      exact hu _ (hs (hsub hp)).2 (subset_closure hp)
  refine ⟨(fun y ↦ connectedComponentIn S (t,y)) '' {y | (t,y) ∈ S},
    hfin.image _, ?_, ?_⟩
  · rintro _ ⟨y,_,rfl⟩
    exact ⟨isPreconnected_connectedComponentIn,connectedComponentIn_subset _ _⟩
  · rintro z ⟨hz,_⟩
    obtain ⟨⟨u,y⟩,hp,he⟩ := hall z hz ht
    change u = t at he
    subst u
    refine mem_sUnion.mpr ⟨_,⟨y,connectedComponentIn_subset S z hp,rfl⟩,?_⟩
    change z ∈ connectedComponentIn S (t,y)
    rw [← connectedComponentIn_eq hp]
    exact mem_connectedComponentIn hz

end UnivariateML.PlanarCover
