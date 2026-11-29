module

public import UnivariateML.Generic.W1Crossing
public import Mathlib.Topology.Order.Compact
public import Mathlib.Topology.Order.Lattice

/-! A continuous compact crossing under perturbations of the bulk weight. -/

@[expose] public section

namespace UnivariateML.CT1PerturbedCrossing

open Real Set Filter
open scoped Topology

private theorem signs_near_one {X : Type*} [TopologicalSpace X] {S : Set X}
    {G : X × ℝ → ℝ}
    (hs : IsCompact S) (hG : ContinuousOn G (S ×ˢ Icc (1/2 : ℝ) 1))
    (h : ∀ x ∈ S, 0 < G (x,1)) :
    ∃ d < 1, ∀ x ∈ S, ∀ v ∈ Icc (1/2 : ℝ) 1, d < v → 0 < G (x,v) := by
  obtain ⟨O,hO,he⟩ := continuousOn_iff'.mp hG (Ioi 0) isOpen_Ioi
  have hO' : S ×ˢ ({1} : Set ℝ) ⊆ O := by
    rintro ⟨x,v⟩ hx
    have hv : v=1 := hx.2
    subst v
    have ht : (x,1) ∈ G ⁻¹' Ioi 0 ∩ (S ×ˢ Icc (1/2 : ℝ) 1) :=
      ⟨h x hx.1,hx.1,by norm_num⟩
    rw [he] at ht
    exact ht.1
  obtain ⟨U,V,_,hV,hU,hV₁,hUV⟩ := generalized_tube_lemma hs isCompact_singleton hO hO'
  obtain ⟨l,r,hr,hsub⟩ := mem_nhds_iff_exists_Ioo_subset.mp (hV.mem_nhds (hV₁ rfl))
  refine ⟨l,hr.1,?_⟩
  intro x hx w hw hl
  have ht : (x,w) ∈ O ∩ (S ×ˢ Icc (1/2 : ℝ) 1) :=
    ⟨hUV ⟨hU hx,hsub ⟨hl,hw.2.trans_lt hr.2⟩⟩,hx,hw⟩
  rw [← he] at ht
  exact ht.1

/-- The three strict tests for the replicated profile. -/
def Admissible (b A D p₀ : ℝ) (F : ℝ × ℝ × ℝ → ℝ)
    (Q : ℝ × ℝ → ℝ) (H : ℝ → ℝ) (v : ℝ) : Prop :=
  (∀ h ∈ Icc (0 : ℝ) b, F (v,h,A) < F (v,h,D) ∧
    F (v,h,0) < F (v,h,D) ∧ Q (v,h) < F (v,h,D)) ∧
  (∀ p ∈ Icc (0 : ℝ) A, F (v,0,p) < F (v,0,D)) ∧
  H v < F (v,b,p₀)

set_option maxHeartbeats 1500000 in
/-- All three strict comparisons at weight one persist at a positive
integer replicate count. -/
theorem exists_admissible {b A D p₀ : ℝ} {F : ℝ × ℝ × ℝ → ℝ}
    {Q : ℝ × ℝ → ℝ} {H : ℝ → ℝ} {w : ℕ → ℝ}
    (hb : 0 < b) (hp₀ : 0 < p₀) (hpA : p₀ < A) (hAD : A < D)
    (hF : ContinuousOn F (Icc (1/2 : ℝ) 1 ×ˢ Icc 0 b ×ˢ Ici 0))
    (hQ : ContinuousOn Q (Icc (1/2 : ℝ) 1 ×ˢ Icc 0 b))
    (hH : ContinuousOn H (Icc (1/2 : ℝ) 1))
    (hw : ∀ m > 0, w m ∈ Icc (1/2 : ℝ) 1)
    (hwt : Tendsto w atTop (𝓝 1))
    (hbulk : Admissible b A D p₀ F Q H 1) :
    ∃ m > 0, Admissible b A D p₀ F Q H (w m) := by
  obtain ⟨hsep,hstart,hfinal⟩ := hbulk
  have hA := hp₀.trans hpA
  have hD := hA.trans hAD
  let G : ℝ × ℝ → ℝ := fun z ↦ min (F (z.2,z.1,D)-F (z.2,z.1,A))
    (min (F (z.2,z.1,D)-F (z.2,z.1,0)) (F (z.2,z.1,D)-Q (z.2,z.1)))
  have hCfix (p : ℝ) (hp : 0 ≤ p) :
      ContinuousOn (fun z : ℝ × ℝ ↦ F (z.2,z.1,p)) (Icc 0 b ×ˢ Icc (1/2 : ℝ) 1) :=
    hF.comp (by fun_prop) (fun _ hz ↦ ⟨hz.2,hz.1,hp⟩)
  have hCQ : ContinuousOn (fun z : ℝ × ℝ ↦ Q (z.2,z.1)) (Icc 0 b ×ˢ Icc (1/2 : ℝ) 1) :=
    hQ.comp (by fun_prop) (fun _ hz ↦ ⟨hz.2,hz.1⟩)
  have hG : ContinuousOn G (Icc 0 b ×ˢ Icc (1/2 : ℝ) 1) :=
    ((hCfix D hD.le).sub (hCfix A hA.le)).inf
      (((hCfix D hD.le).sub (hCfix 0 le_rfl)).inf ((hCfix D hD.le).sub hCQ))
  obtain ⟨d₁,hd₁,h₁⟩ := signs_near_one isCompact_Icc hG (fun h hh ↦ by
    have he := hsep h hh
    exact lt_min (sub_pos.mpr he.1) (lt_min (sub_pos.mpr he.2.1) (sub_pos.mpr he.2.2)))
  let G₂ : ℝ × ℝ → ℝ := fun z ↦ F (z.2,0,D)-F (z.2,0,z.1)
  have hh₀ : (0 : ℝ) ∈ Icc 0 b := left_mem_Icc.mpr hb.le
  have hG₂ : ContinuousOn G₂ (Icc 0 A ×ˢ Icc (1/2 : ℝ) 1) :=
    (hF.comp (f := fun z : ℝ × ℝ ↦ (z.2,0,D)) (by fun_prop)
      (fun _ (hz : _ ∈ Icc 0 A ×ˢ Icc (1/2:ℝ) 1) ↦ ⟨hz.2,hh₀,hD.le⟩)).sub
      (hF.comp (f := fun z : ℝ × ℝ ↦ (z.2,0,z.1)) (by fun_prop)
        (fun _ (hz : _ ∈ Icc 0 A ×ˢ Icc (1/2:ℝ) 1) ↦ ⟨hz.2,hh₀,hz.1.1⟩))
  obtain ⟨d₂,hd₂,h₂⟩ := signs_near_one isCompact_Icc hG₂
    (fun p hp ↦ sub_pos.mpr (hstart p hp))
  let G₃ : Unit × ℝ → ℝ := fun z ↦ F (z.2,b,p₀)-H z.2
  have hbI : b ∈ Icc (0 : ℝ) b := right_mem_Icc.mpr hb.le
  have hG₃ : ContinuousOn G₃ ((univ : Set Unit) ×ˢ Icc (1/2 : ℝ) 1) :=
    (hF.comp (f := fun z : Unit × ℝ ↦ (z.2,b,p₀)) (by fun_prop)
      (fun _ (hz : _ ∈ (univ : Set Unit) ×ˢ Icc (1/2:ℝ) 1) ↦ ⟨hz.2,hbI,hp₀.le⟩)).sub
      (hH.comp continuous_snd.continuousOn (fun _ hz ↦ hz.2))
  obtain ⟨d₃,hd₃,h₃⟩ := signs_near_one isCompact_univ hG₃
    (fun _ _ ↦ sub_pos.mpr hfinal)
  have hsmall : max d₁ (max d₂ d₃) < 1 := max_lt hd₁ (max_lt hd₂ hd₃)
  have hev : ∀ᶠ m in atTop, 0 < m ∧ max d₁ (max d₂ d₃) < w m :=
    (eventually_gt_atTop 0).and (hwt.eventually (Ioi_mem_nhds hsmall))
  obtain ⟨m,hm,hmw⟩ := hev.exists
  let v := w m
  have hv := hw m hm
  have hsep' (h : ℝ) (hh : h ∈ Icc 0 b) :
      F (v,h,A) < F (v,h,D) ∧ F (v,h,0) < F (v,h,D) ∧ Q (v,h) < F (v,h,D) := by
    have he := h₁ h hh v hv ((le_max_left _ _).trans_lt hmw)
    change 0 < min _ _ at he
    rw [lt_min_iff,lt_min_iff] at he
    exact ⟨sub_pos.mp he.1,sub_pos.mp he.2.1,sub_pos.mp he.2.2⟩
  have hstart' (p : ℝ) (hp : p ∈ Icc 0 A) : F (v,0,p) < F (v,0,D) :=
    sub_pos.mp (h₂ p hp v hv ((le_max_left _ _).trans (le_max_right _ _) |>.trans_lt hmw))
  have hend' : H v < F (v,b,p₀) :=
    sub_pos.mp (h₃ () (mem_univ _) v hv ((le_max_right _ _).trans (le_max_right _ _) |>.trans_lt hmw))
  exact ⟨m,hm,hsep',hstart',hend'⟩

set_option maxHeartbeats 1500000 in
/-- At the first equality, the two profiles have separated finite global
winners strictly above both excluded faces. -/
theorem crossing {b A D p₀ v : ℝ} {F : ℝ × ℝ × ℝ → ℝ} {Q : ℝ × ℝ → ℝ}
    {H : ℝ → ℝ}
    (hb : 0 < b) (hp₀ : 0 < p₀) (hpA : p₀ < A) (hAD : A < D)
    (hF : ContinuousOn F (Icc (1/2 : ℝ) 1 ×ˢ Icc 0 b ×ˢ Ici 0))
    (hv : v ∈ Icc (1/2 : ℝ) 1)
    (htests : Admissible b A D p₀ F Q H v)
    (hupper : ∀ p ≥ A, F (v,b,p) ≤ H v)
    (htail : ∃ B ≥ D, ∀ h ∈ Icc (0 : ℝ) b, ∀ p > B, F (v,h,p) < Q (v,h)) :
    ∃ h ∈ Ioo (0 : ℝ) b, ∃ p ∈ Ioo (0 : ℝ) A, ∃ q > A,
      IsMaxOn (fun t ↦ F (v,h,t)) (Ici 0) p ∧
      IsMaxOn (fun t ↦ F (v,h,t)) (Ici 0) q ∧
      F (v,h,0) < F (v,h,p) ∧ Q (v,h) < F (v,h,p) ∧
      IsLeast {s ∈ Icc 0 b | sSup ((fun t ↦ F (v,s,t)) '' Icc 0 A) =
        sSup ((fun t ↦ F (v,s,t)) '' Ici A)} h := by
  obtain ⟨hsep',hstart',hend'⟩ := htests
  have hA := hp₀.trans hpA
  have hD := hA.trans hAD
  have hh₀ : (0 : ℝ) ∈ Icc 0 b := left_mem_Icc.mpr hb.le
  have hbI : b ∈ Icc (0 : ℝ) b := right_mem_Icc.mpr hb.le
  obtain ⟨B,hB,hTail⟩ := htail
  let f (h p : ℝ) := F (v,h,p)
  let L := Icc A B
  let R := Icc (0 : ℝ) A
  have nL : L.Nonempty := ⟨D,hAD.le,hB⟩
  have nR : R.Nonempty := ⟨p₀,hp₀.le,hpA.le⟩
  have hL : ContinuousOn (fun z : ℝ × ℝ ↦ f z.1 z.2) (Icc 0 b ×ˢ L) :=
    hF.comp (by fun_prop) (fun _ hz ↦ ⟨hv,hz.1,hA.le.trans hz.2.1⟩)
  have hR : ContinuousOn (fun z : ℝ × ℝ ↦ f z.1 z.2) (Icc 0 b ×ˢ R) :=
    hF.comp (by fun_prop) (fun _ hz ↦ ⟨hv,hz.1,hz.2.1⟩)
  have hCL (h : ℝ) (hh : h ∈ Icc 0 b) : ContinuousOn (f h) L :=
    hL.comp (continuous_const.prodMk continuous_id).continuousOn (fun _ ht ↦ ⟨hh,ht⟩)
  have hCR (h : ℝ) (hh : h ∈ Icc 0 b) : ContinuousOn (f h) R :=
    hR.comp (continuous_const.prodMk continuous_id).continuousOn (fun _ ht ↦ ⟨hh,ht⟩)
  have hiL (h : ℝ) (hh : h ∈ Icc 0 b) : f h D ≤ sSup (f h '' L) :=
    le_csSup (isCompact_Icc.bddAbove_image (hCL h hh)) (mem_image_of_mem _ ⟨hAD.le,hB⟩)
  have h0 : sSup (f 0 '' R) < sSup (f 0 '' L) := by
    obtain ⟨t,ht,he,_⟩ := isCompact_Icc.exists_sSup_image_eq_and_ge nR (hCR 0 hh₀)
    rw [he]
    exact (hstart' t ht).trans_le (hiL 0 hh₀)
  have hb' : sSup (f b '' L) < sSup (f b '' R) := by
    obtain ⟨t,ht,he,_⟩ := isCompact_Icc.exists_sSup_image_eq_and_ge nL (hCL b hbI)
    rw [he]
    exact ((hupper t ht.1).trans_lt hend').trans_le
      (le_csSup (isCompact_Icc.bddAbove_image (hCR b hbI)) (mem_image_of_mem _ ⟨hp₀.le,hpA.le⟩))
  obtain ⟨h,hh,hfirst,⟨q,hq,p,hp,hqm,hpm⟩,_⟩ :=
    W1Crossing.first_crossing f hb isCompact_Icc isCompact_Icc nL nR
      (D := Ici 0) (fun _ ht ↦ hA.le.trans ht.1) (fun _ ht ↦ ht.1)
      hL hR h0 hb' (fun h hh t ht ↦ by
        apply lt_of_lt_of_le _ ((hiL h hh).trans (le_max_left _ _))
        rcases ht with ⟨ht,hn⟩ | ⟨hL,hR⟩
        · have htB : B < t := by
            by_contra! hle
            by_cases ha : A ≤ t
            · exact hn (Or.inl ⟨ha,hle⟩)
            · exact hn (Or.inr ⟨ht,le_of_not_ge ha⟩)
          exact (hTail h hh t htB).trans (hsep' h hh).2.2
        · have he : t = A := hR.2.antisymm hL.1
          rw [he]
          exact (hsep' h hh).1)
  have hq' : A < q := lt_of_le_of_ne hq.1.1 (fun he ↦ hq.2 ⟨hA.le.trans hq.1.1,he.ge⟩)
  have hp' : p < A := lt_of_le_of_ne hp.1.2 (fun he ↦ hp.2 ⟨he.ge,he.le.trans hAD.le |>.trans hB⟩)
  have hp_pos : 0 < p := lt_of_le_of_ne hp.1.1 (fun he ↦ by
    subst p
    have hh' : h ∈ Icc 0 b := ⟨hh.1.le,hh.2.le⟩
    exact (hsep' h hh').2.1.not_ge (hpm (show D ∈ Ici 0 from hD.le)))
  have hRay (s : ℝ) (hs : s ∈ Icc 0 b) :
      sSup (f s '' Ici A) = sSup (f s '' L) := by
    obtain ⟨t,ht,hval,hmax⟩ :=
      isCompact_Icc.exists_sSup_image_eq_and_ge nL (hCL s hs)
    rw [hval]
    have hbound : IsMaxOn (f s) (Ici A) t := by
      intro r hr
      by_cases hb : r ≤ B
      · exact hmax r ⟨hr,hb⟩
      · exact ((hTail s hs r (lt_of_not_ge hb)).trans (hsep' s hs).2.2).le.trans
          (hmax D ⟨hAD.le,hB⟩)
    exact (hbound.isLUB ht.1).csSup_eq ((show (Ici A).Nonempty from ⟨t,ht.1⟩).image _)
  have hs : h ∈ Icc 0 b := ⟨hh.1.le,hh.2.le⟩
  have hd := hpm (show D ∈ Ici 0 from hD.le)
  refine ⟨h,hh,p,⟨hp_pos,hp'⟩,q,hq',hpm,hqm,
    (hsep' h hs).2.1.trans_le hd,(hsep' h hs).2.2.trans_le hd,?_,?_⟩
  · change h ∈ {s ∈ Icc 0 b | sSup (f s '' R) = sSup (f s '' Ici A)}
    exact ⟨hs,hfirst.1.2.symm.trans (hRay h hs).symm⟩
  · intro s hs'
    change s ∈ Icc 0 b ∧ sSup (f s '' R) = sSup (f s '' Ici A) at hs'
    exact hfirst.2 ⟨hs'.1, (hRay s hs'.1).symm.trans hs'.2.symm⟩

end UnivariateML.CT1PerturbedCrossing
end
