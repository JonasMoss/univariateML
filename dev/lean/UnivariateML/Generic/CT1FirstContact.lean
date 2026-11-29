module

public import Mathlib.Topology.Order.Compact
public import Mathlib.Topology.Order.IntermediateValue
public import Mathlib.Topology.Order.ProjIcc
public import Mathlib.Topology.Instances.Real.Lemmas

/-! A first contact criterion for a continuous profile confined above its
comparison height to a common compact interval. -/

@[expose] public section

namespace UnivariateML.CT1FirstContact

open Set

/-- A continuous family starting strictly below a comparison height and later
exceeding it has a first contact. The returned point is a global profile
maximizer at equality, and every earlier profile stays strictly below. -/
theorem first_contact {a b l u : ℝ} {F : ℝ → ℝ → ℝ}
    (hab : a ≤ b) (hl : 0 < l) (hlu : l ≤ u)
    (hF : ContinuousOn (Function.uncurry F) (Icc a b ×ˢ Icc l u))
    (hout : ∀ h ∈ Icc a b, ∀ t > 0, t ∉ Icc l u → F h t < 0)
    (hin : ∀ t ∈ Icc l u, F a t < 0)
    (hend : ∃ t ∈ Icc l u, 0 < F b t) :
    ∃ h ∈ Ioc a b, (∃ t > 0, F h t = 0) ∧ (∀ t > 0, F h t ≤ 0) ∧
      ∀ h' ∈ Ico a h, ∀ t > 0, F h' t < 0 := by
  let K := Icc l u
  let F' (h t : ℝ) := F (projIcc a b hab h) (projIcc l u hlu t)
  let M : ℝ → ℝ := fun h ↦ sSup (F' h '' K)
  have hf' : Continuous (Function.uncurry F') := by
    let g (z : ℝ × ℝ) : ℝ × ℝ := (projIcc a b hab z.1, projIcc l u hlu z.2)
    have hg : Continuous g :=
      (continuous_subtype_val.comp (continuous_projIcc.comp continuous_fst)).prodMk
        (continuous_subtype_val.comp (continuous_projIcc.comp continuous_snd))
    exact hF.comp_continuous hg
      (fun z ↦ ⟨(projIcc a b hab z.1).property, (projIcc l u hlu z.2).property⟩)
  have hF_eq {h t : ℝ} (hh : h ∈ Icc a b) (ht : t ∈ K) : F' h t = F h t := by
    have ht' : t ∈ Icc l u := ht
    simp only [F', coe_projIcc, min_eq_right hh.2, max_eq_right hh.1,
      min_eq_right ht'.2, max_eq_right ht'.1]
  have hK : K.Nonempty := nonempty_Icc.mpr hlu
  have hc : Continuous M := (isCompact_Icc (a := l) (b := u)).continuous_sSup hf'
  have hmax (h : ℝ) (hh : h ∈ Icc a b) :
      ∃ t ∈ K, F h t = M h ∧ ∀ t' ∈ K, F h t' ≤ M h := by
    have hcont : Continuous (F' h) := hf'.comp (continuous_const.prodMk continuous_id)
    obtain ⟨t, ht, he, hb⟩ :=
      isCompact_Icc.exists_sSup_image_eq_and_ge hK hcont.continuousOn
    exact ⟨t, ht, (hF_eq hh ht).symm.trans he.symm,
      fun t' ht' ↦ (hF_eq hh ht').symm.le.trans ((hb t' ht').trans he.symm.le)⟩
  have ha : M a < 0 := by
    obtain ⟨t, ht, he, _⟩ := hmax a (left_mem_Icc.mpr hab)
    rw [← he]
    exact hin t ht
  have hb : 0 < M b := by
    obtain ⟨t, ht, hpos⟩ := hend
    obtain ⟨_, _, _, hu⟩ := hmax b (right_mem_Icc.mpr hab)
    exact hpos.trans_le (hu t ht)
  let T := Icc a b ∩ M ⁻¹' Ici 0
  have hT : IsCompact T := isCompact_Icc.inter_right (isClosed_Ici.preimage hc)
  have hbT : b ∈ T := ⟨⟨hab, le_rfl⟩, hb.le⟩
  obtain ⟨h, hh, hmin⟩ := hT.exists_isMinOn ⟨b, hbT⟩ continuous_id.continuousOn
  have hh' : h ∈ Icc a b := hh.1
  have hnonneg : 0 ≤ M h := hh.2
  have hah : a < h := lt_of_le_of_ne hh'.1 fun he ↦ by
    subst h
    exact ha.not_ge hnonneg
  have hzero : M h = 0 := by
    apply le_antisymm _ hnonneg
    by_contra! hp
    have hf : ∃ z ∈ Icc a h, M z = 0 :=
      intermediate_value_Icc hah.le hc.continuousOn (show (0 : ℝ) ∈ Icc (M a) (M h)
        from ⟨ha.le, hp.le⟩)
    obtain ⟨z, hz, he⟩ := hf
    have hzT : z ∈ T := ⟨⟨hz.1, hz.2.trans hh'.2⟩, he.ge⟩
    have hhz : h ≤ z := hmin hzT
    have : z = h := hz.2.antisymm hhz
    exact hp.ne' (this ▸ he)
  obtain ⟨t, ht, he, _⟩ := hmax h hh'
  refine ⟨h, ⟨hah, hh'.2⟩, ⟨t, hl.trans_le ht.1, he.trans hzero⟩, ?_, ?_⟩
  · intro t ht
    by_cases htK : t ∈ K
    · obtain ⟨_, _, _, hu⟩ := hmax h hh'
      exact (hu t htK).trans hzero.le
    · exact (hout h hh' t ht htK).le
  · intro z hz t ht
    have hz' : z ∈ Icc a b := ⟨hz.1, hz.2.le.trans hh'.2⟩
    by_cases htK : t ∈ K
    · obtain ⟨_, _, _, hu⟩ := hmax z hz'
      apply (hu t htK).trans_lt
      by_contra! hpos
      exact hz.2.not_ge (hmin (show z ∈ T from ⟨hz', hpos⟩))
    · exact hout z hz' t ht htK

/-- A continuous profile strictly below its comparison value at zero
uniformly stays below it on some initial interval over a compact path. -/
theorem below_near_zero {a b : ℝ} {F : ℝ × ℝ → ℝ}
    (hF : ContinuousOn F (Icc a b ×ˢ Ici 0))
    (hzero : ∀ h ∈ Icc a b, F (h,0) < 0) :
    ∃ δ > 0, ∀ h ∈ Icc a b, ∀ t ∈ Icc 0 δ, F (h,t) < 0 := by
  obtain ⟨W,hW,hEq⟩ := continuousOn_iff'.mp hF (Iio 0) isOpen_Iio
  have hW' : Icc a b ×ˢ ({0} : Set ℝ) ⊆ W := by
    rintro ⟨h,t⟩ ht
    have hp : t=0 := ht.2
    subst t
    have he : (h,0) ∈ F ⁻¹' Iio 0 ∩ (Icc a b ×ˢ Ici 0) :=
      ⟨hzero h ht.1,ht.1,le_rfl⟩
    rw [hEq] at he
    exact he.1
  obtain ⟨U,V,_,hV,hU,h0,hUV⟩ :=
    generalized_tube_lemma isCompact_Icc isCompact_singleton hW hW'
  have hv0 : (0 : ℝ) ∈ V := h0 rfl
  obtain ⟨l,r,hr,hSub⟩ := mem_nhds_iff_exists_Ioo_subset.mp (hV.mem_nhds hv0)
  refine ⟨r/2,by linarith [hr.2],?_⟩
  intro h hh t ht
  have hWt : (h,t) ∈ W ∩ (Icc a b ×ˢ Ici 0) :=
    ⟨hUV ⟨hU hh,hSub ⟨hr.1.trans_le ht.1,by linarith [ht.2,hr.2]⟩⟩,hh,ht.1⟩
  rw [← hEq] at hWt
  exact hWt.1

end UnivariateML.CT1FirstContact

end
