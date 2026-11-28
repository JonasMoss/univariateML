module

public import UnivariateML.Generic.Compactification
public import Mathlib.Topology.Order.ExtendFrom

set_option linter.style.header false

/-! # Attainment with two finite one-sided traces -/

@[expose] public section

open Set Filter
open scoped Topology

namespace UnivariateML.SS3Interval

/-- Finite endpoint traces give boundedness and the weak boundary comparison
for attaining a continuous objective on the open unit interval. -/
theorem criterion {f : ℝ → ℝ} {a b : ℝ}
    (hc : ContinuousOn f (Ioo 0 1))
    (ha : Tendsto f (𝓝[Ioo 0 1] 0) (𝓝 a))
    (hb : Tendsto f (𝓝[Ioo 0 1] 1) (𝓝 b)) :
    BddAbove (f '' Ioo 0 1) ∧
    ((∃ p ∈ Ioo 0 1, IsMaxOn f (Ioo 0 1) p) ↔
      ∃ p ∈ Ioo 0 1, a ≤ f p ∧ b ≤ f p) := by
  let D := Ioo (0 : ℝ) 1
  let K := Icc (0 : ℝ) 1
  let F := extendFrom D f
  have h01 : (0 : ℝ) < 1 := zero_lt_one
  have hDK : D ⊆ K := Ioo_subset_Icc_self
  have ha' := ha
  have hb' := hb
  rw [nhdsWithin_Ioo_eq_nhdsGT h01] at ha'
  rw [nhdsWithin_Ioo_eq_nhdsLT h01] at hb'
  have hC : ContinuousOn F K := continuousOn_Icc_extendFrom_Ioo hc ha' hb'
  have hEq : EqOn F f D := fun _ hp ↦ extendFrom_eq (subset_closure hp) (hc _ hp)
  have h0 : F 0 = a := eq_lim_at_left_extendFrom_Ioo h01 ha'
  have h1 : F 1 = b := eq_lim_at_right_extendFrom_Ioo h01 hb'
  have hbound : BddAbove (F '' K) := isCompact_Icc.bddAbove_image hC
  refine ⟨hbound.mono ?_, ?_⟩
  · rintro _ ⟨p,hp,rfl⟩
    exact ⟨p,hDK hp,hEq hp⟩
  constructor
  · rintro ⟨p,hp,hm⟩
    have hne (t : ℝ) (ht : t ∈ K) : (𝓝[D] t).NeBot :=
      mem_closure_iff_nhdsWithin_neBot.mp (by rwa [closure_Ioo h01.ne])
    have hmem (t : ℝ) : ∀ᶠ v in 𝓝[D] t, v ∈ D := self_mem_nhdsWithin
    have :=  hne 0 (by norm_num [K])
    have :=  hne 1 (by norm_num [K])
    exact ⟨p,hp,le_of_tendsto ha ((hmem 0).mono fun _ h ↦ hm h),
      le_of_tendsto hb ((hmem 1).mono fun _ h ↦ hm h)⟩
  · rintro ⟨p,hp,hpa,hpb⟩
    obtain ⟨z,hz,hm⟩ := Generic.exists_isMaxOn_of_boundary_le hDK isCompact_Icc hC hp
      (fun t ht ↦ by
        rcases eq_endpoints_or_mem_Ioo_of_mem_Icc ht.1 with rfl | rfl | h
        · rw [h0,hEq hp]; exact hpa
        · rw [h1,hEq hp]; exact hpb
        · exact (ht.2 h).elim)
    refine ⟨z,hz,fun t ht ↦ ?_⟩
    have h : F t ≤ F z := hm ht
    rw [hEq ht,hEq hz] at h
    exact h

end UnivariateML.SS3Interval
end
