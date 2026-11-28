module

public import UnivariateML.Generic.Compactification
public import Mathlib.Topology.Order.ExtendFrom

/-!
# Attainment with two interval endpoint traces

The criterion compares a finite witness with both actual endpoint traces.
-/

@[expose] public section

open Set Filter Topology

namespace UnivariateML.SG3Interval

/-- Two one-sided limits and continuity on the open interval give the
finite-witness test, including equality at a finite point. -/
theorem attained_iff {f : ℝ → ℝ} {a b L R : ℝ} (hab : a < b)
    (hf : ContinuousOn f (Ioo a b))
    (hL : Tendsto f (𝓝[>] a) (𝓝 L)) (hR : Tendsto f (𝓝[<] b) (𝓝 R)) :
    (∃ y ∈ Ioo a b, IsMaxOn f (Ioo a b) y) ↔
      ∃ x ∈ Ioo a b, L ≤ f x ∧ R ≤ f x := by
  let D := Ioo a b
  let F := extendFrom D f
  have hc : ContinuousOn F (Icc a b) := continuousOn_Icc_extendFrom_Ioo hf hL hR
  have hLa : Tendsto f (𝓝[D] a) (𝓝 L) := by
    rwa [nhdsWithin_Ioo_eq_nhdsGT hab]
  have hRb : Tendsto f (𝓝[D] b) (𝓝 R) := by
    rwa [nhdsWithin_Ioo_eq_nhdsLT hab]
  have hcl : closure D = Icc a b := closure_Ioo hab.ne
  have hFa : F a = L := extendFrom_eq (hcl.symm ▸ left_mem_Icc.mpr hab.le) hLa
  have hFb : F b = R := extendFrom_eq (hcl.symm ▸ right_mem_Icc.mpr hab.le) hRb
  have heq : EqOn F f D := fun z hz ↦ extendFrom_eq (subset_closure hz) (hf z hz)
  constructor
  · rintro ⟨x, hx, hm⟩
    have hbound (z : ℝ) : ∀ᶠ y in 𝓝[D] z, f y ≤ f x :=
      by filter_upwards [self_mem_nhdsWithin (s := D)] with y hy; exact hm hy
    have : (𝓝[D] a).NeBot := mem_closure_iff_nhdsWithin_neBot.mp
      (hcl.symm ▸ left_mem_Icc.mpr hab.le)
    have : (𝓝[D] b).NeBot := mem_closure_iff_nhdsWithin_neBot.mp
      (hcl.symm ▸ right_mem_Icc.mpr hab.le)
    exact ⟨x, hx, le_of_tendsto hLa (hbound a), le_of_tendsto hRb (hbound b)⟩
  · rintro ⟨x, hx, ha, hb⟩
    obtain ⟨y, hy, hm⟩ :=
      Generic.exists_isMaxOn_of_boundary_le Ioo_subset_Icc_self isCompact_Icc hc hx
        (fun z hz ↦ by
          rw [heq hx]
          rcases eq_endpoints_or_mem_Ioo_of_mem_Icc hz.1 with h | h | h
          · simpa [h, hFa] using ha
          · simpa [h, hFb] using hb
          · exact (hz.2 h).elim)
    refine ⟨y, hy, fun z hz ↦ ?_⟩
    change f z ≤ f y
    rw [← heq hz, ← heq hy]
    exact hm hz

/-- If the interval supremum is unattained, it equals the larger trace.
For any convergent maximizing path in the feasible interval, its limit
is an endpoint whose trace equals that supremum. -/
theorem unattained_escape {f : ℝ → ℝ} {a b L R : ℝ} (hab : a < b)
    (hf : ContinuousOn f (Ioo a b))
    (hL : Tendsto f (𝓝[>] a) (𝓝 L)) (hR : Tendsto f (𝓝[<] b) (𝓝 R))
    (hno : ¬ ∃ y ∈ Ioo a b, IsMaxOn f (Ioo a b) y) :
    sSup (f '' Ioo a b) = max L R ∧
      ∀ {ι : Type*} {l : Filter ι} [l.NeBot] {z : ι → ℝ} {z₀ : ℝ},
        (∀ᶠ i in l, z i ∈ Ioo a b) → Tendsto z l (𝓝 z₀) →
        Tendsto (f ∘ z) l (𝓝 (max L R)) →
        (z₀ = a ∧ L = max L R) ∨ (z₀ = b ∧ R = max L R) := by
  let D := Ioo a b
  let F := extendFrom D f
  have hc : ContinuousOn F (Icc a b) := continuousOn_Icc_extendFrom_Ioo hf hL hR
  have hcl : closure D = Icc a b := closure_Ioo hab.ne
  have hLa : Tendsto f (𝓝[D] a) (𝓝 L) := by rwa [nhdsWithin_Ioo_eq_nhdsGT hab]
  have hRb : Tendsto f (𝓝[D] b) (𝓝 R) := by rwa [nhdsWithin_Ioo_eq_nhdsLT hab]
  have ha : a ∈ closure D := hcl.symm ▸ left_mem_Icc.mpr hab.le
  have hb : b ∈ closure D := hcl.symm ▸ right_mem_Icc.mpr hab.le
  have hFa : F a = L := extendFrom_eq ha hLa
  have hFb : F b = R := extendFrom_eq hb hRb
  have heq : EqOn F f D := fun z hz ↦ extendFrom_eq (subset_closure hz) (hf z hz)
  have hlt (z : ℝ) (hz : z ∈ D) : f z < max L R := by
    by_contra! h
    exact hno ((attained_iff hab hf hL hR).mpr
      ⟨z, hz, (le_max_left L R).trans h, (le_max_right L R).trans h⟩)
  have himage : F '' D = f '' D := heq.image_eq
  have hs : sSup (f '' D) = max L R := by
    rw [← himage]
    rcases le_total L R with h | h
    · rw [max_eq_right h, ← hFb]
      exact (Generic.sSup_eq_and_not_exists_isMaxOn_of_boundary_gt Ioo_subset_Icc_self hc
        (hcl ▸ hb) hb (fun z hz ↦ by rw [heq hz, hFb, ← max_eq_right h]; exact hlt z hz)).1
    · rw [max_eq_left h, ← hFa]
      exact (Generic.sSup_eq_and_not_exists_isMaxOn_of_boundary_gt Ioo_subset_Icc_self hc
        (hcl ▸ ha) ha (fun z hz ↦ by rw [heq hz, hFa, ← max_eq_left h]; exact hlt z hz)).1
  refine ⟨hs, ?_⟩
  intro ι l _ z z₀ hm hz hlim
  have hz₀ : z₀ ∈ Icc a b :=
    isClosed_Icc.mem_of_tendsto hz (hm.mono fun _ hi ↦ Ioo_subset_Icc_self hi)
  have hzw : Tendsto z l (𝓝[Icc a b] z₀) :=
    tendsto_inf.mpr ⟨hz, tendsto_principal.mpr (hm.mono fun _ hi ↦ Ioo_subset_Icc_self hi)⟩
  have hF := ((hc z₀ hz₀).tendsto.comp hzw).congr'
    (hm.mono fun i hi ↦ heq hi)
  have hval := tendsto_nhds_unique hF hlim
  rcases eq_endpoints_or_mem_Ioo_of_mem_Icc hz₀ with rfl | rfl | hi
  · exact Or.inl ⟨rfl, hFa.symm.trans hval⟩
  · exact Or.inr ⟨rfl, hFb.symm.trans hval⟩
  · exact False.elim ((hlt z₀ hi).ne ((heq hi).symm.trans hval))

/-- Attainment with an attained right endpoint and one excluded left
endpoint, including equality against its limiting height. -/
theorem closed_right_attained_iff {f : ℝ → ℝ} {a b L : ℝ} (hab : a < b)
    (hf : ContinuousOn f (Ioc a b)) (hL : Tendsto f (𝓝[>] a) (𝓝 L)) :
    ((∃ y ∈ Ioc a b, IsMaxOn f (Ioc a b) y) ↔ ∃ x ∈ Ioc a b, L ≤ f x) ∧
      ((¬ ∃ y ∈ Ioc a b, IsMaxOn f (Ioc a b) y) → sSup (f '' Ioc a b) = L) := by
  let D := Ioc a b
  let F := extendFrom D f
  have hD : D ⊆ Icc a b := fun _ h ↦ ⟨h.1.le,h.2⟩
  have hcl : closure D = Icc a b := closure_Ioc hab.ne
  have ha : a ∈ closure D := hcl.symm ▸ left_mem_Icc.mpr hab.le
  have hLa : Tendsto f (𝓝[D] a) (𝓝 L) := by
    have hEq : 𝓝[D] a = 𝓝[>] a := by
      apply le_antisymm (nhdsWithin_mono a (show D ⊆ Ioi a from fun _ h ↦ h.1)) _
      exact le_inf nhdsWithin_le_nhds (le_principal_iff.mpr
        (mem_of_superset (Ioo_mem_nhdsGT hab) Ioo_subset_Ioc_self))
    rw [hEq]
    exact hL
  have hFa : F a = L := extendFrom_eq ha hLa
  have heq : EqOn F f D := fun z hz ↦ extendFrom_eq (subset_closure hz) (hf z hz)
  have hc : ContinuousOn F (Icc a b) := by
    apply continuousOn_extendFrom (by rw [hcl])
    intro z hz
    by_cases he : z = a
    · subst z
      exact ⟨L,hLa⟩
    · exact ⟨f z,hf z ⟨lt_of_le_of_ne hz.1 (Ne.symm he),hz.2⟩⟩
  have hbdy {z : ℝ} (hz : z ∈ Icc a b \ D) : z = a := by
    by_contra he
    exact hz.2 ⟨lt_of_le_of_ne hz.1.1 (Ne.symm he),hz.1.2⟩
  have hi : (∃ y ∈ D, IsMaxOn f D y) ↔ ∃ x ∈ D, L ≤ f x := by
    constructor
    · rintro ⟨x,hx,hm⟩
      have : (𝓝[D] a).NeBot := mem_closure_iff_nhdsWithin_neBot.mp ha
      refine ⟨x,hx,le_of_tendsto hLa ?_⟩
      filter_upwards [self_mem_nhdsWithin (s := D)] with y hy
      exact hm hy
    · rintro ⟨x,hx,hxL⟩
      obtain ⟨y,hy,hm⟩ := Generic.exists_isMaxOn_of_boundary_le hD isCompact_Icc hc hx
        (fun z hz ↦ by rw [hbdy hz, hFa, heq hx]; exact hxL)
      refine ⟨y,hy,fun z hz ↦ ?_⟩
      change f z ≤ f y
      rw [← heq hz,← heq hy]
      exact hm hz
  refine ⟨hi,?_⟩
  intro hno
  rw [← heq.image_eq, ← hFa]
  exact (Generic.sSup_eq_and_not_exists_isMaxOn_of_boundary_gt hD hc
    (left_mem_Icc.mpr hab.le) ha (fun z hz ↦ by
      rw [heq hz,hFa]
      exact lt_of_not_ge (fun h ↦ hno (hi.mpr ⟨z,hz,h⟩)))).1

end UnivariateML.SG3Interval

end
