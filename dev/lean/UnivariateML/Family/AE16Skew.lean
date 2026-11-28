module

public import UnivariateML.Family.AE11Skew

set_option linter.style.header false

/-! Transfer of the full maximizing set on paired data at held location.

## Deviations

The transfer takes a paired sample as input. The existence of the atlas's
specified replicated Student crossing is a separate obligation.
-/

@[expose] public section

open Set

namespace UnivariateML.AE16Skew

open StudentSkew Student2Skew AE11Skew

/-- On paired data the held-location skew-t argmax is exactly the
centered Student argmax with zero slant. -/
theorem paired_location_argmax {N : ℕ} (x : Fin N → ℝ) (hN : 0 < N) (m : ℝ)
    (e : Equiv.Perm (Fin N)) (he : ∀ i, x (e i) - m = -(x i - m))
    (a q α : ℝ) (ha : 0 < a) (hq : 1 ≤ q) :
    Maximizer x (freeSlantDomain (some m) none none) (m,a,q,α) ↔
      α = 0 ∧ IsMaxOn (fun r : ℝ × ℝ ↦ TDist.likelihood x m r.2 r.1)
        (Ioi 0 ×ˢ Ici 1) (a,q) := by
  have hq0 := zero_lt_one.trans_le hq
  constructor
  · intro hp
    have hpq : (m,a,q,α) ∈ freeSlantDomain (some m) (some q) none := by
      simp [freeSlantDomain, locations, shapes, scales, ha]
    have hmax : IsMaxOn (fitValue x) (freeSlantDomain (some m) (some q) none) (m,a,q,α) := by
      intro r hr
      have hq' : r.2.2.1 = q := by simpa [shapes] using hr.2.2.2
      exact hp.2 ⟨hr.1,hr.2.1,hr.2.2.1,by change 1 ≤ r.2.2.1; rwa [hq']⟩
    have hExp := ((held_df_location_decision x hN m hq0).1.mp ⟨_,hpq,hmax⟩).1
    obtain ⟨s,hs,honly⟩ := paired_held_df_location_unique x hN m e he hq0 hExp
    have htwo : IsMaxOn (fun r : ℝ × ℝ ↦ likelihood x m q r.1 r.2)
        (univ ×ˢ Ioi 0) (α,a) := by
      intro z hz
      exact @hmax (m,z.2,q,z.1) ⟨by simp [locations],hz.2,by simp [scales],by simp [shapes]⟩
    have hzero : α = 0 := congrArg Prod.fst ((honly (α,a)).1 ⟨⟨mem_univ _,ha⟩,htwo⟩)
    refine ⟨hzero,?_⟩
    intro r hr
    have H := @hp.2 (m,r.1,r.2,0) ⟨by simp [locations],hr.1,by simp [scales],hr.2⟩
    change likelihood x m r.2 0 r.1 ≤ likelihood x m q α a at H
    rwa [hzero, zero_slant_likelihood_eq _ _ _ (zero_lt_one.trans_le hr.2),
      zero_slant_likelihood_eq _ _ _ hq0] at H
  · rintro ⟨rfl,hm⟩
    refine ⟨by simp [freeSlantDomain, locations, scales, shapes, ha,hq], ?_⟩
    rintro ⟨b,s,v,β⟩ hb
    have hb0 : b = m := by simpa [freeSlantDomain, locations, scales, shapes] using hb.1
    subst b
    have hv : 1 ≤ v := hb.2.2.2
    change likelihood x m v β s ≤ likelihood x m q 0 a
    rw [zero_slant_likelihood_eq _ _ _ hq0]
    exact (paired_likelihood_le_student x m e he (zero_lt_one.trans_le hv) β).trans
      (@hm (s,v) ⟨hb.2.1,hv⟩)

end UnivariateML.AE16Skew

end
