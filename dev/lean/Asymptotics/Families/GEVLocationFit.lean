module

public import Asymptotics.Families.GEVUnitFit
import all Asymptotics.Endpoint.GEVModel
import all Asymptotics.Endpoint.GEVEdge
import all Asymptotics.Families.GEVHeldChord
import all Asymptotics.Families.GEVHeldChordLAN

set_option linter.style.header false

/-!
# GEV attainment at a fixed location

Away from the held location the density tends uniformly to zero as
scale tends to zero or infinity. This confines the maximization to a
compact scale and shape rectangle.

## Deviations

The sample must avoid the held location. This is almost sure under
the atomless distance law. No uniqueness is required.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Endpoint.GEV.UnitLocation

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {n : ℕ} {a : ℝ}

theorem attained (D : Fin n → ℝ) (μ : ℝ) (hd : ∀ i, -D i ≠ μ) :
    ∃ p ∈ fitDomain ∩ {p | p.1 = μ},
      IsMaxOn (fitLikelihood D) (fitDomain ∩ {p | p.1 = μ}) p := by
  let q : Param := (μ,1,0)
  have hq (i : Fin n) : 0 < density (D i) q := by
    simp only [q, density, ite_true]
    positivity
  have hsmall (i : Fin n) : ∀ᶠ l : ℝ in 𝓝[>] 0, ∀ p ∈ fitDomain, p.1 = μ →
      p.2.1 ≤ l → density (D i) p ≤ density (D i) q := by
    have h := sq_pos_of_ne_zero (sub_ne_zero.mpr (hd i))
    filter_upwards [mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds
      (div_pos (mul_pos h (hq i)) (by norm_num : (0 : ℝ) < 3)))] with l hl p hp he hs
    have H := density_tail_bound (d := D i) hp
    rw [he] at H
    apply le_of_mul_le_mul_left _ h
    linarith only [H,hs,(lt_div_iff₀ (by norm_num : (0 : ℝ) < 3)).mp hl]
  have hlarge (i : Fin n) : ∀ᶠ R : ℝ in atTop, ∀ p ∈ fitDomain,
      R ≤ p.2.1 → density (D i) p ≤ density (D i) q := by
    filter_upwards [eventually_ge_atTop (2 / density (D i) q)] with R hR p hp hs
    exact (density_bound hp).trans ((div_le_iff₀ hp.1).mpr
      (by linarith only [(div_le_iff₀ (hq i)).mp (hR.trans hs)]))
  have hev : ∀ᶠ l in 𝓝[>] (0 : ℝ), l < 1 :=
    mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds zero_lt_one)
  obtain ⟨l,hl,h1,hs⟩ := (eventually_mem_nhdsWithin.and
    (hev.and (eventually_all.mpr hsmall))).exists
  obtain ⟨R,hR,hr⟩ := ((eventually_ge_atTop (1 : ℝ)).and (eventually_all.mpr hlarge)).exists
  let K : Set Param := {μ} ×ˢ (Icc l R ×ˢ Icc (-1) 1)
  have hk : IsCompact K := isCompact_singleton.prod (isCompact_Icc.prod isCompact_Icc)
  have hqK : q ∈ K := ⟨rfl, ⟨h1.le,hR⟩, by norm_num, by norm_num⟩
  have hdom : K ⊆ fitDomain := fun _ hp ↦ ⟨lt_of_lt_of_le hl hp.2.1.1, hp.2.2⟩
  have hu : UpperSemicontinuousOn (fun p ↦ (fitLikelihood D p : EReal)) K :=
    (product_usc hdom).comp (continuous_const.prodMk continuous_id).continuousOn
      (fun _ hp ↦ ⟨mem_univ _, hp⟩)
  obtain ⟨p,hp,hm⟩ := hu.exists_isMaxOn ⟨q,hqK⟩ hk
  refine ⟨p, ⟨hdom hp,hp.1⟩, ?_⟩
  intro y hy
  by_cases h : y.2.1 ∈ Icc l R
  · exact EReal.coe_le_coe_iff.mp (hm ⟨hy.2,h,hy.1.2⟩)
  refine le_trans ?_ (EReal.coe_le_coe_iff.mp (hm hqK))
  refine Finset.prod_le_prod₀ (fun _ _ ↦ density_nonnegative_on_domain hy.1) ?_
  intro i _
  rcases le_total y.2.1 l with h' | h'
  · exact hs i y hy.1 hy.2 h'
  exact hr i y hy.1 (le_of_not_ge fun he ↦ h ⟨h',he⟩)

theorem fits_at {α : ℝ} (ha : 0 < a) (hα : 1 ≤ α) (e : ℝ)
    (s : IIDSample P (distanceLaw a α)) :
    ∃ M, FitsAt e (heldChordDomain a α false) s M := by
  have hn : NullSingletonClass (distanceLaw a α) := by
    rw [distance_density_one_le ha hα]
    infer_instance
  let S := fitDomain ∩ {p : Param | p.1 = e-a}
  have hc : IsLocallyClosed S := domain_locallyClosed.inter
    (isClosed_eq continuous_fst continuous_const).isLocallyClosed
  have hne : S.Nonempty := ⟨(e-a,1,0), ⟨one_pos, by norm_num, by norm_num⟩, rfl⟩
  have he : {p | shiftLocation e p ∈ heldChordDomain a α false} = S := by
    ext p
    simp only [heldChordDomain, Bool.false_eq_true, ite_false, heldLocationDomain, S,
      mem_ofPred_eq, shiftLocation, fitDomain, mem_inter_iff]
    constructor <;> rintro ⟨h,h'⟩ <;> exact ⟨h,by linarith⟩
  let T := {p | shiftLocation e p ∈ heldChordDomain a α false}
  have ht : T = S := he
  refine fits_of_attainment s (S := T) (by rw [ht]; exact fun _ hp ↦ hp.1)
    (ht.symm ▸ hc) (ht.symm ▸ hne) e ?_
  rw [ht]
  intro n _
  have h : ∀ᵐ w ∂P, ∀ i, s.obs i w ≠ a := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (p := fun x ↦ x ≠ a) (by fun_prop)).mpr (by simp [ae_iff])
  filter_upwards [h] with w hw
  exact attained (fun i : Fin n ↦ s.obs i w - e) (e-a) (fun i h ↦ hw i (by linarith))

end Asymptotics.Endpoint.GEV.UnitLocation

end
