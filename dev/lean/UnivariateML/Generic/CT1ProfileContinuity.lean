module

public import UnivariateML.Family.GBTTrGamma

/-! Joint continuity of the nuisance-optimized transformed-gamma profile,
including moving sample levels, for strictly positive power. -/

@[expose] public section

namespace UnivariateML.CT1ProfileContinuity

open Real Set Filter
open scoped Topology

/-- A continuous positive score-gap input gives a continuous fitted shape. -/
theorem continuous_score_inverse {α : Type*} [TopologicalSpace α]
    {s : Set α} {k K : α → ℝ}
    (hk : ∀ z ∈ s, 0 < k z)
    (hgap : ∀ z ∈ s, Gamma.scoreGap (k z) = K z)
    (hc : ContinuousOn K s) : ContinuousOn k s := by
  intro z hz
  change Tendsto k (𝓝[s] z) (𝓝 (k z))
  have hK := hc z hz
  apply tendsto_order.2
  constructor
  · intro b hb
    by_cases hb0 : 0 < b
    · have hbK : K z < Gamma.scoreGap b := by
        rw [← hgap z hz]
        exact Gamma.scoreGap_strictAnti hb0 (hk z hz) hb
      filter_upwards [self_mem_nhdsWithin (s := s),
        hK.eventually (Iio_mem_nhds hbK)] with t ht h
      by_contra! hle
      exact (show K t < Gamma.scoreGap b from h).not_ge
        ((hgap t ht) ▸ Gamma.scoreGap_strictAnti.antitoneOn (hk t ht) hb0 hle)
    · filter_upwards [self_mem_nhdsWithin (s := s)] with t ht
      exact (le_of_not_gt hb0).trans_lt (hk t ht)
  · intro b hb
    have hb0 := (hk z hz).trans hb
    have hbK : Gamma.scoreGap b < K z := by
      rw [← hgap z hz]
      exact Gamma.scoreGap_strictAnti (hk z hz) hb0 hb
    filter_upwards [self_mem_nhdsWithin (s := s),
      hK.eventually (Ioi_mem_nhds hbK)] with t ht h
    by_contra! hle
    exact (show Gamma.scoreGap b < K t from h).not_ge
      ((hgap t ht) ▸ Gamma.scoreGap_strictAnti.antitoneOn hb0 (hk t ht) hle)

/-- The fitted shape and fitted mean log likelihood are continuous
jointly in any continuously varying positive nonconstant sample and positive
power. The result includes collisions among individual levels. -/
theorem continuous_profile {α : Type*} [TopologicalSpace α] {s : Set α} {n : ℕ}
    (hn : 0 < n) {x : α → Fin n → ℝ} {p k : α → ℝ}
    (hx : ∀ z ∈ s, ∀ i, 0 < x z i) (hk : ∀ z ∈ s, 0 < k z)
    (hp : ∀ z ∈ s, 0 < p z)
    (hgap : ∀ z ∈ s, Gamma.scoreGap (k z) =
      Gamma.jensenGap (TransformedGamma.powerSample (x z) (p z)))
    (hcx : ∀ i, ContinuousOn (fun z ↦ x z i) s) (hcp : ContinuousOn p s) :
    ContinuousOn k s ∧ ContinuousOn (fun z ↦ GBTTrGamma.scaleProfile (x z) (k z) (p z)) s := by
  let y (z : α) (i : Fin n) := TransformedGamma.powerSample (x z) (p z) i
  let K (z : α) := Gamma.jensenGap (y z)
  have hy (z : α) (i : Fin n) : 0 < y z i := exp_pos _
  have hlog (i : Fin n) : ContinuousOn (fun z ↦ log (x z i)) s :=
    (hcx i).log fun z hz ↦ (hx z hz i).ne'
  have hcy (i : Fin n) : ContinuousOn (fun z ↦ y z i) s :=
    continuous_exp.comp_continuousOn (hcp.mul (hlog i))
  have havg (f : α → Fin n → ℝ) (hf : ∀ i, ContinuousOn (fun z ↦ f z i) s) :
      ContinuousOn (fun z ↦ Gamma.avg (f z)) s :=
    (continuousOn_finsetSum _ (fun i _ ↦ hf i)).div_const _
  have hcm : ContinuousOn (fun z ↦ Gamma.avgLog (x z)) s := havg _ hlog
  have hcm' : ContinuousOn (fun z ↦ Gamma.avgLog (y z)) s :=
    havg _ fun i ↦ (hcy i).log (fun z _ ↦ (hy z i).ne')
  have hm (z : α) : 0 < Gamma.avg (y z) := by
    refine div_pos (Finset.sum_pos (fun i _ ↦ hy z i) ?_) ?_
    · exact ⟨⟨0, hn⟩, Finset.mem_univ _⟩
    · exact_mod_cast hn
  have hCK : ContinuousOn K s :=
    ((havg y hcy).log (fun z _ ↦ (hm z).ne')).sub hcm'
  have hCk := continuous_score_inverse hk hgap hCK
  have hCΓ : ContinuousOn (fun z ↦ log (Real.Gamma (k z))) s := by
    intro z hz
    exact (((Real.hasDerivAt_Gamma_of_pos (hk z hz)).continuousAt.log
      (Gamma_pos_of_pos (hk z hz)).ne')).comp_continuousWithinAt (hCk z hz)
  refine ⟨hCk, ?_⟩
  unfold GBTTrGamma.scaleProfile
  exact (((((hcp.log (fun z hz ↦ (hp z hz).ne')).sub hcm).add
    (hCk.mul (hCk.log (fun z hz ↦ (hk z hz).ne')))).sub hCk).sub hCΓ).sub (hCk.mul hCK)

end UnivariateML.CT1ProfileContinuity

end
