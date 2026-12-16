module

public import Asymptotics.Families.GEVHeldAt
public import Asymptotics.Families.GEVGenericWald
import all Asymptotics.Families.GEVHeldChord
import all Asymptotics.Families.GEVHeldChordLAN
import all Asymptotics.Endpoint.GEVModel
import all Asymptotics.Endpoint.GEVEdge

set_option linter.style.header false

/-!
# Scale-held GEV attainment and consistency at the lower shape bound

A fixed positive scale prevents collapse. Uniform decay in location
reduces exact selection to a compact rectangle for every data vector.
The consistency proof at shape minus one allows any restriction
containing the truth.

## Deviations

Shape ranges over the closed interval from minus one to one. No claim
of uniqueness is made. The existing FitsAt interface starts at n = 2.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real

namespace Asymptotics.Endpoint.GEV

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {a α : ℝ}

theorem heldScale_attained {n : ℕ} (d : Fin n → ℝ) (ha : 0 < a) :
    ∃ p ∈ fitDomain ∩ {p | p.2.1 = a},
      IsMaxOn (fitLikelihood d) (fitDomain ∩ {p | p.2.1 = a}) p := by
  let q : Param := (0, a, 0)
  have hq (i : Fin n) : 0 < density (d i) q := by
    simp only [q, density, ite_true]
    positivity
  have hfar (i : Fin n) : ∀ᶠ R : ℝ in atTop, ∀ p ∈ fitDomain, p.2.1 = a →
      R ≤ |p.1| → density (d i) p ≤ density (d i) q := by
    let B := 3 * a / density (d i) q
    have hB : 0 < B := div_pos (by positivity) (hq i)
    filter_upwards [eventually_ge_atTop (|d i| + sqrt B)] with R hR p hp hs hr
    have hl : sqrt B ≤ |-d i - p.1| := by
      have h := abs_sub_abs_le_abs_sub p.1 (-d i)
      rw [abs_neg, abs_sub_comm] at h
      linarith
    have ht := (sq_sqrt hB.le).symm.le.trans (pow_le_pow_left₀ (sqrt_nonneg _) hl 2)
    rw [sq_abs] at ht
    have he := density_tail_bound (d := d i) hp
    rw [hs] at he
    apply le_of_mul_le_mul_left _ (hB.trans_le ht)
    exact he.trans ((div_le_iff₀ (hq i)).mp ht)
  obtain ⟨R, hR, h⟩ := ((eventually_gt_atTop (0 : ℝ)).and (eventually_all.mpr hfar)).exists
  let K : Set Param := Icc (-R) R ×ˢ ({a} ×ˢ Icc (-1) 1)
  have hk : IsCompact K := isCompact_Icc.prod (isCompact_singleton.prod isCompact_Icc)
  have hqK : q ∈ K := ⟨⟨by simpa [q] using hR.le, hR.le⟩, rfl, by norm_num, by norm_num⟩
  have hdom : K ⊆ fitDomain := fun p hp ↦
    ⟨(show p.2.1 = a from hp.2.1).symm ▸ ha, hp.2.2⟩
  have hu : UpperSemicontinuousOn (fun p ↦ (fitLikelihood d p : EReal)) K :=
    (product_usc hdom).comp (continuous_const.prodMk continuous_id).continuousOn
      (fun _ hp ↦ ⟨mem_univ _, hp⟩)
  obtain ⟨p, hp, hm⟩ := hu.exists_isMaxOn ⟨q, hqK⟩ hk
  refine ⟨p, ⟨hdom hp, hp.2.1⟩, ?_⟩
  intro y hy
  by_cases hr : |y.1| ≤ R
  · exact EReal.coe_le_coe_iff.mp (hm ⟨abs_le.mp hr, hy.2, hy.1.2⟩)
  refine le_trans ?_ (EReal.coe_le_coe_iff.mp (hm hqK))
  exact Finset.prod_le_prod₀ (fun _ _ ↦ density_nonnegative_on_domain hy.1)
    (fun i _ ↦ h i y hy.1 hy.2 (le_of_not_ge hr))

theorem heldScale_fits_at (ha : 0 < a) (hα : 0 < α)
    (e : ℝ) (s : IIDSample P (distanceLaw a α)) :
    ∃ M, FitsAt e (heldChordDomain a α true) s M := by
  have hs := div_pos ha hα
  let S := fitDomain ∩ {p : Param | p.2.1 = a/α}
  have hc : IsLocallyClosed S := domain_locallyClosed.inter (isClosed_eq
    (show Continuous (fun p : Param ↦ p.2.1) by fun_prop) continuous_const).isLocallyClosed
  have hne : S.Nonempty := ⟨(0, a/α, 0), ⟨hs, by norm_num, by norm_num⟩, rfl⟩
  have he : {p | shiftLocation e p ∈ heldChordDomain a α true} = S := by
    ext p
    simp [heldChordDomain, heldScaleDomain, S, shiftLocation, fitDomain]
  unfold FitsAt
  rw [he]
  exact fits_of_attainment s (S := S) (fun _ hp ↦ hp.1) hc hne e
    (fun _ _ ↦ ae_of_all _ fun _ ↦ heldScale_attained _ hs)

namespace UnitScale

abbrev truth (a : ℝ) : Param := (-a, a, -1)

theorem truth_domain (ha : 0 < a) : truth a ∈ fitDomain := ⟨ha, le_rfl, by norm_num⟩

theorem unit_density (ha : 0 < a) {d : ℝ} (hd : 0 < d) :
    density d (truth a) = exp (-(d / a)) / a := by
  have he : 1 + -1 * ((-d - -a) / a) = d / a := by field_simp; ring
  simp only [density, he, ite_eq_right (show (-1:ℝ) ≠ 0 by norm_num), ite_eq_left (div_pos hd ha)]
  norm_num

theorem unit_law (ha : 0 < a) : GEVRegular.law (truth a) = distanceLaw a 1 := by
  rw [GEVRegular.law, density_law_map (truth_domain ha), distance_density_one_le ha le_rfl]
  apply withDensity_congr_ae
  have hn : ∀ᵐ d ∂(volume : Measure ℝ), d ≠ 0 := by simp [ae_iff]
  filter_upwards [hn] with d hd
  rcases hd.lt_or_gt with h | h
  · have he : 1 + -1 * ((-d - -a) / a) = d / a := by field_simp; ring
    have hu := div_neg_of_neg_of_pos h ha
    simp only [density, he, distanceDensity, ite_eq_right (not_lt.mpr h.le),
      ite_eq_right (not_lt.mpr hu.le)]
    simp [hu.ne]
  rw [unit_density ha h]
  simp [distanceDensity, coefficient, h, div_eq_inv_mul]

theorem unit_log (ha : 0 < a) :
    Integrable (fun d ↦ log (density d (truth a))) (distanceLaw a 1) := by
  let := distanceLaw_probability (α := 1) ha
  have hi : Integrable id (distanceLaw a 1) := by
    rw [unit_distance ha]
    let := isProbabilityMeasure_expMeasure (inv_pos.mpr ha)
    exact (Threshold.exponential_moments (inv_pos.mpr ha)).1.integrable one_le_two
  refine ((hi.div_const a).neg.sub (integrable_const (log a))).congr ?_
  filter_upwards [(edgeLaw ha one_pos).distance_pos] with d hd
  simp [unit_density ha hd, log_div (exp_pos _).ne' ha.ne']

theorem consistent [IsProbabilityMeasure P] (ha : 0 < a)
    (s : IIDSample P (distanceLaw a 1)) (M : EstimatorSequence Ω Param)
    {S : Set Param} (hd : S ⊆ fitDomain) (ht : truth a ∈ S) (hf : HeldChordFits S s M) :
    Consistent P M.estimate (truth a) := by
  let := distanceLaw_probability (α := 1) ha
  obtain ⟨K,hK,hdom,hE⟩ := universal_confinement (density_measurable_on_data (truth a)).log
    (unit_log ha) (fun u hu hu' ↦ ⟨_, distanceQuantile_cdf ha one_pos hu hu'⟩) s
  have hi : Integrable (fun d ↦ log (density d (truth a))) (GEVRegular.law (truth a)) := by
    rw [unit_law ha]
    exact unit_log ha
  have H := GEVRegular.generic_compact_separation (P := P) (truth_domain ha) hi
  rw [unit_law ha] at H
  refine consistent_of_positive_excludes M (slack := fun _ _ ↦ 0) hE (H s K hK hdom)
    (tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦ tendsto_const_nhds)) ?_
  have hsupport : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    have h := (edgeLaw ha one_pos).distance_pos
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  apply tendsto_const_nhds.congr'
  filter_upwards [eventually_gt_atTop (1 : ℕ)] with n hn1
  symm
  apply ae_iff.mp
  filter_upwards [hsupport, hf n hn1] with ω hω hfit
  let p := M.estimate n ω
  have htpos (i : Fin n) : 0 < density (s.obs i ω) (truth a) := by
    rw [unit_density ha (hω i)]
    positivity
  have hprod : 0 < fitLikelihood (fun i : Fin n ↦ s.obs i ω) (truth a) :=
    Finset.prod_pos fun i _ ↦ htpos i
  have hle := hfit.2 ht
  have hfpos : 0 < fitLikelihood (fun i : Fin n ↦ s.obs i ω) p := hprod.trans_le hle
  have hfp (i : Fin n) : 0 < density (s.obs i ω) p := by
    refine lt_of_le_of_ne (density_nonnegative_on_domain (hd hfit.1)) ?_
    intro he
    exact hfpos.ne' (Finset.prod_eq_zero (Finset.mem_univ i) he.symm)
  have hsum := Real.strictMonoOn_log.monotoneOn hprod hfpos hle
  unfold fitLikelihood at hsum
  rw [Real.log_prod (fun i _ ↦ (htpos i).ne'), Real.log_prod (fun i _ ↦ (hfp i).ne')] at hsum
  have hs : (∑ i ∈ Finset.range n, log (density (s.obs i ω) (truth a))) ≤
      ∑ i ∈ Finset.range n, log (density (s.obs i ω) p) := by
    rw [← Fin.sum_univ_eq_sum_range, ← Fin.sum_univ_eq_sum_range]
    exact hsum
  refine ⟨hd hfit.1, ?_⟩
  apply extendedMeanGap_le_of_competitive s (show 0 < n by omega) (by norm_num)
  have hlog : (∑ i ∈ Finset.range n, logDensity (s.obs i ω) p) =
      ((∑ i ∈ Finset.range n, log (density (s.obs i ω) p)) : ℝ) := by
    change _ = Real.toERealAddHom _
    rw [map_sum]
    apply Finset.sum_congr rfl
    intro i hi'
    simp [logDensity, hfp ⟨i, Finset.mem_range.mp hi'⟩]
  rw [hlog]
  simpa using (EReal.coe_le_coe_iff.mpr hs)

end UnitScale
end Asymptotics.Endpoint.GEV

end
