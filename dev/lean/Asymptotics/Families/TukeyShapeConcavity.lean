module

public import Asymptotics.Families.TukeyShapeTransfer
import all Asymptotics.Families.TukeyShapeTransfer
import all Asymptotics.Families.TukeyFixedEndpointShape
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyBoundedCap
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Negative shape curvature uniformly up to moving support contacts

At the true shape the mean curvature is strictly negative. The upper
bound on curvature lets us discard the two tails in a one-sided estimate.
On the remaining compact interval small perturbations of every observation
are harmless. One scalar strong law then works for all feasible shifts.

## Deviations

This controls the pure shape entry of the Hessian, even as the endpoints
move. Joint concavity also requires bounds on the other entries.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.TukeyLambdaRegular.MovingShape

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {s : ℝ}

/-- A continuous function with a constant upper bound and negative mean
admits one integrable majorant of negative mean for all small simultaneous
perturbations of the argument and the parameter on the open support. -/
theorem negative_majorant {ν : Measure ℝ} [IsProbabilityMeasure ν]
    {H : ℝ → ℝ → ℝ} {p r C : ℝ}
    (hν : ∀ᵐ x ∂ν, x ∈ Ioo (0 : ℝ) 2)
    (hp : p < s) (hr : s < r) (hC : 0 < C)
    (hc : ∀ t ∈ Icc p r, ∀ x ∈ Ioo (0 : ℝ) 2, ContinuousAt (Function.uncurry H) (t, x))
    (hb : ∀ t ∈ Icc p r, ∀ x ∈ Ioo (0 : ℝ) 2, H t x ≤ C)
    (hn : (∫ x, H s x ∂ν) < 0) :
    ∃ δ > 0, Icc (s-δ) (s+δ) ⊆ Icc p r ∧
      ∃ g : ℝ → ℝ, Measurable g ∧ Integrable g ν ∧ (∫ x, g x ∂ν) < 0 ∧
        ∀ t ∈ Icc (s-δ) (s+δ), ∀ x y : ℝ, y ∈ Ioo (0 : ℝ) 2 →
          |y-x| ≤ δ → H t y ≤ g x := by
  have hi : Integrable (H s) ν := by
    by_contra h
    exact hn.ne (integral_undef h)
  let e := -(∫ x, H s x ∂ν)/2
  have he : 0 < e := by unfold e; linarith
  let K (n : ℕ) := Icc (n : ℝ)⁻¹ (2-(n : ℝ)⁻¹)
  let g (n : ℕ) := (K n).piecewise (fun x ↦ H s x + e) (fun _ ↦ C)
  have hgi (n) : Integrable (g n) ν :=
    Integrable.piecewise measurableSet_Icc.nullMeasurableSet
      (hi.add (integrable_const e)).integrableOn (integrable_const C).integrableOn
  have hlim : Tendsto (fun n ↦ ∫ x, g n x ∂ν) atTop (𝓝 (∫ x, H s x + e ∂ν)) := by
    apply tendsto_integral_of_dominated_convergence (fun x ↦ ‖H s x + e‖ + C)
      (fun n ↦ (hgi n).aestronglyMeasurable)
      ((hi.add (integrable_const e)).norm.add (integrable_const C))
    · intro n
      filter_upwards [] with x
      by_cases hx : x ∈ K n
      · rw [show g n x = H s x + e from piecewise_eq_of_mem _ _ _ hx]
        exact le_add_of_nonneg_right hC.le
      rw [show g n x = C from piecewise_eq_of_notMem _ _ _ hx, Real.norm_of_nonneg hC.le]
      exact le_add_of_nonneg_left (norm_nonneg _)
    filter_upwards [hν] with x hx
    have h0 : Tendsto (fun n : ℕ ↦ (n : ℝ)⁻¹) atTop (𝓝 0) :=
      tendsto_natCast_atTop_atTop.inv_tendsto_atTop
    apply tendsto_const_nhds.congr'
    filter_upwards [h0.eventually (gt_mem_nhds hx.1),
      h0.eventually (gt_mem_nhds (sub_pos.mpr hx.2))] with n hl hr
    have hx' : x ∈ K n := ⟨hl.le,by linarith⟩
    simp [g,hx']
  have hmean : (∫ x, H s x + e ∂ν) < 0 := by
    rw [integral_add hi (integrable_const e),integral_const,probReal_univ,one_smul]
    unfold e
    linarith
  obtain ⟨n,hgn,hn0⟩ := ((hlim.eventually (gt_mem_nhds hmean)).and
    (eventually_gt_atTop 0)).exists
  let a := (n : ℝ)⁻¹/2
  have ha : 0 < a := by unfold a; positivity
  let B := (Icc p r) ×ˢ Icc a (2-a)
  have hu : ContinuousOn (Function.uncurry H) B :=
    fun z hz ↦ (hc z.1 hz.1 z.2 ⟨ha.trans_le hz.2.1,by linarith [hz.2.2]⟩).continuousWithinAt
  obtain ⟨b,hb',hb''⟩ := Metric.uniformContinuousOn_iff.mp
    ((isCompact_Icc.prod isCompact_Icc).uniformContinuousOn_of_continuous hu) e he
  obtain ⟨δ,hδ,h⟩ := exists_between (lt_min ha (lt_min hb'
    (lt_min (sub_pos.mpr hp) (sub_pos.mpr hr))))
  simp only [lt_min_iff] at h
  have hsub : Icc (s-δ) (s+δ) ⊆ Icc p r := Icc_subset_Icc (by linarith) (by linarith)
  have hkn (x : ℝ) (hx : x ∈ K n) : x ∈ Icc a (2-a) := by
    unfold K at hx
    unfold a at *
    constructor <;> linarith [hx.1,hx.2]
  have hm : Measurable (g n) := by
    have hh : ContinuousOn (H s) (K n) := by
      intro x hx
      have hx' := hkn x hx
      exact ((hc s ⟨hp.le,hr.le⟩ x ⟨ha.trans_le hx'.1,by linarith [hx'.2]⟩).comp
        (f := fun y ↦ (s,y)) (continuousAt_const.prodMk_nhds continuousAt_id)).continuousWithinAt
    exact (hh.add continuousOn_const).measurable_piecewise continuousOn_const measurableSet_Icc
  refine ⟨δ,hδ,hsub,g n,hm,hgi n,hgn,?_⟩
  intro t ht x y hy hxy
  by_cases hx : x ∈ K n
  · have hy' : y ∈ Icc a (2-a) := by
      unfold K at hx
      unfold a at *
      constructor <;> linarith [hx.1,hx.2,(abs_le.mp hxy).1,(abs_le.mp hxy).2]
    have hd : dist (t,y) (s,x) < b := by
      rw [Prod.dist_eq,Real.dist_eq,Real.dist_eq,max_lt_iff,abs_lt]
      exact ⟨⟨by linarith [ht.1],by linarith [ht.2]⟩,hxy.trans_lt h.2.1⟩
    have hh := hb'' (x := (t,y)) ⟨hsub ht,hy'⟩ (y := (s,x)) ⟨⟨hp.le,hr.le⟩,hkn x hx⟩ hd
    rw [Real.dist_eq,abs_lt] at hh
    simp only [g,piecewise_eq_of_mem _ _ _ hx]
    change -e < H t y - H s x ∧ H t y - H s x < e at hh
    linarith
  simpa [g,hx] using hb t (hsub ht) y hy

private theorem shifted_gap {δ η L R x : ℝ} (hη : η ≤ 1 / 2) (hd : 2 * η ≤ δ)
    (hL : |L| ≤ η) (hR : |R| ≤ η) (hx : x ∈ Ioo (0 : ℝ) 2)
    (hy : x ∈ Ioo (-L) (2 + R)) :
    let y := (x+L)/(1 + (L + R) / 2)
    0 < 1 + (L + R) / 2 ∧ y ∈ Ioo (0 : ℝ) 2 ∧ |y-x| ≤ δ := by
  intro y
  obtain ⟨hl,hl'⟩ := abs_le.mp hL
  obtain ⟨hr,hr'⟩ := abs_le.mp hR
  have hb : 1/2 ≤ 1 + (L + R) / 2 := by linarith
  have hb' : 0 < 1 + (L + R) / 2 := by linarith
  refine ⟨hb',⟨div_pos (by linarith [hy.1]) hb',
    (div_lt_iff₀ hb').mpr (by linarith [hy.2])⟩,?_⟩
  have hδ := mul_le_mul_of_nonneg_left hb (show 0 ≤ δ by linarith)
  unfold y
  rw [div_sub' hb'.ne',abs_div,abs_of_pos hb',div_le_iff₀ hb',abs_le]
  constructor
  · nlinarith [mul_le_mul_of_nonneg_right hl (sub_pos.mpr hx.2).le,
      mul_le_mul_of_nonneg_right hr' hx.1.le]
  · nlinarith [mul_le_mul_of_nonneg_right hl' (sub_pos.mpr hx.2).le,
      mul_le_mul_of_nonneg_right hr hx.1.le]

/-- A deterministic neighborhood and a deterministic negative margin apply
simultaneously to all feasible endpoint trials, including data-dependent trials. -/
theorem moving_curvature (hs : 0 < s) (h1 : s < 1)
    (sample : IIDSample P (law (subuniformParam s))) :
    ∃ η > 0, η ≤ 1/2 ∧ Icc (s-η) (s+η) ⊆ Ioo (0 : ℝ) 1 ∧ ∃ c > 0,
      ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ L R : ℝ, |L| ≤ η → |R| ≤ η →
        (∀ i : Fin n, sample.obs i ω ∈ Ioo (-L) (2 + R)) → ∀ t ∈ Icc (s-η) (s+η),
        (∑ i : Fin n, hess t ((sample.obs i ω+L)/(1 + (L + R) / 2))) ≤ -(n : ℝ)*c := by
  let := boundedCap_probability h1 (subuniformParam_cap hs h1)
  obtain ⟨p,hp,hps⟩ := exists_between hs
  obtain ⟨r,hsr,hr⟩ := exists_between h1
  obtain ⟨C,hC,hb⟩ := hess_bound hp hr
  obtain ⟨δ,hδ,hd,g,hm,hi,hg,hbound⟩ := negative_majorant (H := hess)
    (subuniform_support hs h1) hps hsr hC
    (fun t ht x hx ↦ hess_cont (hp.trans_le ht.1) hx)
    (fun t ht x hx ↦ (hb t ht x hx).1)
    (by
      rw [hess_mean hs h1]
      exact neg_neg_of_pos (physicalFixedEndpointShapeScore_variance_pos hs h1))
  let η := min (1/2) (δ/2)
  have hη : 0 < η := by unfold η; positivity
  have hη' : η ≤ 1/2 := min_le_left _ _
  have hd' : 2*η ≤ δ := by linarith [show η ≤ δ/2 from min_le_right _ _]
  have hsub : Icc (s-η) (s+η) ⊆ Icc (s-δ) (s+δ) := Icc_subset_Icc (by linarith) (by linarith)
  let c := -(∫ x, g x ∂law (subuniformParam s))/2
  refine ⟨η,hη,hη',fun _ ht ↦ ⟨hp.trans_le (hd (hsub ht)).1,
    (hd (hsub ht)).2.trans_lt hr⟩,c,by unfold c; linarith,?_⟩
  filter_upwards [sample.empiricalMean_tendsto_ae hm hi,observations hs h1 sample] with ω hw hx
  have hc : (∫ x, g x ∂law (subuniformParam s)) < -c := by unfold c; linarith
  filter_upwards [hw.eventually (gt_mem_nhds hc),eventually_gt_atTop 0] with n hn hn0
  intro L R hL hR hy t ht
  apply le_trans (b := ∑ i : Fin n, g (sample.obs i ω))
  · apply Finset.sum_le_sum
    intro i _
    have hh := shifted_gap hη' hd' hL hR (hx i) (hy i)
    exact hbound t (hsub ht) _ _ hh.2.1 hh.2.2
  rw [Fin.sum_univ_eq_sum_range (fun i ↦ g (sample.obs i ω)),neg_mul,← mul_neg]
  change empiricalMean sample g n ω < -c at hn
  rw [empiricalMean,smul_eq_mul,inv_mul_lt_iff₀ (by positivity)] at hn
  exact hn.le

private theorem log_shift_deriv {t x L R : ℝ} (ht : t ∈ Ioo (0 : ℝ) 1)
    (hb : 0 < 1 + (L + R) / 2) (hx : x ∈ Ioo (-L) (2 + R)) :
    HasDerivAt (fun u ↦ log (density x (param L R u)))
      (score t ((x+L)/(1 + (L + R) / 2))) t := by
  have hy : (x+L)/(1 + (L + R) / 2) ∈ Ioo (0 : ℝ) 2 :=
    ⟨div_pos (by linarith [hx.1]) hb,(div_lt_iff₀ hb).mpr (by linarith [hx.2])⟩
  apply ((log_deriv ht.1 ht.2 hy).sub_const (log (1 + (L + R) / 2))).congr_of_eventuallyEq
  filter_upwards [Ioo_mem_nhds ht.1 ht.2] with u hu
  rw [(density_shift hu.1 hu.2 hb hx).1,log_div (density_pos hu.1 hu.2 hy).ne' hb.ne']

theorem moving_strictConcave (hs : 0 < s) (h1 : s < 1)
    (sample : IIDSample P (law (subuniformParam s))) :
    ∃ η > 0, ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ L R : ℝ, |L| ≤ η → |R| ≤ η →
      (∀ i : Fin n, sample.obs i ω ∈ Ioo (-L) (2 + R)) →
      StrictConcaveOn ℝ (Icc (s-η) (s+η))
        (fun t ↦ ∑ i : Fin n, log (density (sample.obs i ω) (param L R t))) := by
  obtain ⟨η,hη,hη',hd,c,hc,hw⟩ := moving_curvature hs h1 sample
  refine ⟨η,hη,?_⟩
  filter_upwards [hw] with ω hω
  filter_upwards [hω,eventually_gt_atTop 0] with n hn hn0
  intro L R hL hR hx
  let y (i : Fin n) := (sample.obs i ω+L)/(1 + (L + R) / 2)
  let G (t : ℝ) := ∑ i, score t (y i)
  have hb : 0 < 1 + (L + R) / 2 := by linarith [(abs_le.mp hL).1,(abs_le.mp hR).1]
  have hy (i) : y i ∈ Ioo (0 : ℝ) 2 :=
    ⟨div_pos (by linarith [(hx i).1]) hb,(div_lt_iff₀ hb).mpr (by linarith [(hx i).2])⟩
  have hF (t) (ht : t ∈ Icc (s-η) (s+η)) : HasDerivAt
      (fun t ↦ ∑ i : Fin n, log (density (sample.obs i ω) (param L R t))) (G t) t :=
    HasDerivAt.fun_sum (A := fun i : Fin n ↦ fun t ↦ log (density (sample.obs i ω) (param L R t)))
      fun i _ ↦ log_shift_deriv (hd ht) hb (hx i)
  have hG (t) (ht : t ∈ Icc (s-η) (s+η)) : HasDerivAt G (∑ i, hess t (y i)) t :=
    HasDerivAt.fun_sum (A := fun i t ↦ score t (y i)) fun i _ ↦ score_deriv (hd ht).1 (hy i)
  have hneg : StrictAntiOn G (Icc (s-η) (s+η)) := by
    apply strictAntiOn_of_deriv_neg (convex_Icc _ _)
      (fun t ht ↦ (hG t ht).continuousAt.continuousWithinAt)
    intro t ht
    rw [(hG t (interior_subset ht)).deriv]
    exact (hn L R hL hR hx t (interior_subset ht)).trans_lt
      (mul_neg_of_neg_of_pos (neg_neg_of_pos (by positivity)) hc)
  apply StrictAntiOn.strictConcaveOn_of_deriv (convex_Icc _ _)
    (fun t ht ↦ (hF t ht).continuousAt.continuousWithinAt)
  intro t ht u hu htu
  rw [(hF t (interior_subset ht)).deriv,(hF u (interior_subset hu)).deriv]
  exact hneg (interior_subset ht) (interior_subset hu) htu

end Asymptotics.TukeyLambdaRegular.MovingShape
