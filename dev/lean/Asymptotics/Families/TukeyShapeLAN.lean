module

public import Asymptotics.Families.TukeyShapeInformation
public import Asymptotics.Basic.Empirical
import all Asymptotics.Families.TukeyFixedEndpointShape
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyBoundedCap
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Shape likelihood on compact local windows

A strong law in the space of continuous functions controls the empirical
second derivative on a fixed compact shape interval. The same event gives
local strict concavity and a uniform quadratic expansion on every bounded
root-n window. The score CLT is in TukeyFixedEndpointShape.

## Deviations

This is the pure shape direction on the standardized support (0,2).
The shape lies strictly between zero and one.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.TukeyLambdaRegular.MovingShape

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {s : ℝ}

theorem observations (hs : 0 < s) (h1 : s < 1)
    (sample : IIDSample P (law (subuniformParam s))) :
    ∀ᵐ ω ∂P, ∀ i, sample.obs i ω ∈ Ioo (0 : ℝ) 2 :=
  ae_all_iff.mpr fun i ↦ ((sample.law i).ae_iff
    (p := fun z ↦ z ∈ Ioo (0 : ℝ) 2) measurableSet_Ioo.mem).mpr (subuniform_support hs h1)

noncomputable def info (s : ℝ) (hs : 0 < s) :=
  Var[physicalFixedEndpointShapeScore s hs; law (subuniformParam s)]

theorem empirical_hess (hs : 0 < s) (h1 : s < 1)
    (sample : IIDSample P (law (subuniformParam s))) :
    ∀ᵐ ω ∂P, ∀ ε > 0, ∃ δ > 0, Icc (s-δ) (s+δ) ⊆ Ioo (0 : ℝ) 1 ∧
      ∀ᶠ n : ℕ in atTop, ∀ t ∈ Icc (s-δ) (s+δ),
        |empiricalMean sample (hess t) n ω + info s hs| < ε := by
  obtain ⟨p,hp,hps⟩ := exists_between hs
  obtain ⟨r,hsr,hr⟩ := exists_between h1
  let K := Icc p r
  let z : K := ⟨s,hps.le,hsr.le⟩
  have hc (x : ℝ) : Continuous fun t : K ↦ (Ioo (0 : ℝ) 2).indicator (hess t) x := by
    by_cases hx : x ∈ Ioo (0 : ℝ) 2
    · simp only [indicator_of_mem hx]
      apply continuous_iff_continuousAt.mpr
      intro t
      exact (hess_cont (hp.trans_le t.2.1) hx).comp (f := fun u : K ↦ (u.val,x))
        (continuous_subtype_val.continuousAt.prodMk_nhds continuousAt_const)
    · simp only [indicator_of_notMem hx]
      exact continuous_const
  let v (x : ℝ) : C(K, ℝ) := ⟨_,hc x⟩
  have he (x : ℝ) (hx : x ∈ Ioo (0 : ℝ) 2) (t : K) : v x t = hess t x :=
    indicator_of_mem hx _
  have hm : Measurable v := by
    apply ContinuousMap.measurable_iff_eval.mpr
    intro t
    have h : ContinuousOn (hess t) (Ioo (0 : ℝ) 2) := by
      intro x hx
      exact ((hess_cont (hp.trans_le t.2.1) hx).comp (f := fun y ↦ (t.val,y))
        (continuousAt_const.prodMk_nhds continuousAt_id)).continuousWithinAt
    convert h.measurable_piecewise (g := fun _ ↦ 0) continuousOn_const measurableSet_Ioo using 1
    ext x
    change (Ioo (0 : ℝ) 2).indicator (hess t) x = _
    by_cases hx : x ∈ Ioo (0 : ℝ) 2 <;> simp [hx]
  obtain ⟨C,hC,hb⟩ := quadratic_bound hp hr
  have hi : Integrable v (law (subuniformParam s)) := by
    apply ((weightLog_law hs h1).const_mul C).mono' hm.aestronglyMeasurable
    filter_upwards [subuniform_support hs h1] with x hx
    apply (ContinuousMap.norm_le _ (by unfold weightLog; positivity)).mpr
    intro t
    rw [he x hx,Real.norm_eq_abs]
    exact (le_add_of_nonneg_right (sq_nonneg _)).trans (hb t t.2 x hx)
  let W : C(K, ℝ) := ∫ x, v x ∂law (subuniformParam s)
  have hW : W z = -info s hs := by
    have hw : W z = ∫ x, v x z ∂law (subuniformParam s) :=
      ((ContinuousMap.evalCLM ℝ z).integral_comp_comm hi).symm
    exact hw.trans ((integral_congr_ae ((subuniform_support hs h1).mono
      fun x hx ↦ he x hx z)).trans (hess_mean hs h1))
  filter_upwards [sample.empiricalMean_tendsto_ae hm hi, observations hs h1 sample] with ω hw hx
  intro ε hε
  obtain ⟨a, ha, heps⟩ := Metric.continuousAt_iff.mp (W.continuous.continuousAt (x := z))
    (ε/2) (by positivity)
  obtain ⟨δ,hδ,hd⟩ := exists_between (show 0 < min a (min (s-p) (r-s)) by
    exact lt_min ha (lt_min (by linarith) (by linarith)))
  simp only [lt_min_iff] at hd
  have hk : Icc (s-δ) (s+δ) ⊆ K := Icc_subset_Icc (by linarith) (by linarith)
  refine ⟨δ,hδ,fun t ht ↦ ⟨hp.trans_le (hk ht).1, (hk ht).2.trans_lt hr⟩,?_⟩
  filter_upwards [Metric.tendsto_nhds.mp hw (ε/2) (by positivity)] with n hn
  intro t ht
  let u : K := ⟨t,hk ht⟩
  have htu : dist u z < a := by
    change dist t s < a
    rw [Real.dist_eq,abs_lt]
    constructor <;> linarith [ht.1,ht.2]
  have hme : empiricalMean sample v n ω u = empiricalMean sample (hess t) n ω := by
    simp only [empiricalMean, ContinuousMap.smul_apply, ContinuousMap.sum_apply, he _ (hx _)]
    rfl
  have hb' := (ContinuousMap.norm_coe_le_norm (empiricalMean sample v n ω - W) u).trans_lt
    (show ‖empiricalMean sample v n ω - W‖ < ε/2 by rwa [dist_eq_norm] at hn)
  rw [ContinuousMap.sub_apply,hme,← dist_eq_norm] at hb'
  have hz := (dist_triangle _ _ _).trans_lt (add_lt_add hb' (heps htu))
  rwa [hW,Real.dist_eq,sub_neg_eq_add,add_halves] at hz

/-- A uniform curvature error controls the quadratic remainder, with no
third derivative assumption. -/
theorem quadratic_error {L G H : ℝ → ℝ} {a b t J e : ℝ}
    (hs : s ∈ Icc a b) (ht : t ∈ Icc a b) (he : 0 ≤ e)
    (hL : ∀ z ∈ Icc a b, HasDerivAt L (G z) z)
    (hG : ∀ z ∈ Icc a b, HasDerivAt G (H z) z)
    (hH : ∀ z ∈ Icc a b, |H z + J| ≤ e) :
    |L t - L s - ((t-s)*G s - J*(t-s)^2/2)| ≤ e * (t-s)^2 := by
  have hD (z : ℝ) (hz : z ∈ Icc a b) :
      HasDerivWithinAt (fun z ↦ G z + J*(z-s)) (H z + J) (Icc a b) z := by
    simpa using ((hG z hz).fun_add (((hasDerivAt_id' z).sub_const s).const_mul J)).hasDerivWithinAt
      (s := Icc a b)
  let D := Icc a b ∩ Icc (s-|t-s|) (s+|t-s|)
  have hB (z : ℝ) (hz : z ∈ D) : ‖G z - G s + J*(z-s)‖ ≤ e * |t-s| := by
    have h := (convex_Icc a b).norm_image_sub_le_of_norm_hasDerivWithin_le hD
      (fun y hy ↦ by rw [Real.norm_eq_abs]; exact hH _ hy) hs hz.1
    rw [sub_self,mul_zero,add_zero,add_sub_right_comm,Real.norm_eq_abs (z-s)] at h
    exact h.trans (mul_le_mul_of_nonneg_left (abs_le.mpr
      ⟨by linarith [hz.2.1], by linarith [hz.2.2]⟩) he)
  have hF (z : ℝ) (hz : z ∈ D) :
      HasDerivWithinAt (fun z ↦ L z - (z-s)*G s + J*(z-s)^2/2)
        (G z - G s + J*(z-s)) D z := by
    have h := (hasDerivAt_id' z).sub_const s
    exact (((hL z hz.1).sub (h.mul_const (G s))).add
      (((h.pow 2).const_mul J).div_const 2)).hasDerivWithinAt.congr_deriv (by ring)
  have h := ((convex_Icc a b).inter (convex_Icc _ _)).norm_image_sub_le_of_norm_hasDerivWithin_le
    hF hB ⟨hs,sub_le_self _ (abs_nonneg _),le_add_of_nonneg_right (abs_nonneg _)⟩
      ⟨ht, by linarith [neg_abs_le (t-s)], by linarith [le_abs_self (t-s)]⟩
  rw [Real.norm_eq_abs, Real.norm_eq_abs, mul_assoc, ← sq, sq_abs] at h
  convert h using 2
  ring

noncomputable def logLik (sample : IIDSample P (law (subuniformParam s)))
    (n : ℕ) (ω : Ω) (t : ℝ) :=
  ∑ i ∈ Finset.range n, log (density (sample.obs i ω) (subuniformParam t))

private theorem sample_derivs (sample : IIDSample P (law (subuniformParam s)))
    {ω : Ω} (hx : ∀ i, sample.obs i ω ∈ Ioo (0 : ℝ) 2)
    {n : ℕ} (hn : 0 < n) {t : ℝ} (ht : t ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (logLik sample n ω)
      (∑ i ∈ Finset.range n, score t (sample.obs i ω)) t ∧
    HasDerivAt (fun z ↦ ∑ i ∈ Finset.range n, score z (sample.obs i ω))
      ((n : ℝ) * empiricalMean sample (hess t) n ω) t := by
  rw [empiricalMean,smul_eq_mul,mul_inv_cancel_left₀ (by positivity : (n : ℝ) ≠ 0)]
  exact ⟨HasDerivAt.fun_sum (A := fun i z ↦ log (density (sample.obs i ω) (subuniformParam z)))
    (fun i _ ↦ log_deriv ht.1 ht.2 (hx i)), HasDerivAt.fun_sum
    (A := fun i z ↦ score z (sample.obs i ω)) (fun i _ ↦ score_deriv ht.1 (hx i))⟩

theorem local_strictConcave (hs : 0 < s) (h1 : s < 1)
    (sample : IIDSample P (law (subuniformParam s))) :
    ∀ᵐ ω ∂P, ∃ δ > 0, ∀ᶠ n : ℕ in atTop,
      StrictConcaveOn ℝ (Icc (s-δ) (s+δ)) (logLik sample n ω) := by
  have hJ : 0 < info s hs := physicalFixedEndpointShapeScore_variance_pos hs h1
  filter_upwards [empirical_hess hs h1 sample, observations hs h1 sample] with ω hw hx
  obtain ⟨δ,hδ,hd,he⟩ := hw _ hJ
  refine ⟨δ,hδ,?_⟩
  filter_upwards [he,eventually_gt_atTop 0] with n hn hn0
  have h := fun t ht ↦ sample_derivs sample hx hn0 (hd (a := t) ht)
  let G := fun t ↦ ∑ i ∈ Finset.range n, score t (sample.obs i ω)
  have hneg : StrictAntiOn G (Icc (s-δ) (s+δ)) := by
    apply strictAntiOn_of_deriv_neg (convex_Icc _ _)
      (fun t ht ↦ (h t ht).2.continuousAt.continuousWithinAt)
    intro t ht
    rw [(h t (interior_subset ht)).2.deriv]
    exact mul_neg_of_pos_of_neg (by positivity)
      (by linarith [(abs_lt.mp (hn t (interior_subset ht))).2])
  apply StrictAntiOn.strictConcaveOn_of_deriv (convex_Icc _ _)
    (fun t ht ↦ (h t ht).1.continuousAt.continuousWithinAt)
  intro t ht u hu htu
  rw [(h t (interior_subset ht)).1.deriv,(h u (interior_subset hu)).1.deriv]
  exact hneg (interior_subset ht) (interior_subset hu) htu

theorem shape_window {K δ : ℝ} (hδ : 0 < δ) :
    ∀ᶠ n : ℕ in atTop, ∀ u : ℝ, |u| ≤ K →
      s + u / √(n : ℝ) ∈ Icc (s-δ) (s+δ) := by
  have h := Real.tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  filter_upwards [h.eventually (eventually_ge_atTop (K/δ)),eventually_gt_atTop 0] with n hn hn'
  change K/δ ≤ √(n : ℝ) at hn
  intro u hu
  have hb : |u / √(n : ℝ)| ≤ δ := by
    rw [abs_div,abs_of_nonneg (sqrt_nonneg _),div_le_iff₀ (by positivity),mul_comm]
    exact hu.trans ((div_le_iff₀ hδ).mp hn)
  exact ⟨by linarith [(abs_le.mp hb).1],by linarith [(abs_le.mp hb).2]⟩

noncomputable def shapeQuadratic (hs : 0 < s) (sample : IIDSample P (law (subuniformParam s)))
    (n : ℕ) (ω : Ω) (u : ℝ) :=
  u * normalizedScore sample (physicalFixedEndpointShapeScore s hs) n ω - info s hs * u^2/2

theorem uniform_shape_lan (hs : 0 < s) (h1 : s < 1)
    (sample : IIDSample P (law (subuniformParam s))) :
    ∀ᵐ ω ∂P, ∀ K > 0, ∀ ε > 0, ∀ᶠ n : ℕ in atTop, ∀ u : ℝ, |u| ≤ K →
      |logLik sample n ω (s + u / √(n : ℝ)) - logLik sample n ω s -
        shapeQuadratic hs sample n ω u| < ε := by
  filter_upwards [empirical_hess hs h1 sample, observations hs h1 sample] with ω hw hx
  intro K hK ε hε
  let e := ε / (2*K^2)
  have he : 0 < e := by unfold e; positivity
  obtain ⟨δ,hδ,hd,hb⟩ := hw e he
  filter_upwards [hb,shape_window (K := K) (s := s) hδ,eventually_gt_atTop 0] with n hn ht hn'
  intro u hu
  have hn0 : 0 < (n : ℝ) := by positivity
  have hh := quadratic_error (s := s)
    (J := n * info s hs) (e := n * e)
    ⟨by linarith,by linarith⟩ (ht u hu) (by positivity)
    (fun t hz ↦ (sample_derivs sample hx hn' (hd hz)).1)
    (fun t hz ↦ (sample_derivs sample hx hn' (hd hz)).2)
    (fun t hz ↦ by
      rw [← mul_add,abs_mul,abs_of_pos hn0]
      exact mul_le_mul_of_nonneg_left (hn t hz).le hn0.le)
  have hg : (∑ i ∈ Finset.range n, score s (sample.obs i ω)) =
      ∑ i ∈ Finset.range n, physicalFixedEndpointShapeScore s hs (sample.obs i ω) :=
    Finset.sum_congr rfl fun i _ ↦ score_eq hs (hx i)
  rw [add_sub_cancel_left,hg,div_pow,sq_sqrt hn0.le] at hh
  unfold shapeQuadratic normalizedScore
  rw [smul_eq_mul]
  convert hh.trans_lt (show (n : ℝ)*e*(u^2/n) < ε from ?_) using 3
  · field_simp
  · rw [show (n : ℝ)*e*(u^2/n) = e*u^2 by field_simp]
    have hu2 := pow_le_pow_left₀ (abs_nonneg u) hu 2
    rw [sq_abs] at hu2
    refine (mul_le_mul_of_nonneg_left hu2 he.le).trans_lt ?_
    unfold e
    field_simp
    linarith

end Asymptotics.TukeyLambdaRegular.MovingShape
