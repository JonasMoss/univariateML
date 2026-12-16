module

public import Asymptotics.Families.GEVUnitDrift
import all Asymptotics.Endpoint.GEVModel
import all Asymptotics.Endpoint.GEVEdge
import all Asymptotics.Endpoint.GEVGlobalLimit
import all Asymptotics.Families.GEVHeldChord
import all Asymptotics.Families.GEVHeldChordLAN
import all UnivariateML.Family.Endpoint

set_option linter.style.header false

/-!
# GEV endpoint clearance with free location

At the true lower shape bound, every exact fit on a location-invariant
restriction containing the truth satisfies the same asymptotic balance.
The contact and bound-selection events coincide with high probability.

## Deviations

Existence is a separate question for general restrictions. The result
does not require tightness of the normalized shape. It compares the two
normalized errors after applying x ↦ x/(1+x) to each.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory

namespace Asymptotics.Endpoint.GEV.UnitScale

open Face UnitProfile

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {a e : ℝ} {S : Set Param}

/-- Restrictions such as held scale, held shape or the full fitting domain. -/
structure FreeLocation (a : ℝ) (S : Set Param) : Prop where
  domain : S ⊆ fitDomain
  mem : truth a ∈ S
  line : ∀ p ∈ S, ∀ μ : ℝ, (μ,p.2) ∈ S

theorem full (ha : 0 < a) : FreeLocation a fitDomain :=
  ⟨Subset.rfl, truth_domain ha, fun _ hp _ ↦ hp⟩

theorem held (ha : 0 < a) : FreeLocation a (heldChordDomain a 1 true) :=
  ⟨fun _ hp ↦ hp.1, ⟨truth_domain ha, (div_one a).symm⟩, fun _ hp _ ↦ hp⟩

noncomputable def clearance (e : ℝ) (s : IIDSample P (distanceLaw a 1))
    (M : EstimatorSequence Ω Param) (n : ℕ) (w : Ω) : ℝ :=
  Threshold.sampleMin s n w + ((chart (M.estimate n w)).1 - e)

noncomputable def exponent (M : EstimatorSequence Ω Param) (n : ℕ) (w : Ω) : ℝ :=
  (chart (M.estimate n w)).2.2

theorem score (ha : 0 < a) (hS : FreeLocation a S)
    (s : IIDSample P (distanceLaw a 1)) (M : EstimatorSequence Ω Param)
    (hf : FitsAt e S s M) {δ : ℝ} (hδ : 0 < δ) :
    ∀ᶠ nw in highProbability P,
      let b := exponent M nw.1 nw.2
      let m := Threshold.sampleMin s nw.1 nw.2
      let h := clearance e s M nw.1 nw.2
      (M.estimate nw.1 nw.2).2.2 < 0 ∧
      ((h = 0 ∧ b = 1) ∨ (0 < h ∧ 1 < b ∧ ∃ d : ℝ, |d - 1| ≤ δ ∧
        (b - 1) * (∑ i : Fin nw.1, (s.obs i nw.2 - m + h)⁻¹) = nw.1 / a * d)) := by
  let T := shiftedEstimator e M
  have hfit := centered_fits s M hf
  have hc := highProbability_tendsto (consistent ha s T hS.domain hS.mem hfit)
  have hchart : ContinuousAt chart (truth a) := by
    have hh : (truth a).2.2 ≠ 0 := by norm_num
    unfold chart
    fun_prop
  have ht := hchart.tendsto.comp hc
  rw [show chart (truth a) = (0,a,1) by simp [chart,div_neg_eq_neg_div]] at ht
  have hσ := hc.snd_nhds.fst_nhds
  have hr := (tendsto_const_nhds (x := a)).div hσ ha.ne'
  change Tendsto _ _ (𝓝 (a/a)) at hr
  rw [div_self ha.ne'] at hr
  have hh : ∀ᶠ nw in highProbability P, T.estimate nw.1 nw.2 ∈ S ∧
      IsMaxOn (fitLikelihood (fun i : Fin nw.1 ↦ s.obs i nw.2)) S (T.estimate nw.1 nw.2) :=
    highProbability_of_ae (by
      filter_upwards [eventually_gt_atTop (1 : ℕ)] with n hn
      exact hfit n hn)
  obtain ⟨K, _, hK⟩ := uniform_drift ha s
  obtain ⟨η,hη,hD⟩ := hK (δ/4) (by positivity)
  filter_upwards [hh, hD, highProbability_atTop P (eventually_gt_atTop (0 : ℕ)),
    hc.snd_nhds.snd_nhds.eventually (Iio_mem_nhds (show (truth a).2.2 < 0 by norm_num)),
    hσ.eventually (Ioo_mem_nhds (show a/2 < a by linarith) (show a < 2*a by linarith)),
    hr.eventually (Metric.ball_mem_nhds _ (show 0 < min 1 (δ/4) by positivity)),
    ht.fst_nhds.eventually (Metric.ball_mem_nhds _ hη),
    ht.snd_nhds.snd_nhds.eventually (Iio_mem_nhds (show (1 : ℝ) < 1+η by linarith))]
    with nw H HD hn hξ hs hr' hu hb'
  let p := T.estimate nw.1 nw.2
  let σ := p.2.1
  let b := (chart p).2.2
  let u := (chart p).1
  let D := fun i : Fin nw.1 ↦ s.obs i nw.2
  let m := Threshold.sampleMin s nw.1 nw.2
  change p.2.2 < 0 at hξ
  change a/2 < σ ∧ σ < 2*a at hs
  change b < 1+η at hb'
  change u ∈ Metric.ball (0 : ℝ) η at hu
  rw [Metric.mem_ball, Real.dist_eq, sub_zero] at hu
  change a/σ ∈ Metric.ball (1 : ℝ) (min 1 (δ/4)) at hr'
  rw [Metric.mem_ball, Real.dist_eq, lt_min_iff] at hr'
  have hσp : 0 < σ := (hS.domain H.1).1
  have hb : 1 ≤ b := (le_div_iff_of_neg hξ).mpr (by
    rw [one_mul]
    exact (hS.domain H.1).2.1)
  have he := candidate_chart hξ
  have hp : 0 < fitLikelihood D (candidate σ u b) := by
    rw [show candidate σ u b = p from he]
    refine lt_of_lt_of_le ?_ (H.2 hS.mem)
    apply Finset.prod_pos
    intro i _
    rw [unit_density ha (HD.1 i)]
    positivity
  have hm (x : ℝ) : fitLikelihood D (candidate σ x b) ≤ fitLikelihood D (candidate σ u b) := by
    rw [show candidate σ u b = p from he]
    apply H.2
    have hy : (candidate σ x b).2 = p.2 := by
      change (candidate σ u b).2 = p.2
      exact congrArg Prod.snd he
    rw [← Prod.eta (candidate σ x b), hy]
    exact hS.line p H.1 _
  obtain ⟨hl,j,hj⟩ := UnivariateML.Endpoint.min_spec hn D
  have hme : m = UnivariateML.Endpoint.sampleMin hn D := Threshold.sampleMin_eq_fin s hn _
  rw [← hme] at hl hj
  have hcl : clearance e s M nw.1 nw.2 = m + u := by
    simp only [clearance, m, u, p, T, shiftedEstimator, chart_shift]
  dsimp only
  rw [hcl]
  refine ⟨hξ, ?_⟩
  rcases contact_or_score hn hσp hb D hl ⟨j,hj⟩ hp hm with h | ⟨hh',hb₁,heq⟩
  · exact Or.inl h
  let v := drift D σ u b
  have hv : |v-1| ≤ δ/4 :=
    (HD.2.2 σ u b hs.1.le hs.2.le hu hb hb' (fun i ↦ by
      change 0 ≤ D i + u
      linarith [hl i])).1
  refine Or.inr ⟨hh',hb₁,a/σ*v,?_,?_⟩
  · rw [show a/σ*v - 1 = a/σ*(v-1) + (a/σ-1) by ring]
    apply (abs_add_le _ _).trans
    rw [abs_mul]
    have hle : |a/σ| ≤ 2 := by
      rw [abs_of_pos (div_pos ha hσp)]
      linarith [(abs_lt.mp hr'.1).2]
    linarith only [mul_le_mul hle hv (abs_nonneg _) (by norm_num : (0 : ℝ) ≤ 2),
      hr'.2,hδ]
  · change (b - 1) * (∑ i, (D i - m + (m+u))⁻¹) = _
    rw [heq]
    dsimp only [v]
    field_simp


theorem contact_iff (ha : 0 < a) (hS : FreeLocation a S)
    (s : IIDSample P (distanceLaw a 1)) (M : EstimatorSequence Ω Param)
    (hf : FitsAt e S s M) :
    Tendsto (fun n ↦ P {w | ¬ ((chart (M.estimate n w)).1 = e - Threshold.sampleMin s n w ↔
      (M.estimate n w).2.2 = -1)}) atTop (𝓝 0) := by
  change ∀ᶠ nw in highProbability P, (chart (M.estimate nw.1 nw.2)).1 =
    e - Threshold.sampleMin s nw.1 nw.2 ↔ (M.estimate nw.1 nw.2).2.2 = -1
  filter_upwards [score ha hS s M hf one_pos] with nw h
  have hx := h.1
  have he : exponent M nw.1 nw.2 = 1 ↔ (M.estimate nw.1 nw.2).2.2 = -1 := by
    unfold exponent
    simp only [chart, div_eq_iff hx.ne, one_mul, eq_comm]
  rw [← he]
  rcases h.2 with ⟨h0,h1⟩ | ⟨hp,hp',_⟩
  · unfold clearance at h0
    exact iff_of_true (by linarith) h1
  unfold clearance at hp
  exact iff_of_false (by intro h'; linarith) hp'.ne'

noncomputable def depth (M : EstimatorSequence Ω Param) (n : ℕ) (w : Ω) : ℝ :=
  sqrt n * (exponent M n w - 1)

noncomputable def offset (e : ℝ) (s : IIDSample P (distanceLaw a 1))
    (M : EstimatorSequence Ω Param) (n : ℕ) (w : Ω) : ℝ :=
  n * sqrt n * clearance e s M n w / a

theorem balance (ha : 0 < a) (hS : FreeLocation a S)
    (s : IIDSample P (distanceLaw a 1)) (M : EstimatorSequence Ω Param)
    (hf : FitsAt e S s M) {δ : ℝ} (hδ : 0 < δ) :
    ∀ᶠ nw in highProbability P,
      let t := depth M nw.1 nw.2
      let c := offset e s M nw.1 nw.2
      0 ≤ t ∧ 0 ≤ c ∧ ∃ d b : ℝ, |d - 1| ≤ δ ∧ |b| ≤ δ ∧ t = c * (d - t * b) := by
  let := distanceLaw_probability (α := 1) ha
  have : NullSingletonClass (distanceLaw a 1) := by
    rw [unit_distance ha]
    exact Threshold.exp_nullSingleton
  filter_upwards [score ha hS s M hf hδ,
    residual_small (edgeLaw ha one_pos) (edgeDensity_one_le ha le_rfl) s (div_pos hδ ha),
    highProbability_atTop P (eventually_gt_atTop (0 : ℕ))] with nw H hs hn
  rcases nw with ⟨n,w⟩
  dsimp only at H hs hn ⊢
  let h := clearance e s M n w
  let m := Threshold.sampleMin s n w
  let α := exponent M n w
  have hh : 0 ≤ h := H.2.elim (fun q ↦ q.1.ge) (fun q ↦ q.1.le)
  have hb : 1 ≤ α := H.2.elim (fun q ↦ q.2.ge) (fun q ↦ q.2.1.le)
  refine ⟨mul_nonneg (sqrt_nonneg _) (sub_nonneg.mpr hb),
    div_nonneg (mul_nonneg (by positivity) hh) ha.le, ?_⟩
  obtain ⟨j,hj,hj'⟩ := hs
  obtain ⟨hpos,hsum⟩ := hj' _ hh
  let R := ∑ i ∈ Finset.univ.erase j, (s.obs i w - m + h)⁻¹
  have hR : 0 ≤ R := Finset.sum_nonneg fun i hi ↦ (inv_pos.mpr (hpos i hi)).le
  obtain ⟨d,hd,heq⟩ : ∃ d : ℝ, |d - 1| ≤ δ ∧ ((h = 0 ∧ α = 1) ∨
      (0 < h ∧ (α - 1) * (h⁻¹ + R) = (n : ℝ) / a * d)) := by
    rcases H.2 with h0 | ⟨h1,_,d,hd,h2⟩
    · exact ⟨1, by simpa using hδ.le, Or.inl h0⟩
    refine ⟨d,hd,Or.inr ⟨h1,?_⟩⟩
    rw [← Finset.add_sum_erase _ _ (Finset.mem_univ j), hj, sub_self, zero_add] at h2
    exact h2
  refine ⟨d,_,hd,?_,endpoint_balance hn ha heq⟩
  rw [abs_of_nonneg (by positivity), mul_div_assoc, mul_comm a]
  exact (lt_div_iff₀ ha |>.mp hsum).le

theorem bounded_difference {t c δ : ℝ} (ht : 0 ≤ t) (hc : 0 ≤ c)
    (h : ∃ d b : ℝ, |d - 1| ≤ δ ∧ |b| ≤ δ ∧ t = c * (d - t * b)) :
    |t / (1 + t) - c / (1 + c)| ≤ δ := by
  obtain ⟨d,b,hd,hb,he⟩ := h
  have hδ := (abs_nonneg _).trans hd
  have h₁ : 0 < 1 + t := by positivity
  have h₂ : 0 < 1 + c := by positivity
  have hi : |d - 1 - t*b| ≤ (1+t)*δ := by
    apply (abs_sub _ _).trans
    rw [abs_mul, abs_of_nonneg ht, add_mul, one_mul]
    exact add_le_add hd (mul_le_mul_of_nonneg_left hb ht)
  rw [div_sub_div _ _ h₁.ne' h₂.ne', show t*(1+c)-(1+t)*c = c*(d-1-t*b) by
    linear_combination he, abs_div, abs_mul, abs_of_nonneg hc,
    abs_of_pos (mul_pos h₁ h₂), div_le_iff₀ (mul_pos h₁ h₂)]
  exact (mul_le_mul_of_nonneg_left hi hc).trans (by nlinarith [mul_nonneg ht hδ])

/-- This comparison persists even along a subsequence escaping every
bounded interval on the root-n scale. -/
theorem normalized_difference (ha : 0 < a) (hS : FreeLocation a S)
    (s : IIDSample P (distanceLaw a 1)) (M : EstimatorSequence Ω Param)
    (hf : FitsAt e S s M) :
    TendstoInMeasure P (fun n w ↦ depth M n w / (1 + depth M n w) -
      offset e s M n w / (1 + offset e s M n w)) atTop (fun _ ↦ 0) := by
  apply tendstoInMeasure_iff_dist.mpr
  intro ε hε
  simp only [Real.dist_eq, sub_zero, ← not_lt]
  rw [← highProbability_iff (Q := fun nw ↦ |depth M nw.1 nw.2 / (1 + depth M nw.1 nw.2) -
    offset e s M nw.1 nw.2 / (1 + offset e s M nw.1 nw.2)| < ε)]
  filter_upwards [balance ha hS s M hf (half_pos hε)] with nw h
  exact (bounded_difference h.1 h.2.1 h.2.2).trans_lt (half_lt_self hε)

end Asymptotics.Endpoint.GEV.UnitScale

end
