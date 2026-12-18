module

public import Asymptotics.Families.NSBetaPairInformation
public import Asymptotics.Families.NSBetaPairCriticalLaw
import all Asymptotics.Edge.General

set_option linter.style.header false

/-!
# A regular one-sided peak for simultaneous beta fitting

At the ordinary square-root scale the width term has a nonzero
quadratic contribution. The remaining fluctuation of the curvature is
controlled by an ordinary law of large numbers for squared inverse gaps.

## Deviations

Standardized support and fixed shapes. The one-sided contrast fixes
the opposite endpoint at truth. The localization theorem below combines
this contrast with a faster one in either orientation.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.NSBetaPairRegular
open NSBetaMixedContrast NSBetaPairFractional Endpoint
open NSBetaConditionalTwoBelowTwoStatistics (reflect reflect_obs)
variable {a b : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem width (M ε : ℝ) (hM : 0 < M) (hε : 0 < ε) :
    ∀ᶠ n : ℕ in atTop, ∀ v : ℝ, |v| ≤ M →
      |(n:ℝ) * (log (1 + v / regularRate n) - v / regularRate n) + v^2/2| < ε := by
  let δ := min (1/2:ℝ) (ε / (12 * M^2))
  have hδ : 0 < δ := by unfold δ; positivity
  have hd : 6 * δ * M^2 < ε := by
    have hh := (le_div_iff₀ (by positivity : 0 < 12 * M^2)).mp
      (show δ ≤ ε / (12 * M^2) from min_le_right _ _)
    linarith
  filter_upwards [regularRate_atTop.eventually (eventually_gt_atTop (M/δ))] with n hn v hv
  have hr := (div_pos hM hδ).trans hn
  have hu : |v / regularRate n| ≤ δ * 1 := by
    rw [mul_one,abs_div,abs_of_pos hr,div_le_iff₀ hr,mul_comm]
    exact hv.trans ((div_lt_iff₀ hδ).mp hn).le
  have H := SupportCriticalLog.log_gap_error one_pos hδ.le (min_le_left _ _) hu
  rw [log_one,sub_zero,div_one] at H
  have hs : (n:ℝ) * (v / regularRate n)^2 = v^2 := by
    rw [div_pow,← mul_div_assoc,mul_comm,regularRate,sq_sqrt (Nat.cast_nonneg _)]
    exact mul_div_cancel_right₀ _ (by have : 0 < (n:ℝ) := sqrt_pos.mp hr; positivity)
  have h := mul_le_mul_of_nonneg_left H (Nat.cast_nonneg n : (0:ℝ) ≤ n)
  rw [← abs_of_nonneg (Nat.cast_nonneg n : (0:ℝ) ≤ n)] at h
  rw [← abs_mul,abs_of_nonneg (Nat.cast_nonneg n : (0:ℝ) ≤ n),mul_add,
    ← mul_div_assoc,hs,mul_left_comm (n:ℝ),hs] at h
  exact h.trans_lt ((mul_le_mul_of_nonneg_left
    (show v^2 ≤ M^2 by simpa using pow_le_pow_left₀ (abs_nonneg _) hv 2)
    (by positivity : 0 ≤ 6 * δ)).trans_lt hd)

theorem uniform_endpoint (ha : 2 < a) (hb : 0 < b) (s : IIDSample P (betaMeasure a b))
    (M ε : ℝ) (hM : 0 < M) (hε : 0 < ε) :
    Tendsto (fun n ↦ P {w | ∃ v : ℝ, |v| ≤ M ∧
      ε ≤ |contrast (fun i : Fin n ↦ s.obs i w) a b (v / regularRate n) 0 -
        contrast (fun i : Fin n ↦ s.obs i w) a b 0 0 -
        normalizedScore s (score a b) n w * v + info a b * v^2/2|}) atTop (𝓝 0) := by
  have ha0 : 0 < a := by linarith
  have ha1 : 0 < a - 1 := by linarith
  have hB : 0 < a + b - 1 := by linarith
  let := isProbabilityMeasureBeta ha0 hb
  have he := NSBetaEdge.edge ha0 hb
  let c := ∫ x, x⁻¹^2 ∂betaMeasure a b
  have hc : (a - 1) * c = (a + b - 1) + info a b := inverse_square ha hb
  have hc0 : 0 < c := pos_of_mul_pos_right (hc.symm ▸ add_pos hB (info_pos ha hb)) ha1.le
  have hA : TendstoInMeasure P (fun n w ↦
      (∑ i ∈ Finset.range n, (s.obs i w)⁻¹^2)/(regularRate n)^2) atTop (fun _ ↦ c) := by
    have hi := Edge.inverse_moment_integrable he.1 he.2 2 (by simpa using ha)
    have hl := s.empiricalMean_tendsto_ae (by fun_prop) hi
    apply tendstoInMeasure_of_tendsto_ae
    · intro n
      exact ((Finset.aemeasurable_fun_sum _ (fun i _ ↦
        ((measurable_inv.pow_const 2).comp_aemeasurable
          (s.law i).aemeasurable))).div_const _).aestronglyMeasurable
    filter_upwards [hl] with w hw
    refine hw.congr fun n ↦ ?_
    unfold empiricalMean regularRate
    rw [sq_sqrt (Nat.cast_nonneg _)]
    simp only [smul_eq_mul]
    ring
  have hgap := SupportCriticalLog.uniform_log_gap_at s regularRate_atTop hc0 hA
    (Edge.Gaussian.regular_clearance he.1 ha s) M (ε/2/(a-1)) hM (by positivity)
  have H := (ENNReal.tendsto_toReal_zero_iff (fun _ ↦ measure_ne_top _ _)).mp hgap
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [width M (ε/2/(a+b-1)) hM (by positivity)] with n hn
  apply measure_mono
  rintro w ⟨v,hv,hw⟩
  refine ⟨v,hv,?_⟩
  let u := v / regularRate n
  let D := (∑ i : Fin n, (log (s.obs i w + u) - log (s.obs i w))) -
    u * (∑ i : Fin n, (s.obs i w)⁻¹) + c*v^2/2
  let W := (n:ℝ) * (log (1+u) - u) + v^2/2
  have heq : contrast (fun i : Fin n ↦ s.obs i w) a b u 0 -
      contrast (fun i : Fin n ↦ s.obs i w) a b 0 0 -
      normalizedScore s (score a b) n w * v + info a b * v^2/2 =
      (a-1)*D - (a+b-1)*W := by
    unfold contrast normalizedScore score D W u regularRate
    simp only [add_zero,log_one,mul_zero,sub_zero,smul_eq_mul,Finset.sum_sub_distrib,
      Finset.sum_const,Finset.card_range,nsmul_eq_mul,← Finset.mul_sum]
    rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (s.obs i w)⁻¹)]
    linear_combination -(v^2/2) * hc
  rw [heq] at hw
  have hh := hw.trans (abs_sub _ _)
  rw [abs_mul,abs_mul,abs_of_pos ha1,abs_of_pos hB] at hh
  have hW : |W| * (a+b-1) < ε/2 := (lt_div_iff₀ hB).mp (hn v hv)
  change ε/2/(a-1) ≤ |D|
  rw [div_le_iff₀ ha1]
  linarith

theorem ready (ha : 2 < a) (hb : 0 < b) (s : IIDSample P (betaMeasure a b)) :
    Ready s regularRate (normalizedScore s (influence a b)) := by
  have ha0 : 0 < a := by linarith
  let := isProbabilityMeasureBeta ha0 hb
  rw [show normalizedScore s (influence a b) =
      fun n w ↦ normalizedScore s (score a b) n w / info a b from
      funext fun n ↦ funext (influence_eq s n)]
  refine NSBetaPairCritical.quadratic_ready s regularRate_atTop (info_pos ha hb)
    ?_ ?_ (uniform_endpoint ha hb s)
  · simpa only [← influence_eq] using boundedInProbability_of_limit (oracle_limit ha hb s)
  · exact fun K hK ↦ (ENNReal.tendsto_toReal_zero_iff (fun _ ↦ measure_ne_top _ _)).mp
      (Edge.Gaussian.regular_clearance (NSBetaEdge.edge ha0 hb).1 ha s K hK)

/-- Attainment means a measurable sequence hits the unique global maximum
with probability tending to one. Every such sequence has the same limit. -/
structure Law (s : IIDSample P (betaMeasure a b)) (R S : ℕ → ℝ)
    (Q : Measure (ℝ × ℝ)) [IsProbabilityMeasure Q] : Prop where
  attained : ∃ m, ExactAt s R S m
  limit : ∀ m, ExactAt s R S m →
    TendstoInDistribution m.estimate atTop id (fun _ ↦ P) Q

/-- Combine a fast left endpoint with a regular right endpoint. The
reflected sample gives the law for the reversed shape order as well. -/
theorem pair (ha : 1 < a) (hb : 2 < b)
    (s : IIDSample P (betaMeasure a b)) (t : IIDSample P (betaMeasure b a))
    (ht : ∀ i w, t.obs i w = 1 - s.obs i w)
    {R : ℕ → ℝ} (hr : Tendsto R atTop atTop)
    (hfast : Tendsto (fun n : ℕ ↦ √(n:ℝ) / R n) atTop (𝓝 0))
    {X : ℕ → Ω → ℝ} (hx : Ready s R X) {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (h : TendstoInDistribution (fun n w ↦ (X n w,normalizedScore t (influence b a) n w))
      atTop id (fun _ ↦ P) (Q.prod (normal b a))) :
    Law s R regularRate (Q.prod (normal b a)) ∧
    Law t regularRate R ((normal b a).prod Q) := by
  have hprod : Tendsto (fun n : ℕ ↦ (n:ℝ) / (R n * regularRate n)) atTop (𝓝 0) := by
    refine hfast.congr fun n ↦ ?_
    unfold regularRate
    rw [div_mul_eq_div_div,div_right_comm,div_sqrt]
  have hprod' : Tendsto (fun n : ℕ ↦ (n:ℝ) / (regularRate n * R n)) atTop (𝓝 0) := by
    exact hprod.congr fun n ↦ by rw [mul_comm]
  have hs (i : ℕ) (w : Ω) : s.obs i w = 1 - t.obs i w := by rw [ht,sub_sub_cancel]
  have hy := ready hb (zero_lt_one.trans ha) t
  have hb1 : 1 < b := by linarith
  have L : Located s R regularRate (fun n w ↦ (X n w,normalizedScore t (influence b a) n w)) :=
    fun _ hε ↦ mixed_localization ha hb1 s t ht hr regularRate_atTop hprod hx hy hε
  have U : Located t regularRate R (fun n w ↦ (normalizedScore t (influence b a) n w,X n w)) :=
    fun _ hε ↦ mixed_localization hb1 ha t s hs regularRate_atTop hr hprod' hy hx hε
  refine ⟨⟨L.exists_exact,fun _ hm ↦ L.transfer h hm⟩,
    ⟨U.exists_exact,fun _ hm ↦ U.transfer ?_ hm⟩⟩
  have H := h.continuous_comp continuous_swap
  have he : (⟨(Q.prod (normal b a)).map (Prod.swap ∘ id),inferInstance⟩ :
      ProbabilityMeasure (ℝ × ℝ)) = ⟨((normal b a).prod Q).map id,inferInstance⟩ := by
    apply Subtype.ext
    change (Q.prod (normal b a)).map (Prod.swap ∘ id) = ((normal b a).prod Q).map id
    rw [Function.comp_id,Measure.prod_swap,Measure.map_id]
  exact ⟨H.forall_aemeasurable,aemeasurable_id,he ▸ H.tendsto⟩

end Asymptotics.NSBetaPairRegular
end
