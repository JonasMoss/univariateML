module

public import Asymptotics.Families.PowbendBoundary
public import Asymptotics.Families.PowbendConsistency
public import Mathlib.Probability.CentralLimitTheorem
import Asymptotics.Face.Halfspace
import Mathlib.Analysis.Convex.Deriv
import Mathlib.Probability.Distributions.Gaussian.Fernique
import Mathlib.MeasureTheory.Integral.Bochner.SumMeasure

set_option linter.style.header false

/-!
# A fitted power-bend cutoff with true value zero

For a fixed exponent above three the rank variance is finite and positive.
The exact global cutoff multiplied by the square root of the sample size
converges to the positive part of a centered Gaussian divided by information.

## Deviations

The weak limit holds for an exponent fixed above three. The final
positive-cutoff results treat exponents at most two. The estimator takes
value zero on nonattainment, an almost surely eventually irrelevant
convention.
-/

@[expose] public section

open scoped ENNReal
open Set MeasureTheory ProbabilityTheory Filter Topology Real
open UnivariateML.Powbend

namespace Asymptotics.Powbend.Boundary

noncomputable section

variable {s : ℝ} {n : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem rank_mass (hs : 1 < s) (k : ℕ) :
    (law (s, 0)).real {k} = weight (s, 0) k / Z (s, 0) := by
  rw [measureReal_def, singleton_mass, ENNReal.toReal_ofReal (exp_pos _).le,
    logMass, exp_sub, exp_log (Z_pos (valid hs le_rfl))]
  rfl

theorem rank_mass_sq (hs : 1 < s) (k : ℕ) :
    (law (s, 0)).real {k} * rank k ^ 2 = weight (s-1-1, 0) k / Z (s, 0) := by
  rw [rank_mass hs, lower_power, lower_power]
  ring

theorem rank_L2 (hs : 3 < s) : MemLp rank 2 (law (s, 0)) := by
  let _ := prob (valid (show 1 < s by linarith) le_rfl)
  apply (memLp_two_iff_integrable_sq Measurable.of_discrete.aestronglyMeasurable).mpr
  rw [← Measure.sum_smul_dirac (law (s, 0))]
  apply integrable_sum_dirac (fun i ↦ measure_ne_top _ _)
  have he (k : ℕ) : ((law (s, 0)) {k}).toReal * ‖rank k ^ 2‖ =
      weight (s-1-1, 0) k / Z (s, 0) := by
    rw [Real.norm_of_nonneg (sq_nonneg _)]
    exact rank_mass_sq (by linarith) k
  simp_rw [he]
  exact (summable_weight (valid (show 1 < s-1-1 by linarith) le_rfl)).div_const _

theorem rank_mean (hs : 3 < s) : (∫ k, rank k ∂law (s, 0)) = mean s 0 := by
  let _ := prob (valid (show 1 < s by linarith) le_rfl)
  rw [integral_countable ((rank_L2 hs).integrable (by norm_num)), mean, Z, ← tsum_div_const]
  refine tsum_congr (fun k ↦ ?_)
  rw [smul_eq_mul, rank_mass (by linarith), lower_power]
  ring

theorem rank_variance (hs : 3 < s) : Var[rank; law (s, 0)] = info s := by
  let _ := prob (valid (show 1 < s by linarith) le_rfl)
  have hi := (memLp_two_iff_integrable_sq
    (rank_L2 hs).aestronglyMeasurable).mp (rank_L2 hs)
  rw [variance_eq_sub (rank_L2 hs), rank_mean hs, info]
  congr 1
  change (∫ k, rank k ^ 2 ∂law (s, 0)) = _
  rw [integral_countable hi, Z, ← tsum_div_const]
  exact tsum_congr (rank_mass_sq (by linarith))

theorem info_pos (hs : 3 < s) : 0 < info s := by
  let _ := prob (valid (show 1 < s by linarith) le_rfl)
  rw [← rank_variance hs]
  apply lt_of_le_of_ne (variance_nonneg _ _)
  intro hz
  have h := ae_eq_integral_of_variance_eq_zero (rank_L2 hs) hz.symm
  have he (k : ℕ) : rank k = ∫ i, rank i ∂law (s, 0) := by
    by_contra hn
    rw [ae_iff] at h
    have hl : law (s, 0) {k} = 0 := measure_mono_null (singleton_subset_iff.mpr hn) h
    rw [singleton_mass, ENNReal.ofReal_eq_zero] at hl
    exact hl.not_gt (exp_pos _)
  have hh := (he 0).trans (he 1).symm
  norm_num [rank] at hh

def gain (s w : ℝ) : ℝ :=
  if w = 0 then (info s)⁻¹ else ((mean s 0 - mean s w) / w)⁻¹

theorem gain_limit (hs : 3 < s) :
    Tendsto (gain s) (𝓝[≥] 0) (𝓝 (info s)⁻¹) := by
  have h : ContinuousWithinAt (gain s) (Ioi 0) 0 := by
    unfold ContinuousWithinAt
    rw [show gain s 0 = (info s)⁻¹ by simp [gain]]
    have hd := (hasDerivWithinAt_iff_tendsto_slope' (lt_irrefl _)).mp
      ((derivative_mean hs).mono Ioi_subset_Ici_self)
    have hh := hd.neg
    rw [neg_neg] at hh
    refine (hh.inv₀ (info_pos hs).ne').congr' ?_
    filter_upwards [self_mem_nhdsWithin] with w hw
    simp [gain, (show 0 < w from hw).ne', slope_def_field, ← neg_div]
  have he := h.insert
  rw [insert_Ioi] at he
  simpa [ContinuousWithinAt, show gain s 0 = (info s)⁻¹ by simp [gain]] using he

def fits (s : ℝ) (x : Fin n → ℕ) (w : ℝ) :=
  0 ≤ w ∧ IsMaxOn (objective s x) (Ici 0) w

open scoped Classical in
def estimate (s : ℝ) (x : Fin n → ℕ) : ℝ :=
  if h : ∃ w, fits s x w then h.choose else 0

open scoped Classical in
def factor (s : ℝ) (x : Fin n → ℕ) : ℝ :=
  if ∃ w, fits s x w then gain s (estimate s x) else 0

theorem fit_estimate (x : Fin n → ℕ) (h : ∃ w, fits s x w) :
    fits s x (estimate s x) := by
  unfold estimate
  rw [dite_eq_left h]
  exact h.choose_spec

theorem scaled_identity (hs : 3 < s) (x : Fin n → ℕ) :
    sqrt (n : ℝ) * estimate s x =
      max 0 (-((sqrt (n : ℝ))⁻¹ * (total x - n * mean s 0))) * factor s x := by
  by_cases hn : n = 0
  · subst n
    simp
  by_cases h : ∃ w, fits s x w
  · obtain ⟨hw, hm⟩ := fit_estimate x h
    unfold factor
    rw [ite_eq_left h]
    rcases hw.eq_or_lt with he|he
    · rw [← he] at hm ⊢
      have ht := contact (show 2 < s by linarith) x hm
      rw [max_eq_left (neg_nonpos.mpr
        (mul_nonneg (by positivity) (sub_nonneg.mpr ht))), zero_mul, mul_zero]
    · obtain ⟨ht, hu⟩ := positive_fit (show 2 < s by linarith) x
        (Nat.pos_of_ne_zero hn) he hm
      have hne : mean s 0 - mean s (estimate s x) ≠ 0 := by
        apply (sub_pos.mpr _).ne'
        exact lt_of_mul_lt_mul_left (ht.symm.trans_lt hu) (Nat.cast_nonneg _)
      rw [max_eq_right (neg_nonneg.mpr
        (mul_nonpos_of_nonneg_of_nonpos (by positivity) (sub_nonpos.mpr hu.le))), ht,
        gain, ite_eq_right he.ne']
      have hN : 0 < (n : ℝ) := by positivity
      have hsq := Real.sq_sqrt hN.le
      field_simp
      nlinarith [congrArg (fun y ↦ y * (mean s 0 - mean s (estimate s x))) hsq]
  · simp only [estimate, factor, dite_eq_right h, ite_eq_right h, mul_zero]

theorem ae_fit (sample : IIDSample P (law (s, 0))) (hs : 1 < s) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, fits s (data sample n ω) (estimate s (data sample n ω)) := by
  have hf : (s, 0) ∈ fixS s := rfl
  filter_upwards [eventual_unique sample (valid hs le_rfl)
    (isClosed_eq continuous_fst continuous_const) (convex_fixS s) hf] with ω hw
  filter_upwards [hw] with n hn
  obtain ⟨⟨t, w⟩, ⟨hq, hm⟩, _⟩ := hn
  have he : t = s := hq.2
  subst t
  apply fit_estimate
  exact ⟨w, (mem_domain.mp hq.1).1, fun u hu ↦ hm
    (show (s, u) ∈ domain ∩ fixS s from ⟨valid hs hu, rfl⟩)⟩

theorem ae_factor (sample : IIDSample P (law (s, 0))) (hs : 3 < s) :
    ∀ᵐ ω ∂P, Tendsto (fun n ↦ factor s (data sample n ω)) atTop (𝓝 (info s)⁻¹) := by
  have hs' : 1 < s := by linarith
  filter_upwards [ae_fit sample hs', strong_consistency sample (valid hs' le_rfl)] with ω hw hc
  let q (n : ℕ) := estimate s (data sample n ω)
  have he := hc (fun n ↦ (s, q n)) (by
    filter_upwards [hw] with n hn
    exact ⟨valid hs' hn.1, hn.2 (show (0:ℝ) ∈ Ici 0 from le_rfl)⟩)
  have ht : Tendsto q atTop (𝓝[≥] 0) :=
    tendsto_nhdsWithin_iff.mpr ⟨(continuous_snd.tendsto _).comp he, hw.mono (fun _ hn ↦ hn.1)⟩
  refine ((gain_limit hs).comp ht).congr' ?_
  filter_upwards [hw] with n hn
  unfold factor
  rw [ite_eq_left (show ∃ w, fits s (data sample n ω) w from ⟨_, hn⟩)]
  rfl

def centeredSum (sample : IIDSample P (law (s, 0))) (n : ℕ) (ω : Ω) : ℝ :=
  (sqrt (n:ℝ))⁻¹ * (total (data sample n ω) - n * mean s 0)

theorem rank_clt [IsProbabilityMeasure P] (sample : IIDSample P (law (s, 0))) (hs : 3 < s) :
    TendstoInDistribution (centeredSum sample) atTop id (fun _ ↦ P)
      (gaussianReal 0 (info s).toNNReal) := by
  let X (i : ℕ) := rank ∘ sample.obs i
  have hm : Measurable rank := Measurable.of_discrete
  have hind : iIndepFun X P := sample.independent.comp (fun _ ↦ rank) (fun _ ↦ hm)
  have hid (i : ℕ) : IdentDistrib (X i) (X 0) P P := (sample.identDistrib i 0).comp hm
  have hbase : IdentDistrib (X 0) rank P (law (s, 0)) :=
    ((sample.law 0).identDistrib HasLaw.id).comp hm
  have hvar : Var[X 0; P] = info s := hbase.variance_eq.trans (rank_variance hs)
  have hm0 : (∫ ω, X 0 ω ∂P) = mean s 0 := hbase.integral_eq.trans (rank_mean hs)
  have hclt := tendstoInDistribution_inv_sqrt_mul_sum_sub
    (HasLaw.id (μ := gaussianReal 0 Var[X 0; P].toNNReal))
    ((sample.law 0).memLp_comp (rank_L2 hs)) hind hid
  rw [hvar, hm0] at hclt
  refine hclt.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) EventuallyEq.rfl
  simp only [centeredSum, total, data, X, Function.comp_apply]
  rw [← Fin.sum_univ_eq_sum_range]

/-- Root-n cutoff distribution at fixed s > 3 and true cutoff zero. In
particular the Gaussian is projected onto the admissible half-line. -/
theorem cutoff_limit [IsProbabilityMeasure P] (sample : IIDSample P (law (s, 0))) (hs : 3 < s) :
    TendstoInDistribution
      (fun (n : ℕ) ω ↦ sqrt (n:ℝ) * estimate s (data sample n ω)) atTop
      (fun z : ℝ ↦ max 0 (-z) * (info s)⁻¹)
      (fun _ ↦ P) (gaussianReal 0 (info s).toNNReal) := by
  have hclt := rank_clt sample hs
  let F (n : ℕ) (ω : Ω) := factor s (data sample n ω)
  have hF (n : ℕ) : AEMeasurable (F n) P := by
    have hm : AEMeasurable (data sample n) P :=
      AEMeasurable.of_eval fun i ↦ (sample.law i).aemeasurable
    exact (measurable_of_countable (f := factor s (n := n))).comp_aemeasurable hm
  have hlim : TendstoInMeasure P F atTop (fun _ ↦ (info s)⁻¹) :=
    tendstoInMeasure_of_tendsto_ae (fun n ↦ (hF n).aestronglyMeasurable) (ae_factor sample hs)
  have hj := hclt.continuous_comp_prodMk_of_tendstoInMeasure_const
    (g := fun z : ℝ × ℝ ↦ max 0 (-z.1) * z.2) (by fun_prop) hlim hF
  refine hj.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) EventuallyEq.rfl
  simp only [scaled_identity hs, F, centeredSum]

/-- The right score can be infinite. A zero maximizing cutoff would bound
every finite sum of first moments by the observed mean, forcing summability. -/
theorem contact_requires_finite_mean (hs : 1 < s) (x : Fin n → ℕ) (hn : 0 < n)
    (hm : IsMaxOn (objective s x) (Ici 0) 0) : 2 < s := by
  let b := total x / n
  have hn' : (0 : ℝ) < n := by positivity
  have hZ := Z_pos (valid hs le_rfl)
  have hbound (t : ℝ) (ht : 0 ≤ t) :
      Z (s, 0) * exp (-t * b) ≤ Z (s, t) := by
    have h := hm (show t ∈ Ici 0 from ht)
    change logLik x (s, t) ≤ logLik x (s, 0) at h
    simp only [logLik, logMass, potential, zero_mul, sub_zero, Finset.sum_sub_distrib,
      Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, ← Finset.mul_sum] at h
    change (-s * ∑ i, log (rank (x i))) - t * total x - n * log (Z (s, t)) ≤
      (-s * ∑ i, log (rank (x i))) - n * log (Z (s, 0)) at h
    rw [← Real.log_le_log_iff (mul_pos hZ (exp_pos _)) (Z_pos (valid hs ht)),
      log_mul hZ.ne' (exp_pos _).ne', log_exp]
    apply le_of_mul_le_mul_left _ hn'
    have he : (n:ℝ) * b = total x := mul_div_cancel₀ _ hn'.ne'
    linarith [congrArg (t * ·) he]
  suffices Summable (weight (s-1, 0)) by linarith [(summable_face _).mp this]
  apply summable_of_sum_le (fun k ↦ (weight_pos _ k).le) (c := Z (s, 0) * b)
  intro K
  have hpart (t : ℝ) (ht : 0 ≤ t) :
      ∑ k ∈ K, (weight (s, 0) k - weight (s, t) k) ≤ Z (s, 0) - Z (s, 0) * exp (-t * b) := by
    refine le_trans ?_ (sub_le_sub_left (hbound t ht) (Z (s, 0)))
    unfold Z
    rw [← (summable_weight (valid hs le_rfl)).tsum_sub (summable_weight (valid hs ht))]
    apply ((summable_weight (valid hs le_rfl)).sub
      (summable_weight (valid hs ht))).sum_le_tsum
    intro k _
    apply sub_nonneg.mpr
    rw [weight, weight, exp_le_exp, potential, potential]
    dsimp
    linarith [mul_nonneg ht (rank_pos k).le]
  let f (k : ℕ) (t : ℝ) := weight (s, 0) k - weight (s, t) k
  let g (t : ℝ) := Z (s, 0) - Z (s, 0) * exp (-t * b)
  have hf : HasDerivAt (fun t ↦ ∑ k ∈ K, f k t) (∑ k ∈ K, weight (s-1, 0) k) 0 := by
    apply HasDerivAt.fun_sum
    intro k _
    simpa [f] using (derivative_atom s 0 k).const_sub (weight (s, 0) k)
  have hg : HasDerivAt g (Z (s, 0) * b) 0 := by
    have hh := (((hasDerivAt_id' (0:ℝ)).neg.mul_const b).exp.const_mul (Z (s, 0)))
    simpa [g] using hh.const_sub (Z (s, 0))
  have hl := (hasDerivWithinAt_iff_tendsto_slope' (show (0:ℝ) ∉ Ioi 0 from lt_irrefl _)).mp
    hf.hasDerivWithinAt
  have hr := (hasDerivWithinAt_iff_tendsto_slope' (show (0:ℝ) ∉ Ioi 0 from lt_irrefl _)).mp
    hg.hasDerivWithinAt
  apply le_of_tendsto_of_tendsto hl hr
  filter_upwards [self_mem_nhdsWithin] with t ht
  rw [slope_def_field, slope_def_field]
  apply div_le_div_of_nonneg_right _ (sub_nonneg.mpr (le_of_lt ht))
  simp only [f, g, sub_self, Finset.sum_const_zero, neg_zero, zero_mul, exp_zero, mul_one, sub_zero]
  exact hpart t (le_of_lt ht)

/-- When a held exponent lies in (1, 2], contact with zero never maximizes
the likelihood on a nonempty sample. The fallback is eventually unnecessary. -/
theorem eventual_positive_fixed (sample : IIDSample P (law (s, 0))) (hs : 1 < s) (hu : s ≤ 2) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, 0 < estimate s (data sample n ω) := by
  filter_upwards [ae_fit sample hs] with ω hw
  filter_upwards [hw, eventually_gt_atTop (0:ℕ)] with n hn hpos
  refine lt_of_le_of_ne hn.1 ?_
  intro h
  have hm := hn.2
  rw [← h] at hm
  exact hu.not_gt (contact_requires_finite_mean hs _ hpos hm)

/-- At true exponent strictly between one and two, the unrestricted fit
eventually has a strictly positive cutoff despite the zero true value. -/
theorem eventual_positive_joint (sample : IIDSample P (law (s, 0))) (hs : 1 < s) (hu : s < 2) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q ∈ domain,
      IsMaxOn (logLik (data sample n ω)) domain q → 0 < q.2 := by
  filter_upwards [eventual_separation sample (valid hs le_rfl)
    (2-s) (sub_pos.mpr hu)] with ω hw
  filter_upwards [hw, eventually_gt_atTop (0:ℕ)] with n hn hpos
  rintro ⟨t, w⟩ hq hm
  rcases hq with hq|⟨rfl, hq⟩
  · exact hq
  have hd := hn (t, 0) (valid hq le_rfl) (hm (valid hs le_rfl))
  have hd' : |t-s| < 2-s := by
    rw [Prod.dist_eq] at hd
    exact (Real.dist_eq _ _).symm ▸ (lt_of_le_of_lt (le_max_left _ _) hd)
  have ht := contact_requires_finite_mean hq (data sample n ω) hpos
    (fun u h ↦ hm (valid hq h))
  linarith [le_abs_self (t-s)]

theorem contact_iff (hs : 2 < s) (x : Fin n → ℕ) (hn : 0 < n) :
    IsMaxOn (objective s x) (Ici 0) 0 ↔ (n : ℝ) * mean s 0 ≤ total x := by
  refine ⟨contact hs x, ?_⟩
  intro h w hw
  change objective s x w ≤ objective s x 0
  rcases (show 0 ≤ w from hw).eq_or_lt with he|he
  · exact le_of_eq (congrArg (objective s x) he.symm)
  have hc := (strict_objective (show 1 < s by linarith) x hn).concaveOn
  have hl := hc.slope_le_of_hasDerivWithinAt le_rfl hw he (score hs le_rfl x)
  rw [slope_def_field, sub_zero] at hl
  have hh := (div_le_iff₀ he).mp (hl.trans (sub_nonpos.mpr h))
  rw [zero_mul] at hh
  exact sub_nonpos.mp hh

/-- Probability of actual maximization on the zeta face. This does not count
the fallback as face selection. -/
theorem contact_probability [IsProbabilityMeasure P] (sample : IIDSample P (law (s, 0)))
    (hs : 3 < s) :
    Tendsto (fun n ↦ P {ω | IsMaxOn (objective s (data sample n ω)) (Ici 0) 0})
      atTop (𝓝 (1/2 : ℝ≥0∞)) := by
  let v := (info s).toNNReal
  have hv : v ≠ 0 := (Real.toNNReal_pos.mpr (info_pos hs)).ne'
  let _ := nullSingletonClass_gaussianReal (μ := 0) hv
  have h := rank_clt sample hs
  have hnull : (gaussianReal 0 v).map id (frontier (Ici (0:ℝ))) = 0 := by
    rw [Measure.map_id, frontier_Ici, measure_singleton]
  have ht := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' h.tendsto hnull
  have half : gaussianReal 0 v (Ici 0) = 1/2 := by
    rw [show Ici (0:ℝ) = (fun x : ℝ ↦ -x) ⁻¹' Iic 0 by ext; simp,
      ← Measure.map_apply (by fun_prop) measurableSet_Iic, gaussianReal_map_neg,
      neg_zero, Face.gaussian_half_nonpositive v hv]
  change Tendsto (fun n ↦ (P.map (centeredSum sample n)) (Ici 0))
    atTop (𝓝 ((gaussianReal 0 v).map id (Ici 0))) at ht
  rw [Measure.map_id, half] at ht
  refine ht.congr' ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  rw [Measure.map_apply_of_aemeasurable (h.forall_aemeasurable n) measurableSet_Ici]
  congr 1
  ext ω
  change 0 ≤ centeredSum sample n ω ↔ IsMaxOn (objective s (data sample n ω)) (Ici 0) 0
  rw [centeredSum, contact_iff (show 2 < s by linarith) _ hn,
    mul_nonneg_iff_of_pos_left (by positivity : 0 < (sqrt (n:ℝ))⁻¹), sub_nonneg]

end
end Asymptotics.Powbend.Boundary

end
