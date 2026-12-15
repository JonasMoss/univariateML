module

public import Asymptotics.Families.GenBetaMovingConsistency
public import Asymptotics.Families.SupportEdgeCommon
public import Asymptotics.Families.GenBetaFreeCriticalFit
public import Asymptotics.Families.GenBetaFreeFractionalFit

set_option linter.style.header false

/-!
# Mixed-rate fits in negative log scale and free beta parameters

An outward displacement in powered units is a nonlinear coordinate
on the physical threshold. Inverting the coordinate on the feasible
set transports local optimality. A one-coordinate delta method gives
the limit jointly with all nuisance estimates.

## Deviations

These local fits use the truth. The threshold is a displacement in
negative log scale, so an outward movement has negative sign. Only
exponents in (1, 2] are considered here. Global localization and
agreement need separate proofs.
-/

public section

open Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.GenBetaJointLocal

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- A scalar delta method at any diverging rate with a companion statistic.
The companion can use a different normalization and need not be independent. -/
theorem delta_fst {Ω' E : Type*} [MeasurableSpace Ω'] {Q : Measure Ω'} [IsProbabilityMeasure Q]
    [NormedAddCommGroup E] [MeasurableSpace E] [BorelSpace E] [SecondCountableTopology E]
    {m : ℕ → Ω → ℝ} {r : ℕ → ℝ} {x D : ℝ} {φ : ℝ → ℝ}
    {Y : ℕ → Ω → E} {Z : Ω' → ℝ × E}
    (hr : Tendsto r atTop atTop) (hm : ∀ n, AEMeasurable (m n) P)
    (hφ : HasDerivAt φ D x) (hφm : Measurable φ)
    (h : TendstoInDistribution (fun n w ↦ (r n * (m n w - x), Y n w))
      atTop Z (fun _ ↦ P) Q) :
    TendstoInDistribution (fun n w ↦ (r n * (φ (m n w) - φ x), Y n w))
      atTop (fun w ↦ (D * (Z w).1, (Z w).2)) (fun _ ↦ P) Q := by
  have hlim := h.continuous_comp (show Continuous (fun z : ℝ × E ↦ (D * z.1, z.2)) by fun_prop)
  apply limit_of_sub_tendstoInMeasure hlim
    (fun n ↦ (((hφm.comp_aemeasurable (hm n)).sub_const _).const_mul _).prodMk
      (h.forall_aemeasurable n).snd)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le, ?_⟩
  intro η hη
  obtain ⟨R, hR, hT⟩ := boundedInProbability_of_limit (h.continuous_comp continuous_fst) η hη
  have hε' : 0 < ε / (R + 1) := by positivity
  have he := (Asymptotics.isLittleO_iff.mp hφ.hasFDerivAt.isLittleO) hε'
  obtain ⟨δ, hδ, hδ'⟩ := Metric.mem_nhds_iff.mp he
  filter_upwards [hT, hr.eventually (eventually_gt_atTop (R / δ + 1))] with n hn hrn
  have hr' : 0 < r n := by linarith [div_nonneg hR hδ.le]
  refine (measure_mono ?_).trans_lt hn
  intro w hw
  change R < ‖r n * (m n w - x)‖
  by_contra! hsmall
  have hnorm : r n * ‖m n w - x‖ ≤ R := by
    simpa [norm_mul, Real.norm_of_nonneg hr'.le] using hsmall
  have hd : ‖m n w - x‖ < δ := by
    by_contra! hbad
    have hh := mul_le_mul_of_nonneg_left hbad hr'.le
    have hlt := (div_lt_iff₀ hδ).mp (show R / δ < r n by linarith)
    linarith
  have hb := hδ' (show m n w ∈ Metric.ball x δ from by
    simpa [Metric.mem_ball, dist_eq_norm] using hd)
  change ‖φ (m n w) - φ x - (ContinuousLinearMap.toSpanSingleton ℝ D) (m n w - x)‖ ≤
    (ε / (R + 1)) * ‖m n w - x‖ at hb
  rw [ContinuousLinearMap.toSpanSingleton_apply, smul_eq_mul, mul_comm (m n w - x) D] at hb
  change ε ≤ ‖(r n * (φ (m n w) - φ x), Y n w) - (D * (r n * (m n w - x)), Y n w) - 0‖ at hw
  simp only [sub_zero, Prod.norm_def, Prod.fst_sub, Prod.snd_sub, sub_self, norm_zero,
    max_eq_left (norm_nonneg _)] at hw
  rw [show r n * (φ (m n w) - φ x) - D * (r n * (m n w - x)) =
    r n * (φ (m n w) - φ x - D * (m n w - x)) by ring, norm_mul,
    Real.norm_of_nonneg hr'.le] at hw
  have hle := mul_le_mul_of_nonneg_left hb hr'.le
  have hbound := mul_le_mul_of_nonneg_left hnorm hε'.le
  have hlt : ε / (R + 1) * R < ε := by
    calc
      _ < ε / (R + 1) * (R + 1) := mul_lt_mul_of_pos_left (by linarith) hε'
      _ = ε := div_mul_cancel₀ _ (by positivity)
  nlinarith only [hw, hle, hbound, hlt]

open GenBetaPowerLocal GenBetaMoving GenBetaFreeNuisance GenBetaFreeMixedJoint
open GenBetaHeldPowerMixed (threshold)
open GenBetaFreeMixedClip (feasible)

variable {k : ℕ} {p : V}
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "chart" => Held.chart

private noncomputable def unscale (p : V) (e : Fin k ↪ Fin 3) (n : ℕ) (r : ℝ) (z : ℝ × F) :=
  (threshold (p 0) (z.1 / r), Held.freeTruth e p + (sqrt (n : ℝ))⁻¹ • z.2)

private theorem unscale_chart (p : V) (e : Fin k ↪ Fin 3) (n : ℕ) (r : ℝ) (z : ℝ × F) :
    chart (Held.includeCoordinates e) p (Held.freeTruth e p) (unscale p e n r z).2 =
      scaledNuisance p e n z.2 := by
  simp [unscale, scaledNuisance, Held.chart, map_smul]

omit [IsProbabilityMeasure P] in
private theorem local_of_scaled (hp : p ∈ positiveDomain) (e : Fin k ↪ Fin 3)
    (s : IIDSample P (physicalLaw 0 p)) {n : ℕ} (hn : 0 < n)
    {r : ℕ → ℝ} (hr : 0 < r n) {z : ℝ × F} {ω : Ω}
    (hm : IsLocalMax (jointContrast p e r s n ω) z)
    (hf : feasible p e r s n ω z) :
    IsLocalMax (fun x : ℝ × F ↦ ∑ i ∈ Finset.range n,
      logKernel (chart (Held.includeCoordinates e) p (Held.freeTruth e p) x.2)
        (s.obs i ω - x.1)) (unscale p e n (r n) z) := by
  let g (x : ℝ × F) : ℝ × F :=
    (r n * (exp (-(p 0 * x.1)) - 1), sqrt (n : ℝ) • (x.2 - Held.freeTruth e p))
  have hs := (sqrt_pos.mpr (Nat.cast_pos.mpr hn : 0 < (n : ℝ))).ne'
  have hcont : Continuous g := by unfold g; fun_prop
  have hleft : g (unscale p e n (r n) z) = z := by
    apply Prod.ext
    · dsimp [g, unscale, threshold]
      rw [show -(p 0 * (-log (1 + z.1 / r n) / p 0)) = log (1 + z.1 / r n) by
        field_simp [hp.1.ne'], exp_log hf.2.1, add_sub_cancel_left, mul_div_cancel₀ _ hr.ne']
    · dsimp [g, unscale]
      rw [add_sub_cancel_left, smul_inv_smul₀ hs]
  have hright (x : ℝ × F) : unscale p e n (r n) (g x) = x := by
    apply Prod.ext
    · dsimp [g, unscale, threshold]
      rw [mul_div_cancel_left₀ _ hr.ne', add_sub_cancel, log_exp, neg_neg,
        mul_div_cancel_left₀ _ hp.1.ne']
    · dsimp [g, unscale]
      rw [inv_smul_smul₀ hs, add_sub_cancel]
  have ht : Tendsto g (𝓝 (unscale p e n (r n) z)) (𝓝 z) := by
    simpa only [hleft] using hcont.tendsto (unscale p e n (r n) z)
  have he : ∀ᶠ u in 𝓝 z, jointContrast p e r s n ω u ≤ jointContrast p e r s n ω z := hm
  have hClear : ∀ᶠ x in 𝓝 (unscale p e n (r n) z), ∀ i : Fin n, x.1 < s.obs i ω := by
    rw [Filter.eventually_all]
    exact fun i ↦ continuous_fst.continuousAt.eventually (gt_mem_nhds (hf.2.2 i))
  have heq (u : ℝ × F) (hu : ∀ i : Fin n, (unscale p e n (r n) u).1 < s.obs i ω) :
      (∑ i : Fin n, log (density (threshold (p 0) (u.1 / r n))
        (scaledNuisance p e n u.2) (s.obs i ω))) =
      ∑ i ∈ Finset.range n, logKernel
        (chart (Held.includeCoordinates e) p (Held.freeTruth e p) (unscale p e n (r n) u).2)
        (s.obs i ω - (unscale p e n (r n) u).1) := by
    rw [← Fin.sum_univ_eq_sum_range, unscale_chart]
    refine Finset.sum_congr rfl fun i _ ↦ ?_
    exact (congrArg log (density_eq_kernel (p := scaledNuisance p e n u.2) (hu i))).trans
      (log_exp _)
  refine show ∀ᶠ x in 𝓝 (unscale p e n (r n) z), _ from ?_
  filter_upwards [ht.eventually he, hClear] with x hx hc
  unfold jointContrast at hx
  rw [sub_le_sub_iff_right, heq _ hf.2.2, heq (g x) (by rwa [hright]), hright] at hx
  exact hx

private theorem local_law (hp : p ∈ positiveDomain) (e : Fin k ↪ Fin 3)
    (s : IIDSample P (physicalLaw 0 p)) {r : ℕ → ℝ}
    (hr : Tendsto r atTop atTop) {z : ℕ → Ω → ℝ × F}
    {Q : Measure (ℝ × F)} [IsProbabilityMeasure Q]
    (hfit : TendstoInDistribution z atTop id (fun _ ↦ P) Q)
    (hm : Tendsto (fun n ↦ P {ω | ¬ IsLocalMax (jointContrast p e r s n ω) (z n ω)})
      atTop (𝓝 0))
    (hf : Tendsto (fun n ↦ P {ω | ¬ feasible p e r s n ω (z n ω)}) atTop (𝓝 0)) :
    ∃ x : ℕ → Ω → ℝ × F,
      Tendsto (fun n ↦ P {ω | ¬ (
        chart (Held.includeCoordinates e) p (Held.freeTruth e p) (x n ω).2 ∈ positiveDomain ∧
        (∀ i : Fin n, (x n ω).1 < s.obs i ω) ∧ IsLocalMax (fun u : ℝ × F ↦
          ∑ i ∈ Finset.range n, logKernel
            (chart (Held.includeCoordinates e) p (Held.freeTruth e p) u.2)
            (s.obs i ω - u.1)) (x n ω))}) atTop (𝓝 0) ∧
      TendstoInDistribution (fun n ω ↦ (r n * (x n ω).1,
        sqrt (n : ℝ) • ((x n ω).2 - Held.freeTruth e p)))
        atTop (Prod.map (fun u ↦ -(p 0)⁻¹ * u) id) (fun _ ↦ P) Q := by
  let x := fun n ω ↦ unscale p e n (r n) (z n ω)
  refine ⟨x, ?_, ?_⟩
  · have h := hm.add hf
    rw [zero_add] at h
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop 0, hr.eventually (eventually_gt_atTop 0)] with n hn hrn
    refine le_trans (measure_mono ?_) (measure_union_le _ _)
    intro ω hw
    by_contra hc
    simp only [Set.mem_union, Set.mem_ofPred_eq, not_or, not_not] at hc
    exact hw ⟨by dsimp only [x]; rw [unscale_chart]; exact hc.2.1, hc.2.2.2,
      local_of_scaled hp e s hn hrn hc.1 hc.2⟩
  · let m := fun n ω ↦ (z n ω).1 / r n
    let Y := fun (n : ℕ) ω ↦ sqrt (n : ℝ) • ((x n ω).2 - Held.freeTruth e p)
    have hlim : TendstoInDistribution (fun n ω ↦ (r n * (m n ω - 0), Y n ω)) atTop id
        (fun _ ↦ P) Q := by
      refine ⟨?_, aemeasurable_id, ?_⟩
      · intro n
        have hv := hfit.forall_aemeasurable n
        exact (((hv.fst.div_const _).sub_const _).const_mul _).prodMk
          ((((hv.snd.const_smul (sqrt (n : ℝ))⁻¹).const_add (Held.freeTruth e p)).sub_const
            (Held.freeTruth e p)).const_smul (sqrt (n : ℝ)))
      · apply hfit.tendsto.congr'
        filter_upwards [eventually_gt_atTop 0, hr.eventually (eventually_gt_atTop 0)] with n hn hrn
        apply Subtype.ext
        apply Measure.map_congr
        exact ae_of_all _ fun ω ↦ by
          have hs := (sqrt_pos.mpr (Nat.cast_pos.mpr hn : 0 < (n : ℝ))).ne'
          simp only [m, Y, x, unscale, sub_zero, mul_div_cancel₀ _ hrn.ne',
            add_sub_cancel_left, smul_inv_smul₀ hs, Prod.mk.eta]
    have hD : HasDerivAt (threshold (p 0)) (-(p 0)⁻¹) 0 := by
      change HasDerivAt (fun u ↦ -log (1 + u) / p 0) _ _
      simpa [div_eq_mul_inv] using
        ((((hasDerivAt_id' (0 : ℝ)).const_add 1).log (by norm_num)).neg.div_const (p 0))
    have h0 : threshold (p 0) 0 = 0 := by simp [threshold]
    have hd := delta_fst hr (fun n ↦ (hfit.forall_aemeasurable n).fst.div_const (r n))
      hD (by unfold threshold; fun_prop) hlim
    simp only [h0, sub_zero] at hd
    exact hd

/-- At the critical exponent the threshold is independent in the limit of
the free nuisance vector. The endpoint is measured in negative log scale. -/
theorem critical_local (hp : p ∈ GenBetaPowerLocal.domain) (ha : p 2 = 2)
    (e : Fin k ↪ Fin 3) (s : IIDSample P (physicalLaw 0 p)) :
    ∃ x : ℕ → Ω → ℝ × F,
      Tendsto (fun n ↦ P {ω | ¬ (
        chart (Held.includeCoordinates e) p (Held.freeTruth e p) (x n ω).2 ∈ positiveDomain ∧
        (∀ i : Fin n, (x n ω).1 < s.obs i ω) ∧ IsLocalMax (fun u : ℝ × F ↦
          ∑ i ∈ Finset.range n, logKernel
            (chart (Held.includeCoordinates e) p (Held.freeTruth e p) u.2)
            (s.obs i ω - u.1)) (x n ω))}) atTop (𝓝 0) ∧
      TendstoInDistribution (fun n ω ↦ (Endpoint.criticalRate n * (x n ω).1,
        sqrt (n : ℝ) • ((x n ω).2 - Held.freeTruth e p)))
        atTop (Prod.map (fun u ↦ -(p 0)⁻¹ * u) id) (fun _ ↦ P)
        ((gaussianReal 0 (GenBetaFreeCriticalJoint.coefficient p)⁻¹.toNNReal).prod
          (multivariateGaussian 0 (freeInformation p e)⁻¹)) := by
  obtain ⟨z, _, hfit, hm, hf⟩ := GenBetaFreeCriticalFit.exists_joint_fit hp ha e s
  exact local_law hp.1 e s Endpoint.criticalRate_atTop hfit hm hf

/-- Below two the outward Poisson root changes sign and is divided by the true
power when reporting negative log scale. The nuisance vector remains Gaussian. -/
theorem fractional_local (hp : p ∈ GenBetaPowerLocal.domain) (ha : 1 < p 2)
    (ha2 : p 2 < 2) (e : Fin k ↪ Fin 3) (s : IIDSample P (physicalLaw 0 p)) :
    let := Endpoint.poissonLaw_probability (p 2)
    let L := (Endpoint.poissonLaw (p 2)).map (Endpoint.poissonRoot (p 2))
    ∃ x : ℕ → Ω → ℝ × F,
      Tendsto (fun n ↦ P {ω | ¬ (
        chart (Held.includeCoordinates e) p (Held.freeTruth e p) (x n ω).2 ∈ positiveDomain ∧
        (∀ i : Fin n, (x n ω).1 < s.obs i ω) ∧ IsLocalMax (fun u : ℝ × F ↦
          ∑ i ∈ Finset.range n, logKernel
            (chart (Held.includeCoordinates e) p (Held.freeTruth e p) u.2)
            (s.obs i ω - u.1)) (x n ω))}) atTop (𝓝 0) ∧
      TendstoInDistribution (fun n ω ↦ (GenBetaFreeFractionalJoint.rate p n * (x n ω).1,
        sqrt (n : ℝ) • ((x n ω).2 - Held.freeTruth e p)))
        atTop (Prod.map (fun u ↦ -(p 0)⁻¹ * u) id) (fun _ ↦ P)
        (L.prod (multivariateGaussian 0 (freeInformation p e)⁻¹)) := by
  let := Endpoint.poissonLaw_probability (p 2)
  let := (Measure.isProbabilityMeasure_map_iff
    (Endpoint.measurable_poissonRoot (p 2)).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (Endpoint.poissonLaw (p 2)))
  obtain ⟨z, _, hfit, hm, hf⟩ := GenBetaFreeFractionalFit.exists_joint_fit hp ha ha2 e s
  exact local_law hp.1 e s (r := GenBetaFreeFractionalJoint.rate p)
    (Edge.scale_tendsto (NSBetaEdge.edge hp.1.2.2 hp.1.2.1).1) hfit hm hf

end Asymptotics.GenBetaJointLocal
end
