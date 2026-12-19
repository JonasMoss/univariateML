module

public import Asymptotics.Families.GenBetaJointKernel
public import Asymptotics.Families.GenBetaJointAffinity
public import Asymptotics.Families.GenBetaFixedEmpiricalBound

set_option linter.style.header false

/-!
# Fixed-endpoint likelihood comparison with all beta shapes free

With the endpoint held, the log-distance density is log-concave for
upper shape above one. At or below one it is decreasing. Normalization
then bounds its log by minus log distance, integrable under every fixed
truth. The same affinity gap excludes both classes simultaneously.

## Deviations

The theorem assumes an affinity gap on the indicated parameter set.
It gives a gap in average log likelihood with probability tending to one
and only concerns finite strictly positive shape parameters.
-/

public section

open Set Filter Topology MeasureTheory Real
open scoped ENNReal
namespace Asymptotics.GenBetaFixed

open GenBetaMoving GenBetaPowerLocal
variable {p v : V}

private theorem decreasing (hv : v ∈ positiveDomain) (h : v 2 ≤ 1) :
    AntitoneOn (logKernel v) (Ioi 0) := by
  intro x hx y _ hxy
  have hpos : 0 < 1 - exp (-(v 0*x)) :=
    sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos (mul_pos hv.1 hx)))
  have hlog := log_le_log hpos (sub_le_sub_left (exp_le_exp.mpr
    (neg_le_neg (mul_le_mul_of_nonneg_left hxy hv.1.le))) 1)
  exact add_le_add (sub_le_sub_left (mul_le_mul_of_nonneg_left hxy (mul_pos hv.1 hv.2.1).le) _)
    (mul_le_mul_of_nonpos_left hlog (sub_nonpos.mpr h))

private theorem levels {g : ℝ → ℝ} (hd : AntitoneOn g (Ioi 0)) (a : ℝ) :
    Convex ℝ {x | x ∈ Ioi (0 : ℝ) ∧ a < g x} := by
  apply convex_iff_ordConnected.mpr
  refine ⟨?_⟩
  intro x hx y hy z hz
  have hp : z ∈ Ioi (0 : ℝ) := lt_of_lt_of_le hx.1 hz.1
  exact ⟨hp,hy.2.trans_le (hd hp hy.1 hz.2)⟩

private theorem envelope {g : ℝ → ℝ} (hd : AntitoneOn g (Ioi 0))
    (hi : IntegrableOn (fun x ↦ exp (g x)) (Ioi 0) volume)
    (hn : (∫ x in Ioi 0, exp (g x)) = 1) (x : ℝ) (hx : 0 < x) :
    g x ≤ -log x := by
  have hsub : Ioc 0 x ⊆ Ioi (0:ℝ) := fun _ hz ↦ hz.1
  have hb := setIntegral_mono_on (μ := volume)
    (integrableOn_const (by simp : volume (Ioc 0 x) ≠ ⊤)) (hi.mono_set hsub)
    measurableSet_Ioc (fun z hz ↦ exp_le_exp.mpr (hd hz.1 hx hz.2))
  have hmass := setIntegral_mono_set hi (ae_of_all _ fun z ↦ (exp_pos (g z)).le)
    (Filter.Eventually.of_forall hsub)
  rw [hn] at hmass
  rw [setIntegral_const, measureReal_def, volume_Ioc, sub_zero, ENNReal.toReal_ofReal hx.le,
    smul_eq_mul] at hb
  have h := log_le_log (mul_pos hx (exp_pos _)) (hb.trans hmass)
  rw [log_mul hx.ne' (exp_pos _).ne', log_exp, log_one] at h
  linarith

private theorem mass (hv : v ∈ positiveDomain) :
    IntegrableOn (fun x ↦ exp (logKernel v x)) (Ioi 0) volume ∧
    (∫ x in Ioi 0, exp (logKernel v x)) = 1 := by
  have he : (Ioi 0).indicator (fun x ↦ exp (logKernel v x)) = density 0 v := by
    funext x
    by_cases hx : 0 < x
    · rw [indicator_of_mem (mem_Ioi.mpr hx), density_eq_kernel hx, sub_zero]
    · simp [hx,density]
  rw [← integrable_indicator_iff measurableSet_Ioi, ← integral_indicator measurableSet_Ioi, he]
  exact density_integrable hv 0

private theorem log_integrable (hp : p ∈ positiveDomain) :
    Integrable (fun x ↦ -log x) (physicalLaw 0 p) := by
  rw [physicalLaw_map]
  apply (integrable_map_measure (measurable_log.neg.aestronglyMeasurable)
    ((measurable_const.add measurable_exp).aemeasurable)).2
  change Integrable (fun x ↦ -log (0 + exp x)) (law p)
  simp only [zero_add, log_exp]
  exact (integrable_obs hp).neg

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

omit [IsProbabilityMeasure P] in
private theorem mean_eq (s : IIDSample P (law p)) (n : ℕ) (ω : Ω) (v : V) :
    meanGap s logDensity p n ω v =
      ((∑ i : Fin n, logKernel p (exp (s.obs i ω))) -
        (∑ i : Fin n, logKernel v (exp (s.obs i ω)))) / n := by
  rw [Fin.sum_univ_eq_sum_range (fun i ↦ logKernel p (exp (s.obs i ω))) n,
    Fin.sum_univ_eq_sum_range (fun i ↦ logKernel v (exp (s.obs i ω))) n]
  unfold meanGap empiricalMean
  have he (u : V) (x : ℝ) : logDensity x u = logKernel u (exp x) + x := rfl
  simp_rw [he]
  rw [Finset.sum_add_distrib, Finset.sum_add_distrib, smul_eq_mul, smul_eq_mul]
  ring

/-- Log-concave comparison above upper shape one and the monotone
envelope at or below one give one gap for every finite trial. -/
theorem kernel_gap {ν : Measure ℝ} [IsProbabilityMeasure ν] [NullSingletonClass ν]
    (s : IIDSample P ν) {f : ℝ → ℝ} (hfm : Measurable f) (hfi : Integrable f ν)
    (hlog : Integrable (fun x ↦ -log x) ν) (hA : 0 < ν (Ioo 1 2)) (hB : 0 < ν (Ioo 4 5))
    {η : ℝ} (hη : 0 < η) :
    ∃ δ > 0, ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → (∀ i : Fin n, 0 < s.obs i ω) → ∀ v ∈ positiveDomain,
        IntegrableOn (fun x ↦ exp ((logKernel v x - f x) / 2)) (Ioi 0) ν →
        (∫ x in Ioi 0, exp ((logKernel v x - f x) / 2) ∂ν) ≤ 1 - η →
        (∑ i : Fin n, logKernel v (s.obs i ω)) ≤ (∑ i : Fin n, f (s.obs i ω)) - n * δ := by
  obtain ⟨a,ha,G,hG,hc⟩ := BetaEmpirical.excludes_event s hfm hfi hA hB hη
  obtain ⟨b,hb,H,hH,hd⟩ := BetaEmpirical.excludes_envelope s hfm hfi measurable_log.neg hlog hη
  refine ⟨min a b,lt_min ha hb,fun n ↦ G n ∩ H n,?_,?_⟩
  · have hsum := hG.add hH
    rw [zero_add] at hsum
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hsum (fun _ ↦ bot_le)
      fun n ↦ by rw [compl_inter]; exact measure_union_le _ _
  intro n ω hw hpos v hv hri hr
  have hvm : Measurable (logKernel v) := by unfold logKernel; fun_prop
  obtain ⟨hvi,hvn⟩ := mass hv
  rcases lt_or_ge 1 (v 2) with h|h
  · exact (hc n ω hw.1 0 (logKernel v) hpos hvm
      (GenBetaEndpointGlobal.kernel_strict hv h).concaveOn hvi hvn hri hr).trans
      (sub_le_sub_left (mul_le_mul_of_nonneg_left (min_le_left _ _) (Nat.cast_nonneg _)) _)
  have hm' := decreasing hv h
  exact (hd n ω hw.2 (logKernel v) hpos hvm (levels hm') (envelope hm' hvi hvn)
    hvi hvn.le hri hr).trans
    (sub_le_sub_left (mul_le_mul_of_nonneg_left (min_le_right _ _) (Nat.cast_nonneg _)) _)

theorem excludes (hp : p ∈ positiveDomain) (s : IIDSample P (law p))
    {D : Set V} (hD : D ⊆ positiveDomain) {η : ℝ} (hη : 0 < η)
    (hgap : ∀ v ∈ D, (∫ x, GenBetaJointAffinity.ratio p 0 v x ∂physicalLaw 0 p) ≤ 1 - η) :
    ∃ δ > 0, Excludes P (meanGap s logDensity p) D δ := by
  let := physicalLaw_probability hp 0
  let : NullSingletonClass (physicalLaw 0 p) := by unfold physicalLaw; infer_instance
  obtain ⟨hm,hi,hA,hB⟩ := GenBetaJointKernel.truth hp
  let d := physicalSample 0 p s
  obtain ⟨c,hcp,G,hG,hc⟩ := kernel_gap d hm hi (log_integrable hp) hA hB hη
  refine ⟨c / 2,half_pos hcp,fun n ↦ if 0 < n then G n else ∅,?_,?_⟩
  · apply hG.congr'
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    rw [if_pos hn]
  intro n ω hw v hv
  change ω ∈ (if 0 < n then G n else ∅) at hw
  split_ifs at hw with hn
  swap
  · exact False.elim hw
  have hpos (i : Fin n) : 0 < d.obs i ω := by simp [d,physicalSample_obs,exp_pos]
  have hri := GenBetaJointAffinity.ratio_integrable hp (hD hv) 0
  have hr := hgap v hv
  rw [GenBetaJointAffinity.ratio,integrable_indicator_iff measurableSet_Ioi] at hri
  rw [GenBetaJointAffinity.ratio,integral_indicator measurableSet_Ioi] at hr
  simp only [sub_zero] at hri hr
  have hc' := hc n ω hw hpos v (hD hv) hri hr
  simp only [d,physicalSample_obs,zero_add] at hc'
  rw [mean_eq]
  apply (half_lt_self hcp).trans_le
  rw [le_div_iff₀ (by positivity : 0 < (n : ℝ))]
  linarith only [hc']

end Asymptotics.GenBetaFixed
end
