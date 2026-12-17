module

public import Asymptotics.Families.EdgeBothLapMean
public import Asymptotics.Families.EdgeBothLapRoot

set_option linter.style.header false

/-! # Joint contact law at the held-moment half-Laplace corner

The root width divided by the minimum and the quadratic gain coefficient
both tend to one. The scaled minimum determines the joint limit of the
join, width and rescaled gain.

## Deviations

The probabilistic transfer takes the exact contact identities as an input
on events whose probabilities tend to one. It uses oriented units.
-/

public section

open MeasureTheory ProbabilityTheory Filter Topology Real Set
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem lap_min_limit (s : IIDSample P (powerHalf 1)) :
    TendstoInMeasure P (fun n ω ↦ ⨅ i : Fin n, s.obs i ω) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_dist]
  intro ε he
  apply tendsto_order.mpr
  refine ⟨fun _ hb ↦ (not_lt_of_ge bot_le hb).elim, ?_⟩
  intro b hb
  obtain ⟨p, _, hp, hle⟩ := ENNReal.lt_iff_exists_real_btwn.mp hb
  have hf := power_family one_pos
  obtain ⟨M, hM, hfirst⟩ := hf.first_tight s (ENNReal.ofReal_pos.mp hp)
  have hpos : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (by fun_prop : Measurable (fun x : ℝ ↦ 0 < x))).mpr hf.edge.distance_pos
  filter_upwards [hfirst, eventually_gt_atTop 0,
    tendsto_natCast_atTop_atTop.eventually (eventually_gt_atTop (M / ε))] with n hh hn hn'
  refine lt_of_le_of_lt (le_trans (measure_mono_ae ?_) hh) hle
  filter_upwards [hpos] with ω hx hbad hgood
  obtain ⟨Y, hY⟩ := (finite_range (fun i : Fin n ↦ s.obs i ω)).isCompact.exists_isLeast
    (range_nonempty_iff_nonempty.mpr ⟨⟨0, hn⟩⟩)
  have h1 : powerScale 1 = 1 := by norm_num [powerScale]
  have hle' : n * Y ≤ M := by
    apply hgood
    simp only [h1, one_mul]
    refine ⟨?_, ?_⟩
    · obtain ⟨i, rfl⟩ := hY.1
      exact ⟨i, rfl⟩
    · rintro _ ⟨i, rfl⟩
      exact mul_le_mul_of_nonneg_left (hY.2 (mem_range_self i)) (Nat.cast_nonneg _)
  have hY' : 0 < Y := by obtain ⟨i, rfl⟩ := hY.1; exact hx i
  change ε ≤ dist (⨅ i : Fin n, s.obs i ω) 0 at hbad
  rw [dist_zero_right, Real.norm_eq_abs, show (⨅ i : Fin n, s.obs i ω) = Y from hY.csInf_eq,
    abs_of_pos hY'] at hbad
  exact ((div_lt_iff₀ he).mp hn').not_ge
    ((mul_le_mul_of_nonneg_left hbad (Nat.cast_nonneg _)).trans hle')

private noncomputable def factors (p : ℝ × ℝ) : ℝ × ℝ :=
  (if p.2 = 0 then 1 else lapRoot p.2 / p.2, lapGainRatio p.1 (lapRoot p.2))

private theorem factors_meas : Measurable factors := by
  have hm : Measurable lapRoot := by unfold lapRoot; fun_prop
  have hv : Measurable lapWidth := by unfold lapWidth; fun_prop
  have hj : Measurable lapJoin := by unfold lapJoin; fun_prop
  unfold factors lapGainRatio lapGain
  exact Measurable.prodMk
    (Measurable.ite (measurableSet_eq_fun measurable_snd measurable_const)
      measurable_const (by fun_prop))
    (Measurable.ite (measurableSet_eq_fun (hm.comp measurable_snd) measurable_const)
      measurable_const (by fun_prop))

private theorem factors_limit : Tendsto factors (𝓝 (1, 0)) (𝓝 (1, 1)) := by
  have ht : Tendsto (fun y ↦ if y = 0 then 1 else lapRoot y / y) (𝓝 0) (𝓝 1) := by
    refine Metric.tendsto_nhds_nhds.mpr fun ε he ↦ ?_
    obtain ⟨δ, hd, h⟩ := Metric.tendsto_nhdsWithin_nhds.mp lapRoot_deriv.tendsto_slope ε he
    refine ⟨δ, hd, fun {x} hx ↦ ?_⟩
    by_cases h0 : x = 0
    · simpa [h0] using he
    simpa [h0, slope_def_field] using h h0 hx
  have hx := continuous_snd.tendsto ((1, 0) : ℝ × ℝ)
  have hy := continuous_fst.tendsto ((1, 0) : ℝ × ℝ)
  exact (ht.comp hx).prodMk_nhds
    (lapGainRatio_limit.comp
      (hy.prodMk_nhds (lapRoot_tendsto.comp hx)))

private noncomputable def lapFactors (s : IIDSample P (powerHalf 1)) (n : ℕ) (ω : Ω) :=
  factors (lapMean (fun i : Fin n ↦ s.obs i ω), ⨅ i : Fin n, s.obs i ω)

omit [IsProbabilityMeasure P] in
private theorem lapFactors_meas (s : IIDSample P (powerHalf 1)) (n : ℕ) :
    AEMeasurable (lapFactors s n) P := by
  apply factors_meas.comp_aemeasurable
  refine AEMeasurable.prodMk ?_ (AEMeasurable.iInf fun i : Fin n ↦ (s.law i).aemeasurable)
  exact (Finset.aemeasurable_fun_sum _ fun i : Fin n ↦ fun _ ↦
    (s.law i).aemeasurable).div aemeasurable_const

private theorem lapFactors_limit (s : IIDSample P (powerHalf 1)) :
    TendstoInMeasure P (lapFactors s) atTop (fun _ ↦ (1, 1)) := by
  rw [tendstoInMeasure_iff_dist]
  intro ε he
  obtain ⟨δ, hd, h⟩ := Metric.tendsto_nhds_nhds.mp factors_limit ε he
  have hm := tendstoInMeasure_iff_dist.mp (lapMean_limit s) δ hd
  have hy := tendstoInMeasure_iff_dist.mp (lap_min_limit s) δ hd
  have ht := hm.add hy
  rw [zero_add] at ht
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds ht (fun _ ↦ bot_le) ?_
  intro n
  refine le_trans (measure_mono ?_) (measure_union_le _ _)
  intro ω hω
  by_contra hbad
  simp only [mem_union, mem_ofPred_eq, not_or, not_le] at hbad
  exact (not_lt_of_ge hω) (h (x := (lapMean (fun i : Fin n ↦ s.obs i ω),
    ⨅ i : Fin n, s.obs i ω)) (by rw [Prod.dist_eq]; exact max_lt hbad.1 hbad.2))

private noncomputable def lapMap (p : ℝ × ℝ × ℝ) :=
  (p.1, p.1 * p.2.1, (p.1 * p.2.1)^2 * p.2.2)

private theorem lapMap_apply (n : ℕ) (M y : ℝ) :
    lapMap (n * y, factors (M, y)) =
      (n * y, n * lapRoot y, n * (n * lapGain M (lapRoot y))) := by
  have hr : n * y * (if y = 0 then 1 else lapRoot y / y) = n * lapRoot y := by
    by_cases h : y = 0
    · simp [h]
    · simp [h, mul_assoc, mul_div_cancel₀ _ h]
  simp only [lapMap, factors, hr, lapGain_eq]
  ring_nf

theorem lap_joint_limit (s : IIDSample P (powerHalf 1)) {D A g : ℕ → Ω → ℝ}
    (hmeas : ∀ n, AEMeasurable (fun ω ↦ (D n ω, A n ω, g n ω)) P)
    (h : Tendsto (fun n : ℕ ↦ P {ω | ¬ (
      let x := fun i : Fin n ↦ s.obs i ω
      let y := ⨅ i, x i
      D n ω = n * y ∧ A n ω = n * lapRoot y ∧
        g n ω = n * lapGain (lapMean x) (lapRoot y))})
      atTop (𝓝 0)) :
    TendstoInDistribution (fun (n : ℕ) ω ↦
      (n * ⨅ i : Fin n, s.obs i ω, D n ω, A n ω, (n : ℝ) * g n ω)) atTop
      (fun w ↦ (clock w 0, clock w 0, clock w 0, (clock w 0)^2)) (fun _ ↦ P) spacingLaw := by
  have ht := (lap_depth_limit s).continuous_comp_prodMk_of_tendstoInMeasure_const
    (show Continuous lapMap by unfold lapMap; fun_prop) (lapFactors_limit s) (lapFactors_meas s)
  have he (y : ℝ) : lapMap (y, 1, 1) = (y, y, y ^ 2) := by simp [lapMap]
  simp only [he] at ht
  have ht' := ht.continuous_comp (continuous_fst.prodMk continuous_id)
  refine tendstoInDistribution_of_tendstoInMeasure_sub _ _ ht' ?_ ?_
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h (fun _ ↦ bot_le) ?_
    intro n
    apply measure_mono
    intro ω hbad hgood
    obtain ⟨hD, hA, hg⟩ := hgood
    simp [Function.comp_def, lapFactors, lapMap_apply, hD, hA, hg, hε.not_ge] at hbad
  · intro n
    refine ((lap_depth_limit s).forall_aemeasurable n).prodMk ?_
    exact (hmeas n).fst.prodMk ((hmeas n).snd.fst.prodMk
      (aemeasurable_const.mul (hmeas n).snd.snd))

theorem lap_report_limit (s : IIDSample P (powerHalf 1)) {D A g : ℕ → Ω → ℝ}
    (hmeas : ∀ n, AEMeasurable (fun ω ↦ (D n ω, A n ω, g n ω)) P)
    (h : Tendsto (fun n : ℕ ↦ P {ω | ¬ (
      let x := fun i : Fin n ↦ s.obs i ω
      let y := ⨅ i, x i
      D n ω = n * y ∧ A n ω = n * lapRoot y ∧
        g n ω = n * lapGain (lapMean x) (lapRoot y))})
      atTop (𝓝 0)) :
    TendstoInDistribution (fun n ω ↦ (D n ω, A n ω, (n : ℝ) * g n ω)) atTop
      (fun w ↦ (clock w 0, clock w 0, (clock w 0)^2)) (fun _ ↦ P) spacingLaw := by
  exact (lap_joint_limit s hmeas h).continuous_comp continuous_snd

end Asymptotics.ThinEdge
