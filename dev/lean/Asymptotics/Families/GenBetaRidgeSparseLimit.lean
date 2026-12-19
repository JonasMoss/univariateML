module

public import Asymptotics.Families.GenBetaRidgeSparseTail
public import Asymptotics.Families.GenBetaRidgeWindow
public import Asymptotics.Families.GenBetaRidgeBaseline
public import Asymptotics.Face.BoundProbability
import Asymptotics.Families.GenBetaRidgeExclude
import Asymptotics.Families.PowerLayerExperiment

set_option linter.style.header false

/-! # Negligible likelihood improvement at the sparse end

For any power cutoff with effective count of smaller order than log log n,
the maximal improvement over the fitted exponential baseline is negligible
on that scale. Rate localization only has to hold for nonnegative gains.

## Deviations

This conclusion is one-sided. The power cutoff is deterministic and must
tend to infinity. The supremum is expressed through simultaneous bounds
and no maximizing parameter is required.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge

open Face

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {b : ℕ → ℝ} {η : ℝ}

private theorem shape_limit (s : IIDSample P (expMeasure 1)) (hb : Tendsto b atTop atTop)
    (hr : Tendsto (fun n : ℕ ↦ (n / b n) / radius n) atTop (𝓝 0)) (hη : 0 < η) :
    ∀ᶠ i in highProbability P, ∀ a l q : ℝ, b i.1 ≤ a → 0 < l → l ≤ 2 → 0 < q →
      gain (fun j : Fin i.1 ↦ s.obs j i.2) a l q - gain (fun j : Fin i.1 ↦ s.obs j i.2) a l 1 ≤
        η * radius i.1 := by
  obtain ⟨A, _, C, _, ht⟩ := sparse_tail s
  rw [highProbability_iff]
  refine tendsto_order.2 ⟨fun _ ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le, ?_⟩
  intro ε hε
  have h : Tendsto (fun R : ℝ ↦ ENNReal.ofReal (C / R)) atTop (𝓝 0) := by
    simpa only [ENNReal.ofReal_zero, id_eq] using
      (ENNReal.tendsto_ofReal (tendsto_const_nhds.div_atTop (a := C) tendsto_id))
  obtain ⟨R, hR, hR'⟩ :=
    ((eventually_ge_atTop (1 : ℝ)).and (h.eventually (Iio_mem_nhds hε))).exists
  have hm : Tendsto (fun n : ℕ ↦ C * R * (1 + log R + n / b n) / radius n) atTop (𝓝 0) := by
    have h₀ : Tendsto (fun n : ℕ ↦ (1 + log R) / radius n) atTop (𝓝 0) :=
      tendsto_const_nhds.div_atTop radius_atTop
    simpa only [← add_div, ← mul_div_assoc, zero_add, mul_zero] using
      (h₀.add hr).const_mul (C * R)
  filter_upwards [eventually_gt_atTop 0, hb.eventually (eventually_ge_atTop A),
    radius_atTop.eventually (eventually_gt_atTop 0), hm.eventually (Iio_mem_nhds hη)]
    with n hn hA hp hs
  refine (measure_mono ?_).trans_lt ((ht hn hA hR).trans_lt hR')
  intro w hw
  change ¬∀ a l q : ℝ, b n ≤ a → 0 < l → l ≤ 2 → 0 < q →
    gain (fun j : Fin n ↦ s.obs j w) a l q - gain (fun j : Fin n ↦ s.obs j w) a l 1 ≤
      η * radius n at hw
  push Not at hw
  obtain ⟨a, l, q, ha, hl, hl', hq, hbad⟩ := hw
  exact ⟨a, l, q, ha, hl, hl', hq, ((div_lt_iff₀ hp).mp hs).trans hbad⟩

/-- All positive rates and upper shapes are allowed, simultaneously over the tail. -/
theorem sparse_limit (s : IIDSample P (expMeasure 1)) (hb : Tendsto b atTop atTop)
    (hr : Tendsto (fun n : ℕ ↦ (n / b n) / radius n) atTop (𝓝 0)) (hη : 0 < η) :
    ∀ᶠ i in highProbability P, ∀ a l q : ℝ, b i.1 ≤ a → 0 < l → 0 < q →
      gain (fun j : Fin i.1 ↦ s.obs j i.2) a l q - baseline (fun j : Fin i.1 ↦ s.obs j i.2) ≤
        η * radius i.1 := by
  have he : ∀ᵐ w ∂P, ∀ j, 0 < s.obs j w :=
    ae_all_iff.mpr fun j ↦ ((s.law j).ae_iff (p := fun y ↦ 0 < y) (by fun_prop)).mpr
      (PowerLayerExperiment.exponential_edge one_pos).distance_pos
  have hx : ∀ᶠ i in highProbability P, ∀ j, 0 < s.obs j i.2 :=
    highProbability_iff.mpr (tendsto_const_nhds.congr fun _ ↦ (ae_iff.mp he).symm)
  filter_upwards [hx, shape_limit s hb hr hη, rate_consistent s one_pos,
    highProbability_atTop P (eventually_gt_atTop (0 : ℕ)),
    highProbability_atTop P (hb.eventually (eventually_gt_atTop 0)),
    highProbability_atTop P (radius_atTop.eventually (eventually_gt_atTop 0))]
    with i hpos hs hu hn hcut hrad a l q ha hl hq
  let x : Fin i.1 → ℝ := fun j ↦ s.obs j i.2
  have hx' : 0 < ∑ j, x j :=
    Finset.sum_pos (fun j _ ↦ hpos j) ⟨⟨0, hn⟩, Finset.mem_univ _⟩
  by_cases hw : 0 ≤ gain x a l q
  · have hl' : l ≤ 2 := by linarith [(abs_lt.mp (hu a l q (hcut.trans_le ha) hl hq hw)).2]
    exact (sub_le_sub_left (baseline_max x hx' a l hl) _).trans (hs a l q ha hl hl' hq)
  have hbase : 0 ≤ baseline x := by
    simpa [gain_one] using baseline_max x hx' a 1 one_pos
  exact (sub_nonpos.mpr ((le_of_not_ge hw).trans hbase)).trans (mul_pos hη hrad).le

/-- Above this power there are at most (log log n)^(3/4) effective observations. -/
@[expose] noncomputable def sparseCutoff (n : ℕ) := (n : ℝ) / (radius n) ^ (3 / 4 : ℝ)

theorem sparseCutoff_atTop : Tendsto sparseCutoff atTop atTop := by
  have h := (tendsto_rpow_atTop (show (0 : ℝ) < 1 / 4 by norm_num)).comp
    (tendsto_natCast_atTop_atTop (R := ℝ))
  refine tendsto_atTop_mono' _ ?_ h
  filter_upwards [radius_atTop.eventually (eventually_gt_atTop 0),
    eventually_gt_atTop (1 : ℕ)] with n hr hn
  have hn' : 1 < (n : ℝ) := by exact_mod_cast hn
  have hn'' := one_pos.trans hn'
  have hle : radius n ≤ n := by
    unfold radius
    linarith [log_le_sub_one_of_pos (log_pos hn'), log_le_sub_one_of_pos hn'']
  change (n : ℝ) ^ (1 / 4 : ℝ) ≤ (n : ℝ) / (radius n) ^ (3 / 4 : ℝ)
  rw [le_div_iff₀ (by positivity)]
  calc
    _ ≤ (n : ℝ) ^ (1 / 4 : ℝ) * n ^ (3 / 4 : ℝ) :=
      mul_le_mul_of_nonneg_left (rpow_le_rpow hr.le hle (by norm_num)) (by positivity)
    _ = (n : ℝ) := by rw [← Real.rpow_add hn'']; norm_num

theorem sparseCutoff_ratio :
    Tendsto (fun n : ℕ ↦ (n / sparseCutoff n) / radius n) atTop (𝓝 0) := by
  refine ((tendsto_rpow_neg_atTop (show (0 : ℝ) < 1 / 4 by norm_num)).comp
    radius_atTop).congr' ?_
  filter_upwards [radius_atTop.eventually (eventually_gt_atTop 0),
    eventually_gt_atTop (0 : ℕ)] with n hr hn
  have hn' : 0 < (n : ℝ) := by positivity
  change radius n ^ (-(1 / 4 : ℝ)) = (n / sparseCutoff n) / radius n
  rw [sparseCutoff, div_div_eq_mul_div, mul_div_cancel_left₀ _ hn'.ne',
    show -(1 / 4 : ℝ) = 3 / 4 - 1 by norm_num, Real.rpow_sub hr, Real.rpow_one]

theorem sparse_cutoff (s : IIDSample P (expMeasure 1)) :
    ∀ᶠ i in highProbability P, ∀ a l q : ℝ, sparseCutoff i.1 ≤ a → 0 < l → 0 < q →
      gain (fun j : Fin i.1 ↦ s.obs j i.2) a l q - baseline (fun j : Fin i.1 ↦ s.obs j i.2) ≤
        (1 / 2) * radius i.1 :=
  sparse_limit s sparseCutoff_atTop sparseCutoff_ratio (by norm_num)

#print axioms sparse_limit
#print axioms sparse_cutoff

end Asymptotics.GenBetaRidge
end
