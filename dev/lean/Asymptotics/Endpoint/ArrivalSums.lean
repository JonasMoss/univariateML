module

public import Asymptotics.Endpoint.OrderedArrivals
public import Asymptotics.Basic.Empirical
import Mathlib.Analysis.PSeries
import Mathlib.Analysis.Normed.Group.Tannery

set_option linter.style.header false

/-!
# Summing over all ranks under the exponential spacing coupling

Every coupled scaled order statistic dominates its limiting arrival.
The latter grows at least linearly almost surely, so an inverse power
of order greater than one supplies a pathwise summable majorant.

## Deviations

The decay condition addresses absolutely summable tails. Compensation
of a divergent series and joint convergence with a bulk statistic
require additional arguments. No moment bound at the first arrival
is required.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.OrderedArrivals

theorem times_pos {x : ℕ → ℝ} (hx : ∀ i, 0 < x i) (k : ℕ) : 0 < times x k :=
  Finset.sum_pos (fun i _ ↦ hx i) ⟨0, by simp⟩

theorem times_le_coupled {x : ℕ → ℝ} (hx : ∀ i, 0 < x i) {n k : ℕ} (hk : k < n) :
    times x k ≤ coupled x n k := by
  apply Finset.sum_le_sum
  intro j hj
  have hjn : j < n := lt_of_le_of_lt (Nat.le_of_lt_succ (Finset.mem_range.mp hj)) hk
  have hd : 0 < ((n - j : ℕ) : ℝ) := by exact_mod_cast Nat.sub_pos_of_lt hjn
  rw [← mul_div_assoc, le_div_iff₀ hd, mul_comm]
  exact mul_le_mul_of_nonneg_right (Nat.cast_le.mpr (Nat.sub_le n j)) (hx j).le

theorem summable_power {a : ℕ → ℝ} {C c p : ℝ} (hC : 0 ≤ C) (hc : 0 < c) (hp : 1 < p)
    (ha : ∀ᶠ k : ℕ in atTop, c * ((k : ℝ) + 1) ≤ a k) :
    Summable (fun k ↦ C / (a k) ^ p) := by
  apply Summable.of_norm_bounded_eventually
    (((Real.summable_one_div_nat_add_rpow 1 p).mpr hp).mul_left (C / c ^ p))
  rw [Nat.cofinite_eq_atTop]
  filter_upwards [ha] with k hk
  have h : 0 < c * ((k : ℝ) + 1) := by positivity
  have h' := h.trans_le hk
  rw [Real.norm_eq_abs, abs_of_nonneg (by positivity : 0 ≤ C / (a k) ^ p)]
  refine (div_le_div_of_nonneg_left hC (Real.rpow_pos_of_pos h p)
    (Real.rpow_le_rpow h.le hk (by linarith))).trans_eq ?_
  rw [Real.mul_rpow hc.le (by positivity), abs_of_pos (by positivity : 0 < (k : ℝ) + 1)]
  ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {r : ℝ}

theorem positive_and_linear (s : IIDSample P (expMeasure r)) (hr : 0 < r) :
    ∀ᵐ ω ∂P, (∀ i, 0 < s.obs i ω) ∧
      ∃ c : ℝ, 0 < c ∧ ∀ᶠ k : ℕ in atTop, c * ((k : ℝ) + 1) ≤ arrivals s ω k := by
  let := isProbabilityMeasure_expMeasure hr
  have hpos : ∀ᵐ x ∂expMeasure r, 0 < x := by
    rw [ae_iff]
    have h : (expMeasure r).real (Iic 0) = 0 := by
      rw [← cdf_eq_real, cdf_expMeasure_eq hr]
      norm_num
    rw [measureReal_def, ENNReal.toReal_eq_zero_iff] at h
    rw [show {x : ℝ | ¬0 < x} = Iic 0 by ext x; simp]
    exact h.resolve_right (measure_ne_top _ _)
  have hs : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    rw [← (s.law i).map_eq] at hpos
    exact ae_of_ae_map (s.law i).aemeasurable hpos
  let f (x : ℝ) := min 1 (max x 0)
  have hf : Measurable f := by unfold f; fun_prop
  have hnn : 0 ≤ f := fun x ↦ le_min zero_le_one (le_max_right _ _)
  have hi : Integrable f (expMeasure r) := by
    refine (integrable_const (1 : ℝ)).mono' hf.aestronglyMeasurable (ae_of_all _ fun x ↦ ?_)
    rw [Real.norm_eq_abs, abs_of_nonneg (hnn x)]
    exact min_le_left _ _
  have hm : 0 < ∫ x, f x ∂expMeasure r := by
    apply (integral_pos_iff_support_of_nonneg hnn hi).mpr
    by_contra! h
    have hh : ∀ᵐ x ∂expMeasure r, f x = 0 := ae_iff.mpr (nonpos_iff_eq_zero.mp h)
    obtain ⟨x,hx,hz⟩ := (hpos.and hh).exists
    exact (ne_of_gt (lt_min one_pos (lt_max_of_lt_left hx))) hz
  filter_upwards [hs, s.empiricalMean_tendsto_ae hf hi] with ω hω ht
  refine ⟨hω, _, half_pos hm, ?_⟩
  filter_upwards [(tendsto_add_atTop_nat 1).eventually
    (ht.eventually (lt_mem_nhds (half_lt_self hm)))] with k hk
  simp only [empiricalMean, smul_eq_mul, Nat.cast_add, Nat.cast_one] at hk
  rw [lt_inv_mul_iff₀ (by positivity), mul_comm] at hk
  refine hk.le.trans (Finset.sum_le_sum fun j _ ↦ ?_)
  exact (min_le_right _ _).trans (max_le le_rfl (hω j).le)

/-- Compare every rank on the same path. The kernel may vary with n. -/
theorem path_sum {x : ℕ → ℝ} (hx : ∀ i, 0 < x i)
    {C c p : ℝ} (hC : 0 ≤ C) (hc : 0 < c) (hp : 1 < p)
    (ha : ∀ᶠ k : ℕ in atTop, c * ((k : ℝ) + 1) ≤ times x k)
    {g : ℕ → ℝ → ℝ} {f : ℝ → ℝ}
    (hb : ∀ n t, 0 < t → ‖g n t‖ ≤ C / t ^ p)
    (ht : ∀ t, 0 < t → ∀ a : ℕ → ℝ, Tendsto a atTop (𝓝 t) →
      Tendsto (fun n ↦ g n (a n)) atTop (𝓝 (f t))) :
    Tendsto (fun n ↦ ∑ i : Fin n,
      g n ((n : ℝ) * expSpacingVector n (fun j ↦ x j) i)) atTop
      (𝓝 (∑' k, f (times x k))) := by
  let F (n k : ℕ) := if k < n then g n (coupled x n k) else 0
  have hlim (k : ℕ) : Tendsto (fun n ↦ F n k) atTop (𝓝 (f (times x k))) := by
    apply (ht _ (times_pos hx k) _ (coupled_tendsto x k)).congr'
    filter_upwards [eventually_gt_atTop k] with n hn
    simp [F, hn]
  have hbound (n k : ℕ) : ‖F n k‖ ≤ C / (times x k) ^ p := by
    have h := times_pos hx k
    by_cases hk : k < n
    · simp only [F, ite_eq_left hk]
      have he := times_le_coupled hx hk
      exact (hb n _ (h.trans_le he)).trans
        (div_le_div_of_nonneg_left hC (Real.rpow_pos_of_pos h p)
          (Real.rpow_le_rpow h.le he (by linarith)))
    · simp only [F, ite_eq_right hk, norm_zero]
      positivity
  apply (tendsto_tsum_of_dominated_convergence (f := F) (summable_power hC hc hp ha)
    hlim (Eventually.of_forall hbound)).congr'
  refine Eventually.of_forall fun n ↦ ?_
  change (∑' k, F n k) = _
  have hzero : ∀ k ∉ Finset.range n, F n k = 0 :=
    fun _ hk ↦ ite_eq_right (mt Finset.mem_range.mpr hk)
  rw [tsum_eq_sum hzero, ← Fin.sum_univ_eq_sum_range]
  apply Finset.sum_congr rfl
  intro i _
  simp only [F, ite_eq_left i.isLt, coupled_eq i.isLt]

/-- The series used as a limit is absolutely convergent almost surely. -/
theorem summable_limit (s : IIDSample P (expMeasure r)) (hr : 0 < r)
    {C p : ℝ} (hC : 0 ≤ C) (hp : 1 < p)
    {f : ℝ → ℝ} (hb : ∀ t, 0 < t → ‖f t‖ ≤ C / t ^ p) :
    ∀ᵐ ω ∂P, Summable (fun k ↦ ‖f (arrivals s ω k)‖) := by
  filter_upwards [positive_and_linear s hr] with ω hω
  obtain ⟨hx,c,hc,ha⟩ := hω
  apply Summable.of_nonneg_of_le (fun _ ↦ norm_nonneg _) _ (summable_power hC hc hp ha)
  exact fun k ↦ hb _ (times_pos (x := fun i ↦ s.obs i ω) hx k)

variable [IsProbabilityMeasure P]

/-- Convergence in distribution of the full sum, including ranks growing
with the sample size, jointly with the scaled order statistics. -/
theorem joint_sum_limit (s : IIDSample P (expMeasure r)) (hr : 0 < r)
    {C p : ℝ} (hC : 0 ≤ C) (hp : 1 < p)
    {g : ℕ → ℝ → ℝ} {f : ℝ → ℝ} (hg : ∀ n, Measurable (g n))
    (hb : ∀ n t, 0 < t → ‖g n t‖ ≤ C / t ^ p)
    (ht : ∀ t, 0 < t → ∀ a : ℕ → ℝ, Tendsto a atTop (𝓝 t) →
      Tendsto (fun n ↦ g n (a n)) atTop (𝓝 (f t))) :
    TendstoInDistribution (fun n ω ↦ (pad (fun _ ↦ id) n (ordered s n ω),
      ∑ i, g n ((n : ℝ) * ordered s n ω i))) atTop
      (fun ω ↦ (arrivals s ω, ∑' k, f (arrivals s ω k))) (fun _ ↦ P) P := by
  let stat (n : ℕ) (y : Fin n → ℝ) :=
    (pad (fun _ ↦ id) n y, ∑ i, g n ((n : ℝ) * y i))
  let Y (n : ℕ) (ω : Ω) := stat n (expSpacingVector n (fun i ↦ s.obs i ω))
  have he (n : ℕ) : IdentDistrib (fun ω ↦ stat n (ordered s n ω)) (Y n) P P := by
    have hm : Measurable (stat n) := by
      exact (pad_measurable (g := fun _ ↦ id) (fun _ ↦ measurable_id) n).prodMk
        (show Measurable (fun y : Fin n → ℝ ↦ ∑ i, g n ((n : ℝ) * y i)) by fun_prop)
    exact (identDistrib_orderStatistic_expSpacingVector (E := fun i : Fin n ↦ s.obs i)
      (s.independent.precomp Fin.val_injective) (fun i ↦ s.law i)).comp hm
  have ha : ∀ᵐ ω ∂P, Tendsto (fun n ↦ Y n ω) atTop
      (𝓝 (arrivals s ω, ∑' k, f (arrivals s ω k))) := by
    filter_upwards [positive_and_linear s hr] with ω hω
    obtain ⟨hx,c,hc,ha⟩ := hω
    exact (path_limit (fun i ↦ s.obs i ω) (g := fun _ ↦ id) (f := id)
      (fun _ _ h ↦ h)).prodMk_nhds (path_sum (x := fun i ↦ s.obs i ω) hx hC hc hp ha hb ht)
  have hm := aemeasurable_of_tendsto_metrizable_ae atTop (fun n ↦ (he n).aemeasurable_snd) ha
  have h := tendstoInDistribution_of_ae_tendsto (fun n ↦ (he n).aemeasurable_snd) hm ha
  refine ⟨fun n ↦ (he n).aemeasurable_fst, hm, h.tendsto.congr' ?_⟩
  exact Eventually.of_forall fun n ↦ Subtype.ext (he n).map_eq.symm

theorem sum_limit (s : IIDSample P (expMeasure r)) (hr : 0 < r)
    {C p : ℝ} (hC : 0 ≤ C) (hp : 1 < p)
    {g : ℕ → ℝ → ℝ} {f : ℝ → ℝ} (hg : ∀ n, Measurable (g n))
    (hb : ∀ n t, 0 < t → ‖g n t‖ ≤ C / t ^ p)
    (ht : ∀ t, 0 < t → ∀ a : ℕ → ℝ, Tendsto a atTop (𝓝 t) →
      Tendsto (fun n ↦ g n (a n)) atTop (𝓝 (f t))) :
    TendstoInDistribution (fun n ω ↦ ∑ i, g n ((n : ℝ) * ordered s n ω i)) atTop
      (fun ω ↦ ∑' k, f (arrivals s ω k)) (fun _ ↦ P) P := by
  exact (joint_sum_limit s hr hC hp hg hb ht).continuous_comp continuous_snd

theorem inverse_power_limit (s : IIDSample P (expMeasure r)) (hr : 0 < r)
    {p : ℝ} (hp : 1 < p) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ ∑ i, 1 / ((n : ℝ) * ordered s n ω i) ^ p) atTop
      (fun ω ↦ ∑' k, 1 / (arrivals s ω k) ^ p) (fun _ ↦ P) P := by
  apply sum_limit s hr zero_le_one hp (g := fun _ t ↦ 1 / t ^ p)
    (f := fun t ↦ 1 / t ^ p) (by intro; fun_prop)
  · intro n t ht
    rw [Real.norm_eq_abs, abs_of_pos (by positivity : 0 < 1 / t ^ p)]
  · intro t ht a ha
    exact tendsto_const_nhds.div (ha.rpow_const (Or.inl ht.ne'))
      (Real.rpow_pos_of_pos ht p).ne'

/-- Nonlinear part of an outward shift at distances t^(1/α). -/
noncomputable def logRemainder (h α t : ℝ) : ℝ :=
  Real.log (1 + h / t ^ (1 / α)) - h / t ^ (1 / α)

theorem logRemainder_bound {h t : ℝ} (hh : 0 ≤ h) (ht : 0 < t) (α : ℝ) :
    ‖logRemainder h α t‖ ≤ h ^ 2 / t ^ (2 / α) := by
  let u := h / t ^ (1 / α)
  have hu : 0 ≤ u := by unfold u; positivity
  have hi : Real.log (1 + u) ≤ u := by
    linarith [Real.log_le_sub_one_of_pos (by positivity : 0 < 1 + u)]
  have hlo : u - u ^ 2 ≤ 2 * u / (u + 2) := by
    rw [le_div_iff₀ (by positivity)]
    nlinarith [show 0 ≤ u ^ 3 by positivity]
  have he : h ^ 2 / t ^ (2 / α) = u ^ 2 := by
    unfold u
    rw [show 2 / α = 1 / α + 1 / α by ring, Real.rpow_add ht, div_pow, sq (t ^ _)]
  change ‖Real.log (1 + u) - u‖ ≤ _
  rw [he, Real.norm_eq_abs, abs_of_nonpos (sub_nonpos.mpr hi)]
  linarith [Real.le_log_one_add_of_nonneg hu]

/-- An all-ranks endpoint likelihood remainder for the canonical power
transform of exponential observations. The linear term is excluded. -/
theorem logRemainder_limit (s : IIDSample P (expMeasure r)) (hr : 0 < r)
    {h α : ℝ} (hh : 0 ≤ h) (ha : 0 < α) (ha' : α < 2) :
    (∀ᵐ ω ∂P, Summable (fun k ↦ ‖logRemainder h α (arrivals s ω k)‖)) ∧
    TendstoInDistribution
      (fun (n : ℕ) ω ↦ ∑ i, logRemainder h α ((n : ℝ) * ordered s n ω i)) atTop
      (fun ω ↦ ∑' k, logRemainder h α (arrivals s ω k)) (fun _ ↦ P) P := by
  have hp : 1 < 2 / α := by rwa [lt_div_iff₀ ha, one_mul]
  have hb : ∀ t, 0 < t → ‖logRemainder h α t‖ ≤ h ^ 2 / t ^ (2 / α) :=
    fun _ ht ↦ logRemainder_bound hh ht α
  refine ⟨summable_limit s hr (sq_nonneg h) hp hb,
    sum_limit s hr (sq_nonneg h) hp (g := fun _ ↦ logRemainder h α)
      (f := logRemainder h α) (by intro; unfold logRemainder; fun_prop) (fun _ ↦ hb) ?_⟩
  intro t ht a hat
  have hu := (tendsto_const_nhds (x := h)).div (hat.rpow_const (Or.inl ht.ne'))
    (Real.rpow_pos_of_pos ht (1 / α)).ne'
  exact ((hu.const_add 1).log (by positivity)).sub hu

end Asymptotics.OrderedArrivals
end
