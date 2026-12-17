module

public import Asymptotics.Families.HalfTMinSelect
import all Asymptotics.Families.HalfTNormalInformation
import all Asymptotics.Threshold.JumpReduction
import TauCeti.Probability.Cdf

set_option linter.style.header false

/-! # Confinement in the half-Student closure

An atomless sample puts at least one observation below a fixed cutoff
and a strict majority in a bounded interval separated above that cutoff.
The support constraint therefore separates every feasible location from
the same majority. The Student tail penalty controls both scale and
location on these observations, including at reciprocal df zero.

## Deviations

The general result needs a measurable integrable benchmark log likelihood.
Only the benchmark needs to be integrable, even for heavy-tailed laws.
The standard half-normal application verifies this for the true parameter.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.HalfTMin

open Threshold HalfTNormalInformation Face.StudentT
local notation "V" => EuclideanSpace ℝ (Fin 3)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {D : Measure ℝ}

private theorem scale_bands (D : Measure ℝ) [IsProbabilityMeasure D] [NullSingletonClass D] :
    ∃ a b K : ℝ, a < b ∧ 0 < D.real (Iic a) ∧ 2 / 3 < D.real (Ioc b K) := by
  have quantile (r : ℝ) (h : 0 < r) (h' : r < 1) : ∃ x, cdf D x = r := by
    obtain ⟨a,ha⟩ := ((tendsto_cdf_atBot D).eventually_lt_const h).exists
    obtain ⟨b,hb⟩ := ((tendsto_cdf_atTop D).eventually_const_lt h').exists
    exact intermediate_value_univ a b D.continuous_cdf_of_noAtoms ⟨ha.le,hb.le⟩
  obtain ⟨a,ha⟩ := quantile (1/16) (by norm_num) (by norm_num)
  obtain ⟨b,hb⟩ := quantile (1/8) (by norm_num) (by norm_num)
  obtain ⟨K,hK⟩ := quantile (7/8) (by norm_num) (by norm_num)
  have hab : a < b := lt_of_not_ge fun h ↦ by linarith [(cdf D).mono h]
  have hbk : b < K := lt_of_not_ge fun h ↦ by linarith [(cdf D).mono h]
  refine ⟨a,b,K,hab,?_,?_⟩
  · rw [← cdf_eq_real,ha]; norm_num
  · rw [D.measureReal_Ioc_eq_cdf_sub hbk.le,hb,hK]; norm_num

private noncomputable def countWeight (S : Set ℝ) : ℝ → ℝ := S.indicator (fun _ ↦ (1 : ℝ))

private theorem scale_event (s : IIDSample P D) [NullSingletonClass D]
    {g : ℝ → ℝ} (hm : Measurable g) (hi : Integrable g D) :
    ∃ a b K L : ℝ, a < b ∧ ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → 0 < n ∧ 0 < empiricalMean s (countWeight (Iic a)) n ω ∧
        2 / 3 ≤ empiricalMean s (countWeight (Ioc b K)) n ω ∧ L ≤ empiricalMean s g n ω := by
  let _ : IsProbabilityMeasure D := (s.law 0).isProbabilityMeasure_iff.mp inferInstance
  obtain ⟨a,b,K,hab,ha,hb⟩ := scale_bands D
  let L := (∫ x, g x ∂D) - 1
  let G (n : ℕ) := {ω | 0 < n} ∩ ({ω | 0 < empiricalMean s (countWeight (Iic a)) n ω} ∩
    ({ω | 2 / 3 ≤ empiricalMean s (countWeight (Ioc b K)) n ω} ∩ {ω | L ≤ empiricalMean s g n ω}))
  have mm {f : ℝ → ℝ} (hf : Measurable f) (n : ℕ) :
      AEMeasurable (empiricalMean s f n) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ hf.comp_aemeasurable
      (s.law i).aemeasurable).const_smul (n : ℝ)⁻¹
  have ma : Measurable (countWeight (Iic a)) := measurable_const.indicator measurableSet_Iic
  have mb : Measurable (countWeight (Ioc b K)) := measurable_const.indicator measurableSet_Ioc
  have hG (n : ℕ) : NullMeasurableSet (G n) P := by
    have hn : MeasurableSet {ω : Ω | 0 < n} := by by_cases h : 0 < n <;> simp [h]
    exact hn.nullMeasurableSet.inter ((nullMeasurableSet_lt aemeasurable_const (mm ma n)).inter
      ((nullMeasurableSet_le aemeasurable_const (mm mb n)).inter
        (nullMeasurableSet_le aemeasurable_const (mm hm n))))
  have he : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
    filter_upwards [
      s.empiricalMean_tendsto_ae ma ((integrable_const _).indicator measurableSet_Iic),
      s.empiricalMean_tendsto_ae mb ((integrable_const _).indicator measurableSet_Ioc),
      s.empiricalMean_tendsto_ae hm hi] with ω hu hv hw
    have h₁ : 0 < ∫ x, countWeight (Iic a) x ∂D := by
      rw [show (∫ x, countWeight (Iic a) x ∂D) = _ from integral_indicator_one measurableSet_Iic]
      exact ha
    have h₂ : 2 / 3 < ∫ x, countWeight (Ioc b K) x ∂D := by
      rw [show (∫ x, countWeight (Ioc b K) x ∂D) = _ from integral_indicator_one measurableSet_Ioc]
      exact hb
    have h₃ : L < ∫ x, g x ∂D := sub_lt_self _ one_pos
    filter_upwards [eventually_gt_atTop (0 : ℕ), hu.eventually_const_lt h₁,
      hv.eventually_const_lt h₂, hw.eventually_const_lt h₃] with n hn h₀ h₁ h₂
    exact ⟨hn, h₀, h₁.le, h₂.le⟩
  exact ⟨a,b,K,L,hab,G,nullEvent_failure hG he,fun _ _ h ↦ h⟩

private noncomputable def pen (p : V) (x : ℝ) :=
  log (1 + ((x - p 0) * exp (-p 1)) ^ 2 / 2)

private theorem pen_nonneg (p : V) (x : ℝ) : 0 ≤ pen p x :=
  log_nonneg (le_add_of_nonneg_right (by positivity))

private theorem pen_location {b K x : ℝ} (p : V) (hx : x ∈ Ioc b K) :
    log (1 + (max 0 (|p 0| - (|b| + |K|)) * exp (-p 1)) ^ 2 / 2) ≤ pen p x := by
  have hx' : |x| ≤ |b| + |K| := by
    rw [abs_le]
    constructor
    · linarith [hx.1, neg_abs_le b, abs_nonneg K]
    · linarith [hx.2, le_abs_self K, abs_nonneg b]
  have h : max 0 (|p 0| - (|b| + |K|)) ≤ |x - p 0| := by
    apply max_le (abs_nonneg _)
    linarith [abs_sub_abs_le_abs_sub (p 0) x, abs_sub_comm x (p 0)]
  have hp := pow_le_pow_left₀ (le_max_left _ _) h 2
  rw [sq_abs] at hp
  unfold pen
  apply log_le_log (by positivity)
  rw [mul_pow, mul_pow]
  gcongr

omit [IsProbabilityMeasure P] in
private theorem empirical_pen (s : IIDSample P D) {n : ℕ} {ω : Ω} {A : Set ℝ} (p : V)
    (hA : 2 / 3 ≤ empiricalMean s (countWeight A) n ω)
    {r : ℝ} (hr : ∀ x ∈ A, r ≤ pen p x) :
    2 / 3 * r ≤ empiricalMean s (pen p) n ω := by
  by_cases h : 0 ≤ r
  · apply (mul_le_mul_of_nonneg_right hA h).trans
    simp only [empiricalMean, smul_eq_mul, mul_assoc, Finset.sum_mul]
    apply mul_le_mul_of_nonneg_left _ (by positivity)
    apply Finset.sum_le_sum
    intro i _
    by_cases hmem : s.obs i ω ∈ A
    · simpa [countWeight, hmem] using hr (s.obs i ω) hmem
    · simpa [countWeight, hmem] using pen_nonneg p (s.obs i ω)
  apply (mul_nonpos_of_nonneg_of_nonpos (by norm_num : (0 : ℝ) ≤ 2 / 3)
    (le_of_not_ge h)).trans
  exact mul_nonneg (by positivity) (Finset.sum_nonneg fun i _ ↦ pen_nonneg _ _)

omit [IsProbabilityMeasure P] in
private theorem below_cut (s : IIDSample P D) {n : ℕ} {ω : Ω} {a : ℝ} {p : V}
    (hp : p ∈ feasible n (fun i ↦ s.obs i ω))
    (ha : 0 < empiricalMean s (countWeight (Iic a)) n ω) : p 0 ≤ a := by
  by_contra! h
  have hzero : ∑ i ∈ Finset.range n, countWeight (Iic a) (s.obs i ω) = 0 := by
    refine Finset.sum_eq_zero fun i hi ↦ ?_
    exact indicator_of_notMem (show s.obs i ω ∉ Iic a from
      (h.trans_le (hp.2 i (Finset.mem_range.mp hi))).not_ge) _
  simp [empiricalMean, hzero] at ha

omit [IsProbabilityMeasure P] in
private theorem empirical_comp (s : IIDSample P D) {n : ℕ} (hn : 0 < n) {ω : Ω}
    {p : V} (hp : p ∈ domain) {g : ℝ → ℝ} {B : ℝ}
    (hB : ∀ x : ℝ, ∀ q : V, q ∈ domain → logDensity x q ≤ B - q 1 - pen q x)
    (hw : (∑ i ∈ Finset.range n, g (s.obs i ω)) ≤ objective n (fun i ↦ s.obs i ω) p) :
    empiricalMean s g n ω ≤ B - p 1 - empiricalMean s (pen p) n ω := by
  have hc := hw.trans (Finset.sum_le_sum (s := Finset.range n) (fun i _ ↦ hB (s.obs i ω) p hp))
  rw [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_range, nsmul_eq_mul] at hc
  have hnr : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  simpa [empiricalMean, smul_eq_mul, mul_sub, hnr] using
    mul_le_mul_of_nonneg_left hc (inv_nonneg.mpr (Nat.cast_nonneg n : (0 : ℝ) ≤ n))

/-- Compact confinement of every feasible half-Student competitor beating
an integrable benchmark, for an arbitrary atomless sampling law. -/
theorem scale_confine_atomless (s : IIDSample P D) [NullSingletonClass D]
    {g : ℝ → ℝ} (hm : Measurable g) (hi : Integrable g D) :
    ∃ R > (0 : ℝ), ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → ∀ p : V, p ∈ feasible n (fun i ↦ s.obs i ω) →
        (∑ i ∈ Finset.range n, g (s.obs i ω)) ≤ objective n (fun i ↦ s.obs i ω) p →
        ‖p‖ ≤ R := by
  obtain ⟨a,b,K,L,hab,G,hG,h⟩ := scale_event s hm hi
  obtain ⟨B,hB⟩ := global_logDensity_upper
  let c : ℝ := 2 / 3
  let lo := (L - B + c * log ((b - a)^2 / 2)) / (2 * c - 1)
  let M := |b| + |K| + sqrt (2 * exp ((B - L - lo) / c)) * exp (B - L)
  let H := |lo| + |B - L|
  refine ⟨sqrt (M^2 + H^2 + 1), by positivity, G, hG, ?_⟩
  intro n ω hω p hp hw
  obtain ⟨hn,ha,hc,hg⟩ := h n ω hω
  have hpa := below_cut s hp ha
  let A := empiricalMean s (pen p) n ω
  have hA : 0 ≤ A := mul_nonneg (by positivity) (Finset.sum_nonneg fun _ _ ↦ pen_nonneg _ _)
  have hcomp : L ≤ B - p 1 - A := hg.trans (empirical_comp s hn hp.1 hB hw)
  have hscale : c * (log ((b - a)^2 / 2) - 2 * p 1) ≤ A := by
    apply empirical_pen s p hc
    intro x hx
    apply tail_penalty_lower (sub_pos.mpr hab)
    exact (show b - a ≤ x - p 0 by linarith [hx.1]).trans (le_abs_self _)
  have hloc : c * log (1 + (max 0 (|p 0| - (|b| + |K|)) * exp (-p 1)) ^ 2 / 2) ≤ A :=
    empirical_pen s p hc (fun _ hx ↦ pen_location p hx)
  obtain ⟨hhi,hlo,hpos⟩ := confinement_from_penalties
    (by norm_num [c] : 1 / 2 < c) hA hcomp hscale hloc
  have hp0 : |p 0| ≤ M := hpos
  have hp1 : |p 1| ≤ H := by
    change lo ≤ p 1 at hlo
    rw [abs_le]
    constructor <;> dsimp [H] <;>
      linarith [le_abs_self (B - L), neg_abs_le lo, abs_nonneg lo, abs_nonneg (B - L)]
  have hp2 : |p 2| ≤ 1 := by rw [abs_of_nonneg hp.1.1]; exact hp.1.2
  apply (Real.le_sqrt (norm_nonneg _) (by positivity : 0 ≤ M^2 + H^2 + 1)).mpr
  rw [EuclideanSpace.real_norm_sq_eq, Fin.sum_univ_three]
  have h0 := pow_le_pow_left₀ (abs_nonneg _) hp0 2
  have h1 := pow_le_pow_left₀ (abs_nonneg _) hp1 2
  have h2 := pow_le_pow_left₀ (abs_nonneg _) hp2 2
  simp only [sq_abs] at h0 h1 h2
  linarith

/-- Half-normal application including all feasible locations and scales
and both reciprocal-df boundaries. -/
theorem scale_confine (s : IIDSample P Q) :
    ∃ R > (0 : ℝ), ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → ∀ p : V, p ∈ feasible n (fun i ↦ s.obs i ω) →
        objective n (fun i ↦ s.obs i ω) 0 ≤ objective n (fun i ↦ s.obs i ω) p → ‖p‖ ≤ R := by
  let _ : IsProbabilityMeasure Q := (s.law 0).isProbabilityMeasure_iff.mp inferInstance
  let _ : NullSingletonClass Q := by unfold Q jumpLaw; infer_instance
  have ht : Measurable (fun x ↦ logDensity x (0 : V)) :=
    logDensity_measurable.comp (measurable_id.prodMk measurable_const)
  have h2 : Integrable (fun x ↦ x^2) Q := by
    apply Integrable.of_integral_ne_zero
    have h := moment_recurrence 0
    norm_num at h
    exact h.trans_ne one_ne_zero
  apply scale_confine_atomless s ht
  refine ((integrable_const (-(log (2 * π) / 2))).sub (h2.div_const 2)).congr ?_
  exact ae_of_all _ fun x ↦ by simp [logDensity]

end Asymptotics.HalfTMin
