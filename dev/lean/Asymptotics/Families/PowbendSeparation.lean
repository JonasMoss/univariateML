module

public import Asymptotics.Families.PowbendCutoff
import Mathlib.MeasureTheory.Integral.Bochner.SumMeasure

set_option linter.style.header false

/-!
# Separation in the cutoff direction when rank variance is infinite

The square root density ratio at rank one dominates one. Its drop to
any rank exhibits the damped tail explicitly, without differentiating
the normalizer. Every finite truncation of the rank second moment
therefore bounds the Hellinger separation from below.

## Deviations

The exponent is held at its true value. The separation result concerns
a positive cutoff tending to zero.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Heavy

noncomputable section

variable {s t : ℝ}

def p (s : ℝ) (k : ℕ) := exp (logMass k (s, 0))

def g (s t : ℝ) (k : ℕ) := exp ((logMass k (s, t) - logMass k (s, 0)) / 2)

def A (s t : ℝ) := ∑' k, p s k * g s t k

theorem p_pos (s : ℝ) (k : ℕ) : 0 < p s k := exp_pos _

theorem g_pos (s t : ℝ) (k : ℕ) : 0 < g s t k := exp_pos _

theorem p_sum (hs : 1 < s) : Summable (p s) :=
  sum_mass (Boundary.valid hs le_rfl)

theorem p_one (hs : 1 < s) : ∑' k, p s k = 1 :=
  normalized (Boundary.valid hs le_rfl)

theorem g_sq (s t : ℝ) (k : ℕ) :
    p s k * g s t k ^ 2 = exp (logMass k (s, t)) := by
  rw [p, g, pow_two, ← exp_add, ← exp_add]
  congr 1
  ring

theorem g_drop (s t : ℝ) (k : ℕ) : g s t k = g s t 0 * exp (-(t*k/2)) := by
  rw [g, g, ← exp_add]
  congr 1
  simp only [logMass, potential, rank, Nat.cast_add, Nat.cast_zero, Nat.cast_one]
  ring

theorem g_top (ht : 0 ≤ t) (k : ℕ) : g s t k ≤ g s t 0 := by
  rw [g_drop s t k]
  exact mul_le_of_le_one_right (g_pos _ _ _).le
    (exp_le_one_iff.mpr (neg_nonpos.mpr (by positivity)))

theorem g_top_one (hs : 1 < s) (ht : 0 ≤ t) : 1 ≤ g s t 0 := by
  by_contra! h
  have hsq : g s t 0 ^ 2 < 1 := by nlinarith [g_pos s t 0]
  have H : (∑' k, exp (logMass k (s, t))) ≤ ∑' k, p s k * g s t 0 ^ 2 := by
    exact (sum_mass (Boundary.valid hs ht)).tsum_le_tsum (fun k ↦ by
      rw [← g_sq]
      exact mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (g_pos _ _ _).le
        (g_top ht k) 2) (p_pos _ _).le) ((p_sum hs).mul_right _)
  rw [normalized (Boundary.valid hs ht), tsum_mul_right, p_one hs, one_mul] at H
  exact hsq.not_ge H

theorem sum_affinity (hs : 1 < s) (ht : 0 ≤ t) :
    Summable (fun k ↦ p s k * g s t k) := by
  refine Summable.of_norm_bounded ((p_sum hs).mul_right (g s t 0)) ?_
  intro k
  rw [Real.norm_of_nonneg (mul_pos (p_pos _ _) (g_pos _ _ _)).le]
  exact mul_le_mul_of_nonneg_left (g_top ht k) (p_pos _ _).le

def error (s t : ℝ) (k : ℕ) := p s k * (1 - g s t k) ^ 2

theorem error_pos (s t : ℝ) (k : ℕ) : 0 ≤ error s t k :=
  mul_nonneg (p_pos _ _).le (sq_nonneg _)

theorem error_sum (hs : 1 < s) (ht : 0 ≤ t) : HasSum (error s t) (2 * (1 - A s t)) := by
  have h := ((p_sum hs).hasSum.add (sum_mass (Boundary.valid hs ht)).hasSum).sub
    ((sum_affinity hs ht).hasSum.mul_left 2)
  rw [p_one hs, normalized (Boundary.valid hs ht)] at h
  convert h using 1
  · funext k
    unfold error
    rw [← g_sq]
    ring
  · unfold A
    ring

theorem affinity_le (hs : 1 < s) (ht : 0 ≤ t) : A s t ≤ 1 := by
  have h : 0 ≤ ∑' k, error s t k := tsum_nonneg (error_pos s t)
  rw [(error_sum hs ht).tsum_eq] at h
  linarith

theorem affinity_integral (hs : 1 < s) (ht : 0 ≤ t) :
    Integrable (g s t) (law (s, 0)) ∧ (∫ k, g s t k ∂law (s, 0)) = A s t := by
  let _ := prob (Boundary.valid hs le_rfl)
  have hi : Integrable (g s t) (law (s, 0)) :=
    (integrable_const (g s t 0)).mono' Measurable.of_discrete.aestronglyMeasurable
      (ae_of_all _ fun k ↦ by rw [Real.norm_of_nonneg (g_pos _ _ _).le]; exact g_top ht k)
  refine ⟨hi, ?_⟩
  rw [integral_countable hi]
  apply tsum_congr
  intro k
  rw [measureReal_def, singleton_mass, ENNReal.toReal_ofReal (exp_pos _).le, smul_eq_mul]
  rfl

theorem drop_bound (hs : 1 < s) (ht : 0 ≤ t) (k : ℕ) (hk : t * k ≤ 2) :
    t * k / 4 ≤ g s t 0 - g s t k := by
  let u := t * k / 2
  have hu : 0 ≤ u := by unfold u; positivity
  have hl : u ≤ 1 := by unfold u; linarith
  have he : u / 2 ≤ 1 - exp (-u) := by
    rw [exp_neg, le_sub_comm, inv_le_iff_one_le_mul₀ (exp_pos _)]
    have h := mul_le_mul_of_nonneg_left (add_one_le_exp u)
      (show 0 ≤ 1 - u / 2 by linarith)
    nlinarith
  rw [g_drop s t k, ← mul_one (g s t 0), mul_assoc, one_mul, ← mul_sub]
  refine le_trans ?_ (le_mul_of_one_le_left (by linarith : 0 ≤ 1 - exp (-u)) (g_top_one hs ht))
  unfold u at *
  linarith

def moment (s : ℝ) (k : ℕ) := p s k * (k:ℝ) ^ 2

theorem truncated (hs : 1 < s) (ht : 0 ≤ t) (K : Finset ℕ)
    (hK : ∀ k ∈ K, t * k ≤ 2) :
    t ^ 2 * (∑ k ∈ K, moment s k) ≤
      64 * ((p s 0)⁻¹ + 1) * (1 - A s t) := by
  have hp := p_pos s 0
  have hp' := (p_sum hs).sum_le_tsum K (fun k _ ↦ (p_pos _ _).le)
  rw [p_one hs] at hp'
  have he := error_sum hs ht
  have h0 := he.summable.le_tsum 0 (fun k _ ↦ error_pos _ _ _)
  have he' := he.summable.sum_le_tsum K (fun k _ ↦ error_pos _ _ _)
  rw [he.tsum_eq] at h0 he'
  have h0' : (1 - g s t 0) ^ 2 ≤ (p s 0)⁻¹ * (2 * (1 - A s t)) :=
    (le_inv_mul_iff₀ hp).mpr h0
  calc
    t ^ 2 * (∑ k ∈ K, moment s k) ≤
        ∑ k ∈ K, 32 * (p s k * (1 - g s t 0) ^ 2 + error s t k) := by
      rw [Finset.mul_sum]
      refine Finset.sum_le_sum (fun k hk ↦ ?_)
      have h := drop_bound hs ht k (hK k hk)
      have hsq : (t * k) ^ 2 ≤ 32 * ((1 - g s t 0)^2 + (1 - g s t k)^2) := by
        have h2 := pow_le_pow_left₀ (by positivity) h 2
        nlinarith [sq_nonneg (2 - g s t 0 - g s t k)]
      unfold moment error
      linarith [mul_le_mul_of_nonneg_left hsq (p_pos s k).le]
    _ ≤ _ := by
      rw [← Finset.mul_sum, Finset.sum_add_distrib, ← Finset.sum_mul]
      linarith [mul_le_mul_of_nonneg_right hp' (sq_nonneg (1 - g s t 0))]

theorem infinite_second (hs : 1 < s) (hu : s ≤ 3) : ¬Summable (moment s) := by
  intro h
  have hp := (Z_pos (Boundary.valid hs le_rfl))
  have he : Summable (weight (s-1-1, 0)) := by
    refine Summable.of_norm_bounded (((h.add (p_sum hs)).mul_right 2).mul_right (Z (s, 0))) ?_
    intro k
    rw [Real.norm_of_nonneg (weight_pos _ _).le, Boundary.lower_power, Boundary.lower_power]
    change _ ≤ (moment s k + p s k) * 2 * Z (s, 0)
    have hw : weight (s, 0) k = p s k * Z (s, 0) := by
      rw [p, logMass, exp_sub, exp_log hp, div_mul_cancel₀ _ hp.ne']
      rfl
    rw [hw]
    unfold moment
    have hr : rank k ^ 2 ≤ ((k:ℝ)^2 + 1) * 2 := by
      simp only [rank, Nat.cast_add, Nat.cast_one]
      nlinarith [sq_nonneg ((k:ℝ)-1)]
    linarith [mul_le_mul_of_nonneg_left hr (mul_pos (p_pos s k) hp).le]
  linarith [(summable_face _).mp he]

theorem separation (hs : 1 < s) (hu : s ≤ 3) :
    Tendsto (fun t ↦ (1 - A s t) / t^2) (𝓝[>] 0) atTop := by
  refine tendsto_atTop.2 (fun b ↦ ?_)
  let C := 64 * ((p s 0)⁻¹ + 1)
  have hC : 0 < C := by have := p_pos s 0; unfold C; positivity
  have h : ∃ K : Finset ℕ, b * C < ∑ k ∈ K, moment s k := by
    by_contra! hh
    exact infinite_second hs hu (summable_of_sum_le
      (fun k ↦ mul_nonneg (p_pos _ _).le (sq_nonneg _)) hh)
  obtain ⟨K, hK⟩ := h
  have ht : ∀ᶠ t in 𝓝[>] (0:ℝ), ∀ k ∈ K, t * (k:ℝ) ≤ 2 := by
    apply (eventually_all_finset K).mpr
    intro k _
    exact ((continuous_id.mul continuous_const).continuousWithinAt (x := (0:ℝ))
      (s := Ioi 0)).tendsto.eventually (Iic_mem_nhds (by simp : (0:ℝ) * k < 2))
  filter_upwards [ht, self_mem_nhdsWithin] with t htk ht'
  have htp : 0 < t := ht'
  have hb := truncated hs htp.le K htk
  apply (le_div_iff₀ (by positivity : 0 < t^2)).mpr
  apply le_of_mul_le_mul_left _ hC
  change t^2 * (∑ k ∈ K, moment s k) ≤ C * (1-A s t) at hb
  linarith [mul_le_mul_of_nonneg_left hK.le (sq_nonneg t)]

end
end Asymptotics.Powbend.Heavy

end
