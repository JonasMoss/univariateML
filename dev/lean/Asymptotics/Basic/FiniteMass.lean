module

public import Asymptotics.Basic.Empirical
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Strong consistency of fitted probabilities on a finite support

The empirical log likelihood dominates its value at the truth. Comparison
with the empirical distribution bounds each squared difference of square
roots by the empirical relative entropy. At any strictly positive truth
the latter tends to zero.

## Deviations

The result assumes eventual comparison on each path under consideration.
It requires neither identifiability nor existence on every sample and
gives convergence of probabilities, without parameter recovery.
-/

@[expose] public section

open Filter Topology MeasureTheory Real

namespace Asymptotics.FiniteMass

noncomputable section

variable {N : ℕ}

def cross (t q : Fin N → ℝ) := ∑ i, t i * log (q i)

private theorem cell {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    (√b - √a) ^ 2 ≤ b - a + a * log a - a * log b := by
  have hlog (x : ℝ) (hx : 0 < x) : log x = 2 * log (√x) := by
    calc
      _ = log ((√x) ^ 2) := by rw [Real.sq_sqrt hx.le]
      _ = _ := by rw [log_pow]; norm_num
  have h := Real.log_le_sub_one_of_pos (div_pos (sqrt_pos.mpr hb) (sqrt_pos.mpr ha))
  rw [Real.log_div (sqrt_pos.mpr hb).ne' (sqrt_pos.mpr ha).ne'] at h
  have hu := mul_le_mul_of_nonneg_left h ha.le
  have he : a * (√b / √a) = √a * √b := by
    rw [← mul_div_assoc, div_eq_iff (sqrt_pos.mpr ha).ne']
    nlinarith [congrArg (fun z ↦ z * √b) (Real.sq_sqrt ha.le)]
  rw [mul_sub, mul_sub, he] at hu
  rw [hlog a ha, hlog b hb]
  nlinarith only [hu, Real.sq_sqrt ha.le, Real.sq_sqrt hb.le]

theorem gap {p t q : Fin N → ℝ} (ht : ∀ i, 0 < t i) (hq : ∀ i, 0 < q i)
    (ht1 : ∑ i, t i = 1) (hq1 : ∑ i, q i = 1)
    (h : cross t p ≤ cross t q) (j : Fin N) :
    (√(q j) - √(t j)) ^ 2 ≤ cross t t - cross t p := by
  have hs := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦ cell (ht i) (hq i)
  simp only [Finset.sum_sub_distrib, Finset.sum_add_distrib, ht1, hq1,
    sub_self, zero_add] at hs
  exact (Finset.single_le_sum (f := fun i ↦ (√(q i) - √(t i)) ^ 2)
    (fun _ _ ↦ sq_nonneg _) (Finset.mem_univ j)).trans (hs.trans (sub_le_sub_left h _))

theorem recover {p : Fin N → ℝ} (hp : ∀ i, 0 < p i)
    {t q : ℕ → Fin N → ℝ} (ht : ∀ i, Tendsto (fun n ↦ t n i) atTop (𝓝 (p i)))
    (hfit : ∀ᶠ n in atTop, (∑ i, t n i) = 1 ∧ (∀ i, 0 < q n i) ∧
      (∑ i, q n i) = 1 ∧ cross (t n) p ≤ cross (t n) (q n)) (j : Fin N) :
    Tendsto (fun n ↦ q n j) atTop (𝓝 (p j)) := by
  have hl : Tendsto (fun n ↦ cross (t n) (t n)) atTop (𝓝 (cross p p)) :=
    tendsto_finsetSum _ fun i _ ↦ (ht i).mul ((ht i).log (hp i).ne')
  have hr : Tendsto (fun n ↦ cross (t n) p) atTop (𝓝 (cross p p)) :=
    tendsto_finsetSum _ fun i _ ↦ (ht i).mul tendsto_const_nhds
  have he : ∀ᶠ n in atTop, ∀ i, 0 < t n i :=
    eventually_all.mpr fun i ↦ (ht i).eventually (lt_mem_nhds (hp i))
  have hv : Tendsto (fun n ↦ (√(q n j) - √(t n j)) ^ 2) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (show Tendsto (fun n ↦ cross (t n) (t n) - cross (t n) p) atTop (𝓝 0)
        by simpa using hl.sub hr) (Eventually.of_forall fun _ ↦ sq_nonneg _)
    filter_upwards [he, hfit] with n hn h
    exact gap hn h.2.1 h.1 h.2.2.1 h.2.2.2 j
  have hw : Tendsto (fun n ↦ √(q n j) - √(t n j)) atTop (𝓝 0) := by
    apply tendsto_zero_iff_norm_tendsto_zero.mpr
    simpa only [Real.norm_eq_abs, sqrt_sq_eq_abs, sqrt_zero] using hv.sqrt
  have hs := (hw.add (ht j).sqrt).pow 2
  simp only [sub_add_cancel, zero_add, Real.sq_sqrt (hp j).le] at hs
  apply hs.congr'
  filter_upwards [hfit] with n hn
  exact Real.sq_sqrt (hn.2.1 j).le

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure (Fin N)}
  (sample : IIDSample P ν)

def freq (n : ℕ) (ω : Ω) (i : Fin N) :=
  empiricalMean sample (fun k ↦ if k = i then (1 : ℝ) else 0) n ω

theorem freq_sum (n : ℕ) (hn : 0 < n) (ω : Ω) : ∑ i, freq sample n ω i = 1 := by
  simp only [freq, empiricalMean, smul_eq_mul, ← Finset.mul_sum]
  rw [Finset.sum_comm]
  simp [hn.ne']

theorem cross_eq (q : Fin N → ℝ) (n : ℕ) (ω : Ω) :
    cross (freq sample n ω) q =
      (n : ℝ)⁻¹ * ∑ j : Fin n, log (q (sample.obs j ω)) := by
  simp only [cross, freq, empiricalMean, smul_eq_mul, mul_assoc,
    ← Finset.mul_sum, Finset.sum_mul]
  rw [Finset.sum_comm, Fin.sum_univ_eq_sum_range (fun j ↦ log (q (sample.obs j ω))) n]
  simp [ite_mul]

theorem freq_tendsto [IsProbabilityMeasure P] [IsProbabilityMeasure ν] :
    ∀ᵐ ω ∂P, ∀ i, Tendsto (fun n ↦ freq sample n ω i) atTop (𝓝 (ν.real {i})) := by
  rw [ae_all_iff]
  intro i
  let f : Fin N → ℝ := fun k ↦ if k = i then 1 else 0
  have hi : Integrable f ν := Integrable.of_finite
  have he : (∫ k, f k ∂ν) = ν.real {i} := by
    rw [show f = Set.indicator {i} (fun _ ↦ (1 : ℝ)) by ext k; simp [f, Set.indicator],
      integral_indicator (measurableSet_singleton i), integral_const,
      smul_eq_mul, mul_one, measureReal_def, Measure.restrict_apply_univ, ← measureReal_def]
  rw [← he]
  exact sample.empiricalMean_tendsto_ae Measurable.of_discrete hi

end

end Asymptotics.FiniteMass
