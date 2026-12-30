module

public import UnivariateML.Family.ZipfMandelbrot
public import Mathlib.Probability.Independence.Basic
public import Mathlib.MeasureTheory.Function.ConvergenceInDistribution

set_option linter.style.header false

/-!
# Finite Zipf–Mandelbrot with unknown endpoint

The full marginal CDF and independence specify the data law.
The endpoint error vanishes eventually almost surely, even if the shapes
are to be fitted as well.

## Deviations

The endpoint result does not assert that a shape maximum exists.
A measurable choice among tied shape estimates may affect the shape limit.
-/

@[expose] public section

open Filter MeasureTheory ProbabilityTheory UnivariateML.ZipfMandelbrot
open scoped ENNReal Topology

namespace Asymptotics.ZipfMandelbrot

noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {X : ℕ → Ω → ℕ} {N : ℕ} {s v : ℝ}

/-- The CDF on ranks, including zero and all ranks above N. -/
def cdf (s v : ℝ) (N k : ℕ) : ℝ≥0∞ :=
  ENNReal.ofReal (partition s v (min k N) / partition s v N)

structure Sample (P : Measure Ω) (X : ℕ → Ω → ℕ) (s v : ℝ) (N : ℕ) : Prop where
  endpoint : 0 < N
  shift : -1 < v
  measurable : ∀ i, Measurable (X i)
  independent : iIndepFun X P
  marginal : ∀ i k, P (X i ⁻¹' Set.Iic k) = cdf s v N k

def estimate (X : ℕ → Ω → ℕ) (n : ℕ) (ω : Ω) : ℕ :=
  peak fun i : Fin n => X i.val ω

omit [MeasurableSpace Ω] in
theorem estimate_event (X : ℕ → Ω → ℕ) (n k : ℕ) :
    {ω | estimate X n ω ≤ k} = ⋂ i ∈ Finset.range n, X i ⁻¹' Set.Iic k := by
  ext ω
  simp [estimate, peak_le, Fin.forall_iff]

omit [IsProbabilityMeasure P] in
theorem Sample.measurable_estimate (h : Sample P X s v N) (n : ℕ) :
    Measurable (estimate X n) := by
  apply measurable_of_Iic
  intro k
  change MeasurableSet {ω | estimate X n ω ≤ k}
  rw [estimate_event]
  exact MeasurableSet.iInter fun i => MeasurableSet.iInter fun _ =>
    (h.measurable i) measurableSet_Iic

omit [IsProbabilityMeasure P] in
theorem Sample.cdf_estimate (h : Sample P X s v N) (n k : ℕ) :
    P {ω | estimate X n ω ≤ k} = cdf s v N k ^ n := by
  rw [estimate_event, h.independent.measure_inter_preimage_eq_mul (Finset.range n)
    (sets := fun _ => Set.Iic k) (fun _ _ => measurableSet_Iic)]
  simp [h.marginal]

/-- The marginal CDF assumption gives exactly the masses used in the likelihood. -/
theorem Sample.rank_probability (h : Sample P X s v N) (i k : ℕ) :
    P {ω | X i ω = k} = ENNReal.ofReal (mass s v N k) := by
  cases k with
  | zero =>
    simpa [mass, cdf, partition, Set.preimage, Set.Iic] using h.marginal i 0
  | succ k =>
    have hs : X i ⁻¹' Set.Iic k ⊆ X i ⁻¹' Set.Iic (k+1) :=
      fun _ hw => Nat.le.step hw
    have hd : {ω | X i ω = k + 1} =
        (X i ⁻¹' Set.Iic (k + 1)) \ (X i ⁻¹' Set.Iic k) := by
      ext ω
      change X i ω = k + 1 ↔ X i ω ≤ k + 1 ∧ ¬ X i ω ≤ k
      omega
    rw [hd, measure_sdiff hs ((h.measurable i) measurableSet_Iic).nullMeasurableSet
      (measure_ne_top P _), h.marginal, h.marginal]
    by_cases hk : k + 1 ≤ N
    · have hnn : 0 ≤ partition s v k / partition s v N :=
        div_nonneg (Finset.sum_nonneg fun _ _ => (Real.exp_pos _).le)
          (partition_pos s v h.endpoint).le
      rw [cdf, cdf, min_eq_left hk, min_eq_left (by omega : k ≤ N),
        ← ENNReal.ofReal_sub _ hnn, ← sub_div, mass,
        ite_eq_left ⟨Nat.succ_pos _, hk⟩]
      simp only [partition, Finset.sum_range_succ, add_sub_cancel_left]
    · simp [cdf, min_eq_right (by omega : N ≤ k+1), min_eq_right (by omega : N ≤ k),
        mass, hk]

theorem Sample.support (h : Sample P X s v N) :
    ∀ᵐ ω ∂P, ∀ i, 0 < X i ω ∧ X i ω ≤ N := by
  rw [ae_all_iff]
  intro i
  have lo : ∀ᵐ ω ∂P, 0 < X i ω := by
    rw [ae_iff]
    have hz := h.marginal i 0
    simpa [cdf, partition, Set.preimage, Set.Iic] using hz
  have hi : ∀ᵐ ω ∂P, X i ω ≤ N := by
    change (X i ⁻¹' Set.Iic N) ∈ ae P
    rw [mem_ae_iff_prob_eq_one ((h.measurable i) measurableSet_Iic), h.marginal]
    simp [cdf, (partition_pos s v h.endpoint).ne']
  exact lo.and hi

theorem Sample.mle (h : Sample P X s v N) :
    ∀ᵐ ω ∂P, ∀ n : ℕ, 0 < n → ∀ m : ℕ, m ≠ estimate X n ω →
      likelihood s v (fun i : Fin n => X i.val ω) m <
      likelihood s v (fun i : Fin n => X i.val ω) (estimate X n ω) := by
  filter_upwards [h.support] with ω hω
  intro n hn m hm
  exact strict_max hn s v _ (fun i => (hω i.val).1) hm

omit [IsProbabilityMeasure P] in
theorem Sample.miss_probability (h : Sample P X s v N) (n : ℕ) :
    P {ω | estimate X n ω < N} = cdf s v N (N - 1) ^ n := by
  have hn := h.endpoint
  rw [← h.cdf_estimate]
  congr 1
  ext ω
  change estimate X n ω < N ↔ estimate X n ω ≤ N - 1
  omega

theorem Sample.error_probability (h : Sample P X s v N) (n : ℕ) :
    P {ω | estimate X n ω ≠ N} = cdf s v N (N - 1) ^ n := by
  rw [← h.miss_probability]
  apply measure_congr
  filter_upwards [h.support] with ω hx
  have hu : estimate X n ω ≤ N := peak_le.mpr (fun i => (hx i.val).2)
  change estimate X n ω ≠ N ↔ estimate X n ω < N
  omega

omit [IsProbabilityMeasure P] in
theorem Sample.cdf_prev_lt_one (h : Sample P X s v N) :
    cdf s v N (N - 1) < 1 := by
  have hn := h.endpoint
  rw [cdf, ENNReal.ofReal_lt_one, div_lt_one (partition_pos s v hn)]
  exact partition_strictMono s v (by omega)

/-- No positive probability remains for a path that always misses the last rank. -/
theorem Sample.eventually_exact (h : Sample P X s v N) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, estimate X n ω = N := by
  have hit : ∀ᵐ ω ∂P, ∃ i, N ≤ X i ω := by
    rw [ae_iff]
    refine le_antisymm ?_ bot_le
    apply ge_of_tendsto (ENNReal.tendsto_pow_atTop_nhds_zero_of_lt_one h.cdf_prev_lt_one)
    refine Eventually.of_forall (fun n => ?_)
    rw [← h.cdf_estimate]
    apply measure_mono
    intro ω hω
    have hn := h.endpoint
    apply peak_le.mpr
    intro i
    have hi : ¬ N ≤ X i.val ω := fun he => hω ⟨i.val, he⟩
    omega
  filter_upwards [h.support, hit] with ω hx hw
  obtain ⟨i, hi⟩ := hw
  filter_upwards [eventually_gt_atTop i] with n hn
  exact le_antisymm (peak_le.mpr fun j => (hx j.val).2)
    (hi.trans (le_peak (fun j : Fin n => X j.val ω) ⟨i, hn⟩))

/-- Almost surely the unknown-endpoint and true-endpoint problems agree
eventually, simultaneously over all shape restrictions and all maximizers.
This does not assert that a maximizing shape exists. -/
theorem Sample.eventual_profile_iff (h : Sample P X s v N) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ (D : Set (ℝ × ℝ)) (m : ℕ) (θ : ℝ × ℝ),
      GlobalFit D (fun i : Fin n => X i.val ω) m θ ↔
        m = N ∧ FixedEndpointFit D (fun i : Fin n => X i.val ω) N θ := by
  filter_upwards [h.support, h.eventually_exact] with ω hx he
  filter_upwards [eventually_gt_atTop 0, he] with n hn hN
  intro D m θ
  have eq : peak (fun i : Fin n => X i.val ω) = N := hN
  rw [profile_iff hn D _ (fun i => (hx i.val).1), eq]

theorem Sample.strong_consistency (h : Sample P X s v N) :
    ∀ᵐ ω ∂P, Tendsto (fun n => estimate X n ω) atTop (𝓝 N) := by
  filter_upwards [h.eventually_exact] with ω hw
  exact tendsto_const_nhds.congr' (hw.mono (fun _ he => he.symm))

/-- The convergence-in-probability statement used in the repository. -/
theorem Sample.consistent (h : Sample P X s v N) :
    TendstoInMeasure P (estimate X) atTop (fun _ => N) :=
  tendstoInMeasure_of_tendsto_ae
    (fun n => (h.measurable_estimate n).aestronglyMeasurable) h.strong_consistency

/-- At each fixed true law the centered error has a degenerate limit
under every deterministic scaling, including square-root n. -/
theorem Sample.pointwise_law (h : Sample P X s v N) (a : ℕ → ℝ) :
    TendstoInDistribution
      (fun n ω => a n * ((estimate X n ω : ℝ) - (N : ℝ))) atTop
      (fun _ : Ω => (0 : ℝ)) (fun _ => P) P := by
  apply tendstoInDistribution_of_ae_tendsto _ aemeasurable_const
  · filter_upwards [h.eventually_exact] with ω hw
    apply tendsto_const_nhds.congr'
    filter_upwards [hw] with n hn
    simp [hn]
  · intro n
    have hf : Measurable (fun ω => (estimate X n ω : ℝ)) :=
      (measurable_of_countable (f := fun k : ℕ => (k : ℝ))).comp (h.measurable_estimate n)
    exact (measurable_const.mul (hf.sub measurable_const)).aemeasurable

end
end Asymptotics.ZipfMandelbrot
