module

public import Asymptotics.Families.GB2EdgeConsistency

set_option linter.style.header false

/-! # Excluding the reverse orientation on the GB2 edge

Full-line normal and reflected log-gamma trials share a sign restriction
on third differences. An upper exponential endpoint must reach the last
rank, so its mean distance eventually exceeds the empirical mean from
the lower endpoint.

## Deviations

The excluded full-line trials are specified by their normalized log
density and its algebraic form. No compactification theorem is assumed
or proved. The lower exponential contact is profiled at the minimum.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge
open LogConcaveFit TauCeti.Probability
noncomputable section

/-- Includes the Gaussian and the log gamma with a light right tail. -/
def Reverse (g : ℝ → ℝ) : Prop :=
  Density univ g ∧ ∃ C B D A a : ℝ, 0 ≤ A ∧ 0 ≤ a ∧
    ∀ x : ℝ, g x = C + B*x - D*x^2 - A*exp (a*x)

variable {E : ℕ → ℝ}

theorem exclude_reverse (h : Arrival E) :
    ∀ᶠ n in atTop, ∀ g, Reverse g →
      (∑ i : Fin n, g (excess E n i)) < logLik E n 1 none := by
  by_contra! hf
  obtain ⟨φ,hφ,hg⟩ := extraction_of_frequently_atTop
    (hf.and_eventually (eventually_gt_atTop 0))
  choose g hv hw using fun n ↦ (hg n).1
  have : ∀ n, NeZero (φ n) := fun n ↦ ⟨(hg n).2.ne'⟩
  obtain ⟨hp,hm⟩ := recover h hφ.tendsto_atTop (Eventually.of_forall fun n ↦ (hv n).1)
    (Eventually.of_forall fun n ↦ by
      rw [← Fin.sum_univ_eq_sum_range (fun i ↦ g n (excess E (φ n) i))]
      exact hw n)
  exact no_reverse_edge hp hm (Eventually.of_forall fun n ↦ (hv n).2)

theorem excess_unbounded (h : Arrival E) (b : ℝ) :
    ∀ᶠ n in atTop, ∃ i : Fin n, b < excess E n i := by
  suffices ht : ∀ᶠ n in atTop, ∃ i : Fin (n+1), b < excess E (n+1) i by
    obtain ⟨m,hm⟩ := eventually_atTop.mp ht
    filter_upwards [eventually_ge_atTop (m+1)] with n hn
    cases n with
    | zero => omega
    | succ n => exact hm n (by omega)
  have hlt : cdf (expMeasure 1) b < 1 := by
    rw [cdf_expMeasure_eq one_pos]
    split <;> first | exact sub_lt_self _ (exp_pos _) | norm_num
  have ht := ks_excess h (tendsto_add_atTop_nat 1)
  filter_upwards [ht.eventually (gt_mem_nhds (sub_pos.mpr hlt))] with n hn
  by_contra! hall
  let y := fun i : Fin (n+1) ↦ excess E (n+1) i
  have he : cdf (empiricalMeasureOfFintype y) b = 1 := by
    rw [cdf_eq_real, ← integral_indicator_one measurableSet_Iic,
      integral_empiricalMeasureOfFintype
        (measurable_one.indicator measurableSet_Iic).stronglyMeasurable]
    suffices (↑n + 1 : ℝ)⁻¹ * (↑n + 1) = 1 by
      simpa [y,indicator_of_mem (mem_Iic.mpr (hall _)),smul_eq_mul] using this
    exact inv_mul_cancel₀ (by positivity)
  have hb := (le_abs_self _).trans
    (abs_cdf_sub_le_kolmogorovSmirnovDist (empiricalMeasureOfFintype y) (expMeasure 1) b)
  rw [he] at hb
  exact hn.not_ge hb

theorem exclude_upper (h : Arrival E) :
    ∀ᶠ n in atTop, ∀ r c : ℝ, 0 < r → (∀ i : Fin n, excess E n i ≤ c) →
      (∑ i : Fin n, (log r - r*(c - excess E n i))) < logLik E n 1 none := by
  have hl2 := log_pos (show (1:ℝ) < 2 by norm_num)
  filter_upwards [excess_unbounded h 4, (mean_excess h).eventually
    (gt_mem_nhds (show (1:ℝ) < 1 + log 2 by linarith)), (mean_excess h).eventually
    (gt_mem_nhds (show (1:ℝ) < 2 by norm_num)),eventually_gt_atTop 1] with n hi hm' hm hn
  intro r c hr hc
  obtain ⟨i,hi⟩ := hi
  have hc' := hi.trans_le (hc i)
  have hn' : (0:ℝ) < n := Nat.cast_pos.mpr (by omega)
  have hs := (div_lt_iff₀ hn').mp hm
  rw [Fin.sum_univ_eq_sum_range (fun i ↦ log r - r*(c - excess E n i)),logLik]
  unfold excess at hs hm' ⊢
  simp only [log_one,one_mul,zero_sub,Finset.sum_neg_distrib,
    Finset.sum_sub_distrib, Finset.sum_const, Finset.card_range,nsmul_eq_mul,← Finset.mul_sum]
  have hl := log_le_sub_one_of_pos (show 0 < 2*r by positivity)
  rw [log_mul (by norm_num) hr.ne'] at hl
  have := mul_le_mul_of_nonneg_left hl hn'.le
  linarith only [this,mul_lt_mul_of_pos_left hs hr,
    mul_lt_mul_of_pos_left (mul_lt_mul_of_pos_left hc' hn') hr,(div_lt_iff₀ hn').mp hm']

end
end Asymptotics.GB2Edge
end
