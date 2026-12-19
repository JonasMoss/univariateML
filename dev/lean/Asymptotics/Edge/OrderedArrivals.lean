module

public import Asymptotics.Basic.Model
public import PaperLib.Probability.Distributions.OrderStatistic.ExponentialSpacings
import Mathlib.Analysis.SpecialFunctions.Pow.Real

set_option linter.style.header false

/-!
# Ordered arrivals by a common exponential coupling

Couple every finite row of exponential order statistics with the same
infinite sequence of independent exponentials. After scaling by the sample
size the resulting sequence converges coordinatewise to the successive
arrival times. A change of coordinates can depend on the sample size.

## Deviations

Convergence of the sequence uses the product topology. This theorem does
not exchange a limit with a sum over growing ranks or include a bulk score.
The pathwise limit is on the spacing coupling. The original ordered sample
has the corresponding distributional limit.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.OrderedArrivals

noncomputable section

/-- Coordinate zero is the first arrival. -/
def times (x : ℕ → ℝ) (k : ℕ) := ∑ j ∈ Finset.range (k + 1), x j

/-- The spacing coupling, including the factor n, before padding. -/
def coupled (x : ℕ → ℝ) (n k : ℕ) :=
  ∑ j ∈ Finset.range (k + 1), (n : ℝ) * (x j / ((n - j : ℕ) : ℝ))

theorem coupled_tendsto (x : ℕ → ℝ) (k : ℕ) :
    Tendsto (fun n ↦ coupled x n k) atTop (𝓝 (times x k)) := by
  apply tendsto_finsetSum
  intro j _
  have h : Tendsto (fun n : ℕ ↦ ((n - j : ℕ) : ℝ)) atTop atTop :=
    tendsto_natCast_atTop_atTop.comp (tendsto_sub_atTop_nat j)
  have ht := (h.const_div_atTop (j : ℝ)).const_add 1
  simp only [add_zero] at ht
  apply (show Tendsto (fun n : ℕ ↦ (1 + (j : ℝ) / ((n - j : ℕ) : ℝ)) * x j)
      atTop (𝓝 (x j)) from by simpa only [one_mul] using ht.mul_const (x j)).congr'
  filter_upwards [eventually_gt_atTop j] with n hn
  have hn' : 0 < ((n - j : ℕ) : ℝ) := by exact_mod_cast Nat.sub_pos_of_lt hn
  field_simp
  rw [Nat.cast_sub hn.le]
  ring

theorem coupled_eq {n k : ℕ} (hk : k < n) (x : ℕ → ℝ) :
    coupled x n k = (n : ℝ) * expSpacingVector n (fun i ↦ x i) ⟨k,hk⟩ := by
  rw [expSpacingVector_apply, Finset.mul_sum]
  symm
  unfold coupled
  apply Finset.sum_bij (fun (j : Fin n) _ ↦ (j : ℕ))
  · intro j hj
    have h : j ≤ (⟨k,hk⟩ : Fin n) := Finset.mem_Iic.mp hj
    exact Finset.mem_range.mpr (Nat.lt_succ_of_le h)
  · exact fun _ _ _ _ h ↦ Fin.ext h
  · intro j hj
    have hj' := Nat.le_of_lt_succ (Finset.mem_range.mp hj)
    exact ⟨⟨j,lt_of_le_of_lt hj' hk⟩, Finset.mem_Iic.mpr hj', rfl⟩
  · exact fun _ _ ↦ rfl

/-- Pad beyond the sample size. Every fixed coordinate eventually uses a
genuine order statistic. -/
def pad (g : ℕ → ℝ → ℝ) (n : ℕ) (x : Fin n → ℝ) (k : ℕ) :=
  if hk : k < n then g n ((n : ℝ) * x ⟨k,hk⟩) else 0

theorem pad_measurable {g : ℕ → ℝ → ℝ} (hg : ∀ n, Measurable (g n)) (n) :
    Measurable (pad g n) := by
  apply Measurable.of_eval
  intro k
  by_cases h : k < n
  · simp only [pad,dite_eq_left h]
    exact (hg n).comp (measurable_const.mul (measurable_pi_apply _))
  · simp only [pad,dite_eq_right h]
    exact measurable_const

/-- Deterministic convergence on any path, with a sequential mapping
condition only at the actual arrival times. -/
theorem path_limit (x : ℕ → ℝ) {g : ℕ → ℝ → ℝ} {f : ℝ → ℝ}
    (ht : ∀ k (a : ℕ → ℝ), Tendsto a atTop (𝓝 (times x k)) →
      Tendsto (fun n ↦ g n (a n)) atTop (𝓝 (f (times x k)))) :
    Tendsto (fun n ↦ pad g n (expSpacingVector n (fun i ↦ x i))) atTop
      (𝓝 (fun k ↦ f (times x k))) := by
  rw [tendsto_pi_nhds]
  intro k
  refine (ht k _ (coupled_tendsto x k)).congr' ?_
  filter_upwards [eventually_gt_atTop k] with n hn
  rw [pad,dite_eq_left hn,coupled_eq hn]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {r : ℝ}

def ordered (s : IIDSample P (expMeasure r)) (n : ℕ) (ω : Ω) (k : Fin n) :=
  TauCeti.orderStatistic k (fun i ↦ s.obs i ω)

def arrivals (s : IIDSample P (expMeasure r)) (ω : Ω) := times (fun i ↦ s.obs i ω)

theorem scaled_limit (s : IIDSample P (expMeasure r))
    {g : ℕ → ℝ → ℝ} (hg : ∀ n, Measurable (g n)) {f : ℝ → ℝ} (hf : Measurable f)
    (ht : ∀ᵐ ω ∂P, ∀ k (a : ℕ → ℝ), Tendsto a atTop (𝓝 (arrivals s ω k)) →
      Tendsto (fun n ↦ g n (a n)) atTop (𝓝 (f (arrivals s ω k)))) :
    TendstoInDistribution (fun n ω ↦ pad g n (ordered s n ω)) atTop
      (fun ω k ↦ f (arrivals s ω k)) (fun _ ↦ P) P := by
  let Y (n : ℕ) (ω : Ω) := pad g n (expSpacingVector n (fun i ↦ s.obs i ω))
  have he (n : ℕ) : IdentDistrib (fun ω ↦ pad g n (ordered s n ω)) (Y n) P P :=
    (identDistrib_orderStatistic_expSpacingVector (E:=fun i : Fin n ↦ s.obs i)
      (s.independent.precomp Fin.val_injective) (fun i ↦ s.law i)).comp (pad_measurable hg n)
  have hm : AEMeasurable (fun ω k ↦ f (arrivals s ω k)) P := by
    apply AEMeasurable.of_eval
    intro k
    exact hf.comp_aemeasurable (Finset.aemeasurable_fun_sum (Finset.range (k + 1))
      fun i _ ↦ (s.law i).aemeasurable)
  have h := tendstoInDistribution_of_ae_tendsto (fun n ↦ (he n).aemeasurable_snd) hm
    (ht.mono fun ω hω ↦ path_limit (fun i ↦ s.obs i ω) hω)
  refine ⟨fun n ↦ (he n).aemeasurable_fst,hm,h.tendsto.congr' ?_⟩
  exact Eventually.of_forall fun n ↦ Subtype.ext (he n).map_eq.symm

/-- The entire sequence of scaled exponential order statistics converges
in law to successive partial sums of iid exponential waiting times. -/
theorem exponential_limit (s : IIDSample P (expMeasure r)) :
    TendstoInDistribution (fun n ω ↦ pad (fun _ ↦ id) n (ordered s n ω)) atTop
      (arrivals s) (fun _ ↦ P) P :=
  scaled_limit s (fun _ ↦ measurable_id) measurable_id (ae_of_all _ fun _ _ _ h ↦ h)

end
end Asymptotics.OrderedArrivals
end
