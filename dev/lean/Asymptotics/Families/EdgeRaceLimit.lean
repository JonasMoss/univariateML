module

public import Asymptotics.Families.EdgeRaceMarks
public import Asymptotics.Endpoint.ArrivalSums

set_option linter.style.header false

/-! # Pathwise convergence of compactly supported race marks

Each rescaled finite arrival dominates the matching limiting arrival
and converges to it. Once the limiting clock passes the support of the
mark, all later summands vanish simultaneously in every finite race.

## Deviations

The proof uses the canonical coupling by positive exponential spacings.
Only an upper cutoff on the support of the mark is needed.
-/

@[expose] public section

open Set Filter Topology MeasureTheory
namespace Asymptotics.ThinEdge

open Twopiece4ExponentialRace

private noncomputable def rescaled (c : ℝ) (w : ℕ → ℝ) (n i : ℕ) :=
  OrderedArrivals.coupled w n i / c

private theorem rescaled_eq (c : ℝ) (w : ℕ → ℝ) (n : ℕ) (i : Fin n) :
    (n : ℝ) * arrivals n c (fun j ↦ w j.val) i = rescaled c w n i.val := by
  rw [arrivals_sum,Finset.sum_fin_eq_sum_range,Finset.mul_sum,rescaled,OrderedArrivals.coupled,
    Finset.sum_div]
  symm
  rw [← Finset.sum_subset (Finset.range_subset_range.mpr i.isLt)]
  · apply Finset.sum_congr rfl
    intro j hj
    have hjn : j < n := (Finset.mem_range.mp hj).trans_le i.isLt
    rw [dite_eq_left hjn,ite_eq_left (show (⟨j,hjn⟩ : Fin n) ≤ i from
      Nat.le_of_lt_succ (Finset.mem_range.mp hj))]
    simp only [div_eq_mul_inv,mul_inv]
    ring
  · intro j hj hj'
    have hjn := Finset.mem_range.mp hj
    have hji : ¬ (⟨j,hjn⟩ : Fin n) ≤ i := fun h ↦ hj' (Finset.mem_range.mpr (Nat.lt_succ_of_le h))
    rw [dite_eq_left hjn,ite_eq_right hji,mul_zero]

private theorem rescaled_lower {c : ℝ} (hc : 0 < c) {w : ℕ → ℝ} (hw : ∀ i, 0 < w i)
    {n i : ℕ} (hi : i < n) : clock w i / c ≤ rescaled c w n i :=
  div_le_div_of_nonneg_right (OrderedArrivals.times_le_coupled hw hi) hc.le

private theorem rescaled_limit (c : ℝ) (w : ℕ → ℝ) (i : ℕ) :
    Tendsto (fun n ↦ rescaled c w n i) atTop (𝓝 (clock w i / c)) :=
  (OrderedArrivals.coupled_tendsto w i).div_const c

variable {T : Type*} [MetricSpace T] [CompactSpace T]
  {c R : ℝ} {g : ℝ → C(T, ℝ)}

theorem raceMarks_limit (hc : 0 < c) (hg : Continuous g) (hz : ∀ x, R < x → g x = 0) :
    ∀ᵐ w ∂spacingLaw, Tendsto (fun n ↦ raceMarks c g n w) atTop (𝓝 (clockMarks c g w)) := by
  filter_upwards [spacings_pos,clock_rate] with w hw hr
  obtain ⟨N,hN⟩ := eventually_atTop.mp (hr.diverges.eventually (eventually_gt_atTop (R * c)))
  have ht (i : ℕ) (hi : N ≤ i) : R < clock w i / c := (lt_div_iff₀ hc).mpr (hN i hi)
  rw [clockMarks,tsum_eq_sum (s := Finset.range N) (fun i hi ↦
    hz _ (ht i (le_of_not_gt (mt Finset.mem_range.mpr hi))))]
  have hlim : Tendsto (fun n ↦ ∑ i ∈ Finset.range N, g (rescaled c w n i))
      atTop (𝓝 (∑ i ∈ Finset.range N, g (clock w i / c))) :=
    tendsto_finsetSum _ fun i _ ↦ (hg.tendsto _).comp (rescaled_limit c w i)
  apply hlim.congr'
  filter_upwards [eventually_ge_atTop N] with n hn
  dsimp only [raceMarks]
  simp_rw [rescaled_eq,Fin.sum_univ_eq_sum_range (fun i ↦ g (rescaled c w n i))]
  apply Finset.sum_subset (Finset.range_subset_range.mpr hn)
  intro i hi hi'
  exact hz _ ((ht i (le_of_not_gt (mt Finset.mem_range.mpr hi'))).trans_le
    (rescaled_lower hc hw (Finset.mem_range.mp hi)))

end Asymptotics.ThinEdge
