module

public import Asymptotics.Families.GB2EdgeExperiment
public import Asymptotics.Families.SupportEmpiricalIntervals
import all TauCeti.Probability.Process.EmpiricalMeasure

set_option linter.style.header false

/-! # A deterministic empirical bound on the exponential spacing coupling

The centered ranks form a triangular array. At rank i, track the fitted
exponential survival count plus the centered arrival mark minus the row
size. Its update is a convex combination of the previous error and a
quantity between two consecutive arrival errors. This controls even
the last ranks, where the spacing denominators are small.

## Deviations

The bound uses increasing arrival marks and the centered exponential
ranks. The convergence result assumes only the arrival strong law.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge
open TauCeti.Probability
noncomputable section

private theorem contract {m s a b X D : ℝ} (hm : 0 < m) (hs : 0 ≤ s)
    (ha : |a| ≤ D) (hb : |b| ≤ D) (he : b = a + s - 1) (hx : |X| ≤ D + 1) :
    |exp (-(s/m)) * X + s - (1-exp (-(s/m))) * (m+1-a)| ≤ D+1 := by
  let r := exp (-(s/m))
  have hr : 0 < r := exp_pos _
  have h1 : 0 ≤ 1-r := sub_nonneg.mpr (exp_le_one_iff.mpr (by
    exact neg_nonpos.mpr (div_nonneg hs hm.le)))
  have hl : m*(1-r) ≤ s := by
    have ht : -(s/m) + 1 ≤ r := add_one_le_exp _
    have ht' : 1-r ≤ s/m := by linarith
    rw [mul_comm]; exact (le_div_iff₀ hm).mp ht'
  have hu : r*s ≤ m*(1-r) := by
    have ht := mul_le_mul_of_nonneg_left (add_one_le_exp (s/m)) hr.le
    rw [show r * exp (s/m) = 1 by unfold r; rw [← exp_add,neg_add_cancel,exp_zero],
      mul_add,mul_one,← mul_div_assoc] at ht
    rw [mul_comm m]; exact (div_le_iff₀ hm).mp (by linarith)
  rw [abs_le] at ha hb hx ⊢
  change -(D+1) ≤ r*X + s - (1-r)*(m+1-a) ∧ _
  constructor
  · linarith only [hl, mul_le_mul_of_nonneg_left ha.1 h1,
      mul_le_mul_of_nonneg_left hx.1 hr.le]
  · change r*X + s - (1-r)*(m+1-a) ≤ D+1
    have ht : a+s-1 ≤ D+1 := by linarith
    linarith only [hu, mul_le_mul_of_nonneg_left ht h1,
      mul_le_mul_of_nonneg_left hx.2 hr.le]

variable {E : ℕ → ℝ} {n : ℕ} {D : ℝ}

def excess (E : ℕ → ℝ) (n i : ℕ) := depth E n i / n

private theorem excess_step (E : ℕ → ℝ) {i : ℕ} (hi : i + 1 < n) :
    excess E n (i+1) = excess E n i + (E (i+1) - E i) / ((n-(i+1):ℕ):ℝ) := by
  have hn : (n:ℝ) ≠ 0 := Nat.cast_ne_zero.mpr (by omega)
  unfold excess depth OrderedArrivals.coupled
  rw [Finset.sum_range_succ _ (i+1),spacing,add_sub_right_comm,add_div,
    mul_div_cancel_left₀ _ hn]

private theorem survival_bound (h : Arrival E)
    (hd : ∀ i < n, |E i - E 0 - i| ≤ D) (i : ℕ) (hi : i < n) :
    |n * exp (-excess E n i) + (E i - E 0) - n| ≤ D+1 := by
  induction i with
  | zero =>
    have hd' := hd 0 hi
    simp [excess,depth_zero] at hd' ⊢
    linarith
  | succ i ih =>
    have hm : (0:ℝ) < ((n-(i+1):ℕ):ℝ) := Nat.cast_pos.mpr (by omega)
    have ht := contract hm (sub_nonneg.mpr (h.strict (Nat.lt_succ_self i)).le)
      (hd i (by omega)) (hd (i+1) hi) (by push_cast; ring) (ih (by omega))
    rw [excess_step E hi,neg_add,exp_add]
    rw [Nat.cast_sub hi.le] at ht ⊢
    convert ht using 2
    push_cast
    ring

/-- Turn bounds at the ordered observations into a uniform CDF bound. -/
theorem ks_of_ranks [NeZero n] (y : ℕ → ℝ) (hy : MonotoneOn y (Iio n))
    (ν : Measure ℝ) (hD : 0 ≤ D)
    (hr : ∀ i < n, |(n : ℝ) * cdf ν (y i) - i| ≤ D) :
    kolmogorovSmirnovDist (empiricalMeasureOfFintype (fun i : Fin n ↦ y i)) ν ≤
      (D+1) / n := by
  classical
  have hn : 0 < (n:ℝ) := Nat.cast_pos.mpr (NeZero.pos _)
  rw [kolmogorovSmirnovDist_le_iff]
  intro t
  have hex : ∃ i : ℕ, n ≤ i ∨ t < y i := ⟨n,Or.inl le_rfl⟩
  let k := Nat.find hex
  have hk : k ≤ n := Nat.find_min' hex (Or.inl le_rfl)
  have hlo (i : ℕ) (hi : i < k) : y i ≤ t :=
    le_of_not_gt fun ht ↦ Nat.find_min hex hi (.inr ht)
  have hhi (hk' : k < n) : t < y k :=
    (Nat.find_spec hex).resolve_left (not_le.mpr hk')
  have he : cdf (empiricalMeasureOfFintype (fun i : Fin n ↦ y i)) t = k / (n:ℝ) := by
    rw [cdf_eq_real, ← integral_indicator_one measurableSet_Iic,
      integral_empiricalMeasureOfFintype
        (measurable_one.indicator measurableSet_Iic).stronglyMeasurable,
      Fintype.card_fin, Fin.sum_univ_eq_sum_range (fun i ↦ (Iic t).indicator (1:ℝ → ℝ) (y i)),
      ← Finset.sum_range_add_sum_Ico _ hk]
    have ha : (∑ i ∈ Finset.range k, (Iic t).indicator (1:ℝ → ℝ) (y i)) = k := by
      rw [Finset.sum_congr rfl (g := fun _ ↦ (1:ℝ)) (fun i hi ↦
        indicator_of_mem (mem_Iic.mpr (hlo i (Finset.mem_range.mp hi))) _)]
      simp
    have hb : (∑ i ∈ Finset.Ico k n, (Iic t).indicator (1:ℝ → ℝ) (y i)) = 0 := by
      apply Finset.sum_eq_zero
      intro i hi
      obtain ⟨hl,hu⟩ := Finset.mem_Ico.mp hi
      have hkn := hl.trans_lt hu
      exact indicator_of_notMem (not_le.mpr ((hhi hkn).trans_le (hy hkn hu hl))) _
    rw [ha,hb,add_zero,smul_eq_mul,div_eq_inv_mul]
  rw [he]
  rw [show (k:ℝ) / n - cdf ν t = (k - (n:ℝ) * cdf ν t) / n by field_simp,
    abs_div,abs_of_pos hn,div_le_div_iff_of_pos_right hn,abs_le]
  constructor
  · by_cases h : k < n
    · have ht := mul_le_mul_of_nonneg_left ((cdf ν).mono (hhi h).le) hn.le
      linarith only [ht, (abs_le.mp (hr k h)).2]
    · have he' : k = n := by omega
      rw [he']
      linarith [mul_le_mul_of_nonneg_left (cdf_le_one ν t) hn.le]
  · by_cases h : k = 0
    · rw [h, Nat.cast_zero]
      linarith [mul_nonneg hn.le (cdf_nonneg ν t)]
    · have ht := mul_le_mul_of_nonneg_left ((cdf ν).mono (hlo (k-1) (by omega))) hn.le
      have hl := (abs_le.mp (hr (k-1) (by omega))).1
      rw [Nat.cast_sub (by omega : 1 ≤ k), Nat.cast_one] at hl
      linarith only [ht,hl]

theorem ks_excess_le [NeZero n] (h : Arrival E) (hD : 0 ≤ D)
    (hd : ∀ i < n, |E i - E 0 - i| ≤ D) :
    kolmogorovSmirnovDist (empiricalMeasureOfFintype (fun i : Fin n ↦ excess E n i))
      (expMeasure 1) ≤ (2*D+1+1)/n := by
  have hm : MonotoneOn (excess E n) (Iio n) :=
    fun _ ha _ hb hab ↦ div_le_div_of_nonneg_right (depth_mono h.strict h.start n ha hb hab)
      (Nat.cast_nonneg n)
  apply ks_of_ranks _ hm _ (by positivity)
  intro i hi
  have hx : 0 ≤ excess E n i := by
    simpa [excess,depth_zero] using hm (NeZero.pos n) hi (Nat.zero_le i)
  rw [cdf_expMeasure_eq one_pos,ite_eq_left hx,one_mul]
  have hs := abs_le.mp (survival_bound h hd i hi)
  have ha := abs_le.mp (hd i hi)
  rw [abs_le]
  constructor <;> linarith

private theorem uniform_errors (h : Arrival E) {δ : ℝ} (hδ : 0 < δ) :
    ∀ᶠ n : ℕ in atTop, ∀ i < n, |E i - E 0 - i| ≤ δ * n := by
  have ht := h.growth.sub ((tendsto_const_nhds (x := E 0)).div_atTop
    (tendsto_natCast_atTop_atTop (R := ℝ)))
  rw [sub_zero] at ht
  obtain ⟨m,hm⟩ := eventually_atTop.1 ((Metric.tendsto_nhds.mp ht δ hδ).and
    (eventually_gt_atTop (0:ℕ)))
  obtain ⟨B,hB⟩ := ((Finset.range m).finite_toSet.image
    (fun i ↦ |E i - E 0 - i|)).bddAbove
  filter_upwards [(tendsto_natCast_atTop_atTop (R := ℝ)).eventually
    (eventually_ge_atTop (B/δ))] with n hn i hi
  by_cases him : i < m
  · exact (hB ⟨i,Finset.mem_range.mpr him,rfl⟩).trans ((div_le_iff₀' hδ).mp hn)
  obtain ⟨ht',hi'⟩ := hm i (le_of_not_gt him)
  have hip : (0:ℝ) < i := Nat.cast_pos.mpr hi'
  rw [Real.dist_eq,← sub_div,div_sub_one hip.ne',abs_div,abs_of_pos hip] at ht'
  exact ((div_lt_iff₀ hip).mp ht').le.trans
    (mul_le_mul_of_nonneg_left (Nat.cast_le.mpr hi.le) hδ.le)

/-- Glivenko–Cantelli along every centered spacing path with the arrival law. -/
theorem ks_excess {N : ℕ → ℕ} [∀ i, NeZero (N i)] (h : Arrival E)
    (hN : Tendsto N atTop atTop) :
    Tendsto (fun n ↦ kolmogorovSmirnovDist
      (empiricalMeasureOfFintype (fun i : Fin (N n) ↦ excess E (N n) i)) (expMeasure 1))
      atTop (𝓝 0) := by
  rw [Metric.tendsto_nhds]
  intro ε hε
  filter_upwards [hN.eventually (uniform_errors h (show 0 < ε/4 by positivity)),
    (tendsto_natCast_atTop_atTop.comp hN).eventually (eventually_gt_atTop (4/ε))]
    with n hn hn'
  have hp : (0:ℝ) < N n := Nat.cast_pos.mpr (NeZero.pos _)
  rw [Real.dist_eq,sub_zero,abs_of_nonneg (kolmogorovSmirnovDist_nonneg _ _)]
  apply lt_of_le_of_lt (ks_excess_le h (by positivity) hn)
  rw [div_lt_iff₀ hp]
  linarith only [(div_lt_iff₀ hε).mp (show 4/ε < (N n:ℝ) from hn')]

end
end Asymptotics.GB2Edge
end
