module

public import Asymptotics.Threshold.Contact
public import Asymptotics.Families.NSBetaEdge
public import UnivariateML.Family.Endpoint2NonstandardBeta
import all Asymptotics.Threshold.Extreme

set_option linter.style.header false

/-!
# The inclusive one-endpoint beta MLE at unit moving shape

At either end, fixing the moving-side shape to one makes the likelihood
maximal at contact. On the original scale the estimate is the corresponding
sample extreme. Its inward error divided by the population width and
multiplied by the sample size has an exponential limit.

## Deviations

The maximizer uses the inclusive likelihood at the free endpoint. The strict
support density has zero product there. The sample stays strictly inside
the held endpoint almost surely, even for opposite shapes below one.
-/

@[expose] public section

open Set Filter MeasureTheory ProbabilityTheory
open UnivariateML.Endpoint2NonstandardBeta renaming widthLogLik → heldWidthLogLik
open UnivariateML.NonstandardBeta (logLik)

namespace Asymptotics.NSBetaEdge

variable {n : ℕ}

private theorem contact_width_strict (hn : 0 < n) {b : ℝ} (hb : 0 < b)
    {d : Fin n → ℝ} (hd : ∀ i, 0 < d i) {Z : ℝ}
    (hle : ∀ i, d i ≤ Z) (he : ∃ i, d i = Z) {w : ℝ} (hw : Z < w) :
    heldWidthLogLik d 1 b w < heldWidthLogLik d 1 b Z := by
  have hZ := (hd ⟨0, hn⟩).trans_le (hle _)
  have H := UnivariateML.Endpoint2NonstandardBeta.fixed_shapes_fit hn hZ
    ⟨fun i ↦ (hd i).le, Or.inr hd⟩ hle he
    (le_refl 1) hb
  simp only [ite_true] at H
  have hm : IsMaxOn (heldWidthLogLik d 1 b) (Ici Z) Z := H.2.1 trivial
  refine lt_of_le_of_ne (hm hw.le) ?_
  intro heq
  have hm' : IsMaxOn (heldWidthLogLik d 1 b) (Ici Z) w :=
    fun _ h ↦ (hm h).trans heq.ge
  exact hw.ne (H.1.unique ⟨le_rfl, hm⟩ ⟨hw.le, hm'⟩)

/-- The physical sample minimum strictly beats every other feasible lower
endpoint. The ordinary open-support product vanishes at this estimate. -/
theorem lower_contact_unique (hn : 0 < n) {b U : ℝ} (hb : 0 < b)
    (x : Fin n → ℝ) (hx : ∀ i, x i < U) :
    let m := UnivariateML.Endpoint.sampleMin hn x
    (∀ i, m ≤ x i) ∧
    (∀ t, (∀ i, t ≤ x i) → t ≠ m → logLik x t U (1, b) < logLik x m U (1, b)) ∧
    (∏ i, leftDensity 1 b U (x i) m) = 0 := by
  intro m
  have hmin (i : Fin n) : m ≤ x i :=
    Finset.min'_le _ _ (Finset.mem_image.mpr ⟨i, Finset.mem_univ _, rfl⟩)
  have hm : ∃ i, x i = m :=
    (Finset.mem_image.mp (Finset.min'_mem _ _)).imp fun _ h ↦ h.2
  obtain ⟨j, hj⟩ := hm
  refine ⟨hmin, ?_, by rw [← hj]; exact likelihood_at_lower_contact_zero _ _ _ _ _⟩
  intro t ht hne
  have eq (v : ℝ) : logLik x v U (1, b) =
      heldWidthLogLik (fun i ↦ U - x i) 1 b (U - v) := by
    simp [heldWidthLogLik, logLik, NSBetaOneEdge.logBeta_swap zero_lt_one hb]
  rw [eq t, eq m]
  exact contact_width_strict hn hb (fun i ↦ sub_pos.mpr (hx i))
    (fun i ↦ sub_le_sub_left (hmin i) _) ⟨j, by rw [hj]⟩
    (sub_lt_sub_left (lt_of_le_of_ne ((ht j).trans_eq hj) hne) _)

/-- The physical sample maximum strictly beats every other feasible upper
endpoint. The reflected open-support product vanishes at this estimate. -/
theorem upper_contact_unique (hn : 0 < n) {a L : ℝ} (ha : 0 < a)
    (x : Fin n → ℝ) (hx : ∀ i, L < x i) :
    let M := UnivariateML.Endpoint.sampleMax hn x
    (∀ i, x i ≤ M) ∧
    (∀ t, (∀ i, x i ≤ t) → t ≠ M → logLik x L t (a, 1) < logLik x L M (a, 1)) ∧
    (∏ i, leftDensity 1 a (-L) (-x i) (-M)) = 0 := by
  intro M
  have hmax (i : Fin n) : x i ≤ M :=
    Finset.le_max' _ _ (Finset.mem_image.mpr ⟨i, Finset.mem_univ _, rfl⟩)
  have hm : ∃ i, x i = M :=
    (Finset.mem_image.mp (Finset.max'_mem _ _)).imp fun _ h ↦ h.2
  obtain ⟨j, hj⟩ := hm
  refine ⟨hmax, ?_, by rw [← hj]; exact likelihood_at_upper_contact_zero _ _ _ _ _⟩
  intro t ht hne
  have eq (v : ℝ) : logLik x L v (a, 1) =
      heldWidthLogLik (fun i ↦ x i - L) 1 a (v - L) := by
    simp [heldWidthLogLik, logLik]
  rw [eq t, eq M]
  exact contact_width_strict hn ha (fun i ↦ sub_pos.mpr (hx i))
    (fun i ↦ sub_le_sub_right (hmax i) _) ⟨j, by rw [hj]⟩
    (sub_lt_sub_right (lt_of_le_of_ne (hj.ge.trans (ht j)) hne.symm) _)

private theorem unit_extreme_law {b : ℝ} (hb : 0 < b) :
    Threshold.weibullExtremeLaw (coefficient 1 b / 1) 1 = expMeasure b := by
  have hc : coefficient 1 b = b := by
    unfold coefficient beta
    rw [Real.Gamma_one, one_mul, add_comm, Real.Gamma_add_one hb.ne', inv_div]
    exact mul_div_cancel_right₀ _ (Real.Gamma_pos_of_pos hb).ne'
  rw [hc, div_one, Threshold.weibull_one hb]

local notation "W" => EuclideanSpace ℝ (Fin 4)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {z : W}

/-- With the upper endpoint and both shapes held, the inclusive lower MLE
is the sample minimum and its normalized inward error has rate `z 3`. -/
theorem lower_contact_fit (hz : z 0 < z 1 ∧ 0 < z 2 ∧ 0 < z 3) (ha : z 2 = 1)
    (sample : IIDSample P (NSBetaJoint.physicalLaw z)) :
    let := isProbabilityMeasure_expMeasure hz.2.2
    (∀ᵐ w ∂P, ∀ n : ℕ, 0 < n →
      let x := fun i : Fin n ↦ sample.obs i w
      let m := Threshold.sampleMin sample n w
      (∀ i, m ≤ x i ∧ x i < z 1) ∧
      (∀ t, (∀ i, t ≤ x i) → t ≠ m →
        logLik x t (z 1) (z 2, z 3) < logLik x m (z 1) (z 2, z 3)) ∧
      (∏ i, leftDensity (z 2) (z 3) (z 1) (x i) m) = 0) ∧
    TendstoInDistribution (fun (n : ℕ) w ↦ (n : ℝ) *
      ((Threshold.sampleMin sample n w - z 0) / (z 1 - z 0))) atTop id
        (fun _ ↦ P) (expMeasure (z 3)) := by
  constructor
  · filter_upwards [sample_lt_one (lowerSample hz sample)] with w hw
    intro n hn x m
    have hx (i : Fin n) : x i < z 1 := by
      have hi := hw i
      rw [lowerSample_obs, div_lt_one (sub_pos.mpr hz.1)] at hi
      exact (sub_lt_sub_iff_right _).mp hi
    have H := lower_contact_unique hn hz.2.2 x hx
    unfold m
    rw [Threshold.sampleMin_eq_fin _ hn, ha]
    exact ⟨fun i ↦ ⟨H.1 i, hx i⟩, H.2⟩
  · simpa only [ha, inv_one, Real.rpow_one, unit_extreme_law hz.2.2] using
      lower_minimum_limit hz sample

/-- With the lower endpoint and both shapes held, the inclusive upper MLE
is the sample maximum and its normalized inward error has rate `z 2`. -/
theorem upper_contact_fit (hz : z 0 < z 1 ∧ 0 < z 2 ∧ 0 < z 3) (hb : z 3 = 1)
    (sample : IIDSample P (NSBetaJoint.physicalLaw z)) :
    let := isProbabilityMeasure_expMeasure hz.2.1
    (∀ᵐ w ∂P, ∀ n : ℕ, 0 < n →
      let x := fun i : Fin n ↦ sample.obs i w
      let M := Threshold.sampleMax sample n w
      (∀ i, z 0 < x i ∧ x i ≤ M) ∧
      (∀ t, (∀ i, x i ≤ t) → t ≠ M →
        logLik x (z 0) t (z 2, z 3) < logLik x (z 0) M (z 2, z 3)) ∧
      (∏ i, leftDensity (z 3) (z 2) (-z 0) (-x i) (-M)) = 0) ∧
    TendstoInDistribution (fun (n : ℕ) w ↦ (n : ℝ) *
      ((z 1 - Threshold.sampleMax sample n w) / (z 1 - z 0))) atTop id
        (fun _ ↦ P) (expMeasure (z 2)) := by
  constructor
  · filter_upwards [sample_lt_one (upperSample hz sample)] with w hw
    intro n hn x M
    have hx (i : Fin n) : z 0 < x i := by
      have hi := hw i
      rw [upperSample_obs, div_lt_one (sub_pos.mpr hz.1)] at hi
      exact (sub_lt_sub_iff_left _).mp hi
    have H := upper_contact_unique hn hz.2.1 x hx
    unfold M
    rw [Threshold.sampleMax_eq_fin _ hn, hb]
    exact ⟨fun i ↦ ⟨hx i, H.1 i⟩, H.2⟩
  · simpa only [hb, inv_one, Real.rpow_one, unit_extreme_law hz.2.1] using
      upper_minimum_limit hz sample

end Asymptotics.NSBetaEdge

end
