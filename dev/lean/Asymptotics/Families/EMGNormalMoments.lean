module

public import Asymptotics.Face.StudentT
public import Asymptotics.Basic.Limit
import all Asymptotics.Face.StudentT

set_option linter.style.header false

/-! # Simultaneous raw moment control at a normal truth

Every fixed finite list of empirical powers has root-n errors bounded
in probability. A polynomial envelope can be controlled at the same
time. For the exponential convolution we use powers through six and
the thirteenth-order envelope of the uniform log expansion.

## Deviations

The observations are standardized using the true normal mean and SD.
No likelihood localization or estimator assumption enters these bounds.
-/

@[expose] public section

open Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal NNReal

namespace Asymptotics.EMGNormalMoments
open Face.StudentT (gaussian_power_integrable gaussian_moment normalMgfFactor)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "N" => gaussianReal 0 1

private theorem raw_tight (s : IIDSample P N) {f : ℝ → ℝ}
    (hf : Measurable f) (h₂ : MemLp f 2 N) :
    BoundedInProbability P (fun (n : ℕ) ω ↦ (sqrt (n:ℝ))⁻¹ *
      ((∑ i : Fin n, f (s.obs i ω)) - (n:ℝ) * (∫ x, f x ∂N))) := by
  let X := fun i ω ↦ f (s.obs i ω)
  let Q := gaussianReal 0 Var[X 0; P].toNNReal
  have hg : HasLaw (id : ℝ → ℝ) Q Q := ⟨measurable_id.aemeasurable,by simp⟩
  have hc := tendstoInDistribution_inv_sqrt_mul_sum_sub hg ((s.law 0).memLp_comp h₂)
    (s.independent.comp (fun _ ↦ f) (fun _ ↦ hf))
    (fun i ↦ (s.identDistrib i 0).comp hf)
  have he : (∫ ω, X 0 ω ∂P) = ∫ x, f x ∂N := (s.law 0).integral_comp h₂.aestronglyMeasurable
  rw [he] at hc
  apply boundedInProbability_of_limit (Q := Q) (Z := id)
  refine hc.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp [X, ← Fin.sum_univ_eq_sum_range]

omit [IsProbabilityMeasure P] in
private theorem simultaneous (X : ℕ → ℕ → Ω → ℝ) (h : ∀ i, BoundedInProbability P (X i))
    (k : ℕ) {η : ℝ≥0∞} (hη : 0 < η) :
    ∃ R > (0 : ℝ), ∀ᶠ n in atTop, P {ω | ¬∀ i ≤ k, |X i n ω| ≤ R} < η := by
  induction k generalizing η with
  | zero =>
    obtain ⟨R, hR, ht⟩ := h 0 _ hη
    refine ⟨R + 1, by positivity, ?_⟩
    filter_upwards [ht] with n hn
    refine (measure_mono ?_).trans_lt hn
    intro w hw
    change R < ‖X 0 n w‖
    rw [Real.norm_eq_abs]
    exact lt_of_not_ge fun hu ↦ hw fun i hi ↦ by
      rw [Nat.eq_zero_of_le_zero hi]
      exact hu.trans (le_add_of_nonneg_right zero_le_one)
  | succ k ih =>
    have hp : 0 < η / 2 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
    obtain ⟨A, hA, ha⟩ := ih hp
    obtain ⟨B, hB, hb⟩ := h (k+1) _ hp
    refine ⟨A + B, by positivity, ?_⟩
    filter_upwards [ha, hb] with n hn hm
    have ht := ENNReal.add_lt_add hn hm
    rw [ENNReal.add_halves] at ht
    refine ((measure_mono ?_).trans (measure_union_le _ _)).trans_lt ht
    intro w hw
    by_cases hu : ∀ i ≤ k, |X i n w| ≤ A
    · right
      change B < ‖X (k+1) n w‖
      rw [Real.norm_eq_abs]
      refine lt_of_not_ge fun hv ↦ hw fun i hi ↦ ?_
      rcases hi.eq_or_lt with rfl | hi
      · exact hv.trans (le_add_of_nonneg_left hA.le)
      · exact (hu i (Nat.le_of_lt_succ hi)).trans (le_add_of_nonneg_right hB)
    · exact Or.inl hu

private noncomputable def test (d k : ℕ) (x : ℝ) : ℝ :=
  if k = 0 then (1 + |x|)^d else x^k

private theorem test_lp (d k : ℕ) : MemLp (test d k) 2 N := by
  apply (memLp_two_iff_integrable_sq (by unfold test; split <;> fun_prop)).mpr
  by_cases hk : k = 0
  · have hz : MemLp (id : ℝ → ℝ) ((d*2:ℕ):ℝ≥0∞) N := by
      simpa using (memLp_id_gaussianReal ((d*2:ℕ):ℝ≥0) (μ:=0) (v:=1))
    have hh := (memLp_const (1:ℝ)).add hz.abs
    refine hh.integrable_norm_pow'.congr (ae_of_all _ fun z ↦ ?_)
    change ‖1+|z|‖^(d*2) = _
    rw [Real.norm_eq_abs, abs_of_nonneg (by positivity), pow_mul]
    simp [test, hk]
  · simpa only [test, ite_eq_right hk, pow_mul] using gaussian_power_integrable (k*2)

/-- The envelope bound is independent of the tail probability and of
the number of empirical moments retained. -/
noncomputable def envelope (d : ℕ) := |∫ x, (1+|x|)^d ∂N| + 1

theorem envelope_pos (d : ℕ) : 0 < envelope d := by unfold envelope; positivity

def Controls {n : ℕ} (x : Fin n → ℝ) (d k : ℕ) (r : ℝ) : Prop :=
  (∑ i, (1+|x i|)^d) / (n:ℝ) ≤ envelope d ∧
  ∀ i ∈ Set.Icc 1 k, |(∑ j, (x j)^i) / (n:ℝ) - (∫ y, y^i ∂N)| ≤ r

theorem controls (s : IIDSample P N) (d k : ℕ) {η : ℝ≥0∞} (hη : 0 < η) :
    ∃ R > (0:ℝ), ∀ᶠ n in atTop,
      P {ω | ¬ Controls (fun i : Fin n ↦ s.obs i ω) d k (R / sqrt n)} < η := by
  obtain ⟨R, hR, ht⟩ := simultaneous _
    (fun i ↦ raw_tight s (f := test d i) (by unfold test; split <;> fun_prop) (test_lp d i)) k hη
  refine ⟨R, hR, ?_⟩
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [ht, hs.eventually (eventually_ge_atTop R)] with n hn hnr
  refine (measure_mono ?_).trans_lt hn
  intro w hw hu
  apply hw
  have h : 0 < sqrt (n:ℝ) := hR.trans_le hnr
  have hb (i : ℕ) (hi : i ≤ k) :
      |(∑ j : Fin n, test d i (s.obs j w)) / (n:ℝ) - (∫ y, test d i y ∂N)| ≤ R / sqrt n := by
    rw [le_div_iff₀ h, ← abs_of_pos h, ← abs_mul]
    refine le_trans (le_of_eq (congrArg abs ?_)) (hu i hi)
    have hn' : (0:ℝ) < n := sqrt_pos.mp h
    field_simp
    nlinarith only [congrArg (fun a ↦ a * (∑ j : Fin n, test d i (s.obs j w)))
      (sq_sqrt hn'.le), congrArg (fun a ↦ a * (n:ℝ) * (∫ y, test d i y ∂N)) (sq_sqrt hn'.le)]
  constructor
  · have ha := (abs_le.mp (hb 0 (Nat.zero_le k))).2.trans ((div_le_one h).mpr hnr)
    simp [test] at ha
    unfold envelope
    linarith [le_abs_self (∫ x, (1+|x|)^d ∂N)]
  · intro i hi
    simpa only [test, ite_eq_right (Nat.ne_of_gt hi.1)] using hb i hi.2

/-- Read the common moment event in the variables of the exponential
convolution expansion. -/
theorem Controls.emg {n : ℕ} {x : Fin n → ℝ} {r : ℝ} (h : Controls x 13 6 r) :
    |(∑ i, x i) / (n:ℝ)| ≤ r ∧
    |(∑ i, (x i)^2) / (n:ℝ) - 1| ≤ r ∧
    |(∑ i, (x i)^3) / (n:ℝ)| ≤ r ∧
    |(∑ i, (x i)^4) / (n:ℝ) - 3| ≤ r ∧
    |(∑ i, (x i)^5) / (n:ℝ)| ≤ r ∧
    |(∑ i, (x i)^6) / (n:ℝ) - 15| ≤ r ∧
    (∑ i, (1+|x i|)^13) / (n:ℝ) ≤ envelope 13 := by
  have h1 := h.2 1 (by decide)
  have h2 := h.2 2 (by decide)
  have h3 := h.2 3 (by decide)
  have h4 := h.2 4 (by decide)
  have h5 := h.2 5 (by decide)
  have h6 := h.2 6 (by decide)
  simp only [gaussian_moment] at h1 h2 h3 h4 h5 h6
  norm_num [normalMgfFactor] at h1 h2 h3 h4 h5 h6
  exact ⟨h1, h2, h3, h4, h5, h6, h.1⟩

/-- The eighth-order Bhattacharjee expansion uses the same event. -/
theorem Controls.bhatt {n : ℕ} {x : Fin n → ℝ} {r : ℝ} (h : Controls x 13 8 r) :
    |(∑ i, x i) / (n:ℝ)| ≤ r ∧
    |(∑ i, (x i)^2) / (n:ℝ) - 1| ≤ r ∧
    |(∑ i, (x i)^3) / (n:ℝ)| ≤ r ∧
    |(∑ i, (x i)^4) / (n:ℝ) - 3| ≤ r ∧
    |(∑ i, (x i)^6) / (n:ℝ) - 15| ≤ r ∧
    |(∑ i, (x i)^8) / (n:ℝ) - 105| ≤ r ∧
    (∑ i, (1+|x i|)^13) / (n:ℝ) ≤ envelope 13 := by
  have hu : Controls x 13 6 r :=
    ⟨h.1, fun i hi ↦ h.2 i ⟨hi.1, hi.2.trans (by decide : 6 ≤ (8:ℕ))⟩⟩
  obtain ⟨h1,h2,h3,h4,_,h6,hM⟩ := hu.emg
  have h8 := h.2 8 (by decide)
  rw [Face.StudentT.gaussian_even_moments.2.2.2] at h8
  exact ⟨h1,h2,h3,h4,h6,h8,hM⟩

end Asymptotics.EMGNormalMoments
