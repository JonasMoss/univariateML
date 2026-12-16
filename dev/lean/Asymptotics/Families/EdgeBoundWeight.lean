module

public import Asymptotics.Families.EdgeInteriorFit

set_option linter.style.header false

/-! # Empirical weight control for displaced residuals

The broad-side derivative weights remain bounded on average
simultaneously for all nonnegative residual vectors below an affine
function of the data. The strong law is applied only to one fixed
integrable envelope.

## Deviations

The affine bound has a fixed constant. This result concerns
probability under each fixed half law.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory

namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {L W : ℝ → ℝ} {v c : ℝ}

def WeightTight {ν : Measure ℝ} (s : IIDSample P ν) (W : ℝ → ℝ) : Prop :=
  ∀ K > (0 : ℝ), ∃ M > (0 : ℝ), Tendsto (fun n : ℕ ↦ P {ω | ¬ ∀ y : Fin n → ℝ,
    (∀ i, 0 ≤ y i ∧ y i ≤ K * (1 + s.obs i ω)) → (∑ i, W (y i)) / n ≤ M}) atTop (𝓝 0)

theorem weight_tight_of_growth (s : IIDSample P (halfLaw L c)) (hm : Measurable W)
    (hi : Integrable (fun x ↦ W (max x 0)) (halfLaw L c))
    (hg : ∀ K > (0 : ℝ), ∃ C : ℝ, ∀ x > 0, ∀ y ≥ 0, y ≤ K * (1 + x) → W y ≤ C * W x) :
    WeightTight s W := by
  intro K hK
  obtain ⟨C, hC⟩ := hg K hK
  let H := fun x ↦ C * W (max x 0)
  let m := ∫ x, H x ∂halfLaw L c
  let M := |m| + 1
  have hM : m < M := (le_abs_self m).trans_lt (lt_add_one _)
  have hm' : Measurable H := measurable_const.mul (hm.comp (measurable_id.max measurable_const))
  let G := fun n ↦ {ω | empiricalMean s H n ω ≤ M}
  have hG (n : ℕ) : NullMeasurableSet (G n) P := by
    apply nullMeasurableSet_le _ aemeasurable_const
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hm'.comp_aemeasurable
      (s.law i).aemeasurable).const_smul (n : ℝ)⁻¹
  have ht : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
    filter_upwards [s.empiricalMean_tendsto_ae hm' (hi.const_mul C)] with ω hω
    exact (hω.eventually (gt_mem_nhds hM)).mono fun _ hn ↦ le_of_lt hn
  refine ⟨M, by unfold M; positivity, tendsto_of_tendsto_of_tendsto_of_le_of_le
    tendsto_const_nhds (nullEvent_failure hG ht) (fun _ ↦ bot_le) ?_⟩
  intro n
  apply measure_mono_ae
  filter_upwards [sample_pos s] with ω hx hbad hgood
  apply hbad
  intro y hy
  refine le_trans ?_ (show empiricalMean s H n ω ≤ M from hgood)
  rw [empiricalMean, smul_eq_mul, ← Fin.sum_univ_eq_sum_range
    (fun i ↦ H (s.obs i ω)), ← div_eq_inv_mul]
  apply div_le_div_of_nonneg_right _ (Nat.cast_nonneg _)
  refine Finset.sum_le_sum fun i _ ↦ ?_
  unfold H
  rw [max_eq_left (hx i).le]
  exact hC _ (hx i) _ (hy i).1 (hy i).2

theorem power_weight_tight (hv : 1 ≤ v)
    (s : IIDSample P (halfLaw (power (powerScale v) v) (powerScale v))) :
    WeightTight s (fun x ↦ 1 + x ^ (3 * v)) := by
  have hv' := zero_lt_one.trans_le hv
  have h := power_regular hv'
  have hc := powerScale_pos hv'
  have hi := integrable_weight hc (power_family hv').cont (power_density hc v)
    h.meas h.lower h.weight
  refine weight_tight_of_growth s h.meas hi ?_
  intro K hK
  let p := 3 * v
  have hp : 0 ≤ p := by unfold p; positivity
  refine ⟨1 + (2 * K) ^ p, ?_⟩
  intro x hx y hy hxy
  have hx' : 0 ≤ x ^ p := by positivity
  have hK' : 0 ≤ (2 * K) ^ p := by positivity
  have hb : y ^ p ≤ (2 * K) ^ p * (1 + x ^ p) := by
    rcases le_total x 1 with h | h
    · exact (rpow_le_rpow hy (show y ≤ 2 * K by nlinarith) hp).trans
        (le_mul_of_one_le_right hK' (le_add_of_nonneg_right hx'))
    · refine (rpow_le_rpow hy (show y ≤ 2 * K * x by nlinarith) hp).trans ?_
      rw [mul_rpow (by positivity) hx.le]
      exact mul_le_mul_of_nonneg_left (le_add_of_nonneg_left zero_le_one) hK'
  change 1 + y ^ p ≤ (1 + (2 * K) ^ p) * (1 + x ^ p)
  rw [add_mul, one_mul]
  exact add_le_add (le_add_of_nonneg_right hx') hb

theorem student_weight_tight (hv : 2 ≤ v)
    (s : IIDSample P (halfLaw (student (studentScale v) v) (studentScale v))) :
    WeightTight s (fun x ↦ 1 + log (1 + x ^ 2)) := by
  have hv' := two_pos.trans_le hv
  have h := student_regular hv'
  have hc := studentScale_pos hv'
  have hi := integrable_weight hc (student_family hv').cont (student_density hc v)
    h.meas h.lower h.weight
  refine weight_tight_of_growth s h.meas hi ?_
  intro K hK
  refine ⟨1 + log (1 + 2 * K ^ 2), ?_⟩
  intro x hx y hy hxy
  have hsq : 1 + y ^ 2 ≤ (1 + 2 * K ^ 2) * (1 + x ^ 2) := by
    have h := mul_le_mul_of_nonneg_left
      (show (1 + x)^2 ≤ 2 * (1 + x^2) by nlinarith [sq_nonneg (1 - x)]) (sq_nonneg K)
    nlinarith only [h, pow_le_pow_left₀ hy hxy 2, sq_nonneg x]
  have hl := log_le_log (by positivity) hsq
  rw [log_mul (by positivity) (by positivity)] at hl
  have ht : 0 ≤ log (1 + 2 * K ^ 2) := log_nonneg (le_add_of_nonneg_right (by positivity))
  have hu : 0 ≤ log (1 + x ^ 2) := log_nonneg (le_add_of_nonneg_right (by positivity))
  linarith only [hl, mul_nonneg ht hu]

end Asymptotics.ThinEdge
