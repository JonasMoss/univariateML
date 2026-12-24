module

public import Asymptotics.Families.FKMLJointGainSample
public import Asymptotics.Basic.RelativeArgmax
public import Asymptotics.Basic.Limit
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Approximation of the fixed-shape gain at fitted endpoints

Tightness confines both displacements to bounded scaled boxes. A score
comparison on these boxes uses the first-moment envelope and the centered
score moments. No separate clearance restriction on the fitted gaps is needed.

## Deviations
The trial endpoints come from the four-parameter fit, but the increment
evaluated here holds both shapes at their true values.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology Asymptotics.Face
open Asymptotics.Edge
open Asymptotics.Endpoint
namespace Asymptotics.FKMLFractional

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {t r h k K ε : ℝ} {n : ℕ} {w : Ω}

namespace Gain

private theorem in_window (ht : 1 / 2 < t) (hn : 1 ≤ (n : ℝ))
    (hl : 1 ≤ log (n : ℝ)) (hh : |(n : ℝ) ^ t * h| ≤ K) : |h| ≤ K * logWindow n := by
  have hn0 := zero_lt_one.trans_le hn
  have ht' := rpow_pos_of_pos hn0 t
  rw [abs_mul, abs_of_pos ht'] at hh
  have hK := (mul_nonneg ht'.le (abs_nonneg _)).trans hh
  have h1 : √(n:ℝ) ≤ (n:ℝ)^t := by
    rw [Real.sqrt_eq_rpow]
    exact rpow_le_rpow_of_exponent_le hn ht.le
  have h2 : 1 ≤ √(log (n:ℝ)) := by simpa using Real.sqrt_le_sqrt hl
  unfold logWindow
  rw [Real.sqrt_div (zero_le_one.trans hl),← mul_div_assoc,le_div_iff₀ (by positivity),mul_comm]
  exact ((mul_le_mul_of_nonneg_right h1 (abs_nonneg _)).trans hh).trans
    (le_mul_of_one_le_right hK h2)

theorem side_small (s : IIDSample P unitLaw) (y : IIDSample P (gapLaw t r))
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hp : ∀ j w, s.obs j w ∈ Ioo (0 : ℝ) 1)
    (hy : ∀ j w, y.obs j w = gap t r (s.obs j w))
    (hK : 0 < K) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, ∀ h k : ℝ,
      |(i.1:ℝ)^t * h| ≤ K → |(i.1:ℝ)^r * k| ≤ K →
      (∀ j < i.1, 0 < gap r t (1-s.obs j i.2) + k) →
      Accurate y i.1 i.2 ((i.1:ℝ)^t * h) 1 →
      |sideError s t r i.1 i.2 h k| < ε := by
  obtain ⟨A⟩ := control_exists ht hr
  obtain ⟨δ,hδ,hw⟩ := change_window ht.1 A.η_mem.1 hK A.C_pos
  have hb := (basePole_moment ht hr hδ).small s
  have hf := (true_remainder ht hr).small s
  have hrate : Tendsto (fun n : ℕ ↦ ((n : ℝ) ^ δ)⁻¹) atTop (𝓝 0) :=
    ((tendsto_rpow_atTop hδ).comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  have htend : Tendsto (fun i : ℕ × Ω ↦ i.1) (highProbability P) atTop :=
    fun _ ha ↦ highProbability_atTop P ha
  have hg : Tendsto (fun i ↦ empiricalMean s A.G i.1 i.2) (highProbability P)
      (𝓝 (∫ x, A.G x ∂unitLaw)) := by
    rw [Metric.tendsto_nhds]
    intro e he
    simpa only [Real.dist_eq] using s.empiricalMean_highProbability A.measurable A.integrable he
  have hlim := ((hf.abs.add hb.abs).add ((hrate.comp htend).mul (hg.const_add 1))).const_mul K
  simp only [abs_zero,zero_add,zero_mul,mul_zero] at hlim
  have hrad := logWindow_tendsto.const_mul K
  rw [mul_zero] at hrad
  filter_upwards [highProbability_atTop P hw,highProbability_atTop P (eventually_gt_atTop 0),
    highProbability_atTop P (hrad.eventually (gt_mem_nhds A.ε_pos)),
    highProbability_atTop P ((tendsto_log_atTop.comp tendsto_natCast_atTop_atTop).eventually
      (eventually_ge_atTop (1:ℝ))),hlim.eventually (gt_mem_nhds hε)] with i hi hn hbox hl he
  intro h k hh hk hsupport ha
  have hn' : 1 ≤ (i.1:ℝ) := by exact_mod_cast (show 1 ≤ i.1 from hn)
  have hD := max_le (in_window ht.1 hn' hl hh) (in_window hr.1 hn' hl hk)
  obtain ⟨ρ,hρ,hρ',h1,h2⟩ := hi
  have hu := side_bound s y ht hr (fun j ↦ hy j i.2) A hn (fun j _ ↦ hp j i.2)
    hsupport ha (hD.trans_lt hbox) hD ⟨hρ,hρ'⟩ h1 h2
  have hnG : 0 ≤ empiricalMean s A.G i.1 i.2 := mul_nonneg (by positivity)
    (Finset.sum_nonneg fun j _ ↦ A.nonneg _)
  exact (hu.trans (mul_le_mul_of_nonneg_right hh (by positivity))).trans_lt he

end Gain

omit [IsProbabilityMeasure P] in
private theorem support_of_accurate (s : IIDSample P unitLaw)
    (y : IIDSample P (gapLaw t r)) (hy : ∀ j w, y.obs j w = gap t r (s.obs j w))
    (hn : 0 < n) (ha : Accurate y n w ((n : ℝ) ^ t * h) 1) :
    ∀ j < n, 0 < gap t r (s.obs j w) + h := by
  have hn' : (0:ℝ) < n := by exact_mod_cast hn
  intro j hj
  have hh := ha.1 j hj
  simpa only [rate,hy,← mul_add,mul_pos_iff_of_pos_left (Real.rpow_pos_of_pos hn' t)] using hh

/-- Uniform comparison on a fixed scaled box, across every pair of
shifts with canonical scores of magnitude less than one. -/
theorem gainError_small (s : IIDSample P unitLaw) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ioo (1 / 2 : ℝ) 1) (hK : 0 < K) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, ∀ h k : ℝ,
      |(i.1:ℝ)^t * h| ≤ K → |(i.1:ℝ)^r * k| ≤ K →
      Accurate (leftGaps s t r) i.1 i.2 ((i.1:ℝ)^t * h) 1 →
      Accurate (rightGaps s t r) i.1 i.2 ((i.1:ℝ)^r * k) 1 →
      |gainError s t r i.1 i.2 h k| < ε := by
  have hp (j : ℕ) (w : Ω) : (orientedLeft s).obs j w ∈ Ioo (0:ℝ) 1 := inside_mem _
  have hp' (j : ℕ) (w : Ω) : (orientedRight s).obs j w ∈ Ioo (0:ℝ) 1 :=
    ⟨sub_pos.mpr (hp j w).2,sub_lt_self _ (hp j w).1⟩
  have hl := Gain.side_small (orientedLeft s) (leftGaps s t r) ht hr hp (fun _ _ ↦ rfl)
    hK (half_pos hε)
  have hr' := Gain.side_small (orientedRight s) (rightGaps s t r) hr ht hp' (fun _ _ ↦ rfl)
    hK (half_pos hε)
  filter_upwards [hl,hr',highProbability_atTop P (eventually_gt_atTop 0)] with i hL hR hn
  intro h k hh hk ha hb
  have hy := support_of_accurate (orientedLeft s) (leftGaps s t r) (fun _ _ ↦ rfl) hn ha
  have hz := support_of_accurate (orientedRight s) (rightGaps s t r) (fun _ _ ↦ rfl) hn hb
  have hy' : ∀ j < i.1, 0 < gap t r (1-(orientedRight s).obs j i.2) + h := by
    simpa only [orientedLeft,orientedRight,sub_sub_cancel] using hy
  have hz' : ∀ j < i.1, 0 < gap r t (1-(orientedLeft s).obs j i.2) + 0 := by
    intro j _
    rw [add_zero]
    exact Path.gap_pos' hr ht (hp' j i.2)
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  rw [gainError_eq s ht0 hr0 hn hy hz]
  have hh' := hL h 0 hh (by simpa using hK.le) hz' ha
  have hk' := hR k h hk hh hy' hb
  exact (abs_add_le _ _).trans_lt ((add_lt_add hh' hk').trans_eq (add_halves _))

/-- The fitted endpoint contribution, with shapes held at truth, is
asymptotically the sum of the two canonical gains at the fitted shifts. -/
theorem mle_gain_fixed (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    {S : Set Chart} (hS : RegularChart t r S)
    (Q : ℕ → Ω → Chart) (hm : ∀ n, AEMeasurable (Q n) P)
    (hmax : ∀ᶠ i in highProbability P, Q i.1 i.2 ∈ S ∧
      IsMaxOn (likelihood s t r i.1 i.2) S (Q i.1 i.2)) :
    Tendsto (fun i ↦ gainError s t r i.1 i.2 (Q i.1 i.2).1.1 (Q i.1 i.2).1.2)
      (highProbability P) (𝓝 0) := by
  let := poissonLaw_probability (1 / t)
  let := poissonLaw_probability (1 / r)
  let := (Measure.isProbabilityMeasure_map_iff
    (measurable_poissonRoot (1 / t)).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (poissonLaw (1 / t)))
  let := (Measure.isProbabilityMeasure_map_iff
    (measurable_poissonRoot (1 / r)).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (poissonLaw (1 / r)))
  have hlim := mle_endpoints s ht hr hS Q hm hmax
  have hbound : BoundedInProbability P (scaledReport t r Q) := boundedInProbability_of_limit hlim
  obtain ⟨hl,hr'⟩ := mle_localFits s ht hr hS Q hmax
  have ha := residual ht hr (orientedLeft s) (leftGaps s t r) (fun _ _ ↦ rfl) hl one_pos
  have hb := residual hr ht (orientedRight s) (rightGaps s t r) (fun _ _ ↦ rfl) hr' one_pos
  rw [Metric.tendsto_nhds]
  intro e he
  apply highProbability_of_bounded hbound
  intro R hR
  filter_upwards [ha,hb,gainError_small s ht hr hR he] with i h1 h2 h3
  intro h4
  rw [Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs,max_le_iff] at h4
  rw [Real.dist_eq,sub_zero]
  exact h3 _ _ h4.1 h4.2 h1 h2

end Asymptotics.FKMLFractional
