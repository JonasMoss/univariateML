module

public import Asymptotics.Families.EdgeCompact
public import Asymptotics.Families.EdgePhysicalIdent
public import Asymptotics.Families.EdgeMixEnvelope
public import Asymptotics.Families.EdgeSampleCount
import Asymptotics.Confine.Basic

set_option linter.style.header false

/-! # Uniform separation of held-shape physical trials on compact sets

The half mixture with truth has a finite log ratio even on a hard face.
The arithmetic-geometric mean inequality bounds the admissible log gain
by twice this log ratio. A finite cover of a compact set away from truth
then gives a positive separation margin per observation.

## Deviations

Both individual widths may vanish separately in the comparison set.
The total width stays positive. The fitted broad width is positive and a
trial with zero thin width must satisfy the sample admissibility condition.
-/

public section

open Set Filter Topology MeasureTheory Real

namespace Asymptotics.ThinEdge

variable {L φ : ℝ → ℝ} {c : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

local notation "Θ" => ℝ × ℝ × ℝ

private noncomputable def comparison (L φ : ℝ → ℝ) (c x : ℝ) (z : Θ) :=
  if 0 < x then mixLog (fun y ↦ physicalDensity φ c y z.1 z.2.1 z.2.2) L c x else 0

private theorem comparison_truth (h : RadialLoss L φ c) (x : ℝ) :
    comparison L φ c x (0, 0, 1) = 0 := by
  by_cases hx : 0 < x
  · have hd : 0 < halfDensity L c x := mul_pos h.peak (exp_pos _)
    simp only [comparison, ite_eq_left hx, mixLog, h.physical_truth hx.le, div_self hd.ne']
    norm_num
  · exact ite_eq_right hx

private theorem log_mix_bound (y : ℝ) : y ≤ 2 * log ((1 + exp y) / 2) := by
  have h := log_le_log (exp_pos y)
    (show exp y ≤ ((1 + exp y) / 2)^2 by nlinarith [sq_nonneg (1 - exp y)])
  simpa only [log_exp, log_pow, Nat.cast_ofNat] using h

private theorem comparison_bound (h : RadialLoss L φ c) {x d a b : ℝ}
    (hx : 0 < x) (hb : 0 < b) (had : a = 0 → d ≤ x) :
    physicalLog φ x d a b + φ x ≤ 2 * comparison L φ c x (d, a, b) := by
  have hpos : ¬ ((a = 0 ∧ x < d) ∨ (b = 0 ∧ d < x)) :=
    not_or.mpr ⟨fun e ↦ e.2.not_ge (had e.1), fun e ↦ hb.ne' e.1⟩
  simp only [comparison, ite_eq_left hx, mixLog, physicalDensity, ite_eq_right hpos, h.density,
    mul_div_mul_left _ _ h.peak.ne', ← exp_sub, sub_neg_eq_add]
  exact log_mix_bound _

private theorem sample_comparison (h : RadialLoss L φ c) (s : IIDSample P (halfLaw L c))
    {n : ℕ} (hn : 0 < n) {ω : Ω} (hx : ∀ i, 0 < s.obs i ω)
    {D A r δ : ℝ} (had : Admissible (depths s c n ω) D A)
    (hg : δ < meanGap s (comparison L φ c) (0, 0, 1) n ω
      (D / (n * c), A / n, exp (r / sqrt n))) :
    heldGain L φ c (fun i : Fin n ↦ s.obs i ω) D A r < -(n : ℝ) * (2 * δ) := by
  have hc := h.peak
  have hn' : 0 < (n : ℝ) := by positivity
  let z : Θ := (D / (n * c), A / n, exp (r / sqrt n))
  have hi (i : Fin n) :
      physicalLog φ (s.obs i ω) z.1 z.2.1 z.2.2 + φ (s.obs i ω) ≤
        2 * comparison L φ c (s.obs i ω) z := by
    apply comparison_bound h (hx i) (exp_pos _)
    intro hz
    have ha := (div_eq_zero_iff.mp hz).resolve_right hn'.ne'
    exact (div_le_iff₀ (by positivity : 0 < (n : ℝ) * c)).mpr
      ((had.2 ha i).trans_eq (by unfold depths; ring))
  rw [h.heldGain_eq hn _ _ had.1]
  refine lt_of_le_of_lt (Finset.sum_le_sum (fun i _ ↦ hi i)) ?_
  rw [← Finset.mul_sum, Fin.sum_univ_eq_sum_range (fun i ↦ comparison L φ c (s.obs i ω) z)]
  change δ < meanGap s (comparison L φ c) (0, 0, 1) n ω z at hg
  simp only [meanGap, empiricalMean, comparison_truth h, Finset.sum_const_zero, mul_zero,
    smul_eq_mul, zero_sub] at hg
  have hh := mul_lt_mul_of_pos_left hg hn'
  rw [mul_neg, mul_inv_cancel_left₀ hn'.ne'] at hh
  linarith only [hh]

variable [IsProbabilityMeasure P]

private theorem separation_of_envelopes (h : RadialLoss L φ c) (s : IIDSample P (halfLaw L c))
    {A : Set Θ} (hA : IsCompact A)
    (hsep : ∀ z ∈ A, ∃ (U : Set Θ) (g : ℝ → ℝ), IsOpen U ∧ z ∈ U ∧
      Measurable g ∧ Integrable g (halfLaw L c) ∧
      (∀ᵐ x ∂halfLaw L c, ∀ θ ∈ A ∩ U, comparison L φ c x θ ≤ g x) ∧
      (∫ x, g x ∂halfLaw L c) < 0) :
    ∃ δ > 0, Tendsto (fun n : ℕ ↦ P {ω | ¬ ∀ D A' r : ℝ,
      Admissible (depths s c n ω) D A' →
      (D / (n * c), A' / n, exp (r / sqrt n)) ∈ A →
      heldGain L φ c (fun i : Fin n ↦ s.obs i ω) D A' r < -(n : ℝ) * δ}) atTop (𝓝 0) := by
  have ht : (fun x ↦ comparison L φ c x (0, 0, 1)) = fun _ ↦ 0 := funext (comparison_truth h)
  obtain ⟨δ, hδ, G, hG, hg⟩ := compact_excludes s (L := comparison L φ c) (truth := (0, 0, 1))
    hA (Subset.rfl) (by rw [ht]; exact measurable_const) (by rw [ht]; exact integrable_zero _ _ _)
    (by simpa only [comparison_truth h, integral_zero] using hsep)
  refine ⟨2 * δ, by positivity, tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    hG (Eventually.of_forall fun _ ↦ bot_le) ?_⟩
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  apply measure_mono_ae
  filter_upwards [sample_pos s] with ω hx hbad hw
  exact hbad fun _ _ _ had hz ↦ sample_comparison h s hn hx had (hg n ω hw _ hz)

/-- All admissible fits in a compact set away from the true physical parameter
lose a fixed positive amount per observation with probability tending to one. -/
theorem RadialLoss.compact_separation (h : RadialLoss L φ c) (s : IIDSample P (halfLaw L c))
    {A : Set Θ} (hA : IsCompact A)
    (hdom : ∀ z ∈ A, 0 ≤ z.2.1 ∧ 0 ≤ z.2.2 ∧ 0 < z.2.1 + z.2.2)
    (hne : (0, 0, 1) ∉ A) :
    ∃ δ > 0, Tendsto (fun n : ℕ ↦ P {ω | ¬ ∀ D A' r : ℝ,
      Admissible (depths s c n ω) D A' →
      (D / (n * c), A' / n, exp (r / sqrt n)) ∈ A →
      heldGain L φ c (fun i : Fin n ↦ s.obs i ω) D A' r < -(n : ℝ) * δ}) atTop (𝓝 0) := by
  apply separation_of_envelopes h s hA
  rintro ⟨d, a, b⟩ hz
  obtain ⟨ha, hb, hw⟩ := hdom _ hz
  obtain ⟨hi, hu⟩ := h.physical_integral (d := d) ha hb hw
  have hneg := h.strict_mix (fun x ↦ h.physical_nonneg x d a b) hi hu (by
    intro heq
    have he : (fun x ↦ physicalDensity φ c x d a b) =ᵐ[volume]
        fun x ↦ physicalDensity φ c x 0 0 1 := by
      filter_upwards [heq, volume.ae_ne (0 : ℝ)] with x hx hx0
      rw [hx]
      rcases hx0.lt_or_gt with hlt | hgt
      · simp [physicalDensity, hlt, hlt.not_gt]
      · rw [ite_eq_left hgt, h.physical_truth hgt.le]
    obtain ⟨rfl, rfl, rfl⟩ := h.physical_identifiable ha hb hw he
    exact hne hz)
  obtain ⟨U, g, ho, hzU, hm, hgi, hbnd, hg⟩ := h.mix_envelope ha hb hw hneg
  refine ⟨U, g, ho, hzU, hm, hgi, ?_, hg⟩
  filter_upwards [halfLaw_pos L c, hbnd] with x hx hxg z hz'
  obtain ⟨ha', hb', hw'⟩ := hdom z hz'.1
  rw [comparison, ite_eq_left hx]
  exact hxg z hz'.2 ha' hb' hw'

end Asymptotics.ThinEdge
