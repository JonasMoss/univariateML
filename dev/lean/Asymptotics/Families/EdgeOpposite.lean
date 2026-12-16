module

public import Asymptotics.Families.EdgeSampleWindow

set_option linter.style.header false

/-! # Excluding the opposite half from the closed fit

The log-scale chart covers positive broad widths. At a feasible trial
with zero broad width every observation lies on the thin side. Adding a
small broad width therefore changes only the normalizer. A competitive
opposite half would yield a competitive trial arbitrarily far down the
log-scale axis, contradicting physical consistency.

## Deviations

Exclusion holds with probability tending to one. It does not prevent an
opposite half from winning for a particular finite sample.
-/

@[expose] public section

open MeasureTheory Filter Topology Set Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
  {l φ : ℝ → ℝ} {c : ℝ}

def OppositeExcluded (s : IIDSample P ν) (φ : ℝ → ℝ) : Prop :=
  Tendsto (fun n : ℕ ↦ P {ω | ¬ ∀ d a : ℝ, 0 < a → (∀ i : Fin n, s.obs i ω ≤ d) →
    (∑ i : Fin n, (physicalLog φ (s.obs i ω) d a 0 + φ (s.obs i ω))) < 0}) atTop (𝓝 0)

private theorem add_width {a γ : ℝ} (ha : 0 < a) (hg : 0 < γ) :
    ∃ b : ℝ, 0 < b ∧ log b ≤ -1 ∧ log (a + b) ≤ log a + γ := by
  have hp := sub_pos.mpr (one_lt_exp_iff.mpr hg)
  let b := min (exp (-1)) (a * (exp γ - 1))
  have hb : 0 < b := lt_min (exp_pos _) (mul_pos ha hp)
  refine ⟨b, hb, (log_le_iff_le_exp hb).mpr (min_le_left ..), ?_⟩
  rw [log_le_iff_le_exp (by positivity), exp_add, exp_log ha]
  linarith [show b ≤ a * (exp γ - 1) from min_le_right ..]

theorem HeldConsistent.opposite {s : IIDSample P ν} (hs : HeldConsistent s l φ c)
    (h : RadialLoss l φ c) : OppositeExcluded s φ := by
  obtain ⟨γ, hγ, hc⟩ := hs 1 zero_lt_one
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le'
    tendsto_const_nhds hc (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop 0] with n hn
  have hn' : 0 < (n : ℝ) := by positivity
  have hp := h.peak
  refine measure_mono fun ω hno hconf ↦ hno ?_
  intro d a ha hx
  by_contra! hgood
  obtain ⟨b, hb, hlog, hnorm⟩ := add_width ha hγ
  let D := d * (n * c)
  let A := a * n
  let r := log b * sqrt n
  have he : r / sqrt n = log b := mul_div_cancel_right₀ _ (by positivity)
  have ha' : 0 < A := mul_pos ha hn'
  have had : Admissible (depths s c n ω) D A := ⟨ha'.le, fun h0 ↦ (ha'.ne' h0).elim⟩
  have hfit : -(n : ℝ) * γ ≤ heldGain l φ c (fun i : Fin n ↦ s.obs i ω) D A r := by
    rw [h.heldGain_eq hn _ _ ha'.le, he, exp_log hb,
      show D / (n * c) = d from mul_div_cancel_right₀ _ (by positivity),
      show A / n = a from mul_div_cancel_right₀ _ hn'.ne']
    have hle (i : Fin n) :
        physicalLog φ (s.obs i ω) d a 0 + φ (s.obs i ω) - γ ≤
          physicalLog φ (s.obs i ω) d a b + φ (s.obs i ω) := by
      simp only [physicalLog, add_zero, max_eq_right (sub_nonpos.mpr (hx i)), zero_div]
      linarith
    refine le_trans ?_ (Finset.sum_le_sum fun i _ ↦ hle i)
    rw [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
    linarith
  have hsmall := (hconf D A r had hfit).2.2
  rw [he, abs_lt] at hsmall
  exact hlog.not_gt hsmall.1

end Asymptotics.ThinEdge
