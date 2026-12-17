module

public import Asymptotics.Families.BhattUniformLayer
public import Asymptotics.Families.LeftEMGEdgeRace

set_option linter.style.header false

/-! # Gaussian interval mass on the nearest-endpoint scale

For a mark assigned to its nearest true endpoint, the opposite fitted
endpoint lies at least a linear number of scaled widths away. Its
omitted Gaussian tail gives a summably small correction to the log
likelihood, uniformly over the row and either assignment.

## Deviations

The moving widths converge to a strictly positive limit. Both inward
displacements need only be bounded above. Zero width is handled
separately as a hard trial.
-/

@[expose] public section
open Real Set Filter Topology UnivariateML.SkewLSGaussian

namespace Asymptotics.BhattMass
open BhattUniformLayer (linear_gaussian_tail_vanish)
open LeftEMGEdgeRace (loss)

noncomputable def mass (n : ℕ) (z L R t : ℝ) :=
  Φ ((z - L) / t) + Φ (((n : ℝ) - z - R) / t) - 1

section Point
variable {n : ℕ} {z L R t : ℝ}

theorem reflect (n : ℕ) (z L R t : ℝ) :
    mass n ((n : ℝ) - z) R L t = mass n z L R t := by
  rw [mass, mass, sub_sub_cancel, add_comm]

theorem split (n : ℕ) (z L R t : ℝ) :
    mass n z L R t = Φ ((z - L) / t) - Φ (-(((n : ℝ) - z - R) / t)) := by
  rw [mass, cdf_reflect]
  ring

theorem pos (ht : 0 < t) (hw : L + R < (n : ℝ)) : 0 < mass n z L R t := by
  rw [split, sub_pos, ← neg_div]
  exact cdf_strictMono ((div_lt_div_iff_of_pos_right ht).mpr (by linarith))

theorem le (n : ℕ) (z L R t : ℝ) : mass n z L R t ≤ Φ ((z - L) / t) := by
  rw [split]
  exact sub_le_self _ (cdf_pos _).le

theorem log_le (ht : 0 < t) (hw : L + R < (n : ℝ)) :
    log (mass n z L R t) ≤ log (Φ ((z - L) / t)) :=
  log_le_log (pos ht hw) (le _ _ _ _ _)

private theorem log_gap {A F c h : ℝ} (hc : 0 < c) (hA : c ≤ A)
    (hF : 0 ≤ F) (hF' : F ≤ h) (hh : h ≤ c / 2) :
    |log (A - F) - log A| ≤ h / (c / 2) := by
  have ha := hc.trans_le hA
  have hp : 0 < A - F := by linarith
  rw [abs_sub_comm, abs_of_nonneg (sub_nonneg.mpr (log_le_log hp (sub_le_self _ hF))),
    ← log_div ha.ne' hp.ne']
  exact (log_le_sub_one_of_pos (div_pos ha hp)).trans
    ((le_of_eq (show A / (A - F) - 1 = F / (A - F) by field_simp; ring)).trans
      ((div_le_div_of_nonneg_right hF' hp.le).trans
        (div_le_div_of_nonneg_left (hF.trans hF') (half_pos hc) (by linarith))))

private theorem point_bound {B T : ℝ} (hB : 0 < B) (hT : 0 < T)
    (hn : 4 * B ≤ (n : ℝ)) (ht : t ∈ Icc (T / 2) (2 * T))
    (hz : z ∈ Icc 0 ((n : ℝ) / 2)) (hl : L ≤ B) (hr : R ≤ B)
    (hh : Φ (-(1 / (8 * T) * (n : ℝ) + 0)) ≤ Φ (-B / (T / 2)) / 2) :
    |log (mass n z L R t) - log (Φ ((z - L) / t))| ≤
      Φ (-(1 / (8 * T) * (n : ℝ) + 0)) / (Φ (-B / (T / 2)) / 2) := by
  have ht' := (half_pos hT).trans_le ht.1
  have hnear : -B / (T / 2) ≤ (z - L) / t := by
    rw [neg_div, ← neg_le_neg_iff, neg_neg, ← neg_div]
    exact (div_le_div_of_nonneg_right (by linarith [hz.1] : -(z - L) ≤ B) ht'.le).trans
      (div_le_div_of_nonneg_left hB.le (half_pos hT) ht.1)
  have hfar : 1 / (8 * T) * (n : ℝ) + 0 ≤ ((n : ℝ) - z - R) / t := by
    rw [show 1 / (8 * T) * (n : ℝ) + 0 = ((n : ℝ) / 4) / (2 * T) by ring]
    exact (div_le_div_of_nonneg_left (by positivity) ht' ht.2).trans
      (div_le_div_of_nonneg_right (by linarith [hz.2]) ht'.le)
  rw [split]
  exact log_gap (cdf_pos _) (cdf_strictMono.monotone hnear) (cdf_pos _).le
    (cdf_strictMono.monotone (neg_le_neg hfar)) hh

end Point

variable {N : ℕ → ℕ} {z L R : ℕ → ℕ → ℝ} {t : ℕ → ℝ} {T B : ℝ}

/-- Even summing the absolute errors over all observations gives a
vanishing correction. The two displacements may vary with the mark. -/
theorem residual (hN : Tendsto N atTop atTop) (hT : 0 < T) (ht : Tendsto t atTop (𝓝 T))
    (hB : 0 < B) (h : ∀ᶠ k in atTop, ∀ i < N k,
      z k i ∈ Icc 0 ((N k : ℝ) / 2) ∧ L k i ≤ B ∧ R k i ≤ B) :
    Tendsto (fun k ↦ ∑ i ∈ Finset.range (N k),
      |log (mass (N k) (z k i) (L k i) (R k i) (t k)) -
        log (Φ ((z k i - L k i) / t k))|) atTop (𝓝 0) := by
  have hk : 0 < 1 / (8 * T) := by positivity
  have hn := (tendsto_natCast_atTop_atTop (R := ℝ)).comp hN
  have hs := (linear_gaussian_tail_vanish hk 0).comp hN
  have hu := hs.div_const (Φ (-B / (T / 2)) / 2)
  rw [zero_div] at hu
  have hlim := cdf_atBot.comp (tendsto_neg_atTop_atBot.comp
    (tendsto_atTop_add_const_right atTop 0 (hn.const_mul_atTop hk)))
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hu
    (Eventually.of_forall fun k ↦ Finset.sum_nonneg fun _ _ ↦ abs_nonneg _) ?_
  filter_upwards [hn.eventually (eventually_ge_atTop (4 * B)), h,
    ht.eventually (Icc_mem_nhds (half_lt_self hT) (by linarith : T < 2 * T)),
    hlim.eventually (ge_mem_nhds (half_pos (cdf_pos (-B / (T / 2)))))] with k hnk hz ht' hh
  refine (Finset.sum_le_sum (fun i hi ↦ point_bound hB hT hnk ht'
    (hz i (Finset.mem_range.mp hi)).1 (hz i (Finset.mem_range.mp hi)).2.1
    (hz i (Finset.mem_range.mp hi)).2.2 hh)).trans_eq ?_
  rw [Finset.sum_const, Finset.card_range, nsmul_eq_mul, ← mul_div_assoc]
  rfl

/-- The signed correction to the approximation by minus the near loss. -/
theorem signed (hN : Tendsto N atTop atTop) (hT : 0 < T) (ht : Tendsto t atTop (𝓝 T))
    (hB : 0 < B) (h : ∀ᶠ k in atTop, ∀ i < N k,
      z k i ∈ Icc 0 ((N k : ℝ) / 2) ∧ L k i ≤ B ∧ R k i ≤ B) :
    Tendsto (fun k ↦ ∑ i ∈ Finset.range (N k),
      (log (mass (N k) (z k i) (L k i) (R k i) (t k)) + loss ((z k i - L k i) / t k)))
        atTop (𝓝 0) := by
  rw [tendsto_zero_iff_abs_tendsto_zero]
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (residual hN hT ht hB h) (Eventually.of_forall fun _ ↦ abs_nonneg _) ?_
  refine Eventually.of_forall fun k ↦ ?_
  simp only [loss, ← sub_eq_add_neg]
  exact Finset.abs_sum_le_sum_abs _ _

end Asymptotics.BhattMass
