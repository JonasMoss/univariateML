module

public import Asymptotics.Families.EdgeCompactRadial

set_option linter.style.header false

/-! # Physical likelihood and radial confinement of held-shape trials

In physical variables the denominator is the sum of both widths, so
each actual residual is at least as large as its counterpart divided
by the total width. This gives a common location and scale bound even
for the hard trial, where the vanishing width is handled by admissibility.

## Deviations

The broad width is positive. The zero-width thin side requires no
observation strictly on that side for the radial comparison.
-/

@[expose] public section

open Set Real MeasureTheory
namespace Asymptotics.ThinEdge

/-- Physical log density up to the common log peak, interpreted on
admissible observations when the thin width is zero. -/
noncomputable def physicalLog (φ : ℝ → ℝ) (x d a b : ℝ) :=
  -log (a + b) - φ (max (x - d) 0 / b) - φ (max (d - x) 0 / a)

/-- A joint upper bound depending on location and total width alone. -/
noncomputable def radialLog (φ : ℝ → ℝ) (x d W : ℝ) :=
  -log W - φ (|x - d| / W)

variable {L φ : ℝ → ℝ} {c : ℝ}

theorem RadialLoss.physical_le_radial (h : RadialLoss L φ c)
    {x d a b : ℝ} (ha : 0 ≤ a) (hb : 0 < b) (had : a = 0 → d ≤ x) :
    physicalLog φ x d a b ≤ radialLog φ x d (a + b) := by
  unfold physicalLog radialLog
  rcases le_or_gt d x with hdx | hdx
  · have hx := sub_nonneg.mpr hdx
    rw [abs_of_nonneg hx,max_eq_left hx,max_eq_right (sub_nonpos.mpr hdx),
      zero_div,h.zero,sub_zero]
    exact sub_le_sub_left (h.mono (div_nonneg hx (by positivity)) (div_nonneg hx hb.le)
      (div_le_div_of_nonneg_left hx hb (le_add_of_nonneg_left ha))) _
  have ha' : 0 < a := lt_of_le_of_ne ha (fun he ↦ hdx.not_ge (had he.symm))
  have hx := sub_nonneg.mpr hdx.le
  rw [abs_of_nonpos (sub_nonpos.mpr hdx.le),neg_sub,max_eq_right (sub_nonpos.mpr hdx.le),
    max_eq_left hx,zero_div,h.zero,sub_zero]
  exact sub_le_sub_left (h.mono (div_nonneg hx (by positivity)) (div_nonneg hx ha)
    (div_le_div_of_nonneg_left hx ha' (le_add_of_nonneg_right hb.le))) _

private theorem RadialLoss.thin_loss (h : RadialLoss L φ c)
    {n : ℕ} (hn : 0 < n) {A : ℝ} (ha : 0 ≤ A) (x D : ℝ) :
    L (max ((D - c * n * x) / A) 0) =
      φ (max (D / (n * c) - x) 0 / (A / n)) := by
  have hc := h.peak
  have hn' : 0 < (n : ℝ) := by positivity
  have he : D - c * n * x = (n * c) * (D / (n * c) - x) := by field_simp
  rw [← h.rescale,he]
  rcases le_total (D / (n * c) - x) 0 with hdx | hdx
  · rw [max_eq_right hdx,zero_div,mul_zero,
      max_eq_right (div_nonpos_of_nonpos_of_nonneg
        (mul_nonpos_of_nonneg_of_nonpos (by positivity) hdx) ha)]
  rw [max_eq_left hdx,max_eq_left (div_nonneg (mul_nonneg (by positivity) hdx) ha)]
  simp only [div_eq_mul_inv,mul_inv,inv_inv]
  ring_nf

theorem RadialLoss.heldGain_eq (h : RadialLoss L φ c)
    {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (D : ℝ) {A : ℝ} (ha : 0 ≤ A) (r : ℝ) :
    heldGain L φ c x D A r = ∑ i,
      (physicalLog φ (x i) (D / (n * c)) (A / n) (exp (r / sqrt n)) + φ (x i)) := by
  have hn' : 0 < (n : ℝ) := by positivity
  have he : log (A / n + exp (r / sqrt n)) =
      r / sqrt n + log (1 + A / (n * exp (r / sqrt n))) := by
    rw [show A / n + exp (r / sqrt n) =
        exp (r / sqrt n) * (1 + A / (n * exp (r / sqrt n))) by field_simp; ring,
      log_mul (by positivity) (by positivity),log_exp]
  rw [heldGain,sampleGain]
  simp_rw [h.thin_loss hn ha]
  rw [show (n : ℝ) * log (1 + A / (n * exp (r / sqrt n))) =
      ∑ _ : Fin n, log (1 + A / (n * exp (r / sqrt n))) by simp,
    ← Finset.sum_sub_distrib,← Finset.sum_sub_distrib]
  apply Finset.sum_congr rfl
  intro i _
  rw [broadGain,physicalLog,he]
  ring_nf

end Asymptotics.ThinEdge
