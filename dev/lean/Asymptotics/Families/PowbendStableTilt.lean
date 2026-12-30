module

public import Asymptotics.Families.PowbendStableDrift
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Perturbations of the power and the tilted rank expectation

The tilt and the missing mass both admit a fractional power bound.
A derivative in the fitted exponent therefore costs a finite log
moment at a slightly smaller power.

## Deviations

The estimates are local in the exponent and pointwise in the
rescaled comparison cutoff.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Stable

noncomputable section

open Boundary Heavy

variable {n : ℕ}

variable {s a b u x q d : ℝ}

theorem abs_sum {f g w : ℕ → ℝ} {F G W : ℝ}
    (hf : HasSum f F) (hg : HasSum g G) (hw : HasSum w W)
    (h : ∀ k, |f k - g k| ≤ w k) : |F - G| ≤ W := by
  rw [abs_le]
  exact ⟨hasSum_le (fun k ↦ (abs_le.mp (h k)).1) hw.neg (hf.sub hg),
    hasSum_le (fun k ↦ (abs_le.mp (h k)).2) (hf.sub hg) hw⟩

theorem shape_bound (hd : d ≤ s) (hq : d ≤ q) (k : ℕ) :
    |weight (q, 0) k - weight (s, 0) k| ≤ weight (d, 0) k * Singular.L k * |q - s| := by
  have aux (x y : ℝ) (hx : d ≤ x) (hy : x < y) :
      |weight (y, 0) k - weight (x, 0) k| ≤
        weight (d, 0) k * Singular.L k * |y - x| := by
    obtain ⟨c,hc,he⟩ := exists_hasDerivAt_eq_slope (fun z ↦ weight (z, 0) k)
      (fun z ↦ -(weight (z, 0) k * Singular.L k)) hy
      (fun z _ ↦ (Singular.deriv_atom z 0 k).continuousAt.continuousWithinAt)
      (fun z _ ↦ Singular.deriv_atom z 0 k)
    rw [eq_div_iff (sub_pos.mpr hy).ne'] at he
    rw [← he,abs_mul,abs_neg,
      abs_of_nonneg (mul_nonneg (weight_pos _ _).le (Singular.L_nonneg k))]
    exact mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_right
      (Singular.wt_le (hx.trans hc.1.le) le_rfl k) (Singular.L_nonneg k)) (abs_nonneg _)
  rcases lt_trichotomy s q with h|h|h
  · exact aux _ _ hd h
  · simp [h]
  rw [abs_sub_comm,abs_sub_comm q]
  exact aux _ _ hq h

theorem tilt_beta (hs : 1 < s) (hu : s < 3) (h : Window s a b u) (hx : 0 < x) :
    tilt u x ≤ (1 + a⁻¹) * x ^ beta s := by
  have ha := inv_nonneg.mpr h.1
  rcases le_total x 1 with h'|h'
  · refine (tilt_bounds h.nonneg hx).2.1.trans ?_
    have hh := rpow_le_rpow_of_exponent_ge hx h' (beta_spec hs hu).2.1
    rw [rpow_one] at hh
    nlinarith
  exact (tilt_power h hx).trans (mul_le_mul_of_nonneg_left
    (rpow_le_rpow_of_exponent_le h' (beta_spec hs hu).1) (by positivity))

theorem loss_beta (hs : 1 < s) (hu : s < 3) (h : 0 ≤ u) (hx : 0 < x) :
    |exp (-(u*x)) - 1| ≤ (1 + u) * x ^ beta s := by
  rw [abs_of_nonpos (sub_nonpos.mpr (exp_le_one_iff.mpr (by nlinarith)))]
  rcases le_total x 1 with h'|h'
  · have hh := rpow_le_rpow_of_exponent_ge hx h' (beta_spec hs hu).2.1
    rw [rpow_one] at hh
    nlinarith [add_one_le_exp (-(u*x))]
  have hh := one_le_rpow h' ((power_le s).1.trans (beta_spec hs hu).1)
  nlinarith [exp_pos (-(u*x))]

def top (s u q : ℝ) (n : ℕ) := Z (q - 1, u / scale s n) / scale s n
def bottom (s u q : ℝ) (n : ℕ) := Z (q, u / scale s n)

theorem weight_eq (q u s : ℝ) (n k : ℕ) :
    weight (q, u / scale s n) k = weight (q, 0) k * exp (-(u * scaled s n k)) := by
  rw [weight,weight,← exp_add]
  unfold potential scaled
  congr 1
  ring

theorem top_sum (h : Window s a b u) (hq : 2 < q ∨ 0 < a) (hn : 0 < n) :
    HasSum (fun k ↦ weight (q, 0) k * tilt u (scaled s n k)) (top s u q n) := by
  have hp := scale_pos s hn
  have hv : (q - 1, u / scale s n) ∈ domain :=
    hq.elim (fun hh ↦ valid (by linarith) (div_nonneg h.nonneg hp.le))
      (fun hh ↦ Or.inl (div_pos (hh.trans_le h.2.1) hp))
  convert (summable_weight hv).hasSum.div_const (scale s n) using 1
  funext k
  rw [lower_power,weight_eq]
  unfold scaled tilt
  ring
  rfl

theorem bottom_sum (hs : 1 < s) (h : 0 ≤ u) (hn : 0 < n) :
    HasSum (fun k ↦ weight (s, u / scale s n) k) (bottom s u s n) :=
  (summable_weight (valid hs (div_nonneg h (scale_pos _ hn).le))).hasSum

theorem tilt_int (hs : 1 < s) (hu : s < 3) (h : Window s a b u) (hn : 0 < n) :
    Integrable (fun k ↦ tilt u (scaled s n k)) (μ s) := by
  apply ((scaled_moment hs hu hn).1.const_mul (1 + a⁻¹)).mono'
    Measurable.of_discrete.aestronglyMeasurable
  refine ae_of_all _ fun k ↦ ?_
  rw [Real.norm_of_nonneg (tilt_bounds h.nonneg (scaled_pos s hn k)).1]
  exact tilt_beta hs hu h (scaled_pos s hn k)

theorem expectation_tilt (hs : 1 < s) (hu : s < 3) (h : Window s a b u) (hn : 0 < n) :
    (∫ k, tilt u (scaled s n k) ∂μ s) = top s u s n / Z (s, 0) := by
  rw [integral_countable (tilt_int hs hu h hn),← (top_sum h h.2.2.2 hn).tsum_eq,← tsum_div_const]
  apply tsum_congr
  intro k
  rw [smul_eq_mul,rank_mass hs]
  ring

theorem diff_limit (hs : 1 < s) (hu : s < 3) (h : Window s a b u) :
    Tendsto (fun n : ℕ ↦ n * (baseline s n - top s u s n / Z (s, 0))) atTop
      (𝓝 (drift s u)) := by
  have ht := (diff_test hs hu h).mean_limit hs
    (fun n hn ↦ (centre_int hs hu hn).sub (tilt_int hs hu h hn))
  unfold drift
  rw [div_eq_inv_mul]
  apply ht.congr'
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  unfold difference
  rw [smul_eq_mul,integral_sub (centre_int hs hu hn) (tilt_int hs hu h hn),
    expectation_tilt hs hu h hn]
  rfl

theorem top_lip (hs : 1 < s) (hu : s < 3) (h : Window s a b u)
    (hd : 1 < d - beta s) (hd' : d ≤ s) (hq : d ≤ q) (hq' : 2 < q ∨ 0 < a) (hn : 0 < n) :
    |top s u q n - top s u s n| ≤
      Singular.B (d - beta s) 0 * |q - s| * (1 + a⁻¹) / scale s n ^ beta s := by
  have hp := scale_pos s hn
  refine abs_sum (top_sum h hq' hn) (top_sum h h.2.2.2 hn)
    ((((Singular.sum_B hd le_rfl).hasSum.mul_right |q - s|).mul_right (1 + a⁻¹)).div_const
      (scale s n ^ beta s)) ?_
  intro k
  have hk := scaled_pos s hn k
  rw [← sub_mul,abs_mul,abs_of_nonneg (tilt_bounds h.nonneg hk).1]
  refine (mul_le_mul (shape_bound hd' hq k) (tilt_beta hs hu h hk)
    (tilt_bounds h.nonneg hk).1 (mul_nonneg (mul_nonneg
      (weight_pos _ _).le (Singular.L_nonneg _)) (abs_nonneg _))).trans ?_
  rw [scaled,div_rpow (rank_pos k).le hp.le,← Singular.wt_rpow]
  exact le_of_eq (by ring)

theorem bottom_error (hs : 1 < s) (hu : s < 3) (h : 0 ≤ u) (hn : 0 < n) :
    |bottom s u s n - Z (s, 0)| ≤
      Z (s - beta s, 0) * (1 + u) / scale s n ^ beta s := by
  have hp := scale_pos s hn
  have hv : 1 < s - beta s := by linarith [(beta_spec hs hu).2.2.1]
  refine abs_sum (bottom_sum hs h hn) (summable_weight (valid hs le_rfl)).hasSum
    (((summable_weight (valid hv le_rfl)).hasSum.mul_right (1 + u)).div_const
      (scale s n ^ beta s)) ?_
  intro k
  rw [weight_eq,← mul_sub_one,abs_mul,abs_of_pos (weight_pos _ _)]
  refine (mul_le_mul_of_nonneg_left (loss_beta hs hu h (scaled_pos s hn k))
    (weight_pos _ _).le).trans ?_
  rw [scaled,div_rpow (rank_pos k).le hp.le,← Singular.wt_rpow]
  exact le_of_eq (by ring)

theorem bottom_lip (hd : 1 < d) (hd' : d ≤ s) (hq : d ≤ q) (h : 0 ≤ u) (hn : 0 < n) :
    |bottom s u q n - bottom s u s n| ≤ Singular.B d 0 * |q - s| := by
  have hp := scale_pos s hn
  refine abs_sum
    (summable_weight (valid (hd.trans_le hq) (div_nonneg h hp.le))).hasSum
    (bottom_sum (hd.trans_le hd') h hn) ((Singular.sum_B hd le_rfl).hasSum.mul_right _) ?_
  intro k
  rw [weight_eq,weight_eq s u,← sub_mul,abs_mul,abs_of_pos (exp_pos _)]
  exact (mul_le_of_le_one_right (abs_nonneg _)
    (exp_le_one_iff.mpr (by nlinarith [scaled_pos s hn k]))).trans (shape_bound hd' hq k)

end
end Asymptotics.Powbend.Stable
end
