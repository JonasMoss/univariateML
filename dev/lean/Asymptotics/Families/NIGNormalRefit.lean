module

public import Asymptotics.Families.NIGNormalClosed
import Mathlib.Tactic

set_option linter.style.header false

/-! # Exact normal refit under each NIG mask

The normal face optimizes the Gaussian log likelihood over the unrestricted
mean and variance, except for the doubly held mask where the mean is k
times the variance shift. In every case the gap at another normal splits
into a variance divergence and the squared difference of the means.

## Deviations

The optimization assumes strictly positive empirical variance. Gains
are relative to the standard normal and use natural logarithms.
-/

@[expose] public section
open Set Real
namespace Asymptotics.NIGNormalFit
open NIGNormalDecision NIGBoundaryNormalInformation NIGBoundaryNormalSeam

variable {n : ℕ}

noncomputable def stats (y : Fin n → ℝ) : ℝ × ℝ :=
  ((∑ i, y i) / n, (∑ i, y i ^ 2) / n)

noncomputable def refit (m : Mask) (x b : ℝ) : V :=
  match m with
  | .free | .location _ => WithLp.toLp 2 ![x, b - x ^ 2 - 1, 0, 0]
  | .both k =>
      let q := b + 2 * k * x + k ^ 2
      let v := 2 * q / (1 + sqrt (1 + 4 * k ^ 2 * q))
      WithLp.toLp 2 ![k * (v - 1), v - 1, 0, 0]

noncomputable def normalLog (x b : ℝ) (u : V) :=
  (b - log (1 + u 1) - (b - 2 * u 0 * x + (u 0) ^ 2) / (1 + u 1)) / 2

noncomputable def refitGain (m : Mask) (y : Fin n → ℝ) :=
  (n : ℝ) * normalLog (stats y).1 (stats y).2 (refit m (stats y).1 (stats y).2)

theorem measurable_refitGain (m : Mask) (n : ℕ) :
    Measurable (refitGain m (n := n)) := by
  cases m <;> unfold refitGain normalLog <;> simp only [refit, stats] <;> fun_prop

variable {x b : ℝ}

theorem refit_mem (m : Mask) (hb : x ^ 2 < b) :
    refit m x b ∈ normal m ∧ 0 < 1 + refit m x b 1 := by
  cases m with
  | free | location =>
    simpa [refit, normal, tangent] using sub_pos.mpr hb
  | both k =>
    have hq : 0 < b + 2 * k * x + k ^ 2 := by nlinarith only [hb, sq_nonneg (x + k)]
    simpa [refit, normal, tangent] using
      (show 0 < 2 * (b + 2 * k * x + k ^ 2) /
        (1 + sqrt (1 + 4 * k ^ 2 * (b + 2 * k * x + k ^ 2))) by positivity)

private theorem normal_point (m : Mask) {u : V} (hu : u ∈ normal m)
    (hv : 0 < 1 + u 1) (x : ℝ) :
    proxy u x - truth x =
      (x ^ 2 - log (1 + u 1) - (x ^ 2 - 2 * u 0 * x + u 0 ^ 2) / (1 + u 1)) / 2 := by
  simp [proxy, smoothSecond, smoothLog, D, hu.2.1, hu.2.2, truth, div_pow, sq_sqrt hv.le]
  ring

theorem normalLog_eq (m : Mask) (hn : 0 < n) (y : Fin n → ℝ) {u : V}
    (hu : u ∈ normal m) (hv : 0 < 1 + u 1) :
    (n : ℝ) * normalLog (stats y).1 (stats y).2 u =
      ∑ i, (proxy u (y i) - truth (y i)) := by
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  simp_rw [normal_point m hu hv]
  simp only [← Finset.sum_div, Finset.sum_sub_distrib, Finset.sum_add_distrib,
    ← Finset.mul_sum, Finset.sum_const, Finset.card_fin, nsmul_eq_mul, stats, normalLog]
  field_simp

theorem refitGain_eq (m : Mask) (hn : 0 < n) (y : Fin n → ℝ)
    (hb : (stats y).1 ^ 2 < (stats y).2) :
    refitGain m y = ∑ i, (closedLog (refit m (stats y).1 (stats y).2) (y i) - truth (y i)) := by
  obtain ⟨hu,hv⟩ := refit_mem m hb
  simp only [closedLog, ite_eq_left hu.2.2, refitGain, normalLog_eq m hn y hu hv]

private theorem root_eq {q k : ℝ} (hq : 0 < q) :
    let v := 2 * q / (1 + sqrt (1 + 4 * k ^ 2 * q))
    q = v + k ^ 2 * v ^ 2 := by
  let t := sqrt (1 + 4 * k ^ 2 * q)
  have hs : t ^ 2 = 1 + 4 * k ^ 2 * q := sq_sqrt (by positivity)
  have ht : 0 < 1 + t := add_pos_of_pos_of_nonneg one_pos (sqrt_nonneg _)
  change q = 2 * q / (1 + t) + k ^ 2 * (2 * q / (1 + t)) ^ 2
  field_simp
  linear_combination hs

private theorem refit_score (m : Mask) (hb : x ^ 2 < b) {u : V} (hu : u ∈ normal m) :
    let f := refit m x b
    2 * (1 + f 1) * (f 0 - x) * (u 0 - f 0) =
      (u 1 - f 1) * (b - 2 * f 0 * x + f 0 ^ 2 - (1 + f 1)) := by
  cases m with
  | free | location =>
    dsimp [refit]
    ring
  | both k =>
    have hq : 0 < b + 2 * k * x + k ^ 2 := by nlinarith only [hb, sq_nonneg (x + k)]
    let v := 2 * (b + 2 * k * x + k ^ 2) / (1 + sqrt (1 + 4 * k ^ 2 * (b + 2 * k * x + k ^ 2)))
    have he : b + 2 * k * x + k ^ 2 = v + k ^ 2 * v ^ 2 := root_eq hq
    have h : u 0 = k * u 1 := by simpa [hu.2.2] using hu.1.2
    change 2 * (1 + (v - 1)) * (k * (v - 1) - x) * (u 0 - k * (v - 1)) =
      (u 1 - (v - 1)) * (b - 2 * (k * (v - 1)) * x + (k * (v - 1)) ^ 2 - (1 + (v - 1)))
    rw [h]
    linear_combination -(u 1 - (v - 1)) * he

/-- Twice the gain over any other normal equals the Gaussian divergence
in variance plus a squared mean difference in the trial's variance units. -/
theorem refit_gap (m : Mask) (hb : x ^ 2 < b) {u : V} (hu : u ∈ normal m)
    (hw : 0 < 1 + u 1) :
    let f := refit m x b
    let r := (1 + f 1) / (1 + u 1)
    2 * (normalLog x b f - normalLog x b u) =
      r - 1 - log r + (u 0 - f 0) ^ 2 / (1 + u 1) := by
  have hv := (refit_mem m hb).2
  have he := refit_score m hb hu
  dsimp only [normalLog]
  rw [log_div hv.ne' hw.ne']
  field_simp
  linear_combination he

theorem refit_optimal (m : Mask) (hb : x ^ 2 < b) :
    IsMaxOn (normalLog x b) {u ∈ normal m | 0 < 1 + u 1} (refit m x b) := by
  rintro u ⟨hu,hw⟩
  have hl := log_le_sub_one_of_pos (div_pos (refit_mem m hb).2 hw)
  have hm := div_nonneg (sq_nonneg (u 0 - refit m x b 0)) hw.le
  exact sub_nonneg.mp (by linarith only [refit_gap m hb hu hw, hl, hm])

theorem refit_unique (m : Mask) (hb : x ^ 2 < b) {u : V} (hu : u ∈ normal m)
    (hw : 0 < 1 + u 1) :
    IsMaxOn (normalLog x b) {u ∈ normal m | 0 < 1 + u 1} u ↔ u = refit m x b := by
  refine ⟨fun h ↦ ?_, fun e ↦ e.symm ▸ refit_optimal m hb⟩
  let f := refit m x b
  obtain ⟨hf,hv⟩ := refit_mem m hb
  have hmax : normalLog x b f ≤ normalLog x b u := h (show f ∈ {u ∈ normal m | 0 < 1 + u 1}
    from ⟨hf,hv⟩)
  have hgap := refit_gap m hb hu hw
  have h1 : u 1 = f 1 := by
    by_contra hn
    have hr : (1 + f 1) / (1 + u 1) ≠ 1 := fun he ↦
      hn (add_left_cancel ((div_eq_one_iff_eq hw.ne').mp he).symm)
    have hl := log_lt_sub_one_of_pos (div_pos hv hw) hr
    linarith only [hgap, hmax, hl, div_nonneg (sq_nonneg (u 0 - f 0)) hw.le]
  have h0 : u 0 = f 0 := by
    by_contra hn
    have hm := div_pos (sq_pos_of_ne_zero (sub_ne_zero.mpr hn)) hw
    linarith only [hgap, hmax, hm, log_le_sub_one_of_pos (div_pos hv hw)]
  ext i
  fin_cases i
  · exact h0
  · exact h1
  · exact hu.2.1.trans hf.2.1.symm
  · exact hu.2.2.trans hf.2.2.symm

theorem normalLog_average (m : Mask) (hn : 0 < n) (y : Fin n → ℝ) {u : V}
    (hu : u ∈ normal m) (hv : 0 < 1 + u 1) :
    normalLog (stats y).1 (stats y).2 u =
      (∑ i, (proxy u (y i) - truth (y i))) / n := by
  rw [eq_div_iff (by positivity : (n : ℝ) ≠ 0), mul_comm, normalLog_eq m hn y hu hv]

/-- The reported gain is attained and dominates every supported normal
trial fitted to these same observations. -/
theorem refitGain_max (m : Mask) (hn : 0 < n) (y : Fin n → ℝ)
    (hb : (stats y).1 ^ 2 < (stats y).2) :
    IsGreatest {r | ∃ u ∈ normal m, 0 < 1 + u 1 ∧
      r = ∑ i, (closedLog u (y i) - truth (y i))} (refitGain m y) := by
  obtain ⟨hu,hv⟩ := refit_mem m hb
  refine ⟨⟨_,hu,hv,refitGain_eq m hn y hb⟩,?_⟩
  rintro r ⟨u,hu,hv,rfl⟩
  simp only [closedLog, ite_eq_left hu.2.2, ← normalLog_eq m hn y hu hv, refitGain]
  exact mul_le_mul_of_nonneg_left
    (refit_optimal m hb (show u ∈ {u ∈ normal m | 0 < 1 + u 1} from ⟨hu,hv⟩)) (by positivity)

end Asymptotics.NIGNormalFit
