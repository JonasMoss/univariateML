module

public import Asymptotics.Families.NIGNormalBase
import Mathlib.Tactic

set_option linter.style.header false

/-! # Physical parameters at the NIG normal boundary

Standardizing by an arbitrary positive scale transports each physical
mask bijectively to the corresponding standardized mask. The log density
changes by the logarithm of the scale. Applying the transformation at a
trial's own mean and standard deviation gives the moment chart likelihood.

## Deviations

The mask parameter k is in standardized units. The held location in raw
units is M − s k and the compatible held tilt is k / s. All likelihood
identities concern feasible ordinary parameters.
-/

@[expose] public section
open Set Real
open UnivariateML.NIG2Escape UnivariateML.NIGCollapse
namespace Asymptotics.NIGNormalFit
open NIGDistinctEscape NIGNormalDecision NIGNormalConeChart NIGBoundaryNormalSeam

noncomputable def standardize (M s : ℝ) (p : Param) : Param :=
  (s * p.1, s * p.2.1, p.2.2.1 / s, (p.2.2.2 - M) / s)

noncomputable def restore (M s : ℝ) (p : Param) : Param :=
  (p.1 / s, p.2.1 / s, s * p.2.2.1, M + s * p.2.2.2)

def rawTrials (m : Mask) (M s : ℝ) : Set Param := {p | p ∈ feasible ∧ match m with
  | .free => True
  | .location k => p.2.2.2 = M - s * k
  | .both k => p.2.2.2 = M - s * k ∧ p.2.1 = k / s}

variable {s : ℝ} {p : Param}

theorem restore_standardize (hs : 0 < s) (M : ℝ) (p : Param) :
    restore M s (standardize M s p) = p := by
  simp [restore, standardize, mul_div_cancel_left₀ _ hs.ne', mul_div_cancel₀ _ hs.ne']

theorem standardize_restore (hs : 0 < s) (M : ℝ) (p : Param) :
    standardize M s (restore M s p) = p := by
  simp [restore, standardize, mul_div_cancel_left₀ _ hs.ne', mul_div_cancel₀ _ hs.ne']

theorem standardize_feasible (hs : 0 < s) (M : ℝ) (p : Param) :
    standardize M s p ∈ feasible ↔ p ∈ feasible := by
  simp only [standardize, feasible, mem_ofPred_eq, abs_mul, abs_of_pos hs,
    mul_lt_mul_iff_right₀ hs, lt_div_iff₀ hs, zero_mul]

theorem standardize_mem (hs : 0 < s) (m : Mask) (M : ℝ) (p : Param) :
    standardize M s p ∈ trials m ↔ p ∈ rawTrials m M s := by
  have e (k : ℝ) : (p.2.2.2 - M) / s = -k ↔ p.2.2.2 = M - s * k := by
    rw [div_eq_iff hs.ne']
    constructor <;> intro h <;> linarith only [h]
  have f (k : ℝ) : s * p.2.1 = k ↔ p.2.1 = k / s := by
    rw [eq_div_iff hs.ne', mul_comm]
  cases m <;> simp only [trials, rawTrials, mem_ofPred_eq, standardize_feasible hs] <;>
    simp [standardize, e, f]

theorem standardize_log (hs : 0 < s) (hp : p ∈ feasible) (M x : ℝ) :
    nigLog ((x - M) / s) (standardize M s p) = nigLog x p + log s := by
  have he : observationDensity (standardize M s p) ((x - M) / s) = observationDensity p x * s := by
    unfold observationDensity standardize
    rw [← sub_div, sub_sub_sub_cancel_right]
    exact (div_eq_iff hs.ne').mp (by
      rw [← density_scale hs, mul_div_cancel₀ _ hs.ne'])
  rw [nigLog, he, log_mul (observationDensity_pos hp x).ne' hs.ne', nigLog]

private theorem gamma_pos (hp : p ∈ feasible) : 0 < sqrt (p.1 ^ 2 - p.2.1 ^ 2) := by
  have ha := (abs_nonneg _).trans_lt hp.2
  exact sqrt_pos.mpr (sub_pos.mpr (sq_lt_sq.mpr (by rw [abs_of_pos ha]; exact hp.2)))

theorem coords_pos (hp : p ∈ feasible) : 0 < coords p 3 :=
  B_pos ((abs_nonneg _).trans_lt hp.2) hp.1 (gamma_pos hp)

theorem coords_var_pos (hp : p ∈ feasible) : 0 < 1 + coords p 1 := by
  have hg := gamma_pos hp
  have ha := (abs_nonneg _).trans_lt hp.2
  have hd := hp.1
  change 0 < 1 + (variance p.1 p.2.2.1 (sqrt (p.1 ^ 2 - p.2.1 ^ 2)) - 1)
  rw [add_sub_cancel]
  unfold variance
  positivity

private theorem chart_density {a b d g μ : ℝ} (ha : 0 < a) (hd : 0 < d) (hg : 0 < g)
    (he : a ^ 2 = b ^ 2 + g ^ 2) (x : ℝ) :
    let u := A a b d g
    let w := B a d g
    let t := sqrt (variance a d g)
    let c := center b d g μ
    density (alpha u w) (beta u w) (delta u w) (y u w ((x - c) / t)) =
      density (t * a) (t * b) (d / t) ((x - c) / t - (μ - c) / t) := by
  intro u w t c
  have hw : 0 < w := B_pos ha hd hg
  have hv : 0 < variance a d g := by unfold variance; positivity
  have ht : 0 < t := sqrt_pos.mpr hv
  have ht2 : t ^ 2 = variance a d g := sq_sqrt hv.le
  have H : T u w = 1 / (d * g) := shape_sum ha hd hg he
  have H' : 0 < T u w := by rw [H]; positivity
  have hα : alpha u w = t * a := by
    apply (sq_eq_sq₀ (by unfold alpha; positivity) (by positivity)).mp
    rw [alpha, div_pow, sq_sqrt H'.le, H, mul_pow, ht2]
    unfold w B variance
    field_simp
  have hβ : beta u w = t * b := by
    have h : u = b * t * w := held_tilt_relation ha hd hg
    rw [beta, h, mul_div_cancel_right₀ _ hw.ne', mul_comm]
  have hδ : delta u w = d / t := by
    apply (sq_eq_sq₀ (by unfold delta; positivity) (by positivity)).mp
    rw [delta, div_pow, sq_sqrt hw.le, H, div_pow d t, ht2]
    unfold w B variance
    field_simp
  have hy : y u w ((x - c) / t) = (x - c) / t - (μ - c) / t := by
    have h : (c - μ) * T u w = t * u := held_location_relation ha hd hg he
    rw [y, ← neg_sub c μ, neg_div, sub_neg_eq_add]
    congr 1
    rw [div_eq_div_iff H'.ne' ht.ne', mul_comm u, ← h]
  rw [hα, hβ, hδ, hy]

theorem actual_eq (hp : p ∈ feasible) (x : ℝ) : actual (coords p) x = nigLog x p := by
  let g := sqrt (p.1 ^ 2 - p.2.1 ^ 2)
  let v := variance p.1 p.2.2.1 g
  let c := center p.2.1 p.2.2.1 g p.2.2.2
  have ha := (abs_nonneg _).trans_lt hp.2
  have hg : 0 < g := gamma_pos hp
  have he : p.1 ^ 2 = p.2.1 ^ 2 + g ^ 2 := by
    rw [show g ^ 2 = p.1 ^ 2 - p.2.1 ^ 2 from sq_sqrt (sqrt_pos.mp hg).le]
    ring
  have ev : 1 + coords p 1 = v := by
    change 1 + (v - 1) = v
    ring
  have hv : 0 < v := ev ▸ coords_var_pos hp
  unfold actual
  rw [ev]
  let u := A p.1 p.2.1 p.2.2.1 g
  let w := B p.1 p.2.2.1 g
  change log (density (alpha u w) (beta u w) (delta u w)
    (y u w ((x - c) / sqrt v))) - log v / 2 = _
  rw [chart_density ha hp.1 hg he]
  change nigLog ((x - c) / sqrt v) (standardize c (sqrt v) p) - log v / 2 = _
  rw [standardize_log (sqrt_pos.mpr hv) hp, log_sqrt hv.le, add_sub_cancel_right]

end Asymptotics.NIGNormalFit
