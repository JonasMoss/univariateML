module

public import Asymptotics.Families.SgedFreeChart
import all UnivariateML.Family.TwoPieceGED

set_option linter.style.header false

/-! # The total SGED temperature cannot vanish gradually

The first two extreme marks force a lower bound on the combined penalty,
including at a translated half-GED. The tangent to log gamma at one then
bounds the gain over the sample-range uniform.

## Deviations

The mean is free, both signs have occurred and the sample range is positive.
The skew fraction can be anywhere in the closed unit interval.
-/

@[expose] public section
open Real Set
namespace Asymptotics.SgedFree
open BhattRace BhattExperiment Rate2EndpointCriterion
open Twopiece4GedProfilePath (gammaTerm)

variable {w : Path} {n : ℕ} {x : Trial} {R W r d t : ℝ}

private theorem side_bound (hw : Good w) {b : Bool} (hf : BhattSigns.first w.1 b < n)
    (hR : 0 < R) (hW : 0 < W) (hr : 0 ≤ r) (ht : 0 < t)
    (hc : covers w b n r d t)
    (hlt : cost w b n r W d t < (R / W) ^ ((n : ℝ) / t)) :
    n * r * (W - R) ≤ start false w n b + d ∧
    (0 < r → n * r * (W - R) < start false w n b + d) := by
  rcases hr.eq_or_lt with h|h
  · subst r
    simpa using hc (by simp)
  have hn : 0 < (n : ℝ) := Nat.cast_pos.mpr (Nat.zero_le _ |>.trans_lt hf)
  have hfirst : edgePower n (r * W) d t (start false w n b) ≤ cost w b n r W d t := by
    rw [cost, ite_eq_right (mul_pos h ht).ne', GedMoving.sample, ← GedMoving.first_mark hw n b]
    exact Finset.single_le_sum (fun _ _ ↦ GedMoving.power_nonneg _ _ _ _ _)
      (Finset.mem_range.mpr hf)
  have hm : max (1 - (start false w n b + d) / (n * (r * W))) 0 < R / W := by
    by_contra! he
    exact (hfirst.trans_lt hlt).not_ge
      (rpow_le_rpow (div_pos hR hW).le he (div_pos hn ht).le)
  have he := (le_max_left _ _).trans_lt hm
  field_simp at he
  constructor
  · linarith
  · intro _
    linarith

/-- A bound from the sample range alone, valid also at either half face. -/
theorem range_penalty (hw : Good w) (hf : ∀ b, BhattSigns.first w.1 b < n)
    (hR : 0 < 1 - hard false w n / n) (hx : x ∈ domain w n) (ht : 0 < x.2.2) :
    ((1 - hard false w n / n) / width n x) ^ ((n : ℝ) / x.2.2) ≤
      cost w true n x.2.1 (width n x) x.1.1 x.2.2 +
      cost w false n (1 - x.2.1) (width n x) x.1.2 x.2.2 := by
  have hn : 0 < (n : ℝ) := Nat.cast_pos.mpr (Nat.zero_le _ |>.trans_lt (hf true))
  obtain ⟨hr, _, hW, hc, hd⟩ := hx
  by_contra! h
  have hl := side_bound hw (hf true) hR hW hr.1 ht hc
    ((le_add_of_nonneg_right (nonneg _ _ _ _ _ _ _)).trans_lt h)
  have hu := side_bound hw (hf false) hR hW (sub_nonneg.mpr hr.2) ht hd
    ((le_add_of_nonneg_left (nonneg _ _ _ _ _ _ _)).trans_lt h)
  have he : n * x.2.1 * (width n x - (1 - hard false w n / n)) +
      n * (1 - x.2.1) * (width n x - (1 - hard false w n / n)) =
      start false w n true + x.1.1 + (start false w n false + x.1.2) := by
    unfold width totalWidth hard
    field_simp
    ring
  refine he.not_lt ?_
  rcases hr.1.eq_or_lt with hz | hz
  · exact add_lt_add_of_le_of_lt hl.1 (hu.2 (by rw [← hz]; norm_num))
  · exact add_lt_add_of_lt_of_le (hl.2 hz) hu.1

private theorem temperature_bound (hn : 0 < (n : ℝ)) (hR : 0 < R) (hW : 0 < W)
    (ht : 0 < t)
    (hcomp : -(n : ℝ) * log R ≤ -(n : ℝ) * log W + gammaTerm n t -
      (R / W) ^ ((n : ℝ) / t)) :
    exp (1 - eulerMascheroniConstant) ≤ t := by
  let y := (R / W) ^ ((n : ℝ) / t)
  have hy : 0 < y := rpow_pos_of_pos (div_pos hR hW) _
  have he : t * log y = (n : ℝ) * (log R - log W) := by
    unfold y
    rw [log_rpow (div_pos hR hW), log_div hR.ne' hW.ne']
    field_simp
  have hg : gammaTerm n t ≤ t * eulerMascheroniConstant := by
    have h := mul_le_mul_of_nonneg_left
      (UnivariateML.TwoPieceGED.logGamma_tangent (div_pos ht hn)) hn.le
    rw [show (n : ℝ) * (-eulerMascheroniConstant * (t / n)) =
      -(t * eulerMascheroniConstant) by field_simp] at h
    unfold gammaTerm
    linarith
  have hl := log_le_sub_one_of_pos (div_pos hy ht)
  rw [log_div hy.ne' ht.ne'] at hl
  have hl' := mul_le_mul_of_nonneg_left hl ht.le
  rw [mul_sub, mul_sub, mul_div_cancel₀ _ ht.ne'] at hl'
  rw [← log_le_log_iff (exp_pos _) ht, log_exp]
  apply le_of_mul_le_mul_left _ ht
  change -(n : ℝ) * log R ≤ -(n : ℝ) * log W + gammaTerm n t - y at hcomp
  linarith only [hcomp, he, hg, hl']

/-- Every finite trial competitive with the fitted uniform has temperature
at least exp(1 − γ), even if one width is exactly zero. -/
theorem competitive_gap (hw : Good w) (hf : ∀ b, BhattSigns.first w.1 b < n)
    (hR : 0 < 1 - hard false w n / n) (hx : x ∈ domain w n)
    (hc : -(n : ℝ) * log (1 - hard false w n / n) ≤ score w n x)
    (ht : 0 < x.2.2) :
    exp (1 - eulerMascheroniConstant) ≤ x.2.2 := by
  have hn : 0 < (n : ℝ) := Nat.cast_pos.mpr (Nat.zero_le _ |>.trans_lt (hf true))
  apply temperature_bound hn hR hx.2.2.1 ht
  apply le_trans hc
  rw [score, show height n x = -(n : ℝ) * log (width n x) + gammaTerm n x.2.2 by
    simp only [height, drift, sub_zero, neg_div, sub_neg_eq_add, width, totalWidth]]
  exact sub_le_sub_left (range_penalty hw hf hR hx ht) _

theorem temperature_gap (hw : Good w) (hf : ∀ b, BhattSigns.first w.1 b < n)
    (hR : 0 < 1 - hard false w n / n) (hx : x ∈ domain w n)
    (hm : IsMaxOn (score w n) (domain w n) x) (ht : 0 < x.2.2) :
    1 ≤ x.2.2 := by
  have hγ : 1 ≤ exp (1 - eulerMascheroniConstant) :=
    one_le_exp_iff.mpr (by linarith [eulerMascheroniConstant_lt_two_thirds])
  apply hγ.trans (competitive_gap hw hf hR hx _ ht)
  let u : Trial := ((-start false w n true, -start false w n false), 0, 0)
  have hu : width n u = 1 - hard false w n / n := by
    unfold width totalWidth hard
    dsimp only [u]
    ring
  have hd : u ∈ domain w n := by
    refine ⟨⟨le_rfl, zero_le_one⟩, ⟨le_rfl, Nat.cast_nonneg _⟩, hu.symm ▸ hR, ?_, ?_⟩
    all_goals simp [covers, u]
  have he : score w n u = -(n : ℝ) * log (1 - hard false w n / n) := by
    simp [score, height, drift, gammaTerm, u, cost, hard, Gamma_one]
    ring_nf
    exact Or.inl trivial
  exact he.symm.trans_le (hm hd)

end Asymptotics.SgedFree
