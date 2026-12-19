module

public import Asymptotics.Families.GenBetaRidgeCentral
public import Asymptotics.Families.GenBetaRidgeBaseline

set_option linter.style.header false

/-! # Reduction of the finite generalized beta fit to a score scan

On an explicit event, the winning log power is in the central
window and nearly maximizes the squared scan. Rate and upper shape
are unrestricted. The conclusion concerns every global maximizer,
including any ties between different powers.

## Deviations

This reduction is deterministic. A probabilistic proof must control
the scores and exclude the outer powers. Closure competitors are
separate. No Gaussian approximation or extreme-value law is assumed.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

open ProbabilityTheory
open scoped ENNReal

variable {n : ℕ} {x : Fin n → ℝ} {a l q ε : ℝ} {z : ℝ × ℝ}

/-- The objective is the total ordinary log likelihood minus its value at truth. -/
def Winner (x : Fin n → ℝ) (a l q : ℝ) : Prop :=
  0 < a ∧ 0 < l ∧ 0 < q ∧
    ∀ b r s : ℝ, 0 < b → 0 < r → 0 < s → gain x b r s ≤ gain x a l q

def coords (n : ℕ) (a l q : ℝ) :=
  (sqrt n * (l - 1), sqrt (n * info / a) * (q - 1))

theorem coords_eq (x : Fin n → ℝ) (hn : 0 < n) (ha : 0 < a)
    (hl : 0 < l) (hq : 0 < q) :
    coords n a l q ∈ domain n a ∧
      localGain x a (coords n a l q).1 (coords n a l q).2 = gain x a l q := by
  have hn' : 0 < (n : ℝ) := by positivity
  have hi := info_pos
  have h₁ : sqrt n * (l - 1) / sqrt n = l - 1 := mul_div_cancel_left₀ _ (by positivity)
  have h₂ : sqrt (n * info / a) * (q - 1) / sqrt (n * info / a) = q - 1 :=
    mul_div_cancel_left₀ _ (by positivity)
  simp only [domain, coords, mem_ofPred_eq, localGain, h₁, h₂, add_sub_cancel, hl, hq, and_self]

def shapeError (n : ℕ) (ε : ℝ) := 4 * ε + sqrt ((radius n)^2 * ε)

theorem shapeError_zero (C : ℝ) :
    Tendsto (fun n ↦ shapeError n (tolerance C (radius n) (small n))) atTop (𝓝 0) := by
  have hl : Tendsto (fun x : ℝ ↦ (log x)^5 / x) atTop (𝓝 0) := by
    simpa using tendsto_pow_log_div_mul_add_atTop 1 0 5 one_ne_zero
  have ht := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  have h : Tendsto (fun n ↦ (radius n)^2 * tolerance C (radius n) (small n))
      atTop (𝓝 0) := by
    have hm := (((hl.comp ht).mul (ht.inv_tendsto_atTop.pow 3)).const_mul (2 + 3 * C / info))
    simp only [zero_mul, mul_zero] at hm
    refine hm.congr fun n ↦ ?_
    simp only [Pi.inv_apply, Function.comp_apply, radius, tolerance, small, div_eq_mul_inv,
      ← inv_pow]
    ring
  simpa only [shapeError, mul_zero, sqrt_zero, add_zero] using
    ((tolerance_zero C).const_mul 4).add h.sqrt

private theorem square_error {v w Z X d : ℝ}
    (hd : (v - Z) ^ 2 + (w - X) ^ 2 ≤ 4 * ε)
    (hx : |X| ≤ radius n / 2) (hg : |d - X ^ 2 / 2| ≤ 2 * ε) :
    |w ^ 2 / 2 - d| ≤ shapeError n ε := by
  have h₁ : (w - X)^2 ≤ 4 * ε := by linarith [sq_nonneg (v - Z)]
  have h₂ : X^2 ≤ (radius n / 2)^2 := by
    simpa only [sq_abs] using pow_le_pow_left₀ (abs_nonneg X) hx 2
  have h₃ : |X * (w - X)| ≤ sqrt ((radius n)^2 * ε) := by
    apply Real.le_sqrt_of_sq_le
    rw [sq_abs, mul_pow]
    nlinarith only [mul_le_mul_of_nonneg_right h₂ (sq_nonneg (w - X)),
      mul_le_mul_of_nonneg_left h₁ (sq_nonneg (radius n / 2))]
  unfold shapeError
  obtain ⟨ha, hb⟩ := abs_le.mp h₃
  obtain ⟨hc, hd'⟩ := abs_le.mp hg
  exact abs_le.mpr ⟨by nlinarith [sq_nonneg (w - X)], by nlinarith⟩

structure Separated (x : Fin n → ℝ) : Prop where
  control : Controlled x
  high : ∃ b ∈ powers n, 3 * radius n / 4 ≤ (scan x b)^2 / 2
  outside : ∀ b r s : ℝ, 0 < b → b ∉ powers n → 0 < r → 0 < s →
    gain x b r s - baseline x ≤ radius n / 2

structure Accuracy (x : Fin n → ℝ) (ε : ℝ) : Prop where
  ready : Ready n ε
  error : |baseline x - (bulk x)^2 / 2| ≤ ε
  gap : 16 * ε < radius n

theorem accuracy :
    ∃ err : ℕ → ℝ, Tendsto err atTop (𝓝 0) ∧
      Tendsto (fun n ↦ shapeError n (err n)) atTop (𝓝 0) ∧
      ∀ᶠ n in atTop, ∀ x : Fin n → ℝ, Controlled x → Accuracy x (err n) := by
  obtain ⟨C, hC, hB⟩ := partition_bound
  refine ⟨fun n ↦ tolerance C (radius n) (small n), tolerance_zero C, shapeError_zero C, ?_⟩
  filter_upwards [ready hC hB, central_window info_pos,
    (tolerance_zero C).eventually (gt_mem_nhds (show (0:ℝ) < 1 / 16 by norm_num))]
    with n hn hi he x hx
  obtain ⟨⟨t, ht⟩, hR, hs, hc⟩ := hi
  refine ⟨hn, (baseline_bound x (hc t ht) hR hs hx.1).trans ?_, by linarith⟩
  have hI := info_pos
  have hR' : 0 < radius n := by linarith
  unfold tolerance
  exact mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_right
    (le_add_of_nonneg_right (by positivity)) (by positivity)) (hc t ht).small.le

theorem Best.above (hz : Best x a z) (h : Accuracy x ε) (hs : Separated x) :
    radius n / 2 < localGain x a z.1 z.2 - baseline x := by
  obtain ⟨b, hb, ht⟩ := hs.high
  linarith [hz.lower h.ready hs.control hb, (abs_le.mp h.error).2, h.gap, h.ready.small]

theorem Best.winner (hz : Best x a z) (h : Accuracy x ε) (hs : Separated x) :
    Winner x a (1 + z.1 / sqrt n) (1 + z.2 / sqrt (n * info / a)) := by
  refine ⟨power_pos hz.1, hz.2.1.1, hz.2.1.2, ?_⟩
  intro b r s hb hr hs'
  change gain x b r s ≤ localGain x a z.1 z.2
  by_cases ht : b ∈ powers n
  · obtain ⟨hd, he⟩ := coords_eq x h.ready.positive hb hr hs'
    exact he.ge.trans (hz.2.2 b ht _ hd)
  linarith [hs.outside b r s hb ht hr hs', hz.above h hs]

theorem Winner.best (hw : Winner x a l q) (h : Accuracy x ε) (hs : Separated x) :
    Best x a (coords n a l q) := by
  obtain ⟨hd, he⟩ := coords_eq x h.ready.positive hw.1 hw.2.1 hw.2.2.1
  have hm (b : ℝ) (hb : b ∈ powers n) (u : ℝ × ℝ) (hu : u ∈ domain n b) :
      localGain x b u.1 u.2 ≤ gain x a l q :=
    hw.2.2.2 b _ _ (power_pos hb) hu.1 hu.2
  refine ⟨?_, hd, fun b hb u hu ↦ (hm b hb u hu).trans_eq he.symm⟩
  by_contra ho
  obtain ⟨b, u, hu⟩ := h.ready.exists_best hs.control
  linarith [hs.outside _ _ _ hw.1 ho hw.2.1 hw.2.2.1, hu.above h hs, hm b hu.1 u hu.2.1]


/-- This is the comparison needed for a marked scan. Positivity of
the product records equality of the two nonzero signs. -/
structure Matches (x : Fin n → ℝ) (a l q ε : ℝ) : Prop where
  central : log a ∈ window n
  scan_gap : ∀ t ∈ window n, (scan x (exp t))^2 / 2 ≤ (scan x a)^2 / 2 + 2 * ε
  likelihood : |(gain x a l q - baseline x) - (scan x a)^2 / 2| ≤ 2 * ε
  coordinates : (sqrt n * (l - 1) - bulk x)^2 +
    (sqrt (n * info / a) * (q - 1) - scan x a)^2 ≤ 4 * ε
  shape : |(n * info / (2 * a)) * (q - 1)^2 - (gain x a l q - baseline x)| ≤ shapeError n ε
  same_sign : 0 < (q - 1) * scan x a

theorem Winner.matches (hw : Winner x a l q) (h : Accuracy x ε) (hs : Separated x) :
    Matches x a l q ε := by
  have hz := hw.best h hs
  have he := (coords_eq x h.ready.positive hw.1 hw.2.1 hw.2.2.1).2
  obtain ⟨hd, hv, hm⟩ := hz.bounds h.ready hs.control
  rw [he] at hv
  have hg : |(gain x a l q - baseline x) - (scan x a)^2 / 2| ≤ 2 * ε := by
    obtain ⟨hu, hv⟩ := abs_le.mp hv
    obtain ⟨hy, hz⟩ := abs_le.mp h.error
    exact abs_le.mpr ⟨by linarith, by linarith⟩
  refine ⟨?_, fun t ht ↦ hm _ (mem_image_of_mem exp ht), hg, hd, ?_, ?_⟩
  · obtain ⟨t, ht, he⟩ := hz.1
    rwa [← he, log_exp]
  · have he' := square_error hd (hs.control.2 a hz.1) hg
    have ha := hw.1
    have hi := info_pos
    simp only [coords, mul_pow, sq_sqrt (show 0 ≤ n * info / a by positivity)] at he'
    convert he' using 3
    ring
  have hh := hz.above h hs
  rw [he] at hh
  have hb : 4 * ε < (scan x a)^2 := by
    linarith [h.gap, (abs_le.mp hg).2, h.ready.small]
  have hm' : 0 < (coords n a l q).2 * scan x a := by
    nlinarith [sq_nonneg ((coords n a l q).1 - bulk x), sq_nonneg (coords n a l q).2]
  change 0 < sqrt (n * info / a) * (q - 1) * scan x a at hm'
  rw [mul_assoc] at hm'
  exact pos_of_mul_pos_right hm' (sqrt_nonneg _)

/-- One vanishing deterministic error works for every sample on the
specified event and for all ordinary maximizing choices. -/
theorem reduction :
    ∃ err : ℕ → ℝ, Tendsto err atTop (𝓝 0) ∧
      Tendsto (fun n ↦ shapeError n (err n)) atTop (𝓝 0) ∧
      ∀ᶠ n in atTop, ∀ x : Fin n → ℝ, Separated x →
        (∃ a l q : ℝ, Winner x a l q) ∧
        ∀ a l q : ℝ, Winner x a l q → Matches x a l q (err n) := by
  obtain ⟨err, he, hq, hh⟩ := accuracy
  refine ⟨err, he, hq, ?_⟩
  filter_upwards [hh] with n hn x hx
  have h := hn x hx.control
  obtain ⟨a, z, hz⟩ := h.ready.exists_best hx.control
  exact ⟨⟨a, _, _, hz.winner h hx⟩, fun _ _ _ hw ↦ hw.matches h hx⟩

end
end Asymptotics.GenBetaRidge
end
