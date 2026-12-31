module

public import UnivariateML.Generic.GQuantile

/-!
# Tukey g-and-h

The graph includes the one-sided transformation at h = 0, g ≠ 0. All proofs
use actual finite normal coordinates. A spike is available even when one of
the four parameters is held.

## Deviations

Likelihoods omit the constant −n log(2π)/2. These results do not classify
every multiple-hold problem.
-/

@[expose] public section

namespace UnivariateML.Gandh

open Real Set GQuantile

noncomputable section

def base (g z : ℝ) : ℝ := if g = 0 then z else (exp (g*z) - 1) / g

def shape (g : ℝ) : Shape where
  B := base g
  D z := exp (g*z)
  L z := z ^ 2/2
  P z := z

theorem deriv_B (g z : ℝ) :
    HasDerivAt (shape g).B ((shape g).D z) z := by
  change HasDerivAt (fun y ↦ base g y) (exp (g*z)) z
  by_cases hg : g = 0
  · simpa [base, hg] using hasDerivAt_id' z
  · simp only [base, hg, ↓reduceIte]
    convert ((((hasDerivAt_id' z).const_mul g).exp.sub_const 1).div_const g) using 1
    field_simp

theorem deriv_L (g z : ℝ) : HasDerivAt (shape g).L ((shape g).P z) z := by
  convert ((hasDerivAt_id' z).pow 2).div_const 2 using 1 <;> try rfl
  simp [shape]

theorem regular (g : ℝ) : Regular (shape g) := by
  have hb : StrictMono (base g) := by
    apply strictMono_of_deriv_pos
    intro z
    have hd : HasDerivAt (base g) (exp (g*z)) z := deriv_B g z
    rw [hd.deriv]
    exact exp_pos _
  have hz : base g 0 = 0 := by simp [base]
  constructor
  · exact continuous_iff_continuousAt.mpr fun z ↦ (deriv_B g z).continuousAt
  · exact continuous_iff_continuousAt.mpr fun z ↦ (deriv_L g z).continuousAt
  · dsimp [shape]; fun_prop
  · exact continuous_id
  · exact (hb (by norm_num : (-1 : ℝ) < 0)).trans_eq hz
  · exact hz.symm.trans_lt (hb zero_lt_one)
  · exact hz
  · simp [shape]
  · simp [shape]
  · norm_num [shape]
  · intro z hz'
    dsimp [shape]
    nlinarith [hz'.1, hz'.2]
  · norm_num [shape]
  · exact fun _ ↦ exp_pos _
  · intro z
    rcases le_total z 0 with h|h
    · exact mul_nonneg_of_nonpos_of_nonpos h ((hb.monotone h).trans_eq hz)
    · exact mul_nonneg h (hz.symm.trans_le (hb.monotone h))

theorem increasing (g μ : ℝ) {σ h : ℝ} (hσ : 0 < σ) (hh : 0 ≤ h) :
    StrictMono (forward (shape g) μ σ h) :=
  strict (regular g) (deriv_B g) (deriv_L g) μ hσ hh

variable {n : ℕ}

theorem held_median_skew (x : Fin n → ℝ) (j : Fin n) (g : ℝ) :
    ¬ BddAbove (values shape x fun μ _ b _ ↦ μ = x j ∧ b = g) :=
  collapse (regular g) x j fun _ _ ↦ ⟨rfl, rfl⟩

theorem held_skew (hn : 0 < n) (x : Fin n → ℝ) (g : ℝ) :
    ¬ BddAbove (values shape x fun _ _ b _ ↦ b = g) :=
  collapse (regular g) x ⟨0, hn⟩ fun _ _ ↦ rfl

theorem all_free (hn : 0 < n) (x : Fin n → ℝ) :
    ¬ BddAbove (values shape x fun _ _ _ _ ↦ True) :=
  collapse (regular 0) x ⟨0, hn⟩ fun _ _ ↦ trivial

theorem at_median (x : Fin n → ℝ) (j : Fin n) (hc : ∀ i, x i = x j)
    (g : ℝ) {h : ℝ} (hh : 0 ≤ h) :
    ¬ BddAbove (values shape x fun μ _ b c ↦ μ = x j ∧ b = g ∧ c = h) :=
  constant (regular g) x j hc hh fun _ ↦ ⟨rfl, rfl, rfl⟩

/-- At a graph point the potentially large exp(gz) is absorbed by g(x−μ). -/
private theorem at_root {g h z μ σ y : ℝ} (hg : 0 < g)
    (hy : forward (shape g) μ σ h z = y) :
    jac (shape g) σ h z =
      σ * exp (h * (z ^ 2 / 2)) + (g + h*z) * (y-μ) := by
  rw [← hy]
  simp [forward, jac, shape, base, hg.ne']
  field_simp
  ring

private theorem right_bound {g R h : ℝ} (hg : 0 < g) (hR : 1 ≤ R) (hh : 0 ≤ h) :
    R - 1 ≤ exp (-g) * exp (h * (R ^ 2/2)) * base g R := by
  have hp : 0 < R := by linarith
  have hn : 0 ≤ base g R := by
    simp only [base, hg.ne', ↓reduceIte]
    exact div_nonneg (sub_nonneg.mpr (one_le_exp_iff.mpr (mul_pos hg hp).le)) hg.le
  calc
    R - 1 ≤ exp (-g) * base g R := by
      simp only [base, hg.ne', ↓reduceIte]
      rw [← mul_div_assoc, le_div_iff₀ hg, mul_sub, ← exp_add, mul_one]
      linarith [add_one_le_exp (-g + g*R), exp_le_one_iff.mpr (neg_nonpos.mpr hg.le)]
    _ ≤ _ := mul_le_mul_of_nonneg_right
      (le_mul_of_one_le_right (exp_pos _).le (one_le_exp_iff.mpr (by positivity))) hn

/-- Holding h still leaves a spike at the minimum, via g=t² and σ=exp(−t²). -/
theorem held_tail_min {x : Fin n → ℝ} (j : Fin n) (hj : ∀ i, x j ≤ x i)
    {h : ℝ} (hh : 0 ≤ h) :
    ¬ BddAbove (values shape x fun μ _ _ c ↦ μ = x j ∧ c = h) := by
  obtain ⟨m, _, hm⟩ := Finset.exists_max_image Finset.univ x ⟨j, Finset.mem_univ _⟩
  let R := x m - x j + 1
  have hr : 1 ≤ R := by unfold R; linarith [hj m]
  have hr0 : 0 < R := by linarith
  let A := exp (h * (R ^ 2 / 2)) + (1 + h*R) * R
  have ha : 0 < A := by unfold A; positivity
  let K := |R ^ 2| + |log A| + 2
  refine spike _ j (show (0 : ℝ) < 1 by norm_num) K ?_
  intro t ht
  let g := t ^ 2
  have hg : 1 ≤ g := one_le_pow₀ ht
  have hg0 : 0 < g := by linarith
  let f := forward (shape g) (x j) (exp (-g)) h
  have cf : Continuous f :=
    continuous_const.add ((continuous_const.mul
      (continuous_const.mul (regular g).contL).rexp).mul (regular g).contB)
  have hex (i : Fin n) : ∃ z ∈ Icc 0 R, f z = x i := by
    refine intermediate_value_Icc hr0.le cf.continuousOn ?_
    constructor
    · simpa [f, forward, shape, base] using hj i
    · change x i ≤ x j + exp (-g) * exp (h * (R ^ 2 / 2)) * base g R
      have hb := right_bound hg0 hr hh
      have hi : x i ≤ x j + (R-1) := by
        unfold R
        linarith [hm i (Finset.mem_univ _)]
      exact hi.trans (by gcongr)
  choose z hz hx using hex
  have hz0 : z j = 0 := by
    apply (increasing g (x j) (exp_pos (-g)) hh).injective
    change f _ = f _
    rw [hx j]
    simp [f, forward, shape, base]
  have hp (i : Fin n) := (regular g).positive (exp_pos (-g)) hh (z i)
  refine ⟨fun i ↦ score (shape g) (exp (-g)) h (z i),
    ⟨x j, exp (-g), g, h, z, ⟨rfl, rfl⟩, exp_pos _, hh, hx, hp, rfl⟩, ?_, ?_⟩
  · change _ ≤ score (shape g) (exp (-g)) h (z j)
    rw [hz0, score, (regular g).at_zero, log_exp]
    have hK : 0 ≤ K := by unfold K; positivity
    have htg : 0 ≤ t := by linarith
    unfold g
    linarith [mul_nonneg hK htg]
  · intro i
    have hi : z i ^ 2 ≤ R ^ 2 := pow_le_pow_left₀ (hz i).1 (hz i).2 2
    refine score_bound _ ht hi (hp i) ?_ ha
    rw [at_root hg0 (hx i)]
    have hb : exp (-g) * exp (h * (z i ^ 2 / 2)) ≤ exp (h * (R ^ 2/2)) * g := by
      rw [mul_comm _ g]
      exact mul_le_mul ((exp_le_one_iff.mpr (neg_nonpos.mpr hg0.le)).trans hg)
        (exp_le_exp.mpr (by gcongr)) (exp_pos _).le hg0.le
    have hd : x i - x j ≤ R := by unfold R; linarith [hm i (Finset.mem_univ _)]
    have hn : 0 ≤ h * R := mul_nonneg hh hr0.le
    have hl : g + h * z i ≤ (1 + h * R) * g := by
      linarith [mul_le_mul_of_nonneg_left (hz i).2 hh, le_mul_of_one_le_right hn hg]
    have hm' := mul_le_mul hl hd (sub_nonneg.mpr (hj i)) (by positivity)
    change _ ≤ A * g
    unfold A
    linarith

theorem held_tail (hn : 0 < n) (x : Fin n → ℝ) {h : ℝ} (hh : 0 ≤ h) :
    ¬ BddAbove (values shape x fun _ _ _ c ↦ c = h) := by
  obtain ⟨j, _, hj⟩ := Finset.exists_min_image Finset.univ x ⟨⟨0, hn⟩, Finset.mem_univ _⟩
  intro hb
  exact held_tail_min j (fun i ↦ hj i (Finset.mem_univ _)) hh
    (hb.mono (values_mono shape x fun _ _ _ _ h ↦ h.2))

private def cost (S r : ℝ) := S + (r + 1) + (r + 1 + 2 / r) ^ 2

private theorem cost_ge (S : ℝ) {r : ℝ} (hr : 0 ≤ r) : S ≤ cost S r := by
  unfold cost
  linarith [sq_nonneg (r + 1 + 2 / r)]

private theorem endpoint_score {g t σ S : ℝ} (ht : 1 ≤ t) (hg : g ^ 2 = t ^ 2)
    (hs : 0 < σ) (hs' : σ ≤ S * t) :
    t ^ 2 / 2 - S * t ≤ score (shape g) σ 0 (log (exp (-(t ^ 2))) / g) := by
  have ht0 : 0 < t := by linarith
  have hg0 : g ≠ 0 := by
    intro he
    rw [he] at hg
    nlinarith
  simp only [score, jac, shape, log_exp, zero_mul, exp_zero, mul_one, add_zero,
    mul_div_cancel₀ _ hg0, log_mul hs.ne' (exp_pos _).ne', div_pow, hg]
  have hq : (-(t ^ 2)) ^ 2 / t ^ 2 = t ^ 2 := by field_simp
  rw [hq]
  linarith [log_le_sub_one_of_pos hs]

private theorem inner_score {g t σ S r w : ℝ} (ht : 1 ≤ t) (hg : g ^ 2 = t ^ 2)
    (hs : 0 < σ) (hs' : σ ≤ S * t) (hr : 0 < r) (hw : 1 / 2 ≤ w) (hw' : w ≤ t) :
    -(cost S r * t) ≤ score (shape g) σ 0 (log (exp (-(t ^ 2)) + w*r) / g) := by
  have ht0 : 0 < t := by linarith
  have hg0 : g ≠ 0 := by intro he; rw [he] at hg; nlinarith
  let d := exp (-(t ^ 2)) + w*r
  have hd : r / 2 ≤ d := by
    unfold d
    linarith [exp_pos (-(t ^ 2)), mul_le_mul_of_nonneg_right hw hr.le]
  have hd' : d ≤ (r + 1) * t := by
    unfold d
    linarith [exp_le_one_iff.mpr (neg_nonpos.mpr (sq_nonneg t)),
      mul_le_mul_of_nonneg_right hw' hr.le]
  have hd0 : 0 < d := lt_of_lt_of_le (by positivity) hd
  have hl : log d ≤ (r+1)*t := by linarith [log_le_sub_one_of_pos hd0]
  have hm : -log d ≤ 2/r := by
    have he := log_le_sub_one_of_pos (inv_pos.mpr hd0)
    rw [log_inv] at he
    have hq : d⁻¹ ≤ 2/r := by
      rw [← one_div, div_le_div_iff₀ hd0 hr]
      linarith
    linarith
  let B := r+1+2/r
  have hu : (log d) ^ 2 ≤ (B*t) ^ 2 := by
    apply sq_le_sq.mpr
    rw [abs_of_pos (show 0 < B*t by unfold B; positivity)]
    have hr2 : 0 < 2/r := by positivity
    have hrt : 0 ≤ r*t := by positivity
    unfold B
    exact abs_le.mpr ⟨by linarith [le_mul_of_one_le_right hr2.le ht],
      by linarith [mul_nonneg hr2.le ht0.le]⟩
  have hq : (log d / g) ^ 2 ≤ B ^ 2 := by
    rw [div_pow, hg, div_le_iff₀ (by positivity), ← mul_pow]
    exact hu
  change _ ≤ score (shape g) σ 0 (log d / g)
  simp only [score, jac, shape, zero_mul, exp_zero, mul_one, add_zero,
    mul_div_cancel₀ _ hg0, exp_log hd0, log_mul hs.ne' hd0.ne']
  change -((S + (r + 1) + B ^ 2) * t) ≤ _
  linarith [log_le_sub_one_of_pos hs, sq_nonneg B, le_mul_of_one_le_right (sq_nonneg B) ht]

/-- At h=0 it suffices to align an endpoint with a sample extreme.
For a nonzero skew g the inverse coordinate is log(1+g(x−μ)/σ)/g. -/
private theorem endpoint_spike (x : Fin n → ℝ) (j : Fin n) {H : Holds}
    (r : Fin n → ℝ) (hr : ∀ i, 0 ≤ r i) (hrj : r j = 0) (S : ℝ)
    (path : ∀ t : ℝ, 1 ≤ t → ∃ μ σ g w : ℝ, H μ σ g 0 ∧
      0 < σ ∧ σ ≤ S*t ∧ g ^ 2 = t ^ 2 ∧ 1 / 2 ≤ w ∧ w ≤ t ∧
      ∀ i, 1 + g * (x i - μ) / σ = exp (-(t ^ 2)) + w * r i) :
    ¬ BddAbove (values shape x H) := by
  obtain ⟨m, _, hm⟩ := Finset.exists_max_image Finset.univ
    (fun i ↦ cost S (r i)) ⟨j, Finset.mem_univ _⟩
  let C := cost S (r m)
  refine spike _ j (show (0 : ℝ) < 1 / 2 by norm_num) C ?_
  intro t ht
  obtain ⟨μ, σ, g, w, hH, hs, hs', hg, hw, hw', he⟩ := path t ht
  have ht0 : 0 < t := by linarith
  have hw0 : 0 < w := by linarith
  have hg0 : g ≠ 0 := by intro eq; rw [eq] at hg; nlinarith
  let d (i : Fin n) := exp (-(t ^ 2)) + w * r i
  let z (i : Fin n) := log (d i) / g
  have hx (i : Fin n) : forward (shape g) μ σ 0 (z i) = x i := by
    have hd : 0 < d i := add_pos_of_pos_of_nonneg (exp_pos _) (mul_nonneg hw0.le (hr i))
    simp only [forward, shape, base, z, zero_mul, exp_zero, mul_one, hg0, ↓reduceIte,
      mul_div_cancel₀ _ hg0, exp_log hd]
    unfold d
    rw [← he i]
    field_simp
    ring
  refine ⟨fun i ↦ score (shape g) σ 0 (z i),
    ⟨μ, σ, g, 0, z, hH, hs, le_rfl, hx,
      fun i ↦ (regular g).positive hs le_rfl (z i), rfl⟩, ?_, ?_⟩
  · simp only [z, d, hrj, mul_zero, add_zero]
    have hC : S ≤ C := cost_ge _ (hr m)
    linarith [endpoint_score ht hg hs hs', mul_le_mul_of_nonneg_right hC ht0.le]
  · intro i
    have hC : cost S (r i) ≤ C := hm i (Finset.mem_univ _)
    rcases (hr i).eq_or_lt with h|h
    · simp only [z, d, ← h, mul_zero, add_zero]
      linarith [endpoint_score ht hg hs hs', sq_nonneg t,
        mul_le_mul_of_nonneg_right (cost_ge S (hr m)) ht0.le]
    · exact (neg_le_neg (mul_le_mul_of_nonneg_right hC ht0.le)).trans
        (inner_score ht hg hs hs' h hw hw')

/-- Fixed positive scale, h held at zero. Place the smallest observation at
the short-tail mode and let g grow. -/
theorem held_scale_zero (hn : 0 < n) (x : Fin n → ℝ) {σ : ℝ} (hs : 0 < σ) :
    ¬ BddAbove (values shape x fun _ s _ h ↦ s = σ ∧ h = 0) := by
  obtain ⟨j, _, hj⟩ := Finset.exists_min_image Finset.univ x ⟨⟨0, hn⟩, Finset.mem_univ _⟩
  refine endpoint_spike x j (fun i ↦ (x i - x j) / σ)
    (fun i ↦ div_nonneg (sub_nonneg.mpr (hj i (Finset.mem_univ _))) hs.le)
    (by simp) σ ?_
  intro t ht
  have ht0 : 0 < t := by linarith
  refine ⟨x j + σ * (1 - exp (-(t ^ 2))) / t, σ, t, t, ⟨rfl, rfl⟩, hs,
    le_mul_of_one_le_right hs.le ht, rfl, by linarith, le_rfl, ?_⟩
  intro i
  field_simp
  ring

theorem held_scale (hn : 0 < n) (x : Fin n → ℝ) {σ : ℝ} (hs : 0 < σ) :
    ¬ BddAbove (values shape x fun _ s _ _ ↦ s = σ) := by
  intro hb
  exact held_scale_zero hn x hs (hb.mono (values_mono shape x fun _ _ _ _ h ↦ h.1))

/-- Fixed median, h held at zero. Use an extreme displacement of either sign
and choose g with the opposite sign. -/
theorem held_median_zero (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) :
    ¬ BddAbove (values shape x fun m _ _ h ↦ m = μ ∧ h = 0) := by
  obtain ⟨j, _, hj⟩ := Finset.exists_max_image Finset.univ (fun i ↦ |x i - μ|)
    ⟨⟨0, hn⟩, Finset.mem_univ _⟩
  let d := x j - μ
  have hmax (i : Fin n) : |x i - μ| ≤ |d| := hj i (Finset.mem_univ _)
  by_cases hd : d = 0
  · have hx (i : Fin n) : x i = μ := by
      have := hmax i
      rw [hd, abs_zero, abs_nonpos_iff] at this
      exact sub_eq_zero.mp this
    exact constant (regular 0) x j (fun i ↦ (hx i).trans (hx j).symm)
      (le_refl (0 : ℝ)) fun _ ↦ ⟨hx j, rfl⟩
  have hd0 : 0 < |d| := abs_pos.mpr hd
  let r (i : Fin n) := 1 - (x i - μ) / d
  have hr (i : Fin n) : 0 ≤ r i := by
    apply sub_nonneg.mpr
    refine (le_abs_self _).trans ?_
    rw [abs_div, div_le_iff₀ hd0, one_mul]
    exact hmax i
  refine endpoint_spike x j r hr (sub_eq_zero.mpr (div_self hd).symm) (2 * |d|) ?_
  intro t ht
  have ht0 : 0 < t := by linarith
  let w := 1 - exp (-(t ^ 2))
  have hw : 1 / 2 ≤ w := by
    have he : 2 ≤ exp (t ^ 2) := by linarith [one_le_pow₀ (n := 2) ht, add_one_le_exp (t ^ 2)]
    have hq : (exp (t ^ 2))⁻¹ ≤ 1 / 2 := by
      rw [← one_div, div_le_div_iff₀ (exp_pos _) (by norm_num)]
      linarith
    unfold w
    rw [exp_neg]
    linarith
  have hw0 : 0 < w := by linarith
  have hw1 : w ≤ t := by unfold w; linarith [exp_pos (-(t ^ 2))]
  refine ⟨μ, |d| * t / w, -(t * |d|) / d, w, ⟨rfl, rfl⟩, by positivity,
    ?_, ?_, hw, hw1, ?_⟩
  · rw [div_le_iff₀ hw0]
    linarith [mul_le_mul_of_nonneg_left hw (mul_pos hd0 ht0).le]
  · rw [div_pow, neg_sq, mul_pow, sq_abs, mul_div_cancel_right₀ _ (pow_ne_zero 2 hd)]
  · intro i
    rw [show exp (-(t ^ 2)) = 1 - w by unfold w; ring]
    unfold r
    field_simp
    ring

theorem held_median (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) :
    ¬ BddAbove (values shape x fun m _ _ _ ↦ m = μ) := by
  intro hb
  exact held_median_zero hn x μ (hb.mono (values_mono shape x fun _ _ _ _ h ↦ h.1))

end
end UnivariateML.Gandh
end
