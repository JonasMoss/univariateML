module

public import UnivariateML.Family.FellerParetoScores
public import UnivariateML.Family.FellerParetoMoments
import UnivariateML.Family.FellerParetoExpansion
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The normal end of the held-threshold Feller–Pareto scores

We take limits along a sequence with power tending to zero and shape fraction
tending to u. The remainders are uniform even at the two corners.

## Deviations

The zero-power edge is reduced to a single possible point.
It does not decide finiteness at the remaining central point.
-/

@[expose] public section

namespace UnivariateML.FellerParetoNormal
open Real Filter Topology Set FellerParetoScores FellerParetoMoments FellerParetoExpansion
noncomputable section

variable {n : ℕ} {X Y : Fin n → ℝ} {a m b G : ℝ}

private lemma avg_lim {Z : ℕ → Fin n → ℝ}
    (h : ∀ i, Tendsto (fun k ↦ Z k i) atTop (𝓝 (Y i))) :
    Tendsto (fun k ↦ avg (Z k)) atTop (𝓝 (avg Y)) :=
  (tendsto_finsetSum Finset.univ fun i _ ↦ h i).div_const _

private lemma shape_eq (ha : 0 < a) (hb : b ≠ 0) (hX : avg X = 0)
    (hs : -avg (fun i ↦ log (1 + b * (a * X i))) =
      U (|b| * (a ^ 2 * G)) - U (|b| * (a ^ 2 * ((1 - |b|) * G)))) :
    shape a b G (moment X 2) (moment X 3) (moment X 4) =
    gapError a |b| G - gapError a |b| ((1 - |b|) * G) -
      avg (fun i ↦ logError a b (X i)) := by
  have hl (x : ℝ) : logError a b x =
      (a ^ 4 * b ^ 2)⁻¹ * (a * b * x - log (1 + b * (a * x)) -
      ((a * b) ^ 2 / 2) * x ^ 2 + ((a * b) ^ 3 / 3) * x ^ 3 -
      ((a * b) ^ 4 / 4) * x ^ 4) := by
    unfold logError
    rw [show b * (a * x) = a * b * x by ring]
    ring
  have hg (x : ℝ) : Gamma.scoreGap (1 / x) = U x := by
    rw [Gamma.scoreGap, U, one_div, log_inv]
  simp only [hl, avg_mul, avg_add, avg_sub, hX, gapError, hg]
  rw [neg_eq_iff_eq_neg.mp hs]
  change shape a b G (moment X 2) (moment X 3) (moment X 4) = _
  unfold shape moment avg
  rw [sq_abs]
  field_simp
  rcases le_total 0 b with h | h
  · rw [abs_of_nonneg h]; ring
  · rw [abs_of_nonpos h]; ring

private def tailTerm (a m x : ℝ) : ℝ :=
  -((1 - m) ^ 4 - (-m) ^ 4) * x ^ 4 / 4 -
    (1 - m) ^ 2 * logError a (1 - m) x + (-m) ^ 2 * logError a (-m) x

private lemma log_eq (ha : 0 < a) (hm : m ∈ Ioo (0 : ℝ) 1) (x : ℝ) :
    log (1 + (1 - m) * (a * x)) - log (1 - m * (a * x)) =
      a * x - (a ^ 2 * (1 - 2 * m) / 2) * x ^ 2 +
        (a ^ 3 * (1 - 3 * m * (1 - m)) / 3) * x ^ 3 + a ^ 4 * tailTerm a m x := by
  have h (b : ℝ) (hb : b ≠ 0) :
      log (1 + b * (a * x)) = a * b * x - (a * b * x) ^ 2 / 2 +
      (a * b * x) ^ 3 / 3 - (a * b * x) ^ 4 / 4 - a ^ 4 * b ^ 2 * logError a b x := by
    unfold logError
    dsimp only
    rw [mul_div_cancel₀ _ (by positivity), show b * (a * x) = a * b * x by ring]
    ring
  have h' := h (-m) (neg_ne_zero.mpr hm.1.ne')
  rw [neg_mul, ← sub_eq_add_neg] at h'
  rw [h (1 - m) (sub_pos.mpr hm.2).ne', h', tailTerm]
  ring

private lemma odds_eq (ha : 0 < a) (hX : avg X = 0) {C : ℝ} {Z : Fin n → ℝ}
    (hg : avg (fun i ↦ X i * Y i) = G)
    (he : ∀ i, a * Y i + C = a * X i - (a ^ 2 * (1 - 2 * m) / 2) * X i ^ 2 +
      (a ^ 3 * (1 - 3 * m * (1 - m)) / 3) * X i ^ 3 + a ^ 4 * Z i) :
    odds a m G (moment X 2) (moment X 3) (moment X 4) =
      a * avg (fun i ↦ X i * Z i) := by
  have h (i : Fin n) : a * (X i * Y i) + C * X i = a * X i ^ 2 -
      (a ^ 2 * (1 - 2 * m) / 2) * X i ^ 3 +
      (a ^ 3 * (1 - 3 * m * (1 - m)) / 3) * X i ^ 4 + a ^ 4 * (X i * Z i) := by
    linear_combination X i * he i
  have hh := congrArg avg (funext h)
  simp only [avg_add, avg_sub, avg_mul, hg, hX, mul_zero, add_zero] at hh
  change a * G = a * moment X 2 - (a ^ 2 * (1 - 2 * m) / 2) * moment X 3 +
    (a ^ 3 * (1 - 3 * m * (1 - m)) / 3) * moment X 4 + a ^ 4 * avg (fun i ↦ X i * Z i) at hh
  unfold odds
  linear_combination (norm := (field_simp; ring)) hh / a ^ 3

private def correction (a m x z : ℝ) : ℝ :=
  (1 - 2 * m) / 2 * x ^ 2 - a * ((1 - 3 * m * (1 - m)) / 3) * x ^ 3 - a ^ 2 * z

private lemma shift_eq (hn : 0 < n) (ha : 0 < a) (hX : avg X = 0) (hY : avg Y = 0)
    {C : ℝ} {Z : Fin n → ℝ}
    (he : ∀ i, a * Y i + C = a * X i - (a ^ 2 * (1 - 2 * m) / 2) * X i ^ 2 +
      (a ^ 3 * (1 - 3 * m * (1 - m)) / 3) * X i ^ 3 + a ^ 4 * Z i) (i : Fin n) :
    (X i - Y i) / a = correction a m (X i) (Z i) -
      avg (fun j ↦ correction a m (X j) (Z j)) := by
  have h (j : Fin n) : a * X j - a * Y j - C = a ^ 2 * correction a m (X j) (Z j) := by
    unfold correction
    linear_combination -he j
  have hh := congrArg avg (funext h)
  simp only [avg_sub, avg_mul, avg_const hn, hX, hY, mul_zero] at hh
  linear_combination (norm := (field_simp; ring)) (h i - hh) / a ^ 2

private lemma log_shift {y c : ℝ} (hm : m ∈ Ioo (0 : ℝ) 1) :
    log (1 + (1 - m) * T y c a m) - log (1 - m * T y c a m) =
      a * (y - c) - log m + log (1 - m) := by
  have hm₀ := hm.1
  have hm₁ := sub_pos.mpr hm.2
  have hl : 1 + (1 - m) * T y c a m = t y c a / m := by
    unfold T
    field_simp
    ring
  have hr : 1 - m * T y c a m = (1 - t y c a) / (1 - m) := by
    unfold T
    field_simp
    ring
  have ht : 0 < t y c a := Real.sigmoid_pos _
  have ht' : t y c a < 1 := Real.sigmoid_lt_one _
  rw [hl, hr, log_div ht.ne' hm₀.ne', log_div (sub_pos.mpr ht').ne' hm₁.ne',
    ← log_odds y c a]
  ring

private lemma shape_lim {a b G : ℕ → ℝ} {B V : ℝ} {X : ℕ → Fin n → ℝ}
    (ha : Tendsto a atTop (𝓝 0)) (hap : ∀ k, 0 < a k)
    (hb : Tendsto b atTop (𝓝 B)) (hbp : ∀ k, b k ≠ 0) (hb' : ∀ k, |b k| < 1)
    (hG : Tendsto G atTop (𝓝 V)) (hV : 0 < V)
    (hX : ∀ i, Tendsto (fun k ↦ X k i) atTop (𝓝 (Y i))) (hc : ∀ k, avg (X k) = 0)
    (hs : ∀ k, -avg (fun i ↦ log (1 + b k * (a k * X k i))) =
      U (|b k| * (a k ^ 2 * G k)) - U (|b k| * (a k ^ 2 * ((1 - |b k|) * G k)))) :
    Tendsto (fun k ↦ shape (a k) (b k) (G k)
      (moment (X k) 2) (moment (X k) 3) (moment (X k) 4)) atTop (𝓝 0) := by
  have hpos := hG.eventually (lt_mem_nhds hV)
  have h₀ := Eventually.of_forall hap (f := atTop)
  have h₁ := Eventually.of_forall (f := atTop) (fun k ↦ abs_pos.mpr (hbp k))
  have h₂ := gapError_tendsto ha hb.abs hG h₀ h₁ hpos
  have h₃ := gapError_tendsto ha hb.abs ((hb.abs.const_sub 1).mul hG) h₀ h₁
    (hpos.mono fun k hk ↦ mul_pos (sub_pos.mpr (hb' k)) hk)
  have hl := (tendsto_finsetSum Finset.univ (fun i _ ↦
    logError_tendsto ha hb (hX i) h₀ (Eventually.of_forall hbp))).div_const (n : ℝ)
  have h := (h₂.sub h₃).sub hl
  simp only [Finset.sum_const_zero, zero_div, sub_zero] at h
  exact h.congr' (Eventually.of_forall fun k ↦
    (shape_eq (hap k) (hbp k) (hc k) (hs k)).symm)

private lemma tail_lim {a m x : ℕ → ℝ} {u y : ℝ}
    (ha : Tendsto a atTop (𝓝 0)) (hap : ∀ k, 0 < a k)
    (hm : Tendsto m atTop (𝓝 u)) (hmp : ∀ k, m k ∈ Ioo (0 : ℝ) 1)
    (hx : Tendsto x atTop (𝓝 y)) :
    Tendsto (fun k ↦ tailTerm (a k) (m k) (x k)) atTop
      (𝓝 (-((1 - u) ^ 4 - (-u) ^ 4) * y ^ 4 / 4)) := by
  have hl := logError_tendsto ha (hm.const_sub 1) hx (Eventually.of_forall hap)
    (Eventually.of_forall fun k ↦ (sub_pos.mpr (hmp k).2).ne')
  have hr := logError_tendsto ha hm.neg hx (Eventually.of_forall hap)
    (Eventually.of_forall fun k ↦ neg_ne_zero.mpr (hmp k).1.ne')
  have ht := (((((hm.const_sub 1).pow 4).sub (hm.neg.pow 4)).neg.mul (hx.pow 4)).div_const 4)
  simpa only [mul_zero, sub_zero, add_zero] using!
    (ht.sub (((hm.const_sub 1).pow 2).mul hl)).add ((hm.neg.pow 2).mul hr)

/-- Along stationary points approaching zero power, any limiting fraction
equals one half, and the log-excess sample matches the third and fourth
central moments of a normal distribution of the same variance. -/
theorem necessary (hn : 0 < n) {y : Fin n → ℝ} {c a p q : ℕ → ℝ} {u : ℝ}
    (hV : 0 < moment (fun i ↦ y i - avg y) 2)
    (ha : Tendsto a atTop (𝓝 0)) (hap : ∀ k, 0 < a k)
    (hp : ∀ k, 0 < p k) (hq : ∀ k, 0 < q k)
    (hm : Tendsto (fun k ↦ p k / (p k + q k)) atTop (𝓝 u))
    (hs : ∀ k, Scores y (c k) (a k) (p k) (q k)) :
    let Y := fun i ↦ y i - avg y
    moment Y 3 = 0 ∧ moment Y 4 = 3 * moment Y 2 ^ 2 ∧ u = 1 / 2 := by
  intro Y
  let m := fun k ↦ p k / (p k + q k)
  let X := fun k i ↦ (a k)⁻¹ * T (y i) (c k) (a k) (m k)
  let G := fun k ↦ avg (fun i ↦ X k i * Y i)
  let Z := fun k i ↦ tailTerm (a k) (m k) (X k i)
  change Tendsto m atTop (𝓝 u) at hm
  have hmp (k) : m k ∈ Ioo (0 : ℝ) 1 :=
    ⟨div_pos (hp k) (add_pos (hp k) (hq k)),
      (div_lt_one (add_pos (hp k) (hq k))).mpr (lt_add_of_pos_right _ (hq k))⟩
  have hY : avg Y = 0 := by simp only [Y, avg_sub, avg_const hn, sub_self]
  have hc (k) : avg (X k) = 0 := by
    unfold X m
    rw [avg_mul, T_centered hn (hs k), mul_zero]
  have hT (k i) : a k * X k i = T (y i) (c k) (a k) (m k) :=
    mul_inv_cancel_left₀ (hap k).ne' _
  have hg (k) : a k ^ 2 * G k = g y (c k) (a k) (m k) := by
    unfold G g
    rw [sq, mul_assoc, ← avg_mul (a k)]
    simp only [← mul_assoc, hT, Y]
  have hX (i) : Tendsto (fun k ↦ X k i) atTop (𝓝 (Y i)) := by
    obtain ⟨L, hL⟩ := (Set.finite_range y).bddBelow
    obtain ⟨B, hB⟩ := (Set.finite_range y).bddAbove
    let D := |B - L| + 1
    have hD : 0 < D := by unfold D; positivity
    have hy (j) : y j ∈ Icc L B := ⟨hL (mem_range_self j), hB (mem_range_self j)⟩
    have hspan : B - L ≤ D := (le_abs_self _).trans (le_add_of_nonneg_right zero_le_one)
    have ht := (ha.const_mul 3).mul_const (D ^ 2)
    have ht' := ha.mul_const D
    simp only [zero_mul, mul_zero] at ht ht'
    apply tendsto_iff_norm_sub_tendsto_zero.mpr
    apply squeeze_zero_norm' _ ht
    filter_upwards [ht'.eventually (gt_mem_nhds (by norm_num : (0 : ℝ) < 1 / 100))]
      with k hk
    rw [norm_norm, Real.norm_eq_abs, ← mul_le_mul_iff_right₀ (hap k)]
    have h := ((hs k).small_power hn (hap k) (hp k) (hq k) hy hspan hD hk.le).1 i
    calc
      _ = |a k * (X k i - Y i)| := by rw [abs_mul, abs_of_pos (hap k)]
      _ ≤ 3 * (a k * D) ^ 2 := by rw [mul_sub, hT]; exact h
      _ = _ := by ring
  have hG : Tendsto G atTop (𝓝 (moment Y 2)) := by
    have h := avg_lim (Z := fun k i ↦ X k i * Y i) (Y := fun i ↦ Y i * Y i)
      (fun i ↦ (hX i).mul_const (Y i))
    simpa only [← sq] using! h
  have he (k i) : a k * Y i + (a k * (avg y - c k) - log (m k) + log (1 - m k)) =
      a k * X k i - (a k ^ 2 * (1 - 2 * m k) / 2) * X k i ^ 2 +
      (a k ^ 3 * (1 - 3 * m k * (1 - m k)) / 3) * X k i ^ 3 + a k ^ 4 * Z k i := by
    unfold Z
    rw [← log_eq (hap k) (hmp k), hT, log_shift (hmp k)]
    unfold Y
    ring
  let z := fun i ↦ -((1 - u) ^ 4 - (-u) ^ 4) * Y i ^ 4 / 4
  have hz (i) : Tendsto (fun k ↦ Z k i) atTop (𝓝 (z i)) :=
    tail_lim ha hap hm hmp (hX i)
  have hw (i) : Tendsto (fun k ↦ correction (a k) (m k) (X k i) (Z k i))
      atTop (𝓝 ((1 - 2 * u) / 2 * Y i ^ 2)) := by
    have h₁ := (((hm.const_mul 2).const_sub 1).div_const 2).mul ((hX i).pow 2)
    have h₂ := (ha.mul ((((hm.const_mul 3).mul (hm.const_sub 1)).const_sub 1).div_const 3)).mul
      ((hX i).pow 3)
    simpa only [zero_mul, zero_pow (by decide : 2 ≠ 0), sub_zero] using!
      (h₁.sub h₂).sub ((ha.pow 2).mul (hz i))
  have hr (k) := (residuals_iff hn (hp k) (hq k) (hs k).mean (hs k).power).mpr (hs k)
  refine obstruction hV ha (Eventually.of_forall hap) hm (Eventually.of_forall hmp)
    hX ?_ hG ?_ ?_ ?_
  · intro i
    have h := (hw i).sub (avg_lim (Z := fun k j ↦ correction (a k) (m k) (X k j) (Z k j))
      (Y := fun j ↦ (1 - 2 * u) / 2 * Y j ^ 2) hw)
    rw [avg_mul, ← mul_sub] at h
    exact h.congr' (Eventually.of_forall fun k ↦
      (shift_eq hn (hap k) (hc k) hY (Z := Z k) (he k) i).symm)
  · refine shape_lim ha hap (hm.const_sub 1) (fun k ↦ (sub_pos.mpr (hmp k).2).ne')
      (fun k ↦ ?_) hG hV hX hc ?_
    · rw [abs_of_pos (sub_pos.mpr (hmp k).2)]
      exact sub_lt_self _ (hmp k).1
    · intro k
      simp only [hT, abs_of_pos (sub_pos.mpr (hmp k).2), sub_sub_cancel]
      rw [mul_left_comm (a k ^ 2) (m k), hg, ← mul_assoc, mul_comm (1 - m k) (m k)]
      exact (hr k).1
  · refine shape_lim ha hap hm.neg (fun k ↦ neg_ne_zero.mpr (hmp k).1.ne')
      (fun k ↦ ?_) hG hV hX hc ?_
    · simpa only [abs_neg, abs_of_pos (hmp k).1] using (hmp k).2
    · intro k
      simp only [hT, neg_mul, ← sub_eq_add_neg, abs_neg, abs_of_pos (hmp k).1]
      rw [mul_left_comm (a k ^ 2) (1 - m k), hg, ← mul_assoc]
      exact (hr k).2
  · have h := ha.mul (avg_lim (Z := fun k i ↦ X k i * Z k i)
      (Y := fun i ↦ Y i * z i) fun i ↦ (hX i).mul (hz i))
    rw [zero_mul] at h
    exact h.congr' (Eventually.of_forall fun k ↦
      (odds_eq (hap k) (hc k) (Z := Z k) (G := G k) rfl (he k)).symm)


open FellerParetoComponents GB4Failure GB4FellerPareto

private lemma variance_pos {y : Fin n → ℝ} (hn : 0 < n)
    {c a p q : ℝ} (h : Scores y c a p q) :
    0 < moment (fun i ↦ y i - avg y) 2 := by
  have he : ∃ i, y i - avg y ≠ 0 := by
    by_contra! hh
    have h' := h.power
    have h₀ : cov y c a = 0 := by simp only [cov, hh, mul_zero]; simp [avg]
    simp [h₀] at h'
  obtain ⟨i, hi⟩ := he
  exact div_pos (Finset.sum_pos' (fun _ _ ↦ sq_nonneg _)
    ⟨i, Finset.mem_univ _, sq_pos_of_ne_zero hi⟩) (by exact_mod_cast hn)

/-- The intersection of the closure of the physical stationary set in
the two-coordinate chart with the zero-power edge is contained in one point. -/
theorem closure_zero (hn : 0 < n) {x : Fin n → ℝ} {threshold u : ℝ}
    (hx : ∀ i, threshold < x i)
    (h : (0, u) ∈ closure (coordinates '' stationary x threshold)) :
    let y := logExcess x threshold
    let Y := fun i ↦ y i - avg y
    moment Y 3 = 0 ∧ moment Y 4 = 3 * moment Y 2 ^ 2 ∧ u = 1 / 2 := by
  obtain ⟨s, hs, ht⟩ := mem_closure_iff_seq_limit.mp h
  choose z hz he using hs
  have ha (k) : 0 < (z k).2.1 := (hz k).1.2.1
  have hp (k) : 0 < (z k).2.2.1 := (hz k).1.2.2.1
  have hq (k) : 0 < (z k).2.2.2 := (hz k).1.2.2.2
  have H (k) := (stationary_iff hn hx (c := (z k).1) (ha k) (hp k) (hq k)).mp (hz k)
  rw [← funext he] at ht
  exact necessary hn (variance_pos hn (H 0)) ht.fst_nhds ha hp hq ht.snd_nhds H


/-- For the global cover only positive powers and the exceptional central point
need consideration. There is no zero-power obligation for a sample failing
either moment identity. -/
theorem finite_of_reduced_cover (hn : 0 < n) {x : Fin n → ℝ} {threshold : ℝ}
    (hx : ∀ i, threshold < x i) (A : ℝ)
    (ha : ∀ z ∈ stationary x threshold, z.2.1 ≤ A)
    (hl : let y := logExcess x threshold
          let Y := fun i ↦ y i - avg y
          let K := Icc (0 : ℝ) A ×ˢ Icc (0 : ℝ) 1
          ∀ z ∈ K, (0 < z.1 ∨
            (moment Y 3 = 0 ∧ moment Y 4 = 3 * moment Y 2 ^ 2 ∧ z.2 = 1 / 2)) →
            ∃ U ∈ 𝓝[K] z, ComponentCover.pieces (stationary x threshold) coordinates U) :
    (connectedComponentIn (stationary x threshold) '' stationary x threshold).Finite := by
  apply finite_of_local_pieces x threshold A ha
  intro K z hz
  by_cases hc : z ∈ closure (coordinates '' stationary x threshold)
  · apply hl z hz
    rcases lt_or_eq_of_le hz.1.1 with hp | hp
    · exact Or.inl hp
    · exact Or.inr (closure_zero hn hx (u := z.2) (by rwa [hp, Prod.mk.eta]))
  · refine ⟨(closure (coordinates '' stationary x threshold))ᶜ,
      mem_nhdsWithin_of_mem_nhds (isClosed_closure.isOpen_compl.mem_nhds hc),
      ∅, finite_empty, by simp, ?_⟩
    exact fun _ h ↦ (h.2 (subset_closure (mem_image_of_mem _ h.1))).elim

end
end UnivariateML.FellerParetoNormal
