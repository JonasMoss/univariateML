module

public import UnivariateML.Family.FellerParetoEntropy
public import UnivariateML.Family.FellerParetoFraction
public import UnivariateML.Family.FellerParetoNormal
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Upper power bound for the held-threshold Feller–Pareto stationary set

## Deviations

We take a subsequence along which the logistic sample converges. A direct
comparison of the shifted digamma increments replaces the Taylor expansion.
-/

@[expose] public section

namespace UnivariateML.FellerParetoHighPower
open Real Filter Topology Set FellerParetoScores
noncomputable section

variable {n : ℕ} {y b : Fin n → ℝ} {c a p q : ℕ → ℝ}

private lemma avg_lim {Z : ℕ → Fin n → ℝ}
    (h : ∀ i, Tendsto (fun k ↦ Z k i) atTop (𝓝 (b i))) :
    Tendsto (fun k ↦ avg (Z k)) atTop (𝓝 (avg b)) :=
  (tendsto_finsetSum Finset.univ fun i _ ↦ h i).div_const _

private lemma avg_pos (hn : 0 < n) {X : Fin n → ℝ} (hp : ∀ i, 0 ≤ X i)
    {j : Fin n} (hj : 0 < X j) : 0 < avg X :=
  div_pos (Finset.sum_pos' (fun i _ ↦ hp i) ⟨j, Finset.mem_univ _, hj⟩)
    (by exact_mod_cast hn)

private lemma cov_pos (hn : 0 < n)
    (hmono : ∀ i j, b i < b j → y i < y j) (hne : ∃ i j, b i < b j) :
    0 < avg (fun i ↦ b i * (y i - avg y)) := by
  obtain ⟨i,j,hij⟩ := hne
  have hp (k l) : 0 ≤ (b k - b l) * (y k - y l) := by
    rcases lt_trichotomy (b k) (b l) with h | h | h
    · exact mul_nonneg_of_nonpos_of_nonpos (sub_nonpos.mpr h.le)
        (sub_nonpos.mpr (hmono k l h).le)
    · simp [h]
    · exact mul_nonneg (sub_nonneg.mpr h.le) (sub_nonneg.mpr (hmono l k h).le)
  have h : 0 < avg (fun k ↦ avg (fun l ↦ (b k - b l) * (y k - y l))) :=
    avg_pos hn (fun k ↦ div_nonneg (Finset.sum_nonneg fun l _ ↦ hp k l) (by positivity))
      (j := j) (avg_pos hn (hp j) (j := i) (mul_pos (sub_pos.mpr hij)
        (sub_pos.mpr (hmono i j hij))))
  have he (k l) : (b k - b l) * (y k - y l) =
      b k * y k - b k * y l - y k * b l + b l * y l := by ring
  have ht (k) : y k * avg b = avg b * y k := mul_comm _ _
  simp only [he, avg_add, avg_sub, avg_const hn, ht, avg_mul] at h
  simp only [mul_comm _ (avg y), avg_mul] at h
  simp only [mul_sub, mul_comm _ (avg y), avg_sub, avg_mul]
  linarith

private lemma separation (hn : 0 < n) (ha : Tendsto a atTop atTop) (hap : ∀ k, 0 < a k)
    (hs : ∀ k, Scores y (c k) (a k) (p k) (q k))
    (hb : ∀ i, Tendsto (fun k ↦ t (y i) (c k) (a k)) atTop (𝓝 (b i)))
    (hu : avg b ∈ Ioo (0 : ℝ) 1) :
    0 < avg (fun i ↦ b i * (y i - avg y)) := by
  apply cov_pos hn
  · intro i j hij
    by_contra! hji
    apply hij.not_ge
    exact le_of_tendsto_of_tendsto (hb j) (hb i) (Eventually.of_forall fun k ↦
      sigmoid_monotone (mul_le_mul_of_nonneg_left (sub_le_sub_right hji _) (hap k).le))
  by_contra! hh
  have h₀ (i) : b i = avg b := by
    have he : b = fun _ ↦ b i := funext fun j ↦ le_antisymm (hh i j) (hh j i)
    exact (congrArg avg he |>.trans (avg_const hn _)).symm
  have h₁ (i) : Tendsto (fun k ↦ y i - c k) atTop (𝓝 0) := by
    have h := hb i
    rw [h₀] at h
    have hl := ((h.log hu.1.ne').sub ((h.const_sub 1).log (sub_pos.mpr hu.2).ne')).div_atTop ha
    exact hl.congr' (Eventually.of_forall fun k ↦ by
      rw [log_odds, mul_div_cancel_left₀ _ (hap k).ne'])
  have hy (i) : y i - avg y = 0 := by
    have he (j) : y j = y i := by
      have h := (h₁ j).sub (h₁ i)
      simp only [sub_sub_sub_cancel_right, sub_zero] at h
      exact sub_eq_zero.mp (tendsto_nhds_unique tendsto_const_nhds h)
    rw [congrArg avg (funext he), avg_const hn, sub_self]
  have h₃ : cov y (c 0) (a 0) = 0 := by simp only [cov, hy, mul_zero]; simp [avg]
  have h₄ := (hs 0).power
  simp [h₃] at h₄

private lemma scaled_div {u v : ℕ → ℝ} {U V : ℝ}
    (hv : Tendsto v atTop (𝓝 V)) (hv₀ : ∀ k, 0 < v k) (hV : 0 < V)
    (hu : Tendsto (fun k ↦ a k * (u k - U)) atTop (𝓝 0))
    (hw : Tendsto (fun k ↦ a k * (v k - V)) atTop (𝓝 0)) :
    Tendsto (fun k ↦ a k * (u k / v k - U / V)) atTop (𝓝 0) := by
  have h := ((hu.mul_const V).sub (hw.const_mul U)).div (hv.mul_const V)
    (mul_pos hV hV).ne'
  simp only [zero_mul, mul_zero, sub_zero, zero_div] at h
  refine h.congr' (Eventually.of_forall fun k ↦ ?_)
  have := hv₀ k
  simp only [Pi.div_apply]
  field_simp
  ring

private lemma shifted {x : ℕ → ℝ} (hx : ∀ k, 0 < x k) (h : Tendsto x atTop (𝓝 0)) :
    Tendsto (fun k ↦ Gamma.digamma (x k + 1)) atTop (𝓝 (Gamma.digamma 1)) := by
  apply tendsto_iff_norm_sub_tendsto_zero.mpr
  have ht := h.const_mul 2
  rw [mul_zero] at ht
  apply squeeze_zero' (Eventually.of_forall fun _ ↦ norm_nonneg _) _ ht
  filter_upwards [h.eventually_lt_const zero_lt_one] with k hk
  have := hx k
  have hd := FellerParetoEntropy.increment le_rfl (hx k).le hk.le
  rw [zero_add, sub_zero] at hd
  rw [Real.norm_eq_abs, abs_of_nonneg (le_trans (by positivity : 0 ≤ x k / 2) hd.1)]
  exact hd.2

private lemma location_form {a c p q : ℝ}
    (hn : 0 < n) (hp : 0 < p) (hq : 0 < q) (h : Scores y c a p q) (x : ℝ) :
    let m := p / (p + q)
    let C := cov y c a
    a * (x - c) = a * (x - avg y + C / (1 - m) - C / m) +
      (Gamma.digamma (p + 1) - Gamma.digamma (q + 1)) := by
  intro m C
  have hN := add_pos hp hq
  have hw : 1 - m = q / (p + q) := by unfold m; field_simp; ring
  have h₀ : a * C * (p + q) = 1 := by rw [mul_right_comm]; exact h.power
  have h₁ : a * (C / m) = p⁻¹ := by
    rw [← mul_div_assoc, show m = p / (p + q) from rfl, div_div_eq_mul_div, h₀, one_div]
  have h₂ : a * (C / (1 - m)) = q⁻¹ := by
    rw [← mul_div_assoc, hw, div_div_eq_mul_div, h₀, one_div]
  rw [digamma_step hp, digamma_step hq]
  linear_combination h.location hn + h₁ - h₂

private lemma from_log_odds {z : ℕ → ℝ} {b d : ℝ}
    (ha : Tendsto a atTop atTop) (hap : ∀ k, 0 < a k)
    (hz : Tendsto (fun k ↦ z k - a k * d) atTop (𝓝 0))
    (hb : Tendsto (fun k ↦ sigmoid (z k)) atTop (𝓝 b))
    (he : b = 0 ∨ b = 1)
    (hh : Tendsto (fun k ↦ z k * entropy (sigmoid (z k))) atTop (𝓝 0)) :
    Tendsto (fun k ↦ a k * entropy (sigmoid (z k))) atTop (𝓝 0) := by
  have hd : d ≠ 0 := by
    rintro rfl
    simp only [mul_zero, sub_zero] at hz
    have h := tendsto_nhds_unique hb (continuous_sigmoid.continuousAt.tendsto.comp hz)
    rcases he with rfl | rfl
    · exact (sigmoid_pos _).ne h
    · exact (sigmoid_lt_one _).ne' h
  have h₁ : Tendsto (fun k ↦ z k / a k) atTop (𝓝 d) := by
    have h := (hz.div_atTop ha).add_const d
    rw [zero_add] at h
    refine h.congr' (Eventually.of_forall fun k ↦ ?_)
    rw [sub_div, mul_div_cancel_left₀ _ (hap k).ne', sub_add_cancel]
  have h₂ := hh.div h₁ hd
  rw [zero_div] at h₂
  refine h₂.congr' ?_
  filter_upwards [h₁.eventually (isOpen_ne.mem_nhds hd)] with k hk
  have hz' : z k ≠ 0 := (div_ne_zero_iff.mp hk).1
  have := hap k
  simp only [Pi.div_apply]
  field_simp

/-- No escape to infinite power with an interior limiting shape fraction. -/
theorem no_interior (hn : 0 < n) (ha : Tendsto a atTop atTop)
    (hap : ∀ k, 0 < a k) (hp : ∀ k, 0 < p k) (hq : ∀ k, 0 < q k)
    (hs : ∀ k, Scores y (c k) (a k) (p k) (q k))
    (hb : ∀ i, Tendsto (fun k ↦ t (y i) (c k) (a k)) atTop (𝓝 (b i)))
    (hu : avg b ∈ Ioo (0 : ℝ) 1) : False := by
  let s := fun k i ↦ t (y i) (c k) (a k)
  let N := fun k ↦ p k + q k
  let m := fun k ↦ p k / N k
  let u := avg b
  let C := fun k ↦ cov y (c k) (a k)
  let B := avg (fun i ↦ b i * (y i - avg y))
  let H := fun k ↦ avg (fun i ↦ entropy (s k i))
  have hB : 0 < B := separation hn ha hap hs hb hu
  have hC : Tendsto C atTop (𝓝 B) :=
    avg_lim (Z := fun k i ↦ s k i * (y i - avg y))
      (b := fun i ↦ b i * (y i - avg y)) (fun i ↦ (hb i).mul_const _)
  have hm : Tendsto m atTop (𝓝 u) :=
    (avg_lim (Z := s) hb).congr' (Eventually.of_forall fun k ↦ (hs k).mean)
  have hN (k) : 0 < N k := add_pos (hp k) (hq k)
  have hm₀ (k) : 0 < m k := div_pos (hp k) (hN k)
  have hw₀ (k) : 0 < 1 - m k :=
    sub_pos.mpr ((div_lt_one (hN k)).mpr (lt_add_of_pos_right _ (hq k)))
  have hAN : Tendsto (fun k ↦ a k * N k) atTop (𝓝 B⁻¹) := by
    apply (hC.inv₀ hB.ne').congr'
    refine Eventually.of_forall fun k ↦ ?_
    exact (eq_inv_of_mul_eq_one_left (show a k * N k * C k = 1 from (hs k).power)).symm
  have hN₀ : Tendsto N atTop (𝓝 0) := (hAN.div_atTop ha).congr'
    (Eventually.of_forall fun k ↦ mul_div_cancel_left₀ _ (hap k).ne')
  have hp₀ : Tendsto p atTop (𝓝 0) := squeeze_zero (fun k ↦ (hp k).le)
    (fun k ↦ le_add_of_nonneg_right (hq k).le) hN₀
  have hq₀ : Tendsto q atTop (𝓝 0) := squeeze_zero (fun k ↦ (hq k).le)
    (fun k ↦ le_add_of_nonneg_left (hp k).le) hN₀
  have hbounds : ∀ᶠ k in atTop, m k * (1 - m k) * N k ≤ H k ∧ H k ≤ 2 * N k :=
    (hN₀.eventually_lt_const zero_lt_one).mono fun k hk ↦
      FellerParetoEntropy.bounds hn (hs k) (hp k) (hq k) hk.le
  have ht (k i) : s k i ∈ Ioo (0 : ℝ) 1 := ⟨sigmoid_pos _, sigmoid_lt_one _⟩
  have hbound (i) : ∀ᶠ k in atTop, a k * entropy (s k i) ≤ n * (2 * (B⁻¹ + 1)) := by
    filter_upwards [hbounds, hAN.eventually_lt_const (lt_add_one _)] with k h₁ h₂
    have he : entropy (s k i) ≤ n * H k := by
      unfold H avg
      rw [mul_div_cancel₀ _ (show (n : ℝ) ≠ 0 by exact_mod_cast hn.ne')]
      exact Finset.single_le_sum (f := fun j ↦ entropy (s k j))
        (fun j _ ↦ FellerParetoEntropy.nonneg (ht k j)) (Finset.mem_univ i)
    have ha' := hap k
    refine (mul_le_mul_of_nonneg_left he ha'.le).trans ?_
    rw [mul_left_comm]
    apply mul_le_mul_of_nonneg_left _ (by positivity)
    linarith [mul_le_mul_of_nonneg_left h₁.2 ha'.le]
  have hends (i) := FellerParetoEntropy.endpoints ha hap (fun k ↦ ht k i) (hb i) (hbound i)
  have hdm : Tendsto (fun k ↦ a k * (m k - u)) atTop (𝓝 0) := by
    have h := (tendsto_finsetSum Finset.univ fun i _ ↦ (hends i).2.1).div_const (n : ℝ)
    simp only [Finset.sum_const_zero, zero_div] at h
    refine h.congr' (Eventually.of_forall fun k ↦ ?_)
    change avg (fun i ↦ a k * (s k i - b i)) = _
    rw [avg_mul, avg_sub, show avg (s k) = m k from (hs k).mean]
  have hdC : Tendsto (fun k ↦ a k * (C k - B)) atTop (𝓝 0) := by
    have h := (tendsto_finsetSum Finset.univ fun i _ ↦
      (hends i).2.1.mul_const (y i - avg y)).div_const (n : ℝ)
    simp only [zero_mul, Finset.sum_const_zero, zero_div] at h
    refine h.congr' (Eventually.of_forall fun k ↦ ?_)
    change avg (fun i ↦ a k * (s k i - b i) * (y i - avg y)) = _
    simp only [mul_assoc, sub_mul, avg_mul, avg_sub]
    rfl
  have hdw : Tendsto (fun k ↦ a k * ((1 - m k) - (1 - u))) atTop (𝓝 0) := by
    simpa only [← mul_neg, neg_sub, sub_sub_sub_cancel_left, neg_zero] using hdm.neg
  have hr := scaled_div hm hm₀ hu.1 hdC hdm
  have hl := scaled_div (hm.const_sub 1) hw₀ (sub_pos.mpr hu.2) hdC hdw
  have hψ := (shifted hp hp₀).sub (shifted hq hq₀)
  have hlim (i) : Tendsto (fun k ↦ a k * entropy (s k i)) atTop (𝓝 0) := by
    let d := y i - avg y + B / (1 - u) - B / u
    let z := fun k ↦ a k * (y i - c k)
    have hz : Tendsto (fun k ↦ z k - a k * d) atTop (𝓝 0) := by
      have h := (hl.sub hr).add hψ
      simp only [sub_self, add_zero] at h
      refine h.congr' (Eventually.of_forall fun k ↦ ?_)
      simp only [z, d, m, N, C]
      rw [location_form hn (hp k) (hq k) (hs k) (y i)]
      ring
    apply from_log_odds ha hap hz (hb i) (hends i).1
    exact (hends i).2.2.congr' (Eventually.of_forall fun k ↦ by
      unfold s
      rw [log_odds]
      rfl)
  have hzero : Tendsto (fun k ↦ a k * H k) atTop (𝓝 0) := by
    have h := (tendsto_finsetSum Finset.univ fun i _ ↦ hlim i).div_const (n : ℝ)
    simp only [Finset.sum_const_zero, zero_div] at h
    exact h.congr' (Eventually.of_forall fun k ↦ avg_mul (a k) (fun i ↦ entropy (s k i)))
  have hle : u * (1 - u) * B⁻¹ ≤ 0 := by
    apply le_of_tendsto_of_tendsto ((hm.mul (hm.const_sub 1)).mul hAN) hzero
    filter_upwards [hbounds] with k hk
    rw [← mul_assoc, mul_comm _ (a k), mul_assoc]
    exact mul_le_mul_of_nonneg_left hk.1 (hap k).le
  exact (mul_pos (mul_pos hu.1 (sub_pos.mpr hu.2)) (inv_pos.mpr hB)).not_ge hle

/-- No sequence satisfying all four scores can have power tending to infinity. -/
theorem no_escape (hn : 0 < n) (ha : Tendsto a atTop atTop)
    (hap : ∀ k, 0 < a k) (hp : ∀ k, 0 < p k) (hq : ∀ k, 0 < q k)
    (hs : ∀ k, Scores y (c k) (a k) (p k) (q k)) : False := by
  let s := fun k i ↦ t (y i) (c k) (a k)
  have hK (k) : s k ∈ Icc (fun _ ↦ (0 : ℝ)) (fun _ ↦ (1 : ℝ)) :=
    ⟨fun i ↦ (sigmoid_pos _).le, fun i ↦ (sigmoid_lt_one _).le⟩
  obtain ⟨b, _, φ, hφ, hb⟩ := isCompact_Icc.tendsto_subseq hK
  have ha' := ha.comp hφ.tendsto_atTop
  have hs' (k) := hs (φ k)
  have hm : Tendsto (fun k ↦ p (φ k) / (p (φ k) + q (φ k))) atTop (𝓝 (avg b)) :=
    (avg_lim (Z := s ∘ φ) (tendsto_pi_nhds.mp hb)).congr'
      (Eventually.of_forall fun k ↦ (hs' k).mean)
  have hu := FellerParetoFraction.interior hn ha' (fun k ↦ hap (φ k))
    (fun k ↦ hp (φ k)) (fun k ↦ hq (φ k)) hs' hm
  exact no_interior hn ha' (fun k ↦ hap (φ k)) (fun k ↦ hp (φ k))
    (fun k ↦ hq (φ k)) hs' (tendsto_pi_nhds.mp hb) hu

open FellerParetoComponents GB4Failure GB4FellerPareto FellerParetoMoments

/-- One upper bound for the powers of all physical stationary points,
including points at or below any escaping height. -/
theorem power_bound (hn : 0 < n) {x : Fin n → ℝ} {threshold : ℝ}
    (hx : ∀ i, threshold < x i) :
    ∃ A : ℝ, 0 < A ∧ ∀ z ∈ stationary x threshold, z.2.1 ≤ A := by
  by_contra! h
  have he (k : ℕ) := h (k + 1) (by positivity)
  choose z hz hgt using he
  have ha (k) : 0 < (z k).2.1 := (hz k).1.2.1
  have hp (k) : 0 < (z k).2.2.1 := (hz k).1.2.2.1
  have hq (k) : 0 < (z k).2.2.2 := (hz k).1.2.2.2
  have ht : Tendsto (fun k ↦ (z k).2.1) atTop atTop :=
    tendsto_atTop_mono (fun k ↦ le_trans (le_add_of_nonneg_right zero_le_one) (hgt k).le)
      tendsto_natCast_atTop_atTop
  exact no_escape hn ht ha hp hq fun k ↦
    (stationary_iff hn hx (c := (z k).1) (ha k) (hp k) (hq k)).mp (hz k)

/-- Local charts now suffice. Only the central point with matching moments
can require a chart at zero power. -/
theorem finite_of_charts (hn : 0 < n) {x : Fin n → ℝ} {threshold : ℝ}
    (hx : ∀ i, threshold < x i)
    (hl : let y := logExcess x threshold
          let Y := fun i ↦ y i - avg y
          ∀ z : ℝ × ℝ, z.2 ∈ Icc (0 : ℝ) 1 →
            (0 < z.1 ∨ (z.1 = 0 ∧ z.2 = 1 / 2 ∧
              moment Y 3 = 0 ∧ moment Y 4 = 3 * moment Y 2 ^ 2)) →
            ∃ U ∈ 𝓝 z, ComponentCover.pieces (stationary x threshold) coordinates U) :
    (connectedComponentIn (stationary x threshold) '' stationary x threshold).Finite := by
  obtain ⟨A, _, ha⟩ := power_bound hn hx
  apply FellerParetoNormal.finite_of_reduced_cover hn hx A ha
  intro y Y K z hz he
  have h := hl z hz.2
  obtain ⟨U, hU, hp⟩ := h (by
    rcases lt_or_eq_of_le hz.1.1 with h₀ | h₀
    · exact Or.inl h₀
    · obtain ⟨h₃, h₄, hu⟩ := he.resolve_left (not_lt.mpr h₀.ge)
      exact Or.inr ⟨h₀.symm, hu, h₃, h₄⟩)
  exact ⟨U, mem_nhdsWithin_of_mem_nhds hU, hp⟩

end
end UnivariateML.FellerParetoHighPower
