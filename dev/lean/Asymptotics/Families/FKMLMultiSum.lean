module

public import Asymptotics.Families.FKMLMultiPoint
public import Asymptotics.Families.FKMLMultiBound
public import Asymptotics.Families.FKMLMultiScoreStep
public import Asymptotics.Families.FKMLPivotReference
public import Asymptotics.Families.FKMLShiftCharge
import all Asymptotics.Families.FKMLShiftSum
import Asymptotics.Families.FKMLCriticalCharge
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Summing the mixed FKML likelihood comparison

## Deviations
Issue #114. The singular-end envelope is required at the scalar reference.
A global maximum is unnecessary. Only reference stationarity is used.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

private theorem multi_criterion (s : IIDSample P unitLaw) (q : Chart)
    {n : ℕ} (hn : 0 < n) (w : Ω) (v : V) :
    Face.criterion (Matrix.toEuclideanCLM (𝕜 := ℝ) (info q.2.1 q.2.2))
      (normalizedScore s (score q.2.1 q.2.2) n w) (√(n : ℝ) • v) =
    n * multiInfo q.2.1 q.2.2 v / 2 -
      ∑ i ∈ Finset.range n, ⟪score q.2.1 q.2.2 (s.obs i w), v⟫ := by
  have hp : 0 < √(n : ℝ) := by positivity
  rw [Face.criterion, normalizedScore, map_smul, real_inner_smul_left,
    real_inner_smul_right, ← mul_assoc, ← sq, sq_sqrt (by positivity),
    real_inner_smul_left, real_inner_smul_right, ← mul_assoc, inv_mul_cancel₀ hp.ne',
    one_mul, sum_inner]
  rfl

private theorem multi_window (k : Bool) {t R b : ℝ} {y : V} {n : ℕ}
    (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hb' : |b| ≤ 1 / 4) (hy' : ‖y‖ ≤ 1 / 4)
    (hn : 0 < n) (hb : |(n : ℝ) ^ t * b| ≤ R) (hy : ‖√(n : ℝ) • y‖ ≤ R)
    (hk : k = true → t * y 0 = y 1) :
    ‖multiStep k t b (y 0) (y 1) (y 2)‖ ≤ 80 * R / √(n : ℝ) := by
  have hn' : (1 : ℝ) ≤ n := by exact_mod_cast hn
  have hs : √(n : ℝ) ≤ (n : ℝ) ^ t := by
    rw [sqrt_eq_rpow]
    exact rpow_le_rpow_of_exponent_le hn' ht.1
  rw [abs_mul, abs_of_nonneg (by positivity : 0 ≤ (n : ℝ) ^ t)] at hb
  rw [norm_smul, norm_eq_abs, abs_of_nonneg (sqrt_nonneg _)] at hy
  have hb₁ : |b| ≤ R / √(n : ℝ) := by
    rw [le_div_iff₀ (by positivity), mul_comm]
    exact (mul_le_mul_of_nonneg_right hs (abs_nonneg _)).trans hb
  have hy₁ : ‖y‖ ≤ R / √(n : ℝ) := by rwa [le_div_iff₀ (by positivity), mul_comm]
  rw [mul_div_assoc]
  exact (multiStep_norm_closed k ht (max_le hb' hy') (le_max_left _ _) (le_max_right _ _) hk).trans
    (mul_le_mul_of_nonneg_left (max_le hb₁ hy₁) (by norm_num))

private theorem multi_absorb {n : ℕ} {m b K c C : ℝ}
    (hc : 0 < c) (hK : 0 < K) (hdom : 4 * K / c * n * (m - b) ^ 2 ≤ C) :
    n * (K * (m ^ 2 + b ^ 2)) ≤ c / 2 * C + 3 * K * n * b ^ 2 := by
  rw [div_mul_eq_mul_div, div_mul_eq_mul_div, div_le_iff₀ hc] at hdom
  linarith only [hdom, mul_nonneg (show 0 ≤ K * n by positivity) (sq_nonneg (m - 2*b))]

private theorem multi_centered (k : Bool) {t S ε : ℝ} {x y : V} {n : ℕ}
    (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hx : ‖x‖ ≤ 1 / 4) (hy : ‖y‖ ≤ 1 / 4)
    (hS : |S| ≤ n * (ε / 84)) :
    (multiB k t x - multiB k t y) * S ≤ n * (ε / 3) * (‖x‖ ^ 2 + ‖y‖ ^ 2) := by
  have hd := (abs_sub _ _).trans (add_le_add (multiB_bound_closed k ht hx) (multiB_bound_closed k ht hy))
  apply (le_abs_self _).trans
  rw [abs_mul]
  exact (mul_le_mul hd hS (abs_nonneg _) (by positivity)).trans_eq (by ring)

private theorem ref_window {t r d R : ℝ} (k : Bool) (s : IIDSample P unitLaw)
    (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2))
    (hk : k = false ∨ 1/2 < t) (hd : 0 < d) (hR : 0 < R) :
    ∃ K > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ b : ℝ, |b| ≤ 1 / 4 →
      |(n : ℝ) ^ t * b| ≤ R → ∀ u : ℕ → ℝ, (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧
        gap t r (u i) = pivotGap k (gap t r (s.obs i w)) b) →
      (∑ i ∈ Finset.range n, if d ≤ s.obs i w then
        |pivotRef k t r (u i) - pivotRef k t r (s.obs i w)| else 0) ≤ K * n * |b| := by
  rcases hk with rfl | hk
  · exact location_reference_error s ht hr hd hR
  exact pivot_reference_error k s ⟨hk, ht.2⟩ hr hd hR

private theorem charge_window {t r : ℝ} (s : IIDSample P unitLaw) (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) {M : ℝ} (hM : 0 < M) :
    ∃ δ > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ m b : ℝ, |m| ≤ δ → |b| ≤ δ →
      M * n * (m - b) ^ 2 ≤ ∑ i ∈ Finset.range n, charge t r (s.obs i w) m b := by
  rcases ht.1.eq_or_lt with h | h
  · subst t
    exact FKMLCritical.charge_dominates s ⟨hr.1, by linarith [hr.2]⟩ hM
  exact charge_dominates s ⟨h, ht.2⟩ hr hM

theorem multi_bound_closed (k : Bool) (s : IIDSample P unitLaw) (hq : q ∈ domain)
    (ht : q.2.1 ∈ Ico (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hk : k = false ∨ 1/2 < q.2.1)
    (hl : ∀ j ∈ Ioc (0 : ℝ) 1, MultiLeft k q j) :
    MultiBound k s q := by
  intro R hR
  have hj : (1 + R)⁻¹ ∈ Ioc (0 : ℝ) 1 :=
    ⟨by positivity, inv_le_one_of_one_le₀ (by linarith)⟩
  obtain ⟨c, hc, a, ha, W, F, hw, hw', hm, hi, hn, H⟩ := multi_point_closed k hq ht hr _ (hl _ hj)
  refine ⟨c / 2, half_pos hc, ?_⟩
  intro ε he
  have he' : 0 < ε / 3 := by positivity
  obtain ⟨t, ht₀, _, htail⟩ := tail_mean s hm hi hn he'
  obtain ⟨d, hd, hdt, r, hpos, _, G, hG, hc₀⟩ :=
    multi_step_core_closed k s hq ht hr (lt_min ht₀ ha) he'
  obtain ⟨K, hk, href⟩ := ref_window k s ht hr hk hd hR
  obtain ⟨M, hM, hscore⟩ := pivot_score_sums_closed k s ht hr (show 0 < ε / 84 by positivity)
  let D := c * (2 / d ^ 2)
  let L := ε / 3 + D + 2 * (2 * K) + G + 8 * M
  have hL : 0 < L := by unfold L D; positivity
  obtain ⟨ρ, hρ, hcharge⟩ := charge_window s ht hr
    (show 0 < 4 * L / c by positivity)
  let δ := min (min a (1 / 4)) (min r ρ)
  have hδ : 0 < δ := lt_min (lt_min ha (by norm_num)) (lt_min hpos hρ)
  refine ⟨δ, hδ, 3 * L, by positivity, ?_⟩
  have hR' : 0 < 80 * R := by positivity
  filter_upwards [htail, hc₀, href, hscore, hcharge, sample_interior s,
    maximum_small s hw hw' (inv_pos.mpr hR')] with w hF hcore hU hS hC hp hmax
  filter_upwards [hF, hcore, hU, hS, hC, hmax, eventually_gt_atTop (0 : ℕ)]
    with n hf hcen hu hs hc' hmax' hn' m b x y hmm hbb hxx hyy hb hy hjb hkx hky hz htrial hz' hg u hup hstat
  have hF' := hf d (le_min_iff.mp hdt).1
  have hn0 : 0 < (n : ℝ) := Nat.cast_pos.mpr hn'
  rw [empiricalMean, smul_eq_mul, inv_mul_lt_iff₀ hn0] at hF'
  have hδa : δ ≤ a := (min_le_left _ _).trans (min_le_left _ _)
  have hδ₄ : δ ≤ 1 / 4 := (min_le_left _ _).trans (min_le_right _ _)
  have hu' := hu b (hbb.trans hδ₄) hb u hup
  have hδr : δ ≤ r := (min_le_right _ _).trans (min_le_left _ _)
  have hδρ : δ ≤ ρ := (min_le_right _ _).trans (min_le_right _ _)
  let p := fun i ↦ s.obs i w
  let A := fun i ↦ multiChange k q (p i) (u i) m b x y c d
  have hU' : (∑ i ∈ Finset.range n, 2 * pivotDiff k q d (p i) (u i)) ≤
      2 * K * n * |b| := by
    rw [← Finset.mul_sum, mul_assoc 2 K, mul_assoc 2]
    exact mul_le_mul_of_nonneg_left hu' (by norm_num)
  have hsum := sum_estimate (A := A) (D := D) (m := m) (x := ‖x‖) (y := ‖y‖)
    (show 0 ≤ 2 * K by positivity) hF'.le hU' (by
      intro i hil
      exact H d hd (le_min_iff.mp hdt).2 _ (hp i) _ (hup i hil).1 m b x y
        (hmm.trans hδa) (hbb.trans hδa) (hxx.trans hδa) (hyy.trans hδa)
        (hup i hil).2 (hjb i hil) (hg i hil) hkx hky hz htrial (hz' i hil)
        (product_small hR' hn' (multi_window k ht (hbb.trans hδ₄) (hyy.trans hδ₄) hn' hb hy hky)
          (by rw [abs_abs]; exact hmax' i hil)))
  have h₁ := (abs_le.mp (hcen m x (hmm.trans hδr) (hxx.trans hδr) hkx)).2
  have h₂ := (abs_le.mp (hcen b y (hbb.trans hδr) (hyy.trans hδr) hky)).1
  have hcost := multi_absorb hc hL (hc' m b (hmm.trans hδρ) (hbb.trans hδρ))
  simp only [A, p, multiChange, multiNet, Finset.sum_add_distrib, Finset.sum_sub_distrib,
    ← Finset.mul_sum, hstat, show pivotFactor k q.2.1 b b = 0 by simp [pivotFactor], zero_mul, sub_zero] at hsum
  have hcorr := multi_centered k ht (hxx.trans hδ₄) (hyy.trans hδ₄) hs.2
  dsimp only
  rw [multi_criterion s q hn', multi_criterion s q hn']
  unfold L at hcost ⊢
  unfold multiCut at hsum
  linarith only [hsum, h₁, h₂, hcorr, hcost,
    mul_le_mul_of_nonneg_left hs.1 (show 0 ≤ 8 * (m ^ 2 + b ^ 2) by positivity)]

theorem multi_bound (k : Bool) (s : IIDSample P unitLaw) (hq : q ∈ domain)
    (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hl : ∀ j ∈ Ioc (0 : ℝ) 1, MultiLeft k q j) :
    MultiBound k s q :=
  multi_bound_closed k s hq ⟨ht.1.le, ht.2⟩ hr (.inr ht.1) hl

end Asymptotics.FKMLMixed
