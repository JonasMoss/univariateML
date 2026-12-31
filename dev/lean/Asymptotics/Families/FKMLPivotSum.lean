module

public import Asymptotics.Families.FKMLPivotPoint
public import Asymptotics.Families.FKMLPivotReference
public import Asymptotics.Families.FKMLShiftCharge
public import Asymptotics.Families.FKMLPivotData
import all Asymptotics.Families.FKMLShiftSum
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Comparing global fits along an endpoint-preserving tangent

## Deviations
Issue #114. The fast shape moves with location or scale. The reference
gap is at least a fixed fraction of the true gap on each window.
The curvature of the coordinate change contributes a centered nuisance
score, so its sum is negligible on the quadratic scale.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

private theorem pivot_window (k : Bool) {t R b y : ℝ} {n : ℕ}
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hb' : |b| ≤ 1 / 4) (hy' : |y| ≤ 1 / 4)
    (hn : 0 < n)
    (hb : |(n : ℝ) ^ t * b| ≤ R) (hy : |√(n : ℝ) * y| ≤ R) :
    ‖pivotStep k t b y‖ ≤ 20 * R / √(n : ℝ) := by
  have hn' : (1 : ℝ) ≤ n := by exact_mod_cast hn
  have hs : √(n : ℝ) ≤ (n : ℝ) ^ t := by
    rw [sqrt_eq_rpow]
    exact rpow_le_rpow_of_exponent_le hn' ht.1.le
  rw [abs_mul, abs_of_nonneg (by positivity : 0 ≤ (n : ℝ) ^ t)] at hb
  rw [abs_mul, abs_of_nonneg (sqrt_nonneg _)] at hy
  apply (pivotStep_norm k ht hb' hy').trans
  rw [le_div_iff₀ (by positivity)]
  linarith only [hy, hb, mul_le_mul_of_nonneg_right hs (abs_nonneg b)]

private theorem centered_correction (k : Bool) {t x y S ε : ℝ} {n : ℕ}
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hx : |x| ≤ 1 / 4) (hy : |y| ≤ 1 / 4)
    (hS : |S| ≤ n * (ε / 48)) :
    (pivotB k t x - pivotB k t y) * S ≤ n * (ε / 3) * (x ^ 2 + y ^ 2) := by
  have hd := (abs_sub _ _).trans (add_le_add (pivotB_bound k ht hx) (pivotB_bound k ht hy))
  apply (le_abs_self _).trans
  rw [abs_mul]
  exact (mul_le_mul hd hS (abs_nonneg _) (by positivity)).trans_eq (by ring)

theorem pivot_bound (k : Bool) (s : IIDSample P unitLaw) (hq : q ∈ domain)
    (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    PivotBound k s q := by
  intro R hR
  have hj : (1 + R)⁻¹ ∈ Ioc (0 : ℝ) 1 :=
    ⟨by positivity, inv_le_one_of_one_le₀ (by linarith)⟩
  obtain ⟨c, hc, a, ha, W, F, hw, hw', hm, hi, hn, H⟩ := pivot_point k hq ht hr _ hj
  have hJ := pivotInfo_pos k ht hr
  refine ⟨min (pivotInfo k q.2.1 q.2.2 / 2) (c / 2),
    lt_min (half_pos hJ) (half_pos hc), ?_⟩
  intro ε he
  have he' : 0 < ε / 3 := by positivity
  obtain ⟨t, ht₀, _, htail⟩ := tail_mean s hm hi hn he'
  obtain ⟨d, hd, hdt, r, hpos, _, G, hG, hc₀⟩ :=
    pivot_core k s hq ht hr (lt_min ht₀ ha) he'
  obtain ⟨K, hk, href⟩ := pivot_reference_error k s ht hr hd hR
  obtain ⟨M, hM, hscore⟩ := pivot_score_sums k s ht hr (show 0 < ε / 48 by positivity)
  let D := c * (2 / d ^ 2)
  let L := ε / 3 + D + 2 * (2 * K) + G + 8 * M
  have hL : 0 < L := by unfold L D; positivity
  obtain ⟨ρ, hρ, hcharge⟩ := charge_dominates s ht hr
    (show 0 < 4 * L / c by positivity)
  let δ := min (min a (1 / 4)) (min r ρ)
  have hδ : 0 < δ := lt_min (lt_min ha (by norm_num)) (lt_min hpos hρ)
  refine ⟨δ, hδ, 3 * L, by positivity, ?_⟩
  have hR' : 0 < 20 * R := by positivity
  filter_upwards [htail, hc₀, href, hscore, hcharge, sample_interior s,
    maximum_small s hw hw' (inv_pos.mpr hR')] with w hF hcore hU hS hC hp hmax
  filter_upwards [hF, hcore, hU, hS, hC, hmax, eventually_gt_atTop (0 : ℕ)]
    with n hf hcen hu hs hc' hmax' hn' m b x y hmm hbb hxx hyy hb hy hjb hdata
  obtain ⟨hz, hz', hg, u, hup, hgrowth⟩ := hdata
  have hF' := hf d (le_min_iff.mp hdt).1
  have hn0 : 0 < (n : ℝ) := Nat.cast_pos.mpr hn'
  rw [empiricalMean, smul_eq_mul, inv_mul_lt_iff₀ hn0] at hF'
  have hδa : δ ≤ a := (min_le_left _ _).trans (min_le_left _ _)
  have hδ₄ : δ ≤ 1 / 4 := (min_le_left _ _).trans (min_le_right _ _)
  have hu' := hu b (hbb.trans hδ₄) hb u hup
  have hδr : δ ≤ r := (min_le_right _ _).trans (min_le_left _ _)
  have hδρ : δ ≤ ρ := (min_le_right _ _).trans (min_le_right _ _)
  let p := fun i ↦ s.obs i w
  let A := fun i ↦ pivotChange k q (p i) (u i) m b x y c d
  have hU' : (∑ i ∈ Finset.range n, 2 * pivotDiff k q d (p i) (u i)) ≤
      2 * K * n * |b| := by
    rw [← Finset.mul_sum, mul_assoc 2 K, mul_assoc 2]
    exact mul_le_mul_of_nonneg_left hu' (by norm_num)
  have hsum := sum_estimate (A := A) (D := D) (m := m) (x := x) (y := y)
    (show 0 ≤ 2 * K by positivity) hF'.le hU' (by
      intro i hil
      exact H d hd (le_min_iff.mp hdt).2 _ (hp i) _ (hup i hil).1 m b x y
        (hmm.trans hδa) (hbb.trans hδa) (hxx.trans hδa) (hyy.trans hδa)
        (hup i hil).2 (hjb i hil) (hg i hil) hz (hz' i hil)
        (product_small hR' hn' (pivot_window k ht (hbb.trans hδ₄) (hyy.trans hδ₄) hn' hb hy)
          (by rw [abs_abs]; exact hmax' i hil)))
  have h₁ := (abs_le.mp (hcen m x (hmm.trans hδr) (hxx.trans hδr))).2
  have h₂ := (abs_le.mp (hcen b y (hbb.trans hδr) (hyy.trans hδr))).1
  refine apply_cost hc hL (Finset.sum_nonneg (fun i _ ↦ sq_nonneg _)) ?_ hgrowth
    (hc' m b (hmm.trans hδρ) (hbb.trans hδρ))
  simp only [A, p, pivotChange, Finset.sum_add_distrib, Finset.sum_sub_distrib,
    ← Finset.mul_sum] at hsum
  have hcorr := centered_correction k ht (hxx.trans hδ₄) (hyy.trans hδ₄) hs.2
  unfold pivotLoss L
  linarith only [hsum, h₁, h₂, hcorr,
    mul_le_mul_of_nonneg_left hs.1 (show 0 ≤ 8 * (m ^ 2 + b ^ 2) by positivity)]

end Asymptotics.FKMLMixed
