module

public import Asymptotics.Families.FKMLShiftPoint
public import Asymptotics.Families.FKMLShiftReference
public import Asymptotics.Families.FKMLShiftCharge
public import Asymptotics.Families.FKMLShiftBound
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global comparison from the FKML endpoint penalty

## Deviations
Issue #114. Only location and the slow shape vary. The lower comparison
uses the slow-shape optimizer at a location-only global maximum.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

private theorem ref_window {t R b y : ℝ} {n : ℕ}
    (ht : 1 / 2 < t) (hn : 0 < n)
    (hb : |(n : ℝ) ^ t * b| ≤ R) (hy : |√(n : ℝ) * y| ≤ R) :
    ‖stepLS b y‖ ≤ 2 * R / √(n : ℝ) := by
  have hn' : (1 : ℝ) ≤ n := by exact_mod_cast hn
  have hs : √(n : ℝ) ≤ (n : ℝ) ^ t := by
    rw [sqrt_eq_rpow]
    exact rpow_le_rpow_of_exponent_le hn' ht.le
  rw [abs_mul, abs_of_nonneg (by positivity : 0 ≤ (n : ℝ) ^ t)] at hb
  rw [abs_mul, abs_of_nonneg (sqrt_nonneg _)] at hy
  apply (stepLS_norm _ _).trans
  rw [le_div_iff₀ (by positivity)]
  linarith only [hy, hb, mul_le_mul_of_nonneg_right hs (abs_nonneg b)]

private theorem sum_estimate {n : ℕ} {m b x y ε D K : ℝ} {A F U : ℕ → ℝ}
    (hk : 0 ≤ K)
    (hf : (∑ i ∈ Finset.range n, F i) ≤ n * ε)
    (hu : (∑ i ∈ Finset.range n, U i) ≤ K * n * |b|)
    (h : ∀ i < n, A i ≤ F i * (m ^ 2 + b ^ 2 + x ^ 2 + y ^ 2) +
      (D * (m ^ 2 + b ^ 2) + |m - b| * U i)) :
    (∑ i ∈ Finset.range n, A i) ≤ n * ((ε + D + 2 * K) * (m ^ 2 + b ^ 2) +
      ε * (x ^ 2 + y ^ 2)) := by
  have h₁ := mul_le_mul_of_nonneg_right hf
    (show 0 ≤ m ^ 2 + b ^ 2 + x ^ 2 + y ^ 2 by positivity)
  have h₂ := mul_le_mul_of_nonneg_left hu (abs_nonneg (m - b))
  have h₃ : |m - b| * |b| ≤ 2 * (m ^ 2 + b ^ 2) := by
    nlinarith [sq_nonneg (|m-b| - |b|), sq_abs (m-b), sq_abs b, sq_nonneg (m+b)]
  refine (Finset.sum_le_sum (s := Finset.range n) (fun i hi ↦
    h i (Finset.mem_range.mp hi))).trans ?_
  simp only [Finset.sum_add_distrib, ← Finset.sum_mul, ← Finset.mul_sum,
    Finset.sum_const, Finset.card_range, nsmul_eq_mul]
  linarith only [h₁, h₂,
    mul_le_mul_of_nonneg_left h₃ (show 0 ≤ K * n by positivity)]

private theorem apply_cost {n : ℕ} {m b x y ε K c J C l v : ℝ}
    (hc : 0 < c) (hK : 0 < K) (hC : 0 ≤ C)
    (hu : l - v + c * C ≤ n * (K * (m ^ 2 + b ^ 2) + ε * (x ^ 2 + y ^ 2)))
    (hl : J / 2 * (√(n : ℝ) * x - √(n : ℝ) * y) ^ 2 ≤ l - v)
    (hdom : 4 * K / c * n * (m - b) ^ 2 ≤ C) :
    min (J / 2) (c / 2) * ((√(n : ℝ) * x - √(n : ℝ) * y) ^ 2 + C) ≤
      ε * ((n : ℝ) * (x ^ 2 + y ^ 2)) + 3 * K * n * b ^ 2 := by
  rw [div_mul_eq_mul_div, div_mul_eq_mul_div, div_le_iff₀ hc] at hdom
  rw [mul_add]
  apply (add_le_add
    (mul_le_mul_of_nonneg_right (min_le_left _ _) (sq_nonneg _))
    (mul_le_mul_of_nonneg_right (min_le_right _ _) hC)).trans
  linarith only [hu, hl, hdom,
    mul_le_mul_of_nonneg_left (sq_nonneg (m - 2*b)) (show 0 ≤ K * n by positivity)]

/-- The upper estimate holds for any small fitted displacement, including
displacements outside every fixed root-n window. -/
theorem bound_ls (s : IIDSample P unitLaw) (hq : q ∈ domain)
    (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    BoundLS s q := by
  obtain ⟨c, hc, a, ha, W, F, hw, hw', hm, hi, hn, H⟩ := point_ls hq ht hr
  have hJ : 0 < info q.2.1 q.2.2 2 2 := (moments ht hr).posDef.diag_pos
  refine ⟨min (info q.2.1 q.2.2 2 2 / 2) (c / 2),
    lt_min (half_pos hJ) (half_pos hc), ?_⟩
  intro R hR ε he
  obtain ⟨t, ht₀, _, htail⟩ := tail_mean s hm hi hn (half_pos he)
  obtain ⟨d, hd, hdt, r, hpos, G, hG, hc₀⟩ :=
    central_ls s hq ht hr (lt_min ht₀ ha) (half_pos he)
  obtain ⟨K, hk, href⟩ := reference_error s ht hr hd hR
  let D := c * (2 / d ^ 2)
  let L := ε / 2 + D + 2 * K + G
  have hL : 0 < L := by unfold L D; positivity
  obtain ⟨ρ, hρ, hcharge⟩ := charge_dominates s ht hr
    (show 0 < 4 * L / c by positivity)
  let δ := min a (min r ρ)
  have hδ : 0 < δ := lt_min ha (lt_min hpos hρ)
  refine ⟨δ, hδ, 3 * L, by positivity, ?_⟩
  have hR' : 0 < 2 * R := by positivity
  filter_upwards [htail, hc₀, href, hcharge, sample_interior s,
    maximum_small s hw hw' (inv_pos.mpr hR')] with w hF hcore hU hC hp hmax
  filter_upwards [hF, hcore, hU, hC, hmax, eventually_gt_atTop (0 : ℕ)]
    with n hf hcen hu hc' hmax' hn' m b x y hmm hbb hxx hyy hb hy hdata
  obtain ⟨hz, hz', hg, u, hup, hgrowth⟩ := hdata
  have hF' := hf d (le_min_iff.mp hdt).1
  have hn0 : 0 < (n : ℝ) := Nat.cast_pos.mpr hn'
  rw [empiricalMean, smul_eq_mul, inv_mul_lt_iff₀ hn0] at hF'
  have hu' := hu b hb u hup
  have hδa : δ ≤ a := min_le_left _ _
  have hδr : δ ≤ r := (min_le_right _ _).trans (min_le_left _ _)
  have hδρ : δ ≤ ρ := (min_le_right _ _).trans (min_le_right _ _)
  let p := fun i ↦ s.obs i w
  let A := fun i ↦ changeLS q (p i) (u i) m b x y c d
  have hsum := sum_estimate (A := A) (D := D) (m := m) (x := x) (y := y)
    hk.le hF'.le hu' (by
      intro i hil
      exact H d hd (le_min_iff.mp hdt).2 _ (hp i) _ (hup i hil).1 m b x y
        (hmm.trans hδa) (hbb.trans hδa) (hxx.trans hδa) (hyy.trans hδa)
        (hup i hil).2 (hg i hil) hz (hz' i hil)
        (product_small hR' hn' (ref_window ht.1 hn' hb hy)
          (by rw [abs_abs]; exact hmax' i hil)))
  have h₁ := (abs_le.mp (hcen m x (hmm.trans hδr) (hxx.trans hδr))).2
  have h₂ := (abs_le.mp (hcen b y (hbb.trans hδr) (hyy.trans hδr))).1
  refine apply_cost hc hL (Finset.sum_nonneg (fun i _ ↦ sq_nonneg _)) ?_ hgrowth
    (hc' m b (hmm.trans hδρ) (hbb.trans hδρ))
  simp only [A, p, changeLS, Finset.sum_add_distrib, Finset.sum_sub_distrib,
    ← Finset.mul_sum] at hsum
  unfold lossLS L
  linarith only [hsum, h₁, h₂]

end Asymptotics.FKMLMixed
