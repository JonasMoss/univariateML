module

public import Asymptotics.Families.FKMLBothPoint
public import Asymptotics.Families.FKMLBothReference
public import Asymptotics.Families.FKMLShiftCharge
public import Asymptotics.Families.FKMLBothData
import all Asymptotics.Families.FKMLShiftSum
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global comparison from the FKML endpoint penalty

## Deviations
Issue #114. Only the two shapes vary. The lower comparison
uses the slow-shape optimizer at a fast-shape-only global maximum.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

private theorem both_window {t R b y : ℝ} {n : ℕ}
    (ht : 1 / 2 < t) (hn : 0 < n)
    (hb : |(n : ℝ) ^ t * b| ≤ R) (hy : |√(n : ℝ) * y| ≤ R) :
    ‖stepBoth b y‖ ≤ 2 * R / √(n : ℝ) := by
  have hn' : (1 : ℝ) ≤ n := by exact_mod_cast hn
  have hs : √(n : ℝ) ≤ (n : ℝ) ^ t := by
    rw [sqrt_eq_rpow]
    exact rpow_le_rpow_of_exponent_le hn' ht.le
  rw [abs_mul, abs_of_nonneg (by positivity : 0 ≤ (n : ℝ) ^ t)] at hb
  rw [abs_mul, abs_of_nonneg (sqrt_nonneg _)] at hy
  apply (stepBoth_norm _ _).trans
  rw [le_div_iff₀ (by positivity)]
  linarith only [hy, hb, mul_le_mul_of_nonneg_right hs (abs_nonneg b)]

/-- The upper estimate holds for any small fitted displacement, including
displacements outside every fixed root-n window. -/
theorem both_bound (s : IIDSample P unitLaw) (hq : q ∈ domain)
    (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    BoundBoth s q := by
  obtain ⟨c, hc, a, ha, W, F, hw, hw', hm, hi, hn, H⟩ := both_point hq ht hr
  have hJ : 0 < info q.2.1 q.2.2 2 2 := (moments ht hr).posDef.diag_pos
  refine ⟨min (info q.2.1 q.2.2 2 2 / 2) (c / 2),
    lt_min (half_pos hJ) (half_pos hc), ?_⟩
  intro R hR ε he
  obtain ⟨t, ht₀, _, htail⟩ := tail_mean s hm hi hn (half_pos he)
  obtain ⟨d, hd, hdt, r, hpos, G, hG, hc₀⟩ :=
    both_core s hq ht hr (lt_min (lt_min ht₀ (by norm_num : (0:ℝ) < 1/2)) ha) (half_pos he)
  have hd₁ := (le_min_iff.mp (le_min_iff.mp hdt).1).2
  obtain ⟨K, hk, κ, hκ, href⟩ := both_reference_bound ht hr ⟨hd, by linarith⟩
  let D := c * (2 / d ^ 2)
  let L := ε / 2 + D + 2 * K + G
  have hL : 0 < L := by unfold L D; positivity
  obtain ⟨ρ, hρ, hcharge⟩ := charge_dominates s ht hr
    (show 0 < 4 * L / c by positivity)
  let δ := min a (min r (min ρ κ))
  have hδ : 0 < δ := lt_min ha (lt_min hpos (lt_min hρ hκ))
  refine ⟨δ, hδ, 3 * L, by positivity, ?_⟩
  have hR' : 0 < 2 * R := by positivity
  filter_upwards [htail, hc₀, hcharge, sample_interior s,
    maximum_small s hw hw' (inv_pos.mpr hR')] with w hF hcore hC hp hmax
  filter_upwards [hF, hcore, hC, hmax, eventually_gt_atTop (0 : ℕ)]
    with n hf hcen hc' hmax' hn' m b x y hmm hbb hxx hyy hb hy hdata
  obtain ⟨hz, hz', hg, u, hup, hgrowth⟩ := hdata
  have hF' := hf d (le_min_iff.mp (le_min_iff.mp hdt).1).1
  have hn0 : 0 < (n : ℝ) := Nat.cast_pos.mpr hn'
  rw [empiricalMean, smul_eq_mul, inv_mul_lt_iff₀ hn0] at hF'
  have hδa : δ ≤ a := min_le_left _ _
  have hδr : δ ≤ r := (min_le_right _ _).trans (min_le_left _ _)
  have hδρκ : δ ≤ min ρ κ := (min_le_right _ _).trans (min_le_right _ _)
  have hδρ := hδρκ.trans (min_le_left _ _)
  have hδκ := hδρκ.trans (min_le_right _ _)
  let p := fun i ↦ s.obs i w
  have hu' : (∑ i ∈ Finset.range n, bothRef q d (p i) (u i) b) ≤ K * n * |b| := by
    apply le_trans (b := ∑ _i ∈ Finset.range n, K * |b|)
    · refine Finset.sum_le_sum fun i hi ↦ ?_
      have hu := hup i (Finset.mem_range.mp hi)
      unfold bothRef
      split
      · exact href _ (hp i) ‹d ≤ p i› _ hu.1 _ (hbb.trans hδκ) hu.2
      positivity
    simp only [Finset.sum_const, Finset.card_range, nsmul_eq_mul]
    exact le_of_eq (by ring)
  let A := fun i ↦ bothChange q (p i) (u i) m b x y c d
  have hsum := sum_estimate (A := A) (D := D) (m := m) (x := x) (y := y)
    hk.le hF'.le hu' (by
      intro i hil
      exact H d hd (le_min_iff.mp hdt).2 _ (hp i) _ (hup i hil).1 m b x y
        (hmm.trans hδa) (hbb.trans hδa) (hxx.trans hδa) (hyy.trans hδa)
        (hup i hil).2 (hg i hil) hz (hz' i hil)
        (product_small hR' hn' (both_window ht.1 hn' hb hy)
          (by rw [abs_abs]; exact hmax' i hil)))
  have h₁ := (abs_le.mp (hcen m x (hmm.trans hδr) (hxx.trans hδr))).2
  have h₂ := (abs_le.mp (hcen b y (hbb.trans hδr) (hyy.trans hδr))).1
  refine apply_cost hc hL (Finset.sum_nonneg (fun i _ ↦ sq_nonneg _)) ?_ hgrowth
    (hc' m b (hmm.trans hδρ) (hbb.trans hδρ))
  simp only [A, p, bothChange, Finset.sum_add_distrib, Finset.sum_sub_distrib,
    ← Finset.mul_sum] at hsum
  unfold lossBoth L
  linarith only [hsum, h₁, h₂]

end Asymptotics.FKMLMixed
