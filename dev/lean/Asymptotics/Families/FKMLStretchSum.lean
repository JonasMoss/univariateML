module

public import Asymptotics.Families.FKMLStretchPoint
public import Asymptotics.Families.FKMLStretchReference
public import Asymptotics.Families.FKMLShiftCharge
public import Asymptotics.Families.FKMLStretchData
import all Asymptotics.Families.FKMLShiftSum
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global comparison from the FKML endpoint penalty

## Deviations
Issue #114. Only scale and the slow shape vary. The lower comparison
uses the slow-shape optimizer at a scale-only global maximum.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

private theorem stretch_window {t R b y : ℝ} {n : ℕ}
    (ht : 1 / 2 < t) (hb' : |b| ≤ 1 / 2) (hn : 0 < n)
    (hb : |(n : ℝ) ^ t * b| ≤ R) (hy : |√(n : ℝ) * y| ≤ R) :
    ‖stepSS b y‖ ≤ 3 * R / √(n : ℝ) := by
  have hn' : (1 : ℝ) ≤ n := by exact_mod_cast hn
  have hs : √(n : ℝ) ≤ (n : ℝ) ^ t := by
    rw [sqrt_eq_rpow]
    exact rpow_le_rpow_of_exponent_le hn' ht.le
  rw [abs_mul, abs_of_nonneg (by positivity : 0 ≤ (n : ℝ) ^ t)] at hb
  rw [abs_mul, abs_of_nonneg (sqrt_nonneg _)] at hy
  apply (stepSS_norm hb' y).trans
  rw [le_div_iff₀ (by positivity)]
  linarith only [hy, hb, mul_le_mul_of_nonneg_right hs (abs_nonneg b)]

/-- The upper estimate holds for any small fitted displacement, including
displacements outside every fixed root-n window. -/
theorem stretch_bound (s : IIDSample P unitLaw) (hq : q ∈ domain)
    (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    BoundSS s q := by
  obtain ⟨c, hc, a, ha, W, F, hw, hw', hm, hi, hn, H⟩ := stretch_point hq ht hr
  have hJ : 0 < info q.2.1 q.2.2 2 2 := (moments ht hr).posDef.diag_pos
  refine ⟨min (info q.2.1 q.2.2 2 2 / 2) (c / 2),
    lt_min (half_pos hJ) (half_pos hc), ?_⟩
  intro R hR ε he
  obtain ⟨t, ht₀, _, htail⟩ := tail_mean s hm hi hn (half_pos he)
  obtain ⟨d, hd, hdt, r, hpos, hr', G, hG, hc₀⟩ :=
    stretch_core s hq ht hr (lt_min ht₀ ha) (half_pos he)
  obtain ⟨K, hk, href⟩ := stretch_reference_error s ht hr hd hR
  obtain ⟨M, hM, hscore⟩ := stretch_score_sum s ht hr
  let D := c * (2 / d ^ 2)
  let L := ε / 2 + D + 2 * (2 * K) + G + 8 * M
  have hL : 0 < L := by unfold L D; positivity
  obtain ⟨ρ, hρ, hcharge⟩ := charge_dominates s ht hr
    (show 0 < 4 * L / c by positivity)
  let δ := min a (min r ρ)
  have hδ : 0 < δ := lt_min ha (lt_min hpos hρ)
  refine ⟨δ, hδ, 3 * L, by positivity, ?_⟩
  have hR' : 0 < 3 * R := by positivity
  filter_upwards [htail, hc₀, href, hscore, hcharge, sample_interior s,
    maximum_small s hw hw' (inv_pos.mpr hR')] with w hF hcore hU hS hC hp hmax
  filter_upwards [hF, hcore, hU, hS, hC, hmax, eventually_gt_atTop (0 : ℕ)]
    with n hf hcen hu hs hc' hmax' hn' m b x y hmm hbb hxx hyy hb hy hdata
  obtain ⟨hz, hz', hg, u, hup, hgrowth⟩ := hdata
  have hF' := hf d (le_min_iff.mp hdt).1
  have hn0 : 0 < (n : ℝ) := Nat.cast_pos.mpr hn'
  rw [empiricalMean, smul_eq_mul, inv_mul_lt_iff₀ hn0] at hF'
  have hu' := hu b hb u hup
  have hδa : δ ≤ a := min_le_left _ _
  have hδr : δ ≤ r := (min_le_right _ _).trans (min_le_left _ _)
  have hδρ : δ ≤ ρ := (min_le_right _ _).trans (min_le_right _ _)
  let p := fun i ↦ s.obs i w
  let A := fun i ↦ stretchChange q (p i) (u i) m b x y c d
  have hU' : (∑ i ∈ Finset.range n, 2 * stretchRef q d (p i) (u i)) ≤
      2 * K * n * |b| := by
    rw [← Finset.mul_sum, mul_assoc 2 K, mul_assoc 2]
    exact mul_le_mul_of_nonneg_left hu' (by norm_num)
  have hsum := sum_estimate (A := A) (D := D) (m := m) (x := x) (y := y)
    (show 0 ≤ 2 * K by positivity) hF'.le hU' (by
      intro i hil
      exact H d hd (le_min_iff.mp hdt).2 _ (hp i) _ (hup i hil).1 m b x y
        (hmm.trans hδa) (hbb.trans hδa) (hxx.trans hδa) (hyy.trans hδa)
        (hup i hil).2 (hg i hil) hz (hz' i hil)
        (product_small hR' hn' (stretch_window ht.1 ((hbb.trans hδr).trans hr') hn' hb hy)
          (by rw [abs_abs]; exact hmax' i hil)))
  have h₁ := (abs_le.mp (hcen m x (hmm.trans hδr) (hxx.trans hδr))).2
  have h₂ := (abs_le.mp (hcen b y (hbb.trans hδr) (hyy.trans hδr))).1
  refine apply_cost hc hL (Finset.sum_nonneg (fun i _ ↦ sq_nonneg _)) ?_ hgrowth
    (hc' m b (hmm.trans hδρ) (hbb.trans hδρ))
  simp only [A, p, stretchChange, Finset.sum_add_distrib, Finset.sum_sub_distrib,
    ← Finset.mul_sum] at hsum
  unfold lossSS L
  linarith only [hsum, h₁, h₂,
    mul_le_mul_of_nonneg_left hs (show 0 ≤ 8 * (m ^ 2 + b ^ 2) by positivity)]

end Asymptotics.FKMLMixed
