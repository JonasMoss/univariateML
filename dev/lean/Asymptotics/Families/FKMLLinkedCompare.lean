module

public import Asymptotics.Families.FKMLLinkedDef
public import Asymptotics.Families.FKMLHeldResidual
public import Asymptotics.Families.FKMLFractionalLocalization
public import Asymptotics.Families.FKMLJointReportGain
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Signed FKML endpoint score comparisons

## Deviations
The path comparison is an input. Stationarity is unnecessary.
-/

@[expose] public section
noncomputable section
open MeasureTheory ProbabilityTheory Filter Topology Set Asymptotics.Face
open Asymptotics.Edge Asymptotics.Endpoint Asymptotics.FKMLFractional

namespace Asymptotics.FKMLLinked

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {t r δ ε : ℝ}

open Asymptotics.FKMLJoint

private theorem signed {n : ℕ} {A B F E G : ℕ → ℝ} {k d : ℝ}
    (hk : 0 ≤ k)
    (hs : (∀ i < n, B i ≤ A i) ∨ (∀ i < n, A i ≤ B i))
    (he : ∀ i < n, |E i - (A i + F i)| ≤ k * |A i - B i| + d * G i) :
    |(∑ i ∈ Finset.range n, E i) - ∑ i ∈ Finset.range n, A i| ≤
      k * |∑ i ∈ Finset.range n, A i| + (|∑ i ∈ Finset.range n, F i| +
      k * |∑ i ∈ Finset.range n, B i| + d * ∑ i ∈ Finset.range n, G i) := by
  have ha : ∑ i ∈ Finset.range n, |A i - B i| =
      |(∑ i ∈ Finset.range n, A i) - ∑ i ∈ Finset.range n, B i| := by
    rw [← Finset.sum_sub_distrib]
    rcases hs with h | h
    · have hp (i) (hi : i ∈ Finset.range n) := sub_nonneg.mpr (h i (Finset.mem_range.mp hi))
      rw [abs_of_nonneg (Finset.sum_nonneg hp)]
      exact Finset.sum_congr rfl fun i hi ↦ abs_of_nonneg (hp i hi)
    · have hp (i) (hi : i ∈ Finset.range n) := sub_nonpos.mpr (h i (Finset.mem_range.mp hi))
      rw [abs_of_nonpos (Finset.sum_nonpos hp), ← Finset.sum_neg_distrib]
      exact Finset.sum_congr rfl fun i hi ↦ abs_of_nonpos (hp i hi)
  have h := (Finset.abs_sum_le_sum_abs _ _).trans
    (Finset.sum_le_sum (s := Finset.range n) fun i hi ↦ he i (Finset.mem_range.mp hi))
  rw [Finset.sum_sub_distrib, Finset.sum_add_distrib,
    Finset.sum_add_distrib, ← Finset.mul_sum, ← Finset.mul_sum, ha] at h
  let a := ∑ i ∈ Finset.range n, A i
  let b := ∑ i ∈ Finset.range n, B i
  let f := ∑ i ∈ Finset.range n, F i
  let x := ∑ i ∈ Finset.range n, E i
  have hh := abs_add_le (x - (a + f)) f
  rw [show x - (a + f) + f = x - a by ring] at hh
  linarith only [h, hh, mul_le_mul_of_nonneg_left (abs_sub a b) hk]

def pole (t r : ℝ) (p : ℕ → ℝ) (n : ℕ) (h : ℝ) :=
  ∑ i ∈ Finset.range n, poleTerm t r (p i) h

theorem precise [IsProbabilityMeasure P] (ht : t ∈ Frac) (hr : r ∈ Frac)
    {s : IIDSample P unitLaw} {H X : ℕ → Ω → ℝ}
    (hY : SignedPaths t r s H X) :
    ∃ δ : ℝ, 0 < δ ∧ ∀ ε : ℝ, 0 < ε →
    ∀ᶠ i in highProbability P, let p := fun j ↦ s.obs j i.2
      let z := pole t r p i.1 (H i.1 i.2)
      Interior t r p i.1 (H i.1 i.2) ∧ |X i.1 i.2 - z| ≤ ((i.1:ℝ)^δ)⁻¹ * |z| + ε * (i.1:ℝ)^t := by
  obtain ⟨K, C, η, hK, hC, hη, G, hm, hi, hg, hf⟩ := hY
  obtain ⟨δ, hδ, hw⟩ := change_window ht.1 hη hK hC
  refine ⟨δ,hδ,?_⟩
  intro ε hε
  have hbase := (basePole_moment ht hr hδ).small s
  have hrem := (true_remainder ht hr).small s
  have hrate : Tendsto (fun n : ℕ ↦ ((n : ℝ) ^ δ)⁻¹) atTop (𝓝 0) :=
    ((tendsto_rpow_atTop hδ).comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  have htend : Tendsto (fun i : ℕ × Ω ↦ i.1) (highProbability P) atTop :=
    fun _ ha ↦ highProbability_atTop P ha
  have hmean : Tendsto (fun i ↦ empiricalMean s G i.1 i.2) (highProbability P)
      (𝓝 (∫ x, G x ∂unitLaw)) := by
    rw [Metric.tendsto_nhds]
    intro e he
    simpa only [Real.dist_eq] using s.empiricalMean_highProbability hm hi he
  have hbound := (hrem.abs.add hbase.abs).add ((hrate.comp htend).mul hmean)
  simp only [abs_zero, zero_add, zero_mul] at hbound
  filter_upwards [hf, highProbability_atTop P hw, highProbability_atTop P
    (eventually_gt_atTop 0),
    hbound.eventually (gt_mem_nhds hε)] with i fit hi hn he
  obtain ⟨ρ, hρ, hρ', h1, h2⟩ := hi
  obtain ⟨hi,E,hE,hf⟩ := fit
  refine ⟨hi,?_⟩
  have hn' : 0 < (i.1 : ℝ) := by exact_mod_cast hn
  have hh := signed (E := E) (k := ((i.1 : ℝ) ^ δ)⁻¹)
    (d := ((i.1 : ℝ) ^ (1 - t + δ))⁻¹)
    (F := fun j ↦ smoothTerm t r (s.obs j i.2)) (G := fun j ↦ G (s.obs j i.2))
    (by positivity) (pole_sign ht hi) (fun j hj ↦
      (hf j hj ρ hρ hρ').trans (add_le_add (mul_le_mul_of_nonneg_right h1 (abs_nonneg _))
        (mul_le_mul_of_nonneg_right h2 (hg _))))
  rw [hE] at hh
  refine hh.trans (add_le_add le_rfl ?_)
  rw [← div_le_iff₀ (by positivity)]
  refine le_trans (le_of_eq ?_) he.le
  simp only [scaledSum,empiricalMean,Function.comp_apply,abs_div,
    abs_of_pos (Real.rpow_pos_of_pos hn' t),abs_mul,abs_of_pos (Real.rpow_pos_of_pos hn' δ),
    smul_eq_mul,Real.rpow_add hn',Real.rpow_sub hn',Real.rpow_one]
  field_simp

theorem compare [IsProbabilityMeasure P] (ht : t ∈ Frac) (hr : r ∈ Frac)
    {s : IIDSample P unitLaw} {H X : ℕ → Ω → ℝ}
    (hY : SignedPaths t r s H X) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, let p := fun j ↦ s.obs j i.2
      let z := pole t r p i.1 (H i.1 i.2)
      Interior t r p i.1 (H i.1 i.2) ∧ |X i.1 i.2 - z| ≤ |z|/2 + ε * (i.1:ℝ)^t := by
  obtain ⟨δ,hδ,hh⟩ := precise ht hr hY
  have hrate : Tendsto (fun n : ℕ ↦ ((n : ℝ) ^ δ)⁻¹) atTop (𝓝 0) :=
    ((tendsto_rpow_atTop hδ).comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  filter_upwards [hh ε hε,highProbability_atTop P
    (hrate.eventually (ge_mem_nhds (show (0 : ℝ) < 1 / 2 by norm_num)))] with i hi hk
  refine ⟨hi.1,hi.2.trans (add_le_add ?_ le_rfl)⟩
  exact (mul_le_mul_of_nonneg_right hk (abs_nonneg _)).trans_eq (by ring)

theorem anti (ht : t ∈ Frac) {p : ℕ → ℝ} {n : ℕ} {x y : ℝ}
    (hx : Interior t r p n x) (h : x ≤ y) : pole t r p n y ≤ pole t r p n x := by
  apply Finset.sum_le_sum
  intro i hi
  exact mul_le_mul_of_nonneg_left
    (sub_le_sub (inv_anti₀ (hx i (Finset.mem_range.mp hi)).2 (by gcongr)) le_rfl)
    (sub_pos.mpr (exponent ht).1).le

private theorem upper {x p d e : ℝ} (he : 0 ≤ e) (hp : p ≤ e)
    (h : |x - p| ≤ |p| / 2 + d) : x ≤ 2*e + d := by
  have hh := (abs_le.mp h).2
  rcases le_total p 0 with ha | ha
  · rw [abs_of_nonpos ha] at hh
    linarith
  · rw [abs_of_nonneg ha] at hh
    linarith

theorem linked_bound (ht : t ∈ Frac) (hr : r ∈ Frac)
    {p q : ℕ → ℝ} {n : ℕ} {x y c h u d : ℝ}
    (hd : 0 ≤ d) (hx : x + c * y = 0)
    (hf : Interior t r p n h) (hg : Interior r t q n (c * h))
    (hu : Interior t r p n u) (hv : Interior r t q n (c * u))
    (hz : pole t r p n u = 0) (hs : |pole r t q n (c * u)| ≤ d)
    (h1 : |x - pole t r p n h| ≤ |pole t r p n h| / 2 + d)
    (h2 : |y - pole r t q n (c * h)| ≤ |pole r t q n (c * h)| / 2 + d) :
    |x| ≤ (1 + 3 * |c|) * d := by
  have h2' : |-y - -pole r t q n (c*h)| ≤ |-pole r t q n (c*h)|/2 + d := by
    rw [neg_sub_neg,abs_sub_comm,abs_neg]
    exact h2
  rw [abs_le]
  have hcd := mul_nonneg (abs_nonneg c) hd
  rcases le_total h u with hh | hh
  · have hlow := upper (x := -x) (p := -pole t r p n h) (le_refl 0)
      (neg_nonpos.mpr (hz ▸ anti ht hf hh)) (by rw [neg_sub_neg,abs_sub_comm,abs_neg]; exact h1)
    refine ⟨by linarith,?_⟩
    rcases le_total 0 c with hc | hc
    · rw [abs_of_nonneg hc]
      have hl := upper hd (neg_le.mpr ((abs_le.mp hs).1.trans
        (anti hr hg (mul_le_mul_of_nonneg_left hh hc)))) h2'
      linarith [mul_le_mul_of_nonneg_left hl hc]
    · rw [abs_of_nonpos hc]
      have hl := upper hd ((anti hr hv (mul_le_mul_of_nonpos_left hh hc)).trans
        (abs_le.mp hs).2) h2
      linarith [mul_le_mul_of_nonpos_left hl hc]
  · have hhigh := upper (le_refl 0) ((anti ht hu hh).trans_eq hz) h1
    refine ⟨?_,by linarith⟩
    rcases le_total 0 c with hc | hc
    · rw [abs_of_nonneg hc]
      have hl := upper hd ((anti hr hv (mul_le_mul_of_nonneg_left hh hc)).trans
        (abs_le.mp hs).2) h2
      linarith [mul_le_mul_of_nonneg_left hl hc]
    · rw [abs_of_nonpos hc]
      have hl := upper hd (neg_le.mpr ((abs_le.mp hs).1.trans
        (anti hr hg (mul_le_mul_of_nonpos_left hh hc)))) h2'
      linarith [mul_le_mul_of_nonpos_left hl hc]

end Asymptotics.FKMLLinked
