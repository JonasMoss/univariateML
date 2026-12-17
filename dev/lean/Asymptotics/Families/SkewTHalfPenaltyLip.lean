module

public import Asymptotics.Families.SkewTHalfCompactLip
public import Asymptotics.Families.SkewTHalfTailLip
import Mathlib.Analysis.PSeries

set_option linter.style.header false

/-! # One-sided variation of the skew-t selection penalty

At either endpoint of the inverse degrees of freedom, the cost of
moving back to the endpoint is at most linear in the displacement.
The CDF argument can saturate at large depths, but even the saturated
argument grows at least linearly in rank. Thus the tail constants
decay as rank to the power −3/2 and are summable.

## Deviations

The bound holds along converging paths with positive limiting width,
positive limiting scale and an affine lower bound on retained depths.
The location, width and scale agree in the two penalties.
-/

@[expose] public section

open Real Set Filter Topology
namespace Asymptotics.SkewTHalfPenaltyLip
open SkewTHalfPenalty Twopiece4GedRaceConvergence Twopiece4GedPathLaw Twopiece4UniformSoftmin

variable {t : ℝ}

/-- Even with saturation, the last admissible rank controls the argument. -/
private theorem linear {i U V L a A : ℝ} (hi : 0 < i) (hL : 0 < L)
    (hU : i / 8 ≤ U) (hV : i * L ≤ V) (ha : 0 < a) (ha' : a ≤ A) :
    i / (A * (8 + 1/L)) ≤ (U/a)/sqrt (1+(U/V)^2) := by
  have hUp : 0 < U := lt_of_lt_of_le (by positivity) hU
  have hVp : 0 < V := lt_of_lt_of_le (by positivity) hV
  have hAp := ha.trans_le ha'
  have hs : sqrt (1+(U/V)^2) ≤ 1 + U/V := by
    rw [sqrt_le_iff]
    exact ⟨by positivity, by nlinarith [show 0 < U/V by positivity]⟩
  have hv : i * (U/V) ≤ U * (1/L) := by
    field_simp
    exact hV
  have h : i * sqrt (1+(U/V)^2) ≤ U * (8 + 1/L) := by
    apply (mul_le_mul_of_nonneg_left hs hi.le).trans
    linarith only [hv, hU]
  rw [le_div_iff₀ (by positivity), div_mul_eq_mul_div, div_le_div_iff₀ (by positivity) ha]
  calc
    _ ≤ (U * (8 + 1/L)) * A := by gcongr
    _ = _ := by ring

private theorem fixed {c b D A v : ℝ} {N : ℕ → ℕ} {r k d a z : ℕ → ℝ}
    (hc : 0 < c) (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (hA : 0 < A)
    (hN : Tendsto N atTop atTop) (hr : Tendsto r atTop (𝓝 b))
    (hk' : ∀ᶠ j in atTop, k j ∈ Icc (0 : ℝ) 1) (hd : Tendsto d atTop (𝓝 D))
    (ha : Tendsto a atTop (𝓝 A)) (hz : Tendsto z atTop (𝓝 v)) :
    ∃ C > (0 : ℝ), ∀ᶠ j in atTop,
      term c (N j) (r j) t (d j) (a j) (z j) -
        term c (N j) (r j) (k j) (d j) (a j) (z j) ≤ C * |k j - t| := by
  have hM := ((tendsto_natCast_atTop_atTop (R := ℝ)).comp hN).atTop_mul_const hc
  have hzero : Tendsto (fun j ↦ (z j - d j) / (N j * c * r j)) atTop (𝓝 0) := by
    simpa only [Pi.div_def, div_div, zero_div, Function.comp_apply] using
      ((hz.sub hd).div_atTop hM).div hr hb.ne'
  let B := |(v-D)/A| + 1
  obtain ⟨C,hC,h⟩ := SkewTHalfCompactLip.compact B
  refine ⟨C,hC,?_⟩
  filter_upwards [hk', ((hz.sub hd).div ha hA.ne').abs.eventually
    (ge_mem_nhds (lt_add_one _)), hzero.abs.eventually
    (ge_mem_nhds (show |(0:ℝ)| < B by rw [abs_zero]; unfold B; positivity))] with j hj hv hw
  rw [abs_sub_comm (k j) t]
  exact (le_abs_self _).trans (h t ht (k j) hj _ _ hv hw)

private theorem rescale {C e i M u : ℝ} (hC : 0 < C) (he : 0 ≤ e)
    (hi : 0 < i) (hM : 0 < M) (hu : i / M ≤ u) :
    C * e / u ^ (3/2 : ℝ) ≤ (C * M ^ (3/2 : ℝ) * (1 / i ^ (3/2 : ℝ))) * e := by
  calc
    _ ≤ C * e / (i / M) ^ (3/2 : ℝ) := by gcongr
    _ = _ := by rw [Real.div_rpow hi.le hM.le, div_div_eq_mul_div]; ring

/-- Cost of restoring an endpoint at fixed fitted geometry, uniformly
over the growing number of observations along the given path. -/
theorem moving {c b D A B : ℝ} {N : ℕ → ℕ} {r k d a : ℕ → ℝ} {x : ℕ → ℝ} {Z : ℕ → ℕ → ℝ}
    (hc : 0 < c) (hb : 0 < b) (ht : t ∈ ({0,1} : Set ℝ)) (hA : 0 < A)
    (hN : Tendsto N atTop atTop) (hr : Tendsto r atTop (𝓝 b)) (hk : Tendsto k atTop (𝓝 t))
    (hk' : ∀ᶠ j in atTop, k j ∈ Icc (0 : ℝ) 1) (hd : Tendsto d atTop (𝓝 D))
    (ha : Tendsto a atTop (𝓝 A)) (hZ : ∀ i, Tendsto (fun j ↦ Z j i) atTop (𝓝 (gap x i)))
    (hl : ∀ᶠ j in atTop, ∀ i < N j - 1, 1 / 4 * (i : ℝ) - B ≤ Z j i) :
    ∃ K > (0 : ℝ), ∀ᶠ j in atTop,
      term c (N j) (r j) t (d j) (a j) 0 +
        ∑ i ∈ Finset.range (N j - 1), term c (N j) (r j) t (d j) (a j) (Z j i) ≤
      (term c (N j) (r j) (k j) (d j) (a j) 0 +
        ∑ i ∈ Finset.range (N j - 1), term c (N j) (r j) (k j) (d j) (a j) (Z j i)) +
        K * |k j - t| := by
  have ht' : t ∈ Icc (0 : ℝ) 1 := by
    simp only [mem_insert_iff, mem_singleton_iff] at ht
    rcases ht with rfl | rfl <;> norm_num
  obtain ⟨C₀,hC₀,h₀⟩ := fixed hc hb ht' hA hN hr hk' hd ha (tendsto_const_nhds (x := (0 : ℝ)))
  choose F hF hfixed using fun i ↦ fixed hc hb ht' hA hN hr hk' hd ha (hZ i)
  obtain ⟨C,hC,hshift⟩ := SkewTHalfTailLip.shift
  let L := c * (b/2)
  have hL : 0 < L := by unfold L; positivity
  let M := (A+1) * (8 + 1/L)
  have hM : 0 < M := by unfold M; positivity
  obtain ⟨J,hJ⟩ := exists_nat_gt (max M (8 * (B + D + 1)))
  let w (i : ℕ) := if i < J then F i else C * M ^ (3/2 : ℝ) * (1 / (i : ℝ) ^ (3/2 : ℝ))
  have hw (i : ℕ) : 0 ≤ w i := by
    unfold w
    split
    · exact (hF i).le
    · positivity
  have hs : Summable w := by
    apply ((Real.summable_one_div_nat_rpow.mpr (by norm_num : (1:ℝ) < 3/2)).mul_left
      (C * M ^ (3/2 : ℝ))).congr_atTop
    filter_upwards [eventually_ge_atTop J] with i hi
    exact (ite_eq_right (not_lt.mpr hi)).symm
  refine ⟨C₀ + ∑' i, w i, add_pos_of_pos_of_nonneg hC₀ (tsum_nonneg hw), ?_⟩
  have hfirst := (Finset.eventually_all (Finset.range J)).mpr (fun i _ ↦ hfixed i)
  have hne : ∀ᶠ j in atTop, |k j - t| ≤ 1/2 :=
    (hk.sub_const t).abs.eventually (ge_mem_nhds (by simp))
  filter_upwards [h₀,hfirst,hne,hl,hk',hr.eventually (le_mem_nhds (half_lt_self hb)),
    ha.eventually (lt_mem_nhds hA), ha.eventually (ge_mem_nhds (lt_add_one _)),
    hd.eventually (ge_mem_nhds (lt_add_one _))] with j hj₀ hfirst' hjne hj hjk hjr hja hja' hjd
  rw [← sub_le_iff_le_add', add_sub_add_comm, add_mul, ← Finset.sum_sub_distrib]
  refine add_le_add hj₀ ?_
  apply le_trans _ (mul_le_mul_of_nonneg_right
    (hs.sum_le_tsum (Finset.range (N j - 1)) (fun i _ ↦ hw i)) (abs_nonneg _))
  rw [Finset.sum_mul]
  refine Finset.sum_le_sum fun i hi ↦ ?_
  unfold w
  split
  next h => exact hfirst' i (Finset.mem_range.mpr h)
  next h =>
    have hij : (J : ℝ) ≤ i := by exact_mod_cast le_of_not_gt h
    have hMi := ((le_max_left _ _).trans hJ.le).trans hij
    have hi' := hM.trans_le hMi
    have hin := Finset.mem_range.mp hi
    have hV : (i : ℝ)*L ≤ N j*c*r j := by
      unfold L
      rw [← mul_assoc]
      have : i ≤ N j := by omega
      gcongr
    have hU : (i : ℝ)/8 ≤ Z j i - d j := by
      linarith only [hij, (le_max_right _ _).trans hJ.le, hjd, hj i hin]
    have hu := linear hi' hL hU hV hja hja'
    have hu' := (one_le_div hM).mpr hMi
    exact (hshift t ht (k j) hjk hjne _ _ (hu'.trans hu)).trans
      (rescale hC (abs_nonneg _) hi' hM hu)

#print axioms moving

end Asymptotics.SkewTHalfPenaltyLip
end
