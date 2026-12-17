module
public import Asymptotics.Families.HalfStudentSelectionTail
public import Asymptotics.Families.SkewStudentNormalCDF
public import Asymptotics.Families.LeftEMGEdgePenalty
import all UnivariateML.Family.StudentSkew
import Mathlib.Analysis.PSeries
import Mathlib.Analysis.Normed.Group.Tannery

set_option linter.style.header false

/-! # The moving skew-Student selection penalty

A uniform inverse-square bound on the CDF defect controls the negative
log CDF. The finite-sample argument saturates at large depths, but up
to the last rank the squared reciprocal remains bounded by a constant
times the inverse squared rank. This permits moving trials and nuisance
parameters all the way to the Gaussian boundary.

## Deviations

The pathwise result assumes inverse degrees of freedom in [0,1],
positive limiting transition width and a common affine lower bound on
the retained depths. Zero width is handled by a separate decision.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SkewTHalfPenalty
open SkewStudentCDF Twopiece4GedRaceConvergence Twopiece4GedPathLaw Twopiece4UniformSoftmin

noncomputable def loss (t z : ℝ) := -log (cdfInv t z)

noncomputable def term (c : ℝ) (n : ℕ) (r k d a z : ℝ) :=
  loss k (((z-d)/a)/sqrt (1+k*((z-d)/(n*c*r))^2))

noncomputable def penalty (t : ℝ) (x : ℕ → ℝ) (d a : ℝ) :=
  loss t (-d/a) + ∑' i, loss t ((gap x i - d)/a)

variable {t : ℝ}

theorem cdf_strictMono (ht : t ∈ Icc (0 : ℝ) 1) : StrictMono (cdfInv t) := by
  intro x y hxy
  rcases ht.1.eq_or_lt with h|h
  · simpa [← h, cdfInv] using UnivariateML.SkewLSGaussian.cdf_strictMono hxy
  simpa [cdfInv, h.ne'] using UnivariateML.StudentSkew.cdf_strictMono
    (show 0 < t⁻¹ + 1 by positivity) hxy

theorem cdf_zero (ht : t ∈ Icc (0 : ℝ) 1) : cdfInv t 0 = 1 / 2 := by
  rcases ht.1.eq_or_lt with h|h
  · simp [← h, cdfInv, UnivariateML.SkewLSGaussian.cdf_zero]
  rw [cdfInv, ite_eq_right h.ne']
  exact UnivariateML.StudentSkew.cdf_zero (by positivity)

theorem loss_pos (ht : t ∈ Icc (0 : ℝ) 1) (z : ℝ) : 0 < loss t z := by
  have h := (cdf_strictMono ht (lt_add_one z)).trans_le (cdfInv_le_one ht.1 _)
  exact neg_pos.mpr (log_neg (cdfInv_pos ht.1 z) h)

theorem loss_nonneg (ht : t ∈ Icc (0 : ℝ) 1) (z : ℝ) : 0 ≤ loss t z :=
  (loss_pos ht z).le

theorem loss_continuous (ht : t ∈ Icc (0 : ℝ) 1) : Continuous (loss t) := by
  have h : Continuous (cdfInv t) :=
    cdfInv_continuousOn.comp_continuous (continuous_const.prodMk continuous_id) (fun _ ↦ ht.1)
  exact (h.log fun z ↦ (cdfInv_pos ht.1 z).ne').neg

theorem loss_strictAnti (ht : t ∈ Icc (0 : ℝ) 1) : StrictAnti (loss t) :=
  fun _ _ h ↦ neg_lt_neg (log_lt_log (cdfInv_pos ht.1 _) (cdf_strictMono ht h))

theorem loss_antitone (ht : t ∈ Icc (0 : ℝ) 1) : Antitone (loss t) :=
  (loss_strictAnti ht).antitone

theorem loss_tail : ∃ C : ℝ, 0 < C ∧ ∀ s ∈ Icc (0 : ℝ) 1, ∀ z > 0, loss s z ≤ C / z^2 := by
  obtain ⟨C,hC,h⟩ := HalfStudentSelectionTail.cdf_tail
  refine ⟨2*C, by positivity, ?_⟩
  intro s hs z hz
  have hp := cdfInv_pos hs.1 z
  have hm : 1/2 ≤ cdfInv s z := (cdf_zero hs).symm.le.trans ((cdf_strictMono hs).monotone hz.le)
  have hd : 1 - cdfInv s z ≤ C/z^2 := by
    rw [SkewStudentNormalCDF.cdfInv_eq hs.1]
    have hp' : 0 < 1+s := by positivity [hs.1]
    exact h _ ⟨div_nonneg hs.1 hp'.le, (div_le_iff₀ hp').mpr (by linarith [hs.2])⟩ _ hz
  calc
    loss s z = log (cdfInv s z)⁻¹ := (log_inv _).symm
    _ ≤ (cdfInv s z)⁻¹ - 1 := log_le_sub_one_of_pos (inv_pos.mpr hp)
    _ = (1 - cdfInv s z) / cdfInv s z := by rw [sub_div, one_div, div_self hp.ne']
    _ ≤ 2 * (1 - cdfInv s z) := by
      rw [div_le_iff₀ hp]
      nlinarith only [mul_nonneg (sub_nonneg.mpr (cdfInv_le_one hs.1 z)) (sub_nonneg.mpr hm)]
    _ ≤ 2*C / z^2 := by rw [mul_div_assoc]; gcongr

theorem loss_kernel (ht : t ∈ Icc (0 : ℝ) 1) : SmoothingPenalty.Kernel (loss t) := by
  refine ⟨loss_continuous ht, loss_nonneg ht, loss_antitone ht, ?_⟩
  obtain ⟨C, _, hC⟩ := loss_tail
  have hsub : Ioi (0 : ℝ) ⊆ Icc (0 : ℝ) 1 ∪ Ioi 1 :=
    fun z hz ↦ (le_or_gt z 1).imp (fun h ↦ ⟨le_of_lt hz, h⟩) id
  refine IntegrableOn.mono_set (integrableOn_union.mpr
    ⟨(loss_continuous ht).integrableOn_Icc, ?_⟩) hsub
  refine ((integrableOn_Ioi_rpow_of_lt (by norm_num : (-2:ℝ)< -1) zero_lt_one).const_mul C).mono'
    (loss_continuous ht).aestronglyMeasurable ?_
  filter_upwards [ae_restrict_mem (measurableSet_Ioi (a := (1:ℝ)))] with z hz
  have hz' : 0 < z := zero_lt_one.trans hz
  rw [Real.norm_of_nonneg (loss_nonneg ht _), rpow_neg hz'.le,
    show z^((2:ℝ)) = z^2 by norm_cast, ← div_eq_mul_inv]
  exact hC t ht z hz'

theorem penalty_summable (ht : t ∈ Icc (0 : ℝ) 1) {x : ℕ → ℝ} (hx : ∀ j, 0 < x j)
    (hg : (headTail x).1 ∈ goodTail) (D : ℝ) {A : ℝ} (hA : 0 < A) :
    Summable fun i ↦ loss t ((gap x i - D) / A) := by
  obtain ⟨_, h⟩ := LeftEMGEdgePenalty.gap_bound hx hg
  exact (loss_kernel ht).summable (by norm_num) h D hA

theorem penalty_continuous (ht : t ∈ Icc (0 : ℝ) 1) {x : ℕ → ℝ} (hx : ∀ j, 0 < x j)
    (hg : (headTail x).1 ∈ goodTail) :
    ContinuousOn (fun p : ℝ × ℝ ↦ penalty t x p.1 p.2) {p | 0 < p.2} := by
  obtain ⟨_, h⟩ := LeftEMGEdgePenalty.gap_bound hx hg
  intro p hp
  have hp' : 0 < p.2 := hp
  have hd := continuous_fst.tendsto p
  have ha := continuous_snd.tendsto p
  have h₁ := (loss_continuous ht).continuousAt.tendsto.comp (hd.neg.div ha hp'.ne')
  have h₂ := (loss_kernel ht).tendsto_tsum (by norm_num) h hd ha hp'
  exact (h₁.add h₂).mono_left nhdsWithin_le_nhds

/-- The normalized finite-rank contribution at a moving trial. -/
theorem term_limit {c b D A v : ℝ} {N : ℕ → ℕ} {r k d a z : ℕ → ℝ}
    (hc : 0 < c) (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (hA : 0 < A)
    (hN : Tendsto N atTop atTop) (hr : Tendsto r atTop (𝓝 b)) (hk : Tendsto k atTop (𝓝 t))
    (hk' : ∀ᶠ j in atTop, k j ∈ Icc (0 : ℝ) 1) (hd : Tendsto d atTop (𝓝 D))
    (ha : Tendsto a atTop (𝓝 A)) (hz : Tendsto z atTop (𝓝 v)) :
    Tendsto (fun j ↦ term c (N j) (r j) (k j) (d j) (a j) (z j)) atTop
      (𝓝 (loss t ((v-D)/A))) := by
  have hM := ((tendsto_natCast_atTop_atTop (R := ℝ)).comp hN).atTop_mul_const hc
  have hzero : Tendsto (fun j ↦ (z j - d j) / (N j * c * r j)) atTop (𝓝 0) := by
    simpa only [Pi.div_def, div_div, zero_div, Function.comp_apply] using
      ((hz.sub hd).div_atTop hM).div hr hb.ne'
  have hnorm := ((hk.mul (hzero.pow 2)).const_add 1).sqrt
  simp only [ne_eq, OfNat.ofNat_ne_zero, not_false_eq_true, zero_pow, mul_zero, add_zero,
    sqrt_one] at hnorm
  have harg := ((hz.sub hd).div ha hA.ne').div hnorm one_ne_zero
  rw [div_one] at harg
  have hpair := tendsto_nhdsWithin_of_tendsto_nhds_of_eventually_within
    (s := cdfDomain) _ (hk.prodMk_nhds harg) (hk'.mono fun _ hj ↦ hj.1)
  have h := (cdfInv_continuousOn (t,(v-D)/A) ht.1).tendsto.comp hpair
  exact (h.log (cdfInv_pos ht.1 _).ne').neg

private theorem reciprocal_bound {i U V L a A k : ℝ}
    (hi : 0 < i) (hL : 0 < L) (hU : i / 8 ≤ U) (hV : i * L ≤ V) (ha : 0 < a)
    (ha' : a ≤ A) (hk : k ∈ Icc (0 : ℝ) 1) :
    1 / ((U/a)/sqrt (1+k*(U/V)^2))^2 ≤ (64*A^2 + A^2/L^2) / i^2 := by
  have hUp : 0 < U := lt_of_lt_of_le (by positivity) hU
  have hVp : 0 < V := lt_of_lt_of_le (by positivity) hV
  have hnn : 0 < 1 + k*(U/V)^2 := by positivity [hk.1]
  calc
    _ = a^2/U^2 + a^2*k/V^2 := by
      rw [div_pow, sq_sqrt hnn.le]
      field_simp
    _ ≤ A^2/(i/8)^2 + A^2*1/(i*L)^2 := by gcongr; exacts [hk.1, hk.2]
    _ = _ := by field_simp; ring

private theorem term_bound {c b A : ℝ} (hc : 0 < c) (hb : 0 < b) :
    ∃ C : ℝ, 0 ≤ C ∧ ∀ {i n : ℕ} {r k d a z : ℝ},
      0 < i → i ≤ n → b/2 ≤ r → k ∈ Icc (0 : ℝ) 1 → 0 < a → a ≤ A →
      (i : ℝ)/8 ≤ z-d → ‖term c n r k d a z‖ ≤ C * (1 / (i : ℝ)^2) := by
  obtain ⟨C, hC, h⟩ := loss_tail
  let L := c * (b/2)
  have hL : 0 < L := by unfold L; positivity
  refine ⟨C * (64*A^2 + A^2/L^2), by positivity, ?_⟩
  intro i n r k d a z hi hin hr hk ha ha' hz
  have hi' : 0 < (i : ℝ) := Nat.cast_pos.mpr hi
  have hV : (i : ℝ)*L ≤ n*c*r := by
    unfold L
    rw [← mul_assoc]
    gcongr
  have hp : 0 < (z-d)/a/sqrt (1+k*((z-d)/(n*c*r))^2) :=
    div_pos (div_pos ((show (0 : ℝ) < i /8 by positivity).trans_le hz) ha) (by positivity [hk.1])
  rw [term, Real.norm_of_nonneg (loss_nonneg hk _)]
  apply (h k hk _ hp).trans
  rw [mul_assoc C, ← mul_one_div C, mul_one_div (64*A^2 + A^2/L^2)]
  exact mul_le_mul_of_nonneg_left (reciprocal_bound hi' hL hz hV ha ha' hk) hC.le

/-- A tail majorant suffices for Tannery's theorem, since finitely many
initial ranks are eventually bounded by pointwise convergence. -/
private theorem dominated_tail {f : ℕ → ℕ → ℝ} {g u : ℕ → ℝ}
    (hu : Summable u) (hf : ∀ i, Tendsto (fun j ↦ f j i) atTop (𝓝 (g i)))
    {J : ℕ} (h : ∀ᶠ j in atTop, ∀ i ≥ J, ‖f j i‖ ≤ u i) :
    Tendsto (fun j ↦ ∑' i, f j i) atTop (𝓝 (∑' i, g i)) := by
  let w (i : ℕ) := if i < J then ‖g i‖ + 1 else u i
  have hw : Summable w := hu.congr_atTop <| by
    filter_upwards [eventually_ge_atTop J] with i hi
    exact (ite_eq_right (not_lt.mpr hi)).symm
  refine tendsto_tsum_of_dominated_convergence hw hf ?_
  have hfirst : ∀ᶠ j in atTop, ∀ i ∈ Finset.range J, ‖f j i‖ ≤ ‖g i‖ + 1 := by
    apply (Finset.eventually_all _).mpr
    exact fun i _ ↦ (hf i).norm.eventually (ge_mem_nhds (lt_add_one _))
  filter_upwards [hfirst, h] with j hj h' i
  unfold w
  split
  next hi => exact hj _ (Finset.mem_range.mpr hi)
  next hi => exact h' _ (le_of_not_gt hi)

theorem moving {c b D A B : ℝ} {N : ℕ → ℕ} {r k d a : ℕ → ℝ} {x : ℕ → ℝ} {Z : ℕ → ℕ → ℝ}
    (hc : 0 < c) (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (hA : 0 < A)
    (hN : Tendsto N atTop atTop) (hr : Tendsto r atTop (𝓝 b)) (hk : Tendsto k atTop (𝓝 t))
    (hk' : ∀ᶠ j in atTop, k j ∈ Icc (0 : ℝ) 1) (hd : Tendsto d atTop (𝓝 D))
    (ha : Tendsto a atTop (𝓝 A)) (hZ : ∀ i, Tendsto (fun j ↦ Z j i) atTop (𝓝 (gap x i)))
    (hl : ∀ᶠ j in atTop, ∀ i < N j - 1, 1 / 4 * (i : ℝ) - B ≤ Z j i) :
    Tendsto (fun j ↦ term c (N j) (r j) (k j) (d j) (a j) 0 +
      ∑ i ∈ Finset.range (N j - 1), term c (N j) (r j) (k j) (d j) (a j) (Z j i))
      atTop (𝓝 (penalty t x D A)) := by
  have h0 := term_limit hc hb ht hA hN hr hk hk' hd ha (tendsto_const_nhds (x := (0 : ℝ)))
  simp only [zero_sub] at h0
  apply h0.add
  let f (j i : ℕ) := if i < N j - 1 then
    term c (N j) (r j) (k j) (d j) (a j) (Z j i) else 0
  let g (i : ℕ) := loss t ((gap x i - D) / A)
  have hf (i : ℕ) : Tendsto (fun j ↦ f j i) atTop (𝓝 (g i)) := by
    apply (term_limit hc hb ht hA hN hr hk hk' hd ha (hZ i)).congr'
    filter_upwards [hN.eventually (eventually_ge_atTop (i+2))] with j hj
    exact (ite_eq_left (show i < N j - 1 by omega)).symm
  obtain ⟨C,hC,hbound⟩ := term_bound (A := A+1) hc hb
  obtain ⟨J,hJ⟩ := exists_nat_gt (8 * (B + D + 1))
  have hmajor : ∀ᶠ j in atTop, ∀ i ≥ J+1, ‖f j i‖ ≤ C * (1 / (i : ℝ)^2) := by
    filter_upwards [hl, hk', hr.eventually (le_mem_nhds (half_lt_self hb)),
      ha.eventually (lt_mem_nhds hA), ha.eventually (ge_mem_nhds (lt_add_one _)),
      hd.eventually (ge_mem_nhds (lt_add_one _))] with j hj hjk hjr hja hja' hjd i hi
    unfold f
    split
    next he =>
      refine hbound (by omega) (by omega) hjr hjk hja hja' ?_
      have hij : (J : ℝ) < i := by exact_mod_cast (show J < i by omega)
      linarith only [hij, hJ, hjd, hj i he]
    next => rw [norm_zero]; positivity
  have hu := (Real.summable_one_div_nat_pow.mpr (by decide : 1 < 2)).mul_left C
  apply (dominated_tail hu hf hmajor).congr'
  filter_upwards with j
  rw [tsum_eq_sum (s := Finset.range (N j - 1))]
  · exact Finset.sum_congr rfl fun i hi ↦ ite_eq_left (Finset.mem_range.mp hi)
  · exact fun i hi ↦ ite_eq_right (mt Finset.mem_range.mpr hi)

end Asymptotics.SkewTHalfPenalty
