module

public import Asymptotics.Families.SupportEdgeSpacing
public import Asymptotics.Families.SupportFractionalInverseMoment
public import Asymptotics.Threshold.Contact
public import Asymptotics.Endpoint.UnitLimit
import all UnivariateML.Family.Endpoint

set_option linter.style.header false

/-!
# Inverse gaps after removal of a single extreme

A fractional inverse moment bounds the unshifted sum. Relative spacing
then gives the same negligible order uniformly in the fitted endpoint.

## Deviations

Distances are iid from an atomless unit-exponent edge with a local
density. The result is o in probability at n√n, sufficient for the
score equation. It makes no assertion of an n log n bound.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.Endpoint.UnitProfile

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν] {c : ℝ} {p : ℝ → ℝ}

private theorem fraction_bound {n : ℕ} (d : Fin n → ℝ) (hd : ∀ i, 0 < d i) :
    ∑ i, (d i)⁻¹ ≤ (∑ i, (d i) ^ (-(3 / 4 : ℝ))) ^ (4 / 3 : ℝ) := by
  let f := fun i ↦ (d i) ^ (-(3 / 4 : ℝ))
  let S := ∑ i, f i
  have hf (i) : 0 ≤ f i := rpow_nonneg (hd i).le _
  have hs : 0 ≤ S := Finset.sum_nonneg fun i _ ↦ hf i
  calc
    _ ≤ ∑ i, f i * S ^ (1 / 3 : ℝ) := by
      apply Finset.sum_le_sum
      intro i hi
      have h : f i ≤ S := Finset.single_le_sum (fun j _ ↦ hf j) hi
      refine le_trans ?_ (mul_le_mul_of_nonneg_left (rpow_le_rpow (hf i) h
        (by norm_num : 0 ≤ (1 / 3 : ℝ))) (hf i))
      unfold f
      rw [← rpow_mul (hd i).le, ← rpow_add (hd i)]
      norm_num
      rw [rpow_neg (hd i).le, rpow_one]
    _ = _ := by
      rw [← Finset.sum_mul]
      change S * S ^ (1 / 3 : ℝ) = S ^ (4 / 3 : ℝ)
      rcases hs.eq_or_lt with h | h
      · rw [← h, zero_mul, zero_rpow (by norm_num : (4 / 3 : ℝ) ≠ 0)]
      rw [show (4 / 3 : ℝ) = 1 + 1 / 3 by norm_num, rpow_add h, rpow_one]

theorem inverse_sum_small (he : Edge.EdgeLaw ν c 1) (hp : Edge.EdgeDensity ν c 1 p)
    (s : IIDSample P ν) :
    TendstoInMeasure P (fun (n : ℕ) w ↦
      (∑ i : Fin n, (s.obs i w)⁻¹) / ((n : ℝ) * sqrt n)) atTop (fun _ ↦ 0) := by
  let f (x : ℝ) := x ^ (-(3 / 4 : ℝ))
  have hf : Measurable f := by unfold f; fun_prop
  have hi : Integrable f ν :=
    SupportFractionalInverseMoment.integrable_rpow_neg he hp (by norm_num) (by norm_num)
  have hd : ∀ᵐ w ∂P, ∀ i, 0 < s.obs i w := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0 < x) by fun_prop)).mpr he.distance_pos
  apply tendstoInMeasure_of_tendsto_ae
  · intro n
    exact ((Finset.aemeasurable_fun_sum _ fun (i : Fin n) _ ↦
      (s.law (i : ℕ)).aemeasurable.inv).div_const _).aestronglyMeasurable
  filter_upwards [hd, s.empiricalMean_tendsto_ae hf hi] with w hw h
  have hpow : Tendsto (fun n : ℕ ↦ (n : ℝ) ^ (-(1 / 6 : ℝ))) atTop (𝓝 0) :=
    (tendsto_rpow_neg_atTop (by norm_num : 0 < (1 / 6 : ℝ))).comp tendsto_natCast_atTop_atTop
  have hlim := hpow.mul ((Real.continuous_rpow_const (by norm_num :
    0 ≤ (4 / 3 : ℝ))).continuousAt.tendsto.comp h)
  rw [zero_mul] at hlim
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim ?_ ?_
  · exact Eventually.of_forall fun n ↦ div_nonneg
      (Finset.sum_nonneg fun i _ ↦ (inv_pos.mpr (hw i)).le) (by positivity)
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  have hn' : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  have hsum : (∑ i : Fin n, f (s.obs i w)) = n * empiricalMean s f n w := by
    rw [empiricalMean, smul_eq_mul, mul_inv_cancel_left₀ hn'.ne', ← Fin.sum_univ_eq_sum_range]
  have hnn : 0 ≤ empiricalMean s f n w := by
    unfold empiricalMean f
    exact mul_nonneg (inv_pos.mpr hn').le (Finset.sum_nonneg fun i _ ↦
      rpow_nonneg (hw i).le _)
  refine (div_le_div_of_nonneg_right (fraction_bound (fun i : Fin n ↦ s.obs i w)
    (fun i ↦ hw i)) (by positivity : 0 ≤ (n : ℝ) * sqrt n)).trans_eq ?_
  change (∑ i : Fin n, f (s.obs i w)) ^ (4 / 3 : ℝ) / _ = _ *
    (empiricalMean s f n w) ^ (4 / 3 : ℝ)
  rw [hsum, Real.mul_rpow hn'.le hnn, mul_div_right_comm, Real.sqrt_eq_rpow]
  have heq : (n : ℝ) ^ (4 / 3 : ℝ) / (n * (n : ℝ) ^ (1 / 2 : ℝ)) =
      (n : ℝ) ^ (-(1 / 6 : ℝ)) := by
    rw [show (n : ℝ) * (n : ℝ) ^ (1 / 2 : ℝ) = (n : ℝ) ^ (1 + 1 / 2 : ℝ) by
      rw [rpow_add hn', rpow_one], ← rpow_sub hn']
    norm_num
  rw [heq]

/-- The bound holds simultaneously for every nonnegative clearance h.
In particular the fitted endpoint may depend on the entire sample. -/
theorem residual_small [NullSingletonClass ν] (he : Edge.EdgeLaw ν c 1)
    (hp : Edge.EdgeDensity ν c 1 p) (s : IIDSample P ν) {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ nw in Face.highProbability P, ∃ j : Fin nw.1,
      s.obs j nw.2 = Threshold.sampleMin s nw.1 nw.2 ∧
      ∀ h ≥ (0 : ℝ), (∀ i ∈ Finset.univ.erase j,
        0 < s.obs i nw.2 - Threshold.sampleMin s nw.1 nw.2 + h) ∧
        (∑ k ∈ Finset.univ.erase j,
          (s.obs k nw.2 - Threshold.sampleMin s nw.1 nw.2 + h)⁻¹) /
            ((nw.1 : ℝ) * sqrt nw.1) < ε := by
  rw [Face.highProbability_iff]
  refine tendsto_order.mpr ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le bot_le, ?_⟩
  intro η hη
  have hhalf : 0 < η / 2 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
  obtain ⟨b, hb, hb'⟩ := exists_between hhalf
  have hfin := hb'.trans_le le_top
  have hb0 := ENNReal.toReal_pos hb.ne' hfin.ne
  obtain ⟨W, hW, hrel⟩ := SupportEdgeSpacing.relative_clearance he hp le_rfl s
    (Threshold.ae_injective_obs s) b.toReal hb0
  have hw : 0 < W := by linarith
  have htail := (tendstoInMeasure_iff_norm.mp (inverse_sum_small he hp s)
    (ε / W) (div_pos hε hw)).eventually (Iio_mem_nhds hhalf)
  have hd : ∀ᵐ w ∂P, ∀ i, 0 < s.obs i w := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0 < x) by fun_prop)).mpr he.distance_pos
  filter_upwards [hrel, htail, eventually_gt_atTop (0 : ℕ)] with n hr ht hn
  have ha := ((ENNReal.toReal_lt_toReal (measure_ne_top _ _) hfin.ne).mp hr).trans hb'
  refine lt_of_le_of_lt (le_trans (measure_mono_ae ?_) (measure_union_le _ _))
    ((ENNReal.add_lt_add ha ht).trans_le (ENNReal.add_halves η).le)
  filter_upwards [hd] with w hpos
  intro hfail
  by_contra hh
  simp only [mem_union, mem_ofPred_eq, not_or, not_not, not_le, sub_zero] at hh
  obtain ⟨⟨j, hj, hgap⟩, hv⟩ := hh
  apply hfail
  refine ⟨j, hj, ?_⟩
  intro h hh
  have hlow (i : Fin n) (hi : i ∈ Finset.univ.erase j) :
      s.obs i w / W ≤ s.obs i w - Threshold.sampleMin s n w + h :=
    (hgap i (Finset.mem_erase.mp hi).1).trans (le_add_of_nonneg_right hh)
  have hbound (i : Fin n) (hi : i ∈ Finset.univ.erase j) :
      (s.obs i w - Threshold.sampleMin s n w + h)⁻¹ ≤ W * (s.obs i w)⁻¹ := by
    rw [← div_eq_mul_inv, ← inv_div]
    exact inv_anti₀ (div_pos (hpos i) hw) (hlow i hi)
  have H := (Finset.sum_le_sum hbound).trans
    (Finset.sum_le_sum_of_subset_of_nonneg (Finset.erase_subset _ _)
      (fun i _ _ ↦ (mul_pos hw (inv_pos.mpr (hpos i))).le))
  rw [← Finset.mul_sum] at H
  refine ⟨fun i hi ↦ (div_pos (hpos i) hw).trans_le (hlow i hi), ?_⟩
  refine lt_of_le_of_lt (div_le_div_of_nonneg_right H (by positivity :
    0 ≤ (n : ℝ) * sqrt n)) ?_
  rw [mul_div_assoc, mul_comm W, ← lt_div_iff₀ hw]
  exact (le_abs_self _).trans_lt hv

/-- Profile bounds together with the full endpoint score, before isolating
the extreme. At contact no differentiation at a pole is required. -/
structure ScoreComparison {n : ℕ} (D : Fin n → ℝ) (a z r k α h y δ : ℝ) : Prop where
  shape : 1 ≤ α
  gain : let t := sqrt n * (α - 1)
         ∃ g : ℝ, 0 ≤ g ∧ (max z 0) ^ 2 ≤ g + δ ∧
           g ≤ 2 * z * t - t ^ 2 + δ * (t + t ^ 2)
  score : (h = 0 ∧ α = 1) ∨ (0 < h ∧ ∃ d : ℝ, |d - 1| ≤ δ ∧
    (α - 1) * (∑ i, (D i + h)⁻¹) = (n : ℝ) / a * d)
  regular : let t := sqrt n * (α - 1)
            |y - (r + k * t)| ≤ δ * (1 + t)

/-- The residual bound applies to the random winner without conditioning
on its depth or clearance. D in the score is centered at the sample minimum. -/
theorem of_endpoint_score [NullSingletonClass ν] (he : Edge.EdgeLaw ν c 1)
    (hp : Edge.EdgeDensity ν c 1 p) (s : IIDSample P ν) {a k : ℝ} (ha : 0 < a)
    {z r α h y : ℕ → Ω → ℝ}
    (hc : ∀ δ > (0 : ℝ), ∀ᶠ nw in Face.highProbability P,
      ScoreComparison (fun i : Fin nw.1 ↦ s.obs i nw.2 - Threshold.sampleMin s nw.1 nw.2)
        a (z nw.1 nw.2) (r nw.1 nw.2) k (α nw.1 nw.2) (h nw.1 nw.2) (y nw.1 nw.2) δ) :
    Approximates P z r (rootNError α 1)
      (fun n w ↦ (n : ℝ) * sqrt n * h n w / a) y k := by
  intro δ hδ
  filter_upwards [hc δ hδ, residual_small he hp s (div_pos hδ ha),
    Face.highProbability_atTop P (eventually_gt_atTop (0 : ℕ))] with nw H hs hn
  rcases nw with ⟨n, w⟩
  dsimp only at H hs hn ⊢
  have hh : 0 ≤ h n w := H.score.elim (fun q ↦ q.1.ge) (fun q ↦ q.1.le)
  refine ⟨mul_nonneg (sqrt_nonneg _) (sub_nonneg.mpr H.shape), by positivity,
    H.gain, ?_, H.regular⟩
  obtain ⟨j, hj, hj'⟩ := hs
  obtain ⟨hpos, hsum⟩ := hj' _ hh
  let S := ∑ i ∈ Finset.univ.erase j, (s.obs i w - Threshold.sampleMin s n w + h n w)⁻¹
  have hS : 0 ≤ S := Finset.sum_nonneg fun i hi ↦ (inv_pos.mpr (hpos i hi)).le
  obtain ⟨d, hd, heq⟩ : ∃ d : ℝ, |d - 1| ≤ δ ∧ ((h n w = 0 ∧ α n w = 1) ∨
      (0 < h n w ∧ (α n w - 1) * ((h n w)⁻¹ + S) = (n : ℝ) / a * d)) := by
    rcases H.score with h0 | ⟨h1, d, hd, h2⟩
    · exact ⟨1, by simpa using hδ.le, Or.inl h0⟩
    · refine ⟨d, hd, Or.inr ⟨h1, ?_⟩⟩
      rw [← Finset.add_sum_erase _ _ (Finset.mem_univ j), hj, sub_self, zero_add] at h2
      exact h2
  refine ⟨d, _, hd, ?_, endpoint_balance hn ha heq⟩
  rw [abs_of_nonneg (by positivity), mul_div_assoc, mul_comm a]
  exact (lt_div_iff₀ ha |>.mp hsum).le

/-- The normalized singular part multiplies the root-n shape depth.
Here m is the minimum distance and h is clearance above the maximum. -/
noncomputable def logShift {n : ℕ} (D : Fin n → ℝ) (m h : ℝ) : ℝ :=
  (∑ i, (log (D i - m + h) - log (D i))) / sqrt n

private theorem log_bounds {n : ℕ} (D : Fin n → ℝ) {m h : ℝ} (hm : 0 < m)
    (hmin : ∀ i, m ≤ D i) (hh : 0 < h) :
    let S := (∑ i, (D i)⁻¹) / sqrt n;
    -(m * (1 + m / h)) * S ≤ logShift D m h ∧ logShift D m h ≤ h * S := by
  intro S
  have hd (i : Fin n) := hm.trans_le (hmin i)
  have hy (i : Fin n) : 0 < D i - m + h := by linarith [hmin i]
  unfold logShift
  dsimp [S]
  rw [← mul_div_assoc, ← mul_div_assoc, Finset.mul_sum, Finset.mul_sum]
  constructor
  · apply div_le_div_of_nonneg_right _ (sqrt_nonneg _)
    apply Finset.sum_le_sum
    intro i _
    have hle := log_le_sub_one_of_pos (div_pos (hd i) (hy i))
    rw [log_div (hd i).ne' (hy i).ne'] at hle
    have haux : D i / (D i - m + h) - 1 ≤ m * (1 + m / h) * (D i)⁻¹ := by
      have h1 : D i / (D i - m + h) - 1 ≤ m / (D i - m + h) := by
        rw [sub_le_iff_le_add, div_le_iff₀ (hy i), add_mul, div_mul_cancel₀ _ (hy i).ne']
        linarith
      apply h1.trans
      rw [← div_eq_mul_inv, div_le_div_iff₀ (hy i) (hd i)]
      have h2 : D i ≤ (1 + m / h) * (D i - m + h) := by
        rw [add_mul, one_mul]
        have h3 := mul_le_mul_of_nonneg_left (show h ≤ D i - m + h by linarith [hmin i])
          (div_pos hm hh).le
        rw [div_mul_cancel₀ _ hh.ne'] at h3
        linarith
      rw [mul_assoc]
      exact mul_le_mul_of_nonneg_left h2 hm.le
    rw [neg_mul]
    linarith
  · apply div_le_div_of_nonneg_right _ (sqrt_nonneg _)
    apply Finset.sum_le_sum
    intro i _
    have hle := log_le_sub_one_of_pos (div_pos (hy i) (hd i))
    rw [log_div (hy i).ne' (hd i).ne'] at hle
    apply hle.trans
    rw [← div_eq_mul_inv, sub_le_iff_le_add, div_le_iff₀ (hd i), add_mul,
      div_mul_cancel₀ _ (hd i).ne']
    linarith

/-- A single high-probability event bounds the upper shift at every
positive clearance and gives a feasible lower trial at ε/n. The latter
needs only a bound C on the normalized minimum, available by tightness. -/
theorem log_trials (he : Edge.EdgeLaw ν c 1) (hp : Edge.EdgeDensity ν c 1 p)
    (s : IIDSample P ν) {C ε : ℝ} (hC : 0 < C) (hε : 0 < ε) :
    ∀ᶠ nw in Face.highProbability P,
      let n := nw.1
      let m := Threshold.sampleMin s n nw.2
      let D := fun i : Fin n ↦ s.obs i nw.2
      (∀ h > (0 : ℝ), logShift D m h ≤ ε * (n * h)) ∧
      (n * m ≤ C → -ε ≤ logShift D m (ε / n)) := by
  let B := C * (1 + C / ε)
  have hB : 0 < B := by unfold B; positivity
  let δ := min ε (ε / B)
  have hδ : 0 < δ := lt_min hε (div_pos hε hB)
  have hd : ∀ᵐ w ∂P, ∀ i, 0 < s.obs i w := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0 < x) by fun_prop)).mpr he.distance_pos
  have hsmall : ∀ᶠ nw in Face.highProbability P, (∀ i, 0 < s.obs i nw.2) ∧
      (∑ i : Fin nw.1, (s.obs i nw.2)⁻¹) / ((nw.1 : ℝ) * sqrt nw.1) < δ := by
    rw [Face.highProbability_iff]
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
      (tendstoInMeasure_iff_norm.mp (inverse_sum_small he hp s) δ hδ) (fun _ ↦ bot_le) ?_
    intro n
    apply measure_mono_ae
    filter_upwards [hd] with w hw
    simp only [hw, forall_const, true_and, not_lt, sub_zero]
    exact fun h ↦ h.trans (le_abs_self _)
  filter_upwards [hsmall, Face.highProbability_atTop P (eventually_gt_atTop (0 : ℕ))]
    with nw hs hn
  rcases nw with ⟨n, w⟩
  dsimp only at hs hn ⊢
  have hn' : 0 < (n : ℝ) := by positivity
  let m := Threshold.sampleMin s n w
  let D := fun i : Fin n ↦ s.obs i w
  obtain ⟨hmin, j, hj⟩ := UnivariateML.Endpoint.min_spec hn D
  rw [← Threshold.sampleMin_eq_fin s hn] at hmin hj
  have hm : 0 < m := by unfold m; rw [← hj]; exact hs.1 j
  let S := (∑ i, (D i)⁻¹) / sqrt n
  have hs' : S ≤ δ * n := by
    apply (div_le_iff₀ hn').mp
    unfold S
    rw [← div_mul_eq_div_div, mul_comm]
    exact hs.2.le
  constructor
  · intro h hh
    apply (log_bounds D hm hmin hh).2.trans
    calc
      _ ≤ h * (ε * n) := mul_le_mul_of_nonneg_left
        (hs'.trans (mul_le_mul_of_nonneg_right (min_le_left _ _) hn'.le)) hh.le
      _ = _ := by ring
  intro hc
  apply le_trans _ (log_bounds D hm hmin (div_pos hε hn')).1
  rw [neg_mul, neg_le_neg_iff]
  have hr : m / (ε / (n : ℝ)) ≤ C / ε := by
    rw [div_div_eq_mul_div, mul_comm]
    exact div_le_div_of_nonneg_right hc hε.le
  calc
    _ ≤ m * (1 + m / (ε / n)) * (δ * n) := mul_le_mul_of_nonneg_left hs' (by positivity)
    _ = n * m * (1 + m / (ε / n)) * δ := by ring
    _ ≤ B * δ := mul_le_mul_of_nonneg_right
      (mul_le_mul hc (by gcongr) (by positivity) hC.le) hδ.le
    _ ≤ ε := by rw [mul_comm]; exact (le_div_iff₀ hB).mp (min_le_right _ _)

end Asymptotics.Endpoint.UnitProfile

end
