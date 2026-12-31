module

public import Asymptotics.Families.FKMLContactFreeRate
import all Asymptotics.Families.FKMLContactClearance
import Mathlib.Tactic

set_option linter.style.header false

/-! # Free contact clearance relative to the shape deficit

Issue #165. Only a tight number of observations can lie within 1/n
of the minimum. Split them off before applying the reciprocal bound
to the stationary contact score.

## Deviations
Canonical left contact, free contact shape and at least one of location
and scale free. This is an upper bound in probability, with no lower
bound or assertion of a limiting constant.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ico (-1 : ℝ) 1) {Q : ℕ → Ω → Chart} {f : Free}

private def hit (R : ℝ) (n : ℕ) : ℝ → ℝ := (Ioc 0 ((R + 1) / n)).indicator 1

private def hits (R : ℝ) (n : ℕ) (w : Ω) := ∑ j ∈ Finset.range n, hit R n (s.obs j w)

private theorem hit_integrable (R : ℝ) (n : ℕ) : Integrable (hit R n) unitLaw :=
  (integrable_const (1 : ℝ)).indicator measurableSet_Ioc

omit [IsProbabilityMeasure P] in
private theorem hits_integrable (R : ℝ) (n : ℕ) : Integrable (hits s R n) P :=
  integrable_finsetSum _ fun i _ ↦ (s.law i).integrable_comp (hit_integrable R n)

omit [IsProbabilityMeasure P] in
private theorem hits_nonneg (R : ℝ) (n : ℕ) (w : Ω) : 0 ≤ hits s R n w :=
  Finset.sum_nonneg fun _ _ ↦ indicator_nonneg (fun _ _ ↦ zero_le_one) _

private theorem hits_tight {R : ℝ} (hR : 0 < R) : BoundedInProbability P (hits s R) := by
  intro η hη
  have hl : Tendsto (fun K : ℝ ↦ (R + 1) / K) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop tendsto_id
  have hl' := ENNReal.tendsto_ofReal hl
  rw [ENNReal.ofReal_zero] at hl'
  obtain ⟨K, hK, he⟩ := ((eventually_gt_atTop (0 : ℝ)).and (hl'.eventually_lt_const hη)).exists
  refine ⟨K, hK.le, ?_⟩
  filter_upwards [eventually_gt_atTop 0] with n hn
  have hn' : 0 < (n : ℝ) := by positivity
  have hmean (j : ℕ) : (∫ w, hit R n (s.obs j w) ∂P) ≤ (R + 1) / n := by
    apply ((s.law j).integral_comp (hit_integrable R n).aestronglyMeasurable).trans_le
    rw [hit, integral_indicator_one measurableSet_Ioc, measureReal_def]
    have h := Measure.restrict_le_self (μ := (volume : Measure ℝ)) (s := Ioo 0 1)
      (Ioc 0 ((R + 1) / (n : ℝ)))
    rw [Real.volume_Ioc, sub_zero] at h
    exact (ENNReal.toReal_mono ENNReal.ofReal_ne_top h).trans_eq
      (ENNReal.toReal_ofReal (by positivity))
  have hi : (∫ w, hits s R n w ∂P) ≤ R + 1 := by
    unfold hits
    rw [integral_finsetSum (f := fun j w ↦ hit R n (s.obs j w)) _
      (fun j _ ↦ (s.law j).integrable_comp (hit_integrable R n))]
    apply (Finset.sum_le_sum (fun j _ ↦ hmean j)).trans_eq
    rw [Finset.sum_const, Finset.card_range, nsmul_eq_mul, mul_div_cancel₀ _ hn'.ne']
  have hbound := (mul_meas_ge_le_integral_of_nonneg
    (Eventually.of_forall (hits_nonneg s R n)) (hits_integrable s R n) K).trans hi
  refine lt_of_le_of_lt (measure_mono (t := {w | K ≤ hits s R n w}) ?_) ?_
  · intro w hw
    simpa [Real.norm_eq_abs, abs_of_nonneg (hits_nonneg s R n w)] using
      (show K < ‖hits s R n w‖ from hw).le
  rw [← ENNReal.ofReal_toReal (measure_ne_top P _)]
  exact (ENNReal.ofReal_le_ofReal ((le_div_iff₀' hK).mpr hbound)).trans_lt he

private theorem inverse_split {R x m e p : ℝ} {n : ℕ} (hn : 0 < (n : ℝ))
    (hm : (n : ℝ) * m ≤ R) (hx : m ≤ x) (he : 0 < m - e) (hp : 0 < p) (hpx : p ≤ x) :
    1 + (x - e)⁻¹ ≤ 2 * (1 + (x - (m-(n : ℝ)⁻¹))⁻¹) + hit R n p * (m - e)⁻¹ := by
  have hu : 0 < x - (m-(n : ℝ)⁻¹) := by linarith [inv_pos.mpr hn]
  have hv : 0 < x - e := by linarith
  by_cases h : p ≤ (R + 1) / n
  · rw [hit, indicator_of_mem (show p ∈ Ioc 0 ((R + 1) / n) from ⟨hp,h⟩), Pi.one_apply, one_mul]
    linarith [(inv_le_inv₀ hv he).mpr (by linarith), inv_pos.mpr hu]
  rw [hit, indicator_of_notMem (show p ∉ Ioc 0 ((R + 1) / n) from fun z ↦ h z.2),
    zero_mul, add_zero, mul_add, mul_one]
  refine add_le_add (by norm_num) ?_
  rw [← div_eq_mul_inv, le_div_iff₀ hu, inv_mul_eq_div, div_le_iff₀ hv]
  have hfar : m + (n : ℝ)⁻¹ < p := by
    apply lt_of_le_of_lt _ (lt_of_not_ge h)
    rw [le_div_iff₀' hn, mul_add, mul_inv_cancel₀ hn.ne']
    exact add_le_add_left hm _
  linarith

private theorem absorb {N c δ g A H : ℝ} (hc : 0 < c) (hd : 0 < δ) (hg : 0 < g)
    (h₁ : c * N ≤ 100 * δ * (A + H * g⁻¹)) (h₂ : 100 * δ * A < c / 2 * N) :
    N * g / δ ≤ 200 / c * H := by
  rw [mul_add] at h₁
  have h₃ : c * N ≤ 200 * δ * H * g⁻¹ := by linarith
  rw [← div_eq_mul_inv, le_div_iff₀ hg] at h₃
  field_simp
  linarith

include ht in
/-- A moving contact endpoint meets the observation exactly when the
contact shape is one, up to an event of vanishing probability. -/
theorem pin_iff (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q)
    (hf : f.fast = true) (hu : f.loc = true ∨ f.scale = true) :
    ∀ᶠ i in highProbability P,
      sampleMin (leftGaps s 1 t) i.1 i.2 - edge (Q i.1 i.2) = 0 ↔ (Q i.1 i.2).2.1 = 1 := by
  have hfit : ∀ᶠ i in highProbability P, (∀ j, s.obs j i.2 ∈ Ioo 0 1) ∧ 0 < i.1 ∧
      Q i.1 i.2 ∈ holds t f ∧ IsMaxOn (logTotal s t i.1 i.2) (holds t f) (Q i.1 i.2) := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [h,sample_interior s] with w hw hp
    exact ⟨hp, by omega, hw n hn⟩
  have hc := highProbability_tendsto (tendstoInMeasure_of_tendsto_ae
    (fun n ↦ (hm n).aestronglyMeasurable) (fit_tendsto s ⟨ht.1, ht.2.le⟩ h))
  have hb : Tendsto (fun i ↦ (Q i.1 i.2).2.2) (highProbability P) (𝓝 t) :=
    hc.snd_nhds.snd_nhds
  filter_upwards [hfit,conditional_pin s ht hm h hf hu, hb.eventually_lt_const ht.2,
    hc.eventually (Metric.ball_mem_nhds _ (by norm_num : (0 : ℝ) < 1/2))]
    with i hi hpin hb' hnear
  refine ⟨fun he ↦ ?_, fun ha ↦ by simp [edge, ha, hpin ha]⟩
  by_contra hne
  obtain ⟨hp, hn,hq, hmax⟩ := hi
  obtain ⟨_, hs, ha⟩ := near_scale hnear
  obtain ⟨v, hv,_⟩ := free_stationary s ht hn hp hq hmax hf
    ⟨by linarith,lt_of_le_of_ne hq.1.2.1.2 hne⟩ hb'
  apply (lt_irrefl (edge (Q i.1 i.2)))
  conv_rhs => rw [← sub_eq_zero.mp he]
  rw [sampleMin, dite_eq_left (Finset.nonempty_range_iff.mpr hn.ne'), Finset.lt_inf'_iff]
  intro j hj
  obtain ⟨hp', he'⟩ := hv j (Finset.mem_range.mp hj)
  rw [← he']
  exact sub_pos.mp (left_score_lower hq.1 hs ha hp').1

private theorem tight_local {X Y : ℕ → Ω → ℝ} (hx : BoundedInProbability P X)
    (h : ∀ R > (0 : ℝ), ∃ K > (0 : ℝ), ∀ᶠ i in highProbability P,
      ‖X i.1 i.2‖ ≤ R → ‖Y i.1 i.2‖ ≤ K * ‖hits s R i.1 i.2‖) :
    BoundedInProbability P Y := by
  intro η hη
  have h₂ := ENNReal.half_pos hη.ne'
  have h₄ := ENNReal.half_pos h₂.ne'
  obtain ⟨R, hR, hr⟩ := hx _ h₂
  have hr' : 0 < R + 1 := by positivity
  obtain ⟨K,hK,hk⟩ := h _ hr'
  obtain ⟨M,hM, hm⟩ := hits_tight s hr' _ h₄
  refine ⟨K * M, by positivity,?_⟩
  filter_upwards [hr, hm,(highProbability_iff.mp hk).eventually_lt_const h₄] with n hn hu hv
  have hsum := (ENNReal.add_lt_add hu hv).trans_le (ENNReal.add_halves _).le
  refine lt_of_le_of_lt (le_trans (measure_mono ?_)
    ((measure_union_le _ _).trans (add_le_add le_rfl (measure_union_le _ _))))
    ((ENNReal.add_lt_add hn hsum).trans_le (ENNReal.add_halves η).le)
  intro w hw
  by_cases h₁ : R < ‖X n w‖
  · exact Or.inl h₁
  by_cases h₃ : M < ‖hits s (R + 1) n w‖
  · exact Or.inr (Or.inl h₃)
  refine Or.inr (Or.inr fun he ↦ (not_le_of_gt (show K * M < ‖Y n w‖ from hw)) ?_)
  exact (he ((not_lt.mp h₁).trans (le_add_of_nonneg_right zero_le_one))).trans
    (mul_le_mul_of_nonneg_left (not_lt.mp h₃) hK.le)

include ht in
/-- With D the fitted inward clearance and δ the contact shape deficit,
nD/δ is bounded in probability. The quotient is zero on the pinned face. -/
theorem sharp_clearance (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q)
    (hf : f.fast = true) :
    BoundedInProbability P (fun n w ↦
      (n : ℝ) * (sampleMin (leftGaps s 1 t) n w - edge (Q n w)) / (1 - (Q n w).2.1)) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2 : ℝ))
  have ht' : t ∈ Icc (-1 : ℝ) 1 := ⟨ht.1, ht.2.le⟩
  apply tight_local s (boundedInProbability_of_limit (gap_limit s ht'))
  intro R hR
  obtain ⟨B,hB, hw⟩ := fit_window s ht hm h
  obtain ⟨c, hc,r, hr, hcore⟩ := left_log_sum s ht
  obtain ⟨C,hC, hinv⟩ := inverse_sum s ht one_pos hR
  refine ⟨200 / c, by positivity, ?_⟩
  apply highProbability_of_ae_imp hw
  · intro n
    have hm' := aemeasurable_sampleMin (leftGaps s 1 t) n
    have hq := (hm n).fst.fst.sub ((hm n).fst.snd.div (hm n).snd.fst)
    simp only [imp_iff_not_or,ofPred_or]
    exact (nullMeasurableSet_le (hm'.const_mul (n : ℝ)).norm
      (aemeasurable_const (b:=R))).compl.union
      (nullMeasurableSet_le ((((hm'.sub hq).const_mul (n : ℝ)).div
        (aemeasurable_const.sub (hm n).snd.fst)).norm)
        ((hits_integrable s R n).aemeasurable.norm.const_mul (200 / c)))
  filter_upwards [h, hcore, hinv,sample_interior s,fit_tendsto s ht' h] with w hw' hi hj hp htend
  have hb : Tendsto (fun n ↦ (Q n w).2.2) atTop (𝓝 t) := htend.snd_nhds.snd_nhds
  filter_upwards [eventually_ge_atTop 3, hi,hj,
    negligible hB (show 0 < 2 * C by positivity) (show 0 < c / 2 by positivity),
    htend.eventually (Metric.ball_mem_nhds _ hr), htend.eventually
    (Metric.ball_mem_nhds _ (by norm_num : (0 : ℝ)<1/2)), hb.eventually (gt_mem_nhds ht.2)]
    with n hn hi' hj' hsmall hnear hhalf hb' H hR'
  let m := sampleMin (leftGaps s 1 t) n w
  let e := edge (Q n w)
  let δ := 1 - (Q n w).2.1
  change ‖(n : ℝ) * (m - e) / δ‖ ≤ 200 / c * ‖hits s R n w‖
  obtain ⟨hq, hmax⟩ := hw' n hn
  obtain ⟨_, hs, ha⟩ := near_scale hhalf
  by_cases heq : (Q n w).2.1 = 1
  · rw [show δ = 0 by simp [δ, heq], div_zero, norm_zero]
    positivity
  have hn' : 0 < n := by omega
  have hn₀ : 0 < (n : ℝ) := by positivity
  have ha' := lt_of_le_of_ne hq.1.2.1.2 heq
  have hd : 0 < δ := sub_pos.mpr ha'
  obtain ⟨v, hv,hzero⟩ := free_stationary s ht hn' hp hq hmax hf ⟨by linarith, ha'⟩ hb'
  have hkey (j : ℕ) (hj : j < n) := left_score_lower hq.1 hs ha (hv j hj).1
  have hg : 0 < m - e := by
    apply sub_pos.mpr
    unfold m
    rw [sampleMin, dite_eq_left (Finset.nonempty_range_iff.mpr hn'.ne'), Finset.lt_inf'_iff]
    intro j hj
    have hh := Finset.mem_range.mp hj
    rw [← (hv j hh).2]
    exact sub_pos.mp (hkey j hh).1
  have hR'' : (n : ℝ) * m ≤ R := (le_abs_self _).trans hR'
  have hinv' := hj' hR'' (m - (n : ℝ)⁻¹) (by rw [sub_sub_cancel, mul_inv_cancel₀ hn₀.ne'])
  let y := fun j ↦ (leftGaps s 1 t).obs j w
  have hsplit (j : ℕ) (hj : j ∈ Finset.range n) :
      1 + (y j - e)⁻¹ ≤ 2 * (1 + (y j - (m-(n : ℝ)⁻¹))⁻¹) + hit R n (s.obs j w) * (m - e)⁻¹ := by
    apply inverse_split hn₀ hR'' _ hg (hp j).1
    · change s.obs j w ≤ gap 1 t (inside (s.obs j w))
      rw [inside,ite_eq_left (hp j)]
      simpa using power_le_gap one_pos ht' ⟨(hp j).1.le,(hp j).2⟩
    unfold m
    rw [sampleMin, dite_eq_left (Finset.nonempty_range_iff.mpr hn'.ne')]
    exact Finset.inf'_le _ hj
  have hsum := Finset.sum_le_sum hsplit
  conv_rhs at hsum => rw [Finset.sum_add_distrib, ← Finset.mul_sum, ← Finset.sum_mul]
  rw [Real.norm_eq_abs, abs_of_pos (by positivity : 0 < (n : ℝ) * (m - e) / δ),
    Real.norm_eq_abs, abs_of_nonneg (hits_nonneg s R n w)]
  apply absorb (A := 2 * C*(n : ℝ)^((5 : ℝ)/4)) hc hd hg
  · have hi'' := hi' _ hq.1 (by rwa [dist_eq_norm] at hnear) v hv
    apply hi''.trans
    apply le_trans _ (mul_le_mul_of_nonneg_left (hsum.trans
      (add_le_add (show _ ≤ 2 * C*(n : ℝ)^((5 : ℝ)/4) by
        rw [mul_assoc]; exact mul_le_mul_of_nonneg_left hinv' (by norm_num)) le_rfl))
      (by positivity : 0 ≤ 100 * δ))
    rw [← sub_nonpos, Finset.mul_sum, ← Finset.sum_sub_distrib]
    refine (Finset.sum_le_sum ?_).trans_eq hzero
    intro j hj
    unfold y
    rw [← (hv j (Finset.mem_range.mp hj)).2]
    exact (hkey j (Finset.mem_range.mp hj)).2
  have hbnd : δ ≤ B * logWindow n := by
    apply le_trans _ H
    simp only [Prod.norm_def,Prod.fst_sub,Prod.snd_sub,trueParam, norm_eq_abs]
    exact le_trans (by unfold δ; rw [abs_sub_comm]; exact le_abs_self _) ((le_max_left _ _).trans
      (le_max_right _ _))
  exact lt_of_le_of_lt (by gcongr) hsmall

end Asymptotics.FKMLContact
