module
public import Asymptotics.Families.LeftLayerRaceScoreBound
public import Asymptotics.Families.LeftEMGEdgeTruth
public import Asymptotics.Basic.Empirical

set_option linter.style.header false

/-! # Small changes of the first exponential spacings

A nonnegative increasing mark of an exponential variable has expected
increment at most `(exp δ - 1) * E[mark]` under translation by δ. This
controls even discontinuous scores whose total variation has finite
expectation, with no need to differentiate an inverse distribution
function. Applied to the ordered exponential race it lets us resample
a growing prefix of spacings without changing the normalized score by
more than a term vanishing in probability.

## Deviations

The control is in probability on the race coupling. The score needs a
nonnegative integrable bound for its cumulative variation.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.LeftLayerRaceVariation
open LeftLayerRaceScoreBound LeftLayerSmallSplice LeftEMGEdgeSample
open LeftEMGEdgeTruth (truth_law pdf pdf_measurable truthLog)
open LeftGammaJointRace (even odd even_law odd_law even_meas odd_meas stdSample raw_mean_ae)
open Twopiece4GedPathLaw

private theorem translation_le {d : ℝ} (hd : 0 ≤ d) :
    translated d 1 ≤ ENNReal.ofReal (exp d) • expMeasure 1 := by
  have h0 : translated 0 1 = expMeasure 1 := by simp [translated]
  rw [← h0, truth_law one_pos, truth_law one_pos,
    ← withDensity_smul _ (pdf_measurable one_pos).ennreal_ofReal]
  apply withDensity_mono
  refine ae_of_all _ fun x ↦ ?_
  change ENNReal.ofReal (pdf d 1 x) ≤ ENNReal.ofReal (exp d) * ENNReal.ofReal (pdf 0 1 x)
  rw [← ENNReal.ofReal_mul (exp_pos _).le]
  apply ENNReal.ofReal_le_ofReal
  by_cases h : d < x
  · rw [LeftEMGEdgeTruth.pdf, ite_eq_left h,
      LeftEMGEdgeTruth.pdf, ite_eq_left (hd.trans_lt h), ← exp_add]
    unfold truthLog
    rw [log_one]
    exact le_of_eq (congrArg exp (by ring))
  rw [LeftEMGEdgeTruth.pdf, ite_eq_right h]
  exact mul_nonneg (exp_pos _).le (LeftEMGEdgeTruth.pdf_nonneg one_pos _)

variable {g : ℝ → ℝ}

private theorem expected_shift (hg : Monotone g) (h₀ : ∀ t, 0 ≤ g t)
    (hi : Integrable g (expMeasure 1)) {d : ℝ} (hd : 0 ≤ d) :
    Integrable (fun t ↦ g (d + t) - g t) (expMeasure 1) ∧
    (∫ t, g (d + t) - g t ∂expMeasure 1) ≤ (exp d - 1) * ∫ t, g t ∂expMeasure 1 := by
  have hm : HasLaw (fun t ↦ d + t) (translated d 1) (expMeasure 1) := ⟨by fun_prop, rfl⟩
  have h := hi.smul_measure (c := ENNReal.ofReal (exp d)) ENNReal.ofReal_ne_top
  have hj : Integrable (fun t ↦ g (d + t)) (expMeasure 1) :=
    hm.integrable_comp (h.mono_measure (translation_le hd))
  refine ⟨hj.sub hi, ?_⟩
  rw [integral_sub hj hi, sub_mul, one_mul]
  apply sub_le_sub (b := _) _ le_rfl
  have hT := integral_mono_measure (translation_le hd) (ae_of_all _ h₀) h
  rw [integral_smul_measure, ENNReal.toReal_ofReal (exp_pos _).le, smul_eq_mul] at hT
  exact (hm.integral_comp hg.measurable.aestronglyMeasurable).trans_le hT

private theorem marked_integral (hm : Measurable g) (hi : Integrable g (expMeasure 1))
    {n : ℕ} (hn : 0 < n) :
    Integrable (markedScore g n) stdExpSpace ∧
    (∫ x, markedScore g n x ∂stdExpSpace) = sqrt n * ∫ t, g t ∂expMeasure 1 := by
  have h0 : translated 0 1 = expMeasure 1 := by simp [translated]
  let s : IIDSample stdExpSpace (translated 0 1) := by rw [h0]; exact stdSample
  let F (y : Fin n → ℝ) := (sqrt n)⁻¹ * ∑ i, g (y i)
  have hF : Measurable F := by unfold F; fun_prop
  have hobs : obs 0 1 n = scaledArrival n := by
    funext x i
    unfold scaledArrival
    rw [← obs_scaled hn 0 one_pos, mul_one, sub_zero,
      mul_div_cancel_left₀ _ (Nat.cast_pos.mpr hn).ne']
  have hD : IdentDistrib (fun x ↦ F (fun i ↦ s.obs i.val x))
      (markedScore g n) stdExpSpace stdExpSpace := by
    change IdentDistrib _ (F ∘ scaledArrival n) _ _
    rw [← hobs]
    refine ⟨hF.comp_aemeasurable (AEMeasurable.of_eval fun i ↦ (s.law i.val).aemeasurable),
      (hF.comp (obs_measurable 0 1 n)).aemeasurable, iid_law one_pos s hF ?_⟩
    intro σ y
    exact congrArg (fun a : ℝ ↦ (sqrt n)⁻¹ * a) (Equiv.sum_comp σ (fun i ↦ g (y i)))
  have hs (i : Fin n) : HasLaw (s.obs i.val) (expMeasure 1) stdExpSpace := by
    rw [← h0]
    exact s.law _
  have hI (i : Fin n) (_ : i ∈ Finset.univ) : Integrable (fun x ↦ g (s.obs i.val x)) stdExpSpace :=
    (hs i).integrable_comp hi
  refine ⟨hD.integrable_iff.mp ((integrable_finsetSum _ hI).const_mul _), ?_⟩
  rw [← hD.integral_eq]
  unfold F
  rw [integral_const_mul, integral_finsetSum _ hI]
  have he (i : Fin n) : (∫ x, g (s.obs i.val x) ∂stdExpSpace) = ∫ t, g t ∂expMeasure 1 :=
    (hs i).integral_comp hi.1
  simp_rw [he]
  rw [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, ← mul_assoc]
  have h : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have h' := sqrt_pos.mpr h
  congr 1
  field_simp
  exact (sq_sqrt h.le).symm

private noncomputable def shift (n : ℕ) := 6 * (preLen n : ℝ) / n

private theorem shift_limit : Tendsto shift atTop (𝓝 0) := by
  have hS := Real.tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  apply ((prefix_ratio.const_mul 6).div_atTop hS).congr
  intro n
  simp only [Function.comp_apply, shift]
  rw [← mul_div_assoc, div_div, ← sq, sq_sqrt (Nat.cast_nonneg _)]

private theorem shift_event :
    Tendsto (fun n ↦ stdExpSpace.real {w | ¬∀ i : Fin n,
      |scaledArrival n (smallSplice n w) i - scaledArrival n (odd w) i| ≤ shift n})
        atTop (𝓝 0) := by
  apply (ENNReal.tendsto_toReal_zero_iff (fun _ ↦ measure_ne_top _ _)).mpr
  apply tendsto_measure_compl_of_ae_eventually (G := fun n ↦ {w | ∀ i : Fin n,
    |scaledArrival n (smallSplice n w) i - scaledArrival n (odd w) i| ≤ shift n})
  · intro n
    have h : Measurable (scaledArrival n) :=
      Measurable.of_eval fun i ↦ (((measurable_pi_apply i).comp
        (Twopiece4ExponentialRace.arrivals_measurable n _)).comp
          (Measurable.of_eval fun j ↦ measurable_pi_apply j.val)).div_const _
    simp_rw [ofPred_forall, ← Real.norm_eq_abs]
    exact MeasurableSet.iInter fun i ↦ measurableSet_le
      ((((measurable_pi_apply i).comp (h.comp (small_meas n))).sub
        ((measurable_pi_apply i).comp (h.comp odd_meas))).norm) measurable_const
  let F (w : ℕ → ℝ) (n : ℕ) := (n : ℝ)⁻¹ * ∑ i ∈ Finset.range n, w i
  have hE : ∀ᵐ w ∂stdExpSpace, Tendsto (F (even w)) atTop (𝓝 1) :=
    ae_of_ae_map (μ := stdExpSpace) (p := fun w ↦ Tendsto (F w) atTop (𝓝 1))
      even_meas.aemeasurable (by rw [even_law]; exact raw_mean_ae)
  have hO : ∀ᵐ w ∂stdExpSpace, Tendsto (F (odd w)) atTop (𝓝 1) :=
    ae_of_ae_map (μ := stdExpSpace) (p := fun w ↦ Tendsto (F w) atTop (𝓝 1))
      odd_meas.aemeasurable (by rw [odd_law]; exact raw_mean_ae)
  filter_upwards [raw_positive, hE, hO] with w hw he ho
  have hlim := ((he.add ho).comp prefix_tends)
  filter_upwards [eventually_ge_atTop (4 : ℕ), prefix_tends.eventually (eventually_gt_atTop 0),
    hlim.eventually (gt_mem_nhds (by norm_num : (1 : ℝ) + 1 < 3))] with n hn hk h
  intro i
  have hK : 2 * preLen n ≤ n := by
    have h1 := Nat.sqrt_le_self (Nat.sqrt n)
    have h2 := Nat.sqrt_le' n
    unfold preLen
    nlinarith
  apply (arrival_diff (by omega) hK w (fun j ↦ (hw j).le) i).trans
  have hk' : 0 < (preLen n : ℝ) := Nat.cast_pos.mpr hk
  have h' : (preLen n : ℝ)⁻¹ * prefixSum n w < 3 := by
    rw [prefixSum, Finset.sum_add_distrib, mul_add]
    exact h
  have hl := (inv_mul_lt_iff₀ hk').mp h'
  unfold shift
  rw [div_mul_eq_mul_div]
  exact div_le_div_of_nonneg_right (by linarith) (Nat.cast_nonneg _)

private noncomputable def excess (g : ℝ → ℝ) (n : ℕ) :=
  markedScore (fun t ↦ g (shift n + t) - g t) n

private theorem shift_nonneg (n : ℕ) : 0 ≤ shift n := by unfold shift; positivity

private theorem excess_nonneg (hg : Monotone g) (n : ℕ) (w : ℕ → ℝ) :
    0 ≤ excess g n w :=
  mul_nonneg (by positivity) (Finset.sum_nonneg fun i _ ↦
    sub_nonneg.mpr (hg (le_add_of_nonneg_left (shift_nonneg n))))

private theorem excess_bound (hg : Monotone g) (h₀ : ∀ t, 0 ≤ g t)
    (hi : Integrable g (expMeasure 1)) {n : ℕ} (hn : 0 < n) (hs : shift n < 1 / 2) :
    Integrable (excess g n) stdExpSpace ∧
    (∫ x, excess g n x ∂stdExpSpace) ≤
      12 * (preLen n / sqrt (n : ℝ)) * ∫ t, g t ∂expMeasure 1 := by
  have h := shift_nonneg n
  have he := expected_shift hg h₀ hi h
  have hm : Measurable (fun t ↦ g (shift n + t) - g t) := by
    have hgm := hg.measurable
    fun_prop
  have hm' := marked_integral hm he.1 hn
  refine ⟨hm'.1, hm'.2.trans_le ?_⟩
  have hex : exp (shift n) - 1 ≤ 2 * shift n := by
    apply sub_le_iff_le_add.mpr
    apply (exp_bound_div_one_sub_of_interval h (by linarith)).trans
    rw [div_le_iff₀ (by linarith : 0 < 1 - shift n)]
    nlinarith
  apply (mul_le_mul_of_nonneg_left he.2 (sqrt_nonneg _)).trans
  rw [← mul_assoc]
  apply mul_le_mul_of_nonneg_right _ (integral_nonneg h₀)
  refine (mul_le_mul_of_nonneg_left hex (sqrt_nonneg _)).trans_eq ?_
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hN' := sqrt_pos.mpr hN
  unfold shift
  field_simp
  rw [sq_sqrt hN.le]
  ring

variable {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    {f : ℝ → E}

private theorem diff_le (hg : Monotone g)
    (h : ∀ {s t}, s ≤ t → ‖f t - f s‖ ≤ g t - g s)
    {n : ℕ} {w : ℕ → ℝ} (hw : ∀ i : Fin n,
      |scaledArrival n (smallSplice n w) i - scaledArrival n (odd w) i| ≤ shift n) :
    ‖finNormalizedScore f (scaledArrival n (smallSplice n w)) -
      finNormalizedScore f (scaledArrival n (odd w))‖ ≤
      excess g n (smallSplice n w) + excess g n (odd w) := by
  unfold finNormalizedScore excess markedScore
  rw [← smul_sub, norm_smul, Real.norm_of_nonneg (by positivity), ← mul_add,
    ← Finset.sum_sub_distrib, ← Finset.sum_add_distrib]
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  apply (norm_sum_le _ _).trans
  refine Finset.sum_le_sum fun i _ ↦ ?_
  let x := scaledArrival n (smallSplice n w) i
  let y := scaledArrival n (odd w) i
  have hu : x ≤ shift n + y := by linarith [(abs_le.mp (hw i)).2]
  have hv : y ≤ shift n + x := by linarith [(abs_le.mp (hw i)).1]
  change ‖f x - f y‖ ≤ g (shift n + x) - g x + (g (shift n + y) - g y)
  rcases le_total x y with hxy | hyx
  · rw [norm_sub_rev]
    linarith only [h hxy, hg hv, hg (le_add_of_nonneg_left (a := y) (shift_nonneg n))]
  · linarith only [h hyx, hg hu, hg (le_add_of_nonneg_left (a := x) (shift_nonneg n))]

/-- A score dominated in variation by an integrable nonnegative monotone mark
is asymptotically unchanged by resampling a growing prefix of spacings. -/
theorem splice (hg : Monotone g) (h₀ : ∀ t, 0 ≤ g t) (hi : Integrable g (expMeasure 1))
    (h : ∀ {s t}, s ≤ t → ‖f t - f s‖ ≤ g t - g s) :
    TendstoInMeasure stdExpSpace (fun n w ↦
      finNormalizedScore f (scaledArrival n (smallSplice n w)) -
      finNormalizedScore f (scaledArrival n (odd w))) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_measureReal_norm]
  intro ε hε
  let m := ∫ t, g t ∂expMeasure 1
  have hB := (((prefix_ratio.const_mul (12 : ℝ)).mul_const m).const_mul 2).div_const ε
  simp only [mul_zero, zero_mul, zero_div] at hB
  have hL := shift_event.add hB
  rw [zero_add] at hL
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hL
    (Eventually.of_forall fun _ ↦ measureReal_nonneg)
  filter_upwards [eventually_gt_atTop (0 : ℕ),
    shift_limit.eventually (gt_mem_nhds (by norm_num : (0 : ℝ) < 1 / 2))] with n hn hs
  obtain ⟨hI, hM⟩ := excess_bound hg h₀ hi hn hs
  have hU : HasLaw (smallSplice n) stdExpSpace stdExpSpace :=
    ⟨(small_meas n).aemeasurable, small_law n⟩
  have hV : HasLaw odd stdExpSpace stdExpSpace := ⟨odd_meas.aemeasurable, odd_law⟩
  let Y (w : ℕ → ℝ) := excess g n (smallSplice n w) + excess g n (odd w)
  have hY : Integrable Y stdExpSpace :=
    (hU.integrable_comp hI).add (hV.integrable_comp hI)
  have hMarkov := mul_meas_ge_le_integral_of_nonneg
    (ae_of_all _ fun w ↦ add_nonneg (excess_nonneg hg _ _) (excess_nonneg hg _ _)) hY ε
  have hExp : (∫ w, Y w ∂stdExpSpace) ≤ 2 * (12 * (preLen n / sqrt (n : ℝ)) * m) := by
    change (∫ w, (excess g n ∘ smallSplice n) w + (excess g n ∘ odd) w ∂stdExpSpace) ≤ _
    rw [integral_add (hU.integrable_comp hI) (hV.integrable_comp hI),
      hU.integral_comp hI.1, hV.integral_comp hI.1, two_mul]
    exact add_le_add hM hM
  have hBad := (le_div_iff₀' hε).mpr (hMarkov.trans hExp)
  apply le_trans _ (add_le_add le_rfl hBad)
  apply le_trans _ (measureReal_union_le _ _)
  refine measureReal_mono ?_
  intro w hw
  apply or_iff_not_imp_left.mpr
  intro hw'
  simp only [mem_ofPred_eq, not_not] at hw'
  simp only [mem_ofPred_eq, sub_zero] at hw
  exact hw.trans (diff_le hg h hw')

end Asymptotics.LeftLayerRaceVariation
end
