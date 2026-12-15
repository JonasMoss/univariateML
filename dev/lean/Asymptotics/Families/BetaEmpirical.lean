module

public import Asymptotics.Families.SupportLogConcavePeak
public import Asymptotics.Families.SupportEmpiricalIntervals
import all TauCeti.Probability.Process.EmpiricalMeasure

set_option linter.style.header false

/-!
# Simultaneous likelihood comparison on moving half-lines

A separated sample controls the height of every competitive log-concave
density. Clip log density from below at a common floor and apply the
interval empirical bound to the shifted nonnegative function. In the
population comparison a small integrable tail absorbs the clipping error.
A fixed affinity gap then gives an eventual uniform empirical gap.

## Deviations

The theorem assumes a nonatomic sampling law charging two fixed separated
windows and an integrable reference log density. Competitors have positive
density on an open right half-line and zero elsewhere. The bound treats
only competitors strictly feasible for all observations.
-/

public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.BetaEmpirical

variable {ν : Measure ℝ} [IsProbabilityMeasure ν]

private theorem small_tail {f : ℝ → ℝ} (hfm : Measurable f) (hfi : Integrable f ν)
    {η : ℝ} (hη : 0 < η) :
    ∃ M : ℝ, 0 ≤ M ∧ ∃ W : ℝ → ℝ, Integrable W ν ∧ (∫ x, W x ∂ν) < η ∧
      ∀ x, 0 ≤ W x ∧ 2 - M - f x ≤ W x := by
  let W (n : ℕ) (x : ℝ) := max 0 (2 - n - f x)
  have hm (n : ℕ) : AEStronglyMeasurable (W n) ν :=
    (measurable_const.max (measurable_const.sub hfm)).aestronglyMeasurable
  have hb (n : ℕ) : ∀ᵐ x ∂ν, ‖W n x‖ ≤ 2 + |f x| := by
    refine ae_of_all _ fun x ↦ ?_
    rw [Real.norm_eq_abs, abs_of_nonneg (show 0 ≤ W n x from le_max_left _ _)]
    exact max_le (by positivity) (by linarith [neg_abs_le (f x), Nat.cast_nonneg (α:=ℝ) n])
  have hi : Integrable (fun x ↦ 2 + |f x|) ν := (integrable_const _).add hfi.abs
  have ht : Tendsto (fun n ↦ ∫ x, W n x ∂ν) atTop (𝓝 (∫ _ : ℝ, (0 : ℝ) ∂ν)) := by
    apply tendsto_integral_of_dominated_convergence _ hm hi hb
    refine ae_of_all _ fun x ↦ tendsto_const_nhds.congr' ?_
    filter_upwards [tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop (2 - f x))]
      with n hn
    exact (max_eq_left (show 2 - n - f x ≤ 0 by linarith)).symm
  rw [integral_zero] at ht
  obtain ⟨n, hn⟩ := (ht.eventually (Iio_mem_nhds hη)).exists
  exact ⟨n, by positivity, W n, hi.mono' (hm n) (hb n), hn,
    fun x ↦ ⟨le_max_left _ _, le_max_right _ _⟩⟩

private theorem level_bounded {u : ℝ} {g : ℝ → ℝ}
    (hc : ∀ a, Convex ℝ {x | x ∈ Ioi u ∧ a < g x})
    (hi : IntegrableOn (fun x ↦ exp (g x)) (Ioi u) volume)
    (hn : (∫ x in Ioi u, exp (g x)) ≤ 1) (a : ℝ) :
    BddAbove {x | x ∈ Ioi u ∧ a < g x} := by
  let S := {x | x ∈ Ioi u ∧ a < g x}
  by_cases hS : S.Nonempty
  · obtain ⟨x, hx⟩ := hS
    refine ⟨x + 1 / exp a, ?_⟩
    intro y hy
    rcases le_total x y with h | h
    · have hsub : Icc x y ⊆ S := (hc a).ordConnected.out hx hy
      have huu : Icc x y ⊆ Ioi u := fun z hz ↦ (hsub hz).1
      have hle := setIntegral_mono_on (μ := volume)
        (integrableOn_const (by simp : volume (Icc x y) ≠ ⊤)) (hi.mono_set huu)
        measurableSet_Icc (fun z hz ↦ exp_le_exp.mpr (hsub hz).2.le)
      have hmass := setIntegral_mono_set hi (ae_of_all _ fun z ↦ (exp_pos (g z)).le)
        (Filter.Eventually.of_forall huu)
      rw [setIntegral_const, measureReal_def, volume_Icc, ENNReal.toReal_ofReal (sub_nonneg.mpr h),
        smul_eq_mul] at hle
      linarith [(le_div_iff₀ (exp_pos a)).mpr (hle.trans (hmass.trans hn))]
    · exact h.trans (le_add_of_nonneg_right (by positivity))
  · change BddAbove S
    rw [Set.not_nonempty_iff_eq_empty.mp hS]
    exact bddAbove_empty

private noncomputable def clip (u M : ℝ) (g : ℝ → ℝ) :=
  (Ioi u).indicator (fun x ↦ max 0 (g x + M))

/-- A bounded quasiconcave subdensity is enough for the clipped comparison.
This permits upper truncation before applying the empirical interval bound. -/
private theorem comparison [NullSingletonClass ν] {f : ℝ → ℝ}
    (hfm : Measurable f) (hfi : Integrable f ν) {B η : ℝ} (hη : 0 < η) :
    ∃ M : ℝ, ∃ k > 0, ∀ (μ : Measure ℝ) [IsProbabilityMeasure μ],
      kolmogorovSmirnovDist μ ν < k → ∀ (u : ℝ) (g : ℝ → ℝ),
      Measurable g → (∀ a, Convex ℝ {x | x ∈ Ioi u ∧ a < g x}) →
      IntegrableOn (fun x ↦ exp (g x)) (Ioi u) volume →
      (∫ x in Ioi u, exp (g x)) ≤ 1 → (∀ x > u, exp (g x) ≤ B) →
      IntegrableOn (fun x ↦ exp ((g x - f x) / 2)) (Ioi u) ν →
      (∫ x in Ioi u, exp ((g x - f x) / 2) ∂ν) ≤ 1 - η →
      (∫ x, clip u M g x ∂μ) ≤ (∫ x, f x ∂ν) + M - η := by
  obtain ⟨M, hM, W, hiW, hW, hWb⟩ := small_tail hfm hfi (show 0 < η / 2 by positivity)
  let C := 1 + |log B| + M
  have hC : 0 < C := by unfold C; positivity
  refine ⟨M, η / (4 * C), by positivity, ?_⟩
  intro μ _ hKS u g hg hc hi hn hpeak hri hr
  have hm : Measurable (clip u M g) :=
    (measurable_const.max (hg.add_const M)).indicator measurableSet_Ioi
  have h0 : ∀ x, 0 ≤ clip u M g x := indicator_nonneg (fun _ _ ↦ le_max_left _ _)
  have hb (x : ℝ) : clip u M g x ≤ C := by
    by_cases hx : x ∈ Ioi u
    · rw [clip, indicator_of_mem hx]
      have hh := log_le_log (exp_pos _) (hpeak x hx)
      rw [log_exp] at hh
      exact max_le hC.le (by dsimp [C]; linarith [le_abs_self (log B)])
    · rw [clip, indicator_of_notMem hx]
      exact hC.le
  have hconv (t : ℝ) (ht : 0 < t) :
      Convex ℝ {x | t < clip u M g x} ∧ BddBelow {x | t < clip u M g x} ∧
      BddAbove {x | t < clip u M g x} := by
    have he : {x | t < clip u M g x} = {x | x ∈ Ioi u ∧ t - M < g x} := by
      ext x
      by_cases hx : x ∈ Ioi u
      · simp only [mem_ofPred_eq, clip, indicator_of_mem hx, lt_max_iff,
          not_lt.mpr ht.le, false_or, hx, true_and]
        exact sub_lt_iff_lt_add.symm
      · simp only [mem_ofPred_eq, clip, indicator_of_notMem hx, not_lt.mpr ht.le, hx, false_and]
    rw [he]
    exact ⟨hc _, ⟨u, fun _ hx ↦ le_of_lt hx.1⟩, level_bounded hc hi hn _⟩
  have hcmp := SupportIntervalUniform.bounded_upper μ ν hm hC h0 hb hconv
  have hiC : Integrable (clip u M g) ν :=
    (integrable_const C).mono' hm.aestronglyMeasurable (ae_of_all _ fun x ↦ by
      rw [Real.norm_eq_abs, abs_of_nonneg (h0 x)]; exact hb x)
  let R := (Ioi u).indicator (fun x ↦ exp ((g x - f x) / 2))
  have hiR : Integrable R ν := hri.integrable_indicator measurableSet_Ioi
  have hR : (∫ x, R x ∂ν) ≤ 1 - η := by
    unfold R
    rw [integral_indicator measurableSet_Ioi]
    exact hr
  have hpt (x : ℝ) : clip u M g x - f x - M ≤ 2 * (R x - 1) + W x := by
    by_cases hx : x ∈ Ioi u
    · unfold R clip
      rw [indicator_of_mem hx, indicator_of_mem hx]
      have h := Real.add_one_le_exp ((g x - f x) / 2)
      rcases max_choice 0 (g x + M) with e|e <;> rw [e] <;>
        linarith [(hWb x).1, (hWb x).2, exp_pos ((g x - f x) / 2)]
    · unfold R clip
      rw [indicator_of_notMem hx, indicator_of_notMem hx]
      linarith [(hWb x).2]
  have hI : (∫ x, clip u M g x - f x - M ∂ν) ≤ ∫ x, 2 * (R x - 1) + W x ∂ν :=
    integral_mono ((hiC.sub hfi).sub (integrable_const M))
      (((hiR.sub (integrable_const 1)).const_mul 2).add hiW) hpt
  have hi1 : Integrable (fun x ↦ clip u M g x - f x) ν := hiC.sub hfi
  have hi2 : Integrable (fun x ↦ 2 * (R x - 1)) ν := (hiR.sub (integrable_const 1)).const_mul 2
  rw [integral_sub hi1 (integrable_const M), integral_sub hiC hfi,
    integral_add hi2 hiW,
    integral_const_mul, integral_sub hiR (integrable_const 1)] at hI
  simp only [integral_const, probReal_univ, one_smul] at hI
  linarith only [hI, hR, hW, hcmp, (lt_div_iff₀ (by positivity : 0 < 4 * C)).mp hKS]

open SupportEmpiricalIntervals TauCeti.Probability

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    [NullSingletonClass ν]

omit [IsProbabilityMeasure ν] [IsProbabilityMeasure P] [NullSingletonClass ν] in
private theorem mean_eq (s : IIDSample P ν) (g : ℝ → ℝ) (n : ℕ) (ω : Ω) :
    empiricalMean s g n ω = (∑ i : Fin n, g (s.obs i ω)) / n := by
  rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ g (s.obs i ω)) n]
  simp [empiricalMean, smul_eq_mul, div_eq_mul_inv, mul_comm]

omit [IsProbabilityMeasure ν] [IsProbabilityMeasure P] [NullSingletonClass ν] in
private theorem mean_meas (s : IIDSample P ν) {g : ℝ → ℝ} (hg : Measurable g) (n : ℕ) :
    AEMeasurable (empiricalMean s g n) P := by
  unfold empiricalMean
  exact (Finset.aemeasurable_fun_sum _ fun i _ ↦
    hg.comp_aemeasurable (s.law i).aemeasurable).const_smul ((n : ℝ)⁻¹)

/-- A single event gives a likelihood gap simultaneously for every strictly
feasible log-concave density with the indicated affinity gap. -/
theorem excludes_event (s : IIDSample P ν) {f : ℝ → ℝ}
    (hfm : Measurable f) (hfi : Integrable f ν)
    (hA : 0 < ν (Ioo 1 2)) (hD : 0 < ν (Ioo 4 5)) {η : ℝ} (hη : 0 < η) :
    ∃ δ > 0, ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → ∀ (u : ℝ) (g : ℝ → ℝ),
        (∀ i : Fin n, u < s.obs i ω) → Measurable g → ConcaveOn ℝ (Ioi u) g →
        IntegrableOn (fun x ↦ exp (g x)) (Ioi u) volume →
        (∫ x in Ioi u, exp (g x)) = 1 →
        IntegrableOn (fun x ↦ exp ((g x - f x) / 2)) (Ioi u) ν →
        (∫ x in Ioi u, exp ((g x - f x) / 2) ∂ν) ≤ 1 - η →
        (∑ i : Fin n, g (s.obs i ω)) ≤ (∑ i : Fin n, f (s.obs i ω)) - n * δ := by
  let A := BurrSeamConfine.window 1 2
  let D := BurrSeamConfine.window 4 5
  have hAm : Measurable A := BurrSeamConfine.window_measurable _ _
  have hDm : Measurable D := BurrSeamConfine.window_measurable _ _
  have hAi : Integrable A ν := (integrable_const _).indicator measurableSet_Ioo
  have hDi : Integrable D ν := (integrable_const _).indicator measurableSet_Ioo
  have hAp : 0 < ∫ x, A x ∂ν := by
    change 0 < ∫ x, (Ioo (1:ℝ) 2).indicator (1:ℝ→ℝ) x ∂ν
    rw [integral_indicator_one measurableSet_Ioo, Measure.real]
    exact ENNReal.toReal_pos hA.ne' (measure_ne_top _ _)
  have hDp : 0 < ∫ x, D x ∂ν := by
    change 0 < ∫ x, (Ioo (4:ℝ) 5).indicator (1:ℝ→ℝ) x ∂ν
    rw [integral_indicator_one measurableSet_Ioo, Measure.real]
    exact ENNReal.toReal_pos hD.ne' (measure_ne_top _ _)
  let d := min (∫ x, A x ∂ν) (∫ x, D x ∂ν) / 2
  have hd : 0 < d := half_pos (lt_min hAp hDp)
  have hdA : d < ∫ x, A x ∂ν := (half_lt_self (lt_min hAp hDp)).trans_le (min_le_left _ _)
  have hdD : d < ∫ x, D x ∂ν := (half_lt_self (lt_min hAp hDp)).trans_le (min_le_right _ _)
  let c := (∫ x, f x ∂ν) - η
  obtain ⟨B, _, hpeak⟩ := SupportLogConcavePeak.uniform_peak_on
    (c := c) (show 0 < d / 4 by positivity)
  obtain ⟨M, k, hk, hcompare⟩ := comparison (B := B) hfm hfi hη
  let ks (n : ℕ) (ω : Ω) := kolmogorovSmirnovDist (empiricalMeasure (fun i ↦ s.obs i ω) n) ν
  let G : ℕ → Set Ω := fun
    | 0 => ∅
    | n+1 => {ω | d < empiricalMean s A (n+1) ω ∧ d < empiricalMean s D (n+1) ω ∧
        c + η / 2 < empiricalMean s f (n+1) ω ∧ ks n ω < k}
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply (tendsto_add_atTop_iff_nat 1).mp
    apply nullEvent_failure (G := fun n ↦ G (n+1))
    · intro n
      have hm : AEMeasurable (fun ω ↦ fun i : Fin (n+1) ↦ s.obs i ω) P :=
        AEMeasurable.of_eval fun i ↦ (s.law i).aemeasurable
      have hkm : AEMeasurable (ks n) P := by
        unfold ks empiricalMeasure
        exact (measurable_kolmogorovSmirnovDist_empiricalMeasureOfFintype
          (κ := Fin (n+1)) ν).comp_aemeasurable hm
      change NullMeasurableSet ({ω | d < empiricalMean s A (n+1) ω} ∩
        ({ω | d < empiricalMean s D (n+1) ω} ∩ ({ω | c + η / 2 < empiricalMean s f (n+1) ω} ∩
          {ω | ks n ω < k}))) P
      exact (nullMeasurableSet_lt aemeasurable_const (mean_meas s hAm (n+1))).inter
        ((nullMeasurableSet_lt aemeasurable_const (mean_meas s hDm (n+1))).inter
          ((nullMeasurableSet_lt aemeasurable_const (mean_meas s hfm (n+1))).inter
            (nullMeasurableSet_lt hkm aemeasurable_const)))
    · filter_upwards [s.empiricalMean_tendsto_ae hAm hAi, s.empiricalMean_tendsto_ae hDm hDi,
        s.empiricalMean_tendsto_ae hfm hfi, gc_ae s] with ω h1 h2 h3 h4
      have hc : c + η / 2 < ∫ x, f x ∂ν := by dsimp [c]; linarith
      filter_upwards [(h1.comp (tendsto_add_atTop_nat 1)).eventually (Ioi_mem_nhds hdA),
        (h2.comp (tendsto_add_atTop_nat 1)).eventually (Ioi_mem_nhds hdD),
        (h3.comp (tendsto_add_atTop_nat 1)).eventually (Ioi_mem_nhds hc),
        h4.eventually (Iio_mem_nhds hk)] with n hn1 hn2 hn3 hn4
      exact ⟨hn1, hn2, hn3, hn4⟩
  refine ⟨η / 2, half_pos hη, G, hG, ?_⟩
  rintro (_ | n) ω hw u g hy hg hc hi hn hri hr
  · exact False.elim hw
  obtain ⟨h1,h2,h3,h4⟩ := (show d < empiricalMean s A (n+1) ω ∧
    d < empiricalMean s D (n+1) ω ∧ c + η / 2 < empiricalMean s f (n+1) ω ∧ ks n ω < k from hw)
  have hdev := positive_deviation (fun i : Fin (n+1) ↦ s.obs i ω) hd
    (by rw [← mean_eq]; exact h1.le) (by rw [← mean_eq]; exact h2.le)
  have hmean : (∑ i : Fin (n+1), g (s.obs i ω)) / (↑(n+1 : ℕ) : ℝ) ≤ c := by
    by_cases h : c ≤ (∑ i : Fin (n+1), g (s.obs i ω)) / (↑(n+1 : ℕ) : ℝ)
    · have hP := hpeak u (fun i : Fin (n+1) ↦ s.obs i ω) (Nat.succ_pos n) g hy hc hi hn hdev h
      have hcmp := hcompare (empiricalMeasure (fun i ↦ s.obs i ω) n) h4 u g hg
        hc.convex_gt hi hn.le hP hri hr
      have hm : Measurable (clip u M g) :=
        (measurable_const.max (hg.add_const M)).indicator measurableSet_Ioi
      rw [integral_empirical_eq s ω n hm, mean_eq] at hcmp
      have hle := Finset.sum_le_sum (s := Finset.univ) (fun (i : Fin (n+1)) _ ↦
        show g (s.obs i ω) + M ≤ clip u M g (s.obs i ω) by
          rw [clip, indicator_of_mem (show s.obs i ω ∈ Ioi u from hy i)]
          exact le_max_right _ _)
      rw [Finset.sum_add_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
        nsmul_eq_mul] at hle
      have hn' : 0 < (↑(n+1 : ℕ) : ℝ) := by positivity
      apply (div_le_iff₀ hn').mpr
      unfold c
      linarith only [hle, (div_le_iff₀ hn').mp hcmp]
    · exact le_of_not_ge h
  rw [mean_eq] at h3
  have hn' : 0 < (↑(n+1 : ℕ) : ℝ) := by positivity
  linarith only [(div_le_iff₀ hn').mp hmean, (lt_div_iff₀ hn').mp h3]

end Asymptotics.BetaEmpirical
end
