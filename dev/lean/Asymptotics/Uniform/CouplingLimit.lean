module

public import Mathlib.MeasureTheory.Function.ConvergenceInDistribution
public import Mathlib.MeasureTheory.Constructions.BorelSpace.Real
public import Mathlib.Analysis.SpecialFunctions.Log.ENNRealLogExp
import Mathlib.MeasureTheory.Integral.DominatedConvergence
import Mathlib.MeasureTheory.Integral.Indicator
import Mathlib.Tactic

set_option linter.style.header false

/-! # Convergence in probability on a coupling

Tools for the passage from almost sure statements to convergence in law in Theorem 27 of
`dev/research/uniform-wilks/interest.md`. Values are in `[-∞, ∞]` or `[0, ∞]`, so convergence in
probability is stated after a continuous injection into `[0, 1]`, called `squash`.

* `tendstoInMeasure_of_eventually_lt`: if `X n` has limit superior at most `X` almost
  surely and the laws of `X n` converge to the law of `X`, then `X n → X` in probability.
  This is the step "`x_j ≤ ℓ(t^j)` and the two have the same law".
* `exists_subseq_forall_tendsto_ae`: countably many sequences that converge in probability
  converge almost surely along one common subsequence.
* `aemeasurable_and_tendsto_of_exceptional`: almost sure convergence outside exceptional sets that
  depend on `n` and have small probability gives convergence in probability. The limit is then
  measurable automatically, and the exceptional sets need not be measurable.
-/

public section

open Filter Set Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics.Uniform

/-- A continuous injection of `[0, ∞]` into `[0, 1]`. -/
@[expose] noncomputable def squash (x : ℝ≥0∞) : ℝ := ((1 + x)⁻¹).toReal

/-- A continuous left inverse of `squash`. -/
@[expose] noncomputable def unsquash (y : ℝ) : ℝ≥0∞ := (ENNReal.ofReal y)⁻¹ - 1

theorem inv_one_add_le_one (x : ℝ≥0∞) : (1 + x)⁻¹ ≤ 1 :=
  ENNReal.inv_le_one.mpr le_self_add

theorem inv_one_add_ne_top (x : ℝ≥0∞) : (1 + x)⁻¹ ≠ ∞ :=
  ((inv_one_add_le_one x).trans_lt ENNReal.one_lt_top).ne

theorem unsquash_squash (x : ℝ≥0∞) : unsquash (squash x) = x := by
  rw [unsquash, squash, ENNReal.ofReal_toReal (inv_one_add_ne_top x), inv_inv,
    ENNReal.add_sub_cancel_left ENNReal.one_ne_top]

theorem continuous_squash : Continuous squash := by
  refine continuous_iff_continuousAt.mpr fun x ↦ ?_
  exact (ENNReal.tendsto_toReal (inv_one_add_ne_top x)).comp
    (((continuous_inv (G := ℝ≥0∞)).comp (by fun_prop)).tendsto x)

theorem continuous_unsquash : Continuous unsquash :=
  (ENNReal.continuous_sub_right 1).comp ((continuous_inv (G := ℝ≥0∞)).comp
    ENNReal.continuous_ofReal)

theorem squash_nonneg (x : ℝ≥0∞) : 0 ≤ squash x := ENNReal.toReal_nonneg

theorem squash_le_one (x : ℝ≥0∞) : squash x ≤ 1 :=
  ENNReal.toReal_le_of_le_ofReal zero_le_one (by simp)

theorem antitone_squash : Antitone squash := fun _ _ h ↦
  ENNReal.toReal_mono (inv_one_add_ne_top _) (ENNReal.inv_le_inv.mpr (by gcongr))

theorem aemeasurable_of_squash {Ω : Type*} [MeasurableSpace Ω] {μ : Measure Ω} {W : Ω → ℝ≥0∞}
    (h : AEMeasurable (fun ω ↦ squash (W ω)) μ) : AEMeasurable W μ := by
  simpa only [Function.comp_def, unsquash_squash] using
    continuous_unsquash.measurable.comp_aemeasurable h

/-- The same for `[-∞, ∞]`. -/
@[expose] noncomputable def esquash (x : EReal) : ℝ := squash (EReal.exp x)

theorem continuous_esquash : Continuous esquash :=
  continuous_squash.comp EReal.expHomeomorph.continuous

theorem antitone_esquash : Antitone esquash := fun _ _ h ↦
  antitone_squash (EReal.expOrderIso.monotone h)

theorem abs_esquash_sub_le (x y : EReal) : |esquash x - esquash y| ≤ 1 := by
  have := squash_nonneg (EReal.exp x)
  have := squash_nonneg (EReal.exp y)
  have := squash_le_one (EReal.exp x)
  have := squash_le_one (EReal.exp y)
  rw [esquash, esquash, abs_le]
  constructor <;> linarith

/-- A left inverse of `esquash`. -/
theorem exists_continuous_esquash_inv : ∃ r : ℝ → EReal, Continuous r ∧ ∀ x, r (esquash x) = x :=
  ⟨fun y ↦ EReal.expHomeomorph.symm (unsquash y),
    EReal.expHomeomorph.symm.continuous.comp continuous_unsquash, fun x ↦ by
    simp only [esquash, unsquash_squash]
    exact EReal.expHomeomorph.symm_apply_apply x⟩

variable {Ω : Type*} [MeasurableSpace Ω] {μ : Measure Ω} [IsProbabilityMeasure μ]

/-- An almost sure upper bound in the limit and equality of the limit law give convergence
in probability. -/
theorem tendstoInMeasure_of_eventually_lt {X : ℕ → Ω → EReal} {Y : Ω → EReal}
    (hup : ∀ᵐ ω ∂μ, ∀ c, Y ω < c → ∀ᶠ n in atTop, X n ω < c)
    (hlaw : TendstoInDistribution X atTop Y (fun _ ↦ μ) μ) :
    TendstoInMeasure μ (fun n ω ↦ esquash (X n ω)) atTop fun ω ↦ esquash (Y ω) := by
  have hX n := continuous_esquash.measurable.comp_aemeasurable (hlaw.forall_aemeasurable n)
  have hY := continuous_esquash.measurable.comp_aemeasurable hlaw.aemeasurable_limit
  simp only [Function.comp_def] at hX hY
  have hb (x : EReal) : ‖esquash x‖ ≤ 1 := by
    rw [Real.norm_eq_abs, esquash, abs_of_nonneg (squash_nonneg _)]
    exact squash_le_one _
  have hXi n : Integrable (fun ω ↦ esquash (X n ω)) μ :=
    .of_bound (hX n).aestronglyMeasurable 1 (.of_forall fun _ ↦ hb _)
  have hYi : Integrable (fun ω ↦ esquash (Y ω)) μ :=
    .of_bound hY.aestronglyMeasurable 1 (.of_forall fun _ ↦ hb _)
  -- the means converge
  have h1 : Tendsto (fun n ↦ ∫ ω, esquash (X n ω) ∂μ) atTop (𝓝 (∫ ω, esquash (Y ω) ∂μ)) :=
    (tendstoInDistribution_iff_forall_integral_rclike_tendsto ℝ hlaw.forall_aemeasurable
      hlaw.aemeasurable_limit).mp hlaw
        (BoundedContinuousFunction.ofNormedAddCommGroup esquash continuous_esquash 1 hb)
  -- the negative part of the difference vanishes
  have h2 : Tendsto (fun n ↦ ∫ ω, max (esquash (Y ω) - esquash (X n ω)) 0 ∂μ) atTop (𝓝 0) := by
    suffices Tendsto (fun n ↦ ∫ ω, max (esquash (Y ω) - esquash (X n ω)) 0 ∂μ) atTop
        (𝓝 (∫ _, (0 : ℝ) ∂μ)) by simpa using this
    refine tendsto_integral_of_dominated_convergence (fun _ ↦ 1)
      (fun n ↦ ((hY.sub (hX n)).max aemeasurable_const).aestronglyMeasurable)
      (integrable_const _) (fun n ↦ .of_forall fun ω ↦ ?_) ?_
    · rw [Real.norm_eq_abs, abs_of_nonneg (le_max_right _ _)]
      exact max_le ((le_abs_self _).trans (abs_esquash_sub_le _ _)) zero_le_one
    · filter_upwards [hup] with ω hω
      refine tendsto_order.mpr ⟨fun a ha ↦ .of_forall fun n ↦ ha.trans_le (le_max_right _ _),
        fun a ha ↦ ?_⟩
      have hN : {x | esquash (Y ω) - a < esquash x} ∈ 𝓝 (Y ω) :=
        (isOpen_lt continuous_const continuous_esquash).mem_nhds (sub_lt_self _ ha)
      have hc : ∀ᶠ n in atTop, esquash (Y ω) - a < esquash (X n ω) := by
        rcases eq_or_ne (Y ω) ⊤ with ht | ht
        · exact .of_forall fun n ↦ (sub_lt_self _ ha).trans_le
            (antitone_esquash (ht ▸ le_top))
        · obtain ⟨c, hc, hsub⟩ := exists_Ico_subset_of_mem_nhds hN ⟨⊤, lt_top_iff_ne_top.mpr ht⟩
          filter_upwards [hω c hc] with n hn
          rcases le_total (X n ω) (Y ω) with h | h
          · exact (sub_lt_self _ ha).trans_le (antitone_esquash h)
          · exact hsub ⟨h, hn⟩
      filter_upwards [hc] with n hn
      exact max_lt (by linarith) ha
  have h3 : Tendsto (fun n ↦ ∫ ω, ‖esquash (X n ω) - esquash (Y ω)‖ ∂μ) atTop (𝓝 0) := by
    have he n : ∫ ω, ‖esquash (X n ω) - esquash (Y ω)‖ ∂μ =
        (∫ ω, esquash (X n ω) ∂μ) - (∫ ω, esquash (Y ω) ∂μ) +
          2 * ∫ ω, max (esquash (Y ω) - esquash (X n ω)) 0 ∂μ := by
      have hm : Integrable (fun ω ↦ max (esquash (Y ω) - esquash (X n ω)) 0) μ :=
        (hYi.sub (hXi n)).pos_part
      have hs : Integrable (fun ω ↦ esquash (X n ω) - esquash (Y ω)) μ := (hXi n).sub hYi
      rw [← integral_sub (hXi n) hYi, ← integral_const_mul, ← integral_add hs (hm.const_mul 2)]
      refine integral_congr_ae (.of_forall fun ω ↦ ?_)
      simp only [Real.norm_eq_abs]
      rcases le_total (esquash (X n ω)) (esquash (Y ω)) with h | h
      · rw [abs_of_nonpos (by linarith), max_eq_left (by linarith)]
        ring
      · rw [abs_of_nonneg (by linarith), max_eq_right (by linarith)]
        ring
    simp only [he]
    simpa using (h1.sub_const (∫ ω, esquash (Y ω) ∂μ)).add (h2.const_mul 2)
  refine tendstoInMeasure_of_tendsto_eLpNorm one_ne_zero ?_
  simp only [fun n ↦ eLpNorm_one_eq_lintegral_eNorm ((hXi n).sub hYi).aestronglyMeasurable,
    ← fun n ↦ ofReal_integral_norm_eq_lintegral_eNorm ((hXi n).sub hYi)]
  simpa using ENNReal.tendsto_ofReal h3

omit [IsProbabilityMeasure μ] in
/-- Countably many sequences that converge in probability have a common subsequence along which
all of them converge almost surely. -/
theorem exists_subseq_forall_tendsto_ae {X : ℕ → ℕ → Ω → ℝ} {Y : ℕ → Ω → ℝ}
    (h : ∀ j, TendstoInMeasure μ (X j) atTop (Y j)) :
    ∃ χ : ℕ → ℕ, StrictMono χ ∧
      ∀ᵐ ω ∂μ, ∀ j, Tendsto (fun k ↦ X j (χ k) ω) atTop (𝓝 (Y j ω)) := by
  have hev (k : ℕ) : ∀ᶠ n in atTop, ∀ j ∈ Finset.range (k + 1),
      μ {ω | (1 / 2 : ℝ) ^ k ≤ dist (X j n ω) (Y j ω)} ≤ (2⁻¹ : ℝ≥0∞) ^ k := by
    rw [eventually_all_finset]
    intro j _
    exact (tendstoInMeasure_iff_dist.mp (h j) _ (by positivity)).eventually_le_const
      (ENNReal.pow_pos (by simp) k)
  obtain ⟨χ, hχ, hk⟩ := extraction_forall_of_eventually hev
  refine ⟨χ, hχ, ae_all_iff.mpr fun j ↦ ?_⟩
  let s (k : ℕ) : Set Ω :=
    if j ≤ k then {ω | (1 / 2 : ℝ) ^ k ≤ dist (X j (χ k) ω) (Y j ω)} else ∅
  have hs : ∑' k, μ (s k) ≠ ∞ := by
    refine ne_top_of_le_ne_top (b := ∑' k : ℕ, (2⁻¹ : ℝ≥0∞) ^ k) ?_
      (tsum_le_tsum fun k ↦ ?_)
    · rw [ENNReal.tsum_geometric]
      simp
    · by_cases hj : j ≤ k
      · simp only [s, ite_eq_left hj]
        exact hk k j (Finset.mem_range.mpr (by lia))
      · simp [s, ite_eq_right hj]
  filter_upwards [ae_eventually_notMem hs] with ω hω
  rw [tendsto_iff_dist_tendsto_zero]
  refine squeeze_zero' (.of_forall fun _ ↦ dist_nonneg) ?_
    (tendsto_pow_atTop_nhds_zero_of_lt_one (r := (1 / 2 : ℝ)) (by norm_num) (by norm_num))
  filter_upwards [hω, eventually_ge_atTop j] with k hk hj
  simp only [s, ite_eq_left hj, mem_ofPred_eq, not_le] at hk
  exact hk.le

/-- **Convergence outside small exceptional sets.** If for every `δ > 0` there are sets `A n` with
probability eventually at most `δ` such that almost surely `W n → W'` along the `n` with
`ω ∉ A n`, then `W n → W'` in probability, and `W'` is measurable. -/
theorem aemeasurable_and_tendsto_of_exceptional {W : ℕ → Ω → ℝ≥0∞} {W' : Ω → ℝ≥0∞}
    (hW : ∀ n, AEMeasurable (W n) μ)
    (h : ∀ δ : ℝ≥0∞, 0 < δ → ∃ A : ℕ → Set Ω, (∀ᶠ n in atTop, μ (A n) ≤ δ) ∧
      ∀ᵐ ω ∂μ, Tendsto (fun n ↦ W n ω) (atTop ⊓ 𝓟 {n | ω ∉ A n}) (𝓝 (W' ω))) :
    AEMeasurable W' μ ∧
      TendstoInMeasure μ (fun n ω ↦ squash (W n ω)) atTop fun ω ↦ squash (W' ω) := by
  classical
  -- measurable versions
  let Z n := (hW n).mk
  have hZ n : Measurable (Z n) := (hW n).measurable_mk
  have hWZ : ∀ᵐ ω ∂μ, ∀ n, W n ω = Z n ω := ae_all_iff.mpr fun n ↦ (hW n).ae_eq_mk
  replace h (δ : ℝ≥0∞) (hδ : 0 < δ) : ∃ A : ℕ → Set Ω, (∀ n, MeasurableSet (A n)) ∧
      (∀ᶠ n in atTop, μ (A n) ≤ δ) ∧
      ∀ᵐ ω ∂μ, Tendsto (fun n ↦ Z n ω) (atTop ⊓ 𝓟 {n | ω ∉ A n}) (𝓝 (W' ω)) := by
    obtain ⟨A, hA, hl⟩ := h δ hδ
    refine ⟨fun n ↦ toMeasurable μ (A n), fun n ↦ measurableSet_toMeasurable _ _,
      by simpa only [measure_toMeasurable] using hA, ?_⟩
    filter_upwards [hl, hWZ] with ω hω hZω
    simp only [← hZω]
    exact hω.mono_left (inf_le_inf_left _ (principal_mono.mpr fun n hn hn' ↦
      hn (subset_toMeasurable _ _ hn')))
  have hmeas : AEMeasurable W' μ := by
    choose! A hAm hAμ hAl using h
    let δ (m : ℕ) : ℝ≥0∞ := 2⁻¹ ^ m
    have hδ m : 0 < δ m := ENNReal.pow_pos (by simp) m
    let V (m : ℕ) (ω : Ω) : ℝ≥0∞ :=
      limsup (fun n ↦ (A (δ m) n)ᶜ.indicator (Z n) ω) atTop
    have hV m : Measurable (V m) :=
      .limsup fun n ↦ (hZ n).indicator (hAm _ (hδ m) n).compl
    refine ⟨fun ω ↦ ⨆ m, V m ω, .iSup hV, ?_⟩
    have hle : ∀ᵐ ω ∂μ, ∀ m, V m ω ≤ W' ω := by
      refine ae_all_iff.mpr fun m ↦ (hAl _ (hδ m)).mono fun ω hω ↦ ?_
      refine le_of_forall_gt_imp_ge_of_dense fun c hc ↦ limsup_le_of_le (by isBoundedDefault) ?_
      filter_upwards [eventually_inf_principal.mp (hω.eventually_lt_const hc)] with n hn
      by_cases hA : ω ∈ A (δ m) n
      · simp [hA]
      · simpa [hA] using (hn hA).le
    have hge : ∀ᵐ ω ∂μ, ∃ m, ∃ᶠ n in atTop, ω ∉ A (δ m) n := by
      rw [ae_iff, ← nonpos_iff_eq_zero]
      have hlim : Tendsto δ atTop (𝓝 0) :=
        ENNReal.tendsto_pow_atTop_nhds_zero_of_lt_one ENNReal.one_half_lt_one
      refine ge_of_tendsto' hlim fun m ↦ ?_
      have hsub : {ω | ¬ ∃ m, ∃ᶠ n in atTop, ω ∉ A (δ m) n} ⊆
          ⋃ N, ⋂ n ≥ N, A (δ m) n := by
        intro ω hω
        simp only [mem_ofPred_eq, not_exists, not_frequently, not_not] at hω
        obtain ⟨N, hN⟩ := eventually_atTop.mp (hω m)
        exact mem_iUnion.mpr ⟨N, mem_iInter₂.mpr hN⟩
      refine (measure_mono hsub).trans ?_
      have hmono : Monotone fun N ↦ ⋂ n ≥ N, A (δ m) n := fun a b hab ↦
        iInter₂_mono' fun n hn ↦ ⟨n, le_trans hab hn, Subset.rfl⟩
      rw [hmono.measure_iUnion]
      refine iSup_le fun N ↦ ?_
      obtain ⟨n, hn, hnN⟩ := ((hAμ _ (hδ m)).and (eventually_ge_atTop N)).exists
      exact (measure_mono (iInter₂_subset n hnN)).trans hn
    filter_upwards [hle, hge, ae_all_iff.mpr fun m ↦ hAl _ (hδ m)] with ω h1 ⟨m, hm⟩ h3
    refine le_antisymm (le_trans (le_of_forall_lt_imp_le_of_dense fun c hc ↦ ?_)
      (le_iSup _ m)) (iSup_le h1)
    refine le_limsup_of_frequently_le ((hm.and_eventually
      (eventually_inf_principal.mp ((h3 m).eventually_const_lt hc))).mono fun n hn ↦ ?_)
      (by isBoundedDefault)
    simpa [hn.1] using (hn.2 hn.1).le
  refine ⟨hmeas, ?_⟩
  refine TendstoInMeasure.congr_left (f := fun n ω ↦ squash (Z n ω))
    (fun n ↦ (hW n).ae_eq_mk.symm.mono fun ω hω ↦ congrArg squash hω) ?_
  refine TendstoInMeasure.congr_right (g := fun ω ↦ squash (hmeas.mk _ ω))
    (hmeas.ae_eq_mk.symm.mono fun ω hω ↦ congrArg squash hω) ?_
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  rw [ENNReal.tendsto_nhds_zero]
  intro η hη
  obtain ⟨A, hAm, hAμ, hAl⟩ := h (η / 2) (ENNReal.half_pos hη.ne')
  let B n := {ω | ε ≤ dist (squash (Z n ω)) (squash (hmeas.mk _ ω))}
  have hB n : MeasurableSet (B n) :=
    measurableSet_le measurable_const ((continuous_squash.measurable.comp (hZ n)).dist
      (continuous_squash.measurable.comp hmeas.measurable_mk))
  have h0 : Tendsto (fun n ↦ μ (B n \ A n)) atTop (𝓝 (μ ∅)) := by
    refine tendsto_measure_of_ae_tendsto_indicator_of_isFiniteMeasure _ .empty
      (fun n ↦ (hB n).diff (hAm n)) ?_
    filter_upwards [hAl, hmeas.ae_eq_mk] with ω hω he
    rw [he] at hω
    have := (continuous_squash.tendsto _).comp hω
    filter_upwards [eventually_inf_principal.mp
      ((tendsto_iff_dist_tendsto_zero.mp this).eventually_lt_const hε)] with n hn
    simp only [mem_empty_iff_false, iff_false]
    exact fun hmem ↦ (hn hmem.2).not_ge hmem.1
  rw [measure_empty] at h0
  filter_upwards [hAμ, h0.eventually_le_const (ENNReal.half_pos hη.ne')] with n h1 h2
  calc μ (B n) ≤ μ (B n \ A n) + μ (A n) := by
        refine (measure_mono ?_).trans (measure_union_le _ _)
        rw [sdiff_union_self]
        exact subset_union_left
    _ ≤ η / 2 + η / 2 := add_le_add h2 h1
    _ = η := ENNReal.add_halves η

end Asymptotics.Uniform

end
