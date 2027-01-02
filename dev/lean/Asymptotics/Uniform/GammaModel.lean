module

public import Asymptotics.Uniform.Cutoff
public import Asymptotics.Uniform.GammaShape
import TauCeti.Probability.Distributions.Gamma.Pi
import Mathlib.Tactic

set_option linter.style.header false

/-! # The gamma model and its three likelihood ratio statistics

A sample of size `n` from the gamma law with shape `α` and scale `θ` is a point of `Fin n → ℝ` with
the product law. Both parameters are unknown. For a function `φ` of the parameter pair, `stat φ` is
the likelihood ratio statistic of the null hypothesis that `φ` has its true value. The likelihood is
the product of the densities and its suprema run over all pairs of positive parameters.

* `ae_sample`: almost every sample is positive, and not constant if `n ≥ 2`. Then `W > 0`.
* `logLike_eq`: on positive samples the log likelihood is
  `n (prof W α - α h (mean x / (α θ)) - mean (log x))`.
* `stat_le`, `le_stat`: for samples with `W > 0`, the statistic is
  `2 n inf (prof W α̂ - prof W α + α h (mean x / (α θ)))`, the infimum running over the null. It is
  stated as an upper bound at each point of the null and as a lower bound.
* `stat_shape_eq`: the statistic of the shape is `2 n (prof W α̂ - prof W α₀)`.
* `aemeasurable_stat`: the statistics are almost everywhere measurable, for every function `φ`.

This is Step 1 of `dev/research/uniform-wilks/gamma.md`.

## Deviations

The fitted mean and scale are not separate theorems. They enter through the split, where the mean
term vanishes at `α θ = mean x`.
-/

public section

open Set MeasureTheory ProbabilityTheory TauCeti.Probability UnivariateML.Gamma
open scoped ENNReal NNReal

namespace Asymptotics.Uniform

/-! ## Statistics of a real log likelihood with a maximizer -/

section Real

variable {Θ : Type*} {L : Θ → ℝ} {M F : Set Θ} {t : Θ}

private theorem exists_real_iSup (hF : F.Nonempty) (hFM : F ⊆ M) (hm : IsMaxOn L M t) :
    ∃ s : ℝ, (⨆ θ ∈ F, ((L θ : ℝ) : EReal)) = (s : EReal) ∧ ∀ θ ∈ F, L θ ≤ s := by
  obtain ⟨q, hq⟩ := hF
  have h1 (θ : Θ) (hθ : θ ∈ F) : ((L θ : ℝ) : EReal) ≤ ⨆ θ ∈ F, ((L θ : ℝ) : EReal) :=
    le_iSup₂ (f := fun θ (_ : θ ∈ F) ↦ ((L θ : ℝ) : EReal)) θ hθ
  have h2 : (⨆ θ ∈ F, ((L θ : ℝ) : EReal)) ≤ ((L t : ℝ) : EReal) :=
    iSup₂_le fun θ hθ ↦ EReal.coe_le_coe_iff.mpr (hm (hFM hθ))
  have h3 : (⨆ θ ∈ F, ((L θ : ℝ) : EReal)) ≠ ⊤ := fun h ↦ by simp [h] at h2
  have h4 : (⨆ θ ∈ F, ((L θ : ℝ) : EReal)) ≠ ⊥ := fun h ↦ by
    have := h1 q hq
    simp [h] at this
  refine ⟨_, (EReal.coe_toReal h3 h4).symm, fun θ hθ ↦ ?_⟩
  rw [← EReal.coe_le_coe_iff, EReal.coe_toReal h3 h4]
  exact h1 θ hθ

private theorem lrStat_real (ht : t ∈ M) (hF : F.Nonempty) (hFM : F ⊆ M) (hm : IsMaxOn L M t) :
    ∃ s : ℝ, (⨆ θ ∈ F, ((L θ : ℝ) : EReal)) = (s : EReal) ∧ (∀ θ ∈ F, L θ ≤ s) ∧
      lrStat (fun θ ↦ ((L θ : ℝ) : EReal)) M F = ENNReal.ofReal (2 * (L t - s)) := by
  obtain ⟨s, hs, hl⟩ := exists_real_iSup hF hFM hm
  refine ⟨s, hs, hl, ?_⟩
  have hM : (⨆ θ ∈ M, ((L θ : ℝ) : EReal)) = ((L t : ℝ) : EReal) :=
    le_antisymm (iSup₂_le fun θ hθ ↦ EReal.coe_le_coe_iff.mpr (hm hθ))
      (le_iSup₂ (f := fun θ (_ : θ ∈ M) ↦ ((L θ : ℝ) : EReal)) t ht)
  rw [lrStat, hs, hM, ite_eq_right (by simp), ← EReal.coe_sub, EReal.real_coe_toENNReal,
    ENNReal.ofReal_mul (by norm_num), ENNReal.ofReal_ofNat]

/-- Each point of the null bounds the statistic from above. -/
theorem lrStat_real_le (ht : t ∈ M) (hFM : F ⊆ M) (hm : IsMaxOn L M t) {q : Θ} (hq : q ∈ F) :
    lrStat (fun θ ↦ ((L θ : ℝ) : EReal)) M F ≤ ENNReal.ofReal (2 * (L t - L q)) := by
  obtain ⟨s, _, hl, he⟩ := lrStat_real ht ⟨q, hq⟩ hFM hm
  rw [he]
  have := hl q hq
  gcongr

/-- A lower bound that holds at each point of the null bounds the statistic from below. -/
theorem le_lrStat_real (ht : t ∈ M) (hF : F.Nonempty) (hFM : F ⊆ M) (hm : IsMaxOn L M t) {d : ℝ}
    (hd : ∀ q ∈ F, d ≤ 2 * (L t - L q)) :
    ENNReal.ofReal d ≤ lrStat (fun θ ↦ ((L θ : ℝ) : EReal)) M F := by
  obtain ⟨s, hs, _, he⟩ := lrStat_real ht hF hFM hm
  rw [he]
  refine ENNReal.ofReal_le_ofReal ?_
  have h1 : (⨆ θ ∈ F, ((L θ : ℝ) : EReal)) ≤ ((L t - d / 2 : ℝ) : EReal) :=
    iSup₂_le fun q hq ↦ EReal.coe_le_coe_iff.mpr (by linarith [hd q hq])
  rw [hs, EReal.coe_le_coe_iff] at h1
  linarith

/-- A continuous function has the same supremum over a set and over a countable dense subset. -/
private theorem exists_countable_iSup [TopologicalSpace Θ] [SecondCountableTopology Θ]
    (F : Set Θ) : ∃ T : Set Θ, T.Countable ∧ ∀ f : Θ → EReal, ContinuousOn f F →
      (⨆ θ ∈ F, f θ) = ⨆ θ ∈ T, f θ := by
  obtain ⟨s, hs, hd⟩ := TopologicalSpace.exists_countable_dense F
  refine ⟨Subtype.val '' s, hs.image _, fun f hf ↦ le_antisymm (iSup₂_le fun θ hθ ↦ ?_) ?_⟩
  · have hc : Continuous (F.domRestrict f) := continuousOn_iff_continuous_domRestrict.mp hf
    have hcl : IsClosed {q : F | F.domRestrict f q ≤ ⨆ θ ∈ Subtype.val '' s, f θ} :=
      isClosed_le hc continuous_const
    have hsub : s ⊆ {q : F | F.domRestrict f q ≤ ⨆ θ ∈ Subtype.val '' s, f θ} := fun q hq ↦
      le_iSup₂ (f := fun θ (_ : θ ∈ Subtype.val '' s) ↦ f θ) q.1 (mem_image_of_mem _ hq)
    exact (hcl.closure_subset_iff.mpr hsub) (hd ⟨θ, hθ⟩)
  · refine iSup₂_le fun θ hθ ↦ ?_
    obtain ⟨q, _, rfl⟩ := hθ
    exact le_iSup₂ (f := fun θ (_ : θ ∈ F) ↦ f θ) q.1 q.2

/-- The statistic is almost everywhere measurable if the log likelihood is almost surely
continuous on the model. -/
theorem aemeasurable_lrStat [TopologicalSpace Θ] [SecondCountableTopology Θ] {Ω : Type*}
    [MeasurableSpace Ω] {P : Measure Ω} {ℓ : Ω → Θ → EReal} (hFM : F ⊆ M)
    (hℓ : ∀ θ, Measurable fun ω ↦ ℓ ω θ) (hc : ∀ᵐ ω ∂P, ContinuousOn (ℓ ω) M) :
    AEMeasurable (fun ω ↦ lrStat (ℓ ω) M F) P := by
  obtain ⟨T, hT, hTe⟩ := exists_countable_iSup M
  obtain ⟨S, hS, hSe⟩ := exists_countable_iSup F
  refine ⟨_, measurable_lrStat hT hS hℓ, ?_⟩
  filter_upwards [hc] with ω hω
  simp only [lrStat, hTe _ hω, hSe _ (hω.mono hFM)]

end Real

namespace GammaCorner

/-! ## The model -/

/-- The true parameters: pairs of a positive shape and a positive scale. -/
abbrev Truth : Type := {p : ℝ × ℝ // p ∈ domain}

theorem Truth.shape_pos (p : Truth) : 0 < p.1.1 := p.2.1

theorem Truth.scale_pos (p : Truth) : 0 < p.1.2 := p.2.2

/-- The law of `n` independent gamma variables with shape `p.1` and scale `p.2`. -/
@[expose] noncomputable def sampleLaw (n : ℕ) (p : Truth) : Measure (Fin n → ℝ) :=
  Measure.pi fun _ ↦ gammaMeasure p.1.1 p.1.2⁻¹

instance (n : ℕ) (p : Truth) : IsProbabilityMeasure (sampleLaw n p) := by
  have := isProbabilityMeasure_gammaMeasure p.shape_pos (inv_pos.mpr p.scale_pos)
  unfold sampleLaw
  infer_instance

/-- The log likelihood of a sample at shape `q.1` and scale `q.2`, with values in `[-∞, ∞]`. -/
@[expose] noncomputable def logLike {n : ℕ} (x : Fin n → ℝ) (q : ℝ × ℝ) : EReal :=
  ENNReal.log (∏ i, gammaPDF q.1 q.2⁻¹ (x i))

/-- The likelihood ratio statistic of the hypothesis that `φ` has its true value, with both
parameters unknown. -/
@[expose] noncomputable def stat (φ : ℝ × ℝ → ℝ) (n : ℕ) (p : Truth) (x : Fin n → ℝ) : ℝ≥0∞ :=
  lrStat (logLike x) domain {q ∈ domain | φ q = φ p.1}

variable {n : ℕ} {x : Fin n → ℝ}

/-- The log likelihood as a real function, for positive samples. -/
private noncomputable def realLike (x : Fin n → ℝ) (q : ℝ × ℝ) : ℝ :=
  ∑ i, (-q.1 * Real.log q.2 - Real.log (Real.Gamma q.1) + (q.1 - 1) * Real.log (x i) - q.2⁻¹ * x i)

private theorem logLike_eq_real (hx : ∀ i, 0 < x i) {q : ℝ × ℝ} (hq : q ∈ domain) :
    logLike x q = ((realLike x q : ℝ) : EReal) := by
  have h1 : 0 < q.1 := hq.1
  have h2 : 0 < q.2 := hq.2
  have hi (i : Fin n) : gammaPDF q.1 q.2⁻¹ (x i) = ENNReal.ofReal (Real.exp
      (-q.1 * Real.log q.2 - Real.log (Real.Gamma q.1) + (q.1 - 1) * Real.log (x i) -
        q.2⁻¹ * x i)) := by
    rw [gammaPDF_of_nonneg (hx i).le, Real.rpow_def_of_pos (inv_pos.mpr h2),
      Real.rpow_def_of_pos (hx i), Real.log_inv]
    congr 1
    nth_rw 1 [← Real.exp_log (Real.Gamma_pos_of_pos h1)]
    rw [← Real.exp_sub, ← Real.exp_add, ← Real.exp_add]
    congr 1
    ring
  simp only [logLike, hi]
  rw [← ENNReal.ofReal_prod_of_nonneg fun _ _ ↦ (Real.exp_pos _).le, ← Real.exp_sum,
    ENNReal.log_ofReal_of_pos (Real.exp_pos _), Real.log_exp]
  rfl

private theorem continuousOn_realLike (x : Fin n → ℝ) : ContinuousOn (realLike x) domain := by
  have hg : ContinuousOn (fun a : ℝ ↦ Real.log (Real.Gamma a)) (Ioi 0) := fun a ha ↦
    (hasDerivAt_logGamma ha).continuousAt.continuousWithinAt
  have h1 : ContinuousOn (fun q : ℝ × ℝ ↦ Real.log (Real.Gamma q.1)) domain :=
    hg.comp continuousOn_fst fun q hq ↦ hq.1
  have h2 : ContinuousOn (fun q : ℝ × ℝ ↦ Real.log q.2) domain :=
    continuousOn_snd.log fun q (hq : q ∈ domain) ↦ (show 0 < q.2 from hq.2).ne'
  have h3 : ContinuousOn (fun q : ℝ × ℝ ↦ q.2⁻¹) domain :=
    continuousOn_snd.inv₀ fun q (hq : q ∈ domain) ↦ (show 0 < q.2 from hq.2).ne'
  unfold realLike
  fun_prop

/-- The split of the log likelihood into a shape part and a mean part. -/
private theorem realLike_eq (hn : 0 < n) (hx : ∀ i, 0 < x i) {q : ℝ × ℝ} (hq : q ∈ domain) :
    realLike x q = n * (prof (logRatio x) q.1 - q.1 * h (avg x / (q.1 * q.2)) - avgLog x) := by
  have h1 : 0 < q.1 := hq.1
  have h2 : 0 < q.2 := hq.2
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have : Nonempty (Fin n) := ⟨⟨0, hn⟩⟩
  have hs : 0 < ∑ i, x i := Finset.sum_pos (fun i _ ↦ hx i) Finset.univ_nonempty
  have hm : 0 < avg x := div_pos hs hn'
  have h3 : logRatio x = Real.log (avg x) - avgLog x := by
    simp [logRatio, avg, avgLog]
  have e1 : ∑ i, x i = n * avg x := by
    rw [avg]
    field_simp
  have e2 : ∑ i, Real.log (x i) = n * avgLog x := by
    rw [avgLog, avg]
    field_simp
  rw [realLike]
  simp only [Finset.sum_sub_distrib, Finset.sum_add_distrib, ← Finset.mul_sum, Finset.sum_const,
    Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, e1, e2]
  rw [h3, prof, h, Real.log_div hm.ne' (mul_pos h1 h2).ne', Real.log_mul h1.ne' h2.ne']
  field_simp
  ring

/-- **The likelihood split.** -/
theorem logLike_eq (hn : 0 < n) (hx : ∀ i, 0 < x i) {q : ℝ × ℝ} (hq : q ∈ domain) :
    logLike x q =
      ((n * (prof (logRatio x) q.1 - q.1 * h (avg x / (q.1 * q.2)) - avgLog x) : ℝ) : EReal) := by
  rw [logLike_eq_real hx hq, realLike_eq hn hx hq]

theorem avg_pos (hn : 0 < n) (hx : ∀ i, 0 < x i) : 0 < avg x := by
  have : Nonempty (Fin n) := ⟨⟨0, hn⟩⟩
  exact div_pos (Finset.sum_pos (fun i _ ↦ hx i) Finset.univ_nonempty) (by exact_mod_cast hn)

/-- `W > 0` exactly if the sample is not constant. -/
theorem logRatio_pos_iff (hn : 0 < n) (hx : ∀ i, 0 < x i) :
    0 < logRatio x ↔ ∃ i j, x i ≠ x j := by
  have h3 : logRatio x = jensenGap x := by simp [logRatio, jensenGap, avg, avgLog]
  obtain ⟨h1, h2⟩ := jensenGap_spec hn hx
  rw [h3, h1.lt_iff_ne, ne_comm, ne_eq, h2]
  push Not
  rfl

/-- **The fit.** If `W > 0`, the pair of the fitted shape and `mean x / shape` is a
maximizer of the likelihood over the full model. It is the only one by `jointMLE`. -/
theorem isMaxOn_logLike (hn : 0 < n) (hx : ∀ i, 0 < x i) (hw : 0 < logRatio x) :
    (shape (logRatio x), avg x / shape (logRatio x)) ∈ domain ∧
      IsMaxOn (fun q : ℝ × ℝ ↦ n * (prof (logRatio x) q.1 - q.1 * h (avg x / (q.1 * q.2)) -
        avgLog x)) domain (shape (logRatio x), avg x / shape (logRatio x)) := by
  have hs := shape_pos hw
  have hm := avg_pos hn hx
  refine ⟨⟨hs, div_pos hm hs⟩, fun q hq ↦ ?_⟩
  have h1 : 0 < q.1 := hq.1
  have h2 : 0 < q.2 := hq.2
  have h3 := isMaxOn_prof hw h1
  have h4 := mul_nonneg h1.le (h_nonneg (div_pos hm (mul_pos h1 h2)))
  have h5 : h (avg x / (shape (logRatio x) * (avg x / shape (logRatio x)))) = 0 := by
    rw [mul_div_cancel₀ _ hs.ne', div_self hm.ne']
    simp [h]
  change (n : ℝ) * _ ≤ n * _
  simp only [h5]
  refine mul_le_mul_of_nonneg_left ?_ (Nat.cast_nonneg n)
  change prof _ _ ≤ prof _ _ at h3
  linarith

/-- The loss of a pair of parameters against the fit, per observation. -/
@[expose] noncomputable def loss (x : Fin n → ℝ) (q : ℝ × ℝ) : ℝ :=
  prof (logRatio x) (shape (logRatio x)) - prof (logRatio x) q.1 +
    q.1 * h (avg x / (q.1 * q.2))

private theorem two_mul_diff (hn : 0 < n) (hx : ∀ i, 0 < x i) (hw : 0 < logRatio x) (q : ℝ × ℝ) :
    2 * ((fun q : ℝ × ℝ ↦ n * (prof (logRatio x) q.1 - q.1 * h (avg x / (q.1 * q.2)) -
      avgLog x)) (shape (logRatio x), avg x / shape (logRatio x)) -
      (fun q : ℝ × ℝ ↦ n * (prof (logRatio x) q.1 - q.1 * h (avg x / (q.1 * q.2)) -
      avgLog x)) q) = 2 * n * loss x q := by
  have hs := shape_pos hw
  have hm := avg_pos hn hx
  have h5 : h (avg x / (shape (logRatio x) * (avg x / shape (logRatio x)))) = 0 := by
    rw [mul_div_cancel₀ _ hs.ne', div_self hm.ne']
    simp [h]
  simp only [h5, loss]
  ring

private theorem stat_congr (φ : ℝ × ℝ → ℝ) (p : Truth) (hn : 0 < n) (hx : ∀ i, 0 < x i) :
    lrStat (logLike x) domain {q ∈ domain | φ q = φ p.1} =
      lrStat (fun q ↦ ((n * (prof (logRatio x) q.1 - q.1 * h (avg x / (q.1 * q.2)) -
        avgLog x) : ℝ) : EReal)) domain {q ∈ domain | φ q = φ p.1} :=
  lrStat_congr (fun _ hθ ↦ logLike_eq hn hx hθ)
    fun θ (hθ : θ ∈ {q ∈ domain | φ q = φ p.1}) ↦ logLike_eq hn hx hθ.1

/-- Every pair in the null bounds the statistic from above. -/
theorem stat_le (φ : ℝ × ℝ → ℝ) (p : Truth) (hn : 0 < n) (hx : ∀ i, 0 < x i)
    (hw : 0 < logRatio x) {q : ℝ × ℝ} (hq : q ∈ domain) (hφ : φ q = φ p.1) :
    stat φ n p x ≤ ENNReal.ofReal (2 * n * loss x q) := by
  obtain ⟨h1, h2⟩ := isMaxOn_logLike hn hx hw
  rw [stat, stat_congr φ p hn hx, ← two_mul_diff hn hx hw]
  exact lrStat_real_le h1 (sep_subset _ _) h2 ⟨hq, hφ⟩

/-- A lower bound for the loss over the null bounds the statistic from below. -/
theorem le_stat (φ : ℝ × ℝ → ℝ) (p : Truth) (hn : 0 < n) (hx : ∀ i, 0 < x i)
    (hw : 0 < logRatio x) {d : ℝ} (hd : ∀ q ∈ domain, φ q = φ p.1 → d ≤ 2 * n * loss x q) :
    ENNReal.ofReal d ≤ stat φ n p x := by
  obtain ⟨h1, h2⟩ := isMaxOn_logLike hn hx hw
  rw [stat, stat_congr φ p hn hx]
  have hF : {q ∈ domain | φ q = φ p.1}.Nonempty := ⟨p.1, p.2, rfl⟩
  refine le_lrStat_real h1 hF (sep_subset _ _) h2 fun q hq ↦ ?_
  rw [two_mul_diff hn hx hw]
  exact hd q hq.1 hq.2

/-- The statistic of the shape depends on the sample through `W` alone. -/
theorem stat_shape_eq (p : Truth) (hn : 0 < n) (hx : ∀ i, 0 < x i) (hw : 0 < logRatio x) :
    stat Prod.fst n p x = ENNReal.ofReal
      (2 * n * (prof (logRatio x) (shape (logRatio x)) - prof (logRatio x) p.1.1)) := by
  have hm := avg_pos hn hx
  have hp := p.shape_pos
  refine le_antisymm ?_ (le_stat _ p hn hx hw fun q hq hφ ↦ ?_)
  · refine (stat_le Prod.fst p hn hx hw (q := (p.1.1, avg x / p.1.1)) ⟨hp, div_pos hm hp⟩
      rfl).trans_eq ?_
    have h5 : h (avg x / (p.1.1 * (avg x / p.1.1))) = 0 := by
      rw [mul_div_cancel₀ _ hp.ne', div_self hm.ne']
      simp [h]
    simp only [loss, h5, mul_zero, add_zero]
  · have h1 : 0 < q.1 := hq.1
    have h2 : 0 < q.2 := hq.2
    have h4 := mul_nonneg h1.le (h_nonneg (div_pos hm (mul_pos h1 h2)))
    have h6 : q.1 = p.1.1 := hφ
    rw [loss, ← h6]
    gcongr
    linarith

/-! ## Almost sure properties and measurability -/

theorem ae_pos (n : ℕ) (p : Truth) : ∀ᵐ x ∂sampleLaw n p, ∀ i, 0 < x i :=
  ae_pos_pi_gammaMeasure (fun _ ↦ p.1.1) fun _ ↦ p.1.2⁻¹

/-- **Ties have probability zero.** -/
theorem ae_ne (p : Truth) {i j : Fin n} (hij : i ≠ j) : ∀ᵐ x ∂sampleLaw n p, x i ≠ x j := by
  have hp := isProbabilityMeasure_gammaMeasure p.shape_pos (inv_pos.mpr p.scale_pos)
  let ν := gammaMeasure p.1.1 p.1.2⁻¹
  have hind : IndepFun (fun x : Fin n → ℝ ↦ x i) (fun x ↦ x j) (sampleLaw n p) :=
    (iIndepFun_pi (μ := fun _ : Fin n ↦ ν) (X := fun _ ↦ id) fun _ ↦ aemeasurable_id).indepFun hij
  have hl (k : Fin n) : (sampleLaw n p).map (fun x ↦ x k) = ν :=
    (measurePreserving_eval (fun _ : Fin n ↦ ν) k).map_eq
  have hpair : (sampleLaw n p).map (fun x ↦ (x i, x j)) = ν.prod ν := by
    rw [hind.map_prod_eq_prod_map_map (measurable_pi_apply i).aemeasurable
      (measurable_pi_apply j).aemeasurable, hl, hl]
  have hoff : MeasurableSet {x : ℝ × ℝ | x.1 ≠ x.2} :=
    (measurableSet_eq_fun measurable_fst measurable_snd).compl
  rw [← ae_map_iff (f := fun x : Fin n → ℝ ↦ (x i, x j)) (by fun_prop) hoff, hpair]
  refine (Measure.ae_prod_iff_ae_ae hoff).2 (ae_of_all _ fun x ↦ ?_)
  rw [ae_iff]
  have he : {y : ℝ | ¬ (x ≠ y)} = {x} := by
    ext y
    simp [eq_comm]
  rw [he]
  exact withDensity_absolutelyContinuous _ _ (measure_singleton x)

/-- Almost every sample of size at least two is positive and has `W > 0`. -/
theorem ae_sample (p : Truth) (hn : 2 ≤ n) :
    ∀ᵐ x ∂sampleLaw n p, (∀ i, 0 < x i) ∧ 0 < logRatio x := by
  have hij : (⟨0, by omega⟩ : Fin n) ≠ ⟨1, by omega⟩ := by simp
  filter_upwards [ae_pos n p, ae_ne p hij] with x hx hne
  exact ⟨hx, (logRatio_pos_iff (by omega) hx).mpr ⟨_, _, hne⟩⟩

theorem aemeasurable_stat (φ : ℝ × ℝ → ℝ) (n : ℕ) (p : Truth) :
    AEMeasurable (stat φ n p) (sampleLaw n p) := by
  refine aemeasurable_lrStat (ℓ := logLike) (sep_subset _ _) (fun q ↦ ?_) ?_
  · have hm : Measurable (gammaPDF q.1 q.2⁻¹) := (measurable_gammaPDFReal _ _).ennreal_ofReal
    have : Measurable fun x : Fin n → ℝ ↦ ∏ i, gammaPDF q.1 q.2⁻¹ (x i) :=
      Finset.measurable_fun_prod _ fun i _ ↦ hm.comp (measurable_pi_apply i)
    exact ENNReal.measurable_log.comp this
  · filter_upwards [ae_pos n p] with x hx
    exact (continuous_coe_real_ereal.comp_continuousOn (continuousOn_realLike x)).congr
      fun q hq ↦ logLike_eq_real hx hq

end GammaCorner

end Asymptotics.Uniform

end
