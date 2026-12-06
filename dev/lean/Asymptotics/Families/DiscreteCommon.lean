module

public import Asymptotics.Confine.Basic
import Mathlib.MeasureTheory.Integral.Bochner.SumMeasure

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.DiscreteCommon

variable {Θ : Type*} {domain : Set Θ} {L : ℕ → Θ → ℝ} {truth : Θ}

@[expose] noncomputable def mass (L : ℕ → Θ → ℝ) (p : Θ) (k : ℕ) : ℝ :=
  Real.exp (L k p)

theorem mass_le_one (hnorm : ∀ p ∈ domain, HasSum (mass L p) 1) {p : Θ}
    (hp : p ∈ domain) (k : ℕ) : mass L p k ≤ 1 := by
  rw [← (hnorm p hp).tsum_eq]
  have h := (hnorm p hp).summable.sum_le_tsum ({k} : Finset ℕ)
    (fun j _ ↦ (show 0 ≤ mass L p j from (Real.exp_pos _).le))
  simpa only [Finset.sum_singleton] using h

private theorem log_sqrt_bound {t : ℝ} (ht : 0 < t) :
    Real.log t ≤ t - 1 - (Real.sqrt t - 1)^2 := by
  have hs := Real.sqrt_pos.2 ht
  have h := Real.log_le_sub_one_of_pos hs
  have hlog : Real.log t = 2*Real.log (Real.sqrt t) := by
    calc
      _ = Real.log ((Real.sqrt t)^2) := by rw [Real.sq_sqrt ht.le]
      _ = _ := by rw [Real.log_pow]; norm_num
  rw [hlog]
  nlinarith [Real.sq_sqrt ht.le]

/-- An explicit, uniform finite-prefix KL loss if any designated mass differs
from its true value. The missing true tail mass is the only slack. -/
theorem prefix_gap (hnorm : ∀ p ∈ domain, HasSum (mass L p) 1) {ε : ℝ} (hε : 0 < ε) (j N : ℕ) (hj : j < N)
    {p : Θ} (hp : p ∈ domain) (hbad : ε ≤ |mass L p j - mass L truth j|) :
    let w := mass L truth
    let gap := w j * (ε / (w j * (Real.sqrt (1/w j)+1)))^2
    (∑ k ∈ Finset.range N, w k * L k p) ≤
      (∑ k ∈ Finset.range N, w k * L k truth) +
        (1-∑ k ∈ Finset.range N, w k) - gap := by
  let w := mass L truth
  let t := fun k ↦ mass L p k / w k
  let g := fun k ↦ w k*(Real.sqrt (t k)-1)^2
  let gap := w j * (ε / (w j * (Real.sqrt (1/w j)+1)))^2
  have hw (k : ℕ) : 0 < w k := Real.exp_pos _
  have ht (k : ℕ) : 0 < t k := div_pos (Real.exp_pos _) (hw k)
  have hg (k : ℕ) : 0 ≤ g k := mul_nonneg (hw k).le (sq_nonneg _)
  have hlog (k : ℕ) : Real.log (t k) = L k p - L k truth := by
    dsimp [t,w,mass]
    rw [Real.log_div (Real.exp_pos _).ne' (Real.exp_pos _).ne', Real.log_exp, Real.log_exp]
  have hpoint (k : ℕ) : w k * L k p ≤
      w k*L k truth + (mass L p k - w k) - g k := by
    have h := mul_le_mul_of_nonneg_left (log_sqrt_bound (ht k)) (hw k).le
    rw [hlog] at h
    have he : w k*t k = mass L p k := by dsimp [t]; field_simp [(hw k).ne']
    dsimp [g] at *
    nlinarith only [h,he]
  have hgj : gap ≤ g j := by
    have hupper : Real.sqrt (t j)+1 ≤ Real.sqrt (1/w j)+1 := by
      gcongr
      exact div_le_div_of_nonneg_right (mass_le_one hnorm hp _) (hw _).le
    have hpos : 0 < w j*(Real.sqrt (1/w j)+1) := mul_pos (hw j) (by positivity)
    have he : mass L p j - w j = w j*(Real.sqrt (t j)-1)*(Real.sqrt (t j)+1) := by
      have h : w j*t j = mass L p j := by dsimp [t]; field_simp [(hw j).ne']
      rw [← h]
      nth_rw 1 [← Real.sq_sqrt (ht j).le]
      ring
    rw [he,abs_mul,abs_mul,abs_of_pos (hw j),abs_of_nonneg (by positivity : 0 ≤ Real.sqrt (t j)+1)] at hbad
    have h := hbad.trans (mul_le_mul_of_nonneg_left hupper (mul_nonneg (hw j).le (abs_nonneg _)))
    have hh : ε/(w j*(Real.sqrt (1/w j)+1)) ≤ |Real.sqrt (t j)-1| := by
      apply (div_le_iff₀ hpos).2
      linarith
    dsimp [gap,g]
    rw [← sq_abs (Real.sqrt (t j)-1)]
    exact mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (by positivity) hh 2) (hw j).le
  have htotal : ∑ k ∈ Finset.range N, mass L p k ≤ 1 := by
    rw [← (hnorm p hp).tsum_eq]
    exact (hnorm p hp).summable.sum_le_tsum _ (fun _ _ ↦ (Real.exp_pos _).le)
  have hgsum : gap ≤ ∑ k ∈ Finset.range N, g k :=
    hgj.trans (Finset.single_le_sum (fun k _ ↦ hg k) (Finset.mem_range.mpr hj))
  have hsum := Finset.sum_le_sum (s := Finset.range N) (fun k _ ↦ hpoint k)
  simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib] at hsum
  linarith


theorem logDensity_nonpos (hnorm : ∀ p ∈ domain, HasSum (mass L p) 1)
    {p : Θ} (hp : p ∈ domain) (k : ℕ) : L k p ≤ 0 := by
  have h := mass_le_one hnorm hp k
  exact Real.exp_le_one_iff.mp h

@[expose] noncomputable def frequency {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {ν : Measure ℕ} (sample : IIDSample P ν) (k n : ℕ) (ω : Ω) : ℝ :=
  empiricalMean sample (fun x ↦ if x=k then (1 : ℝ) else 0) n ω

private theorem empirical_prefix_le {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {ν : Measure ℕ} (sample : IIDSample P ν) (N n : ℕ) (ω : Ω)
    (hnorm : ∀ p ∈ domain, HasSum (mass L p) 1) {p : Θ} (hp : p ∈ domain) :
    empiricalMean sample (fun k ↦ L k p) n ω ≤
      ∑ k ∈ Finset.range N, frequency sample k n ω * L k p := by
  have hpt (x : ℕ) : L x p ≤
      ∑ k ∈ Finset.range N, (if x=k then (1 : ℝ) else 0) * L k p := by
    simp only [ite_mul,one_mul,zero_mul]
    rw [Finset.sum_ite_eq]
    split_ifs
    · exact le_rfl
    · exact logDensity_nonpos hnorm hp x
  unfold frequency empiricalMean
  simp only [smul_eq_mul]
  calc
    _ ≤ (n : ℝ)⁻¹ * (∑ i ∈ Finset.range n, ∑ k ∈ Finset.range N,
        (if sample.obs i ω=k then (1 : ℝ) else 0)*L k p) :=
      mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun i _ ↦ hpt _) (by positivity)
    _ = _ := by
      rw [Finset.sum_comm,Finset.mul_sum]
      apply Finset.sum_congr rfl
      intro k hk
      rw [← Finset.sum_mul]
      ring


private theorem empirical_aemeasurable {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {ν : Measure ℕ} (sample : IIDSample P ν) (f : ℕ → ℝ) (n : ℕ) :
    AEMeasurable (empiricalMean sample f n) P := by
  unfold empiricalMean
  have hf : Measurable f := Measurable.of_discrete
  exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hf.comp_aemeasurable
    (sample.law i).aemeasurable).const_smul (n : ℝ)⁻¹

/-- Uniform positive exclusion of every parameter whose mass at one
designated count differs from the truth. Unlike a pointwise path limit,
this holds simultaneously on the full parameter domain. -/
theorem excludes_mass {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {ν : Measure ℕ} [IsProbabilityMeasure ν]
    (sample : IIDSample P ν)
    (hnorm : ∀ p ∈ domain, HasSum (mass L p) 1)
    (htruth : truth ∈ domain)
    (hint : Integrable (fun k ↦ L k truth) ν)
    (hsum : HasSum (fun k ↦ mass L truth k * L k truth) (∫ k, L k truth ∂ν))
    (hfreqIntegral : ∀ k : ℕ, (∫ x : ℕ, (if x=k then (1 : ℝ) else 0) ∂ν) = mass L truth k)
    (j : ℕ) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap sample L truth)
      {p | p ∈ domain ∧ ε ≤ |mass L p j - mass L truth j|} δ := by
  let w := mass L truth
  let M := ∫ k, L k truth ∂ν
  let G := w j * (ε / (w j*(Real.sqrt (1/w j)+1)))^2
  have hw (k : ℕ) : 0 < w k := Real.exp_pos _
  have hG : 0 < G := mul_pos (hw j) (sq_pos_of_pos (div_pos hε (mul_pos (hw j) (by positivity))))
  have hsumL : HasSum (fun k ↦ w k * L k truth) M := hsum
  have hsumW := (hnorm truth htruth).tendsto_sum_nat
  have hsumLT := hsumL.tendsto_sum_nat
  obtain ⟨N,hNj,hNL,hNW⟩ := ((eventually_gt_atTop j).and
    ((hsumLT.eventually (Iio_mem_nhds (show M < M+G/4 by linarith))).and
      (hsumW.eventually (Ioi_mem_nhds (show 1-G/4 < (1 : ℝ) by linarith))))).exists
  let α := G/(8*(|M|+G+1))
  have hα : 0 < α := div_pos hG (by positivity)
  have hα1 : α ≤ 1 := by
    dsimp [α]; apply (div_le_one (by positivity)).2; linarith [abs_nonneg M]
  have hαG : α*(|M|+G+1) = G/8 := by
    dsimp [α]; field_simp
  have hpop {p : Θ} (hp : p ∈ domain) (hbad : ε ≤ |mass L p j-w j|) :
      (∑ k ∈ Finset.range N, w k*L k p) ≤ M-G/2 := by
    have h := prefix_gap hnorm hε j N hNj hp hbad
    change _ ≤ _ + (1-∑ k ∈ Finset.range N, w k)-G at h
    have hNW' : 1-G/4 < ∑ k ∈ Finset.range N, w k := hNW
    have hNL' : ∑ k ∈ Finset.range N, w k*L k truth < M+G/4 := hNL
    linarith
  obtain ⟨k₀,hk₀,hmin⟩ := (Finset.range N).exists_min_image w ⟨j,Finset.mem_range.mpr hNj⟩
  let δ := min (α*w k₀) (G/8)
  have hδ : 0 < δ := lt_min (mul_pos hα (hw _)) (by positivity)
  let E (n : ℕ) (ω : Ω) := (∑ k ∈ Finset.range N, |frequency sample k n ω-w k|) +
    |empiricalMean sample (fun k ↦ L k truth) n ω-M|
  let B (n : ℕ) : Set Ω := {ω | E n ω < δ}
  have hBm (n : ℕ) : NullMeasurableSet (B n) P := by
    apply (AEMeasurable.nullMeasurableSet_preimage (s := Iio δ) ?_ measurableSet_Iio)
    have hf (k : ℕ) : AEMeasurable (fun ω ↦ |frequency sample k n ω-w k|) P :=
      continuous_abs.measurable.comp_aemeasurable
        ((empirical_aemeasurable sample _ n).sub_const _)
    have hm : AEMeasurable (fun ω ↦ |empiricalMean sample (fun k ↦ L k truth) n ω-M|) P :=
      continuous_abs.measurable.comp_aemeasurable ((empirical_aemeasurable sample _ n).sub_const _)
    exact (Finset.aemeasurable_fun_sum _ (fun k _ ↦ hf k)).add hm
  have hB : Tendsto (fun n ↦ P (B n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure hBm
    have he : ∀ᵐ ω ∂P, ∀ k : ℕ, Tendsto (fun n ↦ frequency sample k n ω) atTop (𝓝 (w k)) := by
      apply ae_all_iff.mpr
      intro k
      have hi : Integrable (fun x : ℕ ↦ if x=k then (1 : ℝ) else 0) ν :=
        (integrable_const (1 : ℝ)).mono' Measurable.of_discrete.aestronglyMeasurable
          (ae_of_all _ fun x ↦ by split_ifs <;> norm_num)
      have h := sample.empiricalMean_tendsto_ae Measurable.of_discrete hi
      rw [hfreqIntegral k] at h
      exact h
    have hm := sample.empiricalMean_tendsto_ae Measurable.of_discrete hint
    filter_upwards [he,hm] with ω hω hm
    have hf (k : ℕ) : Tendsto (fun n ↦ |frequency sample k n ω-w k|) atTop (𝓝 0) := by
      simpa using ((hω k).sub_const (w k)).abs
    have hs : Tendsto (fun n ↦ ∑ k ∈ Finset.range N, |frequency sample k n ω-w k|) atTop (𝓝 0) := by
      simpa only [Finset.sum_const_zero] using
        (tendsto_finsetSum (Finset.range N) (fun k _ ↦ hf k))
    change Tendsto _ atTop (𝓝 M) at hm
    have hm' : Tendsto (fun n ↦ |empiricalMean sample (fun k ↦ L k truth) n ω-M|) atTop (𝓝 0) := by
      simpa using (hm.sub_const M).abs
    have hE : Tendsto (fun n ↦ E n ω) atTop (𝓝 0) := by simpa [E] using hs.add hm'
    exact hE.eventually (Iio_mem_nhds hδ)
  refine ⟨G/8, by positivity, B, hB, ?_⟩
  intro n ω hwgood p hp
  have hbad : ε ≤ |mass L p j-w j| := hp.2
  have hp' : p ∈ domain := hp.1
  have hEsmall : E n ω < δ := hwgood
  have hfreq (k : ℕ) (hk : k ∈ Finset.range N) : (1-α)*w k ≤ frequency sample k n ω := by
    have hsum := Finset.single_le_sum (f := fun k ↦ |frequency sample k n ω-w k|)
      (fun k _ ↦ abs_nonneg _) hk
    have hlt : |frequency sample k n ω-w k| < δ := by
      apply lt_of_le_of_lt hsum
      exact lt_of_le_of_lt (le_add_of_nonneg_right (abs_nonneg _)) hEsmall
    have hδk : δ ≤ α*w k := (min_le_left _ _).trans
      (mul_le_mul_of_nonneg_left (hmin k hk) hα.le)
    have hneg := (abs_lt.mp (hlt.trans_le hδk)).1
    linarith
  have htruth : M-G/8 < empiricalMean sample (fun k ↦ L k truth) n ω := by
    have hlt : |empiricalMean sample (fun k ↦ L k truth) n ω-M| < G/8 :=
      (lt_of_le_of_lt (le_add_of_nonneg_left (Finset.sum_nonneg fun _ _ ↦ abs_nonneg _)) hEsmall).trans_le
        (min_le_right _ _)
    linarith [(abs_lt.mp hlt).1]
  have hfit := empirical_prefix_le sample N n ω hnorm hp'
  have hbound : (∑ k ∈ Finset.range N, frequency sample k n ω*L k p) ≤
      (1-α)*(∑ k ∈ Finset.range N, w k*L k p) := by
    rw [Finset.mul_sum]
    apply Finset.sum_le_sum
    intro k hk
    rw [← mul_assoc]
    exact mul_le_mul_of_nonpos_right (hfreq k hk) (logDensity_nonpos hnorm hp' k)
  have hwin := mul_le_mul_of_nonneg_left (hpop hp' hbad) (sub_nonneg.mpr hα1)
  have hfactor : (1-α)*(M-G/2) ≤ M-G/4 := by
    have h := mul_le_mul_of_nonneg_left (show -M+G/2 ≤ |M|+G+1 by linarith [neg_le_abs M]) hα.le
    rw [hαG] at h
    nlinarith
  unfold meanGap
  linarith [hfit.trans (hbound.trans (hwin.trans hfactor))]

/-- Reduce global exclusion of a parameter set to finitely many observable
mass discrepancies. Recovery need only hold on that set; no compactness
of the escaping set or pointwise limiting path is required. -/
theorem excludes_of_finite_mass_recovery {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure ℕ} [IsProbabilityMeasure ν]
    (sample : IIDSample P ν)
    (hnorm : ∀ p ∈ domain, HasSum (mass L p) 1)
    (htruth : truth ∈ domain)
    (hint : Integrable (fun k ↦ L k truth) ν)
    (hsum : HasSum (fun k ↦ mass L truth k * L k truth) (∫ k, L k truth ∂ν))
    (hfreqIntegral : ∀ k : ℕ, (∫ x : ℕ, (if x=k then (1 : ℝ) else 0) ∂ν) = mass L truth k)
    (F : Finset ℕ) {ε : ℝ} (hε : 0 < ε) {S : Set Θ}
    (hcover : ∀ p ∈ S, p ∈ domain ∧ ∃ j ∈ F, ε ≤ |mass L p j - mass L truth j|) :
    ∃ δ > 0, Excludes P (meanGap sample L truth) S δ := by
  obtain ⟨δ,hδ,h⟩ := excludes_finite (P := P) F
    (fun j ↦ {p | p ∈ domain ∧ ε ≤ |mass L p j - mass L truth j|})
    (fun j _ ↦ excludes_mass sample hnorm htruth hint hsum hfreqIntegral j hε)
  refine ⟨δ,hδ,h.mono ?_ le_rfl⟩
  intro p hp
  obtain ⟨hd,j,hj,hj'⟩ := hcover p hp
  exact mem_iUnion.mpr ⟨j,mem_iUnion.mpr ⟨hj,⟨hd,hj'⟩⟩⟩

/-- On a normalized count law, integrability supplies the requisite
absolute summability, with no independent sum hypothesis. -/
theorem hasSum_integral_mass {ν : Measure ℕ} (w : ℕ → ℝ)
    (hw : ∀ k, ν.real {k} = w k) {f : ℕ → ℝ} (hf : Integrable f ν) :
    HasSum (fun k ↦ w k * f k) (∫ k, f k ∂ν) := by
  rw [← Measure.sum_smul_dirac ν] at hf
  have h := hasSum_integral_measure hf
  rw [Measure.sum_smul_dirac ν] at h
  convert h using 1
  ext k
  rw [integral_smul_measure, integral_dirac, ← hw k, measureReal_def, smul_eq_mul]

theorem frequency_integral_mass {ν : Measure ℕ} (w : ℕ → ℝ)
    (hw : ∀ k, ν.real {k} = w k) (k : ℕ) :
    (∫ x : ℕ, (if x = k then (1 : ℝ) else 0) ∂ν) = w k := by
  rw [show (fun x : ℕ ↦ if x = k then (1 : ℝ) else 0) =
    Set.indicator {k} (fun _ ↦ (1 : ℝ)) by ext x; simp [Set.indicator]]
  rw [integral_indicator (MeasurableSet.singleton k), integral_const,
    smul_eq_mul, mul_one, measureReal_def, Measure.restrict_apply_univ, ← measureReal_def, hw k]

/-- Family-facing form: normalization, finite true log moment and
finite-mass recovery imply a uniform positive separation margin. -/
theorem excludes_of_count_law {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure ℕ} [IsProbabilityMeasure ν]
    (sample : IIDSample P ν)
    (hnorm : ∀ p ∈ domain, HasSum (mass L p) 1)
    (htruth : truth ∈ domain)
    (hint : Integrable (fun k ↦ L k truth) ν)
    (hw : ∀ k, ν.real {k} = mass L truth k)
    (F : Finset ℕ) {ε : ℝ} (hε : 0 < ε) {S : Set Θ}
    (hcover : ∀ p ∈ S, p ∈ domain ∧ ∃ j ∈ F, ε ≤ |mass L p j - mass L truth j|) :
    ∃ δ > 0, Excludes P (meanGap sample L truth) S δ :=
  excludes_of_finite_mass_recovery sample hnorm htruth hint
    (hasSum_integral_mass _ hw hint) (frequency_integral_mass _ hw) F hε hcover

end Asymptotics.DiscreteCommon
end
