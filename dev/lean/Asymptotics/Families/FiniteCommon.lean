module
public import Asymptotics.Confine.Basic
import Mathlib.MeasureTheory.Integral.Bochner.SumMeasure
import Mathlib.Tactic
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.FiniteCommon
variable {X Θ : Type*} [Fintype X] [DecidableEq X] {domain : Set Θ} {L : X → Θ → ℝ} {truth : Θ}
noncomputable def mass (L : X → Θ → ℝ) (p : Θ) (k : X) : ℝ := Real.exp (L k p)

theorem mass_le_one (hnorm : ∀ p ∈ domain, (∑ k : X, mass L p k) = 1) {p : Θ}
    (hp : p ∈ domain) (k : X) : mass L p k ≤ 1 := by
  rw [← hnorm p hp]
  exact Finset.single_le_sum (fun j _ ↦ (Real.exp_pos (L j p)).le) (Finset.mem_univ k)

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

theorem finite_gap (hnorm : ∀ p ∈ domain, (∑ k : X, mass L p k) = 1) {ε : ℝ} (hε : 0 < ε) (j : X) (htruth : truth ∈ domain)
    {p : Θ} (hp : p ∈ domain) (hbad : ε ≤ |mass L p j - mass L truth j|) :
    let w := mass L truth
    let gap := w j * (ε / (w j * (Real.sqrt (1/w j)+1)))^2
    (∑ k ∈ Finset.univ, w k * L k p) ≤
      (∑ k ∈ Finset.univ, w k * L k truth) - gap := by
  let w := mass L truth
  let t := fun k ↦ mass L p k / w k
  let g := fun k ↦ w k*(Real.sqrt (t k)-1)^2
  let gap := w j * (ε / (w j * (Real.sqrt (1/w j)+1)))^2
  have hw (k : X) : 0 < w k := Real.exp_pos _
  have ht (k : X) : 0 < t k := div_pos (Real.exp_pos _) (hw k)
  have hg (k : X) : 0 ≤ g k := mul_nonneg (hw k).le (sq_nonneg _)
  have hlog (k : X) : Real.log (t k) = L k p - L k truth := by
    dsimp [t,w,mass]
    rw [Real.log_div (Real.exp_pos _).ne' (Real.exp_pos _).ne', Real.log_exp, Real.log_exp]
  have hpoint (k : X) : w k * L k p ≤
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
  have htotal : ∑ k : X, mass L p k = 1 := hnorm p hp
  have htruthsum : ∑ k : X, w k = 1 := hnorm truth htruth
  have hgsum : gap ≤ ∑ k ∈ Finset.univ, g k :=
    hgj.trans (Finset.single_le_sum (fun k _ ↦ hg k) (Finset.mem_univ j))
  have hsum := Finset.sum_le_sum (s := Finset.univ) (fun k _ ↦ hpoint k)
  simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib] at hsum
  linarith

theorem logDensity_nonpos (hnorm : ∀ p ∈ domain, (∑ k : X, mass L p k) = 1)
    {p : Θ} (hp : p ∈ domain) (k : X) : L k p ≤ 0 :=
  Real.exp_le_one_iff.mp (mass_le_one hnorm hp k)

@[expose] noncomputable def frequency {Ω : Type*} [MeasurableSpace Ω] [MeasurableSpace X] [DiscreteMeasurableSpace X] {P : Measure Ω}
    {ν : Measure X} (sample : IIDSample P ν) (k : X) (n : ℕ) (ω : Ω) : ℝ :=
  empiricalMean sample (fun x ↦ if x=k then (1 : ℝ) else 0) n ω

private theorem empirical_prefix_le {Ω : Type*} [MeasurableSpace Ω] [MeasurableSpace X] [DiscreteMeasurableSpace X] {P : Measure Ω}
    {ν : Measure X} (sample : IIDSample P ν) (n : ℕ) (ω : Ω)
    (hnorm : ∀ p ∈ domain, (∑ k : X, mass L p k) = 1) {p : Θ} (hp : p ∈ domain) :
    empiricalMean sample (fun k ↦ L k p) n ω ≤
      ∑ k ∈ Finset.univ, frequency sample k n ω * L k p := by
  have hpt (x : X) : L x p ≤
      ∑ k ∈ Finset.univ, (if x=k then (1 : ℝ) else 0) * L k p := by
    simp only [ite_mul,one_mul,zero_mul]
    rw [Finset.sum_ite_eq]
    simp
  unfold frequency empiricalMean
  simp only [smul_eq_mul]
  calc
    _ ≤ (n : ℝ)⁻¹ * (∑ i ∈ Finset.range n, ∑ k ∈ Finset.univ,
        (if sample.obs i ω=k then (1 : ℝ) else 0)*L k p) :=
      mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun i _ ↦ hpt _) (by positivity)
    _ = _ := by
      rw [Finset.sum_comm,Finset.mul_sum]
      apply Finset.sum_congr rfl
      intro k hk
      rw [← Finset.sum_mul]
      ring


private theorem empirical_aemeasurable {Ω : Type*} [MeasurableSpace Ω] [MeasurableSpace X] [DiscreteMeasurableSpace X]
    {P : Measure Ω} {ν : Measure X} (sample : IIDSample P ν) (f : X → ℝ) (n : ℕ) :
    AEMeasurable (empiricalMean sample f n) P := by
  unfold empiricalMean
  have hf : Measurable f := Measurable.of_discrete
  exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hf.comp_aemeasurable
    (sample.law i).aemeasurable).const_smul (n : ℝ)⁻¹

theorem excludes_mass {Ω : Type*} [MeasurableSpace Ω] [MeasurableSpace X] [DiscreteMeasurableSpace X] {P : Measure Ω}
    [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]
    (sample : IIDSample P ν)
    (hnorm : ∀ p ∈ domain, (∑ k : X, mass L p k) = 1)
    (htruth : truth ∈ domain)
    (hint : Integrable (fun k ↦ L k truth) ν)
    (hsum : (∑ k : X, mass L truth k * L k truth) = (∫ k, L k truth ∂ν))
    (hfreqIntegral : ∀ k : X, (∫ x : X, (if x=k then (1 : ℝ) else 0) ∂ν) = mass L truth k)
    (j : X) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap sample L truth)
      {p | p ∈ domain ∧ ε ≤ |mass L p j - mass L truth j|} δ := by
  let w := mass L truth
  let M := ∫ k, L k truth ∂ν
  let G := w j * (ε / (w j*(Real.sqrt (1/w j)+1)))^2
  have hw (k : X) : 0 < w k := Real.exp_pos _
  have hG : 0 < G := mul_pos (hw j) (sq_pos_of_pos (div_pos hε (mul_pos (hw j) (by positivity))))
  let α := G/(8*(|M|+G+1))
  have hα : 0 < α := div_pos hG (by positivity)
  have hα1 : α ≤ 1 := by
    dsimp [α]; apply (div_le_one (by positivity)).2; linarith [abs_nonneg M]
  have hαG : α*(|M|+G+1) = G/8 := by
    dsimp [α]; field_simp
  have hpop {p : Θ} (hp : p ∈ domain) (hbad : ε ≤ |mass L p j-w j|) :
      (∑ k ∈ Finset.univ, w k*L k p) ≤ M-G/2 := by
    have h := finite_gap hnorm hε j htruth hp hbad
    change _ ≤ _ - G at h
    change (∑ k : X, w k * L k truth) = M at hsum
    linarith
  obtain ⟨k₀,hk₀,hmin⟩ := (Finset.univ : Finset X).exists_min_image w ⟨j,Finset.mem_univ j⟩
  let δ := min (α*w k₀) (G/8)
  have hδ : 0 < δ := lt_min (mul_pos hα (hw _)) (by positivity)
  let E (n : ℕ) (ω : Ω) := (∑ k ∈ Finset.univ, |frequency sample k n ω-w k|) +
    |empiricalMean sample (fun k ↦ L k truth) n ω-M|
  let B (n : ℕ) : Set Ω := {ω | E n ω < δ}
  have hBm (n : ℕ) : NullMeasurableSet (B n) P := by
    apply (AEMeasurable.nullMeasurableSet_preimage (s := Iio δ) ?_ measurableSet_Iio)
    have hf (k : X) : AEMeasurable (fun ω ↦ |frequency sample k n ω-w k|) P :=
      continuous_abs.measurable.comp_aemeasurable
        ((empirical_aemeasurable sample _ n).sub_const _)
    have hm : AEMeasurable (fun ω ↦ |empiricalMean sample (fun k ↦ L k truth) n ω-M|) P :=
      continuous_abs.measurable.comp_aemeasurable ((empirical_aemeasurable sample _ n).sub_const _)
    exact (Finset.aemeasurable_fun_sum _ (fun k _ ↦ hf k)).add hm
  have hB : Tendsto (fun n ↦ P (B n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure hBm
    have he : ∀ᵐ ω ∂P, ∀ k : X, Tendsto (fun n ↦ frequency sample k n ω) atTop (𝓝 (w k)) := by
      apply ae_all_iff.mpr
      intro k
      have hi : Integrable (fun x : X ↦ if x=k then (1 : ℝ) else 0) ν :=
        (integrable_const (1 : ℝ)).mono' Measurable.of_discrete.aestronglyMeasurable
          (ae_of_all _ fun x ↦ by split_ifs <;> norm_num)
      have h := sample.empiricalMean_tendsto_ae Measurable.of_discrete hi
      rw [hfreqIntegral k] at h
      exact h
    have hm := sample.empiricalMean_tendsto_ae Measurable.of_discrete hint
    filter_upwards [he,hm] with ω hω hm
    have hf (k : X) : Tendsto (fun n ↦ |frequency sample k n ω-w k|) atTop (𝓝 0) := by
      simpa using ((hω k).sub_const (w k)).abs
    have hs : Tendsto (fun n ↦ ∑ k ∈ Finset.univ, |frequency sample k n ω-w k|) atTop (𝓝 0) := by
      simpa only [Finset.sum_const_zero] using
        (tendsto_finsetSum (Finset.univ) (fun k _ ↦ hf k))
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
  have hfreq (k : X) (hk : k ∈ Finset.univ) : (1-α)*w k ≤ frequency sample k n ω := by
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
  have hfit := empirical_prefix_le sample n ω hnorm hp'
  have hbound : (∑ k ∈ Finset.univ, frequency sample k n ω*L k p) ≤
      (1-α)*(∑ k ∈ Finset.univ, w k*L k p) := by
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


end Asymptotics.FiniteCommon
