module

public import Asymptotics.Chaining.Equicontinuity
public import Asymptotics.Families.SixthMoment
public import Asymptotics.Chaining.FourthMoment
public import Mathlib.Analysis.InnerProductSpace.PiL2
public import Mathlib.MeasureTheory.Integral.Lebesgue.Markov

set_option linter.style.header false

public section

open Set Metric MeasureTheory ProbabilityTheory Filter Topology
open scoped ENNReal NNReal

namespace Asymptotics.Chaining

section Empirical

variable {Ω X T : Type*} [MeasurableSpace Ω] [MeasurableSpace X] [MetricSpace T]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

/-- Independent centered sums have normalized second moment at most
the one-observation second moment (equality when the sample is nonempty). -/
theorem iid_normalized_secondMoment_le (sample : IIDSample P ν) {f : X → ℝ}
    (hf : Measurable f) (h2 : MemLp f 2 ν) (hm : ∫ x,f x ∂ν=0) (n : ℕ) :
    (∫ w, (normalizedScore sample f n w)^2 ∂P) ≤ ∫ x,f x^2 ∂ν := by
  let Y (i : ℕ) := f ∘ sample.obs i
  let S : Ω → ℝ := ∑ i ∈ Finset.range n,Y i
  have hY i : MemLp (Y i) 2 P := (sample.law i).memLp_comp h2
  have hS : MemLp S 2 P := memLp_finsetSum' _ (fun i _ ↦ hY i)
  have hmean (i : ℕ) : (∫ w,Y i w ∂P)=0 :=
    ((sample.law i).integral_comp h2.aestronglyMeasurable).trans hm
  have hSM : (∫ w,S w ∂P)=0 := by
    unfold S
    simp only [Finset.sum_apply]
    rw [integral_finsetSum _ (fun i _ ↦ (hY i).integrable (by norm_num))]
    simp [hmean]
  have hV : Var[S;P]=(n:ℝ)*Var[f;ν] := by
    unfold S
    rw [IndepFun.variance_sum (fun i _ ↦ hY i)]
    · have h (i : ℕ) : Var[Y i;P]=Var[f;ν] := by
        rw [← covariance_self (hY i).aemeasurable,← covariance_self hf.aemeasurable]
        exact (sample.law i).covariance_fun_comp hf.aemeasurable hf.aemeasurable
      simp [h]
    · intro i _ j _ hij
      exact (sample.independent.indepFun hij).comp hf hf
  have hS2 := variance_of_integral_eq_zero hS.aemeasurable hSM
  have hf2 := variance_of_integral_eq_zero hf.aemeasurable hm
  rw [hS2,hf2] at hV
  by_cases hn : n=0
  · subst n
    simp [normalizedScore,integral_nonneg (fun x ↦ sq_nonneg (f x))]
  have hN : (n:ℝ)≠0 := by exact_mod_cast hn
  simp only [normalizedScore,smul_eq_mul]
  have he (w : Ω) : (∑ i ∈ Finset.range n, f (sample.obs i w)) = S w := by simp [S,Y,Finset.sum_apply]
  simp_rw [he]
  rw [show (fun w ↦ ((Real.sqrt (n:ℝ))⁻¹*S w)^2) =
    fun w ↦ ((Real.sqrt (n:ℝ))⁻¹)^2*S w^2 by funext w; ring,
    integral_const_mul,inv_pow,Real.sq_sqrt (Nat.cast_nonneg _),hV,← mul_assoc,
    inv_mul_cancel₀ hN,one_mul]

/-- L2 Lipschitz increments imply the Kolmogorov moment condition uniformly
over all sample sizes. Centering reduces the second moment. -/
theorem empiricalProcess_kolmogorov_two (sample : IIDSample P ν) (f : T → X → ℝ)
    (hf : ∀ t, Measurable (f t)) (h2 : ∀ t, MemLp (f t) 2 ν) (L : ℝ≥0)
    (hLip : ∀ s t, (∫ x, (f s x - f t x)^2 ∂ν) ≤ (L : ℝ)^2 * dist s t ^ 2)
    (n : ℕ) : IsAEKolmogorovProcess (empiricalProcess sample f n) P 2 2 (1 * L^2) := by
  let G := empiricalProcess sample f n
  have hm (t : T) : AEMeasurable (G t) P := by
    have h : Measurable (fun x ↦ f t x - ∫ y, f t y ∂ν) := (hf t).sub_const _
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ h.comp_aemeasurable
      (sample.law i).aemeasurable).const_smul (Real.sqrt (n : ℝ))⁻¹
  let Y (t : T) := (hm t).mk (G t)
  have hY (t : T) : G t =ᵐ[P] Y t := (hm t).ae_eq_mk
  refine ⟨Y, IsKolmogorovProcess.mk_of_secondCountableTopology
    (fun t ↦ (hm t).measurable_mk) ?_ (by norm_num) (by norm_num), hY⟩
  intro s t
  let u (x : X) := f s x - f t x
  let v (x : X) := u x - ∫ y, u y ∂ν
  have hu : MemLp u 2 ν := (h2 s).sub (h2 t)
  have hv : MemLp v 2 ν := hu.sub (memLp_const _)
  have hvm : Measurable v := ((hf s).sub (hf t)).sub_const _
  have hzero : ∫ x, v x ∂ν = 0 := by
    rw [show v = (fun x ↦ u x - ∫ y, u y ∂ν) from rfl,
      integral_sub (hu.integrable (by norm_num)) (integrable_const _), integral_const]
    simp
  have heq (w : Ω) : G s w - G t w = normalizedScore sample v n w := by
    have hi := integral_sub ((h2 s).integrable (by norm_num)) ((h2 t).integrable (by norm_num))
    simp only [G, empiricalProcess, normalizedScore, smul_eq_mul, ← mul_sub, ← Finset.sum_sub_distrib]
    congr 1
    apply Finset.sum_congr rfl
    intro i _
    dsimp [v, u]
    rw [hi]
    ring
  have hnorm : MemLp (normalizedScore sample v n) 2 P := by
    have hsum := (memLp_finsetSum (Finset.range n) (fun i _ ↦ (show MemLp v 2 (P.map (sample.obs i)) by rw [(sample.law i).map_eq]; exact hv).comp_of_map
      (sample.law i).aemeasurable)).const_smul (Real.sqrt (n : ℝ))⁻¹
    exact hsum
  have hi := hnorm.integrable_sq
  have hlin : (∫⁻ w, edist (G s w) (G t w) ^ (2 : ℝ) ∂P) =
      ENNReal.ofReal (∫ w, (normalizedScore sample v n w)^2 ∂P) := by
    rw [ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ fun w ↦ by positivity)]
    apply lintegral_congr
    intro w
    rw [edist_dist, dist_eq_norm, heq, ENNReal.rpow_ofNat,
      ← ENNReal.ofReal_pow (norm_nonneg _), Real.norm_eq_abs, ← abs_pow]
    norm_num [abs_of_nonneg (show 0 ≤ normalizedScore sample v n w ^ 2 by positivity)]
  calc
    _ = ∫⁻ w, edist (G s w) (G t w) ^ (2 : ℝ) ∂P := by
      apply lintegral_congr_ae
      filter_upwards [hY s, hY t] with w hs ht
      rw [hs, ht]
    _ = _ := hlin
    _ ≤ ENNReal.ofReal (1 * (L : ℝ)^2 * dist s t ^ 2) := by
      apply ENNReal.ofReal_le_ofReal
      have h₁ := iid_normalized_secondMoment_le sample hvm hv hzero n
      have h₂ : (∫ x, v x ^ 2 ∂ν) ≤ ∫ x,u x^2 ∂ν := by
        rw [← variance_of_integral_eq_zero hv.aemeasurable hzero]
        change Var[fun x ↦ u x - ∫ y, u y ∂ν;ν] ≤ _
        rw [variance_sub_const hu.aestronglyMeasurable]
        exact variance_le_expectation_sq hu.aestronglyMeasurable
      exact (h₁.trans (h₂.trans (hLip s t))).trans_eq (by ring)
    _ = _ := by
      rw [edist_dist, ENNReal.rpow_ofNat, ← ENNReal.ofReal_pow dist_nonneg,
        ENNReal.ofReal_mul (by positivity : 0 ≤ 1 * (L : ℝ)^2)]
      congr 1
      simp [ENNReal.ofReal_pow]

omit [IsProbabilityMeasure P] in
/-- L2 Lipschitz continuity implies continuity of the mean, and hence
continuity of the empirical paths when each observation path is continuous. -/
theorem empiricalProcess_continuous_two (sample : IIDSample P ν) (f : T → X → ℝ)
    (h2 : ∀ t, MemLp (f t) 2 ν) (L : ℝ≥0)
    (hLip : ∀ s t, (∫ x, (f s x - f t x)^2 ∂ν) ≤ (L : ℝ)^2 * dist s t ^ 2)
    (hpath : ∀ x, Continuous (fun t ↦ f t x)) (n : ℕ) (w : Ω) :
    Continuous (fun t ↦ empiricalProcess sample f n t w) := by
  have hm : LipschitzWith L (fun t ↦ ∫ x, f t x ∂ν) := by
    apply lipschitzWith_iff_dist_le_mul.mpr
    intro s t
    let u (x : X) := f s x - f t x
    have hu : MemLp u 2 ν := (h2 s).sub (h2 t)
    have hj : (∫ x, u x ∂ν)^2 ≤ ∫ x, u x ^ 2 ∂ν :=
      (show ConvexOn ℝ Set.univ (fun x : ℝ ↦ x ^ 2) from
        (show Even (2 : ℕ) by decide).convexOn_pow).map_integral_le
        (continuous_pow 2).continuousOn isClosed_univ (by simp)
        (hu.integrable (by norm_num)) (hu.integrable_sq)
    rw [dist_eq_norm, Real.norm_eq_abs, ← integral_sub
      ((h2 s).integrable (by norm_num)) ((h2 t).integrable (by norm_num))]
    apply (pow_le_pow_iff_left₀ (abs_nonneg _) (by positivity) (by decide : (2 : ℕ) ≠ 0)).mp
    rw [mul_pow, ← abs_pow, abs_of_nonneg (by positivity)]
    exact hj.trans (hLip s t)
  unfold empiricalProcess normalizedScore
  simp only [smul_eq_mul]
  apply Continuous.mul continuous_const
  exact continuous_finsetSum _ (fun i _ ↦ (hpath (sample.obs i w)).sub hm.continuous)

end Empirical

section ContinuousPaths

variable {Ω T : Type*} [MeasurableSpace Ω] [MetricSpace T]
    {P : Measure Ω}


/-- Countable chaining supplies a measurable Hölder envelope for the
actual continuous paths. The envelope is finite almost everywhere whenever
the chaining constant is finite. -/
theorem continuous_process_holder_two [TopologicalSpace.SeparableSpace T]
    {c : ℝ≥0∞} {d : ℝ} {β M : ℝ≥0}
    (hcov : HasCoveringExponent (Set.univ : Set T) c d)
    (hd : 0 < d) (hd2 : d < 2) (hβ : 0 < β)
    {G : T → Ω → ℝ} (hG : IsAEKolmogorovProcess G P 2 2 M)
    (hcont : ∀ w, Continuous (fun t ↦ G t w)) :
    ∃ H : Ω → ℝ≥0∞, AEMeasurable H P ∧
      (∫⁻ w, H w ∂P) ≤ M * constL c d 2 2 β ∧
      ∀ w, H w ≠ ∞ → ∀ s t : T,
        edist (G s w) (G t w) ^ (2 : ℝ) ≤ H w * edist s t ^ ((β : ℝ)*2) := by
  obtain ⟨D, hD, hdense⟩ := TopologicalSpace.exists_countable_dense T
  let : Countable D := hD
  let H (w : Ω) := ⨆ (s : D) (t : D),
    edist (G s w) (G t w) ^ (2 : ℝ) / edist s t ^ ((β : ℝ)*2)
  have hH : AEMeasurable H P := by
    apply AEMeasurable.iSup
    intro s
    apply AEMeasurable.iSup
    intro t
    exact (hG.aemeasurable_edist.pow_const _).div_const _
  have hb := countable_kolmogorov_chentsov hcov hG hd hd2 hβ D (Set.subset_univ _)
  have hβ2 : 0 < (β : ℝ) * 2 := by positivity
  have hpair (w : Ω) (hfin : H w ≠ ∞) (s t : T) :
      edist (G s w) (G t w) ^ (2 : ℝ) ≤ H w * edist s t ^ ((β : ℝ)*2) := by
    let B : Set (T × T) := {z | edist (G z.1 w) (G z.2 w) ^ (2 : ℝ) ≤
      H w * edist z.1 z.2 ^ ((β : ℝ)*2)}
    have hclosed : IsClosed B := isClosed_le
      (ENNReal.continuous_rpow_const.comp
        (continuous_edist.comp ((hcont w).comp continuous_fst |>.prodMk ((hcont w).comp continuous_snd))))
      ((ENNReal.continuous_const_mul hfin).comp (ENNReal.continuous_rpow_const.comp continuous_edist))
    have hsub : D ×ˢ D ⊆ B := by
      intro z hz
      obtain ⟨hz₁, hz₂⟩ := hz
      let s' : D := ⟨z.1, hz₁⟩
      let t' : D := ⟨z.2, hz₂⟩
      by_cases he : z.1 = z.2
      · simp [B, he]
      have hn : edist z.1 z.2 ^ ((β : ℝ)*2) ≠ 0 := by
        simp [ENNReal.rpow_eq_zero_iff, he, hβ2]
      have ht : edist z.1 z.2 ^ ((β : ℝ)*2) ≠ ∞ := by finiteness
      exact (ENNReal.div_le_iff hn ht).mp
        (le_iSup_of_le s' (le_iSup_of_le t' le_rfl))
    have hcl := hclosed.closure_subset_iff.mpr hsub
    rw [(hdense.prod hdense).closure_eq] at hcl
    exact hcl (Set.mem_univ (s,t))
  exact ⟨H, hH, hb, hpair⟩

/-- Extend the countable chaining bound to all pairs using continuity of
the actual paths. This avoids silently replacing an empirical process by
a modification on an uncountable class. -/
theorem continuous_process_modulus_bound_two [TopologicalSpace.SeparableSpace T]
    {c : ℝ≥0∞} {d : ℝ} {β M : ℝ≥0}
    (hcov : HasCoveringExponent (Set.univ : Set T) c d)
    (hd : 0 < d) (hd2 : d < 2) (hβ : 0 < β)
    {G : T → Ω → ℝ} (hG : IsAEKolmogorovProcess G P 2 2 M)
    (hcont : ∀ w, Continuous (fun t ↦ G t w)) (δ : ℝ≥0) :
    (∫⁻ w, ⨆ (s : T) (t : {t : T // edist s t ≤ δ}),
      edist (G s w) (G t w) ^ (2 : ℝ) ∂P) ≤
      (δ : ℝ≥0∞) ^ ((β : ℝ)*2) * (M * constL c d 2 2 β) := by
  obtain ⟨H, hH, hb, hpair⟩ := continuous_process_holder_two hcov hd hd2 hβ hG hcont
  have hβ2 : 0 < (β : ℝ) * 2 := by positivity
  by_cases hδ : δ = 0
  · subst δ
    simp only [ENNReal.coe_zero, ENNReal.zero_rpow_of_pos hβ2, zero_mul, nonpos_iff_eq_zero]
    apply lintegral_eq_zero_of_ae_eq_zero
    filter_upwards with w
    apply le_antisymm _ bot_le
    refine iSup_le fun s ↦ iSup_le fun t ↦ ?_
    have he : s = (t : T) := edist_eq_zero.mp (le_zero_iff.mp (by simpa using t.property))
    simp [he]
  calc
    _ ≤ ∫⁻ w, (δ : ℝ≥0∞) ^ ((β : ℝ)*2) * H w ∂P := by
      apply lintegral_mono
      intro w
      refine iSup_le fun s ↦ iSup_le fun t ↦ ?_
      change _ ≤ (δ : ℝ≥0∞) ^ ((β : ℝ)*2) * H w
      by_cases hfin : H w = ∞
      · rw [hfin, ENNReal.mul_top (by simp [ENNReal.rpow_eq_zero_iff, hδ, hβ2])]
        exact le_top
      · rw [mul_comm]
        exact (hpair w hfin s t).trans
          (mul_le_mul' le_rfl (ENNReal.rpow_le_rpow t.property hβ2.le))
    _ = _ * ∫⁻ w, H w ∂P := lintegral_const_mul'' _ hH
    _ ≤ _ := mul_le_mul' le_rfl hb

end ContinuousPaths

end Asymptotics.Chaining
end
