module

public import Asymptotics.Vendor.KolmogorovChentsov
public import Asymptotics.Chaining.FourthMoment
public import Mathlib.Analysis.InnerProductSpace.PiL2
public import Mathlib.MeasureTheory.Integral.Lebesgue.Markov

set_option linter.style.header false

public section

open Set Metric MeasureTheory ProbabilityTheory Filter Topology
open scoped ENNReal NNReal

namespace Asymptotics.Chaining

/-- A compact set in a positive-dimensional Euclidean space admits a finite
covering exponent constant with exponent equal to the ambient dimension. -/
theorem compact_coveringExponent {d : ℕ} (hd : 0 < d)
    {K : Set (EuclideanSpace ℝ (Fin d))} (hK : IsCompact K) :
    ∃ c : ℝ≥0∞, c < ∞ ∧ HasCoveringExponent K c d := by
  let E := EuclideanSpace ℝ (Fin d)
  obtain ⟨R, hR⟩ := hK.isBounded.subset_closedBall (0 : E)
  let r : ℝ≥0 := ⟨max 1 R, by positivity⟩
  have hr : r ≠ 0 := by
    intro h
    have hn : (1 : ℝ) ≤ r := le_max_left _ _
    rw [h] at hn
    norm_num at hn
  have hsub : K ⊆ closedEBall (0 : E) r := by
    rw [closedEBall_coe]
    exact hR.trans (closedBall_subset_closedBall (le_max_right _ _))
  have hdiam : ediam (closedEBall (0 : E) r) ≤ 2 * (r : ℝ≥0∞) := ediam_closedEBall_le
  have hball : HasCoveringExponent (closedEBall (0 : E) r) ((4 * (r : ℝ≥0∞)) ^ d) d := by
    constructor
    · exact hdiam.trans_lt (by finiteness)
    intro ε hε
    have hε' : (ε : ℝ≥0∞) ≤ 2 * (r : ℝ≥0∞) := hε.trans hdiam
    have h := coveringNumber_closedEBall_le ε (0 : E) r
    have hdim : Module.finrank ℝ E = d := by simp [E]
    rw [hdim] at h
    refine h.trans ?_
    rw [ENNReal.rpow_natCast, ← mul_pow]
    gcongr
    rw [div_eq_mul_inv, show 4 * (r : ℝ≥0∞) = 2 * r + 2 * r by ring, add_mul]
    gcongr
    rw [← div_eq_mul_inv, ENNReal.le_div_iff_mul_le (Or.inr (by simp [hr])) (Or.inl (by simp)), one_mul]
    exact hε'
  exact ⟨2 ^ (d : ℝ) * (4 * (r : ℝ≥0∞)) ^ d, by finiteness,
    hball.subset hsub (by positivity)⟩

/-- A scalar process with fourth-moment increments controlled by distance
to the fourth power has a uniform expected Hölder-ratio bound on every
countable subset of a compact Euclidean parameter set of dimension < 4. -/
theorem compact_fourth_chaining {d : ℕ} (hd : 0 < d) (hd4 : d < 4)
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {K : Set (EuclideanSpace ℝ (Fin d))} (hK : IsCompact K)
    {M : ℝ≥0} {β : ℝ≥0} (hβ : 0 < β) (hβ' : (β : ℝ) < (4 - d) / 4) :
    ∃ C : ℝ≥0∞, C < ∞ ∧
      ∀ (X : EuclideanSpace ℝ (Fin d) → Ω → ℝ),
        IsAEKolmogorovProcess X P 4 4 M →
        ∀ (D : Set (EuclideanSpace ℝ (Fin d))) [Countable D], D ⊆ K →
          (∫⁻ w, ⨆ (s : D) (t : D),
            edist (X s w) (X t w) ^ (4 : ℝ) / edist s t ^ ((β : ℝ) * 4) ∂P) ≤ C := by
  obtain ⟨c, hc, hcov⟩ := compact_coveringExponent hd hK
  have hd' : (0 : ℝ) < d := by exact_mod_cast hd
  have hd4' : (d : ℝ) < 4 := by exact_mod_cast hd4
  refine ⟨M * constL c d 4 4 β, ENNReal.mul_lt_top (by simp)
    (constL_lt_top hc.ne hd' (by norm_num) hd4' hβ'), ?_⟩
  intro X hX D _ hD
  exact countable_kolmogorov_chentsov hcov hX hd' hd4' hβ D hD

/-- The same covering property for the compact subtype itself. -/
theorem compact_subtype_coveringExponent {d : ℕ} (hd : 0 < d)
    {K : Set (EuclideanSpace ℝ (Fin d))} (hK : IsCompact K) :
    ∃ c : ℝ≥0∞, c < ∞ ∧ HasCoveringExponent (Set.univ : Set K) c d := by
  obtain ⟨c, hc, hcov⟩ := compact_coveringExponent hd hK
  have hIso : Isometry ((↑) : K → EuclideanSpace ℝ (Fin d)) := isometry_subtype_coe
  have hi : ((↑) : K → EuclideanSpace ℝ (Fin d)) '' Set.univ = K := by simp
  refine ⟨c, hc, ⟨?_, ?_⟩⟩
  · rw [← hIso.ediam_image, hi]
    exact hcov.ediam_lt_top
  · intro ε he
    rw [← hIso.coveringNumber_image, hi]
    exact hcov.coveringNumber_le ε (by rwa [← hIso.ediam_image, hi] at he)

/-- Kolmogorov–Chentsov on a compact Euclidean subtype, with arbitrary
admissible moment and Hölder exponents. The constant is uniform over
processes with the same increment constant and over countable subsets. -/
theorem compact_kolmogorov_chentsov {d : ℕ} (hd : 0 < d)
    {Ω Y : Type*} [MeasurableSpace Ω] [PseudoEMetricSpace Y]
    [MeasurableSpace Y] [BorelSpace Y] {P : Measure Ω}
    {K : Set (EuclideanSpace ℝ (Fin d))} (hK : IsCompact K)
    {p q : ℝ} (hp : 0 < p) (hq : (d : ℝ) < q)
    {M β : ℝ≥0} (hβ : 0 < β) (hβ' : (β : ℝ) < (q-d)/p) :
    ∃ C : ℝ≥0∞, C < ∞ ∧
      ∀ G : K → Ω → Y, IsAEKolmogorovProcess G P p q M →
      ∀ (D : Set K) [Countable D],
        (∫⁻ w, ⨆ (s : D) (t : D), edist (G s w) (G t w) ^ p /
          edist s t ^ ((β : ℝ)*p) ∂P) ≤ C := by
  obtain ⟨c, hc, hcov⟩ := compact_subtype_coveringExponent hd hK
  have hd' : (0 : ℝ) < d := by exact_mod_cast hd
  refine ⟨M * constL c d p q β,
    ENNReal.mul_lt_top (by simp) (constL_lt_top hc.ne hd' hp hq hβ'), ?_⟩
  intro G hG D _
  exact countable_kolmogorov_chentsov hcov hG hd' hq hβ D (Set.subset_univ _)


section Empirical

variable {Ω X T : Type*} [MeasurableSpace Ω] [MeasurableSpace X] [MetricSpace T]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

/-- Root-n normalized centered empirical process. -/
@[expose] noncomputable def empiricalProcess (sample : IIDSample P ν) (f : T → X → ℝ)
    (n : ℕ) (t : T) (w : Ω) : ℝ :=
  normalizedScore sample (fun x ↦ f t x - ∫ y, f t y ∂ν) n w

/-- L4 Lipschitz increments imply the Kolmogorov moment condition uniformly
over all sample sizes. The constant 48 is the product of the fourth-moment
sum bound and the centering bound. -/
theorem empiricalProcess_kolmogorov (sample : IIDSample P ν) (f : T → X → ℝ)
    (hf : ∀ t, Measurable (f t)) (h4 : ∀ t, MemLp (f t) 4 ν) (L : ℝ≥0)
    (hLip : ∀ s t, (∫ x, (f s x - f t x)^4 ∂ν) ≤ (L : ℝ)^4 * dist s t ^ 4)
    (n : ℕ) : IsAEKolmogorovProcess (empiricalProcess sample f n) P 4 4 (48 * L^4) := by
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
  have hu : MemLp u 4 ν := (h4 s).sub (h4 t)
  have hv : MemLp v 4 ν := hu.sub (memLp_const _)
  have hvm : Measurable v := ((hf s).sub (hf t)).sub_const _
  have hzero : ∫ x, v x ∂ν = 0 := by
    rw [show v = (fun x ↦ u x - ∫ y, u y ∂ν) from rfl,
      integral_sub (hu.integrable (by norm_num)) (integrable_const _), integral_const]
    simp
  have heq (w : Ω) : G s w - G t w = normalizedScore sample v n w := by
    have hi := integral_sub ((h4 s).integrable (by norm_num)) ((h4 t).integrable (by norm_num))
    simp only [G, empiricalProcess, normalizedScore, smul_eq_mul, ← mul_sub, ← Finset.sum_sub_distrib]
    congr 1
    apply Finset.sum_congr rfl
    intro i _
    dsimp [v, u]
    rw [hi]
    ring
  have hnorm : MemLp (normalizedScore sample v n) 4 P := by
    have hsum := (memLp_finsetSum (Finset.range n) (fun i _ ↦ (show MemLp v 4 (P.map (sample.obs i)) by rw [(sample.law i).map_eq]; exact hv).comp_of_map
      (sample.law i).aemeasurable)).const_smul (Real.sqrt (n : ℝ))⁻¹
    exact hsum
  have hi := integrable_pow_of_four hnorm 4 (by decide)
  have hlin : (∫⁻ w, edist (G s w) (G t w) ^ (4 : ℝ) ∂P) =
      ENNReal.ofReal (∫ w, (normalizedScore sample v n w)^4 ∂P) := by
    rw [ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ fun w ↦ by positivity)]
    apply lintegral_congr
    intro w
    rw [edist_dist, dist_eq_norm, heq, ENNReal.rpow_ofNat,
      ← ENNReal.ofReal_pow (norm_nonneg _), Real.norm_eq_abs, ← abs_pow]
    norm_num [abs_of_nonneg (show 0 ≤ normalizedScore sample v n w ^ 4 by positivity)]
  calc
    _ = ∫⁻ w, edist (G s w) (G t w) ^ (4 : ℝ) ∂P := by
      apply lintegral_congr_ae
      filter_upwards [hY s, hY t] with w hs ht
      rw [hs, ht]
    _ = _ := hlin
    _ ≤ ENNReal.ofReal (48 * (L : ℝ)^4 * dist s t ^ 4) := by
      apply ENNReal.ofReal_le_ofReal
      have h₁ := iid_normalized_fourthMoment_le sample hvm hv hzero n
      have h₂ := centered_fourthMoment_le hu
      have h₃ := hLip s t
      change (∫ w, (normalizedScore sample v n w)^4 ∂P) ≤ _
      change (∫ x, v x ^ 4 ∂ν) ≤ _ at h₂
      linarith
    _ = _ := by
      rw [edist_dist, ENNReal.rpow_ofNat, ← ENNReal.ofReal_pow dist_nonneg,
        ENNReal.ofReal_mul (by positivity : 0 ≤ 48 * (L : ℝ)^4)]
      congr 1
      simp [ENNReal.ofReal_mul, ENNReal.ofReal_pow]

omit [IsProbabilityMeasure P] in
/-- L4 Lipschitz continuity implies continuity of the mean, and hence
continuity of the empirical paths when each observation path is continuous. -/
theorem empiricalProcess_continuous (sample : IIDSample P ν) (f : T → X → ℝ)
    (h4 : ∀ t, MemLp (f t) 4 ν) (L : ℝ≥0)
    (hLip : ∀ s t, (∫ x, (f s x - f t x)^4 ∂ν) ≤ (L : ℝ)^4 * dist s t ^ 4)
    (hpath : ∀ x, Continuous (fun t ↦ f t x)) (n : ℕ) (w : Ω) :
    Continuous (fun t ↦ empiricalProcess sample f n t w) := by
  have hm : LipschitzWith L (fun t ↦ ∫ x, f t x ∂ν) := by
    apply lipschitzWith_iff_dist_le_mul.mpr
    intro s t
    let u (x : X) := f s x - f t x
    have hu : MemLp u 4 ν := (h4 s).sub (h4 t)
    have hj : (∫ x, u x ∂ν)^4 ≤ ∫ x, u x ^ 4 ∂ν :=
      (show ConvexOn ℝ Set.univ (fun x : ℝ ↦ x ^ 4) from
        (show Even (4 : ℕ) by decide).convexOn_pow).map_integral_le
        (continuous_pow 4).continuousOn isClosed_univ (by simp)
        (hu.integrable (by norm_num)) (integrable_pow_of_four hu 4 (by decide))
    rw [dist_eq_norm, Real.norm_eq_abs, ← integral_sub
      ((h4 s).integrable (by norm_num)) ((h4 t).integrable (by norm_num))]
    apply (pow_le_pow_iff_left₀ (abs_nonneg _) (by positivity) (by decide : (4 : ℕ) ≠ 0)).mp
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


/-- The modulus over all pairs is a measurable random variable (up to
completion). Use a countable dense set in the *constrained pair space*,
rather than assuming that dense grid pairs preserve the distance cutoff. -/
theorem continuous_process_modulus_aemeasurable [SecondCountableTopology T]
    {p q : ℝ} {M : ℝ≥0} {G : T → Ω → ℝ}
    (hG : IsAEKolmogorovProcess G P p q M)
    (hcont : ∀ w, Continuous (fun t ↦ G t w)) (δ : ℝ≥0) (a : ℝ) :
    AEMeasurable (fun w ↦ ⨆ (s : T) (t : {t : T // edist s t ≤ δ}),
      edist (G s w) (G t w) ^ a) P := by
  let B := {z : T × T | edist z.1 z.2 ≤ δ}
  let f (w : Ω) (z : B) := edist (G z.val.1 w) (G z.val.2 w) ^ a
  have hf (w : Ω) : Continuous (f w) :=
    ENNReal.continuous_rpow_const.comp (continuous_edist.comp
      (((hcont w).comp (continuous_fst.comp continuous_subtype_val)).prodMk
        ((hcont w).comp (continuous_snd.comp continuous_subtype_val))))
  obtain ⟨D, hD, hdense⟩ := TopologicalSpace.exists_countable_dense B
  let : Countable D := hD
  let H (w : Ω) := ⨆ z : D, f w z
  have hH : AEMeasurable H P := AEMeasurable.iSup fun z ↦ hG.aemeasurable_edist.pow_const _
  have hbound (w : Ω) (z : B) : f w z ≤ H w := by
    let C : Set B := {v | f w v ≤ H w}
    have hc : IsClosed C := isClosed_le (hf w) continuous_const
    have hd : D ⊆ C := fun v hv ↦ le_iSup (fun z : D ↦ f w z) ⟨v,hv⟩
    have hcl := hc.closure_subset_iff.mpr hd
    rw [hdense.closure_eq] at hcl
    exact hcl (mem_univ z)
  have he (w : Ω) :
      (⨆ (s : T) (t : {t : T // edist s t ≤ δ}), edist (G s w) (G t w) ^ a) = H w := by
    apply le_antisymm
    · refine iSup_le fun s ↦ iSup_le fun t ↦ ?_
      exact hbound w ⟨(s,t),t.property⟩
    · refine iSup_le fun z ↦ ?_
      exact le_iSup_of_le z.val.val.1 (le_iSup_of_le ⟨z.val.val.2,z.val.property⟩ le_rfl)
  exact hH.congr (ae_of_all _ fun w ↦ (he w).symm)

/-- Countable chaining supplies a measurable Hölder envelope for the
actual continuous paths. The envelope is finite almost everywhere whenever
the chaining constant is finite. -/
theorem continuous_process_holder [TopologicalSpace.SeparableSpace T]
    {c : ℝ≥0∞} {d : ℝ} {β M : ℝ≥0}
    (hcov : HasCoveringExponent (Set.univ : Set T) c d)
    (hd : 0 < d) (hd4 : d < 4) (hβ : 0 < β)
    {G : T → Ω → ℝ} (hG : IsAEKolmogorovProcess G P 4 4 M)
    (hcont : ∀ w, Continuous (fun t ↦ G t w)) :
    ∃ H : Ω → ℝ≥0∞, AEMeasurable H P ∧
      (∫⁻ w, H w ∂P) ≤ M * constL c d 4 4 β ∧
      ∀ w, H w ≠ ∞ → ∀ s t : T,
        edist (G s w) (G t w) ^ (4 : ℝ) ≤ H w * edist s t ^ ((β : ℝ)*4) := by
  obtain ⟨D, hD, hdense⟩ := TopologicalSpace.exists_countable_dense T
  let : Countable D := hD
  let H (w : Ω) := ⨆ (s : D) (t : D),
    edist (G s w) (G t w) ^ (4 : ℝ) / edist s t ^ ((β : ℝ)*4)
  have hH : AEMeasurable H P := by
    apply AEMeasurable.iSup
    intro s
    apply AEMeasurable.iSup
    intro t
    exact (hG.aemeasurable_edist.pow_const _).div_const _
  have hb := countable_kolmogorov_chentsov hcov hG hd hd4 hβ D (Set.subset_univ _)
  have hβ4 : 0 < (β : ℝ) * 4 := by positivity
  have hpair (w : Ω) (hfin : H w ≠ ∞) (s t : T) :
      edist (G s w) (G t w) ^ (4 : ℝ) ≤ H w * edist s t ^ ((β : ℝ)*4) := by
    let B : Set (T × T) := {z | edist (G z.1 w) (G z.2 w) ^ (4 : ℝ) ≤
      H w * edist z.1 z.2 ^ ((β : ℝ)*4)}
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
      have hn : edist z.1 z.2 ^ ((β : ℝ)*4) ≠ 0 := by
        simp [ENNReal.rpow_eq_zero_iff, he, hβ4]
      have ht : edist z.1 z.2 ^ ((β : ℝ)*4) ≠ ∞ := by finiteness
      exact (ENNReal.div_le_iff hn ht).mp
        (le_iSup_of_le s' (le_iSup_of_le t' le_rfl))
    have hcl := hclosed.closure_subset_iff.mpr hsub
    rw [(hdense.prod hdense).closure_eq] at hcl
    exact hcl (Set.mem_univ (s,t))
  exact ⟨H, hH, hb, hpair⟩

/-- Extend the countable chaining bound to all pairs using continuity of
the actual paths. This avoids silently replacing an empirical process by
a modification on an uncountable class. -/
theorem continuous_process_modulus_bound [TopologicalSpace.SeparableSpace T]
    {c : ℝ≥0∞} {d : ℝ} {β M : ℝ≥0}
    (hcov : HasCoveringExponent (Set.univ : Set T) c d)
    (hd : 0 < d) (hd4 : d < 4) (hβ : 0 < β)
    {G : T → Ω → ℝ} (hG : IsAEKolmogorovProcess G P 4 4 M)
    (hcont : ∀ w, Continuous (fun t ↦ G t w)) (δ : ℝ≥0) :
    (∫⁻ w, ⨆ (s : T) (t : {t : T // edist s t ≤ δ}),
      edist (G s w) (G t w) ^ (4 : ℝ) ∂P) ≤
      (δ : ℝ≥0∞) ^ ((β : ℝ)*4) * (M * constL c d 4 4 β) := by
  obtain ⟨H, hH, hb, hpair⟩ := continuous_process_holder hcov hd hd4 hβ hG hcont
  have hβ4 : 0 < (β : ℝ) * 4 := by positivity
  by_cases hδ : δ = 0
  · subst δ
    simp only [ENNReal.coe_zero, ENNReal.zero_rpow_of_pos hβ4, zero_mul, nonpos_iff_eq_zero]
    apply lintegral_eq_zero_of_ae_eq_zero
    filter_upwards with w
    apply le_antisymm _ bot_le
    refine iSup_le fun s ↦ iSup_le fun t ↦ ?_
    have he : s = (t : T) := edist_eq_zero.mp (le_zero_iff.mp (by simpa using t.property))
    simp [he]
  calc
    _ ≤ ∫⁻ w, (δ : ℝ≥0∞) ^ ((β : ℝ)*4) * H w ∂P := by
      apply lintegral_mono
      intro w
      refine iSup_le fun s ↦ iSup_le fun t ↦ ?_
      change _ ≤ (δ : ℝ≥0∞) ^ ((β : ℝ)*4) * H w
      by_cases hfin : H w = ∞
      · rw [hfin, ENNReal.mul_top (by simp [ENNReal.rpow_eq_zero_iff, hδ, hβ4])]
        exact le_top
      · rw [mul_comm]
        exact (hpair w hfin s t).trans
          (mul_le_mul' le_rfl (ENNReal.rpow_le_rpow t.property hβ4.le))
    _ = _ * ∫⁻ w, H w ∂P := lintegral_const_mul'' _ hH
    _ ≤ _ := mul_le_mul' le_rfl hb

end ContinuousPaths

/-- Uniform fourth-moment modulus of continuity for the empirical process
on a compact Euclidean parameter set. Path continuity (or a separable
version) is necessary to control the supremum over every index. -/
theorem empiricalProcess_compact_modulus {Ω X : Type*} [MeasurableSpace Ω]
    [MeasurableSpace X] {P : Measure Ω} [IsProbabilityMeasure P]
    {ν : Measure X} [IsProbabilityMeasure ν]
    {d : ℕ} (hd : 0 < d) (hd4 : d < 4)
    {K : Set (EuclideanSpace ℝ (Fin d))} (hK : IsCompact K)
    (sample : IIDSample P ν) (f : K → X → ℝ)
    (hf : ∀ t, Measurable (f t)) (h4 : ∀ t, MemLp (f t) 4 ν)
    (L : ℝ≥0)
    (hLip : ∀ s t, (∫ x, (f s x - f t x)^4 ∂ν) ≤ (L : ℝ)^4 * dist s t ^ 4)
    (hcont : ∀ n w, Continuous (fun t ↦ empiricalProcess sample f n t w))
    {β : ℝ≥0} (hβ : 0 < β) (hβ' : (β : ℝ) < (4 - d) / 4) :
    ∃ C : ℝ≥0∞, C < ∞ ∧ ∀ n (δ : ℝ≥0),
      (∫⁻ w, ⨆ (s : K) (t : {t : K // edist s t ≤ δ}),
        edist (empiricalProcess sample f n s w) (empiricalProcess sample f n t w) ^ (4 : ℝ) ∂P)
        ≤ (δ : ℝ≥0∞) ^ ((β : ℝ)*4) * C := by
  obtain ⟨c, hc, hcov⟩ := compact_subtype_coveringExponent hd hK
  have hd' : (0 : ℝ) < d := by exact_mod_cast hd
  have hd4' : (d : ℝ) < 4 := by exact_mod_cast hd4
  refine ⟨((48 * L^4 : ℝ≥0) : ℝ≥0∞) * constL c d 4 4 β,
    ENNReal.mul_lt_top (by finiteness) (constL_lt_top hc.ne hd' (by norm_num) hd4' hβ'), ?_⟩
  intro n δ
  exact continuous_process_modulus_bound hcov hd' hd4' hβ
    (empiricalProcess_kolmogorov sample f hf h4 L hLip n) (hcont n) δ


/-- The ordinary expected modulus also decays uniformly as `δ^β`.
The fourth-moment bound is stronger; this corollary uses Jensen. -/
theorem empiricalProcess_compact_expected_modulus {Ω X : Type*} [MeasurableSpace Ω]
    [MeasurableSpace X] {P : Measure Ω} [IsProbabilityMeasure P]
    {ν : Measure X} [IsProbabilityMeasure ν]
    {d : ℕ} (hd : 0 < d) (hd4 : d < 4)
    {K : Set (EuclideanSpace ℝ (Fin d))} (hK : IsCompact K)
    (sample : IIDSample P ν) (f : K → X → ℝ)
    (hf : ∀ t, Measurable (f t)) (h4 : ∀ t, MemLp (f t) 4 ν)
    (L : ℝ≥0)
    (hLip : ∀ s t, (∫ x, (f s x - f t x)^4 ∂ν) ≤ (L : ℝ)^4 * dist s t ^ 4)
    (hpath : ∀ x, Continuous (fun t ↦ f t x))
    {β : ℝ≥0} (hβ : 0 < β) (hβ' : (β : ℝ) < (4 - d) / 4) :
    ∃ C : ℝ≥0∞, C < ∞ ∧ ∀ n (δ : ℝ≥0),
      (∫⁻ w, ⨆ (s : K) (t : {t : K // edist s t ≤ δ}),
        edist (empiricalProcess sample f n s w) (empiricalProcess sample f n t w) ∂P)
        ≤ (δ : ℝ≥0∞) ^ (β : ℝ) * C := by
  have hcont := empiricalProcess_continuous sample f h4 L hLip hpath
  obtain ⟨C, hC, hb⟩ := empiricalProcess_compact_modulus hd hd4 hK sample f hf h4 L hLip
    hcont hβ hβ'
  refine ⟨C ^ (1/4 : ℝ), by finiteness, ?_⟩
  intro n δ
  let G := empiricalProcess sample f n
  let H (w : Ω) := ⨆ (s : K) (t : {t : K // edist s t ≤ δ}), edist (G s w) (G t w)
  have hH : AEMeasurable H P := by
    simpa [H, G, ENNReal.rpow_one] using continuous_process_modulus_aemeasurable
      (empiricalProcess_kolmogorov sample f hf h4 L hLip n) (hcont n) δ 1
  have hJ : (∫⁻ w, H w ∂P)^ (4 : ℝ) ≤ ∫⁻ w, H w ^ (4 : ℝ) ∂P := by
    calc
      _ = (eLpNorm' H 1 P)^ (4 : ℝ) := by simp [eLpNorm']
      _ ≤ (eLpNorm' H 4 P * (P Set.univ) ^ (1 - (1/4 : ℝ))) ^ (4 : ℝ) := by
        apply ENNReal.rpow_le_rpow _ (by norm_num)
        simpa using eLpNorm'_le_eLpNorm'_mul_rpow_measure_univ (p := 1) (q := 4)
          (by norm_num) (by norm_num) hH.aestronglyMeasurable
      _ = _ := by
        simp [eLpNorm']
        simpa only [ENNReal.rpow_ofNat] using ENNReal.rpow_inv_rpow
          (show (4 : ℝ) ≠ 0 by norm_num) (∫⁻ w, H w ^ (4 : ℝ) ∂P)
  have he (w : Ω) : H w ^ (4 : ℝ) =
      ⨆ (s : K) (t : {t : K // edist s t ≤ δ}), edist (G s w) (G t w) ^ (4 : ℝ) := by
    simp only [H, (ENNReal.monotone_rpow_of_nonneg (by norm_num : (0 : ℝ) ≤ 4)).map_iSup_of_continuousAt
      ENNReal.continuous_rpow_const.continuousAt (by simp)]
  rw [lintegral_congr he] at hJ
  have hh := ENNReal.rpow_le_rpow (hJ.trans (hb n δ)) (by norm_num : (0 : ℝ) ≤ 1/4)
  rw [← ENNReal.rpow_mul, show (4 : ℝ)*(1/4)=1 by norm_num, ENNReal.rpow_one,
    ENNReal.mul_rpow_of_nonneg _ _ (by norm_num), ← ENNReal.rpow_mul] at hh
  have hβe : (β : ℝ)*4*(1/4) = β := by ring
  rw [hβe] at hh
  exact hh

/-- Uniform equicontinuity at an anchored index, in outer probability. This
is the exact stochastic remainder input for the local likelihood route. -/
theorem empiricalProcess_local_small {Ω X : Type*} [MeasurableSpace Ω]
    [MeasurableSpace X] {P : Measure Ω} [IsProbabilityMeasure P]
    {ν : Measure X} [IsProbabilityMeasure ν]
    {d : ℕ} (hd : 0 < d) (hd4 : d < 4)
    {K : Set (EuclideanSpace ℝ (Fin d))} (hK : IsCompact K)
    (sample : IIDSample P ν) (f : K → X → ℝ) (t₀ : K)
    (hf : ∀ t, Measurable (f t)) (h4 : ∀ t, MemLp (f t) 4 ν)
    (L : ℝ≥0)
    (hLip : ∀ s t, (∫ x, (f s x - f t x)^4 ∂ν) ≤ (L : ℝ)^4 * dist s t ^ 4)
    (hpath : ∀ x, Continuous (fun t ↦ f t x)) (hzero : ∀ x, f t₀ x = 0)
    (ε : ℝ) (hε : 0 < ε) (η : ℝ≥0∞) (hη : 0 < η) :
    ∃ δ > (0 : ℝ), ∀ n,
      P {w | ¬ ∀ t : K, dist t t₀ < δ → |empiricalProcess sample f n t w| < ε} < η := by
  obtain ⟨c, hc, hcov⟩ := compact_subtype_coveringExponent hd hK
  let β : ℝ≥0 := 1/8
  have hd' : (0 : ℝ) < d := by exact_mod_cast hd
  have hd4' : (d : ℝ) < 4 := by exact_mod_cast hd4
  have hβ : 0 < β := by norm_num [β]
  have hβ' : (β : ℝ) < (4-d)/4 := by
    have hh : d ≤ 3 := by omega
    have hh' : (d : ℝ) ≤ 3 := by exact_mod_cast hh
    norm_num [β]
    linarith
  let C : ℝ≥0∞ := ((48 * L^4 : ℝ≥0) : ℝ≥0∞) * constL c d 4 4 β
  have hC : C ≠ ∞ := (ENNReal.mul_lt_top (by finiteness)
    (constL_lt_top hc.ne hd' (by norm_num) hd4' hβ')).ne
  let τ : ℝ≥0∞ := ENNReal.ofReal ε ^ (4 : ℕ)
  have hτ : τ ≠ 0 := by simp [τ, not_le_of_gt hε]
  have hτ' : τ ≠ ∞ := by dsimp [τ]; finiteness
  have hβ4 : 0 < (β : ℝ)*4 := by positivity
  let F (r : ℝ) := (ENNReal.ofReal r) ^ ((β : ℝ)*4) * C / τ
  have hFc : Continuous F :=
    (ENNReal.continuous_div_const _ hτ).comp
      ((ENNReal.continuous_mul_const hC).comp
        (ENNReal.continuous_rpow_const.comp ENNReal.continuous_ofReal))
  have hF0 : F 0 = 0 := by simp [F, ENNReal.zero_rpow_of_pos hβ4]
  obtain ⟨r, hr, hmem⟩ := Metric.mem_nhds_iff.mp
    (hFc.continuousAt (x := 0) (show Set.Iio η ∈ 𝓝 (F 0) by rw [hF0]; exact Iio_mem_nhds hη))
  let δ := r/2
  have hδ : 0 < δ := by dsimp [δ]; positivity
  have hsmall : F δ < η := hmem (by simp [Metric.mem_ball, δ, abs_of_pos hr]; linarith)
  refine ⟨δ, hδ, fun n ↦ ?_⟩
  let G := empiricalProcess sample f n
  obtain ⟨H, hH, hb, hp⟩ := continuous_process_holder hcov hd' hd4' hβ
    (empiricalProcess_kolmogorov sample f hf h4 L hLip n)
    (empiricalProcess_continuous sample f h4 L hLip hpath n)
  let B (w : Ω) := (ENNReal.ofReal δ)^((β : ℝ)*4) * H w
  have hB : AEMeasurable B P := aemeasurable_const.mul hH
  have hG0 (w : Ω) : G t₀ w = 0 := by simp [G, empiricalProcess, normalizedScore, hzero]
  have hsub : {w | ¬ ∀ t : K, dist t t₀ < δ → |G t w| < ε} ⊆ {w | τ ≤ B w} := by
    intro w hw
    push Not at hw
    obtain ⟨t, ht, he⟩ := hw
    have hdist : edist t t₀ ≤ ENNReal.ofReal δ := by rw [edist_dist]; exact ENNReal.ofReal_le_ofReal ht.le
    have hεle : τ ≤ edist (G t w) (G t₀ w) ^ (4 : ℝ) := by
      rw [hG0, edist_dist, Real.dist_eq, sub_zero, ENNReal.rpow_ofNat]
      exact pow_le_pow_left' (ENNReal.ofReal_le_ofReal he) 4
    by_cases hfin : H w = ∞
    · change τ ≤ (ENNReal.ofReal δ)^((β : ℝ)*4) * H w
      rw [hfin, ENNReal.mul_top (by simp [ENNReal.rpow_eq_zero_iff, not_le_of_gt hδ, hβ4])]
      exact le_top
    · exact hεle.trans ((hp w hfin t t₀).trans (by
        change _ ≤ (ENNReal.ofReal δ)^((β : ℝ)*4) * H w
        rw [mul_comm]; exact mul_le_mul' (ENNReal.rpow_le_rpow hdist hβ4.le) le_rfl))
  calc
    _ ≤ P {w | τ ≤ B w} := measure_mono hsub
    _ ≤ (∫⁻ w, B w ∂P) / τ := meas_ge_le_lintegral_div hB hτ hτ'
    _ ≤ F δ := by
      rw [show (∫⁻ w, B w ∂P) = (ENNReal.ofReal δ)^((β : ℝ)*4) * ∫⁻ w, H w ∂P from
        lintegral_const_mul'' _ hH]
      exact ENNReal.div_le_div (mul_le_mul' le_rfl hb) le_rfl
    _ < η := hsmall

end Asymptotics.Chaining
end
