module

public import Asymptotics.Families.SecondChaining

set_option linter.style.header false
public section
open Set Metric MeasureTheory ProbabilityTheory Filter Topology Real
open scoped ENNReal NNReal

namespace Asymptotics.Chaining

section Empirical
variable {Ω X T : Type*} [MeasurableSpace Ω] [MeasurableSpace X] [MetricSpace T]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

theorem empiricalProcess_kolmogorov_power (sample : IIDSample P ν) (f : T → X → ℝ)
    (hf : ∀ t, Measurable (f t)) (h2 : ∀ t, MemLp (f t) 2 ν) (L : ℝ≥0) {q : ℝ} (hq : 0 < q)
    (hLip : ∀ s t, (∫ x, (f s x - f t x)^2 ∂ν) ≤ (L : ℝ) * dist s t ^ q)
    (n : ℕ) : IsAEKolmogorovProcess (empiricalProcess sample f n) P 2 q L := by
  let G := empiricalProcess sample f n
  have hm (t : T) : AEMeasurable (G t) P := by
    have h : Measurable (fun x ↦ f t x - ∫ y, f t y ∂ν) := (hf t).sub_const _
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ h.comp_aemeasurable
      (sample.law i).aemeasurable).const_smul (Real.sqrt (n : ℝ))⁻¹
  let Y (t : T) := (hm t).mk (G t)
  have hY (t : T) : G t =ᵐ[P] Y t := (hm t).ae_eq_mk
  refine ⟨Y, IsKolmogorovProcess.mk_of_secondCountableTopology
    (fun t ↦ (hm t).measurable_mk) ?_ (by norm_num) hq, hY⟩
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
    _ ≤ ENNReal.ofReal ((L : ℝ) * dist s t ^ q) := by
      apply ENNReal.ofReal_le_ofReal
      have h₁ := iid_normalized_secondMoment_le sample hvm hv hzero n
      have h₂ : (∫ x, v x ^ 2 ∂ν) ≤ ∫ x,u x^2 ∂ν := by
        rw [← variance_of_integral_eq_zero hv.aemeasurable hzero]
        change Var[fun x ↦ u x - ∫ y, u y ∂ν;ν] ≤ _
        rw [variance_sub_const hu.aestronglyMeasurable]
        exact variance_le_expectation_sq hu.aestronglyMeasurable
      exact (h₁.trans (h₂.trans (hLip s t))).trans_eq (by ring)
    _ = _ := by
      rw [edist_dist, ENNReal.ofReal_mul L.coe_nonneg, ENNReal.ofReal_rpow_of_nonneg dist_nonneg hq.le]
      simp
end Empirical

section ContinuousPaths
variable {Ω T : Type*} [MeasurableSpace Ω] [MetricSpace T] {P : Measure Ω}

theorem continuous_process_holder_power [TopologicalSpace.SeparableSpace T]
    {c : ℝ≥0∞} {d q : ℝ} {β M : ℝ≥0}
    (hcov : HasCoveringExponent (Set.univ : Set T) c d)
    (hd : 0 < d) (hd2 : d < q) (hβ : 0 < β)
    {G : T → Ω → ℝ} (hG : IsAEKolmogorovProcess G P 2 q M)
    (hcont : ∀ w, Continuous (fun t ↦ G t w)) :
    ∃ H : Ω → ℝ≥0∞, AEMeasurable H P ∧
      (∫⁻ w, H w ∂P) ≤ M * constL c d 2 q β ∧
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

theorem continuous_process_modulus_bound_power [TopologicalSpace.SeparableSpace T]
    {c : ℝ≥0∞} {d q : ℝ} {β M : ℝ≥0}
    (hcov : HasCoveringExponent (Set.univ : Set T) c d)
    (hd : 0 < d) (hd2 : d < q) (hβ : 0 < β)
    {G : T → Ω → ℝ} (hG : IsAEKolmogorovProcess G P 2 q M)
    (hcont : ∀ w, Continuous (fun t ↦ G t w)) (δ : ℝ≥0) :
    (∫⁻ w, ⨆ (s : T) (t : {t : T // edist s t ≤ δ}),
      edist (G s w) (G t w) ^ (2 : ℝ) ∂P) ≤
      (δ : ℝ≥0∞) ^ ((β : ℝ)*2) * (M * constL c d 2 q β) := by
  obtain ⟨H, hH, hb, hpair⟩ := continuous_process_holder_power hcov hd hd2 hβ hG hcont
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
/-- For an interval of real indices, a uniform Hölder second moment
bound with exponent strictly larger than one controls the supremum. -/
theorem scalar_unit_cover : ∃ c : ℝ≥0∞, c < ∞ ∧
    HasCoveringExponent (Set.univ : Set (Metric.closedBall (0:ℝ) 1)) c 1 := by
  let K := Metric.closedBall (0:ℝ) 1
  let r : ℝ≥0 := 1
  have he : closedEBall (0:ℝ) r = K := by rw [closedEBall_coe]; rfl
  have hdiam : ediam (closedEBall (0:ℝ) r) ≤ 2*(r:ℝ≥0∞) := ediam_closedEBall_le
  have hcov : HasCoveringExponent (closedEBall (0:ℝ) r) 4 1 := by
    constructor
    · exact hdiam.trans_lt (by finiteness)
    intro ε hε
    have hε' : (ε:ℝ≥0∞) ≤ 2*(r:ℝ≥0∞) := hε.trans hdiam
    have h := coveringNumber_closedEBall_le ε (0:ℝ) r
    rw [Module.finrank_self,pow_one] at h
    refine h.trans ?_
    rw [ENNReal.rpow_one, div_eq_mul_inv]
    change 2*(r:ℝ≥0∞)* (ε:ℝ≥0∞)⁻¹+1 ≤ 4*(ε:ℝ≥0∞)⁻¹
    have hu : (1:ℝ≥0∞) ≤ 2*(r:ℝ≥0∞)*(ε:ℝ≥0∞)⁻¹ := by
      rw [← div_eq_mul_inv, ENNReal.le_div_iff_mul_le (Or.inr (by simp [r])) (Or.inl (by simp)),one_mul]
      exact hε'
    calc
      _ ≤ 2*(r:ℝ≥0∞)*(ε:ℝ≥0∞)⁻¹ + 2*(r:ℝ≥0∞)*(ε:ℝ≥0∞)⁻¹ := by gcongr
      _ = 4*(ε:ℝ≥0∞)⁻¹ := by rw [← add_mul]; norm_num [r]
  refine ⟨4,by finiteness,?_⟩
  rw [he] at hcov
  have hIso : Isometry ((↑) : K → ℝ) := isometry_subtype_coe
  have hi : ((↑) : K → ℝ) '' Set.univ = K := by simp
  refine ⟨?_,?_⟩
  · rw [← hIso.ediam_image,hi]; exact hcov.ediam_lt_top
  · intro ε hε
    rw [← hIso.coveringNumber_image,hi]
    exact hcov.coveringNumber_le ε (by rwa [← hIso.ediam_image,hi] at hε)

section Scalar
variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

/-- The shell-tail bound in dimension one for an arbitrary exponent q>1.
The coefficient M is the *squared* increment modulus. -/
theorem scalar_power_shell_tail {q : ℝ} (hq : 1 < q) (sample : IIDSample P ν) :
    ∃ C : ℝ≥0∞, C < ∞ ∧
    ∀ (f : Metric.closedBall (0:ℝ) 1 → X → ℝ) (L : ℝ≥0),
      (∀ t, Measurable (f t)) →
      (∀ t, MemLp (f t) 2 ν) →
      (∀ s t, (∫ x, (f s x-f t x)^2 ∂ν) ≤ (L:ℝ)*dist s t^q) →
      (∀ n w, Continuous (fun t ↦ empiricalProcess sample f n t w)) →
      (∀ x, f ⟨0,Metric.mem_closedBall_self zero_le_one⟩ x=0) →
      ∀ n : ℕ, ∀ a > (0:ℝ),
      P {w | ¬ ∀ u, |empiricalProcess sample f n u w| < a} ≤
        C*(L:ℝ≥0∞)/(ENNReal.ofReal a)^2 := by
  obtain ⟨c,hc,hcov⟩ := scalar_unit_cover
  let β : ℝ≥0 := ⟨(q-1)/4,by linarith⟩
  have hβ : 0<β := by exact_mod_cast (show 0<(q-1)/4 by linarith)
  have hβ' : (β:ℝ)<(q-1)/2 := by change (q-1)/4 < (q-1)/2; linarith
  refine ⟨constL c 1 2 q β,constL_lt_top hc.ne (by norm_num) (by norm_num) hq hβ',?_⟩
  intro f L hf h2 hLip hcont hfz n a ha
  let G := empiricalProcess sample f n
  let K := Metric.closedBall (0:ℝ) 1
  let z : K := ⟨0,Metric.mem_closedBall_self zero_le_one⟩
  have hz (w : Ω) : G z w = 0 := by simp [G,z,empiricalProcess,normalizedScore,hfz]
  have hdist (u : K) : edist u z ≤ (1:ℝ≥0) := by
    rw [edist_dist]
    apply ENNReal.ofReal_le_iff_le_toReal (by simp) |>.mpr
    change dist (u:ℝ) 0 ≤ 1
    exact u.property
  have hG := empiricalProcess_kolmogorov_power sample f hf h2 L (by linarith : 0<q) hLip n
  have hb := continuous_process_modulus_bound_power hcov (by norm_num : (0:ℝ)<1) hq hβ hG (hcont n) 1
  let B (w : Ω) := ⨆ u : K, ENNReal.ofReal |G u w| ^ (2 : ℕ)
  obtain ⟨D,hD,hdense⟩ := TopologicalSpace.exists_countable_dense K
  let : Countable D := hD
  let B' (w : Ω) := ⨆ u : D, edist (G u w) (G z w) ^ (2 : ℝ)
  have hm : AEMeasurable B' P := AEMeasurable.iSup fun u ↦ hG.aemeasurable_edist.pow_const _
  have he (w : Ω) : B w = B' w := by
    have hpoint (u : K) : ENNReal.ofReal |G u w| ^ (2 : ℕ) =
        edist (G u w) (G z w) ^ (2 : ℝ) := by
      simp [hz, edist_dist, ENNReal.rpow_ofNat,Real.dist_eq]
    apply le_antisymm
    · let A : Set K := {u | edist (G u w) (G z w) ^ (2 : ℝ) ≤ B' w}
      have hclosed : IsClosed A := isClosed_le
        (ENNReal.continuous_rpow_const.comp (continuous_edist.comp ((hcont n w).prodMk continuous_const)))
        continuous_const
      have hsub : D ⊆ A := fun u hu ↦ le_iSup (fun v : D ↦ edist (G v w) (G z w) ^ (2 : ℝ)) ⟨u,hu⟩
      have hcl := hclosed.closure_subset_iff.mpr hsub
      rw [hdense.closure_eq] at hcl
      exact iSup_le fun u ↦ (hpoint u).le.trans (hcl (mem_univ u))
    · exact iSup_le fun u ↦ (hpoint u).ge.trans (le_iSup (fun v : K ↦ ENNReal.ofReal |G v w| ^ (2 : ℕ)) u)
  have hmB : AEMeasurable B P := hm.congr (ae_of_all _ fun w ↦ (he w).symm)
  have hi : (∫⁻ w, B w ∂P) ≤ (L:ℝ≥0∞)*constL c 1 2 q β := by
    calc
      _ ≤ (∫⁻ w, ⨆ (s : K) (t : {t : K // edist s t ≤ (1:ℝ≥0)}),
          edist (G s w) (G t w) ^ (2:ℝ) ∂P) := by
        apply lintegral_mono
        intro w
        refine iSup_le fun u ↦ ?_
        have he : ENNReal.ofReal |G u w| ^ (2:ℕ) = edist (G u w) (G z w) ^ (2:ℝ) := by
          simp [hz,edist_dist,ENNReal.rpow_ofNat,Real.dist_eq]
        rw [he]
        exact le_iSup_of_le u (le_iSup_of_le ⟨z,hdist u⟩ le_rfl)
      _ ≤ _ := by simpa using hb
  calc
    _ ≤ P {w | ENNReal.ofReal a ^ (2 : ℕ) ≤ B w} := by
      apply measure_mono
      intro w hw
      push Not at hw
      obtain ⟨u,hu⟩ := hw
      exact (pow_le_pow_left' (ENNReal.ofReal_le_ofReal hu) 2).trans
        (le_iSup (fun v : K ↦ ENNReal.ofReal |G v w| ^ (2:ℕ)) u)
    _ ≤ (∫⁻ w, B w ∂P) / ENNReal.ofReal a ^ (2 : ℕ) :=
      meas_ge_le_lintegral_div hmB (by simp [ha]) (by finiteness)
    _ ≤ _ := by rw [mul_comm (constL c 1 2 q β)]; exact ENNReal.div_le_div hi le_rfl

/-- Countable shell peeling for the power-rate criterion. The moment
control is stated for the unnormalized centered likelihood contrast, so
the conclusion n |error|^q = O_P(1) is exactly the desired power rate.
The shell estimate is supplied by the scalar power chaining theorem. -/
theorem power_rate_of_shell_tail {q c B δ θ : ℝ} (hq : 1<q) (hc : 0<c)
    (hB : 0≤B) (hδ : 0<δ) (sample : IIDSample P ν) (ℓ : X → ℝ → ℝ)
    (m : EstimatorSequence Ω ℝ) (hcons : Consistent P m.estimate θ)
    (hfit : MaximizesInProbability sample ℓ univ m)
    (hdrift : ∀ t, |t-θ|≤δ →
      (∫ x, ℓ x t-ℓ x θ ∂ν) ≤ -c*|t-θ|^q)
    (htail : ∀ r>0, ∀ n : ℕ, ∀ a>0,
      P {w | ∃ t : ℝ, |t-θ|≤r ∧
        a ≤ ∑ i ∈ Finset.range n, (ℓ (sample.obs i w) t-ℓ (sample.obs i w) θ -
          ∫ x, ℓ x t-ℓ x θ ∂ν)} ≤ ENNReal.ofReal (B*(n:ℝ)*r^q/a^2)) :
    ∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {w | M < (n:ℝ)*|m.estimate n w-θ|^q} < η := by
  intro η hη
  obtain ⟨ζ,hζ,hζη⟩ : ∃ ζ : ℝ, 0<ζ ∧ ENNReal.ofReal ζ*4 < η := by
    have ht : Tendsto (fun t : ℝ ↦ ENNReal.ofReal t*4) (𝓝[>] 0) (𝓝 0) := by
      have h : Tendsto ENNReal.ofReal (𝓝[>] (0:ℝ)) (𝓝 (ENNReal.ofReal 0)) := (ENNReal.continuous_ofReal.continuousAt (x:=0)).tendsto.mono_left
        nhdsWithin_le_nhds
      simpa [Function.comp_def] using (ENNReal.continuous_mul_const (by norm_num : (4:ℝ≥0∞) ≠ ∞)).continuousAt.tendsto.comp h
    have he := ht.eventually (Iio_mem_nhds hη)
    have hpos : ∀ᶠ t : ℝ in 𝓝[>] 0, 0<t := self_mem_nhdsWithin
    obtain ⟨t,ht,hp⟩ := (he.and hpos).exists
    exact ⟨t,hp,ht⟩
  let M := max 1 (2*B/(c^2*ζ))
  have hM : 0<M := zero_lt_one.trans_le (le_max_left _ _)
  have hM' : 2*B/(c^2*M) ≤ ζ := by
    apply (div_le_iff₀ (by positivity)).mpr
    have h := (div_le_iff₀ (show 0<c^2*ζ by positivity)).mp (le_max_right (1:ℝ) (2*B/(c^2*ζ)))
    dsimp [M] at *
    nlinarith only [h]
  have hcons' := (tendstoInMeasure_iff_dist.mp hcons δ hδ).eventually
    (Iio_mem_nhds (show 0<ENNReal.ofReal ζ by positivity))
  have hfit' := hfit.eventually (Iio_mem_nhds (show 0<ENNReal.ofReal ζ by positivity))
  refine ⟨M,hM,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),hcons',hfit'] with n hn hcn hfn
  have hn0 : 0<(n:ℝ) := by exact_mod_cast hn
  let r (j : ℕ) := (M*2^(j+1)/(n:ℝ))^q⁻¹
  let a (j : ℕ) := c*M*2^j
  have hr (j : ℕ) : 0<r j := by dsimp [r]; positivity
  have ha (j : ℕ) : 0<a j := by dsimp [a]; positivity
  have hrpow (j : ℕ) : (r j)^q=M*2^(j+1)/(n:ℝ) :=
    rpow_inv_rpow (by positivity) (by linarith)
  let Bad (j : ℕ) : Set Ω := {w | ∃ t : ℝ, |t-θ|≤r j ∧ a j ≤
    ∑ i ∈ Finset.range n, (ℓ (sample.obs i w) t-ℓ (sample.obs i w) θ -
      ∫ x,ℓ x t-ℓ x θ ∂ν)}
  have hBad (j : ℕ) : P (Bad j) ≤ ENNReal.ofReal ζ * (2⁻¹:ℝ≥0∞)^j := by
    have hh := htail (r j) (hr j) n (a j) (ha j)
    change P (Bad j) ≤ _ at hh
    rw [hrpow] at hh
    have he : B*(n:ℝ)*(M*2^(j+1)/(n:ℝ))/(a j)^2 =
        (2*B/(c^2*M))*(2⁻¹:ℝ)^j := by
      dsimp [a]
      rw [pow_succ,inv_pow]
      field_simp [hn0.ne',hc.ne',hM.ne']
      <;> ring
    rw [he] at hh
    refine hh.trans ?_
    have hh' : 0≤2*B/(c^2*M) := by positivity
    apply (ENNReal.ofReal_le_ofReal (mul_le_mul_of_nonneg_right hM' (by positivity : 0≤(2⁻¹:ℝ)^j))).trans
    rw [ENNReal.ofReal_mul hζ.le,ENNReal.ofReal_pow (by norm_num : 0≤(2⁻¹:ℝ))]
    rw [show ENNReal.ofReal ((2:ℝ)⁻¹) = (2:ℝ≥0∞)⁻¹ by rw [ENNReal.ofReal_inv_of_pos (by norm_num),ENNReal.ofReal_ofNat]]
  have hunion : P (⋃ j, Bad j) ≤ ENNReal.ofReal ζ*2 := calc
    _ ≤ ∑' j, P (Bad j) := measure_iUnion_le _
    _ ≤ ∑' j, ENNReal.ofReal ζ*(2⁻¹:ℝ≥0∞)^j := tsum_le_tsum hBad
    _ = _ := by rw [ENNReal.tsum_mul_left,ENNReal.tsum_geometric_two]
  let BadC := {w | δ≤dist (m.estimate n w) θ}
  let BadF := {w | ¬ (m.estimate n w ∈ (univ:Set ℝ) ∧
    IsMaxOn (sampleLogLikelihood sample ℓ n w) univ (m.estimate n w))}
  have hsub : {w | M<(n:ℝ)*|m.estimate n w-θ|^q} ⊆
      BadC ∪ BadF ∪ ⋃ j, Bad j := by
    intro w hw
    by_contra hh
    have hC : |m.estimate n w-θ|<δ := by
      have h : w∉BadC := fun h ↦ hh (Or.inl (Or.inl h))
      simpa [BadC,Real.dist_eq] using h
    have hF : w∉BadF := fun h ↦ hh (Or.inl (Or.inr h))
    have hmax : IsMaxOn (sampleLogLikelihood sample ℓ n w) univ (m.estimate n w) := by
      simpa [BadF] using hF
    let t := m.estimate n w
    have hhw : M<(n:ℝ)*|t-θ|^q := hw
    obtain ⟨j,hj,hj'⟩ := exists_nat_pow_near (show 1≤(n:ℝ)*|t-θ|^q/M from
      (le_div_iff₀ hM).mpr (by linarith)) (by norm_num : (1:ℝ)<2)
    have hlo : M*2^j≤(n:ℝ)*|t-θ|^q := by
      have h := (le_div_iff₀ hM).mp hj
      linarith only [h]
    have hhi : (n:ℝ)*|t-θ|^q≤M*2^(j+1) := by
      have h := (div_lt_iff₀ hM).mp hj'
      linarith only [h]
    have htr : |t-θ|≤r j := by
      apply (rpow_le_rpow_iff (abs_nonneg _) (hr j).le (by linarith : 0<q)).mp
      rw [hrpow]
      exact (le_div_iff₀ hn0).mpr (by linarith only [hhi])
    have hcmp := hmax (mem_univ θ)
    change sampleLogLikelihood sample ℓ n w θ ≤ sampleLogLikelihood sample ℓ n w t at hcmp
    have hmean := hdrift t hC.le
    have hsum : a j ≤ ∑ i ∈ Finset.range n, (ℓ (sample.obs i w) t-ℓ (sample.obs i w) θ -
        ∫ x, ℓ x t-ℓ x θ ∂ν) := by
      simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
      unfold sampleLogLikelihood at hcmp
      have h1 := mul_le_mul_of_nonneg_left hmean hn0.le
      have h2 := mul_le_mul_of_nonneg_left hlo hc.le
      dsimp [a]
      nlinarith only [hcmp,h1,h2]
    exact hh (Or.inr (mem_iUnion.mpr ⟨j,t,htr,hsum⟩))
  calc
    _ ≤ P (BadC ∪ BadF ∪ ⋃ j,Bad j) := measure_mono hsub
    _ ≤ P (BadC ∪ BadF)+P (⋃ j,Bad j) := measure_union_le _ _
    _ ≤ (P BadC+P BadF)+ENNReal.ofReal ζ*2 := add_le_add (measure_union_le _ _) hunion
    _ ≤ (ENNReal.ofReal ζ+ENNReal.ofReal ζ)+ENNReal.ofReal ζ*2 :=
      add_le_add (add_le_add hcn.le hfn.le) le_rfl
    _ = ENNReal.ofReal ζ*4 := by ring
    _ < η := hζη

omit [IsProbabilityMeasure P] in
theorem power_mean_continuous {q θ : ℝ} (hq : 0<q) (ℓ : X → ℝ → ℝ) (L : ℝ≥0)
    (hLp : ∀ t, MemLp (fun x ↦ ℓ x t-ℓ x θ) 2 ν)
    (hinc : ∀ s t, (∫ x, (ℓ x s-ℓ x t)^2 ∂ν) ≤ (L:ℝ)*|s-t|^q) :
    Continuous (fun t ↦ ∫ x,ℓ x t-ℓ x θ ∂ν) := by
  let F := fun t ↦ ∫ x,ℓ x t-ℓ x θ ∂ν
  have hbound (s t : ℝ) : |F s-F t| ≤ sqrt ((L:ℝ)*|s-t|^q) := by
    let u := fun x ↦ ℓ x s-ℓ x t
    have he : u = (fun x ↦ ℓ x s-ℓ x θ) - (fun x ↦ ℓ x t-ℓ x θ) := by
      ext x; simp only [u,Pi.sub_apply]; ring
    have hu : MemLp u 2 ν := he.symm ▸ (hLp s).sub (hLp t)
    have hj : (∫ x,u x ∂ν)^2 ≤ ∫ x,u x^2 ∂ν :=
      (show ConvexOn ℝ Set.univ (fun x : ℝ ↦ x ^ 2) from
        (show Even (2 : ℕ) by decide).convexOn_pow).map_integral_le
        (continuous_pow 2).continuousOn isClosed_univ (by simp)
        (hu.integrable (by norm_num)) (hu.integrable_sq)
    have h := hj.trans (hinc s t)
    have hF : F s-F t=∫ x,u x ∂ν := by
      rw [he]
      unfold F
      exact (integral_sub ((hLp s).integrable (by norm_num)) ((hLp t).integrable (by norm_num))).symm
    rw [hF]
    have hs := sqrt_le_sqrt h
    rwa [sqrt_sq_eq_abs] at hs
  apply continuous_iff_continuousAt.mpr
  intro t
  apply Metric.continuousAt_iff.mpr
  intro ε hε
  have ht : Tendsto (fun s : ℝ ↦ sqrt ((L:ℝ)*|s-t|^q)) (𝓝 t) (𝓝 0) := by
    have hc : Continuous (fun s : ℝ ↦ sqrt ((L:ℝ)*|s-t|^q)) :=
      continuous_sqrt.comp (((continuous_rpow_const hq.le).comp
        (continuous_id.sub continuous_const).abs).const_mul _)
    simpa [zero_rpow hq.ne'] using (hc.continuousAt (x:=t)).tendsto
  obtain ⟨δ,hδ,hδb⟩ := Metric.mem_nhds_iff.mp (ht.eventually (Iio_mem_nhds hε))
  refine ⟨δ,hδ,fun s hs ↦ ?_⟩
  rw [Real.dist_eq]
  exact (hbound s t).trans_lt (hδb hs)

/-- Convert the scalar chaining bound into the raw likelihood shell
tail needed by the power-rate peeling theorem. -/
theorem power_shell_tail_of_increment {q θ : ℝ} (hq : 1<q)
    (sample : IIDSample P ν) (ℓ : X → ℝ → ℝ) (L : ℝ≥0)
    (hm : ∀ t, Measurable (fun x ↦ ℓ x t))
    (hLp : ∀ t, MemLp (fun x ↦ ℓ x t-ℓ x θ) 2 ν)
    (hinc : ∀ s t, (∫ x, (ℓ x s-ℓ x t)^2 ∂ν) ≤ (L:ℝ)*|s-t|^q)
    (hobs : ∀ x, Continuous (ℓ x)) :
    ∃ B ≥ (0:ℝ), ∀ r>0, ∀ n : ℕ, ∀ a>0,
      P {w | ∃ t : ℝ, |t-θ|≤r ∧
        a ≤ ∑ i ∈ Finset.range n, (ℓ (sample.obs i w) t-ℓ (sample.obs i w) θ -
          ∫ x, ℓ x t-ℓ x θ ∂ν)} ≤ ENNReal.ofReal (B*(n:ℝ)*r^q/a^2) := by
  have hmean := power_mean_continuous (ν:=ν) (by linarith : 0<q) ℓ L hLp hinc
  obtain ⟨C,hC,hbound⟩ := scalar_power_shell_tail hq sample
  refine ⟨C.toReal*L,by positivity,?_⟩
  intro r hr n a ha
  by_cases hn : n=0
  · subst n
    simp [ha.not_ge]
  have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn)
  let f : Metric.closedBall (0:ℝ) 1 → X → ℝ :=
    fun t x ↦ ℓ x (θ+r*(t:ℝ))-ℓ x θ
  let M : ℝ≥0 := ⟨L*r^q,by positivity⟩
  have hf (t : Metric.closedBall (0:ℝ) 1) : Measurable (f t) := (hm _).sub (hm _)
  have hF (t : Metric.closedBall (0:ℝ) 1) : MemLp (f t) 2 ν := hLp _
  have hi (s t : Metric.closedBall (0:ℝ) 1) :
      (∫ x, (f s x-f t x)^2 ∂ν) ≤ (M:ℝ)*dist s t^q := by
    have he (x : X) : f s x-f t x=ℓ x (θ+r*(s:ℝ))-ℓ x (θ+r*(t:ℝ)) := by dsimp [f]; ring
    simp_rw [he]
    have h := hinc (θ+r*(s:ℝ)) (θ+r*(t:ℝ))
    rw [show θ+r*(s:ℝ)-(θ+r*(t:ℝ))=r*((s:ℝ)-(t:ℝ)) by ring,abs_mul,
      abs_of_pos hr,mul_rpow hr.le (abs_nonneg _)] at h
    change _ ≤ (L:ℝ)*r^q*dist (s:ℝ) (t:ℝ)^q
    rw [Real.dist_eq]
    simpa [mul_assoc] using h
  have hcont (n : ℕ) (w : Ω) : Continuous (fun t ↦ empiricalProcess sample f n t w) := by
    unfold empiricalProcess normalizedScore
    simp only [smul_eq_mul]
    apply Continuous.mul continuous_const
    apply continuous_finsetSum
    intro i _
    let g : Metric.closedBall (0:ℝ) 1 → ℝ := fun t ↦ θ+r*(t:ℝ)
    have hg : Continuous g := continuous_const.add (continuous_subtype_val.const_mul r)
    exact (((hobs (sample.obs i w)).comp hg).sub continuous_const).sub (hmean.comp hg)
  have hz (x : X) : f ⟨0,Metric.mem_closedBall_self zero_le_one⟩ x=0 := by simp [f]
  have ht := hbound f M hf hF hi hcont hz n (a/sqrt (n:ℝ)) (by positivity)
  refine (measure_mono ?_).trans (ht.trans ?_)
  · intro w hw
    obtain ⟨t,htr,hwt⟩ := hw
    let u : Metric.closedBall (0:ℝ) 1 := ⟨(t-θ)/r,by
      rw [Metric.mem_closedBall,Real.dist_eq,sub_zero,abs_div,abs_of_pos hr]
      exact (div_le_one hr).mpr htr⟩
    have hu : θ+r*(u:ℝ)=t := by dsimp [u]; field_simp; ring
    intro hbad
    have hh := hbad u
    have he : empiricalProcess sample f n u w =
        (sqrt (n:ℝ))⁻¹*∑ i ∈ Finset.range n, (ℓ (sample.obs i w) t-ℓ (sample.obs i w) θ -
          ∫ x, ℓ x t-ℓ x θ ∂ν) := by
      simp [empiricalProcess,normalizedScore,f,hu,smul_eq_mul]
    rw [he] at hh
    have he' := (mul_le_mul_of_nonneg_left hwt (inv_nonneg.mpr (sqrt_nonneg (n:ℝ)))).trans
      (le_abs_self _)
    rw [div_eq_inv_mul] at hh
    exact (not_lt_of_ge he') hh
  · have hM : (M:ℝ≥0∞)=ENNReal.ofReal ((L:ℝ)*r^q) := by
      rw [← ENNReal.ofReal_coe_nnreal]
      rfl
    rw [hM,← ENNReal.ofReal_toReal hC.ne,← ENNReal.ofReal_mul ENNReal.toReal_nonneg,
      ← ENNReal.ofReal_pow (by positivity : 0≤a/sqrt (n:ℝ)),
      ← ENNReal.ofReal_div_of_pos (by positivity : 0<(a/sqrt (n:ℝ))^2)]
    apply ENNReal.ofReal_le_ofReal
    rw [div_pow,sq_sqrt hn0.le]
    rw [ENNReal.toReal_ofReal ENNReal.toReal_nonneg]
    field_simp [ha.ne',hn0.ne']
    <;> try rfl <;> ring

end Scalar
end Asymptotics.Chaining
end
