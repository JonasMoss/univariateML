module

public import Asymptotics.Families.HalfTMinNormal
public import Asymptotics.Face.StudentTUnconditional
import all Asymptotics.Face.StudentTUnconditional

set_option linter.style.header false

/-! # Half-normal relative gradient expansion

The Student gradient expansion for a full normal sample uses a zero mean
location score. Here the one-sided law changes the location columns of the
mean Hessian. Comparing two trials at the same fitted minimum cancels those
columns exactly. The expansion holds simultaneously on a fixed neighborhood
of zero, so the random location can be chosen after seeing the data.

## Deviations

This is an expansion at standard half-normal truth. Localizing the maximizing
estimator in this neighborhood is a separate requirement.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace

namespace Asymptotics.HalfTMin
open HalfTNormalInformation Face.StudentT

local notation "V" => EuclideanSpace ℝ (Fin 3)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem power_integrable (hQ : IsProbabilityMeasure Q) (k : ℕ) :
    Integrable (fun x ↦ x^k) Q := by
  let : IsProbabilityMeasure Q := hQ
  have hp (n : ℕ) : 0 < ∫ x, x^(2 * n) ∂Q := by
    induction n with
    | zero => simp
    | succ n ih =>
      rw [moment_recurrence]
      positivity
  have h2 : MemLp (fun x ↦ x^k) 2 Q := by
    apply (memLp_two_iff_integrable_sq (by fun_prop)).mpr
    apply Integrable.of_integral_ne_zero
    simp only [← pow_mul, Nat.mul_comm k 2]
    exact (hp k).ne'
  exact h2.integrable (by norm_num)

private theorem half_envelope (hQ : IsProbabilityMeasure Q) (k : ℕ) :
    Integrable (fun x : ℝ ↦ (1 + x^2)^k) Q := by
  let : IsProbabilityMeasure Q := hQ
  refine (((integrable_const (1 : ℝ)).add (power_integrable hQ (2 * k))).const_mul
    ((2 : ℝ)^k)).mono' (by fun_prop) (ae_of_all _ fun x ↦ ?_)
  rw [Real.norm_of_nonneg (by positivity)]
  change (1 + x^2)^k ≤ (2 : ℝ)^k * (1 + x^(2 * k))
  rw [pow_mul]
  by_cases h : x^2 ≤ 1
  · have h1 := pow_le_pow_left₀ (by positivity : 0 ≤ 1 + x^2) (by linarith : 1 + x^2 ≤ 2) k
    exact h1.trans (le_mul_of_one_le_right (by positivity)
      (le_add_of_nonneg_right (by positivity : 0 ≤ (x^2)^k)))
  · have h1 := pow_le_pow_left₀ (by positivity : 0 ≤ 1 + x^2) (by linarith : 1 + x^2 ≤ 2 * x^2) k
    rw [mul_pow] at h1
    exact h1.trans (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left zero_le_one) (by positivity))

private theorem half_row (hQ : IsProbabilityMeasure Q) (i : Fin 3) :
    Integrable (fun x ↦ hessianRow x i) Q := by
  let : IsProbabilityMeasure Q := hQ
  have ix : Integrable (fun x : ℝ ↦ x) Q := by
    simpa using power_integrable hQ 1
  have i2 := ix.const_mul 2
  have i22 := (power_integrable hQ 2).const_mul 2
  have i13 := ix.sub (power_integrable hQ 3)
  have i24 := (power_integrable hQ 2).sub (power_integrable hQ 4)
  have i46 := ((power_integrable hQ 4).div_const 2).sub ((power_integrable hQ 6).div_const 3)
  fin_cases i
  · exact ((integrable_const (-coordCLM 0)).sub (i2.smul_const (coordCLM 1))).add
      (i13.smul_const (coordCLM 2))
  · exact (((i2.neg).smul_const (coordCLM 0)).sub (i22.smul_const (coordCLM 1))).add
      (i24.smul_const (coordCLM 2))
  · exact ((i13.smul_const (coordCLM 0)).add (i24.smul_const (coordCLM 1))).add
      (i46.smul_const (coordCLM 2))


noncomputable def rowMean (i : Fin 3) : V →L[ℝ] ℝ := ∫ x, hessianRow x i ∂Q

theorem nuisance_mean (hQ : IsProbabilityMeasure Q) (p : V) (hp : p 0 = 0)
    (i : Fin 3) (hi : i = 1 ∨ i = 2) :
    rowMean i p = -(2 * p 1 + (if i = 1 then 2 else 7 / 2) * p 2) := by
  let : IsProbabilityMeasure Q := hQ
  obtain ⟨h2, h4, h6, _⟩ := normal_even_moments
  let L := ContinuousLinearMap.apply ℝ ℝ p
  change L (∫ x, hessianRow x i ∂Q) = _
  rw [← L.integral_comp_comm (half_row hQ i)]
  have hI := power_integrable hQ
  have h24 : Integrable (fun x : ℝ ↦ x^2 - x^4) Q := (hI 2).sub (hI 4)
  have h46 : Integrable (fun x : ℝ ↦ x^4 / 2 - x^6 / 3) Q :=
    ((hI 4).div_const 2).sub ((hI 6).div_const 3)
  rcases hi with rfl | rfl
  · have he (x : ℝ) : L (hessianRow x 1) =
        -(2 * x^2) * p 1 + (x^2 - x^4) * p 2 := by
      change hessianRow x 1 p = _
      simp [hessianRow, coordCLM, axis_inner, hp]
    simp_rw [he]
    have hn : Integrable (fun x : ℝ ↦ -(2 * x^2)) Q := ((hI 2).const_mul 2).neg
    rw [integral_add (hn.mul_const _) (h24.mul_const _),
      integral_mul_const, integral_mul_const, integral_neg, integral_const_mul,
      integral_sub (hI 2) (hI 4), h2, h4, ite_true]
    ring
  · have he (x : ℝ) : L (hessianRow x 2) =
        (x^2 - x^4) * p 1 + (x^4 / 2 - x^6 / 3) * p 2 := by
      change hessianRow x 2 p = _
      simp [hessianRow, coordCLM, axis_inner, hp]
    simp_rw [he]
    rw [integral_add (h24.mul_const _) (h46.mul_const _), integral_mul_const,
      integral_mul_const, integral_sub (hI 2) (hI 4),
      integral_sub ((hI 4).div_const 2) ((hI 6).div_const 3),
      integral_div, integral_div, h2, h4, h6]
    norm_num
    ring

/-- Adapt the uniform Taylor event of StudentTUnconditional to one-sided data,
retaining the full row mean before the common location is eliminated. -/
theorem half_gradient_event (sample : IIDSample P Q)
    (i : Fin 3) {ε : ℝ} (hε : 0 < ε) :
    ∃ r > (0 : ℝ), r ≤ 1 ∧ ∃ G : ℕ → Set Ω,
      Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w ∈ G n → ∀ p : V, p ∈ domain → ‖p‖ ≤ r →
        |empiricalMean sample (fun x ↦ gradientCoord x p i) n w -
          empiricalMean sample (fun x ↦ score x i) n w - rowMean i p| ≤ ε * ‖p‖ := by
  let hQ : IsProbabilityMeasure Q := (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  let K := domain ∩ Metric.closedBall (0 : V) 1
  have hK : IsCompact K := (isCompact_closedBall (0 : V) 1).of_isClosed_subset
    (domain_closed.inter Metric.isClosed_closedBall) inter_subset_right
  let : CompactSpace K := isCompact_iff_compactSpace.mp hK
  let : Nonempty K := ⟨⟨0, truth_mem, Metric.mem_closedBall_self zero_le_one⟩⟩
  let z : K := ⟨0, truth_mem, Metric.mem_closedBall_self zero_le_one⟩
  let v (x : ℝ) : C(K, ℝ) :=
    ⟨fun p ↦ gradRem i x p, (gradRem_continuousOn i x).comp_continuous
      continuous_subtype_val (fun p ↦ p.2.1)⟩
  have hv : Measurable v :=
    ContinuousMap.measurable_iff_eval.mpr (fun p ↦ gradRem_measurable i p.2.1)
  obtain ⟨C, hC, k, hbound⟩ := gradRem_envelope i
  have hvi : Integrable v Q :=
    ((half_envelope hQ k).const_mul C).mono' hv.aestronglyMeasurable
      (ae_of_all _ fun x ↦ (ContinuousMap.norm_le (v x) (by positivity)).mpr fun p ↦
        hbound x p p.2.1 (by simpa [Metric.mem_closedBall, dist_zero_right] using p.2.2))
  let W : C(K, ℝ) := ∫ x, v x ∂Q
  have hW (p : K) : W p = ∫ x, gradRem i x p ∂Q :=
    ((ContinuousMap.evalCLM ℝ p).integral_comp_comm hvi).symm
  have hW0 : W z = 0 := by rw [hW]; simp [z, gradRem_zero]
  obtain ⟨δ, hδ, hnear⟩ := Metric.continuousAt_iff.mp W.continuous.continuousAt
    (ε / 3) (by positivity : 0 < ε / 3)
  let r := min 1 (δ / 2)
  have hr : 0 < r := lt_min one_pos (by positivity)
  let H (x : ℝ) := hessianRow x i
  let J : V →L[ℝ] ℝ := ∫ x, H x ∂Q
  have hHm : Measurable H := (hessianRow_continuous i).measurable
  have hHi : Integrable H Q := half_row hQ i
  let G (n : ℕ) : Set Ω :=
    {w | ‖empiricalMean sample v n w - W‖ < ε / 3} ∩
      {w | ‖empiricalMean sample H n w - J‖ < ε / 3}
  have mm {F : Type} [NormedAddCommGroup F] [NormedSpace ℝ F] [MeasurableSpace F]
      [BorelSpace F] [SecondCountableTopology F] {f : ℝ → F}
      (hf : Measurable f) (n : ℕ) : AEMeasurable (empiricalMean sample f n) P := by
    unfold empiricalMean
    exact (Finset.aemeasurable_fun_sum _ fun j _ ↦ hf.comp_aemeasurable
      (sample.law j).aemeasurable).const_smul (n:ℝ)⁻¹
  have hmG (n : ℕ) : NullMeasurableSet (G n) P :=
    (nullMeasurableSet_lt ((mm hv n).sub_const _).norm aemeasurable_const).inter
      (nullMeasurableSet_lt ((mm hHm n).sub_const _).norm aemeasurable_const)
  have hev : ∀ᵐ w ∂P, ∀ᶠ n in atTop, w ∈ G n := by
    filter_upwards [sample.empiricalMean_tendsto_ae hv hvi,
      sample.empiricalMean_tendsto_ae hHm hHi] with w hvw hHw
    filter_upwards [Metric.tendsto_nhds.mp hvw (ε / 3) (by positivity),
      Metric.tendsto_nhds.mp hHw (ε / 3) (by positivity)] with n h1 h2
    exact ⟨by simpa [dist_eq_norm, W] using h1, by simpa [dist_eq_norm, J] using h2⟩
  refine ⟨r, hr, min_le_left _ _, G, nullEvent_failure hmG hev, ?_⟩
  intro n w hw p hp hpR
  by_cases hp0 : p = 0
  · simp [hp0, gradientCoord_zero]
  let p' : K := ⟨p, hp, by
    rw [Metric.mem_closedBall, dist_zero_right]
    exact hpR.trans (min_le_left _ _)⟩
  have hnear' : dist p' z < δ := by
    change dist p (0 : V) < δ
    rw [dist_zero_right]
    exact hpR.trans_lt ((min_le_right _ _).trans_lt (by linarith))
  have hpop := hnear hnear'
  rw [hW0, dist_zero_right] at hpop
  have hV : ‖empiricalMean sample v n w - W‖ < ε / 3 := hw.1
  have hE : ‖(empiricalMean sample v n w - W) p'‖ < ε / 3 :=
    (ContinuousMap.norm_coe_le_norm _ p').trans_lt hV
  have he : (empiricalMean sample v n w - W) p' =
      empiricalMean sample (fun x ↦ gradRem i x p) n w - W p' := by
    let E : C(K, ℝ) →L[ℝ] ℝ := ContinuousMap.evalCLM ℝ p'
    change E (empiricalMean sample v n w - W) = _
    simp only [empiricalMean, map_sub, map_smul, map_sum]
    rfl
  rw [he] at hE
  have hRem : |empiricalMean sample (fun x ↦ gradRem i x p) n w| ≤ 2 * ε / 3 := by
    rw [Real.norm_eq_abs] at hE hpop
    have hh := abs_add_le
      (empiricalMean sample (fun x ↦ gradRem i x p) n w - W p') (W p')
    rw [sub_add_cancel] at hh
    linarith
  have hRow : |(empiricalMean sample H n w - J) p| ≤ ε / 3 * ‖p‖ := by
    rw [← Real.norm_eq_abs]
    exact ((empiricalMean sample H n w - J).le_opNorm p).trans
      (mul_le_mul_of_nonneg_right (le_of_lt hw.2) (norm_nonneg p))
  have hlin : empiricalMean sample (fun x ↦ gradientCoord x p i) n w -
      empiricalMean sample (fun x ↦ score x i) n w - (empiricalMean sample H n w) p =
      ‖p‖ * empiricalMean sample (fun x ↦ gradRem i x p) n w := by
    have hh : ∀ x : ℝ, gradientCoord x p i - score x i - H x p = ‖p‖ * gradRem i x p := by
      intro x
      unfold gradRem H
      field_simp [norm_ne_zero_iff.mpr hp0]
    have he := congrArg (fun f : ℝ → ℝ ↦ empiricalMean sample f n w) (funext hh)
    change empiricalMean sample (fun x ↦ gradientCoord x p i - score x i - H x p) n w =
      empiricalMean sample (fun x ↦ ‖p‖ * gradRem i x p) n w at he
    simp only [empiricalMean, smul_eq_mul, Finset.sum_sub_distrib, ← Finset.mul_sum] at he
    simp only [empiricalMean, smul_eq_mul, smul_apply, sum_apply]
    convert he using 1 <;> ring
  have hR' : |empiricalMean sample (fun x ↦ gradientCoord x p i) n w -
      empiricalMean sample (fun x ↦ score x i) n w - (empiricalMean sample H n w) p| ≤
        (2 * ε / 3) * ‖p‖ := by
    rw [hlin, abs_mul, abs_of_nonneg (norm_nonneg p), mul_comm ‖p‖]
    exact mul_le_mul_of_nonneg_right hRem (norm_nonneg p)
  have hm := abs_add_le
    (empiricalMean sample (fun x ↦ gradientCoord x p i) n w -
      empiricalMean sample (fun x ↦ score x i) n w - (empiricalMean sample H n w) p)
    ((empiricalMean sample H n w - J) p)
  simp only [sub_apply] at hRow hm
  change |_ - _ - J p| ≤ _
  rw [sub_add_sub_cancel] at hm
  exact (hm.trans (add_le_add hR' hRow)).trans_eq (by ring)

/-- Location drops out of the two nuisance equations when the comparator
and the trial use the same location, in particular the random minimum. -/
theorem paired_gradient_event (sample : IIDSample P Q)
    (i : Fin 3) (hi : i = 1 ∨ i = 2) {ε : ℝ} (hε : 0 < ε) :
    ∃ r > (0 : ℝ), r ≤ 1 ∧ ∃ G : ℕ → Set Ω,
      Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w ∈ G n → ∀ p q : V, p ∈ domain → q ∈ domain →
        ‖p‖ ≤ r → ‖q‖ ≤ r → p 0 = q 0 →
        |empiricalMean sample (fun x ↦ gradientCoord x p i) n w -
          empiricalMean sample (fun x ↦ gradientCoord x q i) n w +
          2 * (p 1 - q 1) + (if i = 1 then 2 else 7 / 2) * (p 2 - q 2)| ≤
          ε * (‖p‖ + ‖q‖) := by
  obtain ⟨r, hr, hr1, G, hG, h⟩ := half_gradient_event sample i hε
  refine ⟨r, hr, hr1, G, hG, ?_⟩
  intro n w hw p q hp hq hpr hqr he
  obtain ⟨hp1, hp2⟩ := abs_le.mp (h n w hw p hp hpr)
  obtain ⟨hq1, hq2⟩ := abs_le.mp (h n w hw q hq hqr)
  have hQ := (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  have hm := nuisance_mean hQ (p - q) (by simp [he]) i hi
  rw [map_sub] at hm
  simp only [PiLp.sub_apply] at hm
  exact abs_le.mpr ⟨by linarith, by linarith⟩

#print axioms paired_gradient_event

end Asymptotics.HalfTMin
