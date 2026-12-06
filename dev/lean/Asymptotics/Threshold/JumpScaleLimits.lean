module

public import Asymptotics.Threshold.JumpScale
import all Asymptotics.Threshold.JumpScale
import all Asymptotics.Threshold.JumpReduction
import all Asymptotics.Threshold.JumpJoint
import all Asymptotics.Families.CauchyLocScale
import Mathlib.MeasureTheory.Measure.Lebesgue.Integral
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics
import Mathlib.MeasureTheory.Integral.IntegralEqImproper
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

set_option linter.style.header false

/-! # Monotone scale roots and mixed-rate endpoint limits -/

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Threshold

private theorem halfCauchy_integral_even {μ σ : ℝ} (hσ : 0 < σ)
    (g : ℝ → ℝ) (hg : Measurable g) (heven : ∀ y, g (-y) = g y) :
    (∫ x, g (x-μ) ∂jumpLaw μ (hcauchyDensity μ σ)) =
      ∫ x, g (x-μ) ∂CauchyLocScale.law (WithLp.toLp 2 ![μ,σ]) := by
  let p : CauchyLocScale.Parameter := WithLp.toLp 2 ![μ,σ]
  have hp : p ∈ CauchyLocScale.domain := hσ
  rw [CauchyLocScale.law_integral hp]
  have hden (x : ℝ) : hcauchyDensity μ σ x =
      2 * cauchyPDFReal μ σ.toNNReal x := by
    rw [hcauchyDensity, cauchyPDFReal_def, Real.coe_toNNReal _ hσ.le]
    have hD : 0 < (x-μ)^2+σ^2 := by positivity
    field_simp [Real.pi_ne_zero, hσ.ne', hD.ne']
    ring
  have hm : Measurable (hcauchyDensity μ σ) := by unfold hcauchyDensity; fun_prop
  rw [jumpLaw, integral_withDensity_eq_integral_toReal_smul hm.ennreal_ofReal
    (ae_of_all _ fun x ↦ ENNReal.ofReal_lt_top) _]
  have hnonneg (x : ℝ) : 0 ≤ hcauchyDensity μ σ x := by unfold hcauchyDensity; positivity
  simp_rw [ENNReal.toReal_ofReal (hnonneg _), smul_eq_mul, hden]
  let f (y : ℝ) := cauchyPDFReal 0 σ.toNNReal y * g y
  have hf : Measurable f := by
    dsimp [f]
    exact (measurable_cauchyPDFReal _ _).mul hg
  have hf_even (y : ℝ) : f (-y) = f y := by
    simp [f, heven, cauchyPDFReal_def]
  have hf_abs (y : ℝ) : f |y| = f y := by
    by_cases hy : 0 ≤ y
    · rw [abs_of_nonneg hy]
    · rw [abs_of_nonpos (le_of_not_ge hy), hf_even]
  have hshift (x : ℝ) : cauchyPDFReal μ σ.toNNReal x * g (x-μ) = f (x-μ) := by
    simp [f, cauchyPDFReal_def]
  have he : (volume.restrict (Ioi μ)).map (fun x : ℝ ↦ x-μ) =
      volume.restrict (Ioi 0) := by
    ext u hu
    rw [Measure.map_apply (by fun_prop) hu, Measure.restrict_apply (hu.preimage (by fun_prop)),
      Measure.restrict_apply hu]
    calc
      _ = volume ((fun x : ℝ ↦ x + -μ) ⁻¹' (u ∩ Ioi 0)) := by
        congr 1
        ext x
        change ((x-μ ∈ u) ∧ μ < x) ↔ ((x + -μ ∈ u) ∧ 0 < x + -μ)
        rw [sub_eq_add_neg]
        constructor <;> intro h <;> exact ⟨h.1, by linarith [h.2]⟩
      _ = _ := by
        rw [← Measure.map_apply (by fun_prop) (hu.inter measurableSet_Ioi),
          (measurePreserving_add_right volume (-μ)).map_eq]
  have hmap : (∫ y, f y ∂volume.restrict (Ioi 0)) =
      ∫ x, f (x-μ) ∂volume.restrict (Ioi μ) := by
    rw [← he, integral_map (by fun_prop) hf.aestronglyMeasurable]
  change (∫ x in Ioi μ, 2 * cauchyPDFReal μ σ.toNNReal x * g (x-μ)) =
    ∫ x, cauchyPDFReal μ σ.toNNReal x * g (x-μ)
  simp_rw [mul_assoc, hshift]
  rw [integral_const_mul, ← hmap, integral_sub_right_eq_self]
  simpa only [hf_abs] using (integral_comp_abs (f := f)).symm

/-- First two scale-score moments on the half-Cauchy law, by even reflection
of the full-Cauchy moments. -/
theorem hcauchy_fraction_moments {μ σ : ℝ} (hσ : 0 < σ)
    [IsProbabilityMeasure (jumpLaw μ (hcauchyDensity μ σ))] :
    let U := fun x : ℝ ↦ scaleFraction 1 ((x-μ)^2) (σ^2)
    (∫ x, U x ∂jumpLaw μ (hcauchyDensity μ σ)) = 1/2 ∧
    (∫ x, U x * (1-U x) ∂jumpLaw μ (hcauchyDensity μ σ)) = 1/8 ∧
    Var[U; jumpLaw μ (hcauchyDensity μ σ)] = 1/8 := by
  let Q := jumpLaw μ (hcauchyDensity μ σ)
  let p : CauchyLocScale.Parameter := WithLp.toLp 2 ![μ,σ]
  have hp : p ∈ CauchyLocScale.domain := hσ
  let U := fun x : ℝ ↦ scaleFraction 1 ((x-μ)^2) (σ^2)
  let S := fun y : ℝ ↦ σ⁻¹ - 2*σ*((y^2+σ^2)⁻¹)
  have hS (x : ℝ) : S (x-μ) = CauchyLocScale.score x p 1 := by rfl
  have hSm : Measurable S := by dsimp [S]; fun_prop
  have hSe (y : ℝ) : S (-y) = S y := by simp [S]
  have h0 : (∫ x, S (x-μ) ∂Q) = 0 := by
    rw [halfCauchy_integral_even hσ S hSm hSe]
    simp_rw [hS]
    exact CauchyLocScale.scale_score_mean hp
  have h2 : (∫ x, (S (x-μ))^2 ∂Q) = (2*σ^2)⁻¹ := by
    rw [halfCauchy_integral_even hσ (fun y ↦ (S y)^2) (hSm.pow_const 2) (fun y ↦ by rw [hSe])]
    simp_rw [hS]
    exact CauchyLocScale.scale_score_second hp
  have hU (x : ℝ) : S (x-μ) = (2*U x-1)/σ := by
    dsimp [S,U,scaleFraction]
    have hD : 0 < (x-μ)^2+σ^2 := by positivity
    have hD' : 0 < 1*σ^2+(x-μ)^2 := by positivity
    field_simp [hσ.ne',hD.ne',hD'.ne']
    ring
  have hu_m : Measurable U := by dsimp [U,scaleFraction]; fun_prop
  have hu_b (x : ℝ) := scaleFraction_bounds one_pos (sq_nonneg (x-μ)) (sq_pos_of_pos hσ)
  have hu_lp : MemLp U 2 Q := memLp_of_bounded (a := 0) (b := 1)
    (ae_of_all Q fun x ↦ hu_b x) hu_m.aestronglyMeasurable 2
  have hu_i := hu_lp.integrable (by norm_num)
  have hu2_i := hu_lp.integrable_sq
  have hmean : (∫ x, U x ∂Q) = 1/2 := by
    simp_rw [hU] at h0
    rw [integral_div, integral_sub (hu_i.const_mul _) (integrable_const _), integral_const_mul,
      integral_const, probReal_univ, one_smul] at h0
    exact (by have := (div_eq_zero_iff.mp h0).resolve_right hσ.ne'; linarith)
  have hsecond : (∫ x, U x ^ 2 ∂Q) = 3/8 := by
    simp_rw [hU, div_pow] at h2
    have he (x : ℝ) : (2*U x-1)^2 = 4*U x^2-4*U x+1 := by ring
    simp_rw [he] at h2
    rw [integral_div, integral_add ((show Integrable (fun x ↦ 4*U x^2-4*U x) Q from (hu2_i.const_mul 4).sub (hu_i.const_mul 4))) (integrable_const _),
      integral_sub (hu2_i.const_mul _) (hu_i.const_mul _), integral_const_mul,
      integral_const_mul, integral_const, probReal_univ, one_smul, hmean] at h2
    field_simp at h2
    linarith
  refine ⟨hmean, ?_, ?_⟩
  · change (∫ x, U x*(1-U x) ∂Q) = 1/8
    simp_rw [show ∀ x, U x*(1-U x) = U x-U x^2 from fun x ↦ by ring]
    rw [integral_sub hu_i hu2_i, hmean, hsecond]
    norm_num
  · change Var[U; Q] = 1/8
    rw [variance_eq_sub hu_lp]
    simp only [Pi.pow_apply]
    rw [hmean, hsecond]
    norm_num

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {Q : Measure ℝ}

/-- Continuous binary functions preserve convergence in probability. -/
private theorem scale_measure_binary {A B : ℕ → Ω → ℝ} {a b : ℝ}
    (hA : TendstoInMeasure P A atTop (fun _ ↦ a))
    (hB : TendstoInMeasure P B atTop (fun _ ↦ b))
    {f : ℝ × ℝ → ℝ} (hf : ContinuousAt f (a,b))
    (hm : ∀ n, AEStronglyMeasurable (fun ω ↦ f (A n ω,B n ω)) P) :
    TendstoInMeasure P (fun n ω ↦ f (A n ω,B n ω)) atTop (fun _ ↦ f (a,b)) := by
  apply (exists_seq_tendstoInMeasure_atTop_iff hm).2
  intro ns hns
  obtain ⟨ns',hns',ha⟩ := (hA.comp hns.tendsto_atTop).exists_seq_tendsto_ae
  obtain ⟨ns'',hns'',hb⟩ := (hB.comp (hns.comp hns').tendsto_atTop).exists_seq_tendsto_ae
  refine ⟨ns' ∘ ns'',hns'.comp hns'',?_⟩
  filter_upwards [ha,hb] with ω hωa hωb
  exact hf.tendsto.comp ((hωa.comp hns''.tendsto_atTop).prodMk_nhds hωb)

omit [IsProbabilityMeasure P] in
/-- Vanishing error on a vanishing-probability exceptional event. -/
private theorem scale_measure_congr_bad {A B : ℕ → Ω → ℝ} {a : ℝ}
    (hA : TendstoInMeasure P A atTop (fun _ ↦ a))
    (hbad : Tendsto (fun n ↦ P {ω | A n ω ≠ B n ω}) atTop (𝓝 0)) :
    TendstoInMeasure P B atTop (fun _ ↦ a) := by
  rw [tendstoInMeasure_iff_norm] at hA ⊢
  intro ε hε
  have hh := (hA ε hε).add hbad
  simp only [add_zero] at hh
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hh
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro ω hw
  by_cases h : A n ω = B n ω
  · left
    simpa [h] using hw
  · exact Or.inr h

omit [IsProbabilityMeasure P] in
/-- A deterministic bound shrinking with a consistent input transfers
convergence in probability to zero. -/
private theorem scale_measure_bound {A B : ℕ → Ω → ℝ}
    (hA : TendstoInMeasure P A atTop (fun _ ↦ 0))
    (h : ∀ᶠ n in atTop, ∀ ω, ‖B n ω‖ ≤ ‖A n ω‖) :
    TendstoInMeasure P B atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm] at hA ⊢
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hA ε hε)
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [h] with n hn
  exact measure_mono fun ω hw ↦ by
    simp only [mem_ofPred_eq,sub_zero] at hw ⊢
    exact hw.trans (hn ω)

omit [IsProbabilityMeasure P] in
/-- Multiplication by a tight sequence preserves a vanishing error. -/
private theorem scale_tight_mul_zero {A B : ℕ → Ω → ℝ}
    (hA : BoundedInProbability P A)
    (hB : TendstoInMeasure P B atTop (fun _ ↦ 0)) :
    TendstoInMeasure P (fun n ω ↦ A n ω * B n ω) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm] at hB ⊢
  intro ε hε
  refine tendsto_order.2 ⟨fun z hz ↦ Eventually.of_forall fun _ ↦ hz.trans_le bot_le,?_⟩
  intro η hη
  have hhalf : 0 < η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
  obtain ⟨R,hR,hT⟩ := hA (η/2) hhalf
  have hc : 0 < ε/(R+1) := by positivity
  filter_upwards [hT,(hB _ hc).eventually (Iio_mem_nhds hhalf)] with n hn hb
  calc
    _ ≤ P ({ω | R < ‖A n ω‖} ∪ {ω | ε/(R+1) ≤ ‖B n ω-0‖}) := by
      apply measure_mono
      intro ω hw
      by_contra h
      have ha : ‖A n ω‖ ≤ R := le_of_not_gt (fun ha ↦ h (Or.inl ha))
      have hh : ‖B n ω‖ < ε/(R+1) := by
        apply lt_of_not_ge
        intro hB
        exact h (Or.inr (by simpa using hB))
      have he : ‖A n ω * B n ω‖ < ε := by
        rw [norm_mul]
        calc
          _ ≤ (R+1)*‖B n ω‖ := mul_le_mul_of_nonneg_right (by linarith) (norm_nonneg _)
          _ < ε := by nlinarith [(lt_div_iff₀ (show 0 < R+1 by positivity)).mp hh]
      exact (not_lt_of_ge (by simpa using hw)) he
    _ ≤ _ := measure_union_le _ _
    _ < η/2+η/2 := ENNReal.add_lt_add hn hb
    _ = η := ENNReal.add_halves η

omit [IsProbabilityMeasure P] in
private theorem scale_endpoint_consistent {b : ℕ → Ω → ℝ} {θ : ℝ}
    (hb : BoundedInProbability P (fun (n : ℕ) ω ↦ (n:ℝ)*(b n ω-θ))) :
    TendstoInMeasure P b atTop (fun _ ↦ θ) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun z hz ↦ Eventually.of_forall fun _ ↦ hz.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨R,_,hR⟩ := hb η hη
  have ht : Tendsto (fun n : ℕ ↦ (n:ℝ)) atTop atTop := tendsto_natCast_atTop_atTop
  filter_upwards [hR, ht.eventually (eventually_gt_atTop (R/ε))] with n hn ht
  refine (measure_mono ?_).trans_lt hn
  intro ω hw
  change ε ≤ ‖b n ω-θ‖ at hw
  change R < ‖(n:ℝ)*(b n ω-θ)‖
  rw [norm_mul,Real.norm_of_nonneg (Nat.cast_nonneg _)]
  exact ((div_lt_iff₀ hε).mp ht).trans_le (mul_le_mul_of_nonneg_left hw (Nat.cast_nonneg _))

private theorem scale_plugin_mean (sample : IIDSample P Q) (g : ℝ → ℝ → ℝ)
    {θ : ℝ} {b : ℕ → Ω → ℝ} (hb : TendstoInMeasure P b atTop (fun _ ↦ θ))
    (hbm : ∀ n, AEMeasurable (b n) P) (hg : Measurable (fun p : ℝ × ℝ ↦ g p.1 p.2))
    (hi : Integrable (g θ) Q) {C : ℝ}
    (hC : 0 ≤ C) (hLip : ∀ e x, |g e x-g θ x| ≤ C*|e-θ|) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ (n:ℝ)⁻¹ * ∑ i ∈ Finset.range n,
      g (b n ω) (sample.obs i ω)) atTop (fun _ ↦ ∫ x, g θ x ∂Q) := by
  let A : ℕ → Ω → ℝ := fun (n : ℕ) ω ↦ (n:ℝ)⁻¹ * ∑ i ∈ Finset.range n, g (b n ω) (sample.obs i ω)
  let B := empiricalMean sample (g θ)
  have hgm : Measurable (g θ) := hg.comp (measurable_const.prodMk measurable_id)
  have hAm (n : ℕ) : AEMeasurable (A n) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ hg.comp_aemeasurable
      ((hbm n).prodMk (sample.law i).aemeasurable)).const_mul _
  have hBm (n : ℕ) : AEMeasurable (B n) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ hgm.comp_aemeasurable
      (sample.law i).aemeasurable).const_smul ((n : ℝ)⁻¹)
  have hB : TendstoInMeasure P B atTop (fun _ ↦ ∫ x, g θ x ∂Q) :=
    tendstoInMeasure_of_tendsto_ae (fun n ↦ (hBm n).aestronglyMeasurable)
      (sample.empiricalMean_tendsto_ae hgm hi)
  have hb' : TendstoInMeasure P (fun n ω ↦ C*(b n ω-θ)) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm] at hb ⊢
    intro ε hε
    have h := hb (ε/(C+1)) (by positivity)
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hw
    change ε ≤ ‖C*(b n ω-θ)-0‖ at hw
    simp only [sub_zero,norm_mul,Real.norm_of_nonneg hC] at hw
    change ε/(C+1) ≤ ‖b n ω-θ‖
    apply (div_le_iff₀ (show 0 < C+1 by positivity)).2
    nlinarith [norm_nonneg (b n ω-θ)]
  have hAB : TendstoInMeasure P (fun n ω ↦ A n ω-B n ω) atTop (fun _ ↦ 0) := by
    apply scale_measure_bound hb'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    intro ω
    have hn' : (0:ℝ) < n := Nat.cast_pos.mpr hn
    simp only [A,B,empiricalMean,smul_eq_mul,← mul_sub,← Finset.sum_sub_distrib,norm_mul,
      Real.norm_of_nonneg (inv_nonneg.mpr hn'.le),Real.norm_of_nonneg hC,Real.norm_eq_abs]
    calc
      _ ≤ (n:ℝ)⁻¹ * ∑ i ∈ Finset.range n,
          |g (b n ω) (sample.obs i ω)-g θ (sample.obs i ω)| :=
        mul_le_mul_of_nonneg_left (by simpa only [← Real.norm_eq_abs] using (norm_sum_le
          (Finset.range n) (fun i ↦ g (b n ω) (sample.obs i ω)-g θ (sample.obs i ω)))) (by positivity)
      _ ≤ (n:ℝ)⁻¹ * ∑ _i ∈ Finset.range n, C*|b n ω-θ| :=
        mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun i _ ↦ hLip _ _) (by positivity)
      _ = _ := by simp [Finset.sum_const,nsmul_eq_mul,hn'.ne']
  have h := scale_measure_binary hAB hB (f := fun p ↦ p.1+p.2) (by fun_prop)
    (fun n ↦ (((hAm n).sub (hBm n)).add (hBm n)).aestronglyMeasurable)
  simpa only [sub_add_cancel,zero_add] using h

private theorem fraction_measurable (a t : ℝ) :
    Measurable (fun p : ℝ × ℝ ↦ scaleFraction a ((p.2-p.1)^2) t) := by
  unfold scaleFraction
  fun_prop

private theorem fraction_Lp (a t θ : ℝ) (ha : 0 < a) (ht : 0 < t)
    [IsProbabilityMeasure Q] :
    MemLp (fun x ↦ scaleFraction a ((x-θ)^2) t) 2 Q :=
  memLp_of_bounded (a := 0) (b := 1)
    (ae_of_all Q fun _ ↦ scaleFraction_bounds ha (sq_nonneg _) ht)
    ((fraction_measurable a t).comp (measurable_const.prodMk measurable_id)).aestronglyMeasurable 2

private theorem fraction_secant_product {a z t u : ℝ} (ha : 0 < a) (hz : 0 ≤ z)
    (ht : 0 < t) (hu : 0 ≤ u) :
    scaleFraction a z t - scaleFraction a z u =
      (u-t) * (scaleFraction a z u * (1-scaleFraction a z t)/t) := by
  by_cases h : z = 0
  · simp [h,scaleFraction]
  have h1 : 0 < a*t+z := by positivity
  have h2 : 0 < a*u+z := by have := lt_of_le_of_ne hz (Ne.symm h); positivity
  unfold scaleFraction
  field_simp
  ring

private theorem fraction_nonneg_bounds {a z u : ℝ} (ha : 0 < a) (hz : 0 ≤ z) (hu : 0 ≤ u) :
    0 ≤ scaleFraction a z u ∧ scaleFraction a z u ≤ 1 := by
  by_cases h : u = 0
  · subst u
    by_cases hz' : z = 0
    · simp [hz',scaleFraction]
    · simp [scaleFraction,hz']
  · exact scaleFraction_bounds ha hz (lt_of_le_of_ne hu (Ne.symm h))

private theorem fraction_secant_product_bound {a z t u : ℝ} (ha : 0 < a)
    (hz : 0 ≤ z) (ht : 0 < t) (hu : 0 ≤ u) :
    |scaleFraction a z u * (1-scaleFraction a z t)/t -
      scaleFraction a z t * (1-scaleFraction a z t)/t| ≤ |u-t|/(t*t) := by
  obtain ⟨hv,hv'⟩ := scaleFraction_bounds ha hz ht
  obtain ⟨hw,hw'⟩ := fraction_nonneg_bounds ha hz hu
  have hd : 0 ≤ scaleFraction a z u * (1-scaleFraction a z t) := by positivity
  have hd' : scaleFraction a z u * (1-scaleFraction a z t) ≤ 1 := by nlinarith
  have hdiff : |scaleFraction a z u-scaleFraction a z t| ≤ |u-t|/t := by
    rw [abs_sub_comm, fraction_secant_product ha hz ht hu, abs_mul,
      abs_of_nonneg (div_nonneg hd ht.le), ← mul_div_assoc]
    apply div_le_div_of_nonneg_right _ ht.le
    exact mul_le_of_le_one_right (abs_nonneg _) hd'
  rw [← sub_div,← sub_mul,abs_div,abs_mul,abs_of_pos ht,abs_of_nonneg (by linarith : 0 ≤ 1-scaleFraction a z t)]
  calc
    _ ≤ |scaleFraction a z u-scaleFraction a z t|/t := by
      apply div_le_div_of_nonneg_right _ ht.le
      exact mul_le_of_le_one_right (abs_nonneg _) (by linarith)
    _ ≤ (|u-t|/t)/t := div_le_div_of_nonneg_right hdiff ht.le
    _ = _ := by ring

private theorem scale_score_clt (sample : IIDSample P Q) (g : ℝ → ℝ)
    (hg : Measurable g) (h2 : MemLp g 2 Q) (hm : ∫ x, g x ∂Q = 0) :
    TendstoInDistribution (normalizedScore sample g) atTop id (fun _ ↦ P)
      (gaussianReal 0 Var[g;Q].toNNReal) := by
  let : IsProbabilityMeasure Q := (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  let X : ℕ → Ω → ℝ := fun i ω ↦ g (sample.obs i ω)
  have hmean : (∫ ω, X 0 ω ∂P) = 0 :=
    ((sample.law 0).integral_comp h2.aestronglyMeasurable).trans hm
  have hv : Var[X 0; P] = Var[g; Q] := by
    change Var[g ∘ sample.obs 0; P] = _
    rw [← variance_map hg.aemeasurable (sample.law 0).aemeasurable, (sample.law 0).map_eq]
  have hG : HasLaw (id : ℝ → ℝ) (gaussianReal 0 Var[X 0; P].toNNReal)
      (gaussianReal 0 Var[g;Q].toNNReal) := ⟨measurable_id.aemeasurable, by simp [hv]⟩
  have hc := tendstoInDistribution_inv_sqrt_mul_sum_sub hG ((sample.law 0).memLp_comp h2)
    (sample.independent.comp (fun _ ↦ g) (fun _ ↦ hg))
    (fun i ↦ (sample.identDistrib i 0).comp hg)
  change TendstoInDistribution
    (fun (n : ℕ) ω ↦ (Real.sqrt n)⁻¹ * (∑ k ∈ Finset.range n, X k ω -
      (n : ℝ) * (∫ ω, X 0 ω ∂P))) atTop id (fun _ ↦ P) _ at hc
  rw [hmean] at hc
  refine hc.congr (fun n ↦ ae_of_all P fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp [normalizedScore,X,smul_eq_mul]

private theorem general_fraction_measurable (r : ℝ → ℝ) (hr : Measurable r) (a t : ℝ) :
    Measurable (fun p : ℝ × ℝ ↦ scaleFraction a (r (p.2-p.1)) t) := by
  unfold scaleFraction
  fun_prop

private theorem general_fraction_Lp (r : ℝ → ℝ) (hr : Measurable r) (hr0 : ∀ x, 0 ≤ r x)
    (a t θ : ℝ) (ha : 0 < a) (ht : 0 < t) [IsProbabilityMeasure Q] :
    MemLp (fun x ↦ scaleFraction a (r (x-θ)) t) 2 Q :=
  memLp_of_bounded (a := 0) (b := 1)
    (ae_of_all Q fun _ ↦ scaleFraction_bounds ha (hr0 _) ht)
    ((general_fraction_measurable r hr a t).comp (measurable_const.prodMk measurable_id)).aestronglyMeasurable 2

private theorem general_fraction_crossing (r : ℝ → ℝ) (hr : Measurable r)
    (hr0 : ∀ x, 0 ≤ r x) {a t l θ : ℝ} (ha : 0 < a) (ht : 0 < t) (hl : 0 < l)
    (hlt : l < t) [IsProbabilityMeasure Q] (hpos : ∀ᵐ x ∂Q, 0 < r (x-θ)) :
    (∫ x, scaleFraction a (r (x-θ)) t ∂Q) <
      ∫ x, scaleFraction a (r (x-θ)) l ∂Q := by
  have hi := (general_fraction_Lp (Q:=Q) r hr hr0 a t θ ha ht).integrable (by norm_num)
  have hj := (general_fraction_Lp (Q:=Q) r hr hr0 a l θ ha hl).integrable (by norm_num)
  have h : ∀ᵐ x ∂Q, 0 < scaleFraction a (r (x-θ)) l -
      scaleFraction a (r (x-θ)) t := by
    filter_upwards [hpos] with x hx
    exact sub_pos.mpr (scaleFraction_strict ha hx hl hlt)
  have hI : 0 < ∫ x, scaleFraction a (r (x-θ)) l - scaleFraction a (r (x-θ)) t ∂Q := by
    apply (integral_pos_iff_support_of_nonneg_ae (h.mono fun x hx ↦ hx.le) (hj.sub hi)).2
    have he : Function.support (fun x ↦ scaleFraction a (r (x-θ)) l -
      scaleFraction a (r (x-θ)) t) =ᵐ[Q] univ :=
      ae_eq_univ.mpr (h.mono fun x hx ↦ hx.ne')
    rw [measure_congr he,measure_univ]
    norm_num
  rw [integral_sub hj hi] at hI
  linarith

private theorem general_fraction_plugin_mean (r : ℝ → ℝ) (hr : Measurable r)
    (hr0 : ∀ x, 0 ≤ r x) (sample : IIDSample P Q)
    {a t θ : ℝ} (ha : 0 < a) (ht : 0 < t)
    {b : ℕ → Ω → ℝ} (hb : TendstoInMeasure P b atTop (fun _ ↦ θ))
    (hbm : ∀ n, AEMeasurable (b n) P) {L : ℝ} (hL : 0 ≤ L)
    (hLip : ∀ e x, |scaleFraction a (r (x-e)) t-scaleFraction a (r (x-θ)) t| ≤ L * |e-θ|) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ (n:ℝ)⁻¹ * ∑ i ∈ Finset.range n,
      scaleFraction a (r (sample.obs i ω-b n ω)) t)
      atTop (fun _ ↦ ∫ x, scaleFraction a (r (x-θ)) t ∂Q) := by
  let : IsProbabilityMeasure Q := (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  exact scale_plugin_mean sample (fun e x ↦ scaleFraction a (r (x-e)) t) hb hbm
    (general_fraction_measurable r hr a t)
    ((general_fraction_Lp r hr hr0 a t θ ha ht).integrable (by norm_num)) hL hLip

private theorem general_fraction_product_plugin_mean (r : ℝ → ℝ) (hr : Measurable r)
    (hr0 : ∀ x, 0 ≤ r x) (sample : IIDSample P Q)
    {a t θ : ℝ} (ha : 0 < a) (ht : 0 < t)
    {b : ℕ → Ω → ℝ} (hb : TendstoInMeasure P b atTop (fun _ ↦ θ))
    (hbm : ∀ n, AEMeasurable (b n) P) {L : ℝ} (hL : 0 ≤ L)
    (hLip : ∀ e x, |scaleFraction a (r (x-e)) t-scaleFraction a (r (x-θ)) t| ≤ L * |e-θ|) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ (n:ℝ)⁻¹ * ∑ i ∈ Finset.range n,
      scaleFraction a (r (sample.obs i ω-b n ω)) t *
      (1-scaleFraction a (r (sample.obs i ω-b n ω)) t)/t)
      atTop (fun _ ↦ ∫ x, scaleFraction a (r (x-θ)) t *
        (1-scaleFraction a (r (x-θ)) t)/t ∂Q) := by
  let : IsProbabilityMeasure Q := (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  let g := fun e x ↦ scaleFraction a (r (x-e)) t
  have hm : Measurable (fun p : ℝ × ℝ ↦ g p.1 p.2*(1-g p.1 p.2)/t) :=
    ((general_fraction_measurable r hr a t).mul (measurable_const.sub
      (general_fraction_measurable r hr a t))).div_const _
  have hLp := general_fraction_Lp (Q:=Q) r hr hr0 a t θ ha ht
  have hi : Integrable (fun x ↦ g θ x*(1-g θ x)/t) Q := by
    have h := (hLp.integrable (by norm_num)).sub hLp.integrable_sq
    convert h.div_const t using 1
    ext x
    dsimp [g]
    ring
  apply scale_plugin_mean sample (fun e x ↦ g e x*(1-g e x)/t) hb hbm hm hi
    (C := L/t) (by positivity)
  intro e x
  let A := g e x
  let B := g θ x
  have hA : 0 ≤ A ∧ A ≤ 1 := scaleFraction_bounds ha (hr0 _) ht
  have hB : 0 ≤ B ∧ B ≤ 1 := scaleFraction_bounds ha (hr0 _) ht
  have hh : |1-A-B| ≤ 1 := abs_le.mpr ⟨by linarith [hA.2,hB.2],by linarith [hA.1,hB.1]⟩
  change |A*(1-A)/t-B*(1-B)/t| ≤ L/t * |e-θ|
  rw [← sub_div,show A*(1-A)-B*(1-B) = (A-B)*(1-A-B) by ring,
    abs_div,abs_mul,abs_of_pos ht]
  calc
    _ ≤ |A-B|/t := div_le_div_of_nonneg_right
      (mul_le_of_le_one_right (abs_nonneg _) hh) ht.le
    _ ≤ (L * |e-θ|)/t := div_le_div_of_nonneg_right (hLip e x) ht.le
    _ = _ := by ring

/-- Monotone scale-root expansion in a positive chart. Both the squared
scale for half-t and the original scale for Pareto II are instances. -/
theorem scale_chart_root_linearization (sample : IIDSample P Q)
    (res : ℝ → ℝ) (hres : Measurable res) (hres0 : ∀ x, 0 ≤ res x)
    (chart invchart factor : ℝ → ℝ)
    (hcchart : Continuous chart) (hc_inv : Continuous invchart) (hfactor : Continuous factor)
    (hchart0 : ∀ s, 0 ≤ chart s) (hchart_pos : ∀ s > 0, 0 < chart s)
    (hinv : ∀ s > 0, invchart (chart s) = s)
    {a σ θ c d : ℝ} (ha : 0 < a) (hσ : 0 < σ) (hd : 0 < d)
    (hfactor_pos : 0 < factor σ)
    (hchart_diff : ∀ s > 0, chart s-chart σ = (s-σ)*factor s)
    (hLip : ∀ t > 0, ∃ L ≥ 0, ∀ e x,
      |scaleFraction a (res (x-e)) t-scaleFraction a (res (x-θ)) t| ≤ L*|e-θ|)
    (b : ℕ → Ω → ℝ) (hbm : ∀ n, AEMeasurable (b n) P)
    (hb : BoundedInProbability P (fun (n : ℕ) ω ↦ (n:ℝ)*(b n ω-θ)))
    (m : EstimatorSequence Ω ℝ)
    (hpos : ∀ᵐ x ∂Q, 0 < res (x-θ))
    (hmean : (∫ x, scaleFraction a (res (x-θ)) (chart σ) ∂Q) = c)
    (hmom : (∫ x, scaleFraction a (res (x-θ)) (chart σ) *
      (1-scaleFraction a (res (x-θ)) (chart σ)) ∂Q) = d)
    (hroot : Tendsto (fun n ↦ P {ω | ¬ (0 < m.estimate n ω ∧
      (∑ i ∈ Finset.range n, scaleFraction a (res (sample.obs i ω-b n ω))
        (chart (m.estimate n ω))) = (n:ℝ)*c)}) atTop (𝓝 0)) :
    Consistent P m.estimate σ ∧
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample (fun x ↦ ((d/(chart σ))*factor σ)⁻¹ *
        (scaleFraction a (res (x-θ)) (chart σ)-c)) n ω) atTop (fun _ ↦ 0) := by
  let : IsProbabilityMeasure Q := (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  let t := chart σ
  have ht : 0 < t := hchart_pos σ hσ
  obtain ⟨L,hL,hLipT⟩ := hLip t ht
  let M := m.estimate
  let u : ℕ → Ω → ℝ := fun n ω ↦ chart (M n ω)
  let z : (n : ℕ) → Ω → Fin n → ℝ := fun n ω i ↦ res (sample.obs i ω-b n ω)
  let v (n : ℕ) (ω : Ω) (i : ℕ) (s : ℝ) := scaleFraction a (res (sample.obs i ω-b n ω)) s
  have hbcons := scale_endpoint_consistent hb
  have hroot' : Tendsto (fun n ↦ P {ω | ¬ (0 < u n ω ∧
      (∀ i, 0 ≤ z n ω i) ∧ (∑ i, scaleFraction a (z n ω i) (u n ω)) = (n:ℝ)*c)})
        atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hroot
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hw hm
    apply hw
    refine ⟨hchart_pos _ hm.1,fun i ↦ hres0 _,?_⟩
    rw [← hm.2]
    exact Fin.sum_univ_eq_sum_range (fun i ↦ scaleFraction a (res (sample.obs i ω-b n ω)) (u n ω)) n
  have huc : Consistent P u t := by
    apply scale_root_consistency_of_signs z u ha ht hroot'
    · intro l hl hlt
      refine ⟨∫ x, scaleFraction a (res (x-θ)) l ∂Q,?_,?_⟩
      · rw [← hmean]
        exact general_fraction_crossing res hres hres0 ha ht hl hlt hpos
      · obtain ⟨L',hL',hLip'⟩ := hLip l hl
        have h := general_fraction_plugin_mean res hres hres0 sample ha hl hbcons hbm hL' hLip'
        convert h using 2 with n
        ext ω
        rw [div_eq_inv_mul]
        congr 1
        exact Fin.sum_univ_eq_sum_range (fun i ↦ v n ω i l) n
    · intro r hr
      refine ⟨∫ x, scaleFraction a (res (x-θ)) r ∂Q,?_,?_⟩
      · rw [← hmean]
        exact general_fraction_crossing res hres hres0 ha (ht.trans hr) ht hr hpos
      · obtain ⟨L',hL',hLip'⟩ := hLip r (ht.trans hr)
        have h := general_fraction_plugin_mean res hres hres0 sample ha (ht.trans hr) hbcons hbm hL' hLip'
        convert h using 2 with n
        ext ω
        rw [div_eq_inv_mul]
        congr 1
        exact Fin.sum_univ_eq_sum_range (fun i ↦ v n ω i r) n
  have hum (n : ℕ) : AEMeasurable (u n) P := hcchart.measurable.comp_aemeasurable (m.measurable_estimate n).aemeasurable
  have hMc : Consistent P M σ := by
    have h := scale_measure_binary huc huc (f := fun p ↦ invchart p.1)
      (hc_inv.comp continuous_fst).continuousAt
      (fun n ↦ (hc_inv.measurable.comp_aemeasurable (hum n)).aestronglyMeasurable)
    rw [show invchart t = σ from hinv σ hσ] at h
    apply scale_measure_congr_bad h
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hroot
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hw hh
    exact hw (hinv _ hh.1)
  let D : ℕ → Ω → ℝ := fun n ω ↦ (n:ℝ)⁻¹ * ∑ i ∈ Finset.range n,
    v n ω i (u n ω)*(1-v n ω i t)/t
  let W : ℕ → Ω → ℝ := fun n ω ↦ (n:ℝ)⁻¹ * ∑ i ∈ Finset.range n,
    v n ω i t*(1-v n ω i t)/t
  have hv (n i : ℕ) : AEMeasurable (fun ω ↦ v n ω i t) P :=
    (general_fraction_measurable res hres a t).comp_aemeasurable ((hbm n).prodMk (sample.law i).aemeasurable)
  have hvu (n i : ℕ) : AEMeasurable (fun ω ↦ v n ω i (u n ω)) P := by
    have hz' := hres.comp_aemeasurable ((sample.law i).aemeasurable.sub (hbm n))
    unfold v scaleFraction
    exact hz'.div (((hum n).const_mul a).add hz')
  have hDm (n : ℕ) : AEMeasurable (D n) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦
      ((hvu n i).mul (aemeasurable_const.sub (hv n i))).div_const t).const_mul _
  have hWm (n : ℕ) : AEMeasurable (W n) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦
      ((hv n i).mul (aemeasurable_const.sub (hv n i))).div_const t).const_mul _
  have hW : TendstoInMeasure P W atTop (fun _ ↦ d/t) := by
    have h := general_fraction_product_plugin_mean res hres hres0 sample ha ht hbcons hbm hL hLipT
    rw [integral_div,hmom] at h
    exact h
  have hdt : TendstoInMeasure P (fun n ω ↦ (u n ω-t)/(t*t)) atTop (fun _ ↦ 0) := by
    have h := scale_measure_binary huc huc (f := fun p ↦ (p.1-t)/(t*t)) (by fun_prop)
      (fun n ↦ (((hum n).sub_const t).div_const _).aestronglyMeasurable)
    simpa using h
  have hDW : TendstoInMeasure P (fun n ω ↦ D n ω-W n ω) atTop (fun _ ↦ 0) := by
    apply scale_measure_bound hdt
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    intro ω
    have hn' : (0:ℝ) < n := Nat.cast_pos.mpr hn
    simp only [D,W,← mul_sub,← Finset.sum_sub_distrib,norm_mul,
      Real.norm_of_nonneg (inv_nonneg.mpr hn'.le),Real.norm_eq_abs,abs_div,
      abs_of_pos (mul_pos ht ht)]
    calc
      _ ≤ (n:ℝ)⁻¹ * ∑ i ∈ Finset.range n,
          |v n ω i (u n ω)*(1-v n ω i t)/t-v n ω i t*(1-v n ω i t)/t| :=
        mul_le_mul_of_nonneg_left (by simpa only [← Real.norm_eq_abs] using
          (norm_sum_le (Finset.range n) (fun i ↦
            v n ω i (u n ω)*(1-v n ω i t)/t-v n ω i t*(1-v n ω i t)/t))) (by positivity)
      _ ≤ (n:ℝ)⁻¹ * ∑ _i ∈ Finset.range n, |u n ω-t|/(t*t) :=
        mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun i _ ↦
          fraction_secant_product_bound ha (hres0 _) ht (hchart0 _)) (by positivity)
      _ = _ := by simp [Finset.sum_const,nsmul_eq_mul,hn'.ne']
  have hD : TendstoInMeasure P D atTop (fun _ ↦ d/t) := by
    have h := scale_measure_binary hDW hW (f := fun p ↦ p.1+p.2) (by fun_prop)
      (fun n ↦ (((hDm n).sub (hWm n)).add (hWm n)).aestronglyMeasurable)
    simpa only [sub_add_cancel,zero_add] using h
  let C : ℕ → Ω → ℝ := fun n ω ↦ D n ω*factor (M n ω)
  let C0 := (d/t)*factor σ
  have hC0 : 0 < C0 := by dsimp [C0]; positivity
  have hCm (n : ℕ) : AEMeasurable (C n) P :=
    (hDm n).mul (hfactor.measurable.comp_aemeasurable (m.measurable_estimate n).aemeasurable)
  have hC : TendstoInMeasure P C atTop (fun _ ↦ C0) :=
    scale_measure_binary hD hMc (f := fun p ↦ p.1*factor p.2) (by fun_prop)
      (fun n ↦ (hCm n).aestronglyMeasurable)
  let K : ℕ → Ω → ℝ := fun n ω ↦ (C n ω)⁻¹
  let K0 := C0⁻¹
  have hK : TendstoInMeasure P K atTop (fun _ ↦ K0) := by
    have h := scale_measure_binary hC hC (f := fun p ↦ p.1⁻¹)
      (continuousAt_fst.inv₀ hC0.ne') (fun n ↦ (hCm n).inv.aestronglyMeasurable)
    exact h
  have hKm (n : ℕ) : AEMeasurable (K n) P := (hCm n).inv
  let g : ℝ → ℝ := fun x ↦ scaleFraction a (res (x-θ)) t-c
  let B := normalizedScore sample g
  let A : ℕ → Ω → ℝ := fun n ω ↦ (Real.sqrt (n:ℝ))⁻¹ * ∑ i ∈ Finset.range n,
    (v n ω i t-scaleFraction a (res (sample.obs i ω-θ)) t)
  have hgm : Measurable g := ((general_fraction_measurable res hres a t).comp
    (measurable_const.prodMk measurable_id)).sub_const _
  have hLp := (general_fraction_Lp (Q:=Q) res hres hres0 a t θ ha ht).sub (memLp_const c)
  have hg0 : ∫ x, g x ∂Q = 0 := by
    dsimp [g]
    rw [integral_sub ((general_fraction_Lp (Q:=Q) res hres hres0 a t θ ha ht).integrable (by norm_num))
      (integrable_const _),hmean]
    simp
  have hBt := boundedInProbability_of_limit (scale_score_clt sample g hgm hLp hg0)
  have hBm (n : ℕ) : AEMeasurable (B n) P := by
    unfold B normalizedScore
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hgm.comp_aemeasurable
      (sample.law i).aemeasurable).const_smul ((Real.sqrt (n:ℝ))⁻¹)
  have hAm (n : ℕ) : AEMeasurable (A n) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ (hv n i).sub
      (((general_fraction_measurable res hres a t).comp (measurable_const.prodMk measurable_id)).comp_aemeasurable
        (sample.law i).aemeasurable)).const_mul _
  have hA : TendstoInMeasure P A atTop (fun _ ↦ 0) := by
    have h := jump_score_perturbation sample (fun e x ↦ scaleFraction a (res (x-e)) t)
      θ b (fun _ ↦ L) measurable_const (integrable_const _) (fun _ ↦ hL)
      (fun x e ↦ by rw [Real.norm_eq_abs,mul_comm]; exact hLipT e x) hb
    simpa only [A,v,smul_eq_mul] using h
  have hKdiff : TendstoInMeasure P (fun n ω ↦ K n ω-K0) atTop (fun _ ↦ 0) := by
    have h := scale_measure_binary hK hK (f := fun p ↦ p.1-K0) (by fun_prop)
      (fun n ↦ ((hKm n).sub_const K0).aestronglyMeasurable)
    simpa using h
  have hE1 := scale_tight_mul_zero hBt hKdiff
  have hE2 := scale_measure_binary hK hA (f := fun p ↦ p.1*p.2) (by fun_prop)
    (fun n ↦ ((hKm n).mul (hAm n)).aestronglyMeasurable)
  simp only [mul_zero] at hE2
  have hE := scale_measure_binary hE1 hE2 (f := fun p ↦ p.1+p.2) (by fun_prop)
    (fun n ↦ (((hBm n).mul ((hKm n).sub_const K0)).add
      ((hKm n).mul (hAm n))).aestronglyMeasurable)
  simp only [add_zero] at hE
  have hCbad : Tendsto (fun n ↦ P {ω | C n ω = 0}) atTop (𝓝 0) := by
    have h := (tendstoInMeasure_iff_norm.mp hC) C0 hC0
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hw
    change C n ω = 0 at hw
    change C0 ≤ ‖C n ω-C0‖
    rw [hw,zero_sub,norm_neg,Real.norm_of_nonneg hC0.le]
  refine ⟨hMc,?_⟩
  apply scale_measure_congr_bad hE
  have hbad := hroot.add hCbad
  simp only [add_zero] at hbad
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hbad
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro ω hw
  by_contra hh
  have hr : 0 < M n ω ∧ (∑ i ∈ Finset.range n, v n ω i (u n ω)) = (n:ℝ)*c :=
    not_not.mp (fun h ↦ hh (Or.inl h))
  have hCne : C n ω ≠ 0 := fun h ↦ hh (Or.inr h)
  have hsum : (∑ i ∈ Finset.range n, v n ω i t)- (n:ℝ)*c =
      (u n ω-t)* ∑ i ∈ Finset.range n, v n ω i (u n ω)*(1-v n ω i t)/t := by
    rw [← hr.2,← Finset.sum_sub_distrib,Finset.mul_sum]
    exact Finset.sum_congr rfl fun i _ ↦ fraction_secant_product ha (hres0 _) ht (hchart0 _)
  have hn' : (0:ℝ) < n := Nat.cast_pos.mpr hn
  have hsn := Real.sqrt_pos.mpr hn'
  have hAB : B n ω+A n ω = (Real.sqrt (n:ℝ))⁻¹ *
      ((∑ i ∈ Finset.range n, v n ω i t)-(n:ℝ)*c) := by
    simp only [B,A,g,normalizedScore,smul_eq_mul,Finset.sum_sub_distrib,
      Finset.sum_const,Finset.card_range,nsmul_eq_mul]
    ring
  have hlin : rootNError M σ n ω = K n ω*(B n ω+A n ω) := by
    rw [hAB,hsum]
    have hc : C n ω = (n:ℝ)⁻¹ * (∑ i ∈ Finset.range n,
      v n ω i (u n ω)*(1-v n ω i t)/t)*factor (M n ω) := rfl
    rw [rootNError,smul_eq_mul]
    change _ = (C n ω)⁻¹ * _
    have hsq := Real.sq_sqrt hn'.le
    have he : Real.sqrt n*(M n ω-σ)*C n ω =
      (Real.sqrt (n:ℝ))⁻¹ * ((u n ω-t)*∑ i ∈ Finset.range n,
        v n ω i (u n ω)*(1-v n ω i t)/t) := by
      rw [hc,show u n ω-t = (M n ω-σ)*factor (M n ω) from hchart_diff _ hr.1]
      have hcoef : Real.sqrt (n:ℝ)*(n:ℝ)⁻¹ = (Real.sqrt (n:ℝ))⁻¹ := by
        field_simp
        exact hsq
      calc
        _ = (Real.sqrt (n:ℝ)*(n:ℝ)⁻¹) * ((M n ω-σ)*factor (M n ω) *
          ∑ i ∈ Finset.range n, v n ω i (u n ω)*(1-v n ω i t)/t) := by ring
        _ = _ := by rw [hcoef]
    calc
      _ = (C n ω)⁻¹ * (Real.sqrt n*(M n ω-σ)*C n ω) := by field_simp
      _ = _ := by rw [he]
  have hscore : normalizedScore sample (fun x ↦ K0*g x) n ω = K0*B n ω := by
    simp only [B,normalizedScore,smul_eq_mul,← Finset.mul_sum]
    ring
  apply hw
  change B n ω*(K n ω-K0)+K n ω*A n ω =
    rootNError M σ n ω-normalizedScore sample (fun x ↦ K0*g x) n ω
  rw [hlin,hscore]
  ring

/-- The squared-scale monotone root has the same influence expansion at
a known endpoint or at any rate-n tight plug-in endpoint. -/
theorem squared_scale_root_linearization (sample : IIDSample P Q)
    {a σ θ c d : ℝ} (ha : 0 < a) (hσ : 0 < σ) (hd : 0 < d)
    (b : ℕ → Ω → ℝ) (hbm : ∀ n, AEMeasurable (b n) P)
    (hb : BoundedInProbability P (fun (n : ℕ) ω ↦ (n:ℝ)*(b n ω-θ)))
    (m : EstimatorSequence Ω ℝ)
    (hpos : ∀ᵐ x ∂Q, x ≠ θ)
    (hmean : (∫ x, scaleFraction a ((x-θ)^2) (σ^2) ∂Q) = c)
    (hmom : (∫ x, scaleFraction a ((x-θ)^2) (σ^2) *
      (1-scaleFraction a ((x-θ)^2) (σ^2)) ∂Q) = d)
    (hroot : Tendsto (fun n ↦ P {ω | ¬ (0 < m.estimate n ω ∧
      (∑ i ∈ Finset.range n, scaleFraction a ((sample.obs i ω-b n ω)^2)
        ((m.estimate n ω)^2)) = (n:ℝ)*c)}) atTop (𝓝 0)) :
    Consistent P m.estimate σ ∧
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample (fun x ↦ (σ/(2*d)) *
        (scaleFraction a ((x-θ)^2) (σ^2)-c)) n ω) atTop (fun _ ↦ 0) := by
  have h := scale_chart_root_linearization sample (fun y ↦ y^2) (by fun_prop) (fun _ ↦ sq_nonneg _)
    (fun s ↦ s^2) Real.sqrt (fun s ↦ s+σ) (by fun_prop) Real.continuous_sqrt (by fun_prop)
    (fun _ ↦ sq_nonneg _) (fun _ hs ↦ sq_pos_of_pos hs)
    (fun s hs ↦ Real.sqrt_sq hs.le) ha hσ hd (by positivity)
    (fun s _ ↦ by ring)
    (fun t ht ↦ ⟨2*(1+(a*t)⁻¹),by positivity,fun e x ↦ by
      have h := scaleFraction_squared_lipschitz (y:=x-e) (v:=x-θ) ha ht
      rw [show x-e-(x-θ) = -(e-θ) by ring,abs_neg,mul_comm] at h
      exact h⟩)
    b hbm hb m (hpos.mono fun x hx ↦ sq_pos_of_ne_zero (sub_ne_zero.mpr hx)) hmean hmom hroot
  have he : ((d/σ^2)*(σ+σ))⁻¹ = σ/(2*d) := by field_simp; ring
  simpa only [he] using h

omit [IsProbabilityMeasure P] in
/-- Finite-sample maximization implies the held-shape scale equation
with probability tending to one, at any specified endpoint sequence. -/
theorem squared_scale_root_of_max {a k : ℝ} (ha : 0 < a) (hk : 0 < k)
    (sample : IIDSample P Q) (b : ℕ → Ω → ℝ) (m : EstimatorSequence Ω ℝ)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ Ioi 0 ∧
      IsMaxOn (fun s ↦ ∑ i ∈ Finset.range n, (-Real.log s -
        k*Real.log (1+(sample.obs i ω-b n ω)^2/(a*s^2)))) (Ioi 0) (m.estimate n ω))})
      atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | ¬ (0 < m.estimate n ω ∧
      (∑ i ∈ Finset.range n, scaleFraction a ((sample.obs i ω-b n ω)^2)
        ((m.estimate n ω)^2)) = (n:ℝ)*(1/(2*k)))}) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hw hm
  apply hw
  refine ⟨hm.1,?_⟩
  have h := scaleFraction_max_root (Finset.range n) (fun i ↦ (sample.obs i ω-b n ω)^2)
    (a:=a) (k:=k) (s:=m.estimate n ω) 2 ha hm.1 (fun i _ ↦ sq_nonneg _) hm.2
  simp only [Nat.cast_ofNat,Finset.card_range] at h
  have hk' : 0 < 2*k := by positivity
  -- Rewrite the root as a quotient by the positive multiplier.
  rw [mul_one_div]
  apply (eq_div_iff hk'.ne').2
  nlinarith

/-- Half-Cauchy scale consistency and influence expansion at either a fixed
endpoint or a rate-n tight plug-in endpoint. -/
theorem hcauchy_scale_linearization {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hcauchyDensity μ σ)))
    (b : ℕ → Ω → ℝ) (hbm : ∀ n, AEMeasurable (b n) P)
    (hb : BoundedInProbability P (fun (n : ℕ) ω ↦ (n:ℝ)*(b n ω-μ)))
    (m : EstimatorSequence Ω ℝ)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ Ioi 0 ∧
      IsMaxOn (fun s ↦ ∑ i ∈ Finset.range n, (-Real.log s -
        Real.log (1+(sample.obs i ω-b n ω)^2/s^2))) (Ioi 0) (m.estimate n ω))})
      atTop (𝓝 0)) :
    Consistent P m.estimate σ ∧ TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample (fun x ↦ 4*σ*(scaleFraction 1 ((x-μ)^2) (σ^2)-1/2)) n ω)
      atTop (fun _ ↦ 0) := by
  let : IsProbabilityMeasure (jumpLaw μ (hcauchyDensity μ σ)) :=
    (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  let : NullSingletonClass (jumpLaw μ (hcauchyDensity μ σ)) := by unfold jumpLaw; infer_instance
  obtain ⟨hmean,hmom,_⟩ := hcauchy_fraction_moments (μ:=μ) hσ
  have hroot := squared_scale_root_of_max (a:=1) (k:=1) one_pos one_pos sample b m
    (by simpa using hmax)
  have h := squared_scale_root_linearization sample one_pos hσ (d:=1/8) (by norm_num)
    b hbm hb m ((jumpLaw μ (hcauchyDensity μ σ)).ae_ne μ) hmean hmom
    (by norm_num at hroot ⊢; exact hroot)
  have he : σ/(2*(1/8:ℝ)) = 4*σ := by ring
  simpa only [he] using h

/-- Half-Cauchy joint limit, in the location and reported scale chart. -/
theorem hcauchy_joint_limit {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hcauchyDensity μ σ)))
    (m : EstimatorSequence Ω ℝ)
    (hmax : JumpMaximizes sample
      (fun y s ↦ -Real.log s - Real.log (1+y^2/s^2)) (Ioi 0) m) :
    let := isProbabilityMeasure_expMeasure (show 0 < 2/(Real.pi*σ) by positivity)
    Consistent P m.estimate σ ∧
      TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ)*(sampleMin sample n ω-μ),
        rootNError m.estimate σ n ω)) atTop id (fun _ ↦ P)
        ((expMeasure (2/(Real.pi*σ))).prod (gaussianReal 0 (2*σ^2).toNNReal)) := by
  let : IsProbabilityMeasure (jumpLaw μ (hcauchyDensity μ σ)) :=
    (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  let := isProbabilityMeasure_expMeasure (show 0 < 2/(Real.pi*σ) by positivity)
  obtain ⟨_,hexp⟩ := hcauchy_scale_linearization hσ sample (sampleMin sample)
    (aemeasurable_sampleMin sample) (boundedInProbability_of_limit (hcauchy_endpoint_limit hσ sample)) m hmax
  let U := fun x : ℝ ↦ scaleFraction 1 ((x-μ)^2) (σ^2)
  let g := fun x ↦ 4*σ*(U x-1/2)
  let law := jumpLaw μ (hcauchyDensity μ σ)
  obtain ⟨hmean,_,hvar⟩ := hcauchy_fraction_moments (μ:=μ) hσ
  have hLp := fraction_Lp (Q:=law) 1 (σ^2) μ one_pos (sq_pos_of_pos hσ)
  have hg : Measurable g := by dsimp [g,U,scaleFraction]; fun_prop
  have hgLp : MemLp g 2 law := (hLp.sub (memLp_const _)).const_mul _
  have hgmean : (∫ x, g x ∂law) = 0 := by
    dsimp [g]
    rw [integral_const_mul,integral_sub (hLp.integrable (by norm_num)) (integrable_const _),hmean]
    simp
  have hgvar : Var[g;law] = 2*σ^2 := by
    dsimp [g]
    rw [variance_const_mul,variance_sub_const hLp.aestronglyMeasurable,hvar]
    ring
  have hslope : Tendsto (fun s : ℝ ↦ cdf law (μ+s)/s) (𝓝[>] 0) (𝓝 (2/(Real.pi*σ))) := by
    have hc : Continuous (hcauchyDensity μ σ) := by
      unfold hcauchyDensity
      apply continuous_const.div (by fun_prop)
      intro x
      positivity
    have h := jump_density_slope hc (by intro x; unfold hcauchyDensity; positivity) (θ:=μ)
    simpa [hcauchyDensity] using h
  have h := jump_scalar_influence_joint sample (by positivity) hslope g hg hgLp hgmean m hexp
  rw [hgvar] at h
  exact h

/-- The held-shape half-t rational fraction moments, obtained by
integrating derivatives of residual times density and residual times
density times the fraction. No tail moment of the residual is needed. -/
theorem ht_fraction_moments {μ σ ν : ℝ} (hσ : 0 < σ) (hν : 0 < ν)
    [IsProbabilityMeasure (jumpLaw μ (htDensity μ σ ν))] :
    let U := fun x : ℝ ↦ scaleFraction ν ((x-μ)^2) (σ^2)
    (∫ x, U x ∂jumpLaw μ (htDensity μ σ ν)) = 1/(ν+1) ∧
    (∫ x, U x*(1-U x) ∂jumpLaw μ (htDensity μ σ ν)) = ν/((ν+1)*(ν+3)) ∧
    Var[U; jumpLaw μ (htDensity μ σ ν)] = 2*ν/((ν+1)^2*(ν+3)) := by
  let Q := jumpLaw μ (htDensity μ σ ν)
  let A := ν*σ^2
  have hA : 0 < A := by positivity
  let C := 2*Real.Gamma ((ν+1)/2)/(Real.Gamma (ν/2)*Real.sqrt (ν*Real.pi)*σ)
  have hC : 0 < C := by dsimp [C]; positivity
  let p := -(ν+1)/2
  have hp : p < 0 := by dsimp [p]; linarith
  let Y := fun x : ℝ ↦ x-μ
  let B := fun x : ℝ ↦ 1+(Y x)^2/A
  let D := htDensity μ σ ν
  let U := fun x : ℝ ↦ scaleFraction ν ((x-μ)^2) (σ^2)
  have hB (x : ℝ) : 0 < B x := by dsimp [B]; positivity
  have hden (x : ℝ) : D x = C*(B x)^p := rfl
  have hD (x : ℝ) : 0 ≤ D x := by rw [hden]; positivity
  have hDm : Measurable D := by
    have hh : Continuous (fun x ↦ C*(B x)^p) := by
      apply continuous_const.mul
      exact Continuous.rpow_const (by dsimp [B,Y]; fun_prop) (fun x ↦ Or.inl (hB x).ne')
    exact hh.measurable
  have hU (x : ℝ) : U x = (Y x)^2/(A+(Y x)^2) := rfl
  have hY (x : ℝ) : HasDerivAt Y 1 x := (hasDerivAt_id x).sub_const μ
  have hdD (x : ℝ) : HasDerivAt D (D x * (-(ν+1)*Y x/(A+(Y x)^2))) x := by
    have hb := (((hY x).pow 2).div_const A).const_add 1
    have h := (hb.rpow_const (p:=p) (Or.inl (hB x).ne')).const_mul C
    convert h using 1
    · rfl
    change C*B x^p * (-(ν+1)*Y x/(A+Y x^2)) =
      C*(2*Y x^(2-1)*1/A*p*B x^(p-1))
    rw [show p-1 = p+(-1) by ring, Real.rpow_add (hB x),Real.rpow_neg_one]
    have hb' : B x = (A+Y x^2)/A := by dsimp [B]; field_simp
    rw [hb']
    dsimp [p]
    have hn : 0 < A+Y x^2 := by positivity
    norm_num
    field_simp [hA.ne',hn.ne']
  have hdU (x : ℝ) : HasDerivAt U (2*Y x*A/(A+Y x^2)^2) x := by
    have hn : 0 < A+Y x^2 := by positivity
    have h := ((hY x).pow 2).div (((hY x).pow 2).const_add A) hn.ne'
    convert h using 1
    · rfl
    norm_num
    ring
  have htail : Tendsto (fun x ↦ Y x*D x) atTop (𝓝 0) := by
    have hy : Tendsto Y atTop atTop := by
      simpa [Y,sub_eq_add_neg] using tendsto_atTop_add_const_right atTop (-μ) tendsto_id
    have hlim : Tendsto (fun x ↦ (C/(A^p))*(Y x)^(-ν)) atTop (𝓝 0) := by
      simpa using ((tendsto_rpow_neg_atTop hν).comp hy).const_mul (C/(A^p))
    apply squeeze_zero' _ _ hlim
    · filter_upwards [hy.eventually (eventually_ge_atTop (0:ℝ))] with x hx
      exact mul_nonneg hx (hD x)
    · filter_upwards [hy.eventually (eventually_gt_atTop (0:ℝ))] with x hx
      have hz : 0 < (Y x)^2/A := by positivity
      have he : (Y x)^2/A ≤ B x := by dsimp [B]; linarith
      rw [hden]
      calc
        _ ≤ Y x*(C*((Y x)^2/A)^p) := by
          exact mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left
            (Real.rpow_le_rpow_of_nonpos hz he hp.le) hC.le) hx.le
        _ = _ := by
          rw [Real.div_rpow (sq_nonneg _) hA.le, ← Real.rpow_natCast (Y x) 2, ← Real.rpow_mul hx.le]
          norm_num only [Nat.cast_ofNat]
          have hpow : (Y x)*Y x^((2:ℝ)*p) = Y x^(-ν) := by
            calc
              _ = Y x^(1:ℝ)*Y x^((2:ℝ)*p) := by rw [Real.rpow_one]
              _ = _ := by rw [← Real.rpow_add hx]; congr 1; dsimp [p]; ring
          rw [show Y x*(C*(Y x^((2:ℝ)*p)/A^p)) = (C/A^p)*(Y x*Y x^((2:ℝ)*p)) by ring,hpow]
  have htail2 : Tendsto (fun x ↦ Y x*D x*U x) atTop (𝓝 0) := by
    apply squeeze_zero' _ _ htail
    · filter_upwards [eventually_ge_atTop μ] with x hx
      have hh : 0 ≤ Y x := sub_nonneg.mpr hx
      exact mul_nonneg (mul_nonneg hh (hD x)) (scaleFraction_bounds hν (sq_nonneg _) (sq_pos_of_pos hσ)).1
    · filter_upwards [eventually_ge_atTop μ] with x hx
      exact mul_le_of_le_one_right (mul_nonneg (sub_nonneg.mpr hx) (hD x))
        (scaleFraction_bounds hν (sq_nonneg _) (sq_pos_of_pos hσ)).2
  have hF1 (x : ℝ) : HasDerivAt (fun x ↦ Y x*D x)
      (D x*(1-(ν+1)*U x)) x := by
    convert (hY x).mul (hdD x) using 1
    rw [hU]
    have hn : 0 < A+Y x^2 := by positivity
    field_simp
    ring
  have hF2 (x : ℝ) : HasDerivAt (fun x ↦ Y x*D x*U x)
      (D x*(3*U x-(ν+3)*U x^2)) x := by
    convert (hF1 x).mul (hdU x) using 1
    rw [hU]
    have hn : 0 < A+Y x^2 := by positivity
    field_simp
    ring
  have hLp := fraction_Lp (Q:=Q) ν (σ^2) μ hν (sq_pos_of_pos hσ)
  have hi := hLp.integrable (by norm_num)
  have hi2 := hLp.integrable_sq
  have hint1 : Integrable (fun x ↦ 1-(ν+1)*U x) Q :=
    (integrable_const _).sub (hi.const_mul _)
  have hint2 : Integrable (fun x ↦ 3*U x-(ν+3)*U x^2) Q :=
    (hi.const_mul _).sub (hi2.const_mul _)
  have hweighted (f : ℝ → ℝ) (hf : Integrable f Q) :
      IntegrableOn (fun x ↦ D x*f x) (Ioi μ) := by
    change Integrable f ((volume.restrict (Ioi μ)).withDensity (fun x ↦ ENNReal.ofReal (D x))) at hf
    have h := (integrable_withDensity_iff_integrable_smul' hDm.ennreal_ofReal
      (ae_of_all _ fun x ↦ ENNReal.ofReal_lt_top)).mp hf
    change Integrable (fun x ↦ D x*f x) (volume.restrict (Ioi μ))
    simpa only [ENNReal.toReal_ofReal (hD _),smul_eq_mul] using h
  have hint (f : ℝ → ℝ) : (∫ x, f x ∂Q) = ∫ x in Ioi μ, D x*f x := by
    change (∫ x, f x ∂(volume.restrict (Ioi μ)).withDensity (fun x ↦ ENNReal.ofReal (D x))) = _
    rw [integral_withDensity_eq_integral_toReal_smul hDm.ennreal_ofReal
      (ae_of_all _ fun x ↦ ENNReal.ofReal_lt_top)]
    simp_rw [ENNReal.toReal_ofReal (hD _),smul_eq_mul]
  have he1 : (∫ x, 1-(ν+1)*U x ∂Q) = 0 := by
    rw [hint,integral_Ioi_of_hasDerivAt_of_tendsto' (fun x _ ↦ hF1 x) (hweighted _ hint1) htail]
    simp [Y]
  have he2 : (∫ x, 3*U x-(ν+3)*U x^2 ∂Q) = 0 := by
    rw [hint,integral_Ioi_of_hasDerivAt_of_tendsto' (fun x _ ↦ hF2 x) (hweighted _ hint2) htail2]
    simp [Y]
  rw [integral_sub (integrable_const _) (hi.const_mul _),integral_const_mul,
    integral_const,probReal_univ,one_smul] at he1
  have hm : (∫ x, U x ∂Q) = 1/(ν+1) := by
    apply (eq_div_iff (by linarith : ν+1 ≠ 0)).2
    linarith
  rw [integral_sub (hi.const_mul _) (hi2.const_mul _),integral_const_mul,integral_const_mul,hm] at he2
  have hs : (∫ x, U x^2 ∂Q) = 3/((ν+1)*(ν+3)) := by
    apply (eq_div_iff (by positivity : (ν+1)*(ν+3) ≠ 0)).2
    field_simp at he2
    nlinarith
  refine ⟨hm,?_,?_⟩
  · change (∫ x, U x*(1-U x) ∂Q) = _
    simp_rw [show ∀ x, U x*(1-U x) = U x-U x^2 from fun x ↦ by ring]
    rw [integral_sub hi hi2,hm,hs]
    field_simp
    ring
  · change Var[U;Q] = _
    rw [variance_eq_sub hLp]
    simp only [Pi.pow_apply]
    rw [hm,hs]
    field_simp
    ring

/-- Known-endpoint or plug-in held-shape half-t scale expansion. -/
theorem ht_scale_linearization {μ σ ν : ℝ} (hσ : 0 < σ) (hν : 0 < ν)
    (sample : IIDSample P (jumpLaw μ (htDensity μ σ ν)))
    (b : ℕ → Ω → ℝ) (hbm : ∀ n, AEMeasurable (b n) P)
    (hb : BoundedInProbability P (fun (n : ℕ) ω ↦ (n:ℝ)*(b n ω-μ)))
    (m : EstimatorSequence Ω ℝ)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ Ioi 0 ∧
      IsMaxOn (fun s ↦ ∑ i ∈ Finset.range n, (-Real.log s -
        (ν+1)/2*Real.log (1+(sample.obs i ω-b n ω)^2/(ν*s^2)))) (Ioi 0) (m.estimate n ω))})
      atTop (𝓝 0)) :
    Consistent P m.estimate σ ∧ TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample (fun x ↦ (σ*(ν+1)*(ν+3)/(2*ν))*
        (scaleFraction ν ((x-μ)^2) (σ^2)-1/(ν+1))) n ω) atTop (fun _ ↦ 0) := by
  let : IsProbabilityMeasure (jumpLaw μ (htDensity μ σ ν)) :=
    (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  let : NullSingletonClass (jumpLaw μ (htDensity μ σ ν)) := by unfold jumpLaw; infer_instance
  obtain ⟨hmean,hmom,_⟩ := ht_fraction_moments (μ:=μ) hσ hν
  have hroot := squared_scale_root_of_max hν (k:=(ν+1)/2) (by positivity) sample b m hmax
  have he : 1/(2*((ν+1)/2)) = 1/(ν+1) := by ring
  rw [he] at hroot
  have h := squared_scale_root_linearization sample hν hσ
    (d:=ν/((ν+1)*(ν+3))) (by positivity) b hbm hb m
    ((jumpLaw μ (htDensity μ σ ν)).ae_ne μ) hmean hmom hroot
  have he' : σ/(2*(ν/((ν+1)*(ν+3)))) = σ*(ν+1)*(ν+3)/(2*ν) := by
    field_simp
  simpa only [he'] using h

/-- Joint scale and endpoint limit of held-shape half-t. -/
theorem ht_held_shape_joint_limit {μ σ ν : ℝ} (hσ : 0 < σ) (hν : 0 < ν)
    (sample : IIDSample P (jumpLaw μ (htDensity μ σ ν)))
    (m : EstimatorSequence Ω ℝ)
    (hmax : JumpMaximizes sample
      (fun y s ↦ -Real.log s - (ν+1)/2 * Real.log (1+y^2/(ν*s^2))) (Ioi 0) m) :
    let f := 2*Real.Gamma ((ν+1)/2)/(Real.Gamma (ν/2)*Real.sqrt (ν*Real.pi)*σ)
    let := isProbabilityMeasure_expMeasure (show 0 < f by dsimp [f]; positivity)
    Consistent P m.estimate σ ∧
      TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ)*(sampleMin sample n ω-μ),
        rootNError m.estimate σ n ω)) atTop id (fun _ ↦ P)
        ((expMeasure f).prod (gaussianReal 0 (σ^2*(ν+3)/(2*ν)).toNNReal)) := by
  let : IsProbabilityMeasure (jumpLaw μ (htDensity μ σ ν)) :=
    (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  let f := 2*Real.Gamma ((ν+1)/2)/(Real.Gamma (ν/2)*Real.sqrt (ν*Real.pi)*σ)
  have hf : 0 < f := by dsimp [f]; positivity
  let := isProbabilityMeasure_expMeasure hf
  obtain ⟨_,hexp⟩ := ht_scale_linearization hσ hν sample (sampleMin sample)
    (aemeasurable_sampleMin sample) (boundedInProbability_of_limit (ht_endpoint_limit hσ hν sample)) m hmax
  let U := fun x : ℝ ↦ scaleFraction ν ((x-μ)^2) (σ^2)
  let K := σ*(ν+1)*(ν+3)/(2*ν)
  let g := fun x ↦ K*(U x-1/(ν+1))
  let law := jumpLaw μ (htDensity μ σ ν)
  obtain ⟨hmean,_,hvar⟩ := ht_fraction_moments (μ:=μ) hσ hν
  have hLp := fraction_Lp (Q:=law) ν (σ^2) μ hν (sq_pos_of_pos hσ)
  have hg : Measurable g := by dsimp [g,U,scaleFraction]; fun_prop
  have hgLp : MemLp g 2 law := (hLp.sub (memLp_const _)).const_mul _
  have hgmean : (∫ x, g x ∂law) = 0 := by
    dsimp [g]
    rw [integral_const_mul,integral_sub (hLp.integrable (by norm_num)) (integrable_const _),hmean]
    simp
  have hgvar : Var[g;law] = σ^2*(ν+3)/(2*ν) := by
    dsimp [g]
    rw [variance_const_mul,variance_sub_const hLp.aestronglyMeasurable,hvar]
    dsimp [K]
    field_simp
  have hslope : Tendsto (fun s : ℝ ↦ cdf law (μ+s)/s) (𝓝[>] 0) (𝓝 f) := by
    have hc : Continuous (htDensity μ σ ν) := by
      unfold htDensity
      apply continuous_const.mul
      apply Continuous.rpow_const (by fun_prop)
      intro x
      left
      positivity
    have h := jump_density_slope hc (by intro x; unfold htDensity; positivity) (θ:=μ)
    simpa [htDensity,f] using h
  have h := jump_scalar_influence_joint sample hf hslope g hg hgLp hgmean m hexp
  rw [hgvar] at h
  exact h

private theorem exp_positive_ae {α : ℝ} (hα : 0 < α) :
    ∀ᵐ y ∂expMeasure α, 0 < y := by
  let := isProbabilityMeasure_expMeasure hα
  rw [ae_iff]
  have hz : cdf (expMeasure α) 0 = 0 := by simp [cdf_expMeasure_eq hα]
  rw [cdf_eq_real,measureReal_def,ENNReal.toReal_eq_zero_iff] at hz
  rw [show {y : ℝ | ¬0 < y} = Iic 0 by ext y; simp]
  exact hz.resolve_right (measure_ne_top _ _)

private theorem exp_laplace_moment {α k : ℝ} (hα : 0 < α) (hk : 0 < k) :
    (∫ y, Real.exp (-k*y) ∂expMeasure α) = α/(α+k) := by
  change (∫ y, Real.exp (-k*y) ∂volume.withDensity (fun x ↦ ENNReal.ofReal (gammaPDFReal 1 α x))) = _
  rw [integral_withDensity_eq_integral_toReal_smul
    ((measurable_gammaPDFReal _ _).ennreal_ofReal) (ae_of_all _ fun x ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (gammaPDFReal_nonneg zero_lt_one hα _),smul_eq_mul]
  have he (y : ℝ) : gammaPDFReal 1 α y * Real.exp (-k*y) =
      (Ici (0:ℝ)).indicator (fun y ↦ α*Real.exp (-(α+k)*y)) y := by
    by_cases hy : 0 ≤ y
    · rw [gammaPDFReal,ite_eq_left hy,indicator_of_mem hy]
      simp only [Real.rpow_one,Real.Gamma_one,div_one,sub_self,Real.rpow_zero,mul_one,mul_assoc,← Real.exp_add]
      congr 2
      ring
    · rw [gammaPDFReal,ite_eq_right hy,indicator_of_notMem (fun h ↦ hy h),zero_mul]
  simp_rw [he]
  rw [integral_indicator measurableSet_Ici,integral_Ici_eq_integral_Ioi,integral_const_mul,
    integral_exp_mul_Ioi (by linarith : -(α+k)<0)]
  simp only [mul_zero,Real.exp_zero,div_eq_mul_inv,inv_neg]
  ring

private theorem pareto2_positive_ae {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α) :
    ∀ᵐ x ∂pareto2Law μ σ α, μ < x := by
  unfold pareto2Law
  apply (ae_map_iff (show AEMeasurable (fun y : ℝ ↦ μ+σ*(Real.exp y-1)) (expMeasure α) by fun_prop)
    measurableSet_Ioi).mpr
  filter_upwards [exp_positive_ae hα] with y hy
  have h := Real.one_lt_exp_iff.mpr hy
  linarith [mul_pos hσ (sub_pos.mpr h)]

/-- Pareto II scale fraction moments from the exponential log-excess
representation: U=1-exp(-Y), Y exponential of rate alpha. -/
theorem pareto2_fraction_moments {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α) :
    let U := fun x : ℝ ↦ scaleFraction 1 (max 0 (x-μ)) σ
    (∫ x, U x ∂pareto2Law μ σ α) = 1/(α+1) ∧
    (∫ x, U x*(1-U x) ∂pareto2Law μ σ α) = α/((α+1)*(α+2)) ∧
    Var[U;pareto2Law μ σ α] = α/((α+1)^2*(α+2)) := by
  let := isProbabilityMeasure_expMeasure hα
  let Q := pareto2Law μ σ α
  let : IsProbabilityMeasure Q := by unfold Q pareto2Law; infer_instance
  let U := fun x : ℝ ↦ scaleFraction 1 (max 0 (x-μ)) σ
  let E := fun y : ℝ ↦ Real.exp (-y)
  let T := fun y : ℝ ↦ μ+σ*(Real.exp y-1)
  have hU : Measurable U := by dsimp [U,scaleFraction]; fun_prop
  have hT : Measurable T := by dsimp [T]; fun_prop
  have hLp := general_fraction_Lp (Q:=Q) (fun y ↦ max 0 y) (by fun_prop)
    (fun _ ↦ le_max_left _ _) 1 σ μ one_pos hσ
  have he : ∀ᵐ y ∂expMeasure α, U (T y) = 1-E y := by
    filter_upwards [exp_positive_ae hα] with y hy
    have h : 0 < Real.exp y-1 := sub_pos.mpr (Real.one_lt_exp_iff.mpr hy)
    dsimp [U,T,E,scaleFraction]
    rw [add_sub_cancel_left,max_eq_right (mul_nonneg hσ.le h.le),Real.exp_neg]
    have hne : Real.exp y ≠ 0 := Real.exp_ne_zero _
    have hpos : 0 < σ*Real.exp y := by positivity
    field_simp [hσ.ne',hne]
    ring
  have hE : (∫ y, E y ∂expMeasure α) = α/(α+1) := by
    simpa [E] using exp_laplace_moment hα (k:=1) one_pos
  have hE2 : (∫ y, E y^2 ∂expMeasure α) = α/(α+2) := by
    have h := exp_laplace_moment hα (k:=2) (by norm_num)
    simp_rw [show ∀ y, E y^2 = Real.exp (-2*y) from fun y ↦ by dsimp [E]; rw [← Real.exp_nat_mul]; norm_num]
    exact h
  have hiE : Integrable E (expMeasure α) := Integrable.of_integral_ne_zero (by rw [hE]; positivity)
  have hiE2 : Integrable (fun y ↦ E y^2) (expMeasure α) :=
    Integrable.of_integral_ne_zero (by rw [hE2]; positivity)
  have hm : (∫ x, U x ∂Q) = 1/(α+1) := by
    change (∫ x, U x ∂(expMeasure α).map T) = _
    rw [integral_map hT.aemeasurable hU.aestronglyMeasurable]
    rw [integral_congr_ae he,integral_sub (integrable_const _) hiE,integral_const,probReal_univ,one_smul,hE]
    field_simp
    ring
  have hs : (∫ x, U x^2 ∂Q) = 2/((α+1)*(α+2)) := by
    change (∫ x, U x^2 ∂(expMeasure α).map T) = _
    rw [integral_map hT.aemeasurable (hU.pow_const 2).aestronglyMeasurable]
    have he' : (fun y ↦ U (T y)^2) =ᵐ[expMeasure α] (fun y ↦ 1-2*E y+E y^2) := by
      filter_upwards [he] with y hy
      rw [hy]
      ring
    rw [integral_congr_ae he',
      integral_add (show Integrable (fun y ↦ 1-2*E y) (expMeasure α) from (integrable_const _).sub (hiE.const_mul _)) hiE2,
      integral_sub (integrable_const _) (hiE.const_mul _),integral_const_mul,integral_const,probReal_univ,one_smul,hE,hE2]
    field_simp
    ring
  refine ⟨hm,?_,?_⟩
  · change (∫ x, U x*(1-U x) ∂Q) = _
    simp_rw [show ∀ x, U x*(1-U x) = U x-U x^2 from fun x ↦ by ring]
    rw [integral_sub (hLp.integrable (by norm_num)) hLp.integrable_sq,hm,hs]
    field_simp
    ring
  · change Var[U;Q] = _
    rw [variance_eq_sub hLp]
    simp only [Pi.pow_apply]
    rw [hm,hs]
    field_simp
    ring

omit [IsProbabilityMeasure P] in
/-- Finite held-shape Pareto II maximizers solve the linear-scale root
equation, at endpoints below every observation with high probability. -/
theorem pareto2_scale_root_of_max {α : ℝ} (hα : 0 < α)
    (sample : IIDSample P Q) (b : ℕ → Ω → ℝ) (m : EstimatorSequence Ω ℝ)
    (hsupport : ∀ᶠ n in atTop, ∀ᵐ ω ∂P, ∀ i < n, b n ω ≤ sample.obs i ω)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ Ioi 0 ∧
      IsMaxOn (fun s ↦ ∑ i ∈ Finset.range n, (-Real.log s -
        (α+1)*Real.log (1+(sample.obs i ω-b n ω)/s))) (Ioi 0) (m.estimate n ω))})
      atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | ¬ (0 < m.estimate n ω ∧
      (∑ i ∈ Finset.range n, scaleFraction 1 (max 0 (sample.obs i ω-b n ω))
        (max 0 (m.estimate n ω))) = (n:ℝ)*(1/(α+1)))}) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [hsupport] with n hn
  let A := {ω | ¬ (m.estimate n ω ∈ Ioi 0 ∧
      IsMaxOn (fun s ↦ ∑ i ∈ Finset.range n, (-Real.log s -
        (α+1)*Real.log (1+(sample.obs i ω-b n ω)/s))) (Ioi 0) (m.estimate n ω))}
  let B := {ω | ¬ ∀ i < n, b n ω ≤ sample.obs i ω}
  have hB : P B = 0 := ae_iff.mp hn
  have hsub : {ω | ¬ (0 < m.estimate n ω ∧
      (∑ i ∈ Finset.range n, scaleFraction 1 (max 0 (sample.obs i ω-b n ω))
        (max 0 (m.estimate n ω))) = (n:ℝ)*(1/(α+1)))} ⊆ A ∪ B := by
    intro ω hw
    by_contra h
    have hm : m.estimate n ω ∈ Ioi 0 ∧ IsMaxOn (fun s ↦ ∑ i ∈ Finset.range n,
        (-Real.log s-(α+1)*Real.log (1+(sample.obs i ω-b n ω)/s)))
        (Ioi 0) (m.estimate n ω) :=
      not_not.mp (fun ha ↦ h (Or.inl ha))
    have hs : ∀ i < n, b n ω ≤ sample.obs i ω :=
      not_not.mp (fun hb ↦ h (Or.inr hb))
    have hM : IsMaxOn (fun s ↦ ∑ i ∈ Finset.range n, (-Real.log s -
        (α+1)*Real.log (1+max 0 (sample.obs i ω-b n ω)/(1*s^1))))
        (Ioi 0) (m.estimate n ω) := by
      convert hm.2 using 1
      ext s
      apply Finset.sum_congr rfl
      intro i hi
      rw [max_eq_right (sub_nonneg.mpr (hs i (Finset.mem_range.mp hi)))]
      simp
    have hroot := scaleFraction_max_root (Finset.range n)
      (fun i ↦ max 0 (sample.obs i ω-b n ω)) (a:=1) (k:=α+1)
      (s:=m.estimate n ω) 1 one_pos hm.1 (fun _ _ ↦ le_max_left _ _) hM
    simp only [Nat.cast_one,mul_one,pow_one,Finset.card_range] at hroot
    apply hw
    refine ⟨hm.1,?_⟩
    rw [max_eq_right (show 0 ≤ m.estimate n ω from hm.1.le),mul_one_div]
    apply (eq_div_iff (by linarith : α+1 ≠ 0)).2
    linarith
  calc
    _ ≤ P (A ∪ B) := measure_mono hsub
    _ ≤ P A + P B := measure_union_le _ _
    _ = P A := by rw [hB,add_zero]

/-- Known-endpoint or plug-in held-shape Pareto II scale expansion. -/
theorem pareto2_scale_linearization {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α))
    (b : ℕ → Ω → ℝ) (hbm : ∀ n, AEMeasurable (b n) P)
    (hb : BoundedInProbability P (fun (n : ℕ) ω ↦ (n:ℝ)*(b n ω-μ)))
    (hsupport : ∀ᶠ n in atTop, ∀ᵐ ω ∂P, ∀ i < n, b n ω ≤ sample.obs i ω)
    (m : EstimatorSequence Ω ℝ)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ Ioi 0 ∧
      IsMaxOn (fun s ↦ ∑ i ∈ Finset.range n, (-Real.log s -
        (α+1)*Real.log (1+(sample.obs i ω-b n ω)/s))) (Ioi 0) (m.estimate n ω))})
      atTop (𝓝 0)) :
    Consistent P m.estimate σ ∧ TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample (fun x ↦ (σ*(α+1)*(α+2)/α)*
        (scaleFraction 1 (max 0 (x-μ)) σ-1/(α+1))) n ω) atTop (fun _ ↦ 0) := by
  obtain ⟨hmean,hmom,_⟩ := pareto2_fraction_moments (μ:=μ) hσ hα
  have hroot := pareto2_scale_root_of_max hα sample b m hsupport hmax
  have hpos : ∀ᵐ x ∂pareto2Law μ σ α, 0 < max 0 (x-μ) :=
    (pareto2_positive_ae hσ hα).mono fun x hx ↦ (sub_pos.mpr hx).trans_le (le_max_right _ _)
  have he : max 0 σ = σ := max_eq_right hσ.le
  have h := scale_chart_root_linearization sample (fun y ↦ max 0 y) (by fun_prop)
    (fun _ ↦ le_max_left _ _) (fun s ↦ max 0 s) id (fun _ ↦ 1)
    (by fun_prop) continuous_id continuous_const (fun _ ↦ le_max_left _ _)
    (fun s hs ↦ hs.trans_le (le_max_right _ _)) (fun s hs ↦ max_eq_right hs.le)
    (a:=1) (σ:=σ) (d:=α/((α+1)*(α+2))) one_pos hσ (by positivity) one_pos
    (fun s hs ↦ by rw [max_eq_right hs.le,he]; ring)
    (fun t ht ↦ ⟨t⁻¹,by positivity,fun e x ↦ by
      have hh := scaleFraction_residual_lipschitz (a:=1) (t:=t) one_pos ht
        (le_max_left (0:ℝ) (x-e)) (le_max_left (0:ℝ) (x-μ))
      rw [one_mul] at hh
      apply hh.trans
      rw [mul_comm,← div_eq_mul_inv]
      apply div_le_div_of_nonneg_right _ ht.le
      rw [max_comm 0 (x-e),max_comm 0 (x-μ)]
      have hh' := abs_max_sub_max_le_abs (x-e) (x-μ) 0
      rwa [show x-e-(x-μ) = -(e-μ) by ring,abs_neg] at hh'⟩)
    b hbm hb m hpos (by rw [he]; exact hmean) (by rw [he]; exact hmom) hroot
  rw [he] at h
  have he' : (α/((α+1)*(α+2))/σ*1)⁻¹ = σ*(α+1)*(α+2)/α := by
    field_simp
  simpa only [he'] using h

/-- Joint scale and endpoint limit of held-shape Pareto II. -/
theorem pareto2_held_shape_joint_limit {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α))
    (m : EstimatorSequence Ω ℝ)
    (hmax : JumpMaximizes sample
      (fun y s ↦ -Real.log s - (α+1)*Real.log (1+y/s)) (Ioi 0) m) :
    let := isProbabilityMeasure_expMeasure (div_pos hα hσ)
    Consistent P m.estimate σ ∧
      TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ)*(sampleMin sample n ω-μ),
        rootNError m.estimate σ n ω)) atTop id (fun _ ↦ P)
        ((expMeasure (α/σ)).prod (gaussianReal 0 (σ^2*(α+2)/α).toNNReal)) := by
  let := isProbabilityMeasure_expMeasure hα
  let := isProbabilityMeasure_expMeasure (div_pos hα hσ)
  let law := pareto2Law μ σ α
  let : IsProbabilityMeasure law := (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  have hsupport : ∀ᶠ n in atTop, ∀ᵐ ω ∂P, ∀ i < n, sampleMin sample n ω ≤ sample.obs i ω := by
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact ae_of_all _ fun ω i hi ↦ jump_min_le_obs sample hn ω hi
  obtain ⟨_,hexp⟩ := pareto2_scale_linearization hσ hα sample (sampleMin sample)
    (aemeasurable_sampleMin sample) (boundedInProbability_of_limit (pareto2_endpoint_limit hσ hα sample))
    hsupport m hmax
  let U := fun x : ℝ ↦ scaleFraction 1 (max 0 (x-μ)) σ
  let K := σ*(α+1)*(α+2)/α
  let g := fun x ↦ K*(U x-1/(α+1))
  obtain ⟨hmean,_,hvar⟩ := pareto2_fraction_moments (μ:=μ) hσ hα
  have hLp := general_fraction_Lp (Q:=law) (fun y ↦ max 0 y) (by fun_prop)
    (fun _ ↦ le_max_left _ _) 1 σ μ one_pos hσ
  have hg : Measurable g := by dsimp [g,U,scaleFraction]; fun_prop
  have hgLp : MemLp g 2 law := (hLp.sub (memLp_const _)).const_mul _
  have hgmean : (∫ x, g x ∂law) = 0 := by
    dsimp [g]
    rw [integral_const_mul,integral_sub (hLp.integrable (by norm_num)) (integrable_const _),hmean]
    simp
  have hgvar : Var[g;law] = σ^2*(α+2)/α := by
    dsimp [g]
    rw [variance_const_mul,variance_sub_const hLp.aestronglyMeasurable,hvar]
    dsimp [K]
    field_simp
  have hslope : Tendsto (fun s : ℝ ↦ cdf law (μ+s)/s) (𝓝[>] 0) (𝓝 (α/σ)) := by
    let f := fun s : ℝ ↦ Real.log (1+s/σ)
    have hf : f 0 = 0 := by simp [f]
    have hd : HasDerivAt f σ⁻¹ 0 := by
      have h := (((hasDerivAt_id (0:ℝ)).div_const σ).const_add 1).log (by simp)
      simpa [f,div_eq_mul_inv] using h
    have hpos : ∀ᶠ s in 𝓝[>] (0:ℝ), 0 ≤ f s := by
      filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with s hs
      exact Real.log_nonneg (by have hh := div_nonneg (show 0 ≤ s from hs.le) hσ.le; linarith)
    have h := exp_cdf_slope hα hf hd hpos
    rw [← div_eq_mul_inv] at h
    apply h.congr'
    filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with s hs
    congr 1
    dsimp only [law]
    rw [cdf_eq_real,cdf_eq_real,pareto2Law,measureReal_def,measureReal_def,
      Measure.map_apply (by fun_prop) measurableSet_Iic]
    congr 2
    ext y
    change y ≤ Real.log (1+s/σ) ↔ μ+σ*(Real.exp y-1) ≤ μ+s
    rw [Real.le_log_iff_exp_le (by have hh := div_nonneg (show 0 ≤ s from hs.le) hσ.le; linarith)]
    constructor
    · intro h
      have hh := (le_div_iff₀ hσ).mp (show Real.exp y-1 ≤ s/σ by linarith)
      linarith
    · intro h
      have hh := (le_div_iff₀ hσ).mpr (show (Real.exp y-1)*σ ≤ s by linarith [mul_comm σ (Real.exp y-1)])
      linarith
  have h := jump_scalar_influence_joint sample (div_pos hα hσ) hslope g hg hgLp hgmean m hexp
  rw [hgvar] at h
  exact h

/-- Two estimators with the same influence expansion are root-n equivalent. -/
theorem jump_scale_expansions_equivalent (sample : IIDSample P Q) (g : ℝ → ℝ)
    (hg : Measurable g) (m₀ m₁ : EstimatorSequence Ω ℝ) (σ : ℝ)
    (h₀ : TendstoInMeasure P (fun n ω ↦ rootNError m₀.estimate σ n ω -
      normalizedScore sample g n ω) atTop (fun _ ↦ 0))
    (h₁ : TendstoInMeasure P (fun n ω ↦ rootNError m₁.estimate σ n ω -
      normalizedScore sample g n ω) atTop (fun _ ↦ 0)) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ) *
      (m₁.estimate n ω-m₀.estimate n ω)) atTop (fun _ ↦ 0) := by
  have hscore (n : ℕ) : AEMeasurable (normalizedScore sample g n) P := by
    unfold normalizedScore
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hg.comp_aemeasurable
      (sample.law i).aemeasurable).const_smul ((Real.sqrt (n:ℝ))⁻¹)
  have hmeas (m : EstimatorSequence Ω ℝ) (n : ℕ) :
      AEMeasurable (fun ω ↦ rootNError m.estimate σ n ω-normalizedScore sample g n ω) P :=
    (((m.measurable_estimate n).aemeasurable.sub_const σ).const_mul _).sub (hscore n)
  have h := scale_measure_binary h₁ h₀ (f := fun p ↦ p.1-p.2) (by fun_prop)
    (fun n ↦ ((hmeas m₁ n).sub (hmeas m₀ n)).aestronglyMeasurable)
  simp only [sub_zero] at h
  refine h.congr (fun n ↦ ae_of_all P fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp only [rootNError,smul_eq_mul]
  ring

/-- Known-endpoint scale consistency and asymptotic linearity. -/
theorem hcauchy_known_scale_expansion {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hcauchyDensity μ σ))) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample
      (fun x s ↦ -Real.log s-Real.log (1+(x-μ)^2/s^2)) (Ioi 0) m) :
    Consistent P m.estimate σ ∧ TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample (fun x ↦ 4*σ*(scaleFraction 1 ((x-μ)^2) (σ^2)-1/2)) n ω) atTop (fun _ ↦ 0) := by
  have hb : BoundedInProbability P (fun (n : ℕ) (_ : Ω) ↦ (n:ℝ)*(μ-μ)) := by
    simpa using jump_constant_tight (P:=P) 0
  exact hcauchy_scale_linearization hσ sample (fun _ _ ↦ μ) (fun _ ↦ aemeasurable_const) hb m hmax

/-- The free-endpoint and known-endpoint maximizing scales differ by o_P(1/sqrt(n)). -/
theorem hcauchy_scale_plugin_stability {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hcauchyDensity μ σ))) (m₀ m₁ : EstimatorSequence Ω ℝ)
    (h₀ : MaximizesInProbability sample (fun x s ↦ -Real.log s-Real.log (1+(x-μ)^2/s^2)) (Ioi 0) m₀)
    (h₁ : JumpMaximizes sample (fun y s ↦ -Real.log s-Real.log (1+y^2/s^2)) (Ioi 0) m₁) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ) *
      (m₁.estimate n ω-m₀.estimate n ω)) atTop (fun _ ↦ 0) := by
  let := isProbabilityMeasure_expMeasure (show 0 < 2/(Real.pi*σ) by positivity)
  obtain ⟨_,he₀⟩ := hcauchy_known_scale_expansion hσ sample m₀ h₀
  obtain ⟨_,he₁⟩ := hcauchy_scale_linearization hσ sample (sampleMin sample)
    (aemeasurable_sampleMin sample) (boundedInProbability_of_limit (hcauchy_endpoint_limit hσ sample)) m₁ h₁
  exact jump_scale_expansions_equivalent sample (fun x ↦ 4*σ*(scaleFraction 1 ((x-μ)^2) (σ^2)-1/2))
    (by unfold scaleFraction; fun_prop) m₀ m₁ σ he₀ he₁

/-- Known-endpoint scale consistency and asymptotic linearity. -/
theorem ht_known_scale_expansion {μ σ ν : ℝ} (hσ : 0 < σ) (hν : 0 < ν)
    (sample : IIDSample P (jumpLaw μ (htDensity μ σ ν))) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample
      (fun x s ↦ -Real.log s-(ν+1)/2*Real.log (1+(x-μ)^2/(ν*s^2))) (Ioi 0) m) :
    Consistent P m.estimate σ ∧ TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample (fun x ↦ (σ*(ν+1)*(ν+3)/(2*ν))*(scaleFraction ν ((x-μ)^2) (σ^2)-1/(ν+1))) n ω) atTop (fun _ ↦ 0) := by
  have hb : BoundedInProbability P (fun (n : ℕ) (_ : Ω) ↦ (n:ℝ)*(μ-μ)) := by
    simpa using jump_constant_tight (P:=P) 0
  exact ht_scale_linearization hσ hν sample (fun _ _ ↦ μ) (fun _ ↦ aemeasurable_const) hb m hmax

/-- The free-endpoint and known-endpoint maximizing scales differ by o_P(1/sqrt(n)). -/
theorem ht_scale_plugin_stability {μ σ ν : ℝ} (hσ : 0 < σ) (hν : 0 < ν)
    (sample : IIDSample P (jumpLaw μ (htDensity μ σ ν))) (m₀ m₁ : EstimatorSequence Ω ℝ)
    (h₀ : MaximizesInProbability sample (fun x s ↦ -Real.log s-(ν+1)/2*Real.log (1+(x-μ)^2/(ν*s^2))) (Ioi 0) m₀)
    (h₁ : JumpMaximizes sample (fun y s ↦ -Real.log s-(ν+1)/2*Real.log (1+y^2/(ν*s^2))) (Ioi 0) m₁) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ) *
      (m₁.estimate n ω-m₀.estimate n ω)) atTop (fun _ ↦ 0) := by
  let := isProbabilityMeasure_expMeasure (show 0 < 2*Real.Gamma ((ν+1)/2)/(Real.Gamma (ν/2)*Real.sqrt (ν*Real.pi)*σ) by positivity)
  obtain ⟨_,he₀⟩ := ht_known_scale_expansion hσ hν sample m₀ h₀
  obtain ⟨_,he₁⟩ := ht_scale_linearization hσ hν sample (sampleMin sample)
    (aemeasurable_sampleMin sample) (boundedInProbability_of_limit (ht_endpoint_limit hσ hν sample)) m₁ h₁
  exact jump_scale_expansions_equivalent sample (fun x ↦ (σ*(ν+1)*(ν+3)/(2*ν))*(scaleFraction ν ((x-μ)^2) (σ^2)-1/(ν+1)))
    (by unfold scaleFraction; fun_prop) m₀ m₁ σ he₀ he₁

/-- Known-endpoint scale consistency and asymptotic linearity. -/
theorem pareto2_known_scale_expansion {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α)) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample
      (fun x s ↦ -Real.log s-(α+1)*Real.log (1+(x-μ)/s)) (Ioi 0) m) :
    Consistent P m.estimate σ ∧ TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample (fun x ↦ (σ*(α+1)*(α+2)/α)*(scaleFraction 1 (max 0 (x-μ)) σ-1/(α+1))) n ω) atTop (fun _ ↦ 0) := by
  have hb : BoundedInProbability P (fun (n : ℕ) (_ : Ω) ↦ (n:ℝ)*(μ-μ)) := by
    simpa using jump_constant_tight (P:=P) 0
  have hsupport : ∀ᶠ n in atTop, ∀ᵐ ω ∂P, ∀ i < n, μ ≤ sample.obs i ω := by
    filter_upwards [] with n
    filter_upwards [pareto2_support hσ hα sample] with ω hw i _
    exact (hw i).le
  exact pareto2_scale_linearization hσ hα sample (fun _ _ ↦ μ) (fun _ ↦ aemeasurable_const) hb hsupport m hmax

/-- The free-endpoint and known-endpoint maximizing scales differ by o_P(1/sqrt(n)). -/
theorem pareto2_scale_plugin_stability {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α)) (m₀ m₁ : EstimatorSequence Ω ℝ)
    (h₀ : MaximizesInProbability sample (fun x s ↦ -Real.log s-(α+1)*Real.log (1+(x-μ)/s)) (Ioi 0) m₀)
    (h₁ : JumpMaximizes sample (fun y s ↦ -Real.log s-(α+1)*Real.log (1+y/s)) (Ioi 0) m₁) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ) *
      (m₁.estimate n ω-m₀.estimate n ω)) atTop (fun _ ↦ 0) := by
  let := isProbabilityMeasure_expMeasure (div_pos hα hσ)
  have hsupport : ∀ᶠ n in atTop, ∀ᵐ ω ∂P, ∀ i < n, sampleMin sample n ω ≤ sample.obs i ω := by
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact ae_of_all _ fun ω i hi ↦ jump_min_le_obs sample hn ω hi
  obtain ⟨_,he₀⟩ := pareto2_known_scale_expansion hσ hα sample m₀ h₀
  obtain ⟨_,he₁⟩ := pareto2_scale_linearization hσ hα sample (sampleMin sample)
    (aemeasurable_sampleMin sample) (boundedInProbability_of_limit (pareto2_endpoint_limit hσ hα sample)) hsupport m₁ h₁
  exact jump_scale_expansions_equivalent sample (fun x ↦ (σ*(α+1)*(α+2)/α)*(scaleFraction 1 (max 0 (x-μ)) σ-1/(α+1)))
    (by unfold scaleFraction; fun_prop) m₀ m₁ σ he₀ he₁

/-- Scalar CLT transfer for a measurable influence expansion. -/
theorem jump_scale_influence_marginal (sample : IIDSample P Q) (g : ℝ → ℝ)
    (hg : Measurable g) (h2 : MemLp g 2 Q) (hm : ∫ x, g x ∂Q = 0)
    (m : EstimatorSequence Ω ℝ) (σ : ℝ)
    (hexp : TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample g n ω) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (rootNError m.estimate σ) atTop id (fun _ ↦ P)
      (gaussianReal 0 Var[g;Q].toNNReal) :=
  limit_of_sub_tendstoInMeasure (scale_score_clt sample g hg h2 hm)
    (fun n ↦ ((m.measurable_estimate n).aemeasurable.sub_const σ).const_mul _) hexp

/-- Known-endpoint scale consistency and its unconditional Gaussian limit. -/
theorem hcauchy_known_scale_limit {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hcauchyDensity μ σ))) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample
      (fun x s ↦ -Real.log s-Real.log (1+(x-μ)^2/s^2)) (Ioi 0) m) :
    Consistent P m.estimate σ ∧
    TendstoInDistribution (rootNError m.estimate σ) atTop id (fun _ ↦ P)
      (gaussianReal 0 (2*σ^2).toNNReal) := by
  let law := jumpLaw μ (hcauchyDensity μ σ)
  let : IsProbabilityMeasure law := (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  obtain ⟨hc,hexp⟩ := hcauchy_known_scale_expansion hσ sample m hmax
  let U := fun x : ℝ ↦ scaleFraction 1 ((x-μ)^2) (σ^2)
  let K := 4*σ
  let g := fun x ↦ K*(U x-1/2)
  obtain ⟨hmean,_,hvar⟩ := hcauchy_fraction_moments (μ:=μ) hσ
  have hLp := fraction_Lp (Q:=law) 1 (σ^2) μ one_pos (sq_pos_of_pos hσ)
  have hg : Measurable g := by dsimp [g,U,scaleFraction]; fun_prop
  have hgLp : MemLp g 2 law := (hLp.sub (memLp_const _)).const_mul _
  have hgmean : (∫ x, g x ∂law) = 0 := by
    dsimp [g]
    rw [integral_const_mul,integral_sub (hLp.integrable (by norm_num)) (integrable_const _),hmean]
    simp
  have hgvar : Var[g;law] = 2*σ^2 := by
    dsimp [g]
    rw [variance_const_mul,variance_sub_const hLp.aestronglyMeasurable,hvar]
    dsimp [K]
    ring
  have h := jump_scale_influence_marginal sample g hg hgLp hgmean m σ hexp
  rw [hgvar] at h
  exact ⟨hc,h⟩

/-- Known-endpoint scale consistency and its unconditional Gaussian limit. -/
theorem ht_known_scale_limit {μ σ ν : ℝ} (hσ : 0 < σ) (hν : 0 < ν)
    (sample : IIDSample P (jumpLaw μ (htDensity μ σ ν))) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample
      (fun x s ↦ -Real.log s-(ν+1)/2*Real.log (1+(x-μ)^2/(ν*s^2))) (Ioi 0) m) :
    Consistent P m.estimate σ ∧
    TendstoInDistribution (rootNError m.estimate σ) atTop id (fun _ ↦ P)
      (gaussianReal 0 (σ^2*(ν+3)/(2*ν)).toNNReal) := by
  let law := jumpLaw μ (htDensity μ σ ν)
  let : IsProbabilityMeasure law := (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  obtain ⟨hc,hexp⟩ := ht_known_scale_expansion hσ hν sample m hmax
  let U := fun x : ℝ ↦ scaleFraction ν ((x-μ)^2) (σ^2)
  let K := σ*(ν+1)*(ν+3)/(2*ν)
  let g := fun x ↦ K*(U x-1/(ν+1))
  obtain ⟨hmean,_,hvar⟩ := ht_fraction_moments (μ:=μ) hσ hν
  have hLp := fraction_Lp (Q:=law) ν (σ^2) μ hν (sq_pos_of_pos hσ)
  have hg : Measurable g := by dsimp [g,U,scaleFraction]; fun_prop
  have hgLp : MemLp g 2 law := (hLp.sub (memLp_const _)).const_mul _
  have hgmean : (∫ x, g x ∂law) = 0 := by
    dsimp [g]
    rw [integral_const_mul,integral_sub (hLp.integrable (by norm_num)) (integrable_const _),hmean]
    simp
  have hgvar : Var[g;law] = σ^2*(ν+3)/(2*ν) := by
    dsimp [g]
    rw [variance_const_mul,variance_sub_const hLp.aestronglyMeasurable,hvar]
    dsimp [K]
    field_simp
  have h := jump_scale_influence_marginal sample g hg hgLp hgmean m σ hexp
  rw [hgvar] at h
  exact ⟨hc,h⟩

/-- Known-endpoint scale consistency and its unconditional Gaussian limit. -/
theorem pareto2_known_scale_limit {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α)) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample
      (fun x s ↦ -Real.log s-(α+1)*Real.log (1+(x-μ)/s)) (Ioi 0) m) :
    Consistent P m.estimate σ ∧
    TendstoInDistribution (rootNError m.estimate σ) atTop id (fun _ ↦ P)
      (gaussianReal 0 (σ^2*(α+2)/α).toNNReal) := by
  let law := pareto2Law μ σ α
  let : IsProbabilityMeasure law := (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  obtain ⟨hc,hexp⟩ := pareto2_known_scale_expansion hσ hα sample m hmax
  let U := fun x : ℝ ↦ scaleFraction 1 (max 0 (x-μ)) σ
  let K := σ*(α+1)*(α+2)/α
  let g := fun x ↦ K*(U x-1/(α+1))
  obtain ⟨hmean,_,hvar⟩ := pareto2_fraction_moments (μ:=μ) hσ hα
  have hLp := general_fraction_Lp (Q:=law) (fun y ↦ max 0 y) (by fun_prop) (fun _ ↦ le_max_left _ _) 1 σ μ one_pos hσ
  have hg : Measurable g := by dsimp [g,U,scaleFraction]; fun_prop
  have hgLp : MemLp g 2 law := (hLp.sub (memLp_const _)).const_mul _
  have hgmean : (∫ x, g x ∂law) = 0 := by
    dsimp [g]
    rw [integral_const_mul,integral_sub (hLp.integrable (by norm_num)) (integrable_const _),hmean]
    simp
  have hgvar : Var[g;law] = σ^2*(α+2)/α := by
    dsimp [g]
    rw [variance_const_mul,variance_sub_const hLp.aestronglyMeasurable,hvar]
    dsimp [K]
    field_simp
  have h := jump_scale_influence_marginal sample g hg hgLp hgmean m σ hexp
  rw [hgvar] at h
  exact ⟨hc,h⟩

end Asymptotics.Threshold
end
