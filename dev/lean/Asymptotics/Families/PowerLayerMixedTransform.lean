module

public import Asymptotics.Families.PowerLayerExperiment
import all Asymptotics.Threshold.JumpJoint
import Mathlib.MeasureTheory.Integral.DominatedConvergence

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal InnerProductSpace
namespace Asymptotics.PowerLayerMixedTransform

noncomputable def scoreChar (u : ℝ) (S : ℝ → ℝ) (n : ℕ) (x : ℝ) : ℂ :=
  Complex.exp ((↑((sqrt (n:ℝ))⁻¹*⟪S x,u⟫_ℝ):ℂ)*Complex.I)

theorem scoreChar_measurable (u : ℝ) {S : ℝ → ℝ} (hS : Measurable S) (n : ℕ) :
    Measurable (scoreChar u S n) := by unfold scoreChar; fun_prop

theorem scoreChar_norm (u : ℝ) (S : ℝ → ℝ) (n : ℕ) (x : ℝ) :
    ‖scoreChar u S n x‖=1 := by simp [scoreChar,Complex.norm_exp]

theorem sqrt_inv_tendsto : Tendsto (fun n : ℕ ↦ (sqrt (n:ℝ))⁻¹) atTop (𝓝 0) :=
  (tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).inv_tendsto_atTop

/-- A rare-window tilt and a regular continuous-at-contact score
decorrelate at the scale needed for the product of n transforms. -/
theorem cross_vanish {a : ℝ} (ha : 0<a) (h : ℝ → ℝ) (hh : Measurable h)
    (hh0 : ∀ z,0≤h z) (hhI : Integrable ((Ici (0:ℝ)).indicator h))
    (S : ℝ → ℝ) (hS : Measurable S) (hSc : ContinuousAt S 0) (u : ℝ) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ d,h ((n:ℝ)*d)*‖scoreChar u S n d-1‖ ∂expMeasure a))
      atTop (𝓝 0) := by
  let F (n : ℕ) (z : ℝ) := (Ici (0:ℝ)).indicator h z *
    ‖scoreChar u S n (z/(n:ℝ))-1‖ * exp (-a*z/(n:ℝ))
  have hD : Tendsto (fun n ↦ ∫ z,F n z) atTop (𝓝 0) := by
    have ht := tendsto_integral_of_dominated_convergence (μ:=volume)
      (fun z ↦ 2*‖(Ici (0:ℝ)).indicator h z‖) (F:=F)
      (fun n ↦ by unfold F; exact (((hh.indicator measurableSet_Ici).mul
        ((((scoreChar_measurable u hS n).comp (by fun_prop)).sub_const 1).norm)).mul
        (by fun_prop)).aestronglyMeasurable)
      (hhI.norm.const_mul 2)
      (fun n ↦ ae_of_all _ fun z ↦ by
        by_cases hz : 0≤z
        · unfold F
          have hf : ‖scoreChar u S n (z/(n:ℝ))-1‖≤2 := by
            exact (norm_sub_le _ _).trans (by rw [scoreChar_norm,norm_one]; norm_num)
          have he : exp (-a*z/(n:ℝ))≤1 := exp_le_one_iff.mpr
            (div_nonpos_of_nonpos_of_nonneg (by nlinarith) (Nat.cast_nonneg _))
          rw [norm_mul,norm_mul,Real.norm_eq_abs (exp _),abs_of_pos (exp_pos _),
            Real.norm_of_nonneg (norm_nonneg _)]
          calc
            _ ≤ ‖(Ici (0:ℝ)).indicator h z‖*‖scoreChar u S n (z/(n:ℝ))-1‖ :=
              mul_le_of_le_one_right (by positivity) he
            _ ≤ _ := by rw [mul_comm 2]; exact mul_le_mul_of_nonneg_left hf (norm_nonneg _)
        · simp [F,indicator_of_notMem (show z∉Ici 0 from hz)])
      (f:=fun _ : ℝ ↦ (0:ℝ)) (ae_of_all _ fun z ↦ by
        have hz : Tendsto (fun n : ℕ ↦ z/(n:ℝ)) atTop (𝓝 0) :=
          tendsto_const_nhds.div_atTop tendsto_natCast_atTop_atTop
        have hs := hSc.tendsto.comp hz
        have harg : Tendsto (fun n : ℕ ↦ (sqrt (n:ℝ))⁻¹*⟪S (z/(n:ℝ)),u⟫_ℝ) atTop (𝓝 0) := by
          have H := sqrt_inv_tendsto.mul (hs.inner (tendsto_const_nhds (x:=u)))
          simpa [Function.comp_def] using H
        have hc : Tendsto (fun n : ℕ ↦ scoreChar u S n (z/(n:ℝ))) atTop (𝓝 1) := by
          have H := Complex.continuous_exp.continuousAt.tendsto.comp
            ((Complex.continuous_ofReal.continuousAt.tendsto.comp harg).mul_const Complex.I)
          simpa [scoreChar,Function.comp_def] using H
        have hd := (hc.sub_const 1).norm
        have he : Tendsto (fun n : ℕ ↦ exp (-a*z/(n:ℝ))) atTop (𝓝 1) := by
          have H := Real.continuous_exp.continuousAt.tendsto.comp
            (tendsto_const_nhds.div_atTop (a:= -a*z) (tendsto_natCast_atTop_atTop (R:=ℝ)))
          simpa [Function.comp_def] using H
        simpa [F] using (hd.const_mul ((Ici (0:ℝ)).indicator h z)).mul he)
    simpa [F] using ht
  have H := hD.const_mul a
  refine (show Tendsto (fun n ↦ a*∫ z,F n z) atTop (𝓝 0) by simpa using H).congr' ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  let g (z : ℝ) := h z*‖scoreChar u S n (z/(n:ℝ))-1‖
  have he : (fun d ↦ g ((n:ℝ)*d)) =
      fun d ↦ h ((n:ℝ)*d)*‖scoreChar u S n d-1‖ := by
    funext d
    have hnR : (n:ℝ)≠0 := by exact_mod_cast hn.ne'
    simp [g,show (n:ℝ)*d/(n:ℝ)=d by field_simp]
  rw [← he,PowerLayerExperiment.scaled_integral ha hn g]
  congr 1
  apply integral_congr_ae
  apply ae_of_all
  intro z
  by_cases hz : 0≤z
  · simp [F,g,indicator_of_mem (show z∈Ici (0:ℝ) from hz)]
  · simp [F,g,indicator_of_notMem (show z∉Ici (0:ℝ) from hz)]


variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem scoreChar_prod {ν : Measure ℝ} (s : IIDSample P ν) (u : ℝ) (S : ℝ→ℝ)
    (n : ℕ) (ω : Ω) :
    (∏ i : Fin n,scoreChar u S n (s.obs i ω)) =
      Complex.exp ((↑⟪normalizedScore s S n ω,u⟫_ℝ:ℂ)*Complex.I) := by
  rw [normalizedScore_eq_fin,finNormalizedScore,real_inner_smul_left,sum_inner]
  simp only [scoreChar,← Complex.exp_sum,Finset.mul_sum,Complex.ofReal_sum,
    Complex.ofReal_mul,Finset.sum_mul]

theorem bounded_integrable {ν : Measure ℝ} [IsProbabilityMeasure ν] {f : ℝ→ℂ}
    (hf : Measurable f) (hb : ∀ x,‖f x‖≤1) : Integrable f ν :=
  ⟨hf.aestronglyMeasurable,HasFiniteIntegral.of_bounded (C:=1) (ae_of_all _ hb)⟩

theorem mean_norm_le_one {ν : Measure ℝ} [IsProbabilityMeasure ν] {f : ℝ→ℂ}
    (hf : Measurable f) (hb : ∀ x,‖f x‖≤1) : ‖∫ x,f x ∂ν‖≤1 := by
  apply (norm_integral_le_integral_norm _).trans
  simpa using integral_mono (bounded_integrable (ν:=ν) hf hb).norm (integrable_const (1:ℝ)) hb

theorem product_integral {ν : Measure ℝ} (s : IIDSample P ν) (f : ℝ→ℂ) (hf : Measurable f)
    (n : ℕ) : (∫ ω,∏ i : Fin n,f (s.obs i ω) ∂P)=(∫ x,f x ∂ν)^n := by
  rw [(s.independent.precomp Fin.val_injective).integral_fun_prod_comp
    (fun i : Fin n ↦ (s.law i).aemeasurable) (fun _ ↦ hf.aestronglyMeasurable)]
  have he (i : Fin n) : (∫ ω,f (s.obs i ω) ∂P)=∫ x,f x ∂ν :=
    (s.law i).integral_comp hf.aestronglyMeasurable
  simp_rw [he]
  simp

/-- A joint Laplace--Fourier transform: the layer tests and the ordinary
score have a product limit. The continuous-at-contact score condition
is satisfied by the exponential sufficient statistic and PGW's smooth
bulk scores. -/
theorem mixed_laplace_fourier {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (g : ℝ→ℝ) (hg : Measurable g) (hg0 : ∀ x,0≤g x)
    (hgi : Integrable ((Ici (0:ℝ)).indicator g))
    (S : ℝ→ℝ) (hS : Measurable S) (hSc : ContinuousAt S 0)
    {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (hCLT : TendstoInDistribution (normalizedScore s S) atTop id (fun _ ↦ P) Q)
    (u : ℝ) :
    Tendsto (fun n ↦ ∫ ω,
      (↑(exp (-(∑ i : Fin n,g ((n:ℝ)*s.obs i ω)))):ℂ) *
      Complex.exp ((↑⟪normalizedScore s S n ω,u⟫_ℝ:ℂ)*Complex.I) ∂P)
      atTop (𝓝 ((↑(exp (-a*(∫ z,(Ici (0:ℝ)).indicator (fun z ↦ 1-exp (-g z)) z))):ℂ) *
        charFun Q u)) := by
  let ν := expMeasure a
  let := isProbabilityMeasure_expMeasure ha
  let f (n : ℕ) (x : ℝ) : ℂ := ↑(exp (-g ((n:ℝ)*x)))
  let c (n : ℕ) := scoreChar u S n
  let F (n : ℕ) := ∫ x,f n x ∂ν
  let C (n : ℕ) := ∫ x,c n x ∂ν
  let Z (n : ℕ) := ∫ x,f n x*c n x ∂ν
  let h (z : ℝ) := 1-exp (-g z)
  have hf (n : ℕ) : Measurable (f n) := by unfold f; fun_prop
  have hc (n : ℕ) : Measurable (c n) := scoreChar_measurable u hS n
  have hfB (n : ℕ) (x : ℝ) : ‖f n x‖≤1 := by
    unfold f
    rw [Complex.norm_real,Real.norm_eq_abs,abs_of_pos (exp_pos _)]
    exact exp_le_one_iff.mpr (neg_nonpos.mpr (hg0 _))
  have hcB (n : ℕ) (x : ℝ) : ‖c n x‖≤1 := (scoreChar_norm _ _ _ _).le
  have hfcB (n : ℕ) (x : ℝ) : ‖f n x*c n x‖≤1 := by
    rw [norm_mul]
    exact (mul_le_of_le_one_right (norm_nonneg _) (hcB n x)).trans (hfB n x)
  have hfi (n : ℕ) : Integrable (f n) ν := bounded_integrable (hf n) (hfB n)
  have hci (n : ℕ) : Integrable (c n) ν := bounded_integrable (hc n) (hcB n)
  have hzI (n : ℕ) : Integrable (fun x ↦ f n x*c n x) ν :=
    bounded_integrable ((hf n).mul (hc n)) (hfcB n)
  have hh : Measurable h := by unfold h; fun_prop
  have hh0 (z : ℝ) : 0≤h z := sub_nonneg.mpr (exp_le_one_iff.mpr (neg_nonpos.mpr (hg0 z)))
  have hhB (z : ℝ) : h z≤g z := by unfold h; linarith [add_one_le_exp (-g z)]
  have hhI : Integrable ((Ici (0:ℝ)).indicator h) := hgi.mono'
    (hh.indicator measurableSet_Ici).aestronglyMeasurable (ae_of_all _ fun z ↦ by
      by_cases hz : 0≤z
      · simp only [indicator_of_mem (show z∈Ici (0:ℝ) from hz),Real.norm_eq_abs]
        rw [abs_of_nonneg (hh0 z)]
        exact hhB z
      · simp [indicator_of_notMem (show z∉Ici (0:ℝ) from hz)])
  have hscaled := PowerLayerExperiment.scaled_integral_limit ha h hh hhI
  have hCross := cross_vanish ha h hh hh0 hhI S hS hSc u
  have hC : Tendsto C atTop (𝓝 1) := by
    have H := tendsto_integral_of_dominated_convergence (μ:=ν)
      (fun _ : ℝ ↦ (1:ℝ)) (fun n ↦ (hc n).aestronglyMeasurable)
      (integrable_const _) (fun n ↦ ae_of_all _ (hcB n))
      (f:=fun _ : ℝ ↦ (1:ℂ)) (ae_of_all _ fun x ↦ by
        have ht := (sqrt_inv_tendsto.mul_const ⟪S x,u⟫_ℝ)
        have H := Complex.continuous_exp.continuousAt.tendsto.comp
          ((Complex.continuous_ofReal.continuousAt.tendsto.comp ht).mul_const Complex.I)
        simpa [c,scoreChar,Function.comp_def] using H)
    simpa [C] using H
  have hFdiff (n : ℕ) : F n-1= -(↑(∫ x,h ((n:ℝ)*x) ∂ν):ℂ) := by
    have hhi : Integrable (fun x ↦ h ((n:ℝ)*x)) ν := by
      apply Integrable.mono' (integrable_const (1:ℝ))
        ((hh.comp (by fun_prop)).aestronglyMeasurable)
      apply ae_of_all
      intro x
      change ‖h ((n:ℝ)*x)‖≤1
      rw [Real.norm_eq_abs,abs_of_nonneg (hh0 _)]
      unfold h
      linarith [exp_pos (-g ((n:ℝ)*x))]
    rw [← integral_complex_ofReal]
    have he : (fun x ↦ (-((h ((n:ℝ)*x)):ℂ)))=fun x ↦ f n x-1 := by
      funext x
      simp [f,h]
    rw [← integral_neg,he,integral_sub (hfi n) (integrable_const _)]
    simp [F]
  have hDisc : Tendsto (fun n : ℕ ↦ (n:ℝ)*‖Z n-F n*C n‖) atTop (𝓝 0) := by
    have hUpper := hCross.add (hscaled.mul ((hC.sub_const 1).norm))
    simp only [sub_self,norm_zero,mul_zero,add_zero] at hUpper
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hUpper
      (Eventually.of_forall fun n ↦ by positivity)
    apply Eventually.of_forall
    intro n
    have hA : Z n-F n*C n =
        (∫ x,(f n x-1)*(c n x-1) ∂ν)-(F n-1)*(C n-1) := by
      have he : (fun x ↦ (f n x-1)*(c n x-1))=
          fun x ↦ f n x*c n x-f n x-c n x+1 := by funext x; ring
      have h₁ : Integrable (fun x ↦ f n x*c n x-f n x) ν := (hzI n).sub (hfi n)
      have h₂ : Integrable (fun x ↦ f n x*c n x-f n x-c n x) ν := h₁.sub (hci n)
      rw [he,integral_add h₂ (integrable_const (1:ℂ)),integral_sub h₁ (hci n),
        integral_sub (hzI n) (hfi n)]
      simp [F,C,Z]
      ring
    rw [hA]
    have hnorm : ‖∫ x,(f n x-1)*(c n x-1) ∂ν‖≤
        ∫ x,h ((n:ℝ)*x)*‖c n x-1‖ ∂ν := by
      apply (norm_integral_le_integral_norm _).trans
      apply le_of_eq
      apply integral_congr_ae
      apply ae_of_all
      intro x
      change ‖(f n x-1)*(c n x-1)‖=h ((n:ℝ)*x)*‖c n x-1‖
      rw [norm_mul,show f n x-1= -(↑(h ((n:ℝ)*x)):ℂ) by simp [f,h],
        norm_neg,Complex.norm_real,Real.norm_eq_abs,abs_of_nonneg (hh0 _)]
    have hHnon : 0≤∫ x,h ((n:ℝ)*x) ∂ν := integral_nonneg fun _ ↦ hh0 _
    have hnorm2 : ‖(F n-1)*(C n-1)‖=(∫ x,h ((n:ℝ)*x) ∂ν)*‖C n-1‖ := by
      rw [norm_mul,hFdiff,norm_neg,Complex.norm_real,Real.norm_eq_abs,abs_of_nonneg hHnon]
    have H := (norm_sub_le _ _).trans (add_le_add hnorm hnorm2.le)
    exact (mul_le_mul_of_nonneg_left H (Nat.cast_nonneg n)).trans_eq (by ring)
  have hP : Tendsto (fun n ↦ ‖(Z n)^n-(F n*C n)^n‖) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hDisc
      (fun _ ↦ norm_nonneg _)
    intro n
    apply Threshold.jump_pow_difference
    · exact mean_norm_le_one ((hf n).mul (hc n)) (hfcB n)
    · rw [norm_mul]
      exact (mul_le_of_le_one_right (norm_nonneg _) (mean_norm_le_one (ν:=ν) (hc n) (hcB n))).trans
        (mean_norm_le_one (ν:=ν) (hf n) (hfB n))
  have hFpow : Tendsto (fun n ↦ (F n)^n) atTop
      (𝓝 (↑(exp (-a*(∫ z,(Ici (0:ℝ)).indicator h z))):ℂ)) := by
    have H := Complex.continuous_ofReal.continuousAt.tendsto.comp
      (PowerLayerExperiment.laplace_functional ha s g hg hg0 hgi)
    refine H.congr fun n ↦ ?_
    rw [Function.comp_apply,← product_integral s (f n) (hf n) n,← integral_complex_ofReal]
    apply integral_congr_ae
    apply ae_of_all
    intro ω
    simp [f,← Complex.exp_sum,Finset.sum_neg_distrib]
  have hCpow : Tendsto (fun n ↦ (C n)^n) atTop (𝓝 (charFun Q u)) := by
    have H := hCLT.tendsto_charFun u
    rw [Measure.map_id] at H
    refine H.congr fun n ↦ ?_
    rw [charFun_apply,integral_map (hCLT.forall_aemeasurable n) (by fun_prop),
      ← product_integral s (c n) (hc n) n]
    apply integral_congr_ae
    apply ae_of_all
    intro ω
    exact (scoreChar_prod s u S n ω).symm
  have hMain := hFpow.mul hCpow
  have hErr : Tendsto (fun n ↦ (Z n)^n-(F n*C n)^n) atTop (𝓝 0) :=
    tendsto_zero_iff_norm_tendsto_zero.mpr hP
  have H := hErr.add hMain
  simp only [zero_add] at H
  refine H.congr fun n ↦ ?_
  rw [← mul_pow,sub_add_cancel,← product_integral s (fun x ↦ f n x*c n x)
    ((hf n).mul (hc n)) n]
  apply integral_congr_ae
  apply ae_of_all
  intro ω
  change (∏ i : Fin n,f n (s.obs i ω)*c n (s.obs i ω))=_
  rw [Finset.prod_mul_distrib,show (∏ i : Fin n,c n (s.obs i ω))=
    Complex.exp ((↑⟪normalizedScore s S n ω,u⟫_ℝ:ℂ)*Complex.I) from scoreChar_prod s u S n ω]
  unfold f
  simp [← Complex.exp_sum,Finset.sum_neg_distrib]


theorem exponential_score_clt {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    TendstoInDistribution (normalizedScore s (fun d ↦ d-a⁻¹)) atTop id (fun _ ↦ P)
      (gaussianReal 0 ((a^2)⁻¹:ℝ).toNNReal) := by
  have H := Threshold.exponential_mean_limit ha s
  have he : normalizedScore s (fun d ↦ d-a⁻¹)=rootNError (empiricalMean s id) a⁻¹ := by
    funext n ω
    by_cases hn : n=0
    · simp [hn,normalizedScore,rootNError]
    · have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn)
      have hs := sqrt_pos.mpr hnR
      simp only [normalizedScore,rootNError,empiricalMean,smul_eq_mul,id_eq,
        Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
      field_simp
      rw [sq_sqrt hnR.le]
  rwa [he]

/-- The actual exponential bulk score has the mixed Gaussian and layer
Laplace transform, with no CLT hypothesis. -/
theorem exponential_mixed {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (g : ℝ→ℝ) (hg : Measurable g) (hg0 : ∀ x,0≤g x)
    (hgi : Integrable ((Ici (0:ℝ)).indicator g)) (u : ℝ) :
    Tendsto (fun n ↦ ∫ ω,
      (↑(exp (-(∑ i : Fin n,g ((n:ℝ)*s.obs i ω)))):ℂ) *
      Complex.exp ((↑⟪normalizedScore s (fun d ↦ d-a⁻¹) n ω,u⟫_ℝ:ℂ)*Complex.I) ∂P)
      atTop (𝓝 ((↑(exp (-a*(∫ z,(Ici (0:ℝ)).indicator (fun z ↦ 1-exp (-g z)) z))):ℂ) *
        charFun (gaussianReal 0 ((a^2)⁻¹:ℝ).toNNReal) u)) :=
  mixed_laplace_fourier ha s g hg hg0 hgi (fun d ↦ d-a⁻¹) (by fun_prop)
    (by fun_prop) (exponential_score_clt ha s) u

end Asymptotics.PowerLayerMixedTransform
