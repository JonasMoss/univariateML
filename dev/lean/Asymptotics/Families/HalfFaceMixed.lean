module
public import Asymptotics.Families.Twopiece2HalfJoint
public import Asymptotics.Families.Twopiece2PoissonWindows
public import Asymptotics.Endpoint.RareWindowMixed
public import Asymptotics.Endpoint.TriangCharacteristic
import all Asymptotics.Threshold.JumpJoint

set_option linter.style.header false
set_option linter.unusedSectionVars false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal
namespace Asymptotics.HalfFaceMixed

variable {ν : Measure ℝ} [IsProbabilityMeasure ν]
variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]

@[expose] noncomputable def scoreChar (u : E) (S : ℝ → E) (n : ℕ) (x : ℝ) : ℂ :=
  Complex.exp ((↑((Real.sqrt (n : ℝ))⁻¹ * ⟪S x, u⟫) : ℂ) * Complex.I)

/-- Rare windows of a positive continuous half density carry negligible
root-n score characteristic mass, even for unbounded square-integrable scores. -/
theorem rare_score {c D : ℝ} (edge : Edge.EdgeLaw ν c 1) (hD : 0<D)
    {S : ℝ → E} (hs : Measurable S) (hS : MemLp S 2 ν) (u : E) :
    Tendsto (fun n : ℕ ↦ (n:ℝ) * ∫ x in Iic (D/n),
      ‖scoreChar u S n x - ∫ y, scoreChar u S n y ∂ν‖ ∂ν)
      atTop (𝓝 0) := by
  let a (n : ℕ) := D/(n:ℝ)
  let g := scoreChar u S
  let m (n : ℕ) := ∫ y,g n y ∂ν
  have hmass : Tendsto (fun n : ℕ ↦ (n:ℝ)*ν.real (Iic (a n))) atTop (𝓝 (c*D)) := by
    have h := Edge.scaled_tail edge (c*D) (mul_pos edge.coefficient_pos hD)
    rw [Real.rpow_one] at h
    apply h.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    have hn' : (n:ℝ) ≠ 0 := Nat.cast_ne_zero.mpr hn.ne'
    have he : c*D/Edge.scale c 1 n=a n := by
      simp [Edge.scale,a]
      field_simp [edge.coefficient_pos.ne',hn']
    rw [he]
  have ha : Tendsto a atTop (𝓝 0) := by
    simpa [a,div_eq_mul_inv] using
      (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).const_mul D
  have hrare : ∀ᵐ x ∂ν, ∀ᶠ n in atTop, a n<x := by
    filter_upwards [edge.distance_pos] with x hx
    exact ha.eventually (Iio_mem_nhds hx)
  change Tendsto (fun n : ℕ ↦ (n:ℝ) * ∫ x in Iic (a n), ‖g n x-m n‖ ∂ν) atTop (𝓝 0)
  have h1 := Threshold.scoreChar_rare_tendsto u hs hS hrare hmass
  have hm := Threshold.scoreChar_mean_tendsto (ν:=ν) u hs
  have h2 := (hm.sub (tendsto_const_nhds (x:=(1:ℂ)))).norm
  rw [sub_self,norm_zero] at h2
  have hlim := h1.add (hmass.mul h2)
  change Tendsto (fun n : ℕ ↦ (n:ℝ)* (∫ x in Iic (a n), ‖g n x-1‖ ∂ν) + (n:ℝ)*ν.real (Iic (a n))*‖m n-1‖) atTop (𝓝 (0 + (c*D)*0)) at hlim
  rw [mul_zero,add_zero] at hlim
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hlim
    (fun n ↦ mul_nonneg (Nat.cast_nonneg _) (integral_nonneg fun _ ↦ norm_nonneg _))
  intro n
  have gi := Threshold.scoreChar_integrable (ν:=ν) u hs n
  have hi : (∫ x in Iic (a n),‖g n x-m n‖ ∂ν) ≤
      (∫ x in Iic (a n),‖g n x-1‖ ∂ν)+ν.real (Iic (a n))*‖m n-1‖ := by
    calc
      _ ≤ ∫ x in Iic (a n), (‖g n x-1‖+‖m n-1‖) ∂ν := by
        apply integral_mono
        · exact (gi.sub (integrable_const (m n))).norm.integrableOn
        · exact ((gi.sub (integrable_const 1)).norm.add (integrable_const _)).integrableOn
        · intro x
          change ‖g n x-m n‖ ≤ ‖g n x-1‖+‖m n-1‖
          rw [show g n x-m n=(g n x-1)-(m n-1) by ring]
          exact norm_sub_le _ _
      _ = _ := by
        have hI : Integrable (fun x ↦ ‖g n x-1‖) (ν.restrict (Iic (a n))) :=
          (gi.sub (integrable_const 1)).norm.integrableOn
        rw [integral_add hI (integrable_const ‖m n-1‖),
          integral_const,smul_eq_mul,measureReal_def,Measure.restrict_apply_univ]
        rfl
  calc
    _ ≤ (n:ℝ)*((∫ x in Iic (a n),‖g n x-1‖ ∂ν)+ν.real (Iic (a n))*‖m n-1‖) :=
      mul_le_mul_of_nonneg_left hi (Nat.cast_nonneg _)
    _ = _ := by dsimp only; ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Any measurable rare-window sum, including a signed finite projection
of crossing marks, asymptotically factors from the bulk score product.
No edge process convergence or score normality is assumed for this bound. -/
theorem mixed_window {c D : ℝ} (edge : Edge.EdgeLaw ν c 1) (hD : 0<D)
    (s : IIDSample P ν) {S : ℝ → E} (hs : Measurable S) (hS : MemLp S 2 ν)
    (u : E) (w : ℕ → ℝ → ℝ) (hw : ∀ n,Measurable (w n))
    (hz : ∀ (n : ℕ) (x : ℝ), D/(n:ℝ)<x → w n x=0) (t : ℝ) :
    Tendsto (fun n : ℕ ↦
      ‖(∫ ω in {ω | t < ∑ i ∈ Finset.range n,w n (s.obs i ω)},
          ∏ i ∈ Finset.range n,scoreChar u S n (s.obs i ω) ∂P) -
        (P.real {ω | t < ∑ i ∈ Finset.range n,w n (s.obs i ω)} : ℂ) *
          (∫ x,scoreChar u S n x ∂ν)^n‖) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
    (rare_score edge hD hs hS u) (fun _ ↦ norm_nonneg _) 
  intro n
  exact Endpoint.rare_window_mixed_bound s (w n) (scoreChar u S n)
    (hw n) (Threshold.scoreChar_measurable u hs n)
    (fun x ↦ (Threshold.scoreChar_norm u S n x).le)
    (Iic (D/(n:ℝ))) measurableSet_Iic (fun x hx ↦ hz n x (lt_of_not_ge hx)) n t

/-- Covariance of bounded complex marks. This is a one-observation
identity and bound, independent of the edge shape. -/
theorem product_covariance (A B : ℝ→ℂ) (hA : Measurable A) (hB : Measurable B)
    (ha1 : ∀ x,‖A x‖≤1) (hb1 : ∀ x,‖B x‖≤1) (n : ℕ) :
    ‖(∫ x,A x*B x ∂ν)^n-(∫ x,A x ∂ν)^n*(∫ x,B x ∂ν)^n‖ ≤
      (n:ℝ)*(∫ x,‖A x-1‖*‖B x-∫ y,B y ∂ν‖ ∂ν) := by
  let m := ∫ x,B x ∂ν
  let a := ∫ x,A x ∂ν
  let d := ∫ x,A x*B x ∂ν
  have hAi : Integrable A ν :=
    ⟨hA.aestronglyMeasurable,HasFiniteIntegral.of_bounded (ae_of_all _ ha1)⟩
  have hBi : Integrable B ν :=
    ⟨hB.aestronglyMeasurable,HasFiniteIntegral.of_bounded (ae_of_all _ hb1)⟩
  have hDb (x : ℝ) : ‖A x*B x‖≤1 := by
    rw [norm_mul]
    exact (mul_le_of_le_one_right (norm_nonneg _) (hb1 x)).trans (ha1 x)
  have hDi : Integrable (fun x ↦ A x*B x) ν :=
    ⟨(hA.mul hB).aestronglyMeasurable,HasFiniteIntegral.of_bounded (ae_of_all _ hDb)⟩
  have ha : ‖a‖≤1 := by simpa [a] using norm_integral_le_of_norm_le_const (μ:=ν) (ae_of_all _ ha1)
  have hm : ‖m‖≤1 := by simpa [m] using norm_integral_le_of_norm_le_const (μ:=ν) (ae_of_all _ hb1)
  have hd : ‖d‖≤1 := by simpa [d] using norm_integral_le_of_norm_le_const (μ:=ν) (ae_of_all _ hDb)
  have ham : ‖a*m‖≤1 := by rw [norm_mul]; exact (mul_le_of_le_one_right (norm_nonneg _) hm).trans ha
  let f := fun x ↦ (A x-1)*(B x-m)
  have he (x : ℝ) : f x=A x*B x-A x*m-B x+m := by dsimp [f]; ring
  have hfi : Integrable f ν := by
    apply (((hDi.sub (hAi.mul_const m)).sub hBi).add (integrable_const m)).congr
    exact ae_of_all _ fun x ↦ (he x).symm
  have heI : (∫ x,f x ∂ν)=d-a*m := by
    simp_rw [he]
    rw [integral_add (f:=fun x ↦ A x*B x-A x*m-B x) (g:=fun _ ↦ m) ((hDi.sub (hAi.mul_const m)).sub hBi) (integrable_const m),
      integral_sub (f:=fun x ↦ A x*B x-A x*m) (hDi.sub (hAi.mul_const m)) hBi,integral_sub hDi (hAi.mul_const m),
      integral_mul_const,integral_const]
    simp only [probReal_univ,one_smul]
    change d-a*m-m+m=d-a*m
    ring
  have hle : ‖d-a*m‖≤∫ x,‖A x-1‖*‖B x-m‖ ∂ν := by
    rw [← heI]
    simpa only [f,norm_mul] using norm_integral_le_integral_norm (μ:=ν) f
  change ‖d^n-a^n*m^n‖ ≤ _
  rw [← mul_pow]
  exact (Endpoint.Triang.pow_close d (a*m) hd ham n).trans
    (mul_le_mul_of_nonneg_left hle (Nat.cast_nonneg _))

/-- Complex multiplicative crossing tests factor from the bulk score.
This works for characteristic tests and nonnegative Laplace tests, so
requires no continuity of the limiting crossing-sum distribution. -/
theorem mixed_product {c D : ℝ} (edge : Edge.EdgeLaw ν c 1) (hD : 0<D)
    {S : ℝ → E} (hs : Measurable S) (hS : MemLp S 2 ν)
    (u : E) (A : ℕ → ℝ → ℂ) (hA : ∀ n,Measurable (A n))
    (hbound : ∀ n x, ‖A n x‖≤1)
    (hz : ∀ (n : ℕ) (x : ℝ), D/(n:ℝ)<x → A n x=1) :
    Tendsto (fun n : ℕ ↦
      ‖(∫ x,A n x * scoreChar u S n x ∂ν)^n -
        (∫ x,A n x ∂ν)^n * (∫ x,scoreChar u S n x ∂ν)^n‖)
      atTop (𝓝 0) := by
  have hlim := (rare_score edge hD hs hS u).const_mul 2
  rw [mul_zero] at hlim
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hlim
    (fun _ ↦ norm_nonneg _)
  intro n
  let B := scoreChar u S n
  let m := ∫ x,B x ∂ν
  let a := ∫ x,A n x ∂ν
  let d := ∫ x,A n x*B x ∂ν
  have hAi : Integrable (A n) ν :=
    ⟨(hA n).aestronglyMeasurable,HasFiniteIntegral.of_bounded (ae_of_all _ (hbound n))⟩
  have hBi : Integrable B ν := Threshold.scoreChar_integrable u hs n
  have hBn (x : ℝ) : ‖B x‖=1 := Threshold.scoreChar_norm u S n x
  have hDi : Integrable (fun x ↦ A n x*B x) ν :=
    ⟨((hA n).mul (Threshold.scoreChar_measurable u hs n)).aestronglyMeasurable,
      HasFiniteIntegral.of_bounded (ae_of_all _ fun x ↦ by rw [norm_mul,hBn,mul_one];exact hbound n x)⟩
  have ha : ‖a‖≤1 := by simpa [a] using norm_integral_le_of_norm_le_const (μ:=ν) (ae_of_all _ (hbound n))
  have hm : ‖m‖≤1 := by simpa [m] using norm_integral_le_of_norm_le_const (μ:=ν) (ae_of_all _ fun x ↦ (hBn x).le)
  have hd : ‖d‖≤1 := by
    simpa [d] using norm_integral_le_of_norm_le_const (μ:=ν) (ae_of_all _ fun x ↦ by
      rw [norm_mul,hBn,mul_one]; exact hbound n x)
  have ham : ‖a*m‖≤1 := by rw [norm_mul]; exact (mul_le_of_le_one_right (norm_nonneg _) hm).trans ha
  let f := fun x ↦ (A n x-1)*(B x-m)
  have he (x : ℝ) : f x=A n x*B x-A n x*m-B x+m := by dsimp [f]; ring
  have hfi : Integrable f ν := by
    apply (((hDi.sub (hAi.mul_const m)).sub hBi).add (integrable_const m)).congr
    exact ae_of_all _ fun x ↦ (he x).symm
  have heI : (∫ x,f x ∂ν)=d-a*m := by
    simp_rw [he]
    rw [integral_add (f:=fun x ↦ A n x*B x-A n x*m-B x) (g:=fun _ ↦ m) ((hDi.sub (hAi.mul_const m)).sub hBi) (integrable_const m),
      integral_sub (f:=fun x ↦ A n x*B x-A n x*m) (hDi.sub (hAi.mul_const m)) hBi,integral_sub hDi (hAi.mul_const m),
      integral_mul_const,integral_const]
    simp only [probReal_univ,one_smul]
    change d-a*m-m+m=d-a*m
    ring
  have hle : ‖d-a*m‖≤2*(∫ x in Iic (D/(n:ℝ)),‖B x-m‖ ∂ν) := by
    rw [← heI, ← integral_const_mul, ← integral_indicator measurableSet_Iic]
    apply (norm_integral_le_integral_norm _).trans
    apply integral_mono hfi.norm
      (((hBi.sub (integrable_const m)).norm.const_mul 2).indicator measurableSet_Iic)
    intro x
    by_cases hx : x∈Iic (D/(n:ℝ))
    · rw [indicator_of_mem hx]
      change ‖(A n x-1)*(B x-m)‖≤2*‖B x-m‖
      rw [norm_mul]
      exact mul_le_mul_of_nonneg_right ((norm_sub_le _ _).trans (by rw [norm_one]; linarith [hbound n x])) (norm_nonneg _)
    · rw [indicator_of_notMem hx]
      simp [f,hz n x (lt_of_not_ge hx)]
  change ‖d^n-a^n*m^n‖ ≤ 2*((n:ℝ)*∫ x in Iic (D/(n:ℝ)),‖B x-m‖ ∂ν)
  rw [← mul_pow]
  calc
    _ ≤ (n:ℝ)*‖d-a*m‖ := Endpoint.Triang.pow_close d (a*m) hd ham n
    _ ≤ (n:ℝ)*(2*(∫ x in Iic (D/(n:ℝ)),‖B x-m‖ ∂ν)) := mul_le_mul_of_nonneg_left hle (Nat.cast_nonneg _)
    _ = _ := by ring

/-- Iid test products retain the one-observation power identity for
arbitrary bounded complex marks. -/
theorem iid_product (s : IIDSample P ν) (f : ℝ→ℂ) (hf : Measurable f) (n : ℕ) :
    (∫ w,∏ i : Fin n,f (s.obs i w) ∂P)=(∫ x,f x ∂ν)^n := by
  rw [(s.independent.precomp Fin.val_injective).integral_fun_prod_comp
    (fun i : Fin n ↦ (s.law i).aemeasurable) (fun _ ↦ hf.aestronglyMeasurable)]
  have he (i : Fin n) : (∫ w,f (s.obs i w) ∂P)=∫ x,f x ∂ν :=
    (s.law i).integral_comp hf.aestronglyMeasurable
  simp_rw [he]
  simp

/-- Mixed finite-grid Laplace/characteristic test, directly on the same
iid sample. The bulk exponent is the ordinary normalized score. -/
theorem mixed_laplace {c D : ℝ} (edge : Edge.EdgeLaw ν c 1) (hD : 0<D)
    (s : IIDSample P ν) {S : ℝ→E} (hs : Measurable S) (hS : MemLp S 2 ν)
    (u : E) (F : ℝ→ℝ) (hF : Measurable F) (hn : ∀ x,0≤F x)
    (hz : ∀ x, D≤x → F x=0) :
    Tendsto (fun n : ℕ ↦
      ‖(∫ w, (↑(exp (-∑ i : Fin n,F ((n:ℝ)*s.obs i w))):ℂ) *
        Complex.exp ((↑⟪normalizedScore s S n w,u⟫:ℂ)*Complex.I) ∂P) -
        (↑(∫ w,exp (-∑ i : Fin n,F ((n:ℝ)*s.obs i w)) ∂P):ℂ) *
        (∫ w,Complex.exp ((↑⟪normalizedScore s S n w,u⟫:ℂ)*Complex.I) ∂P)‖)
     atTop (𝓝 0) := by
  let A (n : ℕ) (x : ℝ) : ℂ := if n=0 then 1 else ↑(exp (-F ((n:ℝ)*x)))
  have hA (n : ℕ) : Measurable (A n) := by
    by_cases h : n=0
    · simp [A,h]
    · unfold A; simp only [h,ite_false]
      exact Complex.continuous_ofReal.measurable.comp (Real.measurable_exp.comp (hF.comp (show Measurable (fun x : ℝ ↦ (n:ℝ)*x) by fun_prop)).neg)
  have hbound (n : ℕ) (x : ℝ) : ‖A n x‖≤1 := by
    by_cases h : n=0
    · simp [A,h]
    simp only [A,h,ite_false,Complex.norm_real,Real.norm_eq_abs,abs_of_pos (exp_pos _)]
    exact exp_le_one_iff.mpr (neg_nonpos.mpr (hn _))
  have he (n : ℕ) (w : Ω) :
      (∏ i : Fin n,A n (s.obs i w))= (↑(exp (-∑ i : Fin n,F ((n:ℝ)*s.obs i w))):ℂ) := by
    by_cases h : n=0
    · subst n; simp [A]
    simp only [A,h,ite_false,← Complex.ofReal_prod,← exp_sum,Finset.sum_neg_distrib]
  have H := mixed_product edge hD hs hS u A hA hbound (by
    intro n x hx
    by_cases h : n=0
    · subst n
      simp [A]
    · have hp : 0<(n:ℝ) := Nat.cast_pos.mpr (Nat.pos_of_ne_zero h)
      have hh := (div_lt_iff₀ hp).mp hx
      have hz' : F ((n:ℝ)*x)=0 := hz _ (by linarith)
      simp [A,h,hz'])
  refine H.congr (fun n ↦ ?_)
  rw [← iid_product s (fun x ↦ A n x*scoreChar u S n x) ((hA n).mul (Threshold.scoreChar_measurable u hs n)) n,
    ← iid_product s (A n) (hA n) n,
    show (∫ x,scoreChar u S n x ∂ν)^n = ∫ w,Complex.exp ((↑⟪normalizedScore s S n w,u⟫:ℂ)*Complex.I) ∂P from Threshold.scoreChar_unrestricted s u hs n]
  simp_rw [Finset.prod_mul_distrib,he, show ∀ w, (∏ i : Fin n,scoreChar u S n (s.obs i w)) =
      Complex.exp ((↑⟪normalizedScore s S n w,u⟫:ℂ)*Complex.I) from Threshold.scoreChar_prod s u S n]
  rw [integral_complex_ofReal]

/-- Couple a known marginal crossing transform and a bulk characteristic
limit. The marginal limit of the score can be supplied by its ordinary CLT. -/
theorem mixed_laplace_limit {c D L : ℝ} (edge : Edge.EdgeLaw ν c 1) (hD : 0<D)
    (s : IIDSample P ν) {S : ℝ→E} (hs : Measurable S) (hS : MemLp S 2 ν)
    (u : E) (F : ℝ→ℝ) (hF : Measurable F) (hn : ∀ x,0≤F x)
    (hz : ∀ x, D≤x → F x=0) {z : ℂ}
    (hcross : Tendsto (fun n : ℕ ↦ ∫ w,exp (-∑ i : Fin n,F ((n:ℝ)*s.obs i w)) ∂P) atTop (𝓝 L))
    (hscore : Tendsto (fun n ↦ ∫ w,Complex.exp ((↑⟪normalizedScore s S n w,u⟫:ℂ)*Complex.I) ∂P)
      atTop (𝓝 z)) :
    Tendsto (fun n : ℕ ↦ ∫ w, (↑(exp (-∑ i : Fin n,F ((n:ℝ)*s.obs i w))):ℂ) *
        Complex.exp ((↑⟪normalizedScore s S n w,u⟫:ℂ)*Complex.I) ∂P)
      atTop (𝓝 ((L:ℂ)*z)) := by
  have hm := (Complex.continuous_ofReal.continuousAt.tendsto.comp hcross).mul hscore
  have h := mixed_laplace edge hD s hs hS u F hF hn hz
  have hd := tendsto_zero_iff_norm_tendsto_zero.mpr h
  convert hd.add hm using 1
  · funext n
    dsimp only [Function.comp_apply]
    ring
  · simp

open SgedHalfFaceExperiment in
theorem ged_edge {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    Edge.EdgeLaw (halfLaw v b) (peak v b) 1 := by
  have hcont : Continuous (halfDensity v b) := by
    unfold halfDensity
    exact continuous_const.mul (((Real.continuous_rpow_const hv.le).comp
      (continuous_id.div_const b)).neg.rexp)
  have hzero : halfDensity v b 0=peak v b := by simp [halfDensity,zero_rpow hv.ne']
  rw [← hzero]
  exact Twopiece2PoissonWindows.half_density_edge hcont (halfDensity_nonneg hv hb)
    (by rw [hzero]; exact peak_pos hv hb) _ rfl

open SgedHalfFaceExperiment Twopiece2HalfJoint in
theorem ged_mixed {v b D : ℝ} (hv : 0<v) (hb : 0<b) (hD : 0<D)
    (s : IIDSample P (halfLaw v b)) {S : ℝ→E} (hs : Measurable S) (hS : MemLp S 2 (halfLaw v b))
    (u : E) {k : ℕ} {a d l : Fin k→ℝ} (ha : ∀ j,0<a j)
    (hd : ∀ j,d j≤D) (hl : ∀ j,0≤l j) {z : ℂ}
    (hscore : Tendsto (fun n ↦ ∫ w,Complex.exp ((↑⟪normalizedScore s S n w,u⟫:ℂ)*Complex.I) ∂P)
      atTop (𝓝 z)) :
    Tendsto (fun n : ℕ ↦ ∫ w, (↑(exp (-∑ i : Fin n,cost v a d l ((n:ℝ)*s.obs i w))):ℂ) *
        Complex.exp ((↑⟪normalizedScore s S n w,u⟫:ℂ)*Complex.I) ∂P)
      atTop (𝓝 ((↑(exp (-(peak v b*(∫ x in Ioo (0:ℝ) D,1-exp (-cost v a d l x))))):ℂ)*z)) := by
  letI := half_probability hv hb
  exact mixed_laplace_limit (ged_edge hv hb) hD s hs hS u _ (cost_measurable v a d l)
    (cost_nonneg ha hl) (fun _ hx ↦ cost_zero hv hd hx)
    (ged_crossing_joint hv hb hD s ha hd hl) hscore

open Twopiece2HalfJoint in
theorem student_edge {t b : ℝ} (ht : t∈Icc (0:ℝ) 1) (hb : 0<b) :
    Edge.EdgeLaw (halfStudentLaw t b) (halfStudentDensity t b 0) 1 := by
  apply Twopiece2PoissonWindows.half_density_edge (halfStudentDensity_cont ht)
    (halfStudentDensity_nonneg ht hb) _ _ rfl
  rw [halfStudentDensity_eq ht,SkewStudentNormalCDF.kernelExt]
  positivity

open Twopiece2HalfJoint in
theorem student_mixed {t b D : ℝ} (ht : t∈Icc (0:ℝ) 1) (hb : 0<b) (hD : 0<D)
    (s : IIDSample P (halfStudentLaw t b)) {S : ℝ→E} (hs : Measurable S) (hS : MemLp S 2 (halfStudentLaw t b))
    (u : E) {k : ℕ} {a d l : Fin k→ℝ} (hd : ∀ j,d j≤D) (hl : ∀ j,0≤l j) {z : ℂ}
    (hscore : Tendsto (fun n ↦ ∫ w,Complex.exp ((↑⟪normalizedScore s S n w,u⟫:ℂ)*Complex.I) ∂P)
      atTop (𝓝 z)) :
    Tendsto (fun n : ℕ ↦ ∫ w, (↑(exp (-∑ i : Fin n,studentCost t a d l ((n:ℝ)*s.obs i w))):ℂ) *
        Complex.exp ((↑⟪normalizedScore s S n w,u⟫:ℂ)*Complex.I) ∂P)
      atTop (𝓝 ((↑(exp (-(halfStudentDensity t b 0*(∫ x in Ioo (0:ℝ) D,1-exp (-studentCost t a d l x))))):ℂ)*z)) := by
  letI := halfStudent_probability ht hb
  apply mixed_laplace_limit (student_edge ht hb) hD s hs hS u _
    _ _ _ (student_crossing_joint ht hb s hd hl) hscore
  · unfold studentCost
    apply Finset.measurable_sum
    intro j hj
    by_cases h : t=0 <;> simp only [studentLoss,h,ite_true,ite_false] <;> fun_prop
  · intro u
    exact Finset.sum_nonneg fun j _ ↦ mul_nonneg (hl j) (studentLoss_nonneg ht.1 _)
  · intro u hu
    unfold studentCost
    apply Finset.sum_eq_zero
    intro j hj
    rw [max_eq_right (sub_nonpos.mpr ((hd j).trans hu)),zero_div,studentLoss_zero,mul_zero]

/-- A whole-halfline selection defect is also asymptotically independent
of a bulk score continuous at the join. This uses its integrable spatial
envelope and not a compact-band approximation to the selection kernel. -/
theorem integrable_defect_product {p : ℝ→ℝ} {c : ℝ}
    (hp : Measurable p) (hn : ∀ x,0≤p x) (hc : 0≤c)
    (hbound : ∀ x>0,p x≤c)
    (hν : ν=(volume.restrict (Ioi (0:ℝ))).withDensity (fun x ↦ ENNReal.ofReal (p x)))
    {S : ℝ→E} (hs : Measurable S) (hcont : ContinuousAt S 0)
    (u : E) (A : ℝ→ℝ) (hA : Measurable A) (hA0 : ∀ x,0≤A x)
    (hA1 : ∀ x,A x≤1) (hI : IntegrableOn (fun x ↦ 1-A x) (Ioi 0)) :
    Tendsto (fun n : ℕ ↦
      ‖(∫ x,(A ((n:ℝ)*x):ℂ)*scoreChar u S n x ∂ν)^n -
        (∫ x,(A ((n:ℝ)*x):ℂ) ∂ν)^n * (∫ x,scoreChar u S n x ∂ν)^n‖)
      atTop (𝓝 0) := by
  let B := scoreChar u S
  let m (n : ℕ) := ∫ x,B n x ∂ν
  let F (n : ℕ) (x : ℝ) := (1-A ((n:ℝ)*x))*‖B n x-m n‖
  let G (n : ℕ) (x : ℝ) := p (x/n)*(1-A x)*‖B n (x/n)-m n‖
  have hBn (n : ℕ) (x : ℝ) : ‖B n x‖=1 := Threshold.scoreChar_norm u S n x
  have hm (n : ℕ) : ‖m n‖≤1 := by
    simpa [m] using norm_integral_le_of_norm_le_const (μ:=ν) (ae_of_all _ fun x ↦ (hBn n x).le)
  have hml : Tendsto m atTop (𝓝 1) := Threshold.scoreChar_mean_tendsto u hs
  have hG : Tendsto (fun n : ℕ ↦ ∫ x in Ioi (0:ℝ),G n x) atTop (𝓝 0) := by
    conv_rhs => rw [← integral_zero ℝ ℝ (μ:=volume.restrict (Ioi (0:ℝ)))]
    apply tendsto_integral_filter_of_dominated_convergence (fun x ↦ 2*c*(1-A x))
    · exact Eventually.of_forall fun n ↦
        (((hp.comp (show Measurable (fun x : ℝ ↦ x/(n:ℝ)) by fun_prop)).mul
          (measurable_const.sub hA)).mul
          (((Threshold.scoreChar_measurable u hs n).comp (by fun_prop)).sub_const _).norm).aestronglyMeasurable
    · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn'
      filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
      have hx' : 0<x := hx
      have hD : ‖B n (x/n)-m n‖≤2 :=
        (norm_sub_le _ _).trans (by rw [hBn]; linarith [hm n])
      have h0 := sub_nonneg.mpr (hA1 x)
      rw [show G n x=p (x/n)*(1-A x)*‖B n (x/n)-m n‖ from rfl,
        Real.norm_of_nonneg (by positivity [hn (x/n),h0])]
      have hh := mul_le_mul (mul_le_mul_of_nonneg_right (hbound _ (div_pos hx' (Nat.cast_pos.mpr hn'))) h0)
        hD (norm_nonneg _) (mul_nonneg hc h0)
      linarith
    · exact hI.const_mul _
    · filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
      have hdiv : Tendsto (fun n : ℕ ↦ x/(n:ℝ)) atTop (𝓝 0) := by
        simpa [div_eq_mul_inv] using
          (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).const_mul x
      have hinner : Tendsto (fun n : ℕ ↦ ⟪S (x/n),u⟫) atTop (𝓝 ⟪S 0,u⟫) :=
        (hcont.tendsto.comp hdiv).inner tendsto_const_nhds
      have he := (Threshold.sqrt_inv_tendsto.mul hinner)
      rw [zero_mul] at he
      have hB : Tendsto (fun n : ℕ ↦ B n (x/n)) atTop (𝓝 1) := by
        have h := Complex.continuous_exp.continuousAt.tendsto.comp
          ((Complex.continuous_ofReal.continuousAt.tendsto.comp he).mul_const Complex.I)
        simpa [B,scoreChar,Function.comp_def] using h
      have hBN := (hB.sub hml).norm
      rw [sub_self,norm_zero] at hBN
      -- Bounded density suffices even without a limit at the origin.
      have hx' : 0<x := hx
      apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
          (by simpa using hBN.const_mul (c*(1-A x)))
      · exact Eventually.of_forall fun n ↦ by
          unfold G
          positivity [hn (x/n),sub_nonneg.mpr (hA1 x)]
      · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn'
        unfold G
        exact mul_le_mul_of_nonneg_right
          (mul_le_mul_of_nonneg_right (hbound _ (div_pos hx' (Nat.cast_pos.mpr hn'))) (sub_nonneg.mpr (hA1 x)))
          (norm_nonneg _)
  have hF : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,F n x ∂ν) atTop (𝓝 0) := by
    apply hG.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn'
    have hn'' : 0<(n:ℝ) := Nat.cast_pos.mpr hn'
    rw [hν,integral_withDensity_eq_integral_toReal_smul hp.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simp_rw [ENNReal.toReal_ofReal (hn _),smul_eq_mul]
    let f (x : ℝ) := x/(n:ℝ)
    have him : f '' Ioi (0:ℝ)=Ioi 0 := by
      ext x
      constructor
      · rintro ⟨y,hy,rfl⟩
        exact div_pos hy hn''
      · intro hx
        refine ⟨(n:ℝ)*x,mul_pos hn'' hx,?_⟩
        dsimp [f]; field_simp [hn''.ne']
    have hder (x : ℝ) : HasDerivAt f (n:ℝ)⁻¹ x := by
      simpa [f,one_div] using (hasDerivAt_id x).div_const (n:ℝ)
    have hinj : InjOn f (Ioi 0) := by
      intro x hx y hy h
      exact (div_left_inj₀ hn''.ne').mp h
    have h := integral_image_eq_integral_abs_deriv_smul measurableSet_Ioi
      (fun x _ ↦ (hder x).hasDerivWithinAt) hinj (fun x ↦ p x*F n x)
    rw [him] at h
    simp only [abs_of_pos (inv_pos.mpr hn''),smul_eq_mul,integral_const_mul] at h
    rw [h,← mul_assoc,mul_inv_cancel₀ hn''.ne',one_mul]
    apply setIntegral_congr_fun measurableSet_Ioi
    intro x hx
    have he : (n:ℝ)*f x=x := by dsimp [f]; field_simp [hn''.ne']
    simp [G,F,he,f,mul_assoc]
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hF (fun _ ↦ norm_nonneg _)
  intro n
  have hA' : Measurable (fun x : ℝ ↦ (A ((n:ℝ)*x):ℂ)) :=
    Complex.continuous_ofReal.measurable.comp (hA.comp (by fun_prop))
  have h := product_covariance (ν:=ν) _ (B n) hA' (Threshold.scoreChar_measurable u hs n)
    (fun x ↦ by simpa [Complex.norm_real,abs_of_nonneg (hA0 _)] using hA1 ((n:ℝ)*x))
    (fun x ↦ (hBn n x).le) n
  have he (x : ℝ) : ‖(A ((n:ℝ)*x):ℂ)-1‖=1-A ((n:ℝ)*x) := by
    rw [← Complex.ofReal_one,← Complex.ofReal_sub,Complex.norm_real,Real.norm_eq_abs,abs_of_nonpos (sub_nonpos.mpr (hA1 _))]
    ring
  simpa only [F,m,he] using h

open Twopiece2HalfJoint UnivariateML.SkewLSGaussian in
/-- The actual normal selection factor, including its infinite spatial tail,
coupled with the ordinary bulk score on the same half-normal sample. -/
theorem normal_selection_mixed {b a : ℝ} (hb : 0<b) (ha : 0<a) (d : ℝ)
    (s : IIDSample P (halfStudentLaw 0 b))
    {S : ℝ→E} (hs : Measurable S) (hcont : ContinuousAt S 0) (u : E) {z : ℂ}
    (hscore : Tendsto (fun n ↦ ∫ w,Complex.exp ((↑⟪normalizedScore s S n w,u⟫:ℂ)*Complex.I) ∂P)
      atTop (𝓝 z)) :
    Tendsto (fun n : ℕ ↦ ∫ w,
        (↑(∏ i : Fin n, Φ (((n:ℝ)*s.obs i w-d)/a)):ℂ) *
        Complex.exp ((↑⟪normalizedScore s S n w,u⟫:ℂ)*Complex.I) ∂P)
      atTop (𝓝 ((↑(exp (-(halfStudentDensity 0 b 0*(∫ x in Ioi (0:ℝ),1-Φ ((x-d)/a))))):ℂ)*z)) := by
  have ht : (0:ℝ)∈Icc 0 1 := by norm_num
  let _ := halfStudent_probability ht hb
  let A (x : ℝ) := Φ ((x-d)/a)
  have hA : Measurable A := cdf_continuous.measurable.comp (by fun_prop)
  have hA0 (x : ℝ) : 0≤A x := (cdf_pos _).le
  have hA1 (x : ℝ) : A x≤1 := (cdf_lt_one _).le
  have H := integrable_defect_product (ν:=halfStudentLaw 0 b)
    (halfStudentDensity_cont ht).measurable (halfStudentDensity_nonneg ht hb)
    (halfStudentDensity_nonneg ht hb 0) (fun x _ ↦ halfStudentDensity_peak ht hb x)
    rfl hs hcont u A hA hA0 hA1 (gaussian_selection_defect ha d)
  have hcross := half_normal_selection hb ha d s
  have he (n : ℕ) (w : Ω) :
      exp (∑ i : Fin n,log (A ((n:ℝ)*s.obs i w))) =
      ∏ i : Fin n,A ((n:ℝ)*s.obs i w) := by
    rw [exp_sum]
    apply Finset.prod_congr rfl
    intro i hi
    exact exp_log (cdf_pos _)
  simp_rw [show ∀ n w, exp (∑ i : Fin n,log (Φ (((n:ℝ)*s.obs i w-d)/a))) =
    ∏ i : Fin n,A ((n:ℝ)*s.obs i w) from he] at hcross
  have hmain := (Complex.continuous_ofReal.continuousAt.tendsto.comp hcross).mul hscore
  have hh : Tendsto (fun n : ℕ ↦
      ‖(∫ w,(↑(∏ i : Fin n,A ((n:ℝ)*s.obs i w)):ℂ) *
        Complex.exp ((↑⟪normalizedScore s S n w,u⟫:ℂ)*Complex.I) ∂P) -
        (↑(∫ w,∏ i : Fin n,A ((n:ℝ)*s.obs i w) ∂P):ℂ) *
        (∫ w,Complex.exp ((↑⟪normalizedScore s S n w,u⟫:ℂ)*Complex.I) ∂P)‖)
      atTop (𝓝 0) := by
    apply H.congr
    intro n
    have hAn : Measurable (fun x : ℝ ↦ (A ((n:ℝ)*x):ℂ)) :=
      Complex.continuous_ofReal.measurable.comp (hA.comp (by fun_prop))
    rw [← iid_product s (fun x ↦ (A ((n:ℝ)*x):ℂ)*scoreChar u S n x) (hAn.mul (Threshold.scoreChar_measurable u hs n)) n,
      ← iid_product s (fun x ↦ (A ((n:ℝ)*x):ℂ)) hAn n,
      show (∫ x,scoreChar u S n x ∂halfStudentLaw 0 b)^n =
        ∫ w,Complex.exp ((↑⟪normalizedScore s S n w,u⟫:ℂ)*Complex.I) ∂P from
        Threshold.scoreChar_unrestricted s u hs n]
    simp_rw [Finset.prod_mul_distrib,← Complex.ofReal_prod,
      show ∀ w, (∏ i : Fin n,scoreChar u S n (s.obs i w)) =
        Complex.exp ((↑⟪normalizedScore s S n w,u⟫:ℂ)*Complex.I) from Threshold.scoreChar_prod s u S n]
    rw [integral_complex_ofReal]
  have hd := tendsto_zero_iff_norm_tendsto_zero.mpr hh
  convert hd.add hmain using 1
  · funext n
    dsimp only [Function.comp_apply,A]
    ring
  · simp

#print axioms normal_selection_mixed
#print axioms integrable_defect_product
#print axioms ged_mixed
#print axioms student_mixed
#print axioms mixed_laplace
#print axioms mixed_product
#print axioms mixed_window
end Asymptotics.HalfFaceMixed
end
