module

public import Asymptotics.Uniform.CLT
public import Asymptotics.Basic.Limit
public import Mathlib.Probability.Moments.Variance
import Mathlib.MeasureTheory.Integral.Bochner.Basic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix

namespace Asymptotics.RateupMixedCLT

variable {X : Type*} [MeasurableSpace X] {ν : Measure X} [IsProbabilityMeasure ν]

/-- A uniformly vanishing contrast may be added to a fixed square-integrable
score without losing the row Lindeberg condition. The contrast here is in
single log-likelihood units, not root-n score units. -/
theorem mixed_lindeberg (D : ℕ → X → ℝ) (S : X → ℝ)
    (hm : ∀ n, Measurable (D n)) (hs : Measurable S)
    (hS : MemLp S 2 ν)
    (hsmall : ∀ ε>0, ∀ᶠ n in atTop, ∀ x, |D n x| ≤ ε) :
    Uniform.Lindeberg (fun _ ↦ ν) (fun n x ↦ sqrt (n:ℝ)*D n x+S x) := by
  intro δ hδ
  let Y (n : ℕ) (x : X) := sqrt (n:ℝ)*D n x+S x
  let A (n : ℕ) := {x | δ*sqrt (n:ℝ) < |Y n x|}
  have hY (n : ℕ) : Measurable (Y n) := ((hm n).const_mul _).add hs
  have hA (n : ℕ) : MeasurableSet (A n) := measurableSet_lt measurable_const (continuous_abs.measurable.comp (hY n))
  change Tendsto (fun n ↦ ∫ x in A n, Y n x ^ 2 ∂ν) atTop (𝓝 0)
  simp_rw [← integral_indicator (hA _)]
  rw [← integral_zero X ℝ (μ:=ν)]
  apply tendsto_integral_filter_of_dominated_convergence (fun x ↦ 4*S x^2)
  · exact Eventually.of_forall fun n ↦ ((hY n).pow_const 2).aestronglyMeasurable.indicator (hA n)
  · filter_upwards [hsmall (δ/2) (half_pos hδ)] with n hn
    exact ae_of_all _ fun x ↦ by
      by_cases hx : x ∈ A n
      · rw [Set.indicator_of_mem hx, Real.norm_eq_abs, abs_of_nonneg (sq_nonneg _)]
        have h := abs_add_le (sqrt (n:ℝ)*D n x) (S x)
        rw [abs_mul,abs_of_nonneg (sqrt_nonneg _)] at h
        have hb := mul_le_mul_of_nonneg_left (hn x) (sqrt_nonneg (n:ℝ))
        change δ*sqrt (n:ℝ) < |Y n x| at hx
        change |Y n x| ≤ _ at h
        have hy : |Y n x| ≤ 2*|S x| := by linarith
        nlinarith [sq_abs (Y n x),sq_abs (S x),mul_nonneg (sub_nonneg.mpr hy) (show 0≤2*|S x|+|Y n x| by positivity)]
      · rw [Set.indicator_of_notMem hx]
        simp
        positivity
  · exact ((memLp_two_iff_integrable_sq hS.aestronglyMeasurable).mp hS).const_mul _
  · exact ae_of_all _ fun x ↦ by
      have ht : Tendsto (fun n : ℕ ↦ δ/2*sqrt (n:ℝ)) atTop atTop :=
        (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).const_mul_atTop (half_pos hδ)
      apply tendsto_const_nhds.congr'
      filter_upwards [hsmall (δ/2) (half_pos hδ),ht.eventually (eventually_gt_atTop (|S x|))] with n hn hnx
      have h := abs_add_le (sqrt (n:ℝ)*D n x) (S x)
      rw [abs_mul,abs_of_nonneg (sqrt_nonneg _)] at h
      have hb := mul_le_mul_of_nonneg_left (hn x) (sqrt_nonneg (n:ℝ))
      have hx : x ∉ A n := by
        change ¬ δ*sqrt (n:ℝ)< |Y n x|
        change |Y n x| ≤ _ at h
        linarith
      rw [Set.indicator_of_notMem hx]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

local notation "V" => EuclideanSpace ℝ (Fin 2)

/-- Joint fast-contrast and ordinary-score CLT. Centering the contrast
before applying the row theorem allows the Gaussian limit to have
diagonal covariance, including degenerate components. -/
theorem mixed_score_clt (sample : IIDSample P ν)
    (D : ℕ → X → ℝ) (S : X → ℝ)
    (hm : ∀ n, Measurable (D n)) (hs : Measurable S)
    (hD : ∀ n, MemLp (D n) 2 ν) (hS : MemLp S 2 ν)
    (hD0 : ∀ n, (∫ x,D n x ∂ν)=0) (hS0 : (∫ x,S x ∂ν)=0)
    {J I : ℝ} (hJ : 0≤J) (hI : 0≤I)
    (hvar : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,D n x^2 ∂ν) atTop (𝓝 J))
    (hsv : (∫ x,S x^2 ∂ν)=I)
    (hcross : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)*∫ x,D n x*S x ∂ν) atTop (𝓝 0))
    (hsmall : ∀ ε>0, ∀ᶠ n in atTop, ∀ x, |D n x| ≤ ε) :
    TendstoInDistribution
      (fun n w ↦ WithLp.toLp 2 ![∑ i ∈ Finset.range n,D n (sample.obs i w),
        Uniform.scale n * ∑ i ∈ Finset.range n,S (sample.obs i w)])
      atTop id (fun _ ↦ P) (multivariateGaussian (0:V) (Matrix.diagonal ![J,I])) := by
  let Z (n : ℕ) (x : X) : V := WithLp.toLp 2 ![sqrt (n:ℝ)*D n x,S x]
  have hZm (n : ℕ) : Measurable (Z n) := by
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).measurable.comp
    apply measurable_pi_lambda
    intro j
    fin_cases j
    · exact (hm n).const_mul _
    · exact hs
  have hp (n : ℕ) (x : X) (t : V) :
      ⟪Z n x,t⟫ = sqrt (n:ℝ)*(t 0*D n x)+t 1*S x := by
    simp [Z,PiLp.inner_apply,Fin.sum_univ_two,Real.inner_apply]
    ring
  have hLp (t : V) (n : ℕ) : MemLp (fun x ↦ ⟪Z n x,t⟫) 2 ν := by
    simp_rw [hp]
    exact (((hD n).const_mul _).const_mul _).add (hS.const_mul _)
  have hz (t : V) (n : ℕ) : (∫ x,⟪Z n x,t⟫ ∂ν)=0 := by
    simp_rw [hp]
    rw [integral_add (((hD n).integrable (by norm_num)).const_mul _ |>.const_mul _)
      ((hS.integrable (by norm_num)).const_mul _)]
    simp [integral_const_mul,hD0,hS0]
  have hv (t : V) : Tendsto (fun n ↦ ∫ x,⟪Z n x,t⟫^2 ∂ν)
      atTop (𝓝 (WithLp.ofLp t ⬝ᵥ Matrix.diagonal ![J,I] *ᵥ WithLp.ofLp t)) := by
    have he (n : ℕ) (x : X) : ⟪Z n x,t⟫^2 =
        ((t 0)^2*(n:ℝ))*D n x^2 + (2*t 0*t 1*sqrt (n:ℝ))*(D n x*S x) +
        (t 1)^2*S x^2 := by
      rw [hp]
      calc
        _ = (t 0)^2*(sqrt (n:ℝ))^2*D n x^2+
            (2*t 0*t 1*sqrt (n:ℝ))*(D n x*S x)+(t 1)^2*S x^2 := by ring
        _ = _ := by rw [sq_sqrt (Nat.cast_nonneg n)]
    have H := ((hvar.const_mul ((t 0)^2)).add (hcross.const_mul (2*t 0*t 1))).add
      (tendsto_const_nhds (x:=(t 1)^2*I))
    simp only [mul_zero,add_zero] at H
    have hlim : WithLp.ofLp t ⬝ᵥ Matrix.diagonal ![J,I] *ᵥ WithLp.ofLp t =
        (t 0)^2*J+(t 1)^2*I := by
      simp [Matrix.mulVec_diagonal,dotProduct,Fin.sum_univ_two]
      ring
    rw [hlim]
    apply H.congr
    intro n
    simp_rw [he]
    let f (x : X) := ((t 0)^2*(n:ℝ))*D n x^2
    let g (x : X) := (2*t 0*t 1*sqrt (n:ℝ))*(D n x*S x)
    let k (x : X) := (t 1)^2*S x^2
    have hf : Integrable f ν := (hD n).integrable_sq.const_mul _
    have hg : Integrable g ν := ((hD n).integrable_mul hS).const_mul _
    have hk : Integrable k ν := hS.integrable_sq.const_mul _
    change _ = ∫ x, (f+g+k) x ∂ν
    rw [integral_add' (hf.add hg) hk,integral_add' hf hg]
    simp only [f,g,k,integral_const_mul,hsv]
    ring
  have hL (t : V) : Uniform.Lindeberg (fun _ ↦ ν) (fun n x ↦ ⟪Z n x,t⟫) := by
    simp_rw [hp]
    apply mixed_lindeberg (fun n x ↦ t 0*D n x) (fun x ↦ t 1*S x)
      (fun n ↦ (hm n).const_mul _) (hs.const_mul _) (hS.const_mul _)
    intro ε hε
    filter_upwards [hsmall (ε/(|t 0|+1)) (by positivity)] with n hn x
    rw [abs_mul]
    have hh := mul_le_mul_of_nonneg_left (hn x) (abs_nonneg (t 0))
    refine hh.trans ?_
    rw [← mul_div_assoc]
    apply (div_le_iff₀ (by positivity : 0 < |t 0|+1)).mpr
    linarith
  have hcov : (Matrix.diagonal ![J,I]).PosSemidef := Matrix.PosSemidef.diagonal (by
    intro i
    fin_cases i <;> assumption)
  let Y (n i : ℕ) (w : Ω) := Z n (sample.obs i w)
  have hid (n i : ℕ) := (sample.identDistrib i 0).comp (hZm n)
  have hmap (n : ℕ) (f : V → ℝ) (hf : Measurable f) :
      (∫ w,f (Y n 0 w) ∂P)=(∫ x,f (Z n x) ∂ν) :=
    (sample.law 0).integral_comp (hf.comp (hZm n)).aestronglyMeasurable
  have h := Uniform.row_iid_clt (fun _ ↦ P) (Y:=Y) hcov
    (fun n ↦ sample.independent.comp (fun _ ↦ Z n) (fun _ ↦ hZm n)) hid
    (fun t n ↦ (sample.law 0).memLp_comp (hLp t n))
    (fun t n ↦ (hmap n (fun v ↦ ⟪v,t⟫) (by fun_prop)).trans (hz t n))
    (fun t ↦ (hv t).congr fun n ↦ (hmap n (fun v ↦ ⟪v,t⟫^2) (by fun_prop)).symm)
    (fun t ↦ by
      intro δ hδ
      have H := hL t δ hδ
      apply H.congr
      intro n
      let f : V → ℝ := fun v ↦ ({v : V | δ*sqrt (n:ℝ) < |⟪v,t⟫|}).indicator
        (fun v ↦ ⟪v,t⟫^2) v
      have hf : Measurable f := (by fun_prop : Measurable (fun v : V ↦ ⟪v,t⟫^2)).indicator
        (measurableSet_lt measurable_const (by fun_prop))
      have hYm : AEMeasurable (Y n 0) P := (hid n 0).aemeasurable_fst
      have hproj : Measurable (fun v : V ↦ |⟪v,t⟫|) := by fun_prop
      rw [← integral_indicator (by exact measurableSet_lt measurable_const (hproj.comp (hZm n))),
        ← integral_indicator₀ (by exact nullMeasurableSet_lt aemeasurable_const (hproj.comp_aemeasurable hYm))]
      exact (hmap n f hf).symm)
  refine h.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  ext i
  fin_cases i
  · simp [Y,Z,Uniform.scale,Finset.mul_sum]
    by_cases hn : n=0
    · simp [hn]
    · have hpos := sqrt_pos_of_pos (Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn) : 0<(n:ℝ))
      apply Finset.sum_congr rfl
      intro j _
      field_simp
  · simp [Y,Z,Uniform.scale]

/-- Center the raw log-likelihood increment. Its marginal drift need not
be zero, but its covariance with the fixed centered score is unchanged. -/
theorem mixed_raw_clt (sample : IIDSample P ν)
    (D : ℕ → X → ℝ) (S : X → ℝ)
    (hm : ∀ n, Measurable (D n)) (hs : Measurable S)
    (hD : ∀ n, MemLp (D n) 2 ν) (hS : MemLp S 2 ν)
    (hS0 : (∫ x,S x ∂ν)=0)
    {J I M : ℝ} (hJ : 0≤J) (hI : 0≤I)
    (hvar : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,D n x^2 ∂ν) atTop (𝓝 J))
    (hmean : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,D n x ∂ν) atTop (𝓝 M))
    (hsv : (∫ x,S x^2 ∂ν)=I)
    (hcross : Tendsto (fun n : ℕ ↦ ∫ x,|sqrt (n:ℝ)*D n x*S x| ∂ν) atTop (𝓝 0))
    (hsmall : ∀ ε>0, ∀ᶠ n in atTop, ∀ x, |D n x| ≤ ε) :
    TendstoInDistribution
      (fun n w ↦ WithLp.toLp 2 ![∑ i ∈ Finset.range n,(D n (sample.obs i w)-∫ x,D n x ∂ν),
        Uniform.scale n * ∑ i ∈ Finset.range n,S (sample.obs i w)])
      atTop id (fun _ ↦ P) (multivariateGaussian (0:V) (Matrix.diagonal ![J,I])) := by
  let F (n : ℕ) (x : X) := D n x-∫ y,D n y ∂ν
  have hF (n : ℕ) : MemLp (F n) 2 ν := (hD n).sub (memLp_const _)
  have hF0 (n : ℕ) : (∫ x,F n x ∂ν)=0 := by
    unfold F
    rw [integral_sub ((hD n).integrable (by norm_num)) (integrable_const _),integral_const]
    simp
  have hM2 : Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ x,D n x ∂ν)^2) atTop (𝓝 0) := by
    have H := (hmean.pow 2).mul (tendsto_inv_atTop_zero.comp
      (tendsto_natCast_atTop_atTop (R:=ℝ)))
    rw [mul_zero] at H
    apply H.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    dsimp only [Function.comp_apply]
    field_simp [show (n:ℝ)≠0 by exact_mod_cast hn.ne']
  have hV : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,F n x^2 ∂ν) atTop (𝓝 J) := by
    have H := hvar.sub hM2
    rw [sub_zero] at H
    apply H.congr
    intro n
    rw [← variance_of_integral_eq_zero (hF n).aemeasurable (hF0 n),
      variance_sub_const (hD n).aestronglyMeasurable,variance_eq_sub (hD n)]
    simp only [Pi.pow_apply]
    ring
  have hC : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)*∫ x,F n x*S x ∂ν) atTop (𝓝 0) := by
    rw [tendsto_zero_iff_norm_tendsto_zero]
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hcross
      (Eventually.of_forall fun _ ↦ norm_nonneg _)
    apply Eventually.of_forall
    intro n
    have he : (∫ x,F n x*S x ∂ν) = ∫ x,D n x*S x ∂ν := by
      simp_rw [F,sub_mul]
      have hprod : Integrable (fun x ↦ D n x*S x) ν := (hD n).integrable_mul hS
      rw [integral_sub hprod ((hS.integrable (by norm_num)).const_mul _),
        integral_const_mul,hS0,mul_zero,sub_zero]
    rw [he,← integral_const_mul]
    simpa [Real.norm_eq_abs,mul_assoc] using abs_integral_le_integral_abs
      (f:=fun x ↦ sqrt (n:ℝ)*(D n x*S x)) (μ:=ν)
  apply mixed_score_clt sample F S (fun n ↦ (hm n).sub_const _) hs hF hS hF0 hS0
    hJ hI hV hsv hC
  intro ε hε
  filter_upwards [hsmall (ε/2) (half_pos hε)] with n hn x
  have hE : |∫ y,D n y ∂ν|≤ε/2 := calc
    _ ≤ ∫ y,|D n y| ∂ν := abs_integral_le_integral_abs
    _ ≤ ∫ _ : X,ε/2 ∂ν := integral_mono ((hD n).integrable (by norm_num)).abs (integrable_const _) hn
    _ = _ := by simp
  exact (abs_sub _ _).trans (by linarith [hn x])

/-- Coordinatewise errors vanishing in probability can be assembled
into a two-dimensional error without any independence assumption. -/
theorem pair_error_small (a b : ℕ → Ω → ℝ)
    (ha : TendstoInMeasure P a atTop (fun _ ↦ 0))
    (hb : TendstoInMeasure P b atTop (fun _ ↦ 0)) :
    TendstoInMeasure P (fun n w ↦ (WithLp.toLp 2 ![a n w,b n w] : V))
      atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm] at ha hb ⊢
  intro ε hε
  have H := (ha (ε/2) (half_pos hε)).add (hb (ε/2) (half_pos hε))
  simp only [add_zero] at H
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  refine (measure_mono (t := {w | ε/2 ≤ ‖a n w-0‖} ∪ {w | ε/2 ≤ ‖b n w-0‖}) ?_).trans (measure_union_le _ _)
  intro w hw
  by_contra hn
  simp only [mem_union,mem_setOf_eq,not_or,not_le,sub_zero,Real.norm_eq_abs] at hn
  change ε ≤ ‖(WithLp.toLp 2 ![a n w,b n w] : V)-0‖ at hw
  rw [sub_zero,EuclideanSpace.norm_eq] at hw
  simp only [Fin.sum_univ_two,Matrix.cons_val_zero,Matrix.cons_val_one,
    Real.norm_eq_abs] at hw
  have h := (le_sqrt (by positivity : 0≤ε) (by positivity)).mp hw
  have h1 := pow_lt_pow_left₀ hn.1 (abs_nonneg (a n w)) (by decide : (2:ℕ) ≠ 0)
  have h2 := pow_lt_pow_left₀ hn.2 (abs_nonneg (b n w)) (by decide : (2:ℕ) ≠ 0)
  nlinarith

/-- A score pair limit transfers to estimators linearized by its
coordinates, the first divided by its limiting variance `J`. -/
theorem pair_limit {Q : Measure V} [IsProbabilityMeasure Q] {U W x y : ℕ → Ω → ℝ} {J : ℝ}
    (H : TendstoInDistribution (fun n w ↦ (WithLp.toLp 2 ![U n w,W n w] : V)) atTop id
      (fun _ ↦ P) Q)
    (hx : ∀ n, Measurable (x n)) (hy : ∀ n, Measurable (y n))
    (ha : TendstoInMeasure P (fun n w ↦ x n w-U n w/J) atTop (fun _ ↦ 0))
    (hb : TendstoInMeasure P (fun n w ↦ y n w-W n w) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (fun n w ↦ (WithLp.toLp 2 ![x n w,y n w] : V)) atTop
      (fun z : V ↦ WithLp.toLp 2 ![z 0/J,z 1]) (fun _ ↦ P) Q := by
  let T (z : V) : V := WithLp.toLp 2 ![z 0/J,z 1]
  have hT : Continuous T := by
    refine (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp (continuous_pi fun i ↦ ?_)
    fin_cases i
    · exact (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 0).div_const _
    · exact PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1
  refine limit_of_sub_tendstoInMeasure (H.continuous_comp (g := T) hT) (fun n ↦ ?_) ?_
  · apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).measurable.comp_aemeasurable
    apply Measurable.aemeasurable
    apply measurable_pi_lambda
    intro i
    fin_cases i
    · exact hx n
    · exact hy n
  · convert pair_error_small _ _ ha hb using 1
    funext n w
    ext i
    fin_cases i <;> simp [T]

end Asymptotics.RateupMixedCLT
end
