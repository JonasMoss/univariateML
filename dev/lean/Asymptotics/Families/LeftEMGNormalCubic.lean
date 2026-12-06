module
public import Asymptotics.Families.LeftEMGMillsRefined
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftEMGNormalCubic
open LeftEMGMillsRefined LeftEMGNormalMgf EMGRegular UnivariateML.SkewLSGaussian

theorem log_mills_bound {y : ℝ} (hy : 3≤y) :
    |log (millsRatio y)+y⁻¹^2|≤11*y⁻¹^4 := by
  have hy0 : 0<y := by linarith
  have h := refined_bound hy0
  have hI : 0≤y⁻¹ := (inv_pos.mpr hy0).le
  have h3 : y⁻¹≤1/3 := by simpa [one_div] using (inv_le_inv₀ hy0 (by norm_num : 0<(3:ℝ))).mpr hy
  have hsq : y⁻¹^2≤1/9 := by nlinarith [pow_le_pow_left₀ hI h3 2]
  have h4 : 3*y⁻¹^4≤y⁻¹^2 := by nlinarith only [mul_nonneg (sq_nonneg y⁻¹) (show 0≤1-3*y⁻¹^2 by linarith)]
  have hM : |millsRatio y-1|≤2*y⁻¹^2 := abs_le.mpr ⟨by linarith [h.1,sq_nonneg y⁻¹],by linarith [h.2,h4,sq_nonneg y⁻¹]⟩
  have hM' : |millsRatio y-1|<1 := hM.trans_lt (by linarith)
  have H := abs_log_sub_add_sum_range_le (x:=-(millsRatio y-1)) (by rw [abs_neg]; exact hM') 1
  norm_num [Finset.sum_range_succ,abs_neg] at H
  rw [show 1-millsRatio y=-(millsRatio y-1) by ring,neg_sq,abs_neg] at H
  have hL : |log (millsRatio y)-(millsRatio y-1)|≤8*y⁻¹^4 := by
    rw [show log (millsRatio y)-(millsRatio y-1)=-(millsRatio y-1)+log (millsRatio y) by ring]
    apply H.trans
    apply (div_le_iff₀ (sub_pos.mpr hM')).mpr
    have h2 := pow_le_pow_left₀ (abs_nonneg _) hM 2
    rw [sq_abs] at h2
    have hhalf : 1/2≤1-|millsRatio y-1| := by linarith
    nlinarith only [h2,mul_le_mul_of_nonneg_left hhalf (show 0≤8*y⁻¹^4 by positivity)]
  have hR : |millsRatio y-1+y⁻¹^2|≤3*y⁻¹^4 := by rw [abs_of_nonneg h.1]; exact h.2
  calc
    _ = |(log (millsRatio y)-(millsRatio y-1))+(millsRatio y-1+y⁻¹^2)| := by congr 1; ring
    _ ≤ _ := (abs_add_le ..).trans (by linarith only [hL,hR])

noncomputable def den (τ x : ℝ) := 1-τ*x-2*τ^2
noncomputable def arg (τ x : ℝ) := den τ x/(τ*sqrt (1-τ^2))

theorem exact_split {τ : ℝ} (hτ : 0<τ) (hτ1 : τ<1) (x : ℝ) (hD : 0<den τ x) :
    logDensity x (matched τ) =
      -log (2*π)/2-(x+τ)^2/(2*(1-τ^2))+log (1-τ^2)/2-log (den τ x)+log (millsRatio (arg τ x)) := by
  let s := sqrt (1-τ^2)
  have hS : 0<1-τ^2 := by nlinarith [mul_pos hτ (sub_pos.mpr hτ1)]
  have hs : 0<s := sqrt_pos.mpr hS
  have hss : s^2=1-τ^2 := sq_sqrt hS.le
  have harg : 0<arg τ x := div_pos hD (mul_pos hτ hs)
  rw [matched,logDensity_formula (par_mem hs (inv_pos.mpr hτ))]
  change log τ⁻¹+(τ⁻¹*s)^2/2-τ⁻¹*(x- -τ)+log (Φ ((x- -τ)/s-τ⁻¹*s))=_
  have he : (x- -τ)/s-τ⁻¹*s= -arg τ x := by
    unfold arg den
    change (x- -τ)/s-τ⁻¹*s= -( (1-τ*x-2*τ^2)/(τ*s))
    field_simp [hτ.ne',hs.ne']
    nlinarith [hss]
  rw [he]
  have hLog : log (millsRatio (arg τ x)) =
      log (arg τ x)+(arg τ x)^2/2+log (Φ (-arg τ x))+log (2*π)/2 := by
    unfold millsRatio
    rw [log_mul (mul_ne_zero (mul_ne_zero harg.ne' (exp_pos _).ne') (cdf_pos _).ne') (sqrt_pos.mpr (by positivity [Real.pi_pos])).ne',
      log_mul (by positivity) (cdf_pos _).ne',log_mul harg.ne' (exp_pos _).ne',log_exp,log_sqrt (by positivity [Real.pi_pos])]
  rw [hLog,log_inv,show log (arg τ x)=log (den τ x)-log τ-log s by
    unfold arg
    rw [log_div hD.ne' (mul_pos hτ hs).ne',log_mul hτ.ne' hs.ne']
    ring,show log s=log (1-τ^2)/2 by exact log_sqrt hS.le]
  have ha : (arg τ x)^2=(den τ x)^2/(τ^2*(1-τ^2)) := by
    unfold arg
    rw [div_pow,mul_pow,sq_sqrt hS.le]
  rw [ha,show (τ⁻¹*s)^2=(1-τ^2)/τ^2 by rw [mul_pow,hss,inv_pow]; ring]
  unfold den
  field_simp [hτ.ne',hS.ne']
  ring

noncomputable def poly (τ x : ℝ) :=
  -64*τ^9-160*x*τ^8+(80-160*x^2)*τ^7+(-80*x^3+192*x)*τ^6+
  (-20*x^4+184*x^2-20)*τ^5+(-2*x^5+88*x^3-44*x)*τ^4+
  (21*x^4-45*x^2+10)*τ^3+(2*x^5-22*x^3+6*x)*τ^2+
  (-4*x^4+3*x^2-9)*τ+2*x^3-6*x

noncomputable def approx (τ x : ℝ) :=
  -(x+τ)^2/(2*(1-τ^2))-τ^2/2+(τ*x+2*τ^2)+(τ*x+2*τ^2)^2/2+
  (τ*x+2*τ^2)^3/3-τ^2*(1-τ^2)/(den τ x)^2+x^2/2

theorem approx_identity {τ : ℝ} (hτ : τ≠0) (hS : 1-τ^2≠0) {x : ℝ}
    (hD : den τ x≠0) :
    approx τ x/τ^3=poly τ x/(6*(1-τ^2)*(den τ x)^2) := by
  unfold approx poly
  field_simp [hτ,hS,hD]
  unfold den
  ring

theorem approx_limit (x : ℝ) :
    Tendsto (fun τ : ℝ ↦ approx τ x/τ^3) (𝓝[>] 0) (𝓝 (x^3/3-x)) := by
  have hc : ContinuousAt (fun τ : ℝ ↦ poly τ x/(6*(1-τ^2)*(den τ x)^2)) 0 := by
    unfold poly den
    fun_prop (disch := norm_num)
  have h := hc.tendsto.mono_left (show 𝓝[>] (0:ℝ)≤𝓝 0 from nhdsWithin_le_nhds)
  have he : poly 0 x/(6*(1-0^2)*(den 0 x)^2)=x^3/3-x := by norm_num [poly,den]; ring
  rw [he] at h
  have hS : ∀ᶠ τ : ℝ in 𝓝[>] 0,1-τ^2≠0 := by
    have H : ContinuousAt (fun τ : ℝ ↦ 1-τ^2) 0 := by fun_prop
    exact (H.eventually_ne (by norm_num)).filter_mono nhdsWithin_le_nhds
  have hD : ∀ᶠ τ : ℝ in 𝓝[>] 0,den τ x≠0 := by
    have H : ContinuousAt (fun τ : ℝ ↦ den τ x) 0 := by unfold den; fun_prop
    exact (H.eventually_ne (by norm_num [den])).filter_mono nhdsWithin_le_nhds
  apply h.congr'
  filter_upwards [self_mem_nhdsWithin,hS,hD] with τ hτ hS hD
  exact (approx_identity (show 0<τ from hτ).ne' hS hD).symm

/-- Cubic tangent of the actual normalized EMG log density in the
mean and variance matched chart, for every fixed observation. -/
theorem cubic_score (x : ℝ) :
    Tendsto (fun τ : ℝ ↦ (logDensity x (matched τ)-(-log (2*π)/2-x^2/2))/τ^3)
      (𝓝[>] 0) (𝓝 ((x^3-3*x)/3)) := by
  have hτ : Tendsto (fun τ : ℝ ↦ τ) (𝓝[>] 0) (𝓝 0) := tendsto_id.mono_left nhdsWithin_le_nhds
  let u (τ : ℝ) := τ*x+2*τ^2
  have hu : Tendsto u (𝓝[>] 0) (𝓝 0) := by
    have H := (hτ.mul_const x).add ((hτ.pow 2).const_mul 2)
    simpa [u] using H
  have hden : Tendsto (fun τ ↦ den τ x) (𝓝[>] 0) (𝓝 1) := by
    have H := hu.const_sub 1
    simp only [sub_zero] at H
    apply H.congr
    intro τ
    unfold u den
    ring
  have hS : Tendsto (fun τ : ℝ ↦ 1-τ^2) (𝓝[>] 0) (𝓝 1) := by
    simpa using (hτ.pow 2).const_sub 1
  have hE : ∀ᶠ τ : ℝ in 𝓝[>] 0, 0<τ ∧ τ<1 ∧ 0<den τ x ∧ |u τ|<1 := by
    filter_upwards [self_mem_nhdsWithin,hτ.eventually (Iio_mem_nhds zero_lt_one),
      hden.eventually (Ioi_mem_nhds zero_lt_one),hu.abs.eventually (Iio_mem_nhds (by norm_num : |(0:ℝ)|<1))] with τ h1 h2 h3 h4
    exact ⟨h1,h2,h3,h4⟩
  have hLog1 : Tendsto (fun τ : ℝ ↦ (log (1-τ^2)/2+τ^2/2)/τ^3) (𝓝[>] 0) (𝓝 0) := by
    apply tendsto_zero_iff_norm_tendsto_zero.mpr
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (h:=fun τ : ℝ ↦ τ/(2*(1-τ^2)))
    · have H := hτ.div (hS.const_mul 2) (by norm_num)
      change Tendsto (fun τ : ℝ ↦ τ/(2*(1-τ^2))) _ _ at H
      simpa using H
    · exact Eventually.of_forall fun _ ↦ norm_nonneg _
    · filter_upwards [hE] with τ h
      have H := abs_log_sub_add_sum_range_le (x:=τ^2) (by rw [abs_of_nonneg (sq_nonneg τ)]; nlinarith [mul_pos h.1 (sub_pos.mpr h.2.1)]) 1
      norm_num [Finset.sum_range_succ,abs_of_nonneg (sq_nonneg τ)] at H
      rw [norm_div,Real.norm_eq_abs,Real.norm_of_nonneg (pow_nonneg h.1.le _)]
      have he : log (1-τ^2)/2+τ^2/2=(τ^2+log (1-τ^2))/2 := by ring
      rw [he,abs_div,abs_of_pos (by norm_num : 0<(2:ℝ))]
      apply (div_le_div_of_nonneg_right (div_le_div_of_nonneg_right H (by norm_num)) (pow_nonneg h.1.le _)).trans_eq
      field_simp [h.1.ne',show 1-τ^2≠0 by nlinarith [mul_pos h.1 (sub_pos.mpr h.2.1)]]
  have hLog2 : Tendsto (fun τ : ℝ ↦ (-log (den τ x)-u τ-(u τ)^2/2-(u τ)^3/3)/τ^3)
      (𝓝[>] 0) (𝓝 0) := by
    apply tendsto_zero_iff_norm_tendsto_zero.mpr
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (h:=fun τ : ℝ ↦ τ*|x+2*τ|^4/(1-|u τ|))
    · have H := (hτ.mul (((hτ.const_mul 2).const_add x).abs.pow 4)).div (hu.abs.const_sub 1) (by norm_num)
      change Tendsto (fun τ : ℝ ↦ τ*|x+2*τ|^4/(1-|u τ|)) _ _ at H
      simpa using H
    · exact Eventually.of_forall fun _ ↦ norm_nonneg _
    · filter_upwards [hE] with τ h
      have H := abs_log_sub_add_sum_range_le h.2.2.2 3
      norm_num [Finset.sum_range_succ] at H
      have he : den τ x=1-u τ := by unfold den u; ring
      rw [← he] at H
      rw [norm_div,Real.norm_eq_abs,Real.norm_of_nonneg (pow_nonneg h.1.le _),
        show -log (den τ x)-u τ-(u τ)^2/2-(u τ)^3/3=
          -(u τ+(u τ)^2/2+(u τ)^3/3+log (den τ x)) by ring,abs_neg]
      apply (div_le_div_of_nonneg_right H (pow_nonneg h.1.le _)).trans_eq
      rw [show u τ=τ*(x+2*τ) by unfold u; ring,abs_mul,abs_of_pos h.1,mul_pow]
      field_simp [h.1.ne',sub_ne_zero.mpr (ne_of_gt h.2.2.2)]
  have hSqrt := continuous_sqrt.continuousAt.tendsto.comp hS
  have hs0 : Tendsto (fun τ : ℝ ↦ τ*sqrt (1-τ^2)) (𝓝[>] 0) (𝓝[>] 0) := by
    rw [tendsto_nhdsWithin_iff]
    refine ⟨by simpa [Function.comp_def] using hτ.mul hSqrt,?_⟩
    filter_upwards [hE] with τ h
    exact mul_pos h.1 (sqrt_pos.mpr (by nlinarith [mul_pos h.1 (sub_pos.mpr h.2.1)]))
  have ha : Tendsto (fun τ ↦ arg τ x) (𝓝[>] 0) atTop := by
    simpa [arg,div_eq_mul_inv,Function.comp_def] using hden.pos_mul_atTop one_pos (tendsto_inv_nhdsGT_zero.comp hs0)
  have hMills : Tendsto (fun τ : ℝ ↦ (log (millsRatio (arg τ x))+τ^2*(1-τ^2)/(den τ x)^2)/τ^3)
      (𝓝[>] 0) (𝓝 0) := by
    apply tendsto_zero_iff_norm_tendsto_zero.mpr
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (h:=fun τ : ℝ ↦ 11*τ*(1-τ^2)^2/(den τ x)^4)
    · have H := ((hτ.const_mul 11).mul (hS.pow 2)).div (hden.pow 4) (by norm_num)
      change Tendsto (fun τ : ℝ ↦ 11*τ*(1-τ^2)^2/(den τ x)^4) _ _ at H
      simpa using H
    · exact Eventually.of_forall fun _ ↦ norm_nonneg _
    · filter_upwards [hE,ha.eventually_ge_atTop 3] with τ h hA
      have hS0 : 0<1-τ^2 := by nlinarith [mul_pos h.1 (sub_pos.mpr h.2.1)]
      have he : (arg τ x)⁻¹^2=τ^2*(1-τ^2)/(den τ x)^2 := by
        rw [arg,inv_div,div_pow,mul_pow,sq_sqrt hS0.le]
      rw [norm_div,Real.norm_eq_abs,Real.norm_of_nonneg (pow_nonneg h.1.le _),← he]
      apply (div_le_div_of_nonneg_right (log_mills_bound hA) (pow_nonneg h.1.le _)).trans_eq
      rw [show (arg τ x)⁻¹^4=((arg τ x)⁻¹^2)^2 by ring,he]
      field_simp [h.1.ne',h.2.2.1.ne']
  have H := (((approx_limit x).add hLog1).add hLog2).add hMills
  simp only [add_zero] at H
  rw [show x^3/3-x=(x^3-3*x)/3 by ring] at H
  apply H.congr'
  filter_upwards [hE] with τ h
  rw [exact_split h.1 h.2.1 x h.2.2.1]
  unfold approx u
  ring

#print axioms cubic_score
#print axioms exact_split
#print axioms approx_limit
end Asymptotics.LeftEMGNormalCubic
