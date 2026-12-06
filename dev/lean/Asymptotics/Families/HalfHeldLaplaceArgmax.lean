module
public import Asymptotics.Families.HalfFaceLaplaceHeld
public import Asymptotics.Families.HalfHeldCrossingRate
public import Asymptotics.Threshold.Exponential
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfHeldLaplaceArgmax
open HalfFaceLaplaceHeld

theorem join_derivative (z : ℝ) : HasDerivAt joinZ ((1+z)/(h z)^3) z := by
  have hd := (((hasDerivAt_id z).const_sub 1).div (derivative_h z) (hpos z).ne').const_sub 1
  convert hd using 1
  · funext t; simp [joinZ]
  · simp only [id_eq]
    field_simp [(hpos z).ne']
    have hh := hsq z
    linear_combination -hh

theorem join_derivative_lower {z : ℝ} (hz : z∈Icc (0:ℝ) 1) :
    1/4≤(1+z)/(h z)^3 := by
  have hz0 : 0≤z := hz.1
  have hz1 : z≤1 := hz.2
  have hzsq : z^2≤1 := by nlinarith [mul_nonneg hz0 (sub_nonneg.mpr hz1)]
  have hh : h z≤3/2 := by nlinarith [hsq z,hpos z,hzsq,sq_nonneg (h z-3/2)]
  apply (le_div_iff₀ (pow_pos (hpos z) 3)).mpr
  have hp := pow_le_pow_left₀ (hpos z).le hh 3
  linarith [hz.1]

theorem join_strictMono : StrictMonoOn joinZ (Icc (0:ℝ) 1) := by
  apply strictMonoOn_of_deriv_pos (convex_Icc _ _)
  · exact (continuous_const.sub ((continuous_const.sub continuous_id).div
      (continuous_sqrt.comp (by fun_prop)) (fun z ↦ (hpos z).ne'))).continuousOn
  · intro z hz
    rw [(join_derivative z).deriv]
    rw [interior_Icc] at hz
    exact div_pos (by linarith [hz.1]) (by positivity [hpos z])

theorem join_growth {s t : ℝ} (hs : 0≤s) (hst : s≤t) (ht : t≤1) :
    (t-s)/4≤joinZ t-joinZ s := by
  have hm : MonotoneOn (fun z ↦ joinZ z-z/4) (Icc (0:ℝ) 1) := by
    apply monotoneOn_of_deriv_nonneg (convex_Icc _ _)
    · exact ((continuous_const.sub ((continuous_const.sub continuous_id).div
        (continuous_sqrt.comp (by fun_prop)) (fun z ↦ (hpos z).ne'))).sub (continuous_id.div_const 4)).continuousOn
    · intro z hz
      exact ((join_derivative z).sub ((hasDerivAt_id z).div_const 4)).differentiableAt.differentiableWithinAt
    · intro z hz
      rw [interior_Icc] at hz
      have hd : HasDerivAt (fun z ↦ joinZ z-z/4) ((1+z)/(h z)^3-1/4) z :=
        (join_derivative z).sub ((hasDerivAt_id z).div_const 4)
      rw [hd.deriv]
      have hh := join_derivative_lower ⟨hz.1.le,hz.2.le⟩
      simp
      linarith
  have hh := hm ⟨hs,hst.trans ht⟩ ⟨hs.trans hst,ht⟩ hst
  dsimp at hh
  linarith

theorem uncrossed_derivative_upper {M z : ℝ} (hM : 0≤M) (hz : 0≤z) :
    z/(1+z)+z/(1+z^2)-z/h z*(M-1)≤3*z := by
  have h1 : z/(1+z)≤z := div_le_self hz (by linarith)
  have h2 : z/(1+z^2)≤z := div_le_self hz (by nlinarith [sq_nonneg z])
  have h3 : z/h z≤z := div_le_self hz (hge z)
  have h4 : -(z/h z*(M-1))≤z/h z := by
    have hh := mul_nonneg (div_nonneg hz (hpos z).le) hM
    linarith
  linarith

theorem survivor_growth {M s t : ℝ} (hM : 0≤M) (hs : 0≤s) (hst : s≤t) (ht : t≤1) :
    uncrossed M t-uncrossed M s≤3*t*(t-s) := by
  have hm : MonotoneOn (fun z ↦ 3/2*z^2-uncrossed M z) (Icc (0:ℝ) 1) := by
    apply monotoneOn_of_deriv_nonneg (convex_Icc _ _)
    · have hc : ContinuousOn (uncrossed M) (Icc (0:ℝ) 1) := by
        unfold uncrossed h
        apply ContinuousOn.add
        · apply ContinuousOn.add
          · apply ContinuousOn.sub
            · exact (continuous_sqrt.comp (by fun_prop)).continuousOn.log (fun x hx ↦ (hpos x).ne')
            · exact (continuous_const.add continuous_id).continuousOn.log
                (fun x hx ↦ by have hh : 0≤x:=hx.1; exact (show 0<1+x by linarith).ne')
          · exact continuous_id.continuousOn
        · fun_prop
      exact (by fun_prop : Continuous (fun z : ℝ ↦ (3/2:ℝ)*z^2)).continuousOn.sub hc
    · intro z hz
      have hz0 : 0≤z := (interior_subset hz).1
      exact ((((hasDerivAt_id z).pow 2).const_mul (3/2:ℝ)).sub (derivative_uncrossed M hz0)).differentiableAt.differentiableWithinAt
    · intro z hz
      rw [interior_Icc] at hz
      have hd : HasDerivAt (fun z ↦ 3/2*z^2-uncrossed M z)
          ((3/2)*(2*z^(2-1)*1)-(z/(1+z)+z/(1+z^2)-z/h z*(M-1))) z :=
        (((hasDerivAt_id z).pow 2).const_mul (3/2:ℝ)).sub (derivative_uncrossed M hz.1.le)
      rw [hd.deriv]
      have hh := uncrossed_derivative_upper hM hz.1.le
      norm_num
      linarith
  have hh := hm ⟨hs,hst.trans ht⟩ ⟨hs.trans hst,ht⟩ hst
  dsimp at hh
  nlinarith [sq_nonneg (t-s)]

/-- The actual crossed log contrast, expressed as survivor minus
crossing. This is an identity for all observations, including those
strictly below the moving join. -/
theorem exact_crossed {z x : ℝ} (hz : 0<z) :
    SgedKernel.logDensity x (1,joinZ z,left z,right z)+x=
      uncrossed x z-(h z/z+h z)*max (joinZ z-x) 0 := by
  have hmem : (1,joinZ z,left z,right z)∈SgedKernel.domain :=
    ⟨le_rfl,div_pos hz (hpos z),div_pos one_pos (hpos z)⟩
  by_cases hx : joinZ z≤x
  · rw [exact_uncrossed hz hx,max_eq_right (sub_nonpos.mpr hx),mul_zero,sub_zero]
  · have hx' := le_of_not_ge hx
    have hh := exact_uncrossed (x:=joinZ z) hz le_rfl
    rw [max_eq_left (sub_nonneg.mpr hx')]
    unfold SgedKernel.logDensity at hh ⊢
    rw [SgedKernel.loss_left hmem hx',SgedKernel.loss_right hmem le_rfl] at *
    simp only [Real.rpow_one,sub_self,zero_div,sub_zero] at hh ⊢
    unfold uncrossed at hh ⊢
    unfold left right at *
    field_simp [(hpos z).ne',hz.ne'] at *
    nlinarith [hh]

noncomputable def contrast {n : ℕ} (x : Fin n→ℝ) (z : ℝ) :=
  if z=0 then 0 else ∑ i,SgedKernel.logDensity (x i) (1,joinZ z,left z,right z)+∑ i,x i

theorem contrast_eq {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) {z : ℝ} (hz : 0<z) :
    contrast x z=(n:ℝ)*uncrossed ((∑ i,x i)/(n:ℝ)) z-
      (h z/z+h z)*∑ i,max (joinZ z-x i) 0 := by
  rw [contrast,ite_eq_right hz.ne',← Finset.sum_add_distrib]
  simp_rw [exact_crossed hz,Finset.sum_sub_distrib,← Finset.mul_sum]
  congr 1
  unfold uncrossed
  simp_rw [Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_const,nsmul_eq_mul,
    ← Finset.mul_sum]
  simp [Finset.sum_sub_distrib,Finset.sum_const,nsmul_eq_mul]
  field_simp [Nat.cast_ne_zero.mpr hn.ne']
  <;> ring

theorem uncrossed_zero (M : ℝ) : uncrossed M 0=0 := by norm_num [uncrossed,h]
theorem join_zero : joinZ 0=0 := by norm_num [joinZ,h]
theorem join_one : joinZ 1=1 := by norm_num [joinZ]

/-- A genuinely finite-sample argmax comparison. On the n-rate
neighborhood any crossed trial loses to the first contact, and any
uncrossed trial smaller than contact loses by strict monotonicity. -/
theorem contact_argmax {n : ℕ} (hn : 0<n) (x : Fin n→ℝ)
    (hM : (∑ i,x i)/(n:ℝ)∈Icc (0:ℝ) (3/2)) {s t : ℝ}
    (hs : s∈Ioc (0:ℝ) 1) (ht : t∈Icc (0:ℝ) 1)
    (hxs : ∀ i,joinZ s≤x i) (hcontact : ∃ i,x i=joinZ s)
    (hsmall : (n:ℝ)*t^2<1/12)
    (hfit : contrast x s≤contrast x t) : t=s := by
  have hS : ∑ i : Fin n,max (joinZ s-x i) 0=0 := by
    exact Finset.sum_eq_zero fun i _ ↦ max_eq_right (sub_nonpos.mpr (hxs i))
  have hsc : contrast x s=(n:ℝ)*uncrossed ((∑ i,x i)/(n:ℝ)) s := by
    rw [contrast_eq hn x hs.1,hS,mul_zero,sub_zero]
  rcases lt_trichotomy t s with hst|heq|hst
  · have hlt := uncrossed_strictMono hM.2 ht ⟨hs.1.le,hs.2⟩ hst
    have ht' : contrast x t≤(n:ℝ)*uncrossed ((∑ i,x i)/(n:ℝ)) t := by
      rcases ht.1.eq_or_lt with h0|h0
      · simp [← h0,contrast,uncrossed_zero]
      · rw [contrast_eq hn x h0]
        exact sub_le_self _ (mul_nonneg (by positivity [hpos t]) (Finset.sum_nonneg fun _ _ ↦ le_max_right _ _))
    exact False.elim ((not_lt_of_ge hfit) (ht'.trans_lt (by rw [hsc]; exact mul_lt_mul_of_pos_left hlt (Nat.cast_pos.mpr hn))))
  · exact heq
  · have ht0 : 0<t := hs.1.trans hst
    obtain ⟨i,hi⟩ := hcontact
    have hJ := join_growth hs.1.le hst.le ht.2
    have hC : (t-s)/4≤∑ i : Fin n,max (joinZ t-x i) 0 := by
      apply hJ.trans
      rw [← hi]
      exact (le_max_left (joinZ t-x i) 0).trans (Finset.single_le_sum (f:=fun j : Fin n ↦ max (joinZ t-x j) 0) (fun j _ ↦ le_max_right _ _) (Finset.mem_univ i))
    have hc : 1/t≤h t/t+h t := by
      apply le_trans (div_le_div_of_nonneg_right (hge t) ht0.le)
      exact le_add_of_nonneg_right (hpos t).le
    have hpen : (t-s)/(4*t)≤(h t/t+h t)*∑ i : Fin n,max (joinZ t-x i) 0 := by
      calc
        _ = (1/t)*((t-s)/4) := by ring
        _ ≤ _ := mul_le_mul hc hC (by linarith) (by positivity [hpos t])
    have hgain := survivor_growth hM.1 hs.1.le hst.le ht.2
    have hstrict : (n:ℝ)*(3*t*(t-s))<(t-s)/(4*t) := by
      apply (lt_div_iff₀ (by positivity : 0<4*t)).mpr
      have hh := mul_lt_mul_of_pos_right hsmall (sub_pos.mpr hst)
      nlinarith
    rw [contrast_eq hn x ht0,hsc] at hfit
    have hh := mul_le_mul_of_nonneg_left hgain (Nat.cast_nonneg n)
    linarith

open HalfHeldGlobalConfine SgedHalfFaceExperiment

theorem exponential_law : halfLaw 1 1=expMeasure 1 := by
  have hpdf : expMeasure 1=volume.withDensity (exponentialPDF 1) := rfl
  rw [hpdf,halfLaw]
  apply Measure.ext
  intro T hT
  rw [withDensity_apply _ hT,withDensity_apply _ hT,Measure.restrict_restrict hT]
  have he : (fun x ↦ exponentialPDF 1 x)=ᵐ[volume]
      (Ioi (0:ℝ)).indicator (fun x ↦ ENNReal.ofReal (halfDensity 1 1 x)) := by
    filter_upwards [show ∀ᵐ x : ℝ ∂volume,x≠0 from ae_iff.mpr (by simp)] with x hx
    rcases lt_or_gt_of_ne hx with hx'|hx'
    · rw [indicator_of_notMem (show x∉Ioi (0:ℝ) from not_lt_of_ge hx'.le),exponentialPDF_of_neg hx']
    · rw [indicator_of_mem (show x∈Ioi (0:ℝ) from hx'),exponentialPDF_of_nonneg hx'.le]
      have hg : Gamma (2:ℝ)=1 := by simpa using Gamma_nat_eq_factorial 1
      norm_num [halfDensity,peak,show Gamma (1+1:ℝ)=1 by rw [show (1:ℝ)+1=2 by norm_num,hg]]
  rw [lintegral_congr_ae (ae_restrict_of_ae he),lintegral_indicator measurableSet_Ioi,Measure.restrict_restrict measurableSet_Ioi]
  rw [inter_comm]

theorem μ_one : μ 1 1=1 := by simp [μ,laplace_moments.1]
theorem σ_one : σ 1 1=1 := by norm_num [σ,SgedHalfHeldChart.gap,laplace_moments.1,laplace_moments.2]

theorem chart_laplace {z : ℝ} (hz : 0≤z) :
    chart 1 1 (z/(1+z))=(1,joinZ z,left z,right z) := by
  obtain ⟨ha,hb,hj⟩ := chart_z hz
  simp [chart,μ_one,σ_one,ha,hb,hj]

theorem fraction_odds {w : ℝ} (hw : w∈Icc (0:ℝ) 1) (hw1 : w<1) :
    (w/(1-w))/(1+w/(1-w))=w := by
  have hp : 0<1-w := sub_pos.mpr hw1
  have hh : 0<1+w/(1-w) := by positivity [hw.1]
  field_simp [hp.ne',hh.ne']
  <;> ring

theorem odds_fraction_mem {z : ℝ} (hz : 0≤z) : z/(1+z)∈Icc (0:ℝ) 1 := by
  have hp : 0<1+z := by positivity
  exact ⟨div_nonneg hz hp.le,(div_le_one hp).mpr (by linarith)⟩

theorem odds_fraction_interior {z : ℝ} (hz : 0<z) : z/(1+z)∈Ioo (0:ℝ) 1 := by
  have hp : 0<1+z := by positivity
  exact ⟨div_pos hz hp,(div_lt_one hp).mpr (by linarith)⟩

theorem log_ratio_laplace {z x : ℝ} (hz : 0<z) :
    log (ratio 1 1 x (z/(1+z)))=SgedKernel.logDensity x (1,joinZ z,left z,right z)+x := by
  have hw := odds_fraction_interior hz
  rw [ratio,ite_eq_right hw.1.ne',ite_eq_right hw.2.ne,chart_laplace hz.le]
  rw [log_div (SgedKernel.density_pos _ _).ne' (half_pos (by norm_num : (0:ℝ)<1) (by norm_num) _).ne']
  change log (exp (SgedKernel.logDensity x (1,joinZ z,left z,right z)))-log (halfDensity 1 1 x)=_
  have hg : Gamma (2:ℝ)=1 := by simpa using Gamma_nat_eq_factorial 1
  norm_num [halfDensity,peak,show Gamma (1+1:ℝ)=1 by rw [show (1:ℝ)+1=2 by norm_num,hg]]

theorem ratio_product_pos {n : ℕ} (x : Fin n→ℝ) {z : ℝ} (hz : 0≤z) :
    0<∏ i,ratio 1 1 (x i) (z/(1+z)) := by
  rcases hz.eq_or_lt with h0|h0
  · simp [← h0,ratio]
  · have hw := odds_fraction_interior h0
    exact Finset.prod_pos fun i _ ↦ by
      rw [ratio,ite_eq_right hw.1.ne',ite_eq_right hw.2.ne]
      exact div_pos (SgedKernel.density_pos _ _) (half_pos (by norm_num : (0:ℝ)<1) (by norm_num) _)

theorem product_log_contrast {n : ℕ} (x : Fin n→ℝ) {z : ℝ} (hz : 0≤z) :
    log (∏ i,ratio 1 1 (x i) (z/(1+z)))=contrast x z := by
  rcases hz.eq_or_lt with h0|h0
  · simp [← h0,ratio,contrast]
  · have hw := odds_fraction_interior h0
    rw [log_prod (fun i _ ↦ by
      rw [ratio,ite_eq_right hw.1.ne',ite_eq_right hw.2.ne]
      exact div_ne_zero (SgedKernel.density_pos _ _).ne' (half_pos (by norm_num : (0:ℝ)<1) (by norm_num) _).ne')]
    simp_rw [log_ratio_laplace h0]
    simp [contrast,h0.ne',Finset.sum_add_distrib]

theorem join_fraction_error {z : ℝ} (hz : z∈Icc (0:ℝ) 1) :
    |joinZ z-z/(1+z)|≤2*z^2 := by
  have hh : h z-1≤z^2 := by
    have hge' := hge z
    nlinarith [hsq z,mul_nonneg (sub_nonneg.mpr hge') (sub_nonneg.mpr hge')]
  have h0 : 0≤1-1/h z := by
    exact sub_nonneg.mpr ((div_le_one (hpos z)).mpr (hge z))
  have h1 : 1-1/h z≤z^2 := by
    have he : 1-1/h z=(h z-1)/h z := by field_simp [(hpos z).ne']
    rw [he]
    exact (div_le_self (sub_nonneg.mpr (hge z)) (hge z)).trans hh
  have h2 : 0≤(1-z)*(1-1/h z) := mul_nonneg (sub_nonneg.mpr hz.2) h0
  have h3 : (1-z)*(1-1/h z)≤z^2 := by
    exact (mul_le_of_le_one_left h0 (by linarith [hz.1])).trans h1
  have h4 : z-z/(1+z)=z^2/(1+z) := by
    field_simp [show 1+z≠0 by positivity [hz.1]]
    <;> ring
  have h5 : 0≤z^2/(1+z) := by positivity [hz.1]
  have h6 : z^2/(1+z)≤z^2 := div_le_self (sq_nonneg z) (by linarith [hz.1])
  have he : joinZ z-z/(1+z)=(1-z)*(1-1/h z)+z^2/(1+z) := by
    unfold joinZ
    rw [← h4]
    ring
  rw [he,abs_of_nonneg (add_nonneg h2 h5)]
  linarith

section Stochastic
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def closedFit (s : IIDSample P (halfLaw 1 1)) (n : ℕ) (ω : Ω) (w : ℝ) : Prop :=
  w∈Icc (0:ℝ) 1 ∧ IsMaxOn (fun z ↦ ∏ i ∈ Finset.range n,ratio 1 1 (s.obs i ω) z) (Icc 0 1) w

theorem closedFit_competitive (s : IIDSample P (halfLaw 1 1)) {n : ℕ} {ω : Ω} {w : ℝ}
    (h : closedFit s n ω w) :
    w∈Icc (0:ℝ) 1 ∧ 1≤∏ i ∈ Finset.range n,ratio 1 1 (s.obs i ω) w := by
  refine ⟨h.1,?_⟩
  have hh := h.2 (show (0:ℝ)∈Icc 0 1 by norm_num)
  simpa [ratio] using hh

theorem small_fit_contact (s : IIDSample P (halfLaw 1 1)) {n : ℕ} (hn : 0<n) (ω : Ω)
    {w : ℝ} (hf : closedFit s n ω w) (hw : w≤1/2)
    (hsmall : (n:ℝ)*(w/(1-w))^2<1/12)
    (hM : empiricalMean s id n ω∈Icc (0:ℝ) (3/2))
    (hmin : Threshold.sampleMin s n ω∈Ioo (0:ℝ) 1) :
    joinZ (w/(1-w))=Threshold.sampleMin s n ω := by
  let x : Fin n→ℝ := fun i ↦ s.obs i ω
  let t := w/(1-w)
  have hw0 : 0≤w := hf.1.1
  have hwp : 0<1-w := by linarith
  have ht : t∈Icc (0:ℝ) 1 := ⟨div_nonneg hw0 hwp.le,(div_le_one hwp).mpr (by linarith)⟩
  have hc : ContinuousOn joinZ (Icc (0:ℝ) 1) :=
    (continuous_const.sub ((continuous_const.sub continuous_id).div
      (continuous_sqrt.comp (by fun_prop)) (fun z ↦ (hpos z).ne'))).continuousOn
  have hi : Icc (joinZ 0) (joinZ 1)⊆joinZ '' Icc 0 1 :=
    intermediate_value_Icc (by norm_num) hc
  rw [join_zero,join_one] at hi
  obtain ⟨u,hu,hu'⟩ := hi ⟨hmin.1.le,hmin.2.le⟩
  have hu0 : 0<u := by
    refine lt_of_le_of_ne hu.1 ?_
    intro h0
    rw [← h0,join_zero] at hu'
    linarith [hmin.1]
  have hmin' : joinZ u=UnivariateML.Endpoint.sampleMin hn x := hu'.trans (Threshold.sampleMin_eq_fin s hn ω)
  have hxs : ∀ i,joinZ u≤x i := by
    rw [hmin']
    intro i
    unfold UnivariateML.Endpoint.sampleMin
    exact Finset.min'_le _ _ (Finset.mem_image_of_mem _ (Finset.mem_univ i))
  have hcontact : ∃ i,x i=joinZ u := by
    letI : Nonempty (Fin n) := ⟨⟨0,hn⟩⟩
    rw [hmin']
    have hh := Finset.min'_mem (Finset.univ.image x) (Finset.univ_nonempty.image x)
    exact (Finset.mem_image.mp hh).imp (fun i hi ↦ hi.2)
  have hmax := hf.2 (odds_fraction_mem hu.1)
  have hprod : (∏ i,ratio 1 1 (x i) (u/(1+u)))≤∏ i,ratio 1 1 (x i) (t/(1+t)) := by
    rw [fraction_odds hf.1 (by linarith : w<1)]
    dsimp [x]
    rw [Fin.prod_univ_eq_prod_range (fun i ↦ ratio 1 1 (s.obs i ω) (u/(1+u))) n,
      Fin.prod_univ_eq_prod_range (fun i ↦ ratio 1 1 (s.obs i ω) w) n]
    exact hmax
  have hfit := log_le_log (ratio_product_pos x hu.1) hprod
  rw [product_log_contrast x hu.1,product_log_contrast x ht.1] at hfit
  have hM' : (∑ i,x i)/(n:ℝ)∈Icc (0:ℝ) (3/2) := by
    dsimp [x]
    rw [Fin.sum_univ_eq_sum_range (fun i ↦ s.obs i ω) n]
    simpa [empiricalMean,smul_eq_mul,div_eq_mul_inv,mul_comm] using hM
  have heu := contact_argmax hn x hM' ⟨hu0,hu.2⟩ ht hxs hcontact hsmall hfit
  change joinZ t=Threshold.sampleMin s n ω
  rw [heu,hu']

theorem bounded_fit_error (s : IIDSample P (halfLaw 1 1)) {n : ℕ} (hn : 0<n)
    (ω : Ω) {w B C ε : ℝ} (hε : 0<ε) (hf : closedFit s n ω w)
    (hx : ∀ i,0<s.obs i ω) (hM : empiricalMean s id n ω∈Icc (0:ℝ) (3/2))
    (hwb : ‖(n:ℝ)*w‖≤B) (hminB : ‖(n:ℝ)*Threshold.sampleMin s n ω‖≤C)
    (h2B : 2*B<(n:ℝ)) (hns : 48*B^2<(n:ℝ)) (hnc : C<(n:ℝ)) (hne : 8*B^2/ε<(n:ℝ)) :
    ‖(n:ℝ)*w-(n:ℝ)*Threshold.sampleMin s n ω-0‖<ε := by
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hw0 : 0≤w := hf.1.1
  have hwb : (n:ℝ)*w≤B := by
    rw [Real.norm_of_nonneg (mul_nonneg hn'.le hw0)] at hwb
    exact hwb
  have hw : w≤1/2 := by nlinarith [mul_le_mul_of_nonneg_left hwb (by norm_num:0≤(2:ℝ)),mul_nonneg hn'.le hw0]
  let t := w/(1-w)
  have ht0 : 0≤t := div_nonneg hw0 (by linarith)
  have ht : t≤2*w := by
    apply (div_le_iff₀ (by linarith : 0<1-w)).mpr
    nlinarith [mul_nonneg hw0 (show 0≤1/2-w by linarith)]
  have hnt : (n:ℝ)*t≤2*B := by nlinarith [mul_le_mul_of_nonneg_left ht hn'.le]
  have htB : t≤2*B/(n:ℝ) := (le_div_iff₀ hn').mpr (by linarith)
  have hnsq : (n:ℝ)*t^2≤4*B^2/(n:ℝ) := by
    apply (le_div_iff₀ hn').mpr
    have hh := pow_le_pow_left₀ (mul_nonneg hn'.le ht0) hnt 2
    nlinarith
  have hsmall : (n:ℝ)*t^2<1/12 := by
    have hh : 48*B^2<(n:ℝ) := hns
    refine hnsq.trans_lt ?_
    exact (div_lt_iff₀ hn').mpr (by linarith)
  have hmin0 : 0<Threshold.sampleMin s n ω :=
    (Threshold.lt_sampleMin_iff s hn ω 0).mpr (fun i _ ↦ hx i)
  have hmin1 : Threshold.sampleMin s n ω<1 := by
    rw [Real.norm_of_nonneg (mul_nonneg hn'.le hmin0.le)] at hminB
    exact (lt_of_mul_lt_mul_left (hminB.trans_lt (by simpa using hnc)) hn'.le)
  have hc := small_fit_contact s hn ω hf hw hsmall hM ⟨hmin0,hmin1⟩
  have ht1 : t≤1 := (div_le_one (by linarith : 0<1-w)).mpr (by linarith)
  have he := join_fraction_error ⟨ht0,ht1⟩
  have hfrac := fraction_odds hf.1 (by linarith : w<1)
  change |joinZ t-t/(1+t)|≤2*t^2 at he
  rw [show t/(1+t)=w from hfrac,show joinZ t=Threshold.sampleMin s n ω from hc] at he
  have hnorm : ‖(n:ℝ)*w-(n:ℝ)*Threshold.sampleMin s n ω-0‖≤(n:ℝ)*(2*t^2) := by
    rw [sub_zero,← mul_sub,norm_mul,Real.norm_of_nonneg hn'.le,Real.norm_eq_abs,abs_sub_comm]
    exact mul_le_mul_of_nonneg_left he hn'.le
  have hδ : (n:ℝ)*(2*t^2)<ε := by
    have hh := (div_lt_iff₀ hε).mp hne
    have hm : 8*B^2/(n:ℝ)<ε := (div_lt_iff₀ hn').mpr (by linarith)
    linarith [hnsq,hm,show 8*B^2/(n:ℝ)=2*(4*B^2/(n:ℝ)) by ring]
  exact hnorm.trans_lt hδ

theorem half_min_limit (s : IIDSample P (halfLaw 1 1)) :
    let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
    TendstoInDistribution (fun (n:ℕ) ω ↦ (n:ℝ)*Threshold.sampleMin s n ω)
      atTop id (fun _ ↦ P) (expMeasure 1) := by
  let _ := half_probability (v:=1) (b:=1) one_pos one_pos
  let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
  have hs := Threshold.exp_cdf_slope (by norm_num : (0:ℝ)<1) (g:=id) rfl (hasDerivAt_id 0)
    (show ∀ᶠ s : ℝ in 𝓝[>] (0:ℝ), 0 ≤ id s from
      (show ∀ᶠ s : ℝ in 𝓝[>] (0:ℝ), s ∈ Ioi (0:ℝ) from self_mem_nhdsWithin).mono
        (fun s hs ↦ (show 0<s from hs).le))
  have h : Tendsto (fun t : ℝ ↦ cdf (halfLaw 1 1) (0+t)/t) (𝓝[>] (0:ℝ)) (𝓝 1) := by
    rw [exponential_law]
    simpa using hs
  simpa only [sub_zero] using Threshold.lower_endpoint_limit s (by norm_num : (0:ℝ)<1) (θ:=0) h


theorem mean_event (s : IIDSample P (halfLaw 1 1)) :
    Tendsto (fun n ↦ P {ω | ¬(empiricalMean s id n ω∈Icc (0:ℝ) (3/2))}) atTop (𝓝 0) := by
  let _ := half_probability (v:=1) (b:=1) one_pos one_pos
  have hI : Integrable (id : ℝ→ℝ) (halfLaw 1 1) := by
    change Integrable (fun x : ℝ ↦ x) (halfLaw 1 1)
    simpa using HalfFaceGedBulk.power_integrable (v:=1) (b:=1) (k:=1) one_pos one_pos (by norm_num)
  have hMean : (∫ x,(id : ℝ→ℝ) x ∂halfLaw 1 1)=1 := by
    simpa using HalfFaceGedBulk.first_power (v:=1) (b:=1) one_pos one_pos
  show Tendsto (fun n ↦ P {ω | ¬(empiricalMean s id n ω∈Icc (0:ℝ) (3/2))}) atTop (𝓝 0)
  change Tendsto (fun n ↦ P ({ω | empiricalMean s id n ω∈Icc (0:ℝ) (3/2)})ᶜ) atTop (𝓝 0)
  apply nullEvent_failure
  · intro n
    have hm : AEMeasurable (empiricalMean s id n) P := by
      unfold empiricalMean
      exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ (s.law i).aemeasurable).const_smul (n:ℝ)⁻¹
    exact hm.nullMeasurable (measurableSet_Icc)
  · filter_upwards [s.empiricalMean_tendsto_ae measurable_id hI] with ω hω
    rw [hMean] at hω
    exact hω.eventually (Icc_mem_nhds (by norm_num) (by norm_num))

theorem positive_event (s : IIDSample P (halfLaw 1 1)) :
    P {ω | ¬∀ i,0<s.obs i ω}=0 := by
  show P {ω | ¬∀ i,0<s.obs i ω}=0
  change P ({ω | ∀ i,0<s.obs i ω})ᶜ=0
  apply mem_ae_iff.mp
  apply ae_all_iff.mpr
  intro i
  have h := half_support (v:=1) (b:=1)
  rw [← (s.law i).map_eq] at h
  exact ae_of_ae_map (s.law i).aemeasurable h

theorem fit_error_inMeasure (s : IIDSample P (halfLaw 1 1)) (m : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬closedFit s n ω (m.estimate n ω)}) atTop (𝓝 0))
    (hwt : BoundedInProbability P (fun (n:ℕ) ω ↦ (n:ℝ)*m.estimate n ω))
    (hminT : BoundedInProbability P (fun (n:ℕ) ω ↦ (n:ℝ)*Threshold.sampleMin s n ω)) :
    TendstoInMeasure P (fun (n:ℕ) ω ↦ (n:ℝ)*m.estimate n ω-(n:ℝ)*Threshold.sampleMin s n ω)
      atTop (fun _ ↦ 0) := by
  let H (n : ℕ) : Set Ω := {ω | empiricalMean s id n ω∈Icc (0:ℝ) (3/2)}
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := mean_event s
  let E : Set Ω := {ω | ∀ i,0<s.obs i ω}
  have hE : P Eᶜ=0 := positive_event s
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun y hy ↦ Eventually.of_forall fun _ ↦ hy.trans_le bot_le,?_⟩
  intro η hη
  let e := min η 1/2/2
  have he : 0<e := ENNReal.div_pos (ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num : (2:ℝ≥0∞)≠∞)).ne' (by norm_num)
  have heη : e+e+e≤η := by
    have hh : e+e+e≤e+e+(e+e) := by gcongr; exact le_self_add
    apply hh.trans
    change min η 1/2/2+min η 1/2/2+(min η 1/2/2+min η 1/2/2)≤η
    simp only [ENNReal.add_halves]
    exact min_le_left _ _
  obtain ⟨B,hB,hBt⟩ := hwt e he
  obtain ⟨C,hC,hCt⟩ := hminT e he
  let F (n : ℕ) : Set Ω := {ω | ¬closedFit s n ω (m.estimate n ω)}
  have hF : Tendsto (fun n ↦ P (F n)+P (H n)ᶜ) atTop (𝓝 0) := by
    simpa only [add_zero] using hfit.add hH
  let K := max (max 1 C) (max (2*B) (max (48*B^2) (8*B^2/ε)))
  filter_upwards [hBt,hCt,hF.eventually (Iio_mem_nhds he),
    tendsto_natCast_atTop_atTop.eventually (eventually_gt_atTop K)] with n hnB hnC hnF hnK
  have hn' : 0<(n:ℝ) := by dsimp [K] at hnK; linarith [le_max_left 1 C,le_max_left (max 1 C) (max (2*B) (max (48*B^2) (8*B^2/ε)))]
  have hn : 0<n := Nat.cast_pos.mp hn'
  let U := {ω | B<‖(n:ℝ)*m.estimate n ω‖}
  let V := {ω | C<‖(n:ℝ)*Threshold.sampleMin s n ω‖}
  have hsub : {ω | ε≤‖(n:ℝ)*m.estimate n ω-(n:ℝ)*Threshold.sampleMin s n ω-0‖} ⊆
      (F n∪(H n)ᶜ)∪Eᶜ∪U∪V := by
    intro ω hω
    by_contra hbad
    simp only [mem_union,mem_compl_iff,not_or,not_not] at hbad
    have hf : closedFit s n ω (m.estimate n ω) := by simpa only [F,mem_setOf_eq,not_not] using hbad.1.1.1.1
    let w := m.estimate n ω
    have hferr := bounded_fit_error s hn ω hε hf hbad.1.1.2 hbad.1.1.1.2
      (le_of_not_gt hbad.1.2) (le_of_not_gt hbad.2)
      ((le_max_left _ _).trans_lt ((le_max_right _ _).trans_lt hnK))
      ((le_max_left _ _).trans_lt ((le_max_right _ _).trans_lt ((le_max_right _ _).trans_lt hnK)))
      ((le_max_right _ _).trans_lt ((le_max_left _ _).trans_lt hnK))
      ((le_max_right _ _).trans_lt ((le_max_right _ _).trans_lt ((le_max_right _ _).trans_lt hnK)))
    exact (not_lt_of_ge hω) hferr
  apply (measure_mono hsub).trans_lt
  calc
    _ ≤ P (F n)+P (H n)ᶜ+P Eᶜ+P U+P V := by
      exact (measure_union_le _ _).trans (add_le_add_left
        ((measure_union_le _ _).trans (add_le_add_left
          ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _)) _)
    _ = P (F n)+P (H n)ᶜ+P U+P V := by rw [hE,add_zero]
    _ < e+e+e := ENNReal.add_lt_add (ENNReal.add_lt_add hnF hnB) hnC
    _ ≤ η := heη

/-- Exact first-contact limit at the critical all-held Laplace seam.
The first-order Poisson criterion has an interval of maximizers; the
finite-sample comparison resolves it rather than assuming uniqueness. -/
theorem laplace_mle_limit (s : IIDSample P (halfLaw 1 1)) (m : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬closedFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
    TendstoInDistribution (fun (n:ℕ) ω ↦ (n:ℝ)*m.estimate n ω) atTop id (fun _ ↦ P) (expMeasure 1) := by
  let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
  have hminlim := half_min_limit s
  have hminT := boundedInProbability_of_limit hminlim
  have hcomp : Tendsto (fun n ↦ P {ω | ¬(m.estimate n ω∈Icc (0:ℝ) 1 ∧
      1≤∏ i ∈ Finset.range n,ratio 1 1 (s.obs i ω) (m.estimate n ω))}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hfit (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun ω h hf ↦ h (closedFit_competitive s hf))
  have hwt := HalfHeldCrossingRate.likelihood_rate (v:=1) (b:=1) one_pos one_pos s m hcomp
  have herr := fit_error_inMeasure s m hfit hwt hminT
  exact tendstoInDistribution_of_tendstoInMeasure_sub _ _ hminlim herr
    (fun n ↦ (m.measurable_estimate n).aemeasurable.const_mul (n:ℝ))

#print axioms laplace_mle_limit

end Stochastic

#print axioms contact_argmax
end Asymptotics.HalfHeldLaplaceArgmax
end
