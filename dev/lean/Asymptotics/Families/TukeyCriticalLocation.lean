module

public import Asymptotics.Edge.CriticalCurvature
public import Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyBoundedCap
import all Asymptotics.Families.TukeyLambdaBase
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian
import all Asymptotics.Endpoint.TriangCharacteristic
import all UnivariateML.Family.LocScaleTukeyLambda
import all UnivariateML.Family.AE10TukeyLambda
import all Asymptotics.Families.TukeyHeldJumpConfinement
import all Asymptotics.Families.TukeyHeldJumpEndpoints

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular
open Asymptotics.Endpoint

noncomputable def criticalLocationParam (t : ℝ) : V := WithLp.toLp 2 ![1+t,1/2,1/2]

theorem criticalLocation_cap (t : ℝ) : criticalLocationParam t∈boundedCap (1/2) := by
  exact ⟨⟨by norm_num [criticalLocationParam],by norm_num [criticalLocationParam]⟩,le_rfl⟩

theorem criticalLocation_image (t : ℝ) :
    physical (criticalLocationParam t) '' Ioo 0 1=Ioo t (2+t) := by
  rw [physical_image_positive (p:=criticalLocationParam t) (by norm_num [criticalLocationParam]) (by norm_num [criticalLocationParam])]
  change Ioo (1+t-(1/2)/(1/2)) (1+t+(1/2)/(1/2))=_
  ring_nf

theorem criticalLocation_density {t x : ℝ} (hx : x∈Ioo t (2+t)) :
    density x (criticalLocationParam t)=criticalCore (x-t-1) := by
  let p := criticalLocationParam t
  have h := hx
  rw [←criticalLocation_image t] at h
  obtain ⟨u,hu,he⟩ := h
  have hq : physical (criticalRadiusParam 1) u=x-t := by
    change 1+(1/2)*UnivariateML.TLHeldScale.Q (1/2) u=x-t
    change 1+t+(1/2)*UnivariateML.TLHeldScale.Q (1/2) u=x at he
    linarith only [he]
  rw [←he,density_on_graph_wide (criticalLocation_cap t).1 hu]
  have H := density_on_graph_wide (criticalRadius_cap one_pos).1 hu
  rw [hq,criticalDensity_exact one_pos (abs_lt.mpr ⟨by linarith [hx.1],by linarith [hx.2]⟩),div_one,div_one] at H
  rw [he]
  exact H.symm

noncomputable def criticalLocSmooth (x : ℝ) := -(x-1)/(2-(x-1)^2)

noncomputable def criticalLocScore (x : ℝ) := (2-x)⁻¹-x⁻¹+criticalLocSmooth x

theorem criticalLocScore_deriv {t x : ℝ} (hx : x∈Ioo t (2+t)) :
    HasDerivAt (fun t ↦ log (density x (criticalLocationParam t))) (criticalLocScore (x-t)) t := by
  let z := x-t-1
  have hz : |z|<1 := abs_lt.mpr ⟨by dsimp [z]; linarith [hx.1],by dsimp [z]; linarith [hx.2]⟩
  have hz2 : z^2<1 := by
    have h := abs_lt.mp hz
    nlinarith [mul_pos (show 0<1-z by linarith [h.2]) (show 0<1+z by linarith [h.1])]
  let F (u : ℝ) := log (1-(x-u-1)^2)-(1/2)*log (2-(x-u-1)^2)
  have he : (fun u ↦ log (density x (criticalLocationParam u))) =ᶠ[𝓝 t] F := by
    filter_upwards [Iio_mem_nhds hx.1,Ioi_mem_nhds (show x-2<t by linarith [hx.2])] with u hu hu'
    have hxu : x∈Ioo u (2+u) := ⟨hu,by linarith only [show x-2<u from hu']⟩
    have h1 : 0<1-(x-u-1)^2 := by
      have h := mul_pos (show 0<x-u by linarith [hxu.1]) (show 0<2+u-x by linarith [hxu.2])
      nlinarith
    have h2 : 0<2-(x-u-1)^2 := by linarith
    rw [criticalLocation_density hxu]
    unfold F criticalCore
    rw [log_div h1.ne' (sqrt_pos.mpr h2).ne',log_sqrt h2.le]
    ring
  have h := ((hasDerivAt_id t).const_sub x).sub_const 1
  have hA := ((h.pow 2).const_sub 1).log (show 1-(x-t-1)^2≠0 by dsimp [z] at hz2; linarith)
  have hB := ((h.pow 2).const_sub 2).log (show 2-(x-t-1)^2≠0 by dsimp [z] at hz2; linarith)
  apply HasDerivAt.congr_of_eventuallyEq _ he
  convert hA.sub (hB.const_mul (1/2)) using 1
  · rfl
  · unfold criticalLocScore criticalLocSmooth
    simp only [id_eq,Pi.pow_apply,Nat.reduceSub,pow_one,Nat.cast_ofNat]
    have h1 : 0<x-t := by linarith [hx.1]
    have h2 : 0<2-(x-t) := by linarith [hx.2]
    have h3 : 0<1-(x-t-1)^2 := by dsimp [z] at hz2; linarith
    have h4 : 0<2-(x-t-1)^2 := by linarith
    field_simp [h1.ne',h2.ne',h3.ne',h4.ne']
    ring

theorem criticalLocScore_antitone (x : ℝ) :
    StrictAntiOn (fun t ↦ criticalLocScore (x-t)) (Ioo (x-2) x) := by
  apply strictAntiOn_of_deriv_neg (convex_Ioo _ _)
  · unfold criticalLocScore criticalLocSmooth
    apply ContinuousOn.add
    · apply ContinuousOn.sub
      · exact ContinuousOn.inv₀ (by fun_prop) (fun t ht ↦ by have h : x-2<t := ht.1; linarith)
      · exact ContinuousOn.inv₀ (by fun_prop) (fun t ht ↦ by have h : t<x := ht.2; linarith)
    · apply ContinuousOn.div (by fun_prop) (by fun_prop)
      intro t ht
      have h1 := ht.1
      have h2 := ht.2
      have h := mul_pos (show 0<x-t by linarith [h2]) (show 0<2+t-x by linarith [h1])
      nlinarith
  · intro t ht
    rw [interior_Ioo] at ht
    let z := x-t-1
    have hz1 : 0<1-z^2 := by
      have h := mul_pos (show 0<x-t by linarith [ht.2]) (show 0<2+t-x by linarith [ht.1])
      dsimp [z]; nlinarith
    have hz2 : 0<2-z^2 := by linarith
    have hfun : (fun t ↦ criticalLocScore (x-t)) =ᶠ[𝓝 t]
        (fun t ↦ 2*(x-t-1)/(1-(x-t-1)^2)-(x-t-1)/(2-(x-t-1)^2)) := by
      filter_upwards [Ioo_mem_nhds ht.1 ht.2] with u hu
      unfold criticalLocScore criticalLocSmooth
      have h1 : 0<x-u := by linarith [hu.2]
      have h2 : 0<2-(x-u) := by linarith [hu.1]
      have h3 : 0<1-(x-u-1)^2 := by nlinarith [mul_pos h1 h2]
      field_simp [h1.ne',h2.ne',h3.ne']
      ring
    have H := ((hasDerivAt_id t).const_sub x).sub_const 1
    have hA := (H.const_mul 2).div ((H.pow 2).const_sub 1) hz1.ne'
    have hB := H.div ((H.pow 2).const_sub 2) hz2.ne'
    have hd : HasDerivAt (fun t ↦ criticalLocScore (x-t))
        (-2*(1+z^2)/(1-z^2)^2+(2+z^2)/(2-z^2)^2) t := by
      apply HasDerivAt.congr_of_eventuallyEq _ hfun
      convert hA.sub hB using 1
      · rfl
      · simp only [id_eq,Pi.pow_apply,Nat.reduceSub,pow_one,Nat.cast_ofNat]
        change _ = _
        dsimp [z] at hz1 hz2 ⊢
        field_simp [hz1.ne',hz2.ne']
        ring
    rw [hd.deriv,show -2*(1+z^2)= -(2*(1+z^2)) by ring,neg_div]
    have hden : (1-z^2)^2<(2-z^2)^2 := pow_lt_pow_left₀ (by linarith) hz1.le (by norm_num : (2:ℕ)≠0)
    have h := div_lt_div_of_pos_left (show 0<2+z^2 by positivity) (sq_pos_of_pos hz1) hden
    have h' : (2+z^2)/(1-z^2)^2≤2*(1+z^2)/(1-z^2)^2 :=
      div_le_div_of_nonneg_right (by nlinarith) (sq_nonneg _)
    linarith only [h,h']


variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem critical_zero_add {A B : ℕ→Ω→ℝ}
    (ha : TendstoInMeasure P A atTop (fun _ ↦ 0)) (hb : TendstoInMeasure P B atTop (fun _ ↦ 0)) :
    TendstoInMeasure P (fun n ω ↦ A n ω+B n ω) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_measureReal_norm] at *
  intro ε hε
  have hA := ha (ε/2) (half_pos hε)
  have hB := hb (ε/2) (half_pos hε)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds (by simpa using hA.add hB)
    (fun _ ↦ measureReal_nonneg)
  intro n
  apply (measureReal_union_le (μ:=P) {ω | ε/2≤|A n ω|} {ω | ε/2≤|B n ω|}).trans'
  apply measureReal_mono
  swap
  · exact measure_ne_top _ _
  intro ω hw
  by_contra! hn
  simp only [mem_union,mem_ofPred_eq,not_or,not_le,sub_zero] at hn
  have hh := norm_add_le (A n ω) (B n ω)
  change ε≤‖A n ω+B n ω-0‖ at hw
  rw [sub_zero] at hw
  rw [Real.norm_eq_abs,Real.norm_eq_abs,Real.norm_eq_abs] at hh
  rw [Real.norm_eq_abs] at hw
  linarith

theorem critical_zero_neg {A : ℕ→Ω→ℝ}
    (ha : TendstoInMeasure P A atTop (fun _ ↦ 0)) :
    TendstoInMeasure P (fun n ω ↦ -A n ω) atTop (fun _ ↦ 0) := by
  simpa only [tendstoInMeasure_iff_norm,sub_zero,norm_neg] using ha

noncomputable def criticalLocRem (x : ℝ) :=
  (if x<1 then (2-x)⁻¹ else if 1<x then -x⁻¹ else 0)+criticalLocSmooth x

theorem criticalLocRem_measurable : Measurable criticalLocRem := by
  unfold criticalLocRem criticalLocSmooth
  exact (Measurable.ite measurableSet_Iio (by fun_prop)
    (Measurable.ite measurableSet_Ioi (by fun_prop) measurable_const)).add (by fun_prop)

theorem criticalLocRem_reflect (x : ℝ) : criticalLocRem (2-x)= -criticalLocRem x := by
  have h : criticalLocSmooth (2-x)= -criticalLocSmooth x := by
    unfold criticalLocSmooth
    rw [show 2-x-1= -(x-1) by ring,neg_sq,neg_neg,neg_div,neg_neg]
  unfold criticalLocRem
  rw [h,show 2-(2-x)=x by ring]
  rcases lt_trichotomy x 1 with hx|rfl|hx
  · rw [if_neg (by linarith : ¬2-x<1),if_pos (by linarith : 1<2-x),if_pos hx]
    ring
  · norm_num
  · rw [if_pos (by linarith : 2-x<1),if_neg hx.not_gt,if_pos hx]
    ring

theorem criticalLocRem_memLp :
    MemLp criticalLocRem 2 (law (subuniformParam (1/2))) := by
  let := boundedCap_probability (by norm_num : (1/2:ℝ)<1) (subuniformParam_cap (by norm_num) (by norm_num))
  have hb (x : ℝ) (hx : x∈Ioo (0:ℝ) 2) : |criticalLocRem x|≤2 := by
    have hz : |x-1|≤1 := abs_le.mpr ⟨by linarith [hx.1],by linarith [hx.2]⟩
    have hp : 1≤2-(x-1)^2 := by
      have h := abs_le.mp hz
      nlinarith [mul_nonneg (show 0≤x from hx.1.le) (show 0≤2-x by linarith [hx.2])]
    have hs : |criticalLocSmooth x|≤1 := by
      unfold criticalLocSmooth
      rw [abs_div,abs_neg,abs_of_pos (by linarith : 0<2-(x-1)^2)]
      exact (div_le_iff₀ (by linarith : 0<2-(x-1)^2)).mpr (by linarith)
    have hR : |if x<1 then (2-x)⁻¹ else if 1<x then -x⁻¹ else 0|≤1 := by
      rcases lt_trichotomy x 1 with h|rfl|h
      · rw [if_pos h,abs_of_nonneg (inv_nonneg.mpr (by linarith : 0≤2-x))]
        exact inv_le_one_of_one_le₀ (by linarith)
      · norm_num
      · rw [if_neg h.not_gt,if_pos h,abs_neg,abs_of_nonneg (inv_nonneg.mpr (by linarith))]
        exact inv_le_one_of_one_le₀ h.le
    unfold criticalLocRem
    exact (abs_add_le _ _).trans (by linarith)
  exact MemLp.of_bound criticalLocRem_measurable.aestronglyMeasurable 2
    ((subuniform_support (by norm_num : (0:ℝ)<1/2) (by norm_num)).mono fun x hx ↦ by
      rw [Real.norm_eq_abs]; exact hb x hx)

theorem criticalLocRem_mean :
    (∫ x,criticalLocRem x ∂law (subuniformParam (1/2)))=0 := by
  have h := integral_map (μ:=law (subuniformParam (1/2))) (show Measurable (fun x : ℝ ↦ 2-x) by fun_prop).aemeasurable
    criticalLocRem_measurable.aestronglyMeasurable
  rw [subuniform_reflect_law (by norm_num) (by norm_num)] at h
  simp_rw [criticalLocRem_reflect] at h
  rw [integral_neg] at h
  linarith

theorem criticalLoc_decomp (x : ℝ) : criticalLocScore x=criticalSide x*(nearestEdge x)⁻¹+criticalLocRem x := by
  rcases lt_trichotomy x 1 with hx|rfl|hx
  · have he : nearestEdge x=x := min_eq_left (by linarith)
    simp [criticalLocScore,criticalLocRem,criticalSide,hx,he,sub_eq_add_neg]
    ring
  · norm_num [criticalLocScore,criticalLocRem,criticalSide]
  · have he : nearestEdge x=2-x := min_eq_right (by linarith)
    simp [criticalLocScore,criticalLocRem,criticalSide,hx,hx.not_gt,he,sub_eq_add_neg]
    ring

theorem criticalLoc_truth_score (s : IIDSample P (law (subuniformParam (1/2)))) :
    TendstoInDistribution (fun n ω ↦ (∑ i∈Finset.range n,criticalLocScore (s.obs i ω))/criticalRate n)
      atTop id (fun _ ↦ P) (gaussianReal 0 2) := by
  let := boundedCap_probability (by norm_num : (1/2:ℝ)<1) (subuniformParam_cap (by norm_num) (by norm_num))
  have h := criticalSigned_inverse_clt s
  apply limit_of_sub_tendstoInMeasure h
  · intro n
    unfold criticalLocScore criticalLocSmooth
    have hi i := (s.law i).aemeasurable
    fun_prop
  · have hR := Edge.Gaussian.remainder_sum_negligible s criticalLocRem_measurable criticalLocRem_memLp
    rw [criticalLocRem_mean] at hR
    apply hR.congr_left
    intro n
    exact ae_of_all _ fun ω ↦ by
      simp only [criticalLoc_decomp,Finset.sum_add_distrib,mul_zero,sub_zero]
      change _/criticalRate n = _
      ring

noncomputable def radiusReflectedSample (s : IIDSample P (law (subuniformParam (1/2)))) :
    IIDSample P (law (subuniformParam (1/2))) :=
  {obs := fun i ω ↦ 2-s.obs i ω
   independent := (Threshold.mapSample s (fun x : ℝ ↦ 2-x) (by fun_prop)).independent
   law := fun i ↦ by
     have h := (Threshold.mapSample s (fun x : ℝ ↦ 2-x) (by fun_prop)).law i
     change HasLaw (fun ω ↦ 2-s.obs i ω) ((law (subuniformParam (1/2))).map (fun x : ℝ ↦ 2-x)) P at h
     rw [subuniform_reflect_law (by norm_num) (by norm_num)] at h
     exact h}

theorem criticalLocSmooth_Lipschitz :
    ∃ C≥0,∀ x∈Icc (-1/8:ℝ) (17/8),∀ y∈Icc (-1/8:ℝ) (17/8),
      |criticalLocSmooth x-criticalLocSmooth y|≤C*|x-y| := by
  let D (x : ℝ) := -(2+(x-1)^2)/(2-(x-1)^2)^2
  have hp (x : ℝ) (hx : x∈Icc (-1/8:ℝ) (17/8)) : 0<2-(x-1)^2 := by
    nlinarith [mul_nonneg (show 0≤x+1/8 by linarith [hx.1]) (show 0≤17/8-x by linarith [hx.2])]
  have hD : ContinuousOn D (Icc (-1/8:ℝ) (17/8)) :=
    ContinuousOn.div (by fun_prop) (by fun_prop) fun x hx ↦ pow_ne_zero _ (hp x hx).ne'
  obtain ⟨C,hC⟩ := isCompact_Icc.exists_bound_of_continuousOn hD
  let K := max C 0
  refine ⟨K,le_max_right _ _,?_⟩
  have hder (x : ℝ) (hx : x∈Icc (-1/8:ℝ) (17/8)) : HasDerivAt criticalLocSmooth (D x) x := by
    have h := (hasDerivAt_id x).sub_const 1
    convert h.neg.div ((h.pow 2).const_sub 2) (hp x hx).ne' using 1
    · rfl
    · dsimp [D]
      simp only [id_eq,Pi.pow_apply,Nat.reduceSub,pow_one,Nat.cast_ofNat]
      field_simp [(hp x hx).ne']
      ring
  have hc : ContinuousOn criticalLocSmooth (Icc (-1/8:ℝ) (17/8)) :=
    continuousOn_of_forall_continuousAt fun x hx ↦ (hder x hx).continuousAt
  have hb (x y : ℝ) (hx : x∈Icc (-1/8:ℝ) (17/8)) (hy : y∈Icc (-1/8:ℝ) (17/8)) (hxy : x<y) :
      |criticalLocSmooth y-criticalLocSmooth x|≤K*|y-x| := by
    have hsub := Icc_subset_Icc hx.1 hy.2
    obtain ⟨t,ht,h⟩ := exists_deriv_eq_slope criticalLocSmooth hxy (hc.mono hsub)
      (fun t ht ↦ (hder t (hsub (Ioo_subset_Icc_self ht))).differentiableAt.differentiableWithinAt)
    have hh := (hC t (hsub (Ioo_subset_Icc_self ht))).trans (le_max_left C (0:ℝ))
    rw [←(hder t (hsub (Ioo_subset_Icc_self ht))).deriv,h,Real.norm_eq_abs,abs_div,abs_of_pos (sub_pos.mpr hxy)] at hh
    rw [abs_of_pos (sub_pos.mpr hxy)]
    exact (div_le_iff₀ (sub_pos.mpr hxy)).mp hh
  intro x hx y hy
  rcases lt_trichotomy x y with h|rfl|h
  · rw [abs_sub_comm,abs_sub_comm x y]
    exact hb x y hx hy h
  · simp
  · exact hb y x hy hx h


theorem criticalLoc_smooth_shift (s : IIDSample P (law (subuniformParam (1/2)))) (v : ℝ) :
    TendstoInMeasure P (fun n ω ↦
      (∑ i∈Finset.range n,(criticalLocSmooth (s.obs i ω-v/criticalRate n)-criticalLocSmooth (s.obs i ω)))/criticalRate n)
      atTop (fun _ ↦ 0) := by
  let r := criticalRate
  obtain ⟨C,hC,hLip⟩ := criticalLocSmooth_Lipschitz
  have hstep : Tendsto (fun n : ℕ ↦ v/r n) atTop (𝓝 0) := by
    simpa [r,div_eq_mul_inv,Function.comp_def] using criticalRate_atTop.inv_tendsto_atTop.const_mul v
  have hs : Tendsto (fun n : ℕ ↦ C*|v| * ((n:ℝ)/(r n)^2)) atTop (𝓝 0) := by
    have h := (Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop.const_mul (C*|v|)
    apply (show Tendsto (fun n : ℕ ↦ C*|v| * (log n)⁻¹) atTop (𝓝 0) by simpa [Function.comp_def] using h).congr'
    filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
    have hn' : (1:ℝ)<n := by exact_mod_cast hn
    have hln := log_pos hn'
    have hn0 : 0<(n:ℝ) := by positivity
    unfold r criticalRate
    rw [sq_sqrt (mul_nonneg hn0.le hln.le)]
    field_simp [hn0.ne',hln.ne']
  rw [tendstoInMeasure_iff_measureReal_norm]
  intro ε hε
  apply tendsto_const_nhds.congr'
  filter_upwards [hs.eventually (Iio_mem_nhds hε),hstep.eventually
    (Ioo_mem_nhds (show (-1/8:ℝ)<0 by norm_num) (show (0:ℝ)<1/8 by norm_num)),
    criticalRate_atTop.eventually (eventually_gt_atTop 0)] with n hn hstep' hr
  symm
  rw [measureReal_def,ENNReal.toReal_eq_zero_iff]
  left
  have he : {ω | ε≤‖(∑ i∈Finset.range n,(criticalLocSmooth (s.obs i ω-v/criticalRate n)-criticalLocSmooth (s.obs i ω)))/criticalRate n-0‖} =
      {ω | ¬ ¬ ε≤‖(∑ i∈Finset.range n,(criticalLocSmooth (s.obs i ω-v/criticalRate n)-criticalLocSmooth (s.obs i ω)))/criticalRate n-0‖} := by ext ω; simp
  rw [he,←ae_iff]
  filter_upwards [criticalRadius_sample_support s] with ω hw
  simp only [mem_ofPred_eq,not_le,sub_zero,Real.norm_eq_abs]
  have hr' : 0<r n := hr
  have hbound : |(∑ i∈Finset.range n,(criticalLocSmooth (s.obs i ω-v/r n)-criticalLocSmooth (s.obs i ω)))/r n|≤
      C*|v| * ((n:ℝ)/(r n)^2) := by
    rw [abs_div,abs_of_pos hr']
    apply (div_le_div_of_nonneg_right (Finset.abs_sum_le_sum_abs _ _) hr'.le).trans
    have hsum : (∑ i∈Finset.range n,|criticalLocSmooth (s.obs i ω-v/r n)-criticalLocSmooth (s.obs i ω)|)≤
        ∑ i∈Finset.range n,C*(|v|/r n) := by
      apply Finset.sum_le_sum
      intro i hi
      have hx : s.obs i ω∈Icc (-1/8:ℝ) (17/8) := ⟨by linarith [(hw i).1],by linarith [(hw i).2]⟩
      have hp : s.obs i ω-v/r n∈Icc (-1/8:ℝ) (17/8) :=
        ⟨by linarith [(hw i).1,hstep'.2],by linarith [(hw i).2,hstep'.1]⟩
      have h := hLip _ hp _ hx
      rw [show s.obs i ω-v/r n-s.obs i ω= -(v/r n) by ring,abs_neg,abs_div,abs_of_pos hr'] at h
      exact h
    apply (div_le_div_of_nonneg_right hsum hr'.le).trans_eq
    simp [Finset.sum_const,Finset.card_range,nsmul_eq_mul]
    ring
  exact hbound.trans_lt hn

theorem criticalLoc_shift_remainder (s : IIDSample P (law (subuniformParam (1/2)))) (v : ℝ) :
    TendstoInMeasure P (fun n ω ↦
      (∑ i∈Finset.range n,criticalLocScore (s.obs i ω-v/criticalRate n))/criticalRate n-
      (∑ i∈Finset.range n,criticalLocScore (s.obs i ω))/criticalRate n+2*v)
      atTop (fun _ ↦ 0) := by
  let ν := law (subuniformParam (1/2))
  let := boundedCap_probability (by norm_num : (1/2:ℝ)<1) (subuniformParam_cap (by norm_num) (by norm_num))
  have he := subuniform_edge_law (by norm_num : (0:ℝ)<1/2) (by norm_num)
  have he' : Edge.EdgeLaw ν 1 2 ∧ Edge.EdgeDensity ν 1 2 (fun d ↦ density d (subuniformParam (1/2))) := by
    norm_num at he
    exact he
  let r := criticalRate
  let R := radiusReflectedSample s
  have hr : ∀ᶠ n in atTop,0<r n := criticalRate_atTop.eventually (eventually_gt_atTop 0)
  let S (s' : IIDSample P ν) (v : ℝ) n ω := Edge.score ν 2 (r n) n (fun i ↦ s'.obs i ω) v
  have hleft := Edge.Gaussian.local_drift (by norm_num : (1:ℝ)<2) s (-v) r hr 1 (by norm_num)
    (by simpa only [show (2:ℝ)-1=1 by norm_num,one_mul] using Edge.Gaussian.critical_square_lln he'.1 he'.2 s)
    (fun K hK ↦ Edge.Gaussian.critical_clearance he'.1 s K hK)
  have hright := Edge.Gaussian.local_drift (by norm_num : (1:ℝ)<2) R v r hr 1 (by norm_num)
    (by simpa only [show (2:ℝ)-1=1 by norm_num,one_mul] using Edge.Gaussian.critical_square_lln he'.1 he'.2 R)
    (fun K hK ↦ Edge.Gaussian.critical_clearance he'.1 R K hK)
  have hL : TendstoInMeasure P (fun n ω ↦ S s (-v) n ω-S s 0 n ω-v) atTop (fun _ ↦ 0) := by
    simpa only [S,ν,mul_one,sub_eq_add_neg,Pi.zero_def] using hleft
  have hR : TendstoInMeasure P (fun n ω ↦ S R v n ω-S R 0 n ω+v) atTop (fun _ ↦ 0) := by
    simpa only [S,ν,mul_one,Pi.zero_def] using hright
  have h := critical_zero_add (critical_zero_add hR (critical_zero_neg hL)) (criticalLoc_smooth_shift s v)
  apply TendstoInMeasure.congr' _ (ae_of_all _ fun _ ↦ rfl) h
  filter_upwards [hr] with n hn
  exact ae_of_all _ fun ω ↦ by
    have hobs (i : ℕ) : R.obs i ω=2-s.obs i ω := rfl
    have h1 (a : ℝ) (x : ℝ) : (r n*x+a)⁻¹=(x+a/r n)⁻¹/r n := by
      have heq : r n*x+a=r n*(x+a/r n) := by rw [mul_add,mul_div_cancel₀ _ hn.ne']
      rw [heq,mul_inv]
      ring
    unfold S Edge.score
    simp only [show (2:ℝ)-1=1 by norm_num,one_mul]
    have hz (x : ℝ) : (r n*x)⁻¹=x⁻¹/r n := by rw [mul_inv]; ring
    simp only [h1,hz,←Finset.sum_div,hobs,add_zero,criticalLocScore,Finset.sum_add_distrib,Finset.sum_sub_distrib]
    have heq (i : ℕ) : 2-(s.obs i ω-v/r n)=2-s.obs i ω+v/r n := by ring
    simp only [heq,neg_div,←sub_eq_add_neg]
    dsimp only [r]
    ring_nf
    have hh : (∑ x ∈ Finset.range n,(2-s.obs x ω+v*(criticalRate n)⁻¹)⁻¹) =
        ∑ x ∈ Finset.range n,(2+v*(criticalRate n)⁻¹-s.obs x ω)⁻¹ := by
      apply Finset.sum_congr rfl
      intro i hi
      congr 1
      ring
    rw [hh]
    ring

theorem criticalLoc_score_limit (s : IIDSample P (law (subuniformParam (1/2)))) (v : ℝ) :
    TendstoInDistribution (fun n ω ↦
      (∑ i∈Finset.range n,criticalLocScore (s.obs i ω-v/criticalRate n))/criticalRate n)
      atTop id (fun _ ↦ P) (gaussianReal (-(2*v)) 2) := by
  let g (z : ℝ) := z-2*v
  have hg : Continuous g := by unfold g; fun_prop
  have H := (criticalLoc_truth_score s).continuous_comp hg
  have H' : TendstoInDistribution (fun n ω ↦ g ((∑ i∈Finset.range n,criticalLocScore (s.obs i ω))/criticalRate n))
      atTop id (fun _ ↦ P) (gaussianReal (-(2*v)) 2) := by
    refine ⟨H.forall_aemeasurable,aemeasurable_id,?_⟩
    have hmap : (gaussianReal 0 2).map g=gaussianReal (-(2*v)) 2 := by
      have he : g=fun z ↦ z+ (-(2*v)) := by funext z; ring
      rw [he,gaussianReal_map_add_const,zero_add]
    simpa only [Measure.map_id,hmap,Function.comp_id,Function.comp_def,id_eq] using H.tendsto
  apply limit_of_sub_tendstoInMeasure H'
  · intro n
    unfold criticalLocScore criticalLocSmooth
    have h i := (s.law i).aemeasurable
    fun_prop
  · apply (criticalLoc_shift_remainder s v).congr_left
    intro n
    exact ae_of_all _ fun ω ↦ by unfold g; ring


/-- Global location fit, with scale and shape fixed at 1/2. The fitted
coordinate is the location minus its true value 1. -/
def CriticalLocationFits (s : IIDSample P (law (subuniformParam (1/2))))
    (m : EstimatorSequence Ω ℝ) : Prop :=
    ∀ n>0,∀ᵐ ω ∂P,∀ t : ℝ,
      (∏ i : Fin n,density (s.obs i ω) (criticalLocationParam t))≤
      ∏ i : Fin n,density (s.obs i ω) (criticalLocationParam (m.estimate n ω))

theorem criticalLocation_fit_root (s : IIDSample P (law (subuniformParam (1/2))))
    (m : EstimatorSequence Ω ℝ) (hm : CriticalLocationFits s m) {n : ℕ} (hn : 0<n) :
    ∀ᵐ ω ∂P, (∀ i : Fin n,s.obs i ω∈Ioo (m.estimate n ω) (2+m.estimate n ω)) ∧
      (∑ i : Fin n,criticalLocScore (s.obs i ω-m.estimate n ω))=0 := by
  filter_upwards [hm n hn,criticalRadius_sample_support s] with ω hfit hw
  let b := m.estimate n ω
  let x : Fin n→ℝ := fun i ↦ s.obs i ω
  have hpos (t : ℝ) (i : Fin n) (hi : x i∈Ioo t (2+t)) : 0<density (x i) (criticalLocationParam t) := by
    rw [criticalLocation_density hi]
    exact criticalCore_pos (abs_lt.mpr ⟨by linarith [hi.1],by linarith [hi.2]⟩)
  have htruth : 0<∏ i : Fin n,density (x i) (criticalLocationParam 0) :=
    Finset.prod_pos fun i _ ↦ hpos 0 i (by simpa using hw i)
  have hB : 0<∏ i : Fin n,density (x i) (criticalLocationParam b) := htruth.trans_le (hfit 0)
  have hfeas (i : Fin n) : x i∈Ioo b (2+b) := by
    by_contra hi
    have hz : density (x i) (criticalLocationParam b)=0 :=
      boundedCap_density_off_image (by norm_num : (1/2:ℝ)<1) (criticalLocation_cap b)
        (by rwa [criticalLocation_image])
    exact hB.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hz)
  let L (t : ℝ) := ∑ i : Fin n,log (density (x i) (criticalLocationParam t))
  have hder : HasDerivAt L (∑ i : Fin n,criticalLocScore (x i-b)) b :=
    HasDerivAt.fun_sum fun i _ ↦ criticalLocScore_deriv (hfeas i)
  have hmax : IsLocalMax L b := by
    have hball : ∀ᶠ t in 𝓝 b,∀ i : Fin n,x i∈Ioo t (2+t) := by
      apply eventually_all.mpr
      intro i
      filter_upwards [Iio_mem_nhds (hfeas i).1,Ioi_mem_nhds (show x i-2<b by linarith [(hfeas i).2])] with t ht hu
      exact ⟨ht,by linarith only [show x i-2<t from hu]⟩
    filter_upwards [hball] with t ht
    unfold L
    rw [←log_prod (fun i _ ↦ (hpos t i (ht i)).ne'),←log_prod (fun i _ ↦ (hpos b i (hfeas i)).ne')]
    exact Real.log_le_log (Finset.prod_pos fun i _ ↦ hpos t i (ht i)) (hfit t)
  exact ⟨hfeas,hmax.hasDerivAt_eq_zero hder⟩

theorem criticalLocation_root_crossing (s : IIDSample P (law (subuniformParam (1/2))))
    (m : EstimatorSequence Ω ℝ) (hm : CriticalLocationFits s m) {n : ℕ} (hn : 0<n) (t : ℝ) :
    ∀ᵐ ω ∂P, t<m.estimate n ω ↔
      (∃ i : Fin n,2+t≤s.obs i ω) ∨
      ((∀ i : Fin n,s.obs i ω∈Ioo t (2+t)) ∧ 0<∑ i : Fin n,criticalLocScore (s.obs i ω-t)) := by
  filter_upwards [criticalLocation_fit_root s m hm hn] with ω hroot
  let F : Set ℝ := {t | ∀ i : Fin n,s.obs i ω∈Ioo t (2+t)}
  let S (t : ℝ) := ∑ i : Fin n,criticalLocScore (s.obs i ω-t)
  have hanti : StrictAntiOn S F := by
    intro a ha b hb hab
    unfold S
    have hh (i : Fin n) : criticalLocScore (s.obs i ω-b)<criticalLocScore (s.obs i ω-a) :=
      criticalLocScore_antitone (s.obs i ω) ⟨by linarith [(ha i).2],(ha i).1⟩
        ⟨by linarith [(hb i).2],(hb i).1⟩ hab
    exact Finset.sum_lt_sum (fun i _ ↦ (hh i).le) ⟨⟨0,hn⟩,Finset.mem_univ _,hh _⟩
  by_cases hleft : ∃ i : Fin n,2+t≤s.obs i ω
  · obtain ⟨i,hi⟩ := hleft
    have ht : t<m.estimate n ω := by linarith [(hroot.1 i).2]
    exact iff_of_true ht (Or.inl ⟨i,hi⟩)
  · by_cases ht : t∈F
    · refine ⟨fun h ↦ Or.inr ⟨ht,?_⟩,?_⟩
      · have hh := hanti ht hroot.1 h
        simpa [S,hroot.2] using hh
      · rintro (h|⟨_,hs⟩)
        · exact (hleft h).elim
        · by_contra! hh
          rcases hh.eq_or_lt with he|he
          · rw [←he,hroot.2] at hs
            exact lt_irrefl _ hs
          · have h := hanti hroot.1 ht he
            change S t< S (m.estimate n ω) at h
            have hz : S (m.estimate n ω)=0 := hroot.2
            change 0<S t at hs
            linarith
    · have hright : ∃ i : Fin n,s.obs i ω≤t := by
        by_contra! h
        exact ht (fun i ↦ ⟨h i,lt_of_not_ge (fun hi ↦ hleft ⟨i,hi⟩)⟩)
      obtain ⟨i,hi⟩ := hright
      have hnot : ¬t<m.estimate n ω := by linarith [(hroot.1 i).1]
      exact iff_of_false hnot (fun h ↦ h.elim hleft (fun h ↦ ht h.1))

/-- Actual critical held-scale, held-shape location MLE, in unit
half-width coordinates. -/
theorem criticalLocation_fit_limit (s : IIDSample P (law (subuniformParam (1/2))))
    (m : EstimatorSequence Ω ℝ) (hm : CriticalLocationFits s m) :
    TendstoInDistribution (fun n ω ↦ criticalRate n*m.estimate n ω)
      atTop id (fun _ ↦ P) (gaussianReal 0 (1/2)) := by
  let r := criticalRate
  let L (v : ℝ) n ω := (∑ i∈Finset.range n,criticalLocScore (s.obs i ω-v/r n))/r n
  let F (n : ℕ) (v : ℝ) := {ω | ¬∀ i : Fin n,s.obs i ω∈Ioo (v/r n) (2+v/r n)}
  let E (n : ℕ) (v : ℝ) := {ω | 0<L v n ω}
  let G (n : ℕ) (v : ℝ) := {ω | ∃ i : Fin n,2+v/r n≤s.obs i ω} ∪
    {ω | (∀ i : Fin n,s.obs i ω∈Ioo (v/r n) (2+v/r n)) ∧ 0<L v n ω}
  have hr : ∀ᶠ n in atTop,0<r n := criticalRate_atTop.eventually (eventually_gt_atTop 0)
  have H : TendstoInDistribution (fun n ω ↦ r n*(m.estimate n ω-0)) atTop id (fun _ ↦ P)
      (gaussianReal 0 (1/2)) := by
    apply Monotone.limit_of_crossings m.estimate 0 r (fun n ↦ (m.measurable_estimate n).aemeasurable) hr G univ dense_univ
    · intro v _
      filter_upwards [hr,eventually_gt_atTop (0:ℕ)] with n hn hn0
      filter_upwards [criticalLocation_root_crossing s m hm hn0 (v/r n)] with ω hw
      rw [zero_add,hw]
      have hs : 0<L v n ω ↔ 0<∑ i : Fin n,criticalLocScore (s.obs i ω-v/r n) := by
        unfold L
        rw [div_pos_iff_of_pos_right hn,
          Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ criticalLocScore (s.obs i ω-v/r n)) n]
      simp only [G,mem_union,mem_ofPred_eq,hs]
    · intro v _
      have h := criticalLoc_score_limit s v
      let g (x : ℝ) := v+x/2
      have hg : Continuous g := by unfold g; fun_prop
      have hmap : (gaussianReal (-(2*v)) 2).map g=gaussianReal 0 (1/2) := by
        have he : g=(fun x : ℝ ↦ x+v) ∘ (fun x : ℝ ↦ x/2) := by funext x; simp [g]; ring
        rw [he,←Measure.map_map (by fun_prop) (by fun_prop),gaussianReal_map_div_const,gaussianReal_map_add_const]
        congr 1
        · ring
        · apply NNReal.eq
          norm_num
      have H := h.continuous_comp hg
      have H' : TendstoInDistribution (fun n ω ↦ g (L v n ω)) atTop id (fun _ ↦ P)
          (gaussianReal 0 (1/2)) := by
        refine ⟨H.forall_aemeasurable,aemeasurable_id,?_⟩
        simpa only [Measure.map_id,Function.comp_id,hmap,Function.comp_def,id_eq] using H.tendsto
      let := nullSingletonClass_gaussianReal (μ:=0) (show (1/2:NNReal)≠0 by norm_num)
      have hnull : (gaussianReal 0 (1/2)).map id (frontier (Ioi v))=0 := by
        rw [Measure.map_id,frontier_Ioi,measure_singleton]
      have ht := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' H'.tendsto hnull
      have ht' := (ENNReal.continuousAt_toReal (measure_ne_top ((gaussianReal 0 (1/2)).map id) (Ioi v))).tendsto.comp ht
      have hE : Tendsto (fun n ↦ P.real (E n v)) atTop (𝓝 ((gaussianReal 0 (1/2)).real (Ioi v))) := by
        have hlim : Tendsto (fun n ↦ ((P.map (fun ω ↦ g (L v n ω))) (Ioi v)).toReal) atTop
          (𝓝 (((gaussianReal 0 (1/2)).map id) (Ioi v)).toReal) := ht'
        rw [Measure.map_id] at hlim
        apply hlim.congr
        intro n
        rw [Measure.map_apply_of_aemeasurable (H'.forall_aemeasurable n) measurableSet_Ioi,measureReal_def]
        congr 2
        ext ω
        change v<v+L v n ω/2 ↔ 0<L v n ω
        rw [lt_add_iff_pos_right,div_pos_iff_of_pos_right (by norm_num)]
      have hF : Tendsto (fun n ↦ P.real (F n v)) atTop (𝓝 0) := by
        let R := radiusEdgeSample s
        let := boundedCap_probability (by norm_num : (1/2:ℝ)<1) (subuniformParam_cap (by norm_num) (by norm_num))
        let : IsProbabilityMeasure ((law (subuniformParam (1/2))).map nearestEdge) :=
          (Measure.isProbabilityMeasure_map_iff nearestEdge_measurable.aemeasurable).mpr inferInstance
        have he := foldedEdge_law (by norm_num : (0:ℝ)<1/2) (by norm_num)
        norm_num at he
        have hc := Edge.Gaussian.critical_clearance he.1 R (|v|+1) (by positivity)
        apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hc
          (Eventually.of_forall fun _ ↦ measureReal_nonneg)
        filter_upwards [hr] with n hn
        apply measureReal_mono
        swap
        · exact measure_ne_top _ _
        intro ω hw
        obtain ⟨i,hi⟩ := not_forall.mp hw
        refine ⟨i,?_⟩
        change min (s.obs i ω) (2-s.obs i ω)≤(|v|+1)/r n
        simp only [mem_Ioo,not_and_or,not_lt] at hi
        rcases hi with h|h
        · exact (min_le_left _ _).trans (h.trans (div_le_div_of_nonneg_right (by linarith [le_abs_self v]) hn.le))
        · have hh : 2-s.obs i ω≤ -(v/r n) := by linarith only [h]
          have hbound : -(v/r n)≤(|v|+1)/r n := by
            rw [←neg_div]
            exact div_le_div_of_nonneg_right (by linarith [neg_le_abs v]) hn.le
          exact (min_le_right _ _).trans (hh.trans hbound)
      apply Monotone.event_limit_of_agree_off (fun n ↦ E n v) (fun n ↦ G n v) (fun n ↦ F n v) _ hE hF
      filter_upwards [] with n ω hw
      have hf : ∀ i : Fin n,s.obs i ω∈Ioo (v/r n) (2+v/r n) := not_not.mp hw
      simp only [G,E,mem_union,mem_ofPred_eq]
      exact ⟨fun h ↦ Or.inr ⟨hf,h⟩,fun h ↦ h.elim
        (fun ⟨i,hi⟩ ↦ ((hf i).2.not_ge hi).elim) And.right⟩
  simpa only [sub_zero] using H


/-- Joint normal law of the two singular endpoint score components.
The cross moment is finite even though each variance is infinite. The
normalization makes that cross moment vanish in the characteristic
factorization. -/
theorem subuniform_critical_two_edge_score
    (s : IIDSample P (law (subuniformParam (1/2)))) :
    TendstoInDistribution (fun n ω ↦
      (Edge.score (law (subuniformParam (1/2))) 2 (criticalRate n) n (fun i ↦ s.obs i ω) 0,
       Edge.score (law (subuniformParam (1/2))) 2 (criticalRate n) n (fun i ↦ 2-s.obs i ω) 0))
      atTop id (fun _ ↦ P) ((gaussianReal 0 1).prod (gaussianReal 0 1)) := by
  let ν := law (subuniformParam (1/2))
  let R := radiusReflectedSample s
  let := boundedCap_probability (by norm_num : (1/2:ℝ)<1) (subuniformParam_cap (by norm_num) (by norm_num))
  have he := subuniform_edge_law (by norm_num : (0:ℝ)<1/2) (by norm_num)
  have he' : Edge.EdgeLaw ν 1 2 ∧ Edge.EdgeDensity ν 1 2 (fun d ↦ density d (subuniformParam (1/2))) := by
    norm_num at he
    exact he
  let M := ∫ x,x⁻¹ ∂ν
  let f (x : ℝ) := x⁻¹-M
  let g (x : ℝ) := (2-x)⁻¹-M
  let h (_ : ℝ) := (0:ℝ)
  let u n := (criticalRate n)⁻¹
  let w (_ : ℕ) := (0:ℝ)
  have hfi : Integrable (fun x : ℝ ↦ x⁻¹) ν := by
    simpa only [pow_one] using Edge.inverse_moment_integrable he'.1 he'.2 1 (by norm_num)
  have hgi : Integrable (fun x : ℝ ↦ (2-x)⁻¹) ν := by
    have hr : ν.map (fun x : ℝ ↦ 2-x)=ν := subuniform_reflect_law (by norm_num) (by norm_num)
    have hh : Integrable (fun x : ℝ ↦ x⁻¹) (ν.map (fun x : ℝ ↦ 2-x)) := hr.symm ▸ hfi
    exact (integrable_map_measure (by fun_prop) (by fun_prop : Measurable (fun x : ℝ ↦ 2-x)).aemeasurable).mp hh
  have hcross : Integrable (fun x : ℝ ↦ x⁻¹*(2-x)⁻¹) ν := by
    apply ((hfi.add hgi).div_const 2).congr
    filter_upwards [subuniform_support (by norm_num : (0:ℝ)<1/2) (by norm_num)] with x hx
    change (x⁻¹+(2-x)⁻¹)/2=x⁻¹*(2-x)⁻¹
    field_simp [hx.1.ne',(show 0<2-x by linarith [hx.2]).ne']
    ring
  have hf : Measurable f := by unfold f; fun_prop
  have hg : Measurable g := by unfold g; fun_prop
  have hfi' : Integrable f ν := hfi.sub (integrable_const _)
  have hgi' : Integrable g ν := hgi.sub (integrable_const _)
  have hfg : Integrable (fun x ↦ |f x| * |g x|) ν := by
    have hi : Integrable (fun x ↦ f x*g x) ν := by
      apply (((hcross.sub (hfi.const_mul M)).sub (hgi.const_mul M)).add (integrable_const (M*M))).congr
      exact ae_of_all _ fun x ↦ by dsimp [f,g]; ring
    simpa only [abs_mul] using hi.abs
  have hrate : Tendsto (fun n : ℕ ↦ (n:ℝ)*(|u n| * |u n|)) atTop (𝓝 0) := by
    have hh := (tendsto_log_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop
    apply (show Tendsto (fun n : ℕ ↦ (log n)⁻¹) atTop (𝓝 0) from hh).congr'
    filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
    have hn' : (1:ℝ)<n := by exact_mod_cast hn
    have hln := log_pos hn'
    have hn0 : 0<(n:ℝ) := by positivity
    unfold u criticalRate
    rw [abs_of_nonneg (by positivity),←mul_inv,←pow_two,sq_sqrt (mul_nonneg hn0.le hln.le)]
    field_simp [hn0.ne',hln.ne']
  have hrow (s' : IIDSample P ν) n ω :
      Triang.rowSum s' f u n ω=Edge.score ν 2 (criticalRate n) n (fun i ↦ s'.obs i ω) 0 := by
    unfold Triang.rowSum Edge.score f u M
    simp only [show (2:ℝ)-1=1 by norm_num,one_mul,add_zero,mul_inv,Finset.sum_sub_distrib,
      Finset.sum_const,Finset.card_range,nsmul_eq_mul,←Finset.mul_sum]
    ring
  have hF : TendstoInDistribution (Triang.rowSum s f u) atTop id (fun _ ↦ P) (gaussianReal 0 1) := by
    have H := Edge.Gaussian.critical_truth_clt he'.1 he'.2 s
    rw [show (1:ℝ).toNNReal=(1:NNReal) by norm_num] at H
    exact H.congr (fun n ↦ ae_of_all _ fun ω ↦ (hrow s n ω).symm) (ae_of_all _ fun _ ↦ rfl)
  have hG : TendstoInDistribution (Triang.rowSum s g u) atTop id (fun _ ↦ P) (gaussianReal 0 1) := by
    have H := Edge.Gaussian.critical_truth_clt he'.1 he'.2 R
    rw [show (1:ℝ).toNNReal=(1:NNReal) by norm_num] at H
    exact H.congr (fun n ↦ ae_of_all _ fun ω ↦ (hrow R n ω).symm) (ae_of_all _ fun _ ↦ rfl)
  have hH : TendstoInDistribution (Triang.rowSum s h w) atTop id (fun _ ↦ P) (Measure.dirac (0:ℝ)) := by
    refine ⟨fun n ↦ Triang.rowSum_aemeasurable s measurable_const w n,measurable_id.aemeasurable,?_⟩
    have he (n : ℕ) : (Triang.rowSum s h w n)=fun _ ↦ 0 := by funext ω; simp [Triang.rowSum,h,w]
    simp_rw [he]
    simp only [Measure.map_const,measure_univ,one_smul,Measure.map_id]
    exact tendsto_const_nhds
  have H := Triang.joint_rowSum_of_cross s hf hg (show Measurable h from measurable_const)
    hfi' hgi' (integrable_const _) hfg
    (by simpa [h] using (integrable_zero : Integrable (fun _ : ℝ ↦ (0:ℝ)) ν))
    (by simpa [h] using (integrable_zero : Integrable (fun _ : ℝ ↦ (0:ℝ)) ν))
    u u w hrate (by simp [w]) (by simp [w]) hF hG hH
  let Q := gaussianReal 0 1
  let pr : ℝ×ℝ×ℝ→ℝ×ℝ := fun x ↦ (x.1,x.2.1)
  have hpr : Continuous pr := by unfold pr; fun_prop
  have hmap : (Q.prod (Q.prod (Measure.dirac (0:ℝ)))).map pr=Q.prod Q := by
    rw [show pr=Prod.map id Prod.fst from rfl,←Measure.map_prod_map _ _ measurable_id measurable_fst,
      Measure.map_id,Measure.map_fst_prod,measure_univ,one_smul]
  have H' := H.continuous_comp hpr
  refine ⟨?_,measurable_id.aemeasurable,?_⟩
  · intro n
    exact H'.forall_aemeasurable n |>.congr (ae_of_all _ fun ω ↦ by
      change (Triang.rowSum s f u n ω,Triang.rowSum s g u n ω)=_
      rw [hrow s n ω,show Triang.rowSum s g u n ω=Triang.rowSum R f u n ω from rfl,hrow R n ω]
      rfl)
  · have hEq (n : ℕ) : (pr ∘ fun ω ↦ (Triang.rowSum s f u n ω,Triang.rowSum s g u n ω,Triang.rowSum s h w n ω)) =
        (fun ω ↦ (Edge.score ν 2 (criticalRate n) n (fun i ↦ s.obs i ω) 0,
        Edge.score ν 2 (criticalRate n) n (fun i ↦ 2-s.obs i ω) 0)) := by
        funext ω
        change (Triang.rowSum s f u n ω,Triang.rowSum s g u n ω)=_
        rw [hrow s n ω,show Triang.rowSum s g u n ω=Triang.rowSum R f u n ω from rfl,hrow R n ω]
        rfl
    simpa only [Measure.map_id,Function.comp_id,hEq,hmap,Q] using H'.tendsto


/-- For every subuniform shape, the actual observation log-score in
quantile level coordinates. -/
noncomputable def subuniformObsScore (l u : ℝ) :=
  -(l-1)*(u^(l-2)-(1-u)^(l-2))/(l*(u^(l-1)+(1-u)^(l-1))^2)

theorem subuniformObsScore_deriv {l u : ℝ} (hl : 0<l) (h1 : l<1) (hu : u∈Ioo 0 1) :
    HasDerivAt (fun x ↦ log (density x (subuniformParam l)))
      (subuniformObsScore l u) (physical (subuniformParam l) u) := by
  let p := subuniformParam l
  let x := physical p u
  have hp := subuniformParam_cap hl h1
  have hx : UnivariateML.AE4TukeyLambda.quantileExtended l u=(x-1)/l := by
    change UnivariateML.TLHeldScale.Q l u=(x-1)/l
    change UnivariateML.TLHeldScale.Q l u=(1+l*UnivariateML.TLHeldScale.Q l u-1)/l
    rw [add_sub_cancel_left,mul_div_cancel_left₀ _ hl.ne']
  have hD := UnivariateML.AE10TukeyLambda.interior_score hl hu hx
  have he : (fun t ↦ log (density t p)) =ᶠ[𝓝 x] UnivariateML.AE10TukeyLambda.interiorLogDensity l 1 l := by
    have hx0 : x∈Ioo (0:ℝ) 2 := by
      rw [←subuniformParam_image hl]
      exact ⟨u,hu,rfl⟩
    filter_upwards [Ioo_mem_nhds hx0.1 hx0.2] with t ht
    have h := ht
    rw [←subuniformParam_image hl] at h
    obtain ⟨w,hw,hq⟩ := h
    have hh : UnivariateML.TLHeldScale.Q l w=(t-p 0)/p 1 := by
      change UnivariateML.TLHeldScale.Q l w=(t-1)/l
      change 1+l*UnivariateML.TLHeldScale.Q l w=t at hq
      apply (eq_div_iff hl.ne').mpr
      linarith only [hq]
    have hden := boundedCap_density_graph_exp h1 hp hw hh
    rw [hden,log_exp]
    rfl
  apply HasDerivAt.congr_of_eventuallyEq _ he
  convert hD using 1
  unfold subuniformObsScore
  ring

/-- The leading score singularity at either vanishing-density edge is
exactly alpha-1 divided by the distance. The theorem is about the actual
log-density, not the power surrogate. -/
theorem subuniformObsScore_edge_ratio {l : ℝ} (hl : 0<l) (h1 : l<1) :
    Tendsto (fun u : ℝ ↦ physical (subuniformParam l) u * subuniformObsScore l u)
      (𝓝[>] 0) (𝓝 (1/l-1)) := by
  let p := subuniformParam l
  have hgap := subuniform_edge (p:=p) hl h1
  have h0 : lowerEndpoint p=0 := by change 1-l/l=0; rw [div_self hl.ne',sub_self]
  have hscale : p 1/p 2=1 := div_self hl.ne'
  rw [h0,hscale] at hgap
  simp only [sub_zero] at hgap
  have hu : Tendsto (fun u : ℝ ↦ u) (𝓝[>] 0) (𝓝 0) := tendsto_id.mono_left nhdsWithin_le_nhds
  have hB (a : ℝ) (ha : 0<a) : Tendsto (fun u : ℝ ↦ u^a/(1-u)^a) (𝓝[>] 0) (𝓝 0) := by
    have h := hu.rpow_const_nhds_zero ha
    have h' : Tendsto (fun u : ℝ ↦ (1-u)^a) (𝓝[>] 0) (𝓝 1) := by
      simpa only [sub_zero,one_rpow] using ((tendsto_const_nhds (x:=(1:ℝ))).sub hu).rpow_const
        (Or.inl (by norm_num : (1:ℝ)-0≠0))
    have H := h.div h' one_ne_zero
    rw [zero_div] at H
    exact H.congr fun _ ↦ rfl
  have hA := (tendsto_const_nhds (x:=(1:ℝ))).sub (hB (2-l) (by linarith))
  have hC := ((tendsto_const_nhds (x:=(1:ℝ))).add (hB (1-l) (by linarith))).pow 2
  have H := (hgap.mul (hA.div hC (by norm_num))).const_mul ((1-l)/l)
  have hlim : (1-l)/l*(1*((1-0)/(1+0)^2))=1/l-1 := by field_simp [hl.ne']; ring
  rw [hlim] at H
  apply H.congr'
  filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ)),eventually_nhdsWithin_of_eventually_nhds
    (Iio_mem_nhds (show (0:ℝ)<1 by norm_num))] with u hu0 hu1
  have hu : 0<u := hu0
  have hv := sub_pos.mpr hu1
  have hD : 0<u^(l-1)+(1-u)^(l-1) := add_pos (rpow_pos_of_pos hu _) (rpow_pos_of_pos hv _)
  have hA : u^(l-1)+(1-u)^(l-1)=u^(l-1)*(1+u^(1-l)/(1-u)^(1-l)) := by
    rw [mul_add,mul_one,←mul_div_assoc]
    rw [←rpow_add hu,show l-1+(1-l)=0 by ring,rpow_zero]
    rw [show l-1= -(1-l) by ring,rpow_neg hv.le,one_div]
  have hB' : u^(l-2)-(1-u)^(l-2)=u^(l-2)*(1-u^(2-l)/(1-u)^(2-l)) := by
    rw [mul_sub,mul_one,←mul_div_assoc,←rpow_add hu,show l-2+(2-l)=0 by ring,rpow_zero]
    rw [show l-2= -(2-l) by ring,rpow_neg hv.le,one_div]
  have hpow : u^(l-2)/(u^(l-1))^2=(u^l)⁻¹ := by
    rw [←Real.rpow_natCast (u^(l-1)) 2,←Real.rpow_mul hu.le,←rpow_sub hu,show l-2-(l-1)*(↑(2:ℕ):ℝ)= -l by push_cast; ring,rpow_neg hu.le]
  change (1-l)/l*(physical p u/u^l*((1-u^(2-l)/(1-u)^(2-l))/(1+u^(1-l)/(1-u)^(1-l))^2))=
    physical p u*subuniformObsScore l u
  unfold subuniformObsScore
  rw [hA,hB',mul_pow]
  have hpos : 0<1+u^(1-l)/(1-u)^(1-l) := by positivity
  have he : -(l-1)*(u^(l-2)*(1-u^(2-l)/(1-u)^(2-l)))/
      (l*((u^(l-1))^2*(1+u^(1-l)/(1-u)^(1-l))^2))=
      (1-l)/l*(u^(l-2)/(u^(l-1))^2)*((1-u^(2-l)/(1-u)^(2-l))/(1+u^(1-l)/(1-u)^(1-l))^2) := by
    field_simp [hl.ne',(rpow_pos_of_pos hu (l-1)).ne',hpos.ne']
    ring
  rw [he,hpow]
  ring

/-- The canonical Poisson score crossing for the true folded Tukey
distance at every fractional shape. This is a singular-score
experiment, not yet a likelihood-maximizer limit. -/
theorem subuniform_fractional_folded_crossing {l : ℝ} (hl : 1/2<l) (h1 : l<1)
    (s : IIDSample P (law (subuniformParam l))) (v t : ℝ) :
    Tendsto (fun n ↦ P.real {ω |
      ¬Edge.feasible (Edge.scale 2 (1/l) n) n (fun i ↦ nearestEdge (s.obs i ω)) v ∨
      t<Edge.score ((law (subuniformParam l)).map nearestEdge) (1/l) (Edge.scale 2 (1/l) n)
        n (fun i ↦ nearestEdge (s.obs i ω)) v})
      atTop (𝓝 ((poissonLaw (1/l)).real (poissonThresholdCrossing (1/l) v t))) := by
  have hl0 : 0<l := by linarith
  let := boundedCap_probability h1 (subuniformParam_cap hl0 h1)
  let : IsProbabilityMeasure ((law (subuniformParam l)).map nearestEdge) :=
    (Measure.isProbabilityMeasure_map_iff nearestEdge_measurable.aemeasurable).mpr inferInstance
  obtain ⟨he,hd⟩ := foldedEdge_law hl0 h1
  let R := Threshold.mapSample s nearestEdge nearestEdge_measurable
  exact Edge.fractional_crossing he hd
    ((one_lt_div hl0).mpr (by simpa using h1)) ((div_lt_iff₀ hl0).mpr (by linarith)) R v t

end Asymptotics.TukeyLambdaRegular
end
