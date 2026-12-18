module

public import Asymptotics.Families.ParetoClanFractionalScore
public import Asymptotics.Families.SupportEdgeTruncation
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.ParetoClanFractionalResidual
open ParetoClanEdgeScore ParetoClanFractionalScore
local notation "V" => GB2.Parameter

noncomputable def residualBound (p : V) :=
  p 0*(p 1+p 2)*(1+exp (-(p 0*log (p 3))))

theorem residualBound_pos {p : V} (hp : p∈GB2.domain) : 0<residualBound p :=
  mul_pos (mul_pos hp.1 (add_pos hp.2.1 hp.2.2.1)) (by positivity)

theorem residual_nonneg {p : V} (hp : p∈GB2.domain) (d : ℝ) : 0≤distanceResidual p d := by
  unfold distanceResidual ParetoClanEdgeScore.residual
  exact mul_nonneg (mul_nonneg (mul_nonneg hp.1.le (add_nonneg hp.2.1.le hp.2.2.1.le))
    (sigmoid_pos _).le) (exp_pos _).le

theorem residual_bound {p : V} (hp : p∈GB2.domain) {d : ℝ} (hd : 0<d) :
    distanceResidual p d≤residualBound p*d^(edgePower p)*d⁻¹ := by
  unfold distanceResidual ParetoClanEdgeScore.residual residualBound
  rw [exp_neg,exp_log hd]
  have h := mul_le_mul_of_nonneg_left (sigmoid_gap_bound hp hd)
    (mul_nonneg hp.1.le (add_nonneg hp.2.1.le hp.2.2.1.le))
  exact (mul_le_mul_of_nonneg_right h (inv_nonneg.mpr hd.le)).trans_eq (by ring)

theorem residual_integrable {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) :
    Integrable (distanceResidual p) (distanceLaw p) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3)
    hp.1 hp.2.1 hp.2.2.1
  have h := Edge.inverse_moment_integrable (edge_law hp) (edge_density hp) 1 (by simpa using ha)
  have hi : Integrable (fun x : ℝ ↦ x⁻¹) (distanceLaw p) := by simpa only [pow_one] using h
  apply (hi.const_mul (p 0*(p 1+p 2))).mono'
    ((residual_continuous p).measurable.comp measurable_log).aestronglyMeasurable
  filter_upwards [(edge_law hp).distance_pos] with x hx
  change ‖distanceResidual p x‖≤_
  rw [Real.norm_of_nonneg (residual_nonneg hp x)]
  unfold distanceResidual ParetoClanEdgeScore.residual
  rw [exp_neg,exp_log hx]
  have h := mul_le_mul_of_nonneg_left (sigmoid_lt_one (p 0*(log x-log (p 3)))).le
    (mul_nonneg hp.1.le (add_nonneg hp.2.1.le hp.2.2.1.le))
  simp only [mul_one] at h
  exact mul_le_mul_of_nonneg_right h (inv_nonneg.mpr hx.le)

theorem residual_mean_all {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) :
    ∫ d,distanceResidual p d ∂distanceLaw p =
      (exponent p-1)*(∫ d,d⁻¹ ∂distanceLaw p) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3)
    hp.1 hp.2.1 hp.2.2.1
  have hi : Integrable (fun d : ℝ ↦ d⁻¹) (distanceLaw p) := by
    simpa only [pow_one] using Edge.inverse_moment_integrable (edge_law hp) (edge_density hp) 1
      (by simpa using ha)
  have h := outwardScore_centered hp ha
  have he : outwardScore p =ᵐ[distanceLaw p] fun d ↦
      (exponent p-1)*d⁻¹-distanceResidual p d :=
    (edge_law hp).distance_pos.mono fun d hd ↦ outwardScore_decompose p hd
  rw [integral_congr_ae he,integral_sub (hi.const_mul _) (residual_integrable hp ha),
    integral_const_mul,sub_eq_zero] at h
  exact h.symm

noncomputable def nearRow (p : V) (n : ℕ) (d : ℝ) :=
  (Ioc 0 (1/rate p n)).indicator (distanceResidual p) d/rate p n

noncomputable def tailRow (p : V) (n : ℕ) (d : ℝ) :=
  (Ioi (1/rate p n)).indicator (distanceResidual p) d/rate p n

theorem nearRow_measurable (p : V) (n : ℕ) : Measurable (nearRow p n) :=
  (((residual_continuous p).measurable.comp measurable_log).indicator measurableSet_Ioc).div_const _

theorem tailRow_measurable (p : V) (n : ℕ) : Measurable (tailRow p n) :=
  (((residual_continuous p).measurable.comp measurable_log).indicator measurableSet_Ioi).div_const _

theorem nearRow_integrable {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (n : ℕ) :
    Integrable (nearRow p n) (distanceLaw p) :=
  ((residual_integrable hp ha).indicator measurableSet_Ioc).div_const _

theorem tailRow_integrable {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (n : ℕ) :
    Integrable (tailRow p n) (distanceLaw p) :=
  ((residual_integrable hp ha).indicator measurableSet_Ioi).div_const _

theorem nearRow_mean_small {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ d,nearRow p n d ∂distanceLaw p)) atTop (𝓝 0) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3)
    hp.1 hp.2.1 hp.2.2.1
  let ν := distanceLaw p
  let r := rate p
  have he := edge_law hp
  have hi : Integrable (fun d : ℝ ↦ d⁻¹) ν := by
    simpa only [pow_one] using Edge.inverse_moment_integrable he (edge_density hp) 1 (by simpa using ha)
  have hL := SupportEdgeTruncation.near_inverse_expectation_limit he (edge_density hp) ha (M:=1) one_pos
  have hpow : Tendsto (fun n ↦ (1/r n)^(edgePower p)) atTop (𝓝 0) := by
    have ht : Tendsto (fun n ↦ 1/r n) atTop (𝓝 0) := by
      have h := (Edge.scale_tendsto he).inv_tendsto_atTop
      change Tendsto (fun n : ℕ ↦ (r n)⁻¹) atTop (𝓝 0) at h
      simpa only [one_div] using h
    simpa only [Function.comp_def,Real.zero_rpow (edgePower_pos hp).1.ne'] using
      ((Real.continuousAt_rpow_const 0 (edgePower p) (Or.inr (edgePower_pos hp).1.le)).tendsto.comp ht)
  have hbound := (hpow.const_mul (residualBound p)).mul hL
  simp only [mul_zero,zero_mul] at hbound
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hbound
  · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    have hr : 0<r n := Edge.scale_pos he hn
    apply mul_nonneg (Nat.cast_nonneg _)
    apply integral_nonneg
    intro d
    unfold nearRow
    exact div_nonneg (indicator_nonneg (fun _ _ ↦ residual_nonneg hp _) d) hr.le
  · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    have hr : 0<r n := Edge.scale_pos he hn
    unfold nearRow
    rw [integral_div,integral_indicator measurableSet_Ioc]
    have hI : (∫ d in Ioc 0 (1/r n),distanceResidual p d ∂ν)≤
        residualBound p*(1/r n)^(edgePower p)*(∫ d in Ioc 0 (1/r n),d⁻¹ ∂ν) := by
      rw [← integral_const_mul]
      apply integral_mono_ae (residual_integrable hp ha).integrableOn (hi.const_mul _).integrableOn
      filter_upwards [ae_restrict_mem (μ:=ν) measurableSet_Ioc] with d hd
      exact (residual_bound hp hd.1).trans
        (mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left
          (Real.rpow_le_rpow hd.1.le hd.2 (edgePower_pos hp).1.le) (residualBound_pos hp).le)
          (inv_nonneg.mpr hd.1.le))
    have h := mul_le_mul_of_nonneg_left hI (div_nonneg (Nat.cast_nonneg n) hr.le)
    change (n:ℝ)*((∫ d in Ioc 0 (1/r n),distanceResidual p d ∂ν)/r n) ≤
      residualBound p*(1/r n)^(edgePower p)*((n:ℝ)/r n*(∫ d in Ioc 0 (1/r n),d⁻¹ ∂ν))
    linarith only [h,show (n:ℝ)*((∫ d in Ioc 0 (1/r n),distanceResidual p d ∂ν)/r n)=
      (n:ℝ)/r n*(∫ d in Ioc 0 (1/r n),distanceResidual p d ∂ν) by ring,
      show residualBound p*(1/r n)^(edgePower p)*((n:ℝ)/r n*(∫ d in Ioc 0 (1/r n),d⁻¹ ∂ν))=
        (n:ℝ)/r n*(residualBound p*(1/r n)^(edgePower p)*(∫ d in Ioc 0 (1/r n),d⁻¹ ∂ν)) by ring]

theorem residual_sq_bound {p : V} (hp : p∈GB2.domain) {d : ℝ} (hd : 0<d) :
    (distanceResidual p d)^2≤(residualBound p)^2*d^(2*edgePower p-2) := by
  have h := pow_le_pow_left₀ (residual_nonneg hp d) (residual_bound hp hd) 2
  apply h.trans_eq
  rw [mul_pow,mul_pow,← Real.rpow_mul_natCast hd.le,inv_pow,← div_eq_mul_inv,
    ← Real.rpow_natCast d 2,mul_div_assoc,← Real.rpow_sub hd]
  norm_num
  rw [mul_comm (edgePower p) 2]
  simp

theorem rate_zero (p : V) (hp : p∈GB2.domain) : rate p 0=0 := by
  unfold rate Edge.scale
  simp only [Nat.cast_zero,mul_zero,Real.zero_rpow (inv_ne_zero (edge_law hp).exponent_pos.ne')]

theorem tailRow_memLp {p : V} (hp : p∈GB2.domain) (n : ℕ) :
    MemLp (tailRow p n) 2 (distanceLaw p) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3)
    hp.1 hp.2.1 hp.2.2.1
  by_cases hn : 0<n
  · have hr : 0<rate p n := Edge.scale_pos (edge_law hp) hn
    have hi : IntegrableOn (fun d : ℝ ↦ d^(2*edgePower p-2)) (Ioi (1/rate p n)) (distanceLaw p) :=
      SupportEdgeTruncation.power_above_integrable (div_pos one_pos hr) (by linarith [(edgePower_pos hp).2.1])
    have hdom : Integrable ((Ioi (1/rate p n)).indicator (fun d : ℝ ↦
        (residualBound p)^2/(rate p n)^2*d^(2*edgePower p-2))) (distanceLaw p) :=
      (integrable_indicator_iff measurableSet_Ioi).mpr (hi.const_mul _)
    apply (memLp_two_iff_integrable_sq (tailRow_measurable p n).aestronglyMeasurable).mpr
    apply hdom.mono' ((tailRow_measurable p n).pow_const 2).aestronglyMeasurable
    filter_upwards [] with d
    change ‖(tailRow p n d)^2‖≤_
    rw [Real.norm_of_nonneg (sq_nonneg _)]
    by_cases hd : 1/rate p n<d
    · have hd' := (div_pos one_pos hr).trans hd
      rw [tailRow,indicator_of_mem (show d∈Ioi (1/rate p n) from hd),indicator_of_mem (show d∈Ioi (1/rate p n) from hd),
        div_pow]
      have hh := div_le_div_of_nonneg_right (residual_sq_bound hp hd') (sq_nonneg (rate p n))
      exact hh.trans_eq (by ring)
    · rw [tailRow,indicator_of_notMem (show d∉Ioi (1/rate p n) from hd),
        indicator_of_notMem (show d∉Ioi (1/rate p n) from hd)]
      simp
  · have hn0 : n=0 := by omega
    subst n
    have he : tailRow p 0 = fun _ ↦ 0 := by funext d; simp [tailRow,rate_zero p hp]
    rw [he]
    exact memLp_const 0

theorem tailRow_second_small {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p)
    (ha2 : exponent p<2) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ d,(tailRow p n d)^2 ∂distanceLaw p)) atTop (𝓝 0) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3)
    hp.1 hp.2.1 hp.2.2.1
  let r := rate p
  let ν := distanceLaw p
  have hκ : 0<2*edgePower p := by linarith [(edgePower_pos hp).1]
  have hκ2 : 2*edgePower p≤2 := by linarith [(edgePower_pos hp).2.1]
  have h := (SupportEdgeTruncation.truncated_power_small (edge_law hp) (edge_density hp) ha ha2
    hκ hκ2 (M:=1) one_pos).const_mul ((residualBound p)^2)
  rw [mul_zero] at h
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
  · exact Eventually.of_forall fun n ↦ mul_nonneg (Nat.cast_nonneg _)
      (integral_nonneg fun _ ↦ sq_nonneg _)
  · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    have hr : 0<r n := Edge.scale_pos (edge_law hp) hn
    have hi : IntegrableOn (fun d : ℝ ↦ d^(2*edgePower p-2)) (Ioi (1/r n)) ν :=
      SupportEdgeTruncation.power_above_integrable (div_pos one_pos hr) hκ2
    have hdom : Integrable ((Ioi (1/r n)).indicator (fun d : ℝ ↦
        (residualBound p)^2/(r n)^2*d^(2*edgePower p-2))) ν :=
      (integrable_indicator_iff measurableSet_Ioi).mpr (hi.const_mul _)
    have hI : (∫ d,(tailRow p n d)^2 ∂ν)≤
        ∫ d,(Ioi (1/r n)).indicator (fun d ↦ (residualBound p)^2/(r n)^2*d^(2*edgePower p-2)) d ∂ν := by
      apply integral_mono_ae ((memLp_two_iff_integrable_sq
        (tailRow_measurable p n).aestronglyMeasurable).mp (tailRow_memLp hp n)) hdom
      filter_upwards [] with d
      by_cases hd : 1/r n<d
      · have hd' := (div_pos one_pos hr).trans hd
        rw [tailRow,indicator_of_mem (show d∈Ioi (1/rate p n) from hd),
          indicator_of_mem (show d∈Ioi (1/r n) from hd),div_pow]
        exact (div_le_div_of_nonneg_right (residual_sq_bound hp hd') (sq_nonneg (r n))).trans_eq (by ring)
      · rw [tailRow,indicator_of_notMem (show d∉Ioi (1/rate p n) from hd),
          indicator_of_notMem (show d∉Ioi (1/r n) from hd)]
        simp
    rw [integral_indicator measurableSet_Ioi,integral_const_mul] at hI
    apply (mul_le_mul_of_nonneg_left hI (Nat.cast_nonneg n)).trans_eq
    change (n:ℝ)*((residualBound p)^2/(r n)^2*(∫ d in Ioi (1/r n),d^(2*edgePower p-2) ∂ν)) =
      (residualBound p)^2*((n:ℝ)/(r n)^2*(∫ d in Ioi (1/r n),d^(2*edgePower p-2) ∂ν))
    ring

theorem row_partition {p : V} (hp : p∈GB2.domain) (n : ℕ) :
    (fun d ↦ nearRow p n d+tailRow p n d)=ᵐ[distanceLaw p] fun d ↦ distanceResidual p d/rate p n := by
  filter_upwards [(edge_law hp).distance_pos] with d hd
  unfold nearRow tailRow
  by_cases h : d≤1/rate p n
  · rw [indicator_of_mem (show d∈Ioc 0 (1/rate p n) from ⟨hd,h⟩),
      indicator_of_notMem (show d∉Ioi (1/rate p n) from not_lt.mpr h)]
    simp
  · rw [indicator_of_notMem (show d∉Ioc 0 (1/rate p n) from fun hx ↦ h hx.2),
      indicator_of_mem (show d∈Ioi (1/rate p n) from lt_of_not_ge h)]
    simp

theorem centered_residual_small {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (ha2 : exponent p<2)
    (sample : IIDSample P (distanceLaw p)) :
    TendstoInMeasure P (fun n w ↦ (∑ i ∈ Finset.range n,(distanceResidual p (sample.obs i w)-
      ∫ x,distanceResidual p x ∂distanceLaw p))/rate p n) atTop (fun _ ↦ 0) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3)
    hp.1 hp.2.1 hp.2.2.1
  let ν := distanceLaw p
  let C := ∫ x,distanceResidual p x ∂ν
  let T (n : ℕ) (x : ℝ) := tailRow p n x-C/rate p n
  have hmean (n : ℕ) : (∫ x,T n x ∂ν)=-(∫ x,nearRow p n x ∂ν) := by
    have h := integral_congr_ae (row_partition hp n)
    rw [integral_add (nearRow_integrable hp ha n) (tailRow_integrable hp ha n),integral_div] at h
    unfold T
    rw [integral_sub (tailRow_integrable hp ha n) (integrable_const _),integral_const,
      probReal_univ,one_smul]
    linarith
  have hmeanlim : Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ x,T n x ∂ν)) atTop (𝓝 0) := by
    simpa only [hmean,mul_neg,neg_zero] using (nearRow_mean_small hp ha).neg
  have hmem (n : ℕ) : MemLp (T n) 2 ν := (tailRow_memLp hp n).sub (memLp_const _)
  have hvar : Tendsto (fun (n:ℕ) ↦ (n:ℝ)*Var[T n;ν]) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds (tailRow_second_small hp ha ha2)
    · exact fun n ↦ mul_nonneg (Nat.cast_nonneg _) (variance_nonneg _ _)
    · intro n
      unfold T
      change (n:ℝ)*Var[fun x ↦ tailRow p n x-C/rate p n;distanceLaw p] ≤ _
      rw [variance_sub_const (tailRow_memLp hp n).aestronglyMeasurable,variance_eq_sub (tailRow_memLp hp n)]
      exact mul_le_mul_of_nonneg_left (sub_le_self _ (sq_nonneg _)) (Nat.cast_nonneg _)
  have hT := iid_sum_tendstoInMeasure_of_moments sample
    (fun n ↦ (tailRow_measurable p n).sub_const _) hmem hmeanlim hvar
  have hnear := SupportEdgeTruncation.nonnegativeRows_negligible sample
    (nearRow_measurable p) (nearRow_integrable hp ha) (fun n ↦ ae_of_all _ fun x ↦
      div_nonneg (indicator_nonneg (fun _ _ ↦ residual_nonneg hp _) x)
        (Real.rpow_nonneg (mul_nonneg (edge_law hp).coefficient_pos.le (Nat.cast_nonneg _)) _))
    (nearRow_mean_small hp ha)
  rw [tendstoInMeasure_iff_measureReal_norm] at hT hnear ⊢
  intro ε hε
  have hT' := hT (ε/2) (by positivity)
  have hN' := hnear (ε/2) (by positivity)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds (by simpa only [add_zero] using hT'.add hN')
    (fun _ ↦ measureReal_nonneg)
  intro n
  let E := {w | ε/2≤‖(∑ i ∈ Finset.range n,T n (sample.obs i w))-0‖}
  let F := {w | ε/2≤‖(∑ i ∈ Finset.range n,nearRow p n (sample.obs i w))-0‖}
  have hpart : ∀ᵐ w ∂P,∀ i,nearRow p n (sample.obs i w)+tailRow p n (sample.obs i w)=
      distanceResidual p (sample.obs i w)/rate p n := by
    rw [ae_all_iff]
    intro i
    have hme : Measurable (fun d : ℝ ↦ nearRow p n d+tailRow p n d=distanceResidual p d/rate p n) := by
      have h1 := nearRow_measurable p n
      have h2 := tailRow_measurable p n
      have h3 : Measurable (distanceResidual p) := (residual_continuous p).measurable.comp measurable_log
      fun_prop
    exact ((sample.law i).ae_iff hme).mpr (row_partition hp n)
  have hsub : {w | ε≤‖(∑ i ∈ Finset.range n,(distanceResidual p (sample.obs i w)-C))/rate p n-0‖}
      ≤ᵐ[P] E∪F := by
    filter_upwards [hpart] with w hw
    intro h
    by_contra hb
    have hE : ‖∑ i ∈ Finset.range n,T n (sample.obs i w)‖<ε/2 := lt_of_not_ge fun h ↦
      hb (Or.inl (by change ε/2≤‖(∑ i ∈ Finset.range n,T n (sample.obs i w))-0‖; simpa using h))
    have hF : ‖∑ i ∈ Finset.range n,nearRow p n (sample.obs i w)‖<ε/2 := lt_of_not_ge fun h ↦
      hb (Or.inr (by change ε/2≤‖(∑ i ∈ Finset.range n,nearRow p n (sample.obs i w))-0‖; simpa using h))
    have he : (∑ i ∈ Finset.range n,(distanceResidual p (sample.obs i w)-C))/rate p n =
        (∑ i ∈ Finset.range n,T n (sample.obs i w))+
          (∑ i ∈ Finset.range n,nearRow p n (sample.obs i w)) := by
      rw [Finset.sum_div,← Finset.sum_add_distrib]
      apply Finset.sum_congr rfl
      intro i hi
      unfold T
      rw [sub_div,← hw i]
      ring
    change ε≤‖(∑ i ∈ Finset.range n,(distanceResidual p (sample.obs i w)-C))/rate p n-0‖ at h
    rw [sub_zero,he] at h
    linarith [norm_add_le (∑ i ∈ Finset.range n,T n (sample.obs i w))
      (∑ i ∈ Finset.range n,nearRow p n (sample.obs i w))]
  exact (ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae hsub)).trans
    (measureReal_union_le _ _)

theorem shifted_residual_probability_all {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p)
    (ha2 : exponent p<2) (sample : IIDSample P (distanceLaw p)) (v ε : ℝ) (hε : 0<ε) :
    Tendsto (fun n : ℕ ↦ P.real {w | Edge.feasible (rate p n) n (fun i ↦ sample.obs i w) v ∧
      ε≤|(∑ i ∈ Finset.range n,
        (distanceResidual p (sample.obs i w+v/rate p n)-distanceResidual p (sample.obs i w)))/rate p n|})
      atTop (𝓝 0) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3)
    hp.1 hp.2.1 hp.2.2.1
  let r := rate p
  have he := edge_law hp
  rw [tendsto_order]
  refine ⟨fun l hl ↦ Eventually.of_forall fun _ ↦ hl.trans_le measureReal_nonneg,?_⟩
  intro η hη
  obtain ⟨δ,hδ,hnear⟩ := near_contact_limit_small he sample v (η/3) (by positivity)
  obtain ⟨m,hm,hmin⟩ := near_contact_limit_small he sample 0 (η/3) (by positivity)
  let B := 1+|v|/δ
  have hB : 1≤B := by dsimp [B]; linarith [div_nonneg (abs_nonneg v) hδ.le]
  let C : ℝ := derivativeBound p*B^(2-edgePower p)*|v|
  have hC : 0≤C := mul_nonneg (mul_nonneg (derivativeBound_pos hp).le
    (Real.rpow_nonneg (by linarith) _)) (abs_nonneg _)
  let G (n : ℕ) (d : ℝ) := C/(r n)^2*(Ioi (m/r n)).indicator (fun d ↦ d^(edgePower p-2)) d
  have hGm (n : ℕ) : Measurable (G n) := ((
    show Measurable (fun d : ℝ ↦ d^(edgePower p-2)) by fun_prop).indicator measurableSet_Ioi).const_mul _
  have hGi (n : ℕ) : Integrable (G n) (distanceLaw p) := by
    by_cases hn : 0<n
    · have hr : 0<r n := Edge.scale_pos he hn
      have h := SupportEdgeTruncation.power_above_integrable (ν:=distanceLaw p)
        (div_pos hm hr) (show edgePower p≤2 by linarith [(edgePower_pos hp).2.1])
      exact ((integrable_indicator_iff measurableSet_Ioi).mpr h).const_mul _
    · have hn0 : n=0 := by omega
      subst n
      have h : G 0=fun _ ↦ 0 := by funext d; simp [G,r,rate_zero p hp]
      rw [h]
      exact integrable_const 0
  have hGn (n : ℕ) : ∀ᵐ d ∂distanceLaw p,0≤G n d := by
    filter_upwards [he.distance_pos] with d hd
    unfold G
    by_cases hmem : d∈Ioi (m/r n)
    · rw [indicator_of_mem hmem]
      exact mul_nonneg (div_nonneg hC (sq_nonneg _)) (Real.rpow_nonneg hd.le _)
    · simp [indicator_of_notMem hmem]
  have hGmean : Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ d,G n d ∂distanceLaw p)) atTop (𝓝 0) := by
    have h := (SupportEdgeTruncation.truncated_power_small he (edge_density hp) ha ha2
      (edgePower_pos hp).1 (by linarith [(edgePower_pos hp).2.1]) hm).const_mul C
    rw [mul_zero] at h
    apply h.congr
    intro n
    unfold G
    rw [integral_const_mul,integral_indicator measurableSet_Ioi]
    change C*((n:ℝ)/(r n)^2*(∫ d in Ioi (m/r n),d^(edgePower p-2) ∂distanceLaw p))=_
    ring
  let A (n : ℕ) (w : Ω) := ∑ i ∈ Finset.range n,G n (sample.obs i w)
  have hA : TendstoInMeasure P A atTop (fun _ ↦ 0) :=
    SupportEdgeTruncation.nonnegativeRows_negligible sample hGm hGi hGn hGmean
  have hE := (tendstoInMeasure_iff_measureReal_norm.mp hA ε hε).eventually
    (Iio_mem_nhds (show 0<η/3 by positivity))
  have hpos : ∀ᵐ w ∂P,∀ i,0<sample.obs i w := ae_all_iff.mpr fun i ↦
    ((sample.law i).ae_iff (by fun_prop : Measurable (fun d : ℝ ↦ 0<d))).mpr he.distance_pos
  filter_upwards [hnear,hmin,hE,eventually_gt_atTop (0:ℕ)] with n hnear' hmin' hE' hn
  have hr : 0<r n := Edge.scale_pos he hn
  let E := {w | ε≤‖A n w-0‖}
  let F := {w | ∃ i : Fin n,0<r n*sample.obs i w+v ∧ r n*sample.obs i w+v≤δ}
  let H := {w | ∃ i : Fin n,0<r n*sample.obs i w+0 ∧ r n*sample.obs i w+0≤m}
  have hsub : {w | Edge.feasible (r n) n (fun i ↦ sample.obs i w) v ∧
        ε≤|(∑ i ∈ Finset.range n,(distanceResidual p (sample.obs i w+v/r n)-
          distanceResidual p (sample.obs i w)))/r n|}≤ᵐ[P] (E∪F)∪H := by
    filter_upwards [hpos] with w hw
    rintro ⟨hfeas,herr⟩
    by_contra hb
    have hgap (i : ℕ) (hi : i∈Finset.range n) : δ<r n*sample.obs i w+v :=
      lt_of_not_ge fun h ↦ hb (Or.inl (Or.inr ⟨⟨i,Finset.mem_range.mp hi⟩,
        hfeas i (Finset.mem_range.mp hi),h⟩))
    have htruth (i : ℕ) (hi : i∈Finset.range n) : m/r n<sample.obs i w := by
      apply (div_lt_iff₀ hr).mpr
      by_contra! hh
      exact hb (Or.inr ⟨⟨i,Finset.mem_range.mp hi⟩,by linarith [mul_pos hr (hw i)],by linarith⟩)
    have hratio (i : ℕ) (hi : i∈Finset.range n) : sample.obs i w/B≤sample.obs i w+v/r n := by
      have h' : δ/r n<sample.obs i w+v/r n := by
        apply (div_lt_iff₀ hr).mpr
        have hh := hgap i hi
        rwa [show (sample.obs i w+v/r n)*r n=r n*sample.obs i w+v by field_simp [hr.ne']]
      have hB' : 0<B := by linarith
      apply (div_le_iff₀ hB').mpr
      unfold B
      have hmul := mul_le_mul_of_nonneg_left h'.le (div_nonneg (abs_nonneg v) hδ.le)
      have heq : |v|/δ*(δ/r n)=|v|/r n := by field_simp [hδ.ne']
      rw [heq] at hmul
      have hh : -v/r n≤|v|/r n := div_le_div_of_nonneg_right (by linarith [neg_abs_le v]) hr.le
      rw [mul_add,mul_one,mul_comm (sample.obs i w+v/r n)]
      rw [neg_div] at hh
      linarith
    have hbound : |(∑ i ∈ Finset.range n,(distanceResidual p (sample.obs i w+v/r n)-
        distanceResidual p (sample.obs i w)))/r n|≤A n w := by
      rw [abs_div,abs_of_pos hr]
      apply (div_le_div_of_nonneg_right (Finset.abs_sum_le_sum_abs (s:=Finset.range n)
        (fun i ↦ distanceResidual p (sample.obs i w+v/r n)-distanceResidual p (sample.obs i w))) hr.le).trans
      rw [Finset.sum_div]
      unfold A
      apply Finset.sum_le_sum
      intro i hi
      apply (div_le_div_of_nonneg_right (residual_shift_ratio hp (hw i) hB (hratio i hi)) hr.le).trans_eq
      unfold G C
      rw [indicator_of_mem (show sample.obs i w∈Ioi (m/r n) from htruth i hi),abs_div,abs_of_pos hr]
      ring
    have hlt : ‖A n w‖<ε := lt_of_not_ge fun h ↦ hb (Or.inl (Or.inl (by
      change ε≤‖A n w-0‖; simpa only [sub_zero] using h)))
    have hlt' : A n w<ε := (le_abs_self _).trans_lt (by simpa only [Real.norm_eq_abs] using hlt)
    linarith
  have hE'' : P.real E<η/3 := hE'
  have hF' : P.real F<η/3 := hnear'
  have hH' : P.real H<η/3 := hmin'
  exact (ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae hsub)).trans_lt
    ((measureReal_union_le _ _).trans_lt (by
      linarith [measureReal_union_le (μ:=P) E F]))

theorem actualScore_error_all {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (ha2 : exponent p<2)
    (sample : IIDSample P (distanceLaw p)) (v ε : ℝ)
    (hε : 0<ε) :
    Tendsto (fun n : ℕ ↦ P.real {w | Edge.feasible (rate p n) n (fun i ↦ sample.obs i w) v ∧
      ε≤|localScore sample n v w-Edge.score (distanceLaw p) (exponent p) (rate p n) n
        (fun i ↦ sample.obs i w) v|}) atTop (𝓝 0) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3)
    hp.1 hp.2.1 hp.2.2.1
  let a := exponent p
  let r := rate p
  have he := edge_law hp
  let R (n : ℕ) (w : Ω) := (∑ i ∈ Finset.range n,(distanceResidual p (sample.obs i w)-
      ∫ x,distanceResidual p x ∂distanceLaw p))/r n
  let D (n : ℕ) (w : Ω) := (∑ i ∈ Finset.range n,
      (distanceResidual p (sample.obs i w+v/r n)-distanceResidual p (sample.obs i w)))/r n
  have hR : TendstoInMeasure P R atTop (fun _ ↦ 0) := centered_residual_small hp ha ha2 sample
  have hD := shifted_residual_probability_all hp ha ha2 sample v (ε/2) (by positivity)
  have hmean : ∫ d,distanceResidual p d ∂distanceLaw p =
      (a-1)*(∫ d,d⁻¹ ∂distanceLaw p) := residual_mean_all hp ha
  have hE := tendstoInMeasure_iff_measureReal_norm.mp hR (ε/2) (by positivity)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using hE.add hD)
  · exact Eventually.of_forall fun _ ↦ measureReal_nonneg
  · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    have hr : 0<r n := Edge.scale_pos he hn
    let E := {w | ε/2≤‖R n w-0‖}
    let F := {w | Edge.feasible (r n) n (fun i ↦ sample.obs i w) v ∧ ε/2≤|D n w|}
    have hsub : {w | Edge.feasible (r n) n (fun i ↦ sample.obs i w) v ∧
         ε≤|localScore sample n v w-Edge.score (distanceLaw p) a (r n) n (fun i ↦ sample.obs i w) v|}
           ⊆E∪F := by
      intro w hw
      by_contra hb
      rcases hw with ⟨hfeas,herr⟩
      have hgap (i : ℕ) (hi : i ∈ Finset.range n) : 0<sample.obs i w+v/r n := by
        have hh := div_pos (hfeas i (Finset.mem_range.mp hi)) hr
        rw [add_div,mul_div_cancel_left₀ _ hr.ne'] at hh
        exact hh
      have hsum : (∑ i ∈ Finset.range n,outwardScore p (sample.obs i w+v/r n)) =
          ∑ i ∈ Finset.range n, ((a-1)*(sample.obs i w+v/r n)⁻¹-
            distanceResidual p (sample.obs i w+v/r n)) := by
        apply Finset.sum_congr rfl
        intro i hi
        exact outwardScore_decompose p (hgap i hi)
      have heq (i : ℕ) : (sample.obs i w+v/r n)⁻¹=r n*(r n*sample.obs i w+v)⁻¹ := by
        rw [show sample.obs i w+v/r n=(r n*sample.obs i w+v)/r n by field_simp [hr.ne'],
          inv_div,div_eq_mul_inv]
      have herror : localScore sample n v w-Edge.score (distanceLaw p) a (r n) n (fun i ↦ sample.obs i w) v =
          -(R n w+D n w) := by
        unfold localScore
        change (∑ i ∈ Finset.range n,outwardScore p (sample.obs i w+v/r n))/r n-
          Edge.score (distanceLaw p) a (r n) n (fun i ↦ sample.obs i w) v=_
        rw [hsum,Finset.sum_sub_distrib]
        simp_rw [heq,← mul_assoc,← Finset.mul_sum]
        unfold Edge.score R D
        rw [Finset.sum_sub_distrib,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,hmean]
        field_simp [hr.ne']
        ring
      rw [herror,abs_neg] at herr
      have hr' : |R n w|<ε/2 := lt_of_not_ge fun h ↦ hb (Or.inl (by
        change ε/2≤‖R n w-0‖
        simpa only [sub_zero,Real.norm_eq_abs] using h))
      have hd' : |D n w|<ε/2 := lt_of_not_ge fun h ↦ hb (Or.inr ⟨hfeas,h⟩)
      linarith [abs_add_le (R n w) (D n w)]
    exact (measureReal_mono hsub).trans (measureReal_union_le E F)

theorem crossing_limit_all {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (ha2 : exponent p<2)
    (sample : IIDSample P (distanceLaw p)) (v : ℝ) :
    Tendsto (fun n : ℕ ↦ P.real {w | ¬ Edge.feasible (rate p n) n (fun i ↦ sample.obs i w) v ∨
      0<localScore sample n v w}) atTop
      (𝓝 ((Endpoint.poissonLaw (exponent p)).real (Endpoint.poissonThresholdCrossing (exponent p) v 0))) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3)
    hp.1 hp.2.1 hp.2.2.1
  let a := exponent p
  let Q := Endpoint.poissonLaw a
  let r := rate p
  let L := Q.real (Endpoint.poissonThresholdCrossing a v 0)
  let E (n : ℕ) (t : ℝ) := {w | ¬ Edge.feasible (r n) n (fun i ↦ sample.obs i w) v ∨
      t<Edge.score (distanceLaw p) a (r n) n (fun i ↦ sample.obs i w) v}
  let A (n : ℕ) := {w | ¬ Edge.feasible (r n) n (fun i ↦ sample.obs i w) v ∨ 0<localScore sample n v w}
  let B (n : ℕ) (ε : ℝ) := {w | Edge.feasible (r n) n (fun i ↦ sample.obs i w) v ∧
      ε≤|localScore sample n v w-Edge.score (distanceLaw p) a (r n) n (fun i ↦ sample.obs i w) v|}
  change Tendsto (fun n ↦ P.real (A n)) atTop (𝓝 L)
  rw [Metric.tendsto_nhds]
  intro η hη
  let δ := η/4
  have hδ : 0<δ := by dsimp [δ]; positivity
  let e (k : ℕ) : ℝ := 1/((k+1:ℕ):ℝ)
  have hie : Tendsto (fun k : ℕ ↦ ((k+1:ℕ):ℝ)) atTop atTop :=
    tendsto_natCast_atTop_atTop.comp (tendsto_add_atTop_nat 1)
  have hE : Tendsto e atTop (𝓝 0) := by
    have h := hie.inv_tendsto_atTop
    change Tendsto (fun k : ℕ ↦ (((k+1:ℕ):ℝ))⁻¹) atTop (𝓝 0) at h
    simpa [e,one_div] using h
  have hp' := Endpoint.poissonThresholdCrossing_zero_continuous ha ha2 v hE
  have hm' := Endpoint.poissonThresholdCrossing_zero_continuous ha ha2 v
    (show Tendsto (fun k ↦ -e k) atTop (𝓝 0) from by simpa using hE.neg)
  obtain ⟨k,hk₁,hk₂⟩ := ((hp'.eventually (Ioi_mem_nhds (show L-δ<L by linarith))).and
    (hm'.eventually (Iio_mem_nhds (show L<L+δ by linarith)))).exists
  let ε := e k
  have hε : 0<ε := by dsimp [ε,e];positivity
  have hl : L-δ<Q.real (Endpoint.poissonThresholdCrossing a v ε) := hk₁
  have hu : Q.real (Endpoint.poissonThresholdCrossing a v (-ε))<L+δ := hk₂
  have hL := Edge.fractional_crossing (edge_law hp) (edge_density hp) ha ha2 sample v ε
  have hU := Edge.fractional_crossing (edge_law hp) (edge_density hp) ha ha2 sample v (-ε)
  have hB := actualScore_error_all hp ha ha2 sample v ε hε
  filter_upwards [
    hL.eventually (Ioi_mem_nhds (show L-2*δ<Q.real (Endpoint.poissonThresholdCrossing a v ε) by linarith)),
    hU.eventually (Iio_mem_nhds (show Q.real (Endpoint.poissonThresholdCrossing a v (-ε))<L+2*δ by linarith)),
    hB.eventually (Iio_mem_nhds hδ)] with n hlo hhi hb
  have hsub₁ : E n ε⊆A n∪B n ε := by
    intro w hw
    rcases hw with h | h
    · exact Or.inl (Or.inl h)
    · by_cases hfeas : Edge.feasible (r n) n (fun i ↦ sample.obs i w) v
      · by_cases herr : ε≤|localScore sample n v w-
          Edge.score (distanceLaw p) a (r n) n (fun i ↦ sample.obs i w) v|
        · exact Or.inr ⟨hfeas,herr⟩
        · exact Or.inl (Or.inr (by linarith [(abs_lt.mp (lt_of_not_ge herr)).1]))
      · exact Or.inl (Or.inl hfeas)
  have hsub₂ : A n⊆E n (-ε)∪B n ε := by
    intro w hw
    rcases hw with h | h
    · exact Or.inl (Or.inl h)
    · by_cases hfeas : Edge.feasible (r n) n (fun i ↦ sample.obs i w) v
      · by_cases herr : ε≤|localScore sample n v w-
          Edge.score (distanceLaw p) a (r n) n (fun i ↦ sample.obs i w) v|
        · exact Or.inr ⟨hfeas,herr⟩
        · exact Or.inl (Or.inr (by linarith [(abs_lt.mp (lt_of_not_ge herr)).2]))
      · exact Or.inl (Or.inl hfeas)
  have hlo' : L-2*δ<P.real (E n ε) := hlo
  have hhi' : P.real (E n (-ε))<L+2*δ := hhi
  have hb' : P.real (B n ε)<δ := hb
  have h1 := (measureReal_mono (μ:=P) hsub₁).trans (measureReal_union_le _ _)
  have h2 := (measureReal_mono (μ:=P) hsub₂).trans (measureReal_union_le _ _)
  rw [Real.dist_eq,abs_lt]
  constructor <;> dsimp [δ] at * <;> linarith

end Asymptotics.ParetoClanFractionalResidual
