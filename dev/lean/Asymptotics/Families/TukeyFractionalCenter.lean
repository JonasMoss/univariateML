module
public import Asymptotics.Families.SupportEdgeTruncation
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.TukeyFractionalCenter
open Edge SupportEdgeTruncation

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {ν : Measure ℝ} [IsProbabilityMeasure ν] {c α : ℝ}

/-- A signed, weaker-than-inverse edge pole is negligible after centering
at the fractional inverse-distance score rate. No square-integrability
of the untruncated residual is required. -/
theorem centered_weaker_pole_bounded (he : EdgeLaw ν c α) {p : ℝ → ℝ} (hd : EdgeDensity ν c α p)
    (ha : 1 < α) (ha2 : α < 2) {κ C : ℝ} (hk : 0 < κ) (hk1 : κ ≤ 1) (hC : 0 ≤ C)
    {R : ℝ} (hR : 0 < R) (hsupp : ∀ᵐ d ∂ν, d ∈ Ioc (0 : ℝ) R)
    {f : ℝ → ℝ} (hf : Measurable f)
    (hb : ∀ᵐ d ∂ν, |f d| ≤ C * d ^ (κ - 1)) (s : IIDSample P ν) :
    TendstoInMeasure P (fun n ω ↦ (∑ i∈Finset.range n,(f (s.obs i ω)-∫ d,f d ∂ν))/scale c α n)
      atTop (fun _ ↦ 0) := by
  let r := scale c α
  have hi : Integrable (fun d : ℝ ↦ d⁻¹) ν := by
    simpa only [pow_one] using Edge.inverse_moment_integrable he hd 1 (by simpa using ha)
  have hpow (d : ℝ) (h : 0<d) : d^(κ-1)=d^κ*d⁻¹ := by
    rw [rpow_sub h,rpow_one,div_eq_mul_inv]
  have hfi : Integrable f ν := by
    apply (hi.const_mul (C * R^κ)).mono hf.aestronglyMeasurable
    filter_upwards [hb,hsupp] with d h hD
    rw [Real.norm_eq_abs,Real.norm_of_nonneg
      (mul_nonneg (mul_nonneg hC (rpow_nonneg hR.le _)) (inv_nonneg.mpr hD.1.le))]
    apply h.trans
    rw [hpow d hD.1,←mul_assoc]
    apply mul_le_mul_of_nonneg_right _ (inv_nonneg.mpr hD.1.le)
    exact mul_le_mul_of_nonneg_left (rpow_le_rpow hD.1.le hD.2 hk.le) hC
  let N (n : ℕ) := (Ioc 0 (1/r n)).indicator f
  let T (n : ℕ) := (Ioi (1/r n)).indicator f
  have hNm (n : ℕ) : Measurable (N n) := hf.indicator measurableSet_Ioc
  have hTm (n : ℕ) : Measurable (T n) := hf.indicator measurableSet_Ioi
  have hNi (n : ℕ) : Integrable (N n) ν := hfi.indicator measurableSet_Ioc
  have hTi (n : ℕ) : Integrable (T n) ν := hfi.indicator measurableSet_Ioi
  have hr0 : r 0=0 := by unfold r scale; simp [Real.zero_rpow (inv_ne_zero he.exponent_pos.ne')]
  have hpart (n : ℕ) : (fun d ↦ N n d+T n d)=ᵐ[ν] f := by
    filter_upwards [he.distance_pos] with d h
    by_cases h' : d≤1/r n
    · simp only [N,T,indicator_of_mem (show d∈Ioc 0 (1/r n) from ⟨h,h'⟩),
        indicator_of_notMem (show d∉Ioi (1/r n) from not_lt.mpr h'),add_zero]
    · simp only [N,T,indicator_of_mem (show d∈Ioi (1/r n) from lt_of_not_ge h'),
        indicator_of_notMem (show d∉Ioc 0 (1/r n) from fun h'' ↦ h' h''.2),zero_add]
  have hmean (n : ℕ) : (∫ d,N n d ∂ν)+(∫ d,T n d ∂ν)=∫ d,f d ∂ν := by
    rw [←integral_add (hNi n) (hTi n)]
    exact integral_congr_ae (hpart n)
  have hnearMean : Tendsto (fun n : ℕ ↦ (n:ℝ)/r n*(∫ d,|N n d| ∂ν)) atTop (𝓝 0) := by
    have hL := near_inverse_expectation_limit he hd ha (M:=1) one_pos
    have hR : Tendsto (fun n ↦ 1/r n) atTop (𝓝 0) := by
      have h := (Edge.scale_tendsto he).inv_tendsto_atTop
      change Tendsto (fun n : ℕ ↦ (r n)⁻¹) atTop (𝓝 0) at h
      simpa only [one_div] using h
    have hP := (hR.rpow_const_nhds_zero hk).const_mul C
    rw [mul_zero] at hP
    have HH := hP.mul hL
    rw [zero_mul] at HH
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds HH
    · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
      exact mul_nonneg (div_nonneg (Nat.cast_nonneg _) (scale_pos he hn).le)
        (integral_nonneg (fun _ ↦ abs_nonneg _))
    · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
      have hr := scale_pos he hn
      have hI : (∫ d,|N n d| ∂ν)≤C*(1/r n)^κ*(∫ d in Ioc 0 (1/r n),d⁻¹ ∂ν) := by
        rw [←integral_const_mul,←integral_indicator measurableSet_Ioc]
        apply integral_mono_ae (hNi n).abs ((hi.const_mul _).indicator measurableSet_Ioc)
        filter_upwards [hb] with d h
        by_cases hh : d∈Ioc 0 (1/r n)
        · rw [show N n d=f d from indicator_of_mem hh _,indicator_of_mem hh]
          apply h.trans
          rw [hpow d hh.1,←mul_assoc]
          exact mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left
            (rpow_le_rpow hh.1.le hh.2 hk.le) hC) (inv_nonneg.mpr hh.1.le)
        · simp only [N,indicator_of_notMem hh,abs_zero,le_refl]
      change (n:ℝ)/r n*(∫ d,|N n d| ∂ν)≤
        C*(1/r n)^κ*((n:ℝ)/r n*(∫ d in Ioc 0 (1/r n),d⁻¹ ∂ν))
      calc
        _ ≤ (n:ℝ)/r n*(C*(1/r n)^κ*(∫ d in Ioc 0 (1/r n),d⁻¹ ∂ν)) :=
          mul_le_mul_of_nonneg_left hI (div_nonneg (Nat.cast_nonneg _) hr.le)
        _ = _ := by ring
  let A (n : ℕ) (d : ℝ) := |N n d|/r n
  have hA := nonnegativeRows_negligible s (fun n ↦ show Measurable (A n) by unfold A; fun_prop)
    (fun n ↦ (hNi n).abs.div_const _) (fun n ↦ ae_of_all _ fun d ↦
      div_nonneg (abs_nonneg _)
        (rpow_nonneg (mul_nonneg he.coefficient_pos.le (Nat.cast_nonneg n)) _))
    (show Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ d,A n d ∂ν)) atTop (𝓝 0) by
      apply hnearMean.congr
      intro n
      unfold A
      rw [integral_div]
      ring)
  have hT2 (n : ℕ) (hn : 0<n) : MemLp (T n) 2 ν := by
    apply MemLp.of_bound (hTm n).aestronglyMeasurable (C*(1/r n)^(κ-1))
    filter_upwards [hb] with d h
    by_cases hh : d∈Ioi (1/r n)
    · rw [Real.norm_eq_abs,show T n d=f d from indicator_of_mem hh _]
      exact h.trans (mul_le_mul_of_nonneg_left (rpow_le_rpow_of_nonpos
        (div_pos one_pos (scale_pos he hn)) hh.le (by linarith)) hC)
    · simp only [T,indicator_of_notMem hh,norm_zero]
      exact mul_nonneg hC (rpow_nonneg (div_nonneg one_pos.le (scale_pos he hn).le) _)
  let B (n : ℕ) (d : ℝ) := T n d/r n
  have hB2 (n : ℕ) : MemLp (B n) 2 ν := by
    by_cases hn : 0<n
    · have h : B n=fun d ↦ (r n)⁻¹*T n d := by funext d; unfold B; ring
      rw [h]
      exact (hT2 n hn).const_mul _
    · have hn' : n=0 := by omega
      subst n
      have h : B 0=fun _ ↦ 0 := by funext d; simp [B,hr0]
      rw [h]
      exact memLp_const 0
  have hBmean : Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ d,(B n d)^2 ∂ν)) atTop (𝓝 0) := by
    have h := (truncated_power_small he hd ha ha2 (κ:=2*κ) (by positivity)
      (by linarith) (M:=1) one_pos).const_mul (C^2)
    rw [mul_zero] at h
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
    · exact Eventually.of_forall fun n ↦
      mul_nonneg (Nat.cast_nonneg _) (integral_nonneg fun _ ↦ sq_nonneg _)
    · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
      have hr := scale_pos he hn
      have hI : (∫ d,(T n d)^2 ∂ν)≤C^2*(∫ d in Ioi (1/r n),d^(2*κ-2) ∂ν) := by
        rw [←integral_const_mul,←integral_indicator measurableSet_Ioi]
        apply integral_mono_ae ((hT2 n hn).integrable_sq)
          ((integrable_indicator_iff measurableSet_Ioi).mpr
            ((power_above_integrable (ν:=ν) (div_pos one_pos hr)
              (κ:=2*κ) (by linarith)).const_mul _))
        filter_upwards [hb] with d h
        by_cases hh : d∈Ioi (1/r n)
        · rw [show T n d=f d from indicator_of_mem hh _,indicator_of_mem hh]
          have hp : 0<d := (div_pos one_pos hr).trans hh
          have hsq := pow_le_pow_left₀ (abs_nonneg _) h 2
          rw [sq_abs,mul_pow,←Real.rpow_natCast (d^(κ-1)),←rpow_mul hp.le,
            show (κ-1)*(↑(2:ℕ):ℝ)=2*κ-2 by push_cast; ring] at hsq
          exact hsq
        · change (T n d)^2 ≤ (Ioi (1/r n)).indicator _ d
          simp only [T,indicator_of_notMem hh,zero_pow (by norm_num : (2:ℕ)≠0),le_refl]
      unfold B
      simp_rw [div_pow]
      rw [integral_div]
      calc
        _ ≤ (n:ℝ)*(C^2*(∫ d in Ioi (1/r n),d^(2*κ-2) ∂ν)/(r n)^2) :=
          mul_le_mul_of_nonneg_left (div_le_div_of_nonneg_right hI (sq_nonneg _))
            (Nat.cast_nonneg _)
        _ = _ := by ring
  let Bc (n : ℕ) (d : ℝ) := B n d-∫ x,B n x ∂ν
  have hBc2 (n : ℕ) : MemLp (Bc n) 2 ν := (hB2 n).sub (memLp_const _)
  have hBcmean : Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ d,Bc n d ∂ν)) atTop (𝓝 0) := by
    have hh (n : ℕ) : (∫ d,Bc n d ∂ν)=0 := by
      unfold Bc
      rw [integral_sub ((hB2 n).integrable (by norm_num)) (integrable_const _),
        integral_const,probReal_univ,one_smul,sub_self]
    simp [hh]
  have hBcvar : Tendsto (fun n : ℕ ↦ (n:ℝ)*Var[Bc n;ν]) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hBmean
    · exact fun n ↦ mul_nonneg (Nat.cast_nonneg _) (variance_nonneg _ _)
    · intro n
      change (n:ℝ)*Var[fun d ↦ B n d-∫ x,B n x ∂ν;ν] ≤ _
      rw [variance_sub_const (hB2 n).aestronglyMeasurable,variance_eq_sub (hB2 n)]
      exact mul_le_mul_of_nonneg_left (sub_le_self _ (sq_nonneg _)) (Nat.cast_nonneg _)
  have hB := iid_sum_tendstoInMeasure_of_moments s
    (fun n ↦ ((hTm n).div_const _).sub_const _) hBc2 hBcmean hBcvar
  -- Near observations and their deterministic centering are negligible.
  have hNsum : TendstoInMeasure P (fun n ω ↦ ∑ i∈Finset.range n,N n (s.obs i ω)/r n)
    atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_measureReal_norm] at hA ⊢
    intro ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds (hA ε hε)
      (fun _ ↦ measureReal_nonneg)
    intro n
    apply measureReal_mono <;> try exact measure_ne_top _ _
    intro ω hω
    change ε≤‖(∑ i∈Finset.range n,N n (s.obs i ω)/r n)-0‖ at hω
    change ε≤‖(∑ i∈Finset.range n,A n (s.obs i ω))-0‖
    have hr : 0≤r n := rpow_nonneg (mul_nonneg he.coefficient_pos.le (Nat.cast_nonneg _)) _
    simp only [sub_zero,Real.norm_eq_abs] at hω ⊢
    apply hω.trans
    apply (Finset.abs_sum_le_sum_abs _ _).trans
    simp_rw [abs_div,abs_of_nonneg hr,←show ∀ d,A n d=|N n d|/r n from fun _ ↦ rfl]
    exact le_abs_self _
  have hNdet : Tendsto (fun n : ℕ ↦ (n:ℝ)/r n*(∫ d,N n d ∂ν)) atTop (𝓝 0) := by
    have hneg := hnearMean.neg
    rw [neg_zero] at hneg
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le hneg hnearMean
    · intro n
      have h := abs_integral_le_integral_abs (f:=N n) (μ:=ν)
      have hr : 0≤(n:ℝ)/r n := div_nonneg (Nat.cast_nonneg _)
        (rpow_nonneg (mul_nonneg he.coefficient_pos.le (Nat.cast_nonneg _)) _)
      linarith only [mul_le_mul_of_nonneg_left (neg_le_of_abs_le h) hr]
    · intro n
      exact mul_le_mul_of_nonneg_left
        ((le_abs_self _).trans (abs_integral_le_integral_abs (f:=N n) (μ:=ν)))
        (div_nonneg (Nat.cast_nonneg _)
          (rpow_nonneg (mul_nonneg he.coefficient_pos.le (Nat.cast_nonneg _)) _))
  rw [tendstoInMeasure_iff_measureReal_norm] at hNsum hB ⊢
  intro ε hε
  have hsum := (hNsum (ε/3) (by positivity)).add (hB (ε/3) (by positivity))
  simp only [add_zero] at hsum
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hsum
  · exact Eventually.of_forall fun _ ↦ measureReal_nonneg
  · filter_upwards [hNdet.abs.eventually (Iio_mem_nhds
    (show |(0:ℝ)|<ε/3 by rw [abs_zero]; positivity))] with n hn
    let E := {ω | ε/3≤‖(∑ i∈Finset.range n,N n (s.obs i ω)/r n)-0‖}
    let F := {ω | ε/3≤‖(∑ i∈Finset.range n,Bc n (s.obs i ω))-0‖}
    have HP : ∀ᵐ ω ∂P,∀ i,N n (s.obs i ω)+T n (s.obs i ω)=f (s.obs i ω) := ae_all_iff.mpr fun i ↦
      ((s.law i).ae_iff (by fun_prop : Measurable (fun d ↦ N n d+T n d=f d))).mpr (hpart n)
    have hsub : {ω | ε≤‖(∑ i∈Finset.range n,(f (s.obs i ω)-∫ d,f d ∂ν))/r n-0‖} ≤ᵐ[P] E∪F := by
      filter_upwards [HP] with ω hw
      intro hω
      by_contra hbad
      have hE : |∑ i∈Finset.range n,N n (s.obs i ω)/r n|<ε/3 := by
        by_contra! h
        exact hbad (Or.inl (by
          change ε/3≤‖(∑ i∈Finset.range n,N n (s.obs i ω)/r n)-0‖
          simpa using h))
      have hF : |∑ i∈Finset.range n,Bc n (s.obs i ω)|<ε/3 := by
        by_contra! h
        exact hbad (Or.inr (by change ε/3≤‖(∑ i∈Finset.range n,Bc n (s.obs i ω))-0‖; simpa using h))
      have he : (∑ i∈Finset.range n,(f (s.obs i ω)-∫ d,f d ∂ν))/r n=
          (∑ i∈Finset.range n,N n (s.obs i ω)/r n)-(n:ℝ)/r n*(∫ d,N n d ∂ν)+
          (∑ i∈Finset.range n,Bc n (s.obs i ω)) := by
        unfold Bc B
        rw [integral_div,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,
          ←Finset.sum_div,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
        rw [←hmean n]
        have HH : (∑ i∈Finset.range n,f (s.obs i ω))=(∑ i∈Finset.range n,N n (s.obs i ω))+
            (∑ i∈Finset.range n,T n (s.obs i ω)) := by
          rw [←Finset.sum_add_distrib]
          exact Finset.sum_congr rfl fun i _ ↦ (hw i).symm
        rw [HH,←Finset.sum_div]
        ring
      change ε≤‖(∑ i∈Finset.range n,(f (s.obs i ω)-∫ d,f d ∂ν))/r n-0‖ at hω
      rw [he,sub_zero,Real.norm_eq_abs] at hω
      have hdet : |(n:ℝ)/r n*(∫ d,N n d ∂ν)|<ε/3 := by simpa only [abs_zero] using hn
      have htri := (abs_add_le (∑ i∈Finset.range n,N n (s.obs i ω)/r n-(n:ℝ)/r n*(∫ d,N n d ∂ν))
        (∑ i∈Finset.range n,Bc n (s.obs i ω))).trans
        (add_le_add_left (abs_sub _ _) _)
      linarith
    exact (ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae hsub)).trans
      (measureReal_union_le _ _)

/-- Unit support specialization for the folded radius sample. -/
theorem centered_weaker_pole (he : EdgeLaw ν c α) {p : ℝ → ℝ} (hd : EdgeDensity ν c α p)
    (ha : 1 < α) (ha2 : α < 2) {κ C : ℝ} (hk : 0 < κ) (hk1 : κ ≤ 1) (hC : 0 ≤ C)
    (hsupp : ∀ᵐ d ∂ν, d ∈ Ioc (0 : ℝ) 1)
    {f : ℝ → ℝ} (hf : Measurable f)
    (hb : ∀ᵐ d ∂ν, |f d| ≤ C * d ^ (κ - 1)) (s : IIDSample P ν) :
    TendstoInMeasure P (fun n ω ↦ (∑ i∈Finset.range n,(f (s.obs i ω)-∫ d,f d ∂ν))/scale c α n)
      atTop (fun _ ↦ 0) :=
  centered_weaker_pole_bounded he hd ha ha2 hk hk1 hC one_pos hsupp hf hb s

end Asymptotics.TukeyFractionalCenter
end
