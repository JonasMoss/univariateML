module

public import Asymptotics.Families.SupportEdgeCommon
public import Asymptotics.Families.NSBetaEdge
public import Asymptotics.Convex.Expansion
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal NNReal

namespace Asymptotics.SupportEdgeTruncation
open Edge Endpoint

variable {ν : Measure ℝ} [IsProbabilityMeasure ν] {c α : ℝ}

theorem inverse_tail_bound_positive (h : EdgeLaw ν c α) {p : ℝ → ℝ}
    (hp : EdgeDensity ν c α p) (h1 : 1 < α) (h2 : α < 2) :
    ∃ C > 0, ∀ M : ℝ, 0 < M →
      ∀ᶠ n : ℕ in atTop, (n:ℝ) * (∫ x in Ioi (M/scale c α n),
        (scale c α n*x)⁻¹^2 ∂ν) ≤ C*M^(α-2) := by
  obtain ⟨δ,hδ,hm,hbound⟩ := density_envelope h hp
  have hc := h.coefficient_pos
  have ha := h.exponent_pos
  have hconst : 0 ≤ 2*c*α := by positivity
  have hpmeas := hp.measurable
  have hfar : (∫ x in Ioi δ, (x⁻¹)^2 ∂ν) ≤ (δ⁻¹)^2 := by
    calc
      _ ≤ ∫ _ in Ioi δ, (δ⁻¹)^2 ∂ν := by
        apply integral_mono_ae (inverse_above_integrable δ hδ 2) (integrable_const _)
        filter_upwards [ae_restrict_mem (μ:=ν) measurableSet_Ioi] with x hx
        exact pow_le_pow_left₀ (inv_nonneg.mpr (hδ.trans hx).le)
          ((inv_le_inv₀ (hδ.trans hx) hδ).2 hx.le) _
      _ ≤ _ := by
        rw [integral_const, smul_eq_mul, measureReal_def, Measure.restrict_apply_univ]
        exact mul_le_of_le_one_left (sq_nonneg _) (by
          rw [← measureReal_def]
          exact measureReal_le_one)
  have hnear (a : ℝ) (ha0 : 0 < a) (haδ : a ≤ δ) :
      (∫ x in Ioc a δ, (x⁻¹)^2 ∂ν) ≤
        2*c*α*(a^(α-2)/(2-α)) := by
    rw [density_inverse_identity hpmeas hp.nonnegative ha0.le hm]
    have hi : IntegrableOn (fun x : ℝ ↦ x^(α-3)) (Ioc a δ) :=
      (intervalIntegral.intervalIntegrable_rpow (a:=a) (b:=δ) (r:=α-3)
        (Or.inr (by rw [uIcc_of_le haδ]; exact fun hz ↦ ha0.not_ge hz.1))).1
    have hb : (fun x : ℝ ↦ p x*(x⁻¹)^2) ≤ᵐ[volume.restrict (Ioc a δ)]
        fun x ↦ 2*c*α*x^(α-3) := by
      filter_upwards [ae_restrict_mem (μ:=volume) measurableSet_Ioc] with x hx
      have hx0 := ha0.trans hx.1
      have he := inverse_power_mul hx0 α 2
      norm_num only [Nat.cast_ofNat] at he
      rw [show α-1-2 = α-3 by ring] at he
      rw [← he, ← mul_assoc]
      exact mul_le_mul_of_nonneg_right (hbound x ⟨hx0,hx.2⟩) (sq_nonneg _)
    have hbi : IntegrableOn (fun x : ℝ ↦ p x*(x⁻¹)^2) (Ioc a δ) := by
      apply (hi.const_mul (2*c*α)).mono (by fun_prop)
      filter_upwards [hb, ae_restrict_mem (μ:=volume) measurableSet_Ioc] with x hx hxmem
      rwa [Real.norm_of_nonneg (mul_nonneg (hp.nonnegative _) (sq_nonneg _)),
        Real.norm_of_nonneg (mul_nonneg hconst (Real.rpow_nonneg (ha0.trans hxmem.1).le _))]
    calc
      _ ≤ ∫ x in Ioc a δ, 2*c*α*x^(α-3) := integral_mono_ae hbi
        (hi.const_mul _) hb
      _ = 2*c*α*(∫ x in a..δ, x^(α-3)) := by
        rw [intervalIntegral.integral_of_le haδ, integral_const_mul]
      _ ≤ _ := mul_le_mul_of_nonneg_left (inverse_square_tail_bound h2 ha0 haδ) hconst
  let C := 2*α/(2-α)+1
  refine ⟨C,by dsimp [C]; positivity,?_⟩
  intro M hM
  have hMp : 0 < M := hM
  have hpow : Tendsto (fun n : ℕ ↦ (scale c α n)^(α-2)) atTop (𝓝 0) := by
    have hh := (tendsto_rpow_neg_atTop (show 0<2-α by linarith)).comp (scale_tendsto h)
    change Tendsto (fun n ↦ (scale c α n)^(-(2-α))) atTop (𝓝 0) at hh
    simpa only [neg_sub] using hh
  have hlim := hpow.mul_const ((δ⁻¹)^2/c)
  rw [zero_mul] at hlim
  filter_upwards [eventually_gt_atTop (0:ℕ),
    (scale_tendsto h).eventually (eventually_ge_atTop (M/δ)),
    hlim.eventually (Iio_mem_nhds (Real.rpow_pos_of_pos hMp (α-2)))] with n hn hrn hsmall
  let r := scale c α n
  have hr : 0 < r := scale_pos h hn
  have ha0 : 0 < M/r := div_pos hMp hr
  have haδ : M/r ≤ δ := (div_le_iff₀ hr).2 (by
    have hh := (div_le_iff₀ hδ).1 hrn
    linarith)
  have hra : r^α = c*(n:ℝ) := by
    unfold r scale
    exact Real.rpow_inv_rpow (mul_nonneg hc.le (Nat.cast_nonneg n)) ha.ne'
  have hre : (n:ℝ)*((r⁻¹)^2) = r^(α-2)/c := by
    rw [show (n:ℝ) = r^α/c by rw [hra]; field_simp [hc.ne'],
      inv_pow, ← Real.rpow_natCast r 2]
    calc
      _ = (r^α/r^(2:ℝ))/c := by ring
      _ = _ := by rw [← Real.rpow_sub hr]
  have hsplit : (∫ x in Ioi (M/r), (x⁻¹)^2 ∂ν) =
      (∫ x in Ioc (M/r) δ, (x⁻¹)^2 ∂ν) + ∫ x in Ioi δ, (x⁻¹)^2 ∂ν := by
    rw [← Ioc_union_Ioi_eq_Ioi haδ, setIntegral_union]
    · exact disjoint_left.mpr fun x hx hy ↦ not_lt_of_ge hx.2 hy
    · exact measurableSet_Ioi
    · exact (inverse_above_integrable (M/r) ha0 2).mono_set fun x hx ↦ hx.1
    · exact inverse_above_integrable δ hδ 2
  change (n:ℝ)*(∫ x in Ioi (M/r), (r*x)⁻¹^2 ∂ν) ≤ C*M^(α-2)
  simp_rw [mul_inv, mul_pow]
  rw [integral_const_mul, ← mul_assoc, hre, hsplit]
  have hloc := hnear (M/r) ha0 haδ
  have hc' : 0 ≤ r^(α-2)/c := by positivity
  calc
    _ ≤ (r^(α-2)/c)*(2*c*α*((M/r)^(α-2)/(2-α))+(δ⁻¹)^2) :=
      mul_le_mul_of_nonneg_left (add_le_add hloc hfar) hc'
    _ = (2*α/(2-α))*M^(α-2) + r^(α-2)*((δ⁻¹)^2/c) := by
      rw [Real.div_rpow hMp.le hr.le]
      field_simp [hc.ne', (Real.rpow_pos_of_pos hr (α-2)).ne']
    _ ≤ _ := by dsimp [C]; linarith



theorem power_above_integrable {s κ : ℝ} (hs : 0<s) (hκ : κ≤2) :
    IntegrableOn (fun x : ℝ ↦ x^(κ-2)) (Ioi s) ν := by
  refine ⟨(by fun_prop : Measurable (fun x : ℝ ↦ x^(κ-2))).aestronglyMeasurable,
    HasFiniteIntegral.of_bounded (C:=s^(κ-2)) ?_⟩
  filter_upwards [ae_restrict_mem (μ:=ν) measurableSet_Ioi] with x hx
  rw [Real.norm_of_nonneg (Real.rpow_nonneg (hs.trans hx).le _)]
  exact Real.rpow_le_rpow_of_nonpos hs hx.le (by linarith)

theorem truncated_power_small (he : EdgeLaw ν c α) {p : ℝ → ℝ} (hd : EdgeDensity ν c α p)
    (ha : 1<α) (ha2 : α<2) {κ : ℝ} (hκ : 0<κ) (hκ2 : κ≤2) {M : ℝ} (hM : 0<M) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)/(scale c α n)^2*
      (∫ x in Ioi (M/scale c α n),x^(κ-2) ∂ν)) atTop (𝓝 0) := by
  let r := scale c α
  obtain ⟨C,hC,hbound⟩ := inverse_tail_bound_positive he hd ha ha2
  have hb := hbound M hM
  have hB : ∀ᶠ n : ℕ in atTop, (n:ℝ)/(r n)^2*
      (∫ x in Ioi (M/r n),x⁻¹^2 ∂ν)≤C*M^(α-2) := by
    filter_upwards [hb,eventually_gt_atTop (0:ℕ)] with n hn hn0
    have hr := scale_pos he hn0
    change (n:ℝ)*(∫ x in Ioi (M/r n),(r n*x)⁻¹^2 ∂ν)≤_ at hn
    simp_rw [mul_inv,mul_pow] at hn
    rw [integral_const_mul] at hn
    rw [show (n:ℝ)/(r n)^2*(∫ x in Ioi (M/r n),x⁻¹^2 ∂ν)=
        (n:ℝ)*((r n)⁻¹^2*(∫ x in Ioi (M/r n),x⁻¹^2 ∂ν)) by rw [inv_pow]; ring]
    exact hn
  let C' := C*M^(α-2)
  have hC' : 0<C' := mul_pos hC (Real.rpow_pos_of_pos hM _)
  rw [tendsto_order]
  constructor
  · intro l hl
    exact Eventually.of_forall fun n ↦ hl.trans_le (mul_nonneg (div_nonneg (Nat.cast_nonneg _) (sq_nonneg _))
      (integral_nonneg_of_ae (by
        by_cases hn : 0<n
        · filter_upwards [ae_restrict_mem (μ:=ν) measurableSet_Ioi] with x hx
          exact Real.rpow_nonneg ((div_pos hM (scale_pos he hn)).trans hx).le _
        · have hn0 : n=0 := by omega
          subst n
          filter_upwards [ae_restrict_mem (μ:=ν) measurableSet_Ioi] with x hx
          have hr0 : scale c α 0=0 := by unfold scale; simp [Real.zero_rpow (inv_ne_zero he.exponent_pos.ne')]
          rw [hr0,div_zero] at hx
          exact Real.rpow_nonneg hx.le _)))
  · intro η hη
    let u := (η/(2*C'))^κ⁻¹
    have hu : 0<u := Real.rpow_pos_of_pos (div_pos hη (by positivity)) _
    have heq : u^κ=η/(2*C') := by
      unfold u
      rw [Real.rpow_inv_rpow (by positivity : 0≤η/(2*C')) hκ.ne']
    have hL := (NSBetaEdge.rate_negligible he ha2).mul_const (u^(κ-2))
    rw [zero_mul] at hL
    filter_upwards [hB,hL.eventually (Iio_mem_nhds (show 0<η/2 by positivity)),
      eventually_gt_atTop (0:ℕ)] with n hb' hl hn
    have hr := scale_pos he hn
    let S := Ioi (M/r n)
    have hS : 0<M/r n := div_pos hM hr
    have hi := inverse_above_integrable (ν:=ν) (M/r n) hS 2
    have hdom : (∫ x in S,x^(κ-2) ∂ν)≤
        u^κ*(∫ x in S,x⁻¹^2 ∂ν)+u^(κ-2) := by
      calc
        _ ≤ ∫ x in S,u^κ*x⁻¹^2+u^(κ-2) ∂ν := by
          apply integral_mono_ae (power_above_integrable hS hκ2)
            ((hi.const_mul _).add (integrable_const _))
          filter_upwards [ae_restrict_mem (μ:=ν) measurableSet_Ioi] with x hx
          have hx' : 0<x := hS.trans hx
          by_cases hxu : x≤u
          · rw [Real.rpow_sub hx',Real.rpow_two,div_eq_mul_inv,← inv_pow]
            exact (mul_le_mul_of_nonneg_right (Real.rpow_le_rpow hx'.le hxu hκ.le) (sq_nonneg _)).trans
              (le_add_of_nonneg_right (Real.rpow_nonneg hu.le _))
          · exact (Real.rpow_le_rpow_of_nonpos hu (le_of_not_ge hxu) (by linarith)).trans
              (le_add_of_nonneg_left (mul_nonneg (Real.rpow_nonneg hu.le _) (sq_nonneg _)))
        _ = u^κ*(∫ x in S,x⁻¹^2 ∂ν)+u^(κ-2)*ν.real S := by
          rw [integral_add (hi.const_mul _) (integrable_const _),integral_const_mul,integral_const,smul_eq_mul]
          change u^κ*(∫ x in S,x⁻¹^2 ∂ν)+((ν.restrict S) univ).toReal*u^(κ-2) =
            u^κ*(∫ x in S,x⁻¹^2 ∂ν)+u^(κ-2)*(ν S).toReal
          rw [Measure.restrict_apply_univ,mul_comm (ν S).toReal]
        _ ≤ _ := add_le_add_right (mul_le_of_le_one_right (Real.rpow_nonneg hu.le _) measureReal_le_one) _
    have hmult : 0≤(n:ℝ)/(r n)^2 := div_nonneg (Nat.cast_nonneg _) (sq_nonneg _)
    have hh := mul_le_mul_of_nonneg_left hdom hmult
    have heq' : (n:ℝ)/(r n)^2*(u^κ*(∫ x in S,x⁻¹^2 ∂ν)+u^(κ-2)) =
        u^κ*((n:ℝ)/(r n)^2*(∫ x in S,x⁻¹^2 ∂ν))+(n:ℝ)/(r n)^2*u^(κ-2) := by ring
    rw [heq',heq] at hh
    have hb'' : (n:ℝ)/(r n)^2*(∫ x in S,x⁻¹^2 ∂ν)≤C' := hb'
    have hbound' := mul_le_mul_of_nonneg_left hb'' (Real.rpow_nonneg hu.le κ)
    rw [heq,show η/(2*C')*C'=η/2 by field_simp [hC'.ne']] at hbound'
    have hl' : (n:ℝ)/(r n)^2*u^(κ-2)<η/2 := hl
    change (n:ℝ)/(r n)^2*(∫ x in S,x^(κ-2) ∂ν)<η
    linarith

theorem near_inverse_expectation_limit (he : EdgeLaw ν c α) {p : ℝ → ℝ} (hd : EdgeDensity ν c α p)
    (ha : 1<α) {M : ℝ} (hM : 0<M) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)/scale c α n*(∫ x in Ioc 0 (M/scale c α n),x⁻¹ ∂ν)) atTop
      (𝓝 (∫ y in Ioc 0 M,α*y^(α-1)*y⁻¹)) := by
  have hi : IntegrableOn (fun y ↦ α*y^(α-1)*y⁻¹) (Ioc 0 M) := by
    apply (((intervalIntegral.intervalIntegrable_rpow' (show -1<α-2 by linarith)
      (a:=0) (b:=M)).1.const_mul α).congr)
    filter_upwards [ae_restrict_mem (μ:=volume) measurableSet_Ioc] with y hy
    have h := inverse_power_mul hy.1 α 1
    simp only [Nat.cast_one,pow_one] at h
    rw [show α-1-1=α-2 by ring] at h
    rw [mul_assoc,h]
  have h := window_integral_limit he hd hM measurableSet_Ioc (Subset.rfl : Ioc 0 M⊆Ioc 0 M)
    (fun y ↦ y⁻¹) measurable_inv (fun y hy ↦ inv_nonneg.mpr hy.1.le) hi
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  let r := scale c α n
  have hr := scale_pos he hn
  have hs : (fun x : ℝ ↦ r*x) ⁻¹' Ioc 0 M=Ioc 0 (M/r) := by
    ext x
    simp only [mem_preimage,mem_Ioc]
    exact and_congr (mul_pos_iff_of_pos_left hr) (by rw [le_div_iff₀ hr,mul_comm])
  change (n:ℝ)*(∫ x in (fun x : ℝ ↦ r*x) ⁻¹' Ioc 0 M,(r*x)⁻¹ ∂ν)=_
  rw [hs]
  simp_rw [mul_inv]
  rw [integral_const_mul]
  ring

theorem nonnegativeRows_negligible {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P ν) {G : ℕ → ℝ → ℝ}
    (hm : ∀ n,Measurable (G n)) (hi : ∀ n,Integrable (G n) ν)
    (hn : ∀ n,∀ᵐ x ∂ν,0≤G n x)
    (hmean : Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ x,G n x ∂ν)) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n w ↦ ∑ i ∈ Finset.range n,G n (sample.obs i w))
      atTop (fun _ ↦ 0) := by
  let S (n : ℕ) (w : Ω) := ∑ i ∈ Finset.range n,G n (sample.obs i w)
  have hpos (n : ℕ) : ∀ᵐ w ∂P,0≤S n w := by
    have h : ∀ᵐ w ∂P,∀ i,0≤G n (sample.obs i w) := ae_all_iff.mpr fun i ↦
      ((sample.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0≤G n x) by fun_prop)).mpr (hn n)
    filter_upwards [h] with w hw
    exact Finset.sum_nonneg (fun i _ ↦ hw i)
  have hi' (n : ℕ) : Integrable (S n) P :=
    integrable_finsetSum _ (fun i _ ↦ (sample.law i).integrable_comp (hi n))
  have hmean' (n : ℕ) : ∫ w,S n w ∂P=(n:ℝ)*(∫ x,G n x ∂ν) := by
    unfold S
    rw [integral_finsetSum _ (fun i _ ↦ show Integrable (fun w ↦ G n (sample.obs i w)) P from (sample.law i).integrable_comp (hi n))]
    have he (i : ℕ) : (∫ w,G n (sample.obs i w) ∂P)=∫ x,G n x ∂ν :=
      (sample.law i).integral_comp (hi n).aestronglyMeasurable
    simp_rw [he,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
  rw [tendstoInMeasure_iff_measureReal_norm]
  intro ε hε
  have hl := hmean.div_const ε
  rw [zero_div] at hl
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hl (fun _ ↦ measureReal_nonneg)
  intro n
  have hub := mul_meas_ge_le_integral_of_nonneg (hpos n) (hi' n) ε
  rw [hmean'] at hub
  have he : P.real {w | ε≤‖S n w-0‖}=P.real {w | ε≤S n w} := by
    apply measureReal_congr
    filter_upwards [hpos n] with w hw
    simp [sub_zero,Real.norm_of_nonneg hw]
  change P.real {w | ε≤‖S n w-0‖} ≤ (n:ℝ)*(∫ x,G n x ∂ν)/ε
  rw [he]
  exact (le_div_iff₀ hε).mpr (by simpa [mul_comm ε] using hub)

end Asymptotics.SupportEdgeTruncation
