module

public import Asymptotics.Chaining.Shell
import Mathlib.MeasureTheory.Integral.Prod
import Mathlib.Analysis.Convex.Integral
import Mathlib.MeasureTheory.Measure.Lebesgue.Basic

set_option linter.style.header false
set_option maxHeartbeats 400000

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal

namespace Asymptotics.Chaining

/-- Integrating a score along a probability path preserves its uniform
second-moment bound. This is Jensen and Fubini, not a pointwise envelope. -/
theorem path_integral_sq_le {T X : Type*} [MeasurableSpace T] [MeasurableSpace X]
    {μ : Measure T} {ν : Measure X} [IsProbabilityMeasure μ] [IsProbabilityMeasure ν]
    (g : T → X → ℝ) (hm : Measurable (Function.uncurry g)) {C : ℝ} (_hC : 0≤C)
    (hLp : ∀ᵐ t ∂μ, MemLp (g t) 2 ν)
    (hbound : ∀ᵐ t ∂μ, (∫ x,g t x^2 ∂ν)≤C) :
    MemLp (fun x ↦ ∫ t,g t x ∂μ) 2 ν ∧
      (∫ x,(∫ t,g t x ∂μ)^2 ∂ν)≤C := by
  let G : T × X → ℝ := fun z ↦ (g z.1 z.2)^2
  have hG : Measurable G := hm.pow_const 2
  have hi : Integrable G (μ.prod ν) := by
    apply (integrable_prod_iff hG.aestronglyMeasurable).mpr
    refine ⟨hLp.mono fun t ht ↦ ht.integrable_sq,?_⟩
    have hnorm (t : T) : (∫ x,‖G (t,x)‖ ∂ν) = ∫ x,g t x^2 ∂ν := by
      apply integral_congr_ae
      exact ae_of_all _ fun x ↦ Real.norm_of_nonneg (sq_nonneg _)
    apply (integrable_const C).mono'
      (hG.norm.aestronglyMeasurable.integral_prod_right')
    filter_upwards [hbound] with t ht
    rw [hnorm,Real.norm_of_nonneg (integral_nonneg fun x ↦ sq_nonneg _)]
    exact ht
  have hJ : ∀ᵐ x ∂ν, (∫ t,g t x ∂μ)^2 ≤ ∫ t,g t x^2 ∂μ := by
    filter_upwards [hi.prod_left_ae] with x hx
    have hg : AEStronglyMeasurable (fun t ↦ g t x) μ :=
      (hm.comp (measurable_id.prodMk measurable_const)).aestronglyMeasurable
    have h2 : MemLp (fun t ↦ g t x) 2 μ :=
      (memLp_two_iff_integrable_sq hg).mpr hx
    exact (show ConvexOn ℝ univ (fun z : ℝ ↦ z^2) from
      (show Even (2:ℕ) by decide).convexOn_pow).map_integral_le
      (continuous_pow 2).continuousOn isClosed_univ (by simp)
      (h2.integrable (by norm_num)) hx
  have hmi : AEStronglyMeasurable (fun x ↦ ∫ t,g t x ∂μ) ν :=
    (hm.aestronglyMeasurable (μ := μ.prod ν)).prod_swap.integral_prod_right'
  have hi' : Integrable (fun x ↦ (∫ t,g t x ∂μ)^2) ν := by
    apply hi.integral_prod_right.mono' (hmi.pow 2)
    filter_upwards [hJ] with x hx
    change ‖(∫ t,g t x ∂μ)^2‖ ≤ ∫ t,g t x^2 ∂μ
    rw [Real.norm_of_nonneg (sq_nonneg _)]
    exact hx
  refine ⟨(memLp_two_iff_integrable_sq hmi).mpr hi',?_⟩
  calc
    _ ≤ ∫ x,∫ t,g t x^2 ∂μ ∂ν := integral_mono_ae hi' hi.integral_prod_right hJ
    _ = ∫ t,∫ x,g t x^2 ∂ν ∂μ := (integral_integral_swap hi).symm
    _ ≤ ∫ _ : T,C ∂μ := integral_mono_ae hi.integral_prod_left (integrable_const _) hbound
    _ = C := by simp

variable {d : ℕ} {X : Type*} [MeasurableSpace X] {ν : Measure X} [IsProbabilityMeasure ν]
local notation "V" => EuclideanSpace ℝ (Fin d)

noncomputable def unitPath : Measure ℝ := volume.restrict (Icc 0 1)
instance unitPath_probability : IsProbabilityMeasure unitPath := by
  constructor
  simp [unitPath,Real.volume_Icc]

/-- A line-integral representation with a second-moment continuous score
field gives L2 Lipschitz normalized shells. It applies to locally absolutely
continuous criteria, including unbounded derivatives at moving cusps. -/
theorem shell_fields_of_path_score_two {θ : V} {ρ : ℝ} (hρ : 0<ρ)
    (ℓ : X → V → ℝ) (S : X → V → V)
    (hℓ : ∀ q, Measurable (fun x ↦ ℓ x q))
    (hcont : ∀ x, ContinuousOn (ℓ x) (Metric.closedBall θ ρ))
    (hm : Measurable (fun z : X × V ↦ S z.1 z.2))
    (hS : ∀ q∈Metric.closedBall θ ρ, MemLp (fun x ↦ S x q) 2 ν)
    (L : ℝ → ℝ≥0)
    (hLp : ∀ r, 0<r → r≤ρ → ∀ q∈Metric.closedBall θ r,
      (∫ x, ‖S x q-S x θ‖^2 ∂ν)≤(L r : ℝ)^2)
    (hpath : ∀ x q q', q∈Metric.closedBall θ ρ → q'∈Metric.closedBall θ ρ →
      ℓ x q-ℓ x q'-⟪S x θ,q-q'⟫ =
        ∫ t, ⟪S x (q'+t • (q-q'))-S x θ,q-q'⟫ ∂unitPath) :
    ∀ r, 0<r → r≤ρ →
      (∀ u, Measurable (shellClass ℓ (fun x ↦ S x θ) θ r u)) ∧
      (∀ u, MemLp (shellClass ℓ (fun x ↦ S x θ) θ r u) 2 ν) ∧
      (∀ x, Continuous (fun u ↦ shellClass ℓ (fun x ↦ S x θ) θ r u x)) ∧
      (∀ s t, (∫ x, (shellClass ℓ (fun x ↦ S x θ) θ r s x -
        shellClass ℓ (fun x ↦ S x θ) θ r t x)^2 ∂ν) ≤ (L r : ℝ)^2 * dist s t^2) := by
  intro r hr hrρ
  let K := Metric.closedBall (0 : V) 1
  let z (u : K) := θ+r • (u : V)
  have hz (u : K) : z u∈Metric.closedBall θ r := by
    rw [Metric.mem_closedBall,dist_eq_norm]
    dsimp [z]
    rw [add_sub_cancel_left,norm_smul,Real.norm_of_nonneg hr.le]
    have hu : ‖(u : V)‖≤1 := by
      have hu := Metric.mem_closedBall.mp u.property
      rwa [dist_zero_right] at hu
    simpa using mul_le_mul_of_nonneg_left hu hr.le
  have hzρ (u : K) : z u∈Metric.closedBall θ ρ :=
    Metric.closedBall_subset_closedBall hrρ (hz u)
  have hθ : θ∈Metric.closedBall θ ρ := Metric.mem_closedBall_self hρ.le
  have hsm : Measurable (fun x ↦ S x θ) := hm.comp (measurable_id.prodMk measurable_const)
  let f := shellClass ℓ (fun x ↦ S x θ) θ r
  have hf (u : K) : Measurable (f u) := by
    unfold f shellClass shellResidual
    exact (((hℓ _).sub (hℓ _)).sub (hsm.inner_const (𝕜 := ℝ) (c := r • (u : V)))).div_const _
  have hf0 (x : X) : f ⟨0,Metric.mem_closedBall_self zero_le_one⟩ x=0 := by
    change shellResidual ℓ (fun x ↦ S x θ) θ (r • (0:V)) x/r=0
    simp [shellResidual]
  have hpair (u v : K) : MemLp (fun x ↦ f u x-f v x) 2 ν ∧
      (∫ x,(f u x-f v x)^2 ∂ν)≤(L r : ℝ)^2*dist u v^2 := by
    let a := z u-z v
    let g (t : ℝ) (x : X) := ⟪S x (z v+t • a)-S x θ,a⟫
    have hg : Measurable (Function.uncurry g) := by
      unfold g Function.uncurry
      have hm1 : Measurable (fun z' : ℝ × X ↦ (z'.2,z v+z'.1 • a)) :=
        measurable_snd.prodMk (measurable_const.add ((measurable_fst : Measurable (Prod.fst : ℝ × X → ℝ)).smul measurable_const))
      exact ((hm.comp hm1).sub (hsm.comp measurable_snd)).inner_const (𝕜 := ℝ) (c := a)
    have ha : ‖a‖=r*dist u v := by
      dsimp [a,z]
      rw [add_sub_add_left_eq_sub,← smul_sub,norm_smul,Real.norm_of_nonneg hr.le]
      rfl
    have hpathmem (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : z v+t • a∈Metric.closedBall θ r := by
      have h := (convex_closedBall θ r) (hz v) (hz u) (a := 1-t) (b := t) (by linarith [ht.2]) ht.1 (by ring)
      have he : (1-t) • z v+t • z u=z v+t • a := by
        dsimp [a]
        rw [sub_smul,one_smul,smul_sub]
        abel
      rwa [he] at h
    have hG (t : ℝ) (ht : t∈Icc (0:ℝ) 1) :
        MemLp (g t) 2 ν ∧ (∫ x,g t x^2 ∂ν)≤(L r : ℝ)^2*‖a‖^2 := by
      let W := fun x ↦ S x (z v+t • a)-S x θ
      have hw : MemLp W 2 ν := (hS _ (Metric.closedBall_subset_closedBall hrρ (hpathmem t ht))).sub (hS θ hθ)
      have hgm : Measurable (g t) := hg.comp (show Measurable (fun x : X ↦ (t,x)) from measurable_const.prodMk measurable_id)
      have hnorm (x : X) : ‖g t x‖ ≤ ‖W x‖*‖a‖ := norm_inner_le_norm _ _
      have hglp : MemLp (g t) 2 ν :=
        (hw.norm.mul_const ‖a‖).mono' hgm.aestronglyMeasurable (ae_of_all _ hnorm)
      refine ⟨hglp,?_⟩
      calc
        _ ≤ ∫ x,‖W x‖^2*‖a‖^2 ∂ν := by
          apply integral_mono hglp.integrable_sq ((hw.norm.integrable_sq).mul_const _)
          intro x
          change (g t x)^2 ≤ ‖W x‖^2*‖a‖^2
          rw [← sq_abs (g t x),← Real.norm_eq_abs,← mul_pow]
          exact pow_le_pow_left₀ (norm_nonneg _) (hnorm x) 2
        _ ≤ _ := by
          rw [integral_mul_const]
          exact mul_le_mul_of_nonneg_right (hLp r hr hrρ _ (hpathmem t ht)) (sq_nonneg _)
    have hAE : ∀ᵐ t ∂unitPath, t∈Icc (0:ℝ) 1 := ae_restrict_mem measurableSet_Icc
    have hPair := path_integral_sq_le (μ := unitPath) g hg (C := (L r : ℝ)^2*‖a‖^2)
      (by positivity) (hAE.mono fun t ht ↦ (hG t ht).1) (hAE.mono fun t ht ↦ (hG t ht).2)
    have hI := hPair.1
    have hIbound := hPair.2
    have he (x : X) : f u x-f v x=(∫ t,g t x ∂unitPath)/r := by
      rw [← hpath x (z u) (z v) (hzρ u) (hzρ v)]
      simp [f,shellClass,shellResidual,z,inner_sub_right,← sub_div]
      ring
    simp_rw [he]
    refine ⟨by simpa only [div_eq_mul_inv] using hI.mul_const r⁻¹,?_⟩
    simp_rw [div_pow]
    rw [integral_div]
    apply (div_le_iff₀ (sq_pos_of_pos hr)).mpr
    rw [ha] at hIbound
    exact hIbound.trans_eq (by ring)
  have hL (u : K) : MemLp (f u) 2 ν := by
    have h := (hpair u ⟨0,Metric.mem_closedBall_self zero_le_one⟩).1
    simpa only [hf0,sub_zero] using h
  refine ⟨hf,hL,?_,fun u v ↦ (hpair u v).2⟩
  intro x
  have hzm : Continuous z := continuous_const.add (continuous_subtype_val.const_smul r)
  have hc := (hcont x).comp_continuous hzm hzρ
  exact ((hc.sub continuous_const).sub
    (continuous_const.inner (continuous_subtype_val.const_smul r))).div_const r


/-- Finite information and a locally absolutely continuous criterion, with
score-continuity measured in L2 rather than a pointwise envelope, suffice
for the scalar nonsmooth MLE comparison. The mean quadratic expansion and
global consistency are separate analytic obligations. -/
theorem nonsmooth_mle_limit_of_L2_path
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (p : InteriorPoint V) (ℓ : X → V → ℝ) (S : X → V → V)
    (I : Matrix (Fin d) (Fin d) ℝ) (moments : ScoreMoments ν (fun x ↦ S x p.truth) I)
    {ρ : ℝ} (hρ : 0<ρ) (hball : Metric.closedBall p.truth ρ ⊆ p.domain)
    (hℓ : ∀ q, Measurable (fun x ↦ ℓ x q))
    (hcont : ∀ x, ContinuousOn (ℓ x) (Metric.closedBall p.truth ρ))
    (hm : Measurable (fun z : X × V ↦ S z.1 z.2))
    (hS : ∀ q∈Metric.closedBall p.truth ρ, MemLp (fun x ↦ S x q) 2 ν)
    (L : ℝ → ℝ≥0)
    (hbounded : ∃ M : ℝ≥0, ∀ r, 0<r → r≤ρ → L r≤M)
    (hvanish : Tendsto L (𝓝[>] 0) (𝓝 0))
    (hLp : ∀ r, 0<r → r≤ρ → ∀ q∈Metric.closedBall p.truth r,
      (∫ x, ‖S x q-S x p.truth‖^2 ∂ν)≤(L r : ℝ)^2)
    (hpath : ∀ x q q', q∈Metric.closedBall p.truth ρ → q'∈Metric.closedBall p.truth ρ →
      ℓ x q-ℓ x q'-⟪S x p.truth,q-q'⟫ =
        ∫ t, ⟪S x (q'+t • (q-q'))-S x p.truth,q-q'⟫ ∂unitPath)
    (hmean : ∀ ε>0, ∃ δ>0, ∀ h : V, ‖h‖≤ρ → ‖h‖<δ →
      |(∫ x, shellResidual ℓ (fun x ↦ S x p.truth) p.truth h x ∂ν) +
        ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) I h,h⟫/2|≤ε*‖h‖^2)
    (hd : 0<d) (hd2 : d<2) (sample : IIDSample P ν) (m : EstimatorSequence Ω V)
    (hc : Consistent P m.estimate p.truth)
    (hmax : NearLocal.NearMaximizes sample ℓ p.domain m) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate p.truth n w -
      Matrix.toEuclideanCLM (𝕜 := ℝ) I⁻¹ (normalizedScore sample (fun x ↦ S x p.truth) n w))
      atTop (fun _ ↦ 0) ∧ Consistent P m.estimate p.truth ∧ Efficient P m.estimate p.truth I := by
  let op := Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin d)
  have hunit := (Matrix.isUnit_iff_isUnit_det I).mp moments.posDef.isUnit
  have hmid (x : V) : op I (op I⁻¹ x) = x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv _ hunit,map_one]
    rfl
  have hleft (x : V) : op I⁻¹ (op I x) = x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.nonsing_inv_mul _ hunit,map_one]
    rfl
  let J : V ≃L[ℝ] V := ContinuousLinearEquiv.equivOfInverse (op I) (op I⁻¹) hleft hmid
  have Hfields := shell_fields_of_path_score_two hρ ℓ S hℓ hcont hm hS L hLp hpath
  have hsym (x y : V) : ⟪J x,y⟫ = ⟪J y,x⟫ :=
    (information_inner_comm moments.posDef.isHermitian x y).trans (real_inner_comm _ _)
  have hpos (x : V) (hx : x≠0) : 0<⟪J x,x⟫ := by
    have hne : x.ofLp ≠ 0 := fun h ↦ hx (by simpa using congrArg (WithLp.toLp 2) h)
    have hh := moments.posDef.dotProduct_mulVec_pos hne
    change 0<⟪op I x,x⟫
    rw [real_inner_comm,Matrix.inner_toEuclideanCLM]
    exact hh
  let H : ShellLocalLikelihood 2 ν p ℓ (fun x ↦ S x p.truth) J :=
    ⟨⟨ρ,hρ,hball,moments.measurable_score,hS _ (Metric.mem_closedBall_self hρ.le),moments.centered,
      hmean,hsym,hpos⟩,L,hbounded,hvanish,
      fun r hr hrρ ↦ (Hfields r hr hrρ).1,
      fun r hr hrρ ↦ (Hfields r hr hrρ).2.1,
      fun r hr hrρ ↦ (Hfields r hr hrρ).2.2.1,
      fun r hr hrρ ↦ (Hfields r hr hrρ).2.2.2,by decide⟩
  exact H.efficient_near_mle_limit sample (H.peelingBound hd hd2 sample) m I moments rfl hc hmax

end Asymptotics.Chaining
end
