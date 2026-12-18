module

public import Asymptotics.Families.SixthShell
import all Asymptotics.Families.SixthShell
import Mathlib.MeasureTheory.Integral.DominatedConvergence

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.Chaining

variable {d : ℕ} {X : Type*} [MeasurableSpace X] {ν : Measure X} [IsProbabilityMeasure ν]
local notation "V" => EuclideanSpace ℝ (Fin d)

/-- The centered linear residual has a local Lipschitz envelope. This
hypothesis allows moving joins: the envelope may be large on a crossing
strip, as long as it vanishes almost everywhere as the shell shrinks. -/
theorem shell_fields_of_residual_envelope_six
    {θ : V} {ρ : ℝ} (hρ : 0<ρ) (ℓ : X → V → ℝ) (score : X → V)
    (hℓ : ∀ q, Measurable (fun x ↦ ℓ x q))
    (hs : Measurable score)
    (hcont : ∀ x, ContinuousOn (ℓ x) (Metric.closedBall θ ρ))
    (B : X → ℝ) (hB : MemLp B 6 ν)
    (Br : ℝ → X → ℝ)
    (hm : ∀ r, 0<r → r≤ρ → Measurable (Br r))
    (hnon : ∀ r x, 0≤Br r x)
    (hbound : ∀ r, 0<r → r≤ρ → ∀ x, Br r x≤|B x|)
    (hlim : ∀ᵐ x ∂ν, Tendsto (fun r ↦ Br r x) (𝓝[>] 0) (𝓝 0))
    (hlip : ∀ r, 0<r → r≤ρ → ∀ x q q',
      q∈Metric.closedBall θ r → q'∈Metric.closedBall θ r →
      |ℓ x q-ℓ x q'-⟪score x,q-q'⟫|≤Br r x*‖q-q'‖) :
    ∃ L : ℝ → ℝ≥0, (∃ M : ℝ≥0, ∀ r, 0<r → r≤ρ → L r≤M) ∧
      Tendsto L (𝓝[>] 0) (𝓝 0) ∧
      ∀ r, 0<r → r≤ρ →
        (∀ u, Measurable (shellClass ℓ score θ r u)) ∧
        (∀ u, MemLp (shellClass ℓ score θ r u) 6 ν) ∧
        (∀ x, Continuous (fun u ↦ shellClass ℓ score θ r u x)) ∧
        (∀ s t, (∫ x, (shellClass ℓ score θ r s x -
          shellClass ℓ score θ r t x)^6 ∂ν) ≤ (L r : ℝ)^6 * dist s t ^ 6) := by
  let K := Metric.closedBall (0 : V) 1
  let z (r : ℝ) (u : K) := θ+r • (u : V)
  have hz (r : ℝ) (hr : 0<r) (u : K) : z r u∈Metric.closedBall θ r := by
    rw [Metric.mem_closedBall,dist_eq_norm]
    dsimp [z]
    rw [add_sub_cancel_left,norm_smul,Real.norm_of_nonneg hr.le]
    have hu : ‖(u : V)‖≤1 := by
      have hu := Metric.mem_closedBall.mp u.property
      rwa [dist_zero_right] at hu
    simpa using mul_le_mul_of_nonneg_left hu hr.le
  have hBrLp (r : ℝ) (hr : 0<r) (hrρ : r≤ρ) :
      MemLp (Br r) 6 ν :=
    hB.norm.mono' (hm r hr hrρ).aestronglyMeasurable
      (ae_of_all _ fun x ↦ by
        rw [Real.norm_eq_abs,abs_of_nonneg (hnon r x)]
        simpa only [Real.norm_eq_abs] using hbound r hr hrρ x)
  let M6 (r : ℝ) := ∫ x, Br r x ^ 6 ∂ν
  have hM6non (r : ℝ) : 0≤M6 r := integral_nonneg fun x ↦ by positivity
  let L (r : ℝ) : ℝ≥0 := ⟨(M6 r)^(1/6:ℝ),Real.rpow_nonneg (hM6non r) _⟩
  have hL (r : ℝ) : (L r : ℝ)^6=M6 r := by
    change ((M6 r)^(1/6:ℝ))^6=_
    rw [← Real.rpow_natCast,← Real.rpow_mul (hM6non r)]
    norm_num
  have hB6 := integrable_pow_of_memLp hB.norm 6 (by norm_num)
  have hM6le (r : ℝ) (hr : 0<r) (hrρ : r≤ρ) :
      M6 r ≤ ∫ x, |B x|^6 ∂ν := by
    apply integral_mono (integrable_pow_of_memLp (hBrLp r hr hrρ) 6 (by norm_num))
      (by simpa only [Real.norm_eq_abs] using hB6)
    intro x
    exact pow_le_pow_left₀ (hnon r x) (hbound r hr hrρ x) 6
  have hevr : ∀ᶠ r : ℝ in 𝓝[>] 0, 0<r ∧ r≤ρ := by
    apply Metric.mem_nhdsWithin_iff.mpr
    refine ⟨ρ,hρ,?_⟩
    intro r hr
    exact ⟨hr.2,(by simpa [Real.dist_eq,abs_of_pos (show 0<r from hr.2)] using hr.1 : r<ρ).le⟩
  have hMlim : Tendsto M6 (𝓝[>] 0) (𝓝 0) := by
    have hh := tendsto_integral_filter_of_dominated_convergence (μ := ν)
      (F := fun r x ↦ Br r x^6) (f := fun _ ↦ (0:ℝ)) (fun x ↦ |B x|^6)
      (hevr.mono fun r hr ↦ ((hm r hr.1 hr.2).pow_const 6).aestronglyMeasurable)
      (hevr.mono fun r hr ↦ ae_of_all _ fun x ↦ by
        rw [Real.norm_eq_abs,abs_of_nonneg (by positivity)]
        exact pow_le_pow_left₀ (hnon r x) (hbound r hr.1 hr.2 x) 6)
      (by simpa only [Real.norm_eq_abs] using hB6)
      (hlim.mono fun x hx ↦ by simpa using hx.pow 6)
    simpa [M6] using hh
  have hLlim : Tendsto L (𝓝[>] 0) (𝓝 0) := by
    apply NNReal.tendsto_coe.mp
    change Tendsto (fun r ↦ M6 r^(1/6:ℝ)) (𝓝[>] 0) (𝓝 (0:ℝ))
    have hc := (Real.continuous_rpow_const (by norm_num : (0:ℝ)≤1/6)).continuousAt (x := (0:ℝ))
    simpa [L,Function.comp_def,Real.zero_rpow (by norm_num : (1/6:ℝ)≠0)] using hc.tendsto.comp hMlim
  let M : ℝ≥0 := ⟨(∫ x, |B x|^6 ∂ν)^(1/6:ℝ),Real.rpow_nonneg
    (integral_nonneg fun x ↦ by positivity) _⟩
  have hM : (M:ℝ)^6=∫ x, |B x|^6 ∂ν := by
    change ((∫ x, |B x|^6 ∂ν)^(1/6:ℝ))^6=_
    rw [← Real.rpow_natCast,← Real.rpow_mul (integral_nonneg fun x ↦ by positivity)]
    norm_num
  refine ⟨L,⟨M,fun r hr hrρ ↦ ?_⟩,hLlim,?_⟩
  · have hh : (L r : ℝ)^6≤(M:ℝ)^6 := by rw [hL,hM]; exact hM6le r hr hrρ
    exact (pow_le_pow_iff_left₀ (L r).property M.property (by decide : (6:ℕ)≠0)).mp hh
  intro r hr hrρ
  let f := shellClass ℓ score θ r
  have hf (u : K) : Measurable (f u) := by
    unfold f shellClass shellResidual
    exact (((hℓ _).sub (hℓ _)).sub (hs.inner_const (𝕜 := ℝ) (c := r • (u : V)))).div_const _
  have hf0 (x : X) : f ⟨0,Metric.mem_closedBall_self zero_le_one⟩ x=0 := by
    change shellResidual ℓ score θ (r • (0:V)) x/r=0
    simp [shellResidual]
  have hpt (s t : K) (x : X) : |f s x-f t x|≤Br r x*dist s t := by
    have he : f s x-f t x=(ℓ x (z r s)-ℓ x (z r t)-⟪score x,z r s-z r t⟫)/r := by
      simp [f,shellClass,shellResidual,z,inner_sub_right,← sub_div]
      ring
    rw [he,abs_div,abs_of_pos hr]
    apply (div_le_iff₀ hr).mpr
    have h := hlip r hr hrρ x (z r s) (z r t) (hz r hr s) (hz r hr t)
    have hdist : ‖z r s-z r t‖=r*dist s t := by
      dsimp [z]
      rw [add_sub_add_left_eq_sub,← smul_sub,norm_smul,Real.norm_of_nonneg hr.le]
      rfl
    rw [hdist] at h
    exact h.trans_eq (by ring)
  have hLp (u : K) : MemLp (f u) 6 ν := by
    refine (hBrLp r hr hrρ).mono' (hf u).aestronglyMeasurable (ae_of_all _ fun x ↦ ?_)
    have h := hpt u ⟨0,Metric.mem_closedBall_self zero_le_one⟩ x
    rw [hf0,sub_zero] at h
    have hd : dist u (⟨0,Metric.mem_closedBall_self zero_le_one⟩ : K)≤1 := u.property
    rw [Real.norm_eq_abs]
    exact h.trans (by simpa using mul_le_mul_of_nonneg_left hd (hnon r x))
  refine ⟨hf,hLp,?_,?_⟩
  · intro x
    have hzm : Continuous (z r) := continuous_const.add (continuous_subtype_val.const_smul r)
    have hc := (hcont x).comp_continuous hzm
      (fun u ↦ Metric.closedBall_subset_closedBall hrρ (hz r hr u))
    exact ((hc.sub continuous_const).sub
      (continuous_const.inner (continuous_subtype_val.const_smul r))).div_const r
  · intro s t
    rw [hL]
    have hi := integrable_pow_of_memLp ((hLp s).sub (hLp t)) 6 (by norm_num)
    have hj := (integrable_pow_of_memLp (hBrLp r hr hrρ) 6 (by norm_num)).mul_const (dist s t^6)
    rw [← integral_mul_const]
    apply integral_mono hi hj
    intro x
    have h := pow_le_pow_left₀ (abs_nonneg _) (hpt s t x) 6
    simpa [← abs_pow,abs_of_nonneg (show 0≤(f s x-f t x)^6 by positivity),mul_pow] using h


open Matrix

/-- A nonsmooth likelihood with a quadratic expected criterion and an
almost-everywhere vanishing sixth-moment residual Lipschitz envelope has
the same local comparison theorem as a smooth score field.
Consistency is separate; no sample Hessian is assumed. -/
theorem nonsmooth_mle_limit_of_envelope_six
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (p : InteriorPoint V) (ℓ : X → V → ℝ) (score : X → V)
    (I : Matrix (Fin d) (Fin d) ℝ) (moments : ScoreMoments ν score I)
    (hscoreLp : MemLp score 2 ν)
    {ρ : ℝ} (hρ : 0<ρ) (hball : Metric.closedBall p.truth ρ ⊆ p.domain)
    (hℓ : ∀ q, Measurable (fun x ↦ ℓ x q))
    (hcont : ∀ x, ContinuousOn (ℓ x) (Metric.closedBall p.truth ρ))
    (B : X → ℝ) (hB : MemLp B 6 ν)
    (Br : ℝ → X → ℝ)
    (hm : ∀ r, 0<r → r≤ρ → Measurable (Br r))
    (hnon : ∀ r x, 0≤Br r x)
    (hbound : ∀ r, 0<r → r≤ρ → ∀ x, Br r x≤|B x|)
    (hlim : ∀ᵐ x ∂ν, Tendsto (fun r ↦ Br r x) (𝓝[>] 0) (𝓝 0))
    (hlip : ∀ r, 0<r → r≤ρ → ∀ x q q',
      q∈Metric.closedBall p.truth r → q'∈Metric.closedBall p.truth r →
      |ℓ x q-ℓ x q'-⟪score x,q-q'⟫|≤Br r x*‖q-q'‖)
    (hmean : ∀ ε>0, ∃ δ>0, ∀ h : V, ‖h‖≤ρ → ‖h‖<δ →
      |(∫ x, shellResidual ℓ score p.truth h x ∂ν) +
        ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) I h,h⟫/2|≤ε*‖h‖^2)
    (hd : 0<d) (hd6 : d<6) (sample : IIDSample P ν) (m : EstimatorSequence Ω V)
    (hc : Consistent P m.estimate p.truth)
    (hmax : NearLocal.NearMaximizes sample ℓ p.domain m) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate p.truth n w -
      Matrix.toEuclideanCLM (𝕜 := ℝ) I⁻¹ (normalizedScore sample score n w))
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
  obtain ⟨L,hL,hLlim,hfields⟩ := shell_fields_of_residual_envelope_six hρ ℓ score
    hℓ moments.measurable_score hcont B hB Br hm hnon hbound hlim hlip
  have hsym (x y : V) : ⟪J x,y⟫ = ⟪J y,x⟫ :=
    (information_inner_comm moments.posDef.isHermitian x y).trans (real_inner_comm _ _)
  have hpos (x : V) (hx : x≠0) : 0<⟪J x,x⟫ := by
    have hne : x.ofLp ≠ 0 := fun h ↦ hx (by simpa using congrArg (WithLp.toLp 2) h)
    have hh := moments.posDef.dotProduct_mulVec_pos hne
    change 0<⟪op I x,x⟫
    rw [real_inner_comm,Matrix.inner_toEuclideanCLM]
    exact hh
  let H : ShellSixLocalLikelihood ν p ℓ score J :=
    ⟨ρ,hρ,hball,moments.measurable_score,hscoreLp,moments.centered,L,hL,hLlim,
      fun r hr hrρ ↦ (hfields r hr hrρ).1,
      fun r hr hrρ ↦ (hfields r hr hrρ).2.1,
      fun r hr hrρ ↦ (hfields r hr hrρ).2.2.1,
      fun r hr hrρ ↦ (hfields r hr hrρ).2.2.2,hmean,hsym,hpos⟩
  exact H.efficient_near_mle_limit hd hd6 sample m I moments rfl hc hmax

end Asymptotics.Chaining
end
