module

public import Asymptotics.Families.DiscreteGammaVector

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.DiscreteGamma

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

theorem vector_line_analytic {p h : V} {t : ℝ} (ht : p+t • h ∈ vectorDomain) (k : ℕ) :
    AnalyticAt ℝ (fun u : ℝ ↦ VLog k (p+u • h)) t := by
  have he : (fun u : ℝ ↦ VLog k (p+u • h)) =
      fun u ↦ jointLog k (physicalV p+u • physicalV h) := rfl
  rw [he]
  exact jointLog_line_analyticAt_of_mem (physicalV_mem.mpr ht) k

theorem vector_line_second {p h : V} {t : ℝ} (k : ℕ) :
    iteratedDeriv 2 (fun u : ℝ ↦ VLog k (p+u • h)) t=VH k (p+t • h) h := by
  exact line_second_eq (p:=physicalV p) (h:=physicalV h) (t:=t) k

theorem vector_line_score {p h : V} (hp : p∈vectorDomain) (k : ℕ) :
    deriv (fun u : ℝ ↦ VLog k (p+u • h)) 0=
      ⟪jointScore (p 0) (p 1) k,h⟫_ℝ := by
  have he := directional_score_eq (h:=physicalV h) (physicalV_mem.mpr hp) k
  have hq : (!₂[(physicalV h).1,(physicalV h).2] : V)=h := by
    ext i
    fin_cases i <;> rfl
  rwa [hq] at he

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

/-- Uniform relative quadratic expansion from the verified directional
curvature LLN. It is a second-order segment argument; no third derivative
or nonconcavity assumption is needed. -/
theorem vector_relative_expansion {p : V} (hp : p∈vectorDomain)
    (s : IIDSample P (law (p 0) (p 1))) {r ε : ℝ} (hr : 0<r) (hε : 0≤ε)
    (hsub : Metric.closedBall p r ⊆ vectorDomain)
    {n : ℕ} (hn : 0<n) (w : Ω)
    (hcurv : ∀ q∈Metric.closedBall p r, ∀ h : V,
      |empiricalMean s (fun k ↦ VH k q h) n w+
        ⟪op (information (p 0) (p 1)) h,h⟫_ℝ|≤ε*‖h‖^2)
    (θ : V) (hθ : θ∈Metric.closedBall p r) :
    let a := Real.sqrt (n:ℝ) • (θ-p)
    let u := normalizedScore s (jointScore (p 0) (p 1)) n w
    |(sampleLogLikelihood s VLog n w p-sampleLogLikelihood s VLog n w θ)-
      (⟪op (information (p 0) (p 1)) a,a⟫_ℝ/2-⟪u,a⟫_ℝ)|≤ε*‖a‖^2 := by
  dsimp only
  let h := θ-p
  let f (t : ℝ) := empiricalMean s (fun k ↦ VLog k (p+t • h)) n w
  let g (t : ℝ) := empiricalMean s (fun k ↦ deriv (fun u : ℝ ↦ VLog k (p+u • h)) t) n w
  let H (t : ℝ) := empiricalMean s (fun k ↦ VH k (p+t • h) h) n w
  let c := -⟪op (information (p 0) (p 1)) h,h⟫_ℝ
  have htmem (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : p+t • h∈Metric.closedBall p r := by
    rw [Metric.mem_closedBall,dist_eq_norm,add_sub_cancel_left,norm_smul,Real.norm_of_nonneg ht.1]
    have hθ' : ‖h‖≤r := by simpa [h,dist_eq_norm] using Metric.mem_closedBall.mp hθ
    exact (mul_le_of_le_one_left (norm_nonneg _) ht.2).trans hθ'
  have hf (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : HasDerivAt f (g t) t := by
    unfold f g empiricalMean
    have hD (i : ℕ) (hi : i∈Finset.range n) :
        HasDerivAt (fun u : ℝ ↦ VLog (s.obs i w) (p+u • h))
          (deriv (fun u : ℝ ↦ VLog (s.obs i w) (p+u • h)) t) t :=
      (vector_line_analytic (hsub (htmem t ht)) _).differentiableAt.hasDerivAt
    exact (HasDerivAt.fun_sum hD).const_mul (n:ℝ)⁻¹
  have hg (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : HasDerivAt g (H t) t := by
    unfold g H empiricalMean
    have hD (i : ℕ) (hi : i∈Finset.range n) :
        HasDerivAt (fun u : ℝ ↦ deriv (fun v : ℝ ↦ VLog (s.obs i w) (p+v • h)) u)
          (VH (s.obs i w) (p+t • h) h) t := by
      have ha := (vector_line_analytic (hsub (htmem t ht)) (s.obs i w)).deriv.differentiableAt.hasDerivAt
      have he := vector_line_second (p:=p) (h:=h) (t:=t) (s.obs i w)
      rw [iteratedDeriv_succ,iteratedDeriv_one] at he
      exact ha.congr_deriv he
    exact (HasDerivAt.fun_sum hD).const_mul (n:ℝ)⁻¹
  have hb (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : |H t-c|≤ε*‖h‖^2 := by
    simpa [H,c,sub_neg_eq_add] using hcurv (p+t • h) (htmem t ht) h
  have hrem := MovingSupport.scalar_segment_remainder (mul_nonneg hε (sq_nonneg _)) hf hg hb
  have hf1 : f 1=empiricalMean s (fun k ↦ VLog k θ) n w := by
    unfold f h
    rw [one_smul,add_sub_cancel]
  have hf0 : f 0=empiricalMean s (fun k ↦ VLog k p) n w := by simp [f]
  have hg0 : g 0=(n:ℝ)⁻¹*⟪∑ i∈Finset.range n,jointScore (p 0) (p 1) (s.obs i w),h⟫_ℝ := by
    unfold g empiricalMean
    simp_rw [vector_line_score hp]
    rw [sum_inner,smul_eq_mul]
  rw [hf1,hf0,hg0] at hrem
  have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hs : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr hnR
  have hs2 := Real.sq_sqrt hnR.le
  have hscaled := mul_le_mul_of_nonneg_left hrem hnR.le
  have hscaled' : |(n:ℝ)*(empiricalMean s (fun k ↦ VLog k θ) n w-empiricalMean s (fun k ↦ VLog k p) n w-(n:ℝ)⁻¹*⟪∑ i∈Finset.range n,jointScore (p 0) (p 1) (s.obs i w),h⟫_ℝ-c/2)| ≤ (n:ℝ)*(ε*‖h‖^2) := by
    rw [abs_mul,abs_of_nonneg hnR.le]
    exact hscaled
  have he : (n:ℝ)*(empiricalMean s (fun k ↦ VLog k θ) n w-
      empiricalMean s (fun k ↦ VLog k p) n w-
      (n:ℝ)⁻¹*⟪∑ i∈Finset.range n,jointScore (p 0) (p 1) (s.obs i w),h⟫_ℝ-c/2) =
      -(sampleLogLikelihood s VLog n w p-sampleLogLikelihood s VLog n w θ-
        (⟪op (information (p 0) (p 1)) (Real.sqrt (n:ℝ) • h),Real.sqrt (n:ℝ) • h⟫_ℝ/2-
          ⟪normalizedScore s (jointScore (p 0) (p 1)) n w,Real.sqrt (n:ℝ) • h⟫_ℝ)) := by
    unfold empiricalMean sampleLogLikelihood normalizedScore c
    rw [map_smul,real_inner_smul_left,real_inner_smul_right,
      real_inner_smul_left,real_inner_smul_right]
    simp only [smul_eq_mul]
    field_simp [hnR.ne',hs.ne']
    rw [hs2]
    ring
  rw [he,abs_neg] at hscaled'
  rw [norm_smul,Real.norm_of_nonneg hs.le]
  have he' : (Real.sqrt (n:ℝ)*‖h‖)^2=n*‖h‖^2 := by rw [mul_pow,hs2]
  rw [he']
  exact hscaled'.trans_eq (by ring)

end Asymptotics.DiscreteGamma

end
