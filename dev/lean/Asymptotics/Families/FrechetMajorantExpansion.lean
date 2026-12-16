module

public import Asymptotics.Families.FrechetMajorantVector

set_option linter.style.header false

/-!
# Fréchet majorant expansion across the fitted shape bound

## Deviations

The expansion concerns the smooth upper comparison function. Its use
for the original likelihood requires the separate support comparison.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.Frechet

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

/-- Uniform relative quadratic expansion from the verified directional
curvature LLN. It is a second-order segment argument; no third derivative
or nonconcavity assumption is needed. -/
theorem vector_relative_ambient {p : V} (hp : p ∈ vectorAmbient)
    (s : IIDSample P (law (physicalV p))) {r ε : ℝ} (hr : 0<r) (hε : 0≤ε)
    (hsub : Metric.closedBall p r ⊆ vectorAmbient)
    {n : ℕ} (hn : 0<n) (w : Ω)
    (hobs : ∀ i∈Finset.range n, p 1<s.obs i w)
    (hcurv : ∀ q∈Metric.closedBall p r, ∀ h : V,
      |empiricalMean s (fun k ↦ VH p k q h) n w+
        ⟪op (information (p 0) (p 2)) h,h⟫_ℝ|≤ε*‖h‖^2)
    (θ : V) (hθ : θ∈Metric.closedBall p r) :
    let a := Real.sqrt (n:ℝ) • (θ-p)
    let u := normalizedScore s (reportedScore (p 0) (p 1) (p 2)) n w
    |(sampleLogLikelihood s (VUpper p) n w p-sampleLogLikelihood s (VUpper p) n w θ)-
      (⟪op (information (p 0) (p 2)) a,a⟫_ℝ/2-⟪u,a⟫_ℝ)|≤ε*‖a‖^2 := by
  dsimp only
  let h := θ-p
  let f (t : ℝ) := empiricalMean s (fun k ↦ VUpper p k (p+t • h)) n w
  let g (t : ℝ) := empiricalMean s (fun x ↦ majorantScoreD (physicalV p) x (physicalV (p+t • h)) (physicalV h)) n w
  let H (t : ℝ) := empiricalMean s (fun k ↦ VH p k (p+t • h) h) n w
  let c := -⟪op (information (p 0) (p 2)) h,h⟫_ℝ
  have htmem (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : p+t • h∈Metric.closedBall p r := by
    rw [Metric.mem_closedBall,dist_eq_norm,add_sub_cancel_left,norm_smul,Real.norm_of_nonneg ht.1]
    have hθ' : ‖h‖≤r := by simpa [h,dist_eq_norm] using Metric.mem_closedBall.mp hθ
    exact (mul_le_of_le_one_left (norm_nonneg _) ht.2).trans hθ'
  have hf (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : HasDerivAt f (g t) t := by
    unfold f g empiricalMean
    have hD (i : ℕ) (hi : i∈Finset.range n) :
        HasDerivAt (fun u : ℝ ↦ VUpper p (s.obs i w) (p+u • h))
          (majorantScoreD (physicalV p) (s.obs i w) (physicalV (p+t • h)) (physicalV h)) t := by
      have hp' := hsub (htmem t ht)
      exact upperLog_line_deriv (physicalV_positive.mpr hp) (hobs i hi)
        (physicalV p) (physicalV h) t hp'.1 hp'.2
    exact (HasDerivAt.fun_sum hD).const_mul (n:ℝ)⁻¹
  have hg (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : HasDerivAt g (H t) t := by
    unfold g H empiricalMean
    have hD (i : ℕ) (hi : i∈Finset.range n) :
        HasDerivAt (fun u : ℝ ↦ majorantScoreD (physicalV p) (s.obs i w) (physicalV (p+u • h)) (physicalV h))
          (VH p (s.obs i w) (p+t • h) h) t := by
      rw [VH,ite_eq_left (hobs i hi)]
      have hp' := hsub (htmem t ht)
      exact majorantScoreD_line_deriv (physicalV_positive.mpr hp) (hobs i hi)
        (physicalV p) (physicalV h) t hp'.1 hp'.2
    exact (HasDerivAt.fun_sum hD).const_mul (n:ℝ)⁻¹
  have hb (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : |H t-c|≤ε*‖h‖^2 := by
    simpa [H,c,sub_neg_eq_add] using hcurv (p+t • h) (htmem t ht) h
  have hrem := MovingSupport.scalar_segment_remainder (mul_nonneg hε (sq_nonneg _)) hf hg hb
  have hf1 : f 1=empiricalMean s (fun k ↦ VUpper p k θ) n w := by
    unfold f h
    rw [one_smul,add_sub_cancel]
  have hf0 : f 0=empiricalMean s (fun k ↦ VUpper p k p) n w := by simp [f]
  have hg0 : g 0=(n:ℝ)⁻¹*⟪∑ i∈Finset.range n,reportedScore (p 0) (p 1) (p 2) (s.obs i w),h⟫_ℝ := by
    unfold g empiricalMean
    simp only [zero_smul,add_zero]
    rw [sum_inner,smul_eq_mul]
    congr 1
    apply Finset.sum_congr rfl
    intro i hi
    rw [truth_majorant_score (physicalV_positive.mpr hp) (hobs i hi)]
    change projectedS (p 0) (p 2) (physicalV h) (standardize (p 0) (p 1) (p 2) (s.obs i w)) = _
    rw [
      projectedS_eq_score (hp.1) hp.2,physicalV_vector]
    rfl
  rw [hf1,hf0,hg0] at hrem
  have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hs : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr hnR
  have hs2 := Real.sq_sqrt hnR.le
  have hscaled := mul_le_mul_of_nonneg_left hrem hnR.le
  have hscaled' : |(n:ℝ)*(empiricalMean s (fun k ↦ VUpper p k θ) n w-empiricalMean s (fun k ↦ VUpper p k p) n w-(n:ℝ)⁻¹*⟪∑ i∈Finset.range n,reportedScore (p 0) (p 1) (p 2) (s.obs i w),h⟫_ℝ-c/2)| ≤ (n:ℝ)*(ε*‖h‖^2) := by
    rw [abs_mul,abs_of_nonneg hnR.le]
    exact hscaled
  have he : (n:ℝ)*(empiricalMean s (fun k ↦ VUpper p k θ) n w-
      empiricalMean s (fun k ↦ VUpper p k p) n w-
      (n:ℝ)⁻¹*⟪∑ i∈Finset.range n,reportedScore (p 0) (p 1) (p 2) (s.obs i w),h⟫_ℝ-c/2) =
      -(sampleLogLikelihood s (VUpper p) n w p-sampleLogLikelihood s (VUpper p) n w θ-
        (⟪op (information (p 0) (p 2)) (Real.sqrt (n:ℝ) • h),Real.sqrt (n:ℝ) • h⟫_ℝ/2-
          ⟪normalizedScore s (reportedScore (p 0) (p 1) (p 2)) n w,Real.sqrt (n:ℝ) • h⟫_ℝ)) := by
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

theorem vector_relative_expansion {p : V} (hp : p∈vectorInterior)
    (s : IIDSample P (law (physicalV p))) {r ε : ℝ} (hr : 0<r) (hε : 0≤ε)
    (hsub : Metric.closedBall p r ⊆ vectorInterior)
    {n : ℕ} (hn : 0<n) (w : Ω)
    (hobs : ∀ i∈Finset.range n, p 1<s.obs i w)
    (hcurv : ∀ q∈Metric.closedBall p r, ∀ h : V,
      |empiricalMean s (fun k ↦ VH p k q h) n w+
        ⟪op (information (p 0) (p 2)) h,h⟫_ℝ|≤ε*‖h‖^2)
    (θ : V) (hθ : θ∈Metric.closedBall p r) :
    let a := Real.sqrt (n:ℝ) • (θ-p)
    let u := normalizedScore s (reportedScore (p 0) (p 1) (p 2)) n w
    |(sampleLogLikelihood s (VUpper p) n w p-sampleLogLikelihood s (VUpper p) n w θ)-
      (⟪op (information (p 0) (p 2)) a,a⟫_ℝ/2-⟪u,a⟫_ℝ)|≤ε*‖a‖^2 :=
  vector_relative_ambient (vectorDomain_subset_ambient (vectorInterior_subset hp)) s hr hε
    (hsub.trans (vectorInterior_subset.trans vectorDomain_subset_ambient))
    hn w hobs hcurv θ hθ

end Asymptotics.Frechet

end
