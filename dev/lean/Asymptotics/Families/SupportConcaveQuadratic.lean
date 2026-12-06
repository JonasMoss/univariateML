module

public import Asymptotics.Convex.Gaussian
public import Asymptotics.Families.SupportMixedFit

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace

namespace Asymptotics.SupportConcaveQuadratic

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X] {P : Measure Ω}
  [IsProbabilityMeasure P] {ν : Measure X} {d : ℕ}
local notation "E" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

/-- Uniform regular contrast expansion for a concave family, even when
only the existing pointwise regular likelihood interface is available. -/
theorem uniform_quadratic {s : IIDSample P ν} {p : InteriorPoint E} {ℓ : X→E→ℝ}
    {g : X→E} {J : Matrix (Fin d) (Fin d) ℝ}
    (H : RegularConcaveLikelihood s p ℓ g J) (M ε : ℝ) (hM : 0<M) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ v : E, ‖v‖≤M ∧
      ε≤|sampleLogLikelihood s ℓ n w (p.truth+(Real.sqrt (n:ℝ))⁻¹•v)-
        sampleLogLikelihood s ℓ n w p.truth-⟪normalizedScore s g n w,v⟫+⟪op J v,v⟫/2|})
      atTop (𝓝 0) := by
  let a (n : ℕ) : E→ᵃ[ℝ] E :=
    { toFun := fun v ↦ p.truth+(Real.sqrt (n:ℝ))⁻¹•v
      linear := (Real.sqrt (n:ℝ))⁻¹•LinearMap.id
      map_vadd' := by intro x y; simp [smul_add,add_left_comm] }
  let D n := a n ⁻¹' p.domain
  let A n w v := sampleLogLikelihood s ℓ n w p.truth -
    sampleLogLikelihood s ℓ n w (a n v) + ⟪normalizedScore s g n w,v⟫
  have hpos (v : E) : 0≤⟪op J v,v⟫ := by
    by_cases hv : v=0
    · simp [hv]
    rw [real_inner_comm,inner_toEuclideanCLM]
    exact (H.posDef.dotProduct_mulVec_pos (show WithLp.ofLp v≠0 from fun h ↦ hv (WithLp.ofLp_injective 2 h))).le
  have hsym (x y : E) : ⟪op J x,y⟫=⟪op J y,x⟫ :=
    (information_inner_comm H.posDef.isHermitian x y).trans (real_inner_comm _ _)
  have hA (n : ℕ) (w : Ω) : ConvexOn ℝ (D n) (A n w) := by
    have hc (S : Finset ℕ) : ConcaveOn ℝ (D n) (fun v ↦ ∑ i ∈ S, ℓ (s.obs i w) (a n v)) := by
      classical
      induction S using Finset.induction_on with
      | empty =>
        have hd := (H.concave (s.obs 0 w)).comp_affineMap (a n)
        simpa using (concaveOn_const (c:=(0:ℝ)) hd.1)
      | insert i S hi ih =>
        apply (((H.concave (s.obs i w)).comp_affineMap (a n)).add ih).congr
        intro v _
        simp [Finset.sum_insert hi]
    let L : E→ₗ[ℝ] ℝ := (innerSL ℝ (normalizedScore s g n w)).toLinearMap
    have hd : ConvexOn ℝ (D n) L := by
      refine ⟨(hc ∅).1,?_⟩
      intro x hx y hy b c hb hc hbc
      simp only [map_add,map_smul,le_refl]
    apply ((((hc (Finset.range n)).neg.add_const (sampleLogLikelihood s ℓ n w p.truth)).add hd)).congr
    intro v _
    simp [A,L,sampleLogLikelihood,real_inner_comm,sub_eq_add_neg,add_comm]
  have hdom (v : E) (_ : v∈(univ : Set E)) : ∀ᶠ n in atTop,v∈D n := by
    have hs : Tendsto (fun n : ℕ ↦ (Real.sqrt (n:ℝ))⁻¹) atTop (𝓝 0) :=
      (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop
    have ht := (hs.smul_const v).const_add p.truth
    simp only [zero_smul,add_zero] at ht
    have H := ht.eventually (p.isOpen_domain.mem_nhds p.truth_mem)
    exact H
  have hp (v : E) (_ : v∈(univ : Set E)) : TendstoInMeasure P (fun n w ↦ A n w v) atTop (fun _ ↦ ⟪op J v,v⟫/2) := by
    simpa [A,a,sampleLogLikelihood,Finset.sum_sub_distrib] using H.pointwise v
  have H' := convex_uniform_in_probability (D:=univ) isOpen_univ hdom
    (convex_quadratic (op J) hsym hpos) hA hp (isCompact_closedBall (0:E) M) (subset_univ _) hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds H' (fun _ ↦ bot_le)
  intro n
  apply measure_mono
  rintro w ⟨v,hv,h⟩
  refine ⟨v,by simpa [Metric.mem_closedBall,dist_zero_right] using hv,?_⟩
  have he : A n w v-⟪op J v,v⟫/2 =
    -(sampleLogLikelihood s ℓ n w (p.truth+(Real.sqrt (n:ℝ))⁻¹•v)-
      sampleLogLikelihood s ℓ n w p.truth-⟪normalizedScore s g n w,v⟫+⟪op J v,v⟫/2) := by
    dsimp [A,a]; ring
  rw [he,abs_neg]
  exact h

end Asymptotics.SupportConcaveQuadratic
