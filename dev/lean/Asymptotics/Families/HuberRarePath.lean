module

public import Asymptotics.Families.HuberRareScore
public import Asymptotics.Chaining.SumProjection
public import Asymptotics.Basic.ScoreCovariance

set_option linter.style.header false

/-! # Joint path limit with an independent finite-dimensional score

A rare contribution at each fixed index suffices once the likelihood
paths converge. We use the scalar characteristic comparison and
recover both the path and vector by projection.

## Deviations

The index space is compact metric and the score has fixed finite
dimension. The marginal path limit is assumed.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.RareScore
noncomputable section

open HalfFaceJointLaw
variable {ν : Measure ℝ} [IsProbabilityMeasure ν]
  {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {T : Type*} [MetricSpace T] [CompactSpace T]

theorem mapped {E F : Type*} [TopologicalSpace E] [MeasurableSpace E]
    [OpensMeasurableSpace E] [MeasurableSpace F]
    {X : ℕ → Ω → E} {Q : Measure F} [IsProbabilityMeasure Q] {f : F → E}
    (h : TendstoInDistribution X atTop f (fun _ ↦ P) Q)
    [IsProbabilityMeasure (Q.map f)] :
    TendstoInDistribution X atTop id (fun _ ↦ P) (Q.map f) := by
  refine ⟨h.forall_aemeasurable,aemeasurable_id,?_⟩
  have he : (⟨(Q.map f).map id,inferInstance⟩ : ProbabilityMeasure E) =
      ⟨Q.map f,by let := h.aemeasurable_limit; infer_instance⟩ := by apply Subtype.ext; simp
  rw [he]
  exact h.tendsto

variable {D : T → ℕ → ℝ → ℝ} {G : ℕ → Ω → C(T, ℝ)}

theorem scalar_path (s : IIDSample P ν) (hD : ∀ t, Rare ν (D t))
    (heval : ∀ n w t, G n w t = ∑ i ∈ Finset.range n, D t n (s.obs i w))
    {S : ℝ → ℝ} (hs : Measurable S) (hS : MemLp S 2 ν)
    (Q : ProbabilityMeasure C(T, ℝ)) (N : ProbabilityMeasure ℝ)
    (hG : TendstoInDistribution G atTop id (fun _ ↦ P) (Q : Measure C(T, ℝ)))
    (hY : TendstoInDistribution (normalizedScore s S) atTop id (fun _ ↦ P) (N : Measure ℝ)) :
    TendstoInDistribution (fun n w ↦ (G n w,normalizedScore s S n w)) atTop
      id (fun _ ↦ P) ((Q : Measure C(T, ℝ)).prod (N : Measure ℝ)) := by
  classical
  apply RateupJointFunctional.joint_functional_limit _ _ Q N hG hY
  intro I a
  let F (n : ℕ) (x : ℝ) := ∑ t : I, a t * D t n x
  let g (p : C(T, ℝ)) := ∑ t : I, a t * p t
  have hg : Continuous g :=
    continuous_finsetSum _ fun t _ ↦ (continuous_eval_const (t:T)).const_mul _
  have he (n : ℕ) (w : Ω) : markedSum s F n w = g (G n w) := by
    unfold markedSum F g
    simp_rw [heval,Finset.sum_range,Finset.mul_sum]
    exact Finset.sum_comm
  let _ : IsProbabilityMeasure ((Q:Measure C(T, ℝ)).map g) :=
    (Measure.isProbabilityMeasure_map_iff hg.measurable.aemeasurable).mpr inferInstance
  have hQ : TendstoInDistribution (markedSum s F) atTop id (fun _ ↦ P)
      ((Q : Measure C(T, ℝ)).map g) := by
    have h := hG.continuous_comp hg
    apply (mapped (f:=g) h).congr
    · exact fun n ↦ ae_of_all _ fun w ↦ (he n w).symm
    · exact .rfl
  have h := joint s (Rare.linear (fun t : I ↦ hD t) a) hs hS hQ hY
  have hmap : (((Q : Measure C(T, ℝ)).prod (N : Measure ℝ)).map
      (fun z : C(T, ℝ)×ℝ ↦ (g z.1,z.2))) =
      ((Q : Measure C(T, ℝ)).map g).prod (N : Measure ℝ) := by
    change ((Q : Measure C(T, ℝ)).prod (N : Measure ℝ)).map (Prod.map g id)=_
    rw [← Measure.map_prod_map _ _ hg.measurable measurable_id,Measure.map_id]
  have h' : TendstoInDistribution (fun n w ↦ (g (G n w),normalizedScore s S n w)) atTop
      id (fun _ ↦ P) (((Q:Measure C(T, ℝ)).map g).prod (N:Measure ℝ)) := by
    apply h.congr
    · exact fun n ↦ ae_of_all _ fun w ↦ Prod.ext (he n w) rfl
    · exact .rfl
  refine ⟨h'.forall_aemeasurable,
    (hg.measurable.comp measurable_fst |>.prodMk measurable_snd).aemeasurable,?_⟩
  convert h'.tendsto using 2
  apply congrArg nhds
  apply Subtype.ext
  simp only [Measure.map_id]
  exact hmap

variable {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)

theorem vector_path (s : IIDSample P ν) (hD : ∀ t, Rare ν (D t))
    (heval : ∀ n w t, G n w t = ∑ i ∈ Finset.range n, D t n (s.obs i w))
    {S : ℝ → V} {J : Matrix (Fin d) (Fin d) ℝ} (hs : ScoreMoments ν S J)
    {Q : Measure C(T, ℝ)} [IsProbabilityMeasure Q] {f : C(T, ℝ) → C(T, ℝ)}
    (hf : Measurable f)
    (hG : TendstoInDistribution G atTop f (fun _ ↦ P) Q) :
    TendstoInDistribution (fun n w ↦ (G n w, normalizedScore s S n w)) atTop
      (Prod.map f id) (fun _ ↦ P) (Q.prod (multivariateGaussian 0 J)) := by
  let N := multivariateGaussian (0 : V) J
  let W : ProbabilityMeasure C(T, ℝ) := ⟨Q.map f, by let := hG.aemeasurable_limit; infer_instance⟩
  have hW : TendstoInDistribution G atTop id (fun _ ↦ P) (W : Measure C(T, ℝ)) := by
    let _ : IsProbabilityMeasure (Q.map f) := W.property
    exact mapped hG
  have H : TendstoInDistribution (fun n w ↦ (G n w, normalizedScore s S n w)) atTop id
      (fun _ ↦ P) ((W : Measure C(T, ℝ)).prod N) := by
    apply Chaining.product_of_projections hW (hs.clt s)
    intro t
    let L : V → ℝ := fun y ↦ ⟪y,t⟫
    have hL : Continuous L := by unfold L; fun_prop
    let M : ProbabilityMeasure ℝ := ⟨N.map L,by
      let := hL.measurable.aemeasurable (μ:=N)
      infer_instance⟩
    let m := fun x ↦ ⟪S x,t⟫
    have he (n w) : L (normalizedScore s S n w) = normalizedScore s m n w := by
      simp only [L,m,normalizedScore,real_inner_smul_left,sum_inner,smul_eq_mul]
    have hy : TendstoInDistribution (normalizedScore s m) atTop id (fun _ ↦ P)
        (M : Measure ℝ) := by
      let _ : IsProbabilityMeasure (N.map L) := M.property
      have h := (hs.clt s).continuous_comp hL
      apply (mapped (f:=L) (Q:=N) h).congr
      · exact fun n ↦ ae_of_all _ fun w ↦ he n w
      · exact .rfl
    refine ⟨M,?_⟩
    apply (scalar_path s hD heval (hs.measurable_score.inner measurable_const)
      (hs.square_integrable t) W M hW hy).congr
    · exact fun n ↦ ae_of_all _ fun w ↦ Prod.ext rfl (he n w).symm
    · exact .rfl
  refine ⟨H.forall_aemeasurable,(hf.prodMap measurable_id).aemeasurable,?_⟩
  convert H.tendsto using 2
  apply congrArg nhds
  apply Subtype.ext
  simp only [← Measure.map_prod_map _ _ hf measurable_id,Measure.map_id,W,N]
  rfl

end
end Asymptotics.RareScore
end
