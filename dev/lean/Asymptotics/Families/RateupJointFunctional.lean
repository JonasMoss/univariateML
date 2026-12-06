module

public import Asymptotics.Families.RateupFunctionalLimit
public import Asymptotics.Families.RateupMixedCLT
import Mathlib.Probability.Distributions.Gaussian.HasGaussianLaw.Independence
import Mathlib.MeasureTheory.Measure.FiniteMeasureProd
import Mathlib.Topology.ContinuousMap.SecondCountableSpace

set_option linter.style.header false
set_option linter.unusedSectionVars false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal Matrix
namespace Asymptotics.RateupJointFunctional

variable {T : Type*} [MetricSpace T] [CompactSpace T] [DecidableEq T]
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The diagonal bivariate Gaussian is a genuine product law, including
zero variance in one or both coordinates. -/
theorem diagonal_pair (J I : ℝ) (hJ : 0≤J) (hI : 0≤I) :
    (multivariateGaussian (0:EuclideanSpace ℝ (Fin 2)) (Matrix.diagonal ![J,I])).map
      (fun v ↦ (v 0,v 1)) = (gaussianReal 0 J.toNNReal).prod (gaussianReal 0 I.toNNReal) := by
  let Q := multivariateGaussian (0:EuclideanSpace ℝ (Fin 2)) (Matrix.diagonal ![J,I])
  have hc : (Matrix.diagonal ![J,I]).PosSemidef := Matrix.PosSemidef.diagonal (by
    intro i; fin_cases i <;> assumption)
  have hG : HasGaussianLaw (fun v : EuclideanSpace ℝ (Fin 2) ↦ (v 0,v 1)) Q := by
    apply IsGaussian.hasGaussianLaw_id.map_of_measurable
      ((EuclideanSpace.proj 0).prod (EuclideanSpace.proj 1))
    fun_prop
  have hcov := covariance_eval_multivariateGaussian (μ := (0:EuclideanSpace ℝ (Fin 2))) hc 0 1
  have h := hG.indepFun_of_covariance_eq_zero (by simpa using hcov)
  rw [h.map_prod_eq_prod_map_map (by fun_prop) (by fun_prop)]
  have h0 := (measurePreserving_eval_multivariateGaussian (μ := (0:EuclideanSpace ℝ (Fin 2))) hc (i:=0)).map_eq
  have h1 := (measurePreserving_eval_multivariateGaussian (μ := (0:EuclideanSpace ℝ (Fin 2))) hc (i:=1)).map_eq
  simpa using congrArg₂ Measure.prod h0 h1

/-- Joint finite evaluations determine a path/mark law. -/
theorem measure_ext_joint (μ ν : Measure (C(T,ℝ)×ℝ)) [IsProbabilityMeasure μ] [IsProbabilityMeasure ν]
    (h : ∀ I : Finset T, μ.map (fun z : C(T,ℝ)×ℝ ↦ (I.restrict (z.1:T→ℝ),z.2)) =
      ν.map (fun z : C(T,ℝ)×ℝ ↦ (I.restrict (z.1:T→ℝ),z.2))) : μ=ν := by
  apply Measure.ext_prod
  intro A B hA hB
  let μB := (μ.restrict (Prod.snd ⁻¹' B)).map Prod.fst
  let νB := (ν.restrict (Prod.snd ⁻¹' B)).map Prod.fst
  have he (I : Finset T) : μB.map (fun f : C(T,ℝ) ↦ I.restrict (f:T→ℝ)) =
      νB.map (fun f : C(T,ℝ) ↦ I.restrict (f:T→ℝ)) := by
    ext C hC
    have hg : Measurable (fun f : C(T,ℝ) ↦ I.restrict (f:T→ℝ)) :=
      (continuous_pi fun t : I ↦ continuous_eval_const (t:T)).measurable
    have hgg : Measurable (fun z : C(T,ℝ)×ℝ ↦ (I.restrict (z.1:T→ℝ),z.2)) :=
      (hg.comp measurable_fst).prodMk measurable_snd
    have hh := congrArg (fun m : Measure ((I→ℝ)×ℝ) ↦ m (C×ˢ B)) (h I)
    rw [Measure.map_apply hgg (hC.prod hB),Measure.map_apply hgg (hC.prod hB)] at hh
    simp only [μB,νB,Measure.map_apply hg hC,Measure.map_apply measurable_fst (hg hC),
      Measure.restrict_apply (measurable_fst (hg hC))] 
    exact hh
  -- Use the projective uniqueness argument for finite measures directly.
  let f : C(T,ℝ) → T→ℝ := fun g ↦ g
  have hf : Measurable f := Measurable.of_eval fun t ↦ ContinuousMap.measurable_eval t
  have hμ := isProjectiveLimit_map (P:=μB) (X:=fun t (g : C(T,ℝ)) ↦ g t) hf.aemeasurable
  have hν := isProjectiveLimit_map (P:=νB) (X:=fun t (g : C(T,ℝ)) ↦ g t) hf.aemeasurable
  simp_rw [he] at hμ
  have H := hμ.unique hν
  have hm : (inferInstance : MeasurableSpace C(T,ℝ)) =
      MeasurableSpace.comap f (inferInstance : MeasurableSpace (T→ℝ)) := by
    apply le_antisymm
    · rw [ContinuousMap.measurableSpace_eq_iSup_comap_eval]
      apply iSup_le
      intro t
      exact MeasurableSpace.comap_le_comap_of_eq_comp (fun g : T→ℝ ↦ g t) (measurable_pi_apply t) rfl
    · exact hf.comap_le
  have hA' : MeasurableSet[MeasurableSpace.comap f inferInstance] A := hm ▸ hA
  rw [MeasurableSpace.measurableSet_comap] at hA'
  obtain ⟨C,hC,hCA⟩ := hA'
  have hAB : μB A=νB A := by rw [← hCA,← Measure.map_apply hf hC,H,Measure.map_apply hf hC]
  have heq : Prod.fst ⁻¹' A ∩ Prod.snd ⁻¹' B = A ×ˢ B := rfl
  simpa [μB,νB,Measure.map_apply measurable_fst hA,Measure.restrict_apply (measurable_fst hA),heq] using hAB

/-- Compact functional convergence with a real score mark. It suffices
to know the joint limit of each finite linear projection and the score. -/
theorem joint_functional_limit (G : ℕ→Ω→C(T,ℝ)) (S : ℕ→Ω→ℝ)
    (Q : ProbabilityMeasure C(T,ℝ)) (N : ProbabilityMeasure ℝ)
    (hG : TendstoInDistribution G atTop id (fun _ ↦ P) (Q : Measure C(T,ℝ)))
    (hS : TendstoInDistribution S atTop id (fun _ ↦ P) (N : Measure ℝ))
    (hp : ∀ (I : Finset T) (a : I→ℝ), TendstoInDistribution
      (fun n w ↦ (∑ t : I,a t*G n w t,S n w)) atTop
      (fun z : C(T,ℝ)×ℝ ↦ (∑ t : I,a t*z.1 t,z.2)) (fun _ ↦ P)
      ((Q : Measure C(T,ℝ)).prod (N : Measure ℝ))) :
    TendstoInDistribution (fun n w ↦ (G n w,S n w)) atTop id (fun _ ↦ P)
      ((Q : Measure C(T,ℝ)).prod (N : Measure ℝ)) := by
  let μ (n : ℕ) : ProbabilityMeasure (C(T,ℝ)×ℝ) :=
    ⟨P.map (fun w ↦ (G n w,S n w)),by
      let := (hG.forall_aemeasurable n).prodMk (hS.forall_aemeasurable n)
      infer_instance⟩
  let V := Q.prod N
  haveI : IsProbabilityMeasure (V : Measure (C(T,ℝ)×ℝ)) := V.property
  have htG : IsTightMeasureSet (range fun n ↦ P.map (G n)) := by
    apply IsTightMeasureSet.subset (isTightMeasureSet_of_isCompact_closure hG.tendsto.isCompact_insert_range.closure)
    rintro m ⟨n,rfl⟩
    exact ⟨_,Or.inr ⟨n,rfl⟩,rfl⟩
  have htS : IsTightMeasureSet (range fun n ↦ P.map (S n)) := by
    apply IsTightMeasureSet.subset (isTightMeasureSet_of_isCompact_closure hS.tendsto.isCompact_insert_range.closure)
    rintro m ⟨n,rfl⟩
    exact ⟨_,Or.inr ⟨n,rfl⟩,rfl⟩
  have ht : IsTightMeasureSet (range fun n ↦ (μ n : Measure (C(T,ℝ)×ℝ))) := by
    apply IsTightMeasureSet.prodMk
    · apply htG.subset
      rintro m ⟨_,⟨n,rfl⟩,rfl⟩
      refine ⟨n,?_⟩
      symm
      change (P.map _).map Prod.fst=_
      rw [AEMeasurable.map_map_of_aemeasurable measurable_fst.aemeasurable
        ((hG.forall_aemeasurable n).prodMk (hS.forall_aemeasurable n))]
      rfl
    · apply htS.subset
      rintro m ⟨_,⟨n,rfl⟩,rfl⟩
      refine ⟨n,?_⟩
      symm
      change (P.map _).map Prod.snd=_
      rw [AEMeasurable.map_map_of_aemeasurable measurable_snd.aemeasurable
        ((hG.forall_aemeasurable n).prodMk (hS.forall_aemeasurable n))]
      rfl
  let K := closure (range μ)
  have hK : IsCompact K := by
    apply isCompact_closure_of_isTightMeasureSet
    convert ht using 1
    ext m; constructor
    · rintro ⟨_,⟨n,rfl⟩,rfl⟩; exact ⟨n,rfl⟩
    · rintro ⟨n,rfl⟩; exact ⟨μ n,⟨n,rfl⟩,rfl⟩
  have hmem : ∀ᶠ n in atTop, μ n∈K := Eventually.of_forall fun n ↦ subset_closure (mem_range_self n)
  have identify (R : ProbabilityMeasure (C(T,ℝ)×ℝ)) (hR : MapClusterPt R atTop μ) : R=V := by
    have hproj (I : Finset T) (a : I→ℝ) :
        (R : Measure (C(T,ℝ)×ℝ)).map (fun z ↦ (∑ t : I,a t*z.1 t,z.2)) =
        (V : Measure (C(T,ℝ)×ℝ)).map (fun z ↦ (∑ t : I,a t*z.1 t,z.2)) := by
      let g (z : C(T,ℝ)×ℝ) := (∑ t : I,a t*z.1 t,z.2)
      have hg : Continuous g := (continuous_finsetSum (Finset.univ : Finset I) fun t _ ↦
        ((continuous_eval_const (t:T)).comp continuous_fst).const_mul (a t)).prodMk continuous_snd
      let F (p : ProbabilityMeasure (C(T,ℝ)×ℝ)) := p.map g
      have hF : Continuous F := ProbabilityMeasure.continuous_map hg
      have hc := hR.continuousAt_comp hF.continuousAt
      have hh : Tendsto (F ∘ μ) atTop (𝓝 (F V)) := by
        have h := (hp I a).tendsto
        have heq (n : ℕ) : F (μ n) = ⟨P.map (fun w ↦ (∑ t : I,a t*G n w t,S n w)),by let := (hp I a).forall_aemeasurable n; infer_instance⟩ := by
          apply Subtype.ext
          change (P.map _).map g=_
          rw [AEMeasurable.map_map_of_aemeasurable hg.measurable.aemeasurable
            ((hG.forall_aemeasurable n).prodMk (hS.forall_aemeasurable n))]
          rfl
        have heq' : F V = ⟨((Q : Measure C(T,ℝ)).prod (N : Measure ℝ)).map g,by let := hg.measurable.aemeasurable (μ:=(Q : Measure C(T,ℝ)).prod (N : Measure ℝ)); infer_instance⟩ := rfl
        change Tendsto (fun n ↦ F (μ n)) atTop (𝓝 (F V))
        simp_rw [heq,heq']
        exact h
      let l := 𝓝 (F R) ⊓ Filter.map (F ∘ μ) atTop
      let : NeBot l := hc
      exact congrArg (fun p : ProbabilityMeasure (ℝ×ℝ) ↦ (p : Measure (ℝ×ℝ)))
        (tendsto_nhds_unique (f:=id) (show Tendsto id l (𝓝 (F R)) from tendsto_id'.2 inf_le_left)
          (show Tendsto id l (𝓝 (F V)) from tendsto_id'.2 (inf_le_right.trans hh)))
    apply Subtype.ext
    letI : IsProbabilityMeasure (V : Measure (C(T,ℝ)×ℝ)) := V.property
    apply measure_ext_joint (R : Measure (C(T,ℝ)×ℝ)) (V : Measure (C(T,ℝ)×ℝ))
    intro I
    let e (z : C(T,ℝ)×ℝ) : EuclideanSpace ℝ (Option I) :=
      WithLp.toLp 2 (fun i ↦ i.elim z.2 (fun t ↦ z.1 t))
    have he : Measurable e := by
      apply (PiLp.continuous_toLp 2 _).measurable.comp
      apply Measurable.of_eval
      intro j; cases j with
      | none => exact measurable_snd
      | some t => exact (ContinuousMap.measurable_eval (t:T)).comp measurable_fst
    have H : (R : Measure (C(T,ℝ)×ℝ)).map e = (V : Measure (C(T,ℝ)×ℝ)).map e := by
      apply Measure.ext_of_charFun
      funext v
      have hp := hproj I (fun t ↦ v (some t))
      rw [charFun_apply, charFun_apply,integral_map he.aemeasurable (by fun_prop),integral_map he.aemeasurable (by fun_prop)]
      have hf (z : C(T,ℝ)×ℝ) : ⟪e z,v⟫ = (∑ t : I,v (some t)*z.1 t)+v none*z.2 := by
        simp [e,PiLp.inner_apply,Fintype.sum_option,Real.inner_apply,mul_comm,add_comm]
      simp_rw [hf]
      let f (z : ℝ×ℝ) := Complex.exp ((z.1+v none*z.2)*Complex.I)
      have hfm : AEStronglyMeasurable f ((R : Measure (C(T,ℝ)×ℝ)).map
          (fun z ↦ (∑ t : I,v (some t)*z.1 t,z.2))) := by fun_prop
      have hmm : Measurable (fun z : C(T,ℝ)×ℝ ↦ (∑ t : I,v (some t)*z.1 t,z.2)) := by
        exact (continuous_finsetSum (Finset.univ : Finset I) fun t _ ↦ ((continuous_eval_const (t:T)).comp continuous_fst).const_mul _).measurable.prodMk measurable_snd
      have H := congrArg (fun m : Measure (ℝ×ℝ) ↦ ∫ z,f z ∂m) hp
      rw [integral_map hmm.aemeasurable (by fun_prop),integral_map hmm.aemeasurable (by fun_prop)] at H
      simpa [f,Complex.ofReal_add,Complex.ofReal_mul] using H
    let d (x : EuclideanSpace ℝ (Option I)) : (I→ℝ)×ℝ := (fun t ↦ x (some t),x none)
    have hd : Measurable d := by
      unfold d
      exact (Measurable.of_eval fun t : I ↦ (PiLp.continuous_apply 2 (fun _ : Option I ↦ ℝ) (some t)).measurable).prodMk
        (PiLp.continuous_apply 2 (fun _ : Option I ↦ ℝ) none).measurable
    have H' := congrArg (Measure.map d) H
    rw [Measure.map_map hd he,Measure.map_map hd he] at H'
    exact H'
  have hμ := hK.tendsto_nhds_of_unique_mapClusterPt hmem (fun R _ hR ↦ identify R hR)
  refine ⟨fun n ↦ (hG.forall_aemeasurable n).prodMk (hS.forall_aemeasurable n),aemeasurable_id,?_⟩
  have hV : (⟨((Q : Measure C(T,ℝ)).prod (N : Measure ℝ)).map id,inferInstance⟩ : ProbabilityMeasure (C(T,ℝ)×ℝ))=V := by apply Subtype.ext; simp [V]
  rw [hV]
  exact hμ

end Asymptotics.RateupJointFunctional
end
