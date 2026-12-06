module

public import Asymptotics.Families.RateupFunctionalLimit
public import Asymptotics.Families.RateupMixedCLT
import Mathlib.Analysis.InnerProductSpace.ProdL2
import Mathlib.Probability.Distributions.Gaussian.HasGaussianLaw.Independence
import Mathlib.MeasureTheory.Measure.FiniteMeasureProd
import Mathlib.Topology.ContinuousMap.SecondCountableSpace

set_option linter.style.header false
set_option linter.unusedSectionVars false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal Matrix
namespace Asymptotics.HalfVectorFunctional

variable {T : Type*} [MetricSpace T] [CompactSpace T] [DecidableEq T]
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]
  [CompleteSpace E] [SecondCountableTopology E]

/-- Joint finite evaluations determine a path/mark law. -/
theorem measure_ext_joint (μ ν : Measure (C(T,ℝ)×E)) [IsProbabilityMeasure μ] [IsProbabilityMeasure ν]
    (h : ∀ I : Finset T, μ.map (fun z : C(T,ℝ)×E ↦ (I.restrict (z.1:T→ℝ),z.2)) =
      ν.map (fun z : C(T,ℝ)×E ↦ (I.restrict (z.1:T→ℝ),z.2))) : μ=ν := by
  apply Measure.ext_prod
  intro A B hA hB
  let μB := (μ.restrict (Prod.snd ⁻¹' B)).map Prod.fst
  let νB := (ν.restrict (Prod.snd ⁻¹' B)).map Prod.fst
  have he (I : Finset T) : μB.map (fun f : C(T,ℝ) ↦ I.restrict (f:T→ℝ)) =
      νB.map (fun f : C(T,ℝ) ↦ I.restrict (f:T→ℝ)) := by
    ext C hC
    have hg : Measurable (fun f : C(T,ℝ) ↦ I.restrict (f:T→ℝ)) :=
      (continuous_pi fun t : I ↦ continuous_eval_const (t:T)).measurable
    have hgg : Measurable (fun z : C(T,ℝ)×E ↦ (I.restrict (z.1:T→ℝ),z.2)) :=
      (hg.comp measurable_fst).prodMk measurable_snd
    have hh := congrArg (fun m : Measure ((I→ℝ)×E) ↦ m (C×ˢ B)) (h I)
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
theorem joint_functional_limit (G : ℕ→Ω→C(T,ℝ)) (S : ℕ→Ω→E)
    (Q : ProbabilityMeasure C(T,ℝ)) (N : ProbabilityMeasure E)
    (hG : TendstoInDistribution G atTop id (fun _ ↦ P) (Q : Measure C(T,ℝ)))
    (hS : TendstoInDistribution S atTop id (fun _ ↦ P) (N : Measure E))
    (hp : ∀ (I : Finset T) (a : I→ℝ), TendstoInDistribution
      (fun n w ↦ (∑ t : I,a t*G n w t,S n w)) atTop
      (fun z : C(T,ℝ)×E ↦ (∑ t : I,a t*z.1 t,z.2)) (fun _ ↦ P)
      ((Q : Measure C(T,ℝ)).prod (N : Measure E))) :
    TendstoInDistribution (fun n w ↦ (G n w,S n w)) atTop id (fun _ ↦ P)
      ((Q : Measure C(T,ℝ)).prod (N : Measure E)) := by
  let μ (n : ℕ) : ProbabilityMeasure (C(T,ℝ)×E) :=
    ⟨P.map (fun w ↦ (G n w,S n w)),by
      let := (hG.forall_aemeasurable n).prodMk (hS.forall_aemeasurable n)
      infer_instance⟩
  let V := Q.prod N
  haveI : IsProbabilityMeasure (V : Measure (C(T,ℝ)×E)) := V.property
  have htG : IsTightMeasureSet (range fun n ↦ P.map (G n)) := by
    apply IsTightMeasureSet.subset (isTightMeasureSet_of_isCompact_closure hG.tendsto.isCompact_insert_range.closure)
    rintro m ⟨n,rfl⟩
    exact ⟨_,Or.inr ⟨n,rfl⟩,rfl⟩
  have htS : IsTightMeasureSet (range fun n ↦ P.map (S n)) := by
    apply IsTightMeasureSet.subset (isTightMeasureSet_of_isCompact_closure hS.tendsto.isCompact_insert_range.closure)
    rintro m ⟨n,rfl⟩
    exact ⟨_,Or.inr ⟨n,rfl⟩,rfl⟩
  have ht : IsTightMeasureSet (range fun n ↦ (μ n : Measure (C(T,ℝ)×E))) := by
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
  have identify (R : ProbabilityMeasure (C(T,ℝ)×E)) (hR : MapClusterPt R atTop μ) : R=V := by
    have hproj (I : Finset T) (a : I→ℝ) :
        (R : Measure (C(T,ℝ)×E)).map (fun z ↦ (∑ t : I,a t*z.1 t,z.2)) =
        (V : Measure (C(T,ℝ)×E)).map (fun z ↦ (∑ t : I,a t*z.1 t,z.2)) := by
      let g (z : C(T,ℝ)×E) := (∑ t : I,a t*z.1 t,z.2)
      have hg : Continuous g := (continuous_finsetSum (Finset.univ : Finset I) fun t _ ↦
        ((continuous_eval_const (t:T)).comp continuous_fst).const_mul (a t)).prodMk continuous_snd
      let F (p : ProbabilityMeasure (C(T,ℝ)×E)) := p.map g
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
        have heq' : F V = ⟨((Q : Measure C(T,ℝ)).prod (N : Measure E)).map g,by let := hg.measurable.aemeasurable (μ:=(Q : Measure C(T,ℝ)).prod (N : Measure E)); infer_instance⟩ := rfl
        change Tendsto (fun n ↦ F (μ n)) atTop (𝓝 (F V))
        simp_rw [heq,heq']
        exact h
      let l := 𝓝 (F R) ⊓ Filter.map (F ∘ μ) atTop
      let : NeBot l := hc
      exact congrArg (fun p : ProbabilityMeasure (ℝ×E) ↦ (p : Measure (ℝ×E)))
        (tendsto_nhds_unique (f:=id) (show Tendsto id l (𝓝 (F R)) from tendsto_id'.2 inf_le_left)
          (show Tendsto id l (𝓝 (F V)) from tendsto_id'.2 (inf_le_right.trans hh)))
    apply Subtype.ext
    letI : IsProbabilityMeasure (V : Measure (C(T,ℝ)×E)) := V.property
    apply measure_ext_joint (R : Measure (C(T,ℝ)×E)) (V : Measure (C(T,ℝ)×E))
    intro I
    let e (z : C(T,ℝ)×E) : WithLp 2 (EuclideanSpace ℝ I × E) :=
      WithLp.toLp 2 (WithLp.toLp 2 (fun t ↦ z.1 t),z.2)
    have he : Measurable e := by
      apply (WithLp.prod_continuous_toLp 2 _ _).measurable.comp
      exact (((PiLp.continuous_toLp 2 _).measurable.comp
        (Measurable.of_eval fun t : I ↦ (ContinuousMap.measurable_eval (t:T)).comp measurable_fst))).prodMk measurable_snd
    have H : (R : Measure (C(T,ℝ)×E)).map e = (V : Measure (C(T,ℝ)×E)).map e := by
      apply Measure.ext_of_charFun
      funext v
      have hp := hproj I (fun t ↦ (WithLp.ofLp v).1 t)
      rw [charFun_apply, charFun_apply,integral_map he.aemeasurable (by fun_prop),integral_map he.aemeasurable (by fun_prop)]
      have hf (z : C(T,ℝ)×E) : ⟪e z,v⟫ = (∑ t : I,(WithLp.ofLp v).1 t*z.1 t)+⟪z.2,(WithLp.ofLp v).2⟫ := by
        simp [e,WithLp.prod_inner_apply,PiLp.inner_apply,Real.inner_apply,mul_comm]
      simp_rw [hf]
      let f (z : ℝ×E) := Complex.exp ((z.1+⟪z.2,(WithLp.ofLp v).2⟫)*Complex.I)
      have hmm : Measurable (fun z : C(T,ℝ)×E ↦ (∑ t : I,(WithLp.ofLp v).1 t*z.1 t,z.2)) := by
        exact (continuous_finsetSum (Finset.univ : Finset I) fun t _ ↦ ((continuous_eval_const (t:T)).comp continuous_fst).const_mul _).measurable.prodMk measurable_snd
      have H := congrArg (fun m : Measure (ℝ×E) ↦ ∫ z,f z ∂m) hp
      rw [integral_map hmm.aemeasurable (by fun_prop),integral_map hmm.aemeasurable (by fun_prop)] at H
      simpa [f,Complex.ofReal_add] using H
    let d (x : WithLp 2 (EuclideanSpace ℝ I × E)) : (I→ℝ)×E :=
      (fun t ↦ (WithLp.ofLp x).1 t,(WithLp.ofLp x).2)
    have hd : Measurable d := by
      exact ((Measurable.of_eval fun t : I ↦ (PiLp.continuous_apply 2 _ t).measurable.comp measurable_fst).prodMk measurable_snd).comp
        (WithLp.prod_continuous_ofLp 2 _ _).measurable
    have H' := congrArg (Measure.map d) H
    rw [Measure.map_map hd he,Measure.map_map hd he] at H'
    exact H'
  have hμ := hK.tendsto_nhds_of_unique_mapClusterPt hmem (fun R _ hR ↦ identify R hR)
  refine ⟨fun n ↦ (hG.forall_aemeasurable n).prodMk (hS.forall_aemeasurable n),aemeasurable_id,?_⟩
  have hV : (⟨((Q : Measure C(T,ℝ)).prod (N : Measure E)).map id,inferInstance⟩ : ProbabilityMeasure (C(T,ℝ)×E))=V := by apply Subtype.ext; simp [V]
  rw [hV]
  exact hμ

#print axioms joint_functional_limit
end Asymptotics.HalfVectorFunctional
end
