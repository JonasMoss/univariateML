module

public import Asymptotics.Families.FacePeeling

set_option linter.style.header false

/-! # Joint limit of nested fits under one relative expansion

A single relative likelihood expansion controls both fits, including
their dependence on the score. The output keeps the two maximizers
and the two negative log gains. Their difference gives the likelihood
ratio against the optimized null.

## Deviations

The parameter sets must be convex, but the sample likelihood need
not be concave. Both fits must be consistent at the common truth.
Weak convergence alone does not give exact selection.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.Face
noncomputable section

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]
  {Ω Ω' X : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω'] [MeasurableSpace X]
  {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
  {ν : Measure X} {s : IIDSample P ν} {ℓ : X → E → ℝ} {D F : Set E} {p : E}
  {J : E →L[ℝ] E} {U : ℕ → Ω → E} {Z : Ω' → E}

omit [IsProbabilityMeasure P] in
private theorem pair_small {A B : Type*} [NormedAddCommGroup A] [NormedAddCommGroup B]
    {a : ℕ → Ω → A} {b : ℕ → Ω → B}
    (ha : TendstoInMeasure P a atTop (fun _ ↦ 0))
    (hb : TendstoInMeasure P b atTop (fun _ ↦ 0)) :
    TendstoInMeasure P (fun n ω ↦ (a n ω,b n ω)) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm] at ha hb ⊢
  intro ε he
  have h := (ha ε he).add (hb ε he)
  simp only [sub_zero,zero_add] at h ⊢
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h
    (fun _ ↦ bot_le) (fun n ↦ ?_)
  simp only [Prod.norm_def,le_max_iff,Set.ofPred_or]
  exact measure_union_le _ _

def fitPair (s : IIDSample P ν) (ℓ : X → E → ℝ) (p : E)
    (m : EstimatorSequence Ω E) (n : ℕ) (ω : Ω) :=
  (rootNError m.estimate p n ω,
    sampleLogLikelihood s ℓ n ω p - sampleLogLikelihood s ℓ n ω (m.estimate n ω))

def conePair (D : Set E) (hp : p ∈ D) (H : Information J) (z : E) :=
  let a := argmax (C := tangent D p) isClosed_closure (zero_mem_tangent D p hp) H z
  (a,criterion J z a)

theorem conePair_cont (hd : Convex ℝ D) (hp : p ∈ D) (H : Information J) :
    Continuous (conePair D hp H) := by
  have hb := (argmax_lipschitz isClosed_closure (tangent_convex D p hd hp)
    (zero_mem_tangent D p hp) H).continuous
  exact hb.prodMk ((continuous_criterion J).comp (continuous_id.prodMk hb))

theorem fitPair_error (hd : Convex ℝ D) (hp : p ∈ D) (H : Information J)
    (hU : BoundedInProbability P U)
    (he : RelativePeeling P (localDomain D p) (contrast s ℓ p) J U)
    (m : EstimatorSequence Ω E) (hm : MaximizesInProbability s ℓ D m)
    (hc : Consistent P m.estimate p) :
    TendstoInMeasure P (fun n ω ↦ fitPair s ℓ p m n ω - conePair D hp H (U n ω))
      atTop (fun _ ↦ 0) := by
  obtain ⟨hx,hv⟩ := Face.compare isClosed_closure (tangent_convex D p hd hp)
    (zero_mem_tangent D p hp) H (local_subset_tangent D p)
    (recovers_closure_iUnion (localDomain_mono D p hd hp)) hU (uniform_of_peeling he)
    (minimizes_local hm) (bounded_of_peeling hp H hU he m hm hc)
  apply (pair_small hx hv).congr' ?_ EventuallyEq.rfl
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  exact ae_of_all P fun ω ↦ by
    have heq : localMap p n (rootNError m.estimate p n ω) = m.estimate n ω := by
      rw [localMap_apply,rootNError,← scale_eq hn,smul_smul,inv_mul_cancel₀ (scale_pos n).ne',
        one_smul,add_comm,sub_add_cancel]
    simp only [contrast,heq]
    rfl

theorem peeling_nested (hd : Convex ℝ D) (hf : Convex ℝ F) (hsub : F ⊆ D)
    (hp : p ∈ D) (hq : p ∈ F) (H : Information J)
    (hu : TendstoInDistribution U atTop Z (fun _ ↦ P) Q)
    (he : RelativePeeling P (localDomain D p) (contrast s ℓ p) J U)
    (m r : EstimatorSequence Ω E)
    (hm : MaximizesInProbability s ℓ D m) (hr : MaximizesInProbability s ℓ F r)
    (hmc : Consistent P m.estimate p) (hrc : Consistent P r.estimate p)
    (hmeas : ∀ a : EstimatorSequence Ω E, ∀ n,
      AEMeasurable (fun ω ↦ sampleLogLikelihood s ℓ n ω (a.estimate n ω)) P)
    (ht : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood s ℓ n ω p) P) :
    TendstoInDistribution (fun n ω ↦ (U n ω,fitPair s ℓ p m n ω,fitPair s ℓ p r n ω)) atTop
      (fun ω ↦ (Z ω,conePair D hp H (Z ω),conePair F hq H (Z ω))) (fun _ ↦ P) Q := by
  have he' : RelativePeeling P (localDomain F p) (contrast s ℓ p) J U := by
    intro ε hε η hη
    obtain ⟨ρ,hρ,h⟩ := he ε hε η hη
    refine ⟨ρ,hρ,?_⟩
    filter_upwards [h] with n hn
    refine lt_of_le_of_lt (measure_mono ?_) hn
    rintro ω ⟨u,hu',hw⟩
    exact ⟨u,hsub hu',hw⟩
  have hb := boundedInProbability_of_limit hu
  have herr := pair_small (fitPair_error hd hp H hb he m hm hmc)
    (fitPair_error hf hq H hb he' r hr hrc)
  have ha (a : EstimatorSequence Ω E) (n : ℕ) : AEMeasurable (fitPair s ℓ p a n) P :=
    (((a.measurable_estimate n).sub_const p).aemeasurable.const_smul _).prodMk
      ((ht n).sub (hmeas a n))
  have hl := hu.continuous_comp (continuous_id.prodMk
    ((conePair_cont hd hp H).prodMk (conePair_cont hf hq H)))
  refine limit_of_sub_tendstoInMeasure hl (fun n ↦
    (hu.forall_aemeasurable n).prodMk ((ha m n).prodMk (ha r n))) ?_
  have hz : TendstoInMeasure P (fun _ : ℕ ↦ fun _ ↦ (0 : E)) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  simp only [Function.comp_apply,id_eq,Prod.mk_sub_mk,sub_self]
  exact pair_small hz herr

end
end Asymptotics.Face
end
