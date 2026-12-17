module
public import Asymptotics.Families.HalfFaceMixed
public import Mathlib.Analysis.InnerProductSpace.ProdL2
public import Asymptotics.Families.RateupJointFunctional
import all Asymptotics.Threshold.JumpJoint
import Mathlib.MeasureTheory.Measure.LevyConvergence

set_option linter.style.header false
set_option linter.unusedSectionVars false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal
namespace Asymptotics.HalfFaceJointLaw

variable {ν : Measure ℝ} [IsProbabilityMeasure ν]
  {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]
  [CompleteSpace E] [SecondCountableTopology E]

noncomputable def markedSum (s : IIDSample P ν) (F : ℕ→ℝ→ℝ) (n : ℕ) (w : Ω) :=
  ∑ i : Fin n,F n (s.obs i w)

theorem phase_prod (s : IIDSample P ν) (F : ℕ→ℝ→ℝ) (n : ℕ) (w : Ω) (t : ℝ) :
    (∏ i : Fin n, Complex.exp ((↑(t*F n (s.obs i w)):ℂ)*Complex.I)) =
    Complex.exp ((↑(t*markedSum s F n w):ℂ)*Complex.I) := by
  simp only [markedSum,← Complex.exp_sum,Finset.mul_sum,Complex.ofReal_sum,Finset.sum_mul]

/-- A one-observation characteristic function comparison suffices for
joint convergence to the independent product of two marginal limits. -/
theorem joint_of_mixed (s : IIDSample P ν) (F : ℕ → ℝ → ℝ) (hF : ∀ n, Measurable (F n))
    {S : ℝ → E} (hs : Measurable S)
    (hmix : ∀ (a : ℝ) (u : E),
      let A := fun n x ↦ Complex.exp ((↑(a * F n x) : ℂ) * Complex.I)
      let B := HalfFaceMixed.scoreChar u S
      Tendsto (fun n : ℕ ↦ ‖(∫ x, A n x * B n x ∂ν)^n -
        (∫ x, A n x ∂ν)^n * (∫ x, B n x ∂ν)^n‖) atTop (𝓝 0))
    {Q : Measure ℝ} [IsProbabilityMeasure Q] {N : Measure E} [IsProbabilityMeasure N]
    (hX : TendstoInDistribution (markedSum s F) atTop id (fun _ ↦ P) Q)
    (hY : TendstoInDistribution (normalizedScore s S) atTop id (fun _ ↦ P) N) :
    TendstoInDistribution (fun n w ↦ (markedSum s F n w,normalizedScore s S n w)) atTop
      id (fun _ ↦ P) (Q.prod N) := by
  let X := markedSum s F
  let Y := normalizedScore s S
  let Z (n : ℕ) (w : Ω) : WithLp 2 (ℝ×E) := WithLp.toLp 2 (X n w,Y n w)
  let H : ℝ×E→WithLp 2 (ℝ×E) := WithLp.toLp 2
  have hH : Continuous H := WithLp.prod_continuous_toLp 2 ℝ E
  have hZ (n : ℕ) : AEMeasurable (Z n) P := hH.measurable.comp_aemeasurable
    ((hX.forall_aemeasurable n).prodMk (hY.forall_aemeasurable n))
  have hlim : TendstoInDistribution Z atTop H (fun _ ↦ P) (Q.prod N) := by
    apply TendstoInDistribution.of_tendsto_charFun hZ hH.measurable.aemeasurable
    intro t
    let a := (WithLp.ofLp t).1
    let u := (WithLp.ofLp t).2
    let A (n : ℕ) (x : ℝ) := Complex.exp ((↑(a*F n x):ℂ)*Complex.I)
    have hA (n : ℕ) : Measurable (A n) := by unfold A; fun_prop
    have Hmix := hmix a u
    change Tendsto (fun n : ℕ ↦ ‖(∫ x, A n x * HalfFaceMixed.scoreChar u S n x ∂ν)^n -
      (∫ x, A n x ∂ν)^n * (∫ x, HalfFaceMixed.scoreChar u S n x ∂ν)^n‖) atTop (𝓝 0) at Hmix
    have hAchar (n : ℕ) : (∫ x,A n x ∂ν)^n=charFun (P.map (X n)) a := by
      rw [← HalfFaceMixed.iid_product s _ (hA n) n,charFun_apply_real,
        integral_map (hX.forall_aemeasurable n) (by fun_prop)]
      simp_rw [show ∀ w, (∏ i : Fin n,A n (s.obs i w)) =
          Complex.exp ((↑(a*X n w):ℂ)*Complex.I) from fun w ↦ phase_prod s F n w a,
        Complex.ofReal_mul]
      rfl
    have hBchar (n : ℕ) : (∫ x,HalfFaceMixed.scoreChar u S n x ∂ν)^n=charFun (P.map (Y n)) u := by
      rw [charFun_apply,integral_map (hY.forall_aemeasurable n) (by fun_prop)]
      exact Threshold.scoreChar_unrestricted s u hs n
    have hJchar (n : ℕ) : (∫ x,A n x*HalfFaceMixed.scoreChar u S n x ∂ν)^n=
        charFun (P.map (Z n)) t := by
      rw [← HalfFaceMixed.iid_product s (fun x ↦ A n x*HalfFaceMixed.scoreChar u S n x)
        ((hA n).mul (Threshold.scoreChar_measurable u hs n)) n,
        charFun_apply,integral_map (hZ n) (by fun_prop)]
      simp_rw [Finset.prod_mul_distrib,show ∀ w, (∏ i : Fin n,A n (s.obs i w)) =
          Complex.exp ((↑(a*X n w):ℂ)*Complex.I) from fun w ↦ phase_prod s F n w a,
        show ∀ w, (∏ i : Fin n,HalfFaceMixed.scoreChar u S n (s.obs i w)) =
          Complex.exp ((↑⟪Y n w,u⟫:ℂ)*Complex.I) from Threshold.scoreChar_prod s u S n,
        ← Complex.exp_add]
      apply integral_congr_ae
      exact ae_of_all _ fun w ↦ by
        change Complex.exp ((↑(a*X n w):ℂ)*Complex.I+(↑⟪Y n w,u⟫:ℂ)*Complex.I) = Complex.exp ((↑⟪Z n w,t⟫:ℂ)*Complex.I)
        rw [show ⟪Z n w,t⟫=a*X n w+⟪Y n w,u⟫ by
          rw [WithLp.prod_inner_apply]
          simp [Z,a,u]]
        push_cast
        congr 1
        ring
    simp_rw [hJchar,hAchar,hBchar] at Hmix
    have h1 := hX.tendsto_charFun a
    have h2 := hY.tendsto_charFun u
    rw [Measure.map_id] at h1 h2
    have hm := h1.mul h2
    have hd := tendsto_zero_iff_norm_tendsto_zero.mpr Hmix
    have htarget : charFun ((Q.prod N).map H) t=charFun Q a*charFun N u := charFun_prod t
    rw [htarget]
    convert hd.add hm using 1
    · funext n; ring
    · simp
  have hback : Continuous (@WithLp.ofLp 2 (ℝ×E)) := WithLp.prod_continuous_ofLp 2 ℝ E
  exact hlim.continuous_comp hback

/-- Joint distributional coupling of an arbitrary signed finite-window
marked sum and a finite-dimensional root-n bulk score. It uses only the
two marginal weak limits, not joint convergence, atom-free edge laws or
a CLT for the edge process. -/
theorem joint_limit {c D : ℝ} (edge : Edge.EdgeLaw ν c 1) (hD : 0 < D)
    (s : IIDSample P ν) (F : ℕ → ℝ → ℝ) (hF : ∀ n, Measurable (F n))
    (hz : ∀ (n : ℕ) (x : ℝ), D / (n : ℝ) < x → F n x = 0)
    {S : ℝ → E} (hs : Measurable S) (hS : MemLp S 2 ν)
    {Q : Measure ℝ} [IsProbabilityMeasure Q] {N : Measure E} [IsProbabilityMeasure N]
    (hX : TendstoInDistribution (markedSum s F) atTop id (fun _ ↦ P) Q)
    (hY : TendstoInDistribution (normalizedScore s S) atTop id (fun _ ↦ P) N) :
    TendstoInDistribution (fun n w ↦ (markedSum s F n w,normalizedScore s S n w)) atTop
      id (fun _ ↦ P) (Q.prod N) := by
  refine joint_of_mixed s F hF hs ?_ hX hY
  intro a u A
  apply HalfFaceMixed.mixed_product edge hD hs hS u A
  · intro n
    unfold A
    fun_prop
  · intro n x
    simp [A,Complex.norm_exp]
  · intro n x hx
    simp [A,hz n x hx]

section Functional
variable {T : Type*} [MetricSpace T] [CompactSpace T] [DecidableEq T]

noncomputable def samplePath (s : IIDSample P ν) (f : ℕ→ℝ→C(T,ℝ)) (n : ℕ) (w : Ω) :
    C(T,ℝ) := ∑ i : Fin n,f n (s.obs i w)

/-- Compact path coupling for a real bulk score. Marginal path convergence
is a separate obligation, but no joint finite-evaluation limit needs to
be supplied: it follows from the rare-window characteristic bound. -/
theorem functional_coupling {c D : ℝ} (edge : Edge.EdgeLaw ν c 1) (hD : 0<D)
    (s : IIDSample P ν) (f : ℕ→ℝ→C(T,ℝ)) (hf : ∀ n t,Measurable (fun x ↦ f n x t))
    (hz : ∀ (n : ℕ) (x : ℝ), D/(n:ℝ)<x → f n x=0)
    {S : ℝ→ℝ} (hs : Measurable S) (hS : MemLp S 2 ν)
    (Q : ProbabilityMeasure C(T,ℝ)) (N : ProbabilityMeasure ℝ)
    (hG : TendstoInDistribution (samplePath s f) atTop id (fun _ ↦ P) (Q : Measure C(T,ℝ)))
    (hY : TendstoInDistribution (normalizedScore s S) atTop id (fun _ ↦ P) (N : Measure ℝ)) :
    TendstoInDistribution (fun n w ↦ (samplePath s f n w,normalizedScore s S n w)) atTop
      id (fun _ ↦ P) ((Q : Measure C(T,ℝ)).prod (N : Measure ℝ)) := by
  apply RateupJointFunctional.joint_functional_limit _ _ Q N hG hY
  intro I a
  let F (n : ℕ) (x : ℝ) := ∑ t : I,a t*f n x t
  let g (p : C(T,ℝ)) := ∑ t : I,a t*p t
  have hg : Continuous g := continuous_finsetSum _ fun t _ ↦ (continuous_eval_const (t:T)).const_mul _
  have hm (n : ℕ) : Measurable (F n) :=
    Finset.measurable_sum _ fun t _ ↦ (hf n t).const_mul _
  have hzero (n : ℕ) (x : ℝ) (hx : D/(n:ℝ)<x) : F n x=0 := by simp [F,hz n x hx]
  have he (n : ℕ) (w : Ω) : markedSum s F n w=g (samplePath s f n w) := by
    unfold markedSum samplePath F g
    simp_rw [ContinuousMap.sum_apply,Finset.mul_sum]
    exact Finset.sum_comm
  have hQ : TendstoInDistribution (markedSum s F) atTop id (fun _ ↦ P) ((Q : Measure C(T,ℝ)).map g) := by
    have h := hG.continuous_comp hg
    refine ⟨fun n ↦ (h.forall_aemeasurable n).congr (ae_of_all _ fun w ↦ (he n w).symm), measurable_id.aemeasurable, ?_⟩
    have htarget : (⟨((Q:Measure C(T,ℝ)).map g).map id,inferInstance⟩ : ProbabilityMeasure ℝ) =
      ⟨(Q : Measure C(T,ℝ)).map (g ∘ id),inferInstance⟩ := by apply Subtype.ext; simp
    rw [htarget]
    apply h.tendsto.congr
    intro n
    apply Subtype.ext
    exact Measure.map_congr (ae_of_all _ fun w ↦ (he n w).symm)
  let _ : IsProbabilityMeasure ((Q:Measure C(T,ℝ)).map g) := (Measure.isProbabilityMeasure_map_iff hg.measurable.aemeasurable).mpr inferInstance
  have h := joint_limit edge hD s F hm hzero hs hS hQ hY
  have hmap : (((Q : Measure C(T,ℝ)).prod (N : Measure ℝ)).map
      (fun z : C(T,ℝ)×ℝ ↦ (g z.1,z.2))) =
      ((Q : Measure C(T,ℝ)).map g).prod (N : Measure ℝ) := by
    change ((Q : Measure C(T,ℝ)).prod (N : Measure ℝ)).map (Prod.map g id)=_
    rw [← Measure.map_prod_map _ _ hg.measurable measurable_id,Measure.map_id]
  refine ⟨fun n ↦ (h.forall_aemeasurable n).congr (ae_of_all _ fun w ↦ ?_), (hg.measurable.comp measurable_fst |>.prodMk measurable_snd).aemeasurable, ?_⟩
  · exact congrArg (fun z : ℝ ↦ (z,normalizedScore s S n w)) (he n w)
  · have htarget : (⟨((Q : Measure C(T,ℝ)).prod (N : Measure ℝ)).map (fun z : C(T,ℝ)×ℝ ↦ (g z.1,z.2)),inferInstance⟩ : ProbabilityMeasure (ℝ×ℝ))=
        ⟨(((Q : Measure C(T,ℝ)).map g).prod (N : Measure ℝ)).map id,inferInstance⟩ := by
      apply Subtype.ext
      change ((Q : Measure C(T,ℝ)).prod (N : Measure ℝ)).map (fun z : C(T,ℝ)×ℝ ↦ (g z.1,z.2)) = (((Q : Measure C(T,ℝ)).map g).prod (N : Measure ℝ)).map id
      rw [Measure.map_id]
      exact hmap
    rw [htarget]
    apply h.tendsto.congr'
    exact Eventually.of_forall fun n ↦ Subtype.ext (Measure.map_congr (ae_of_all _ fun w ↦
      congrArg (fun z : ℝ ↦ (z,normalizedScore s S n w)) (he n w)))
end Functional

#print axioms functional_coupling
#print axioms joint_limit
end Asymptotics.HalfFaceJointLaw
end
