module
public import Asymptotics.Families.HalfNormalSelectionWidth

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfNormalSelectionReported
open HalfNormalSelectionConfine HalfNormalSelectionRate HalfNormalSelectionWidth
open HalfStudentNormalConfine (Q)
open HalfHeldCrossingRate (toInward toPhysical translatedLaw inward_physical)
open TwoPieceStudentRegular (kernel_even)

theorem selection_neg (s z : ℝ) : selection (-s) (-z)=selection s z := by
  by_cases h : s=1
  · subst s
    norm_num [selection]
  by_cases h' : s= -1
  · subst s
    norm_num [selection]
  have hn : -s≠1 := by intro hh; apply h'; linarith
  have hn' : -s≠ -1 := by intro hh; apply h; linarith
  unfold selection
  rw [ite_eq_right hn,ite_eq_right hn',ite_eq_right h,ite_eq_right h']
  unfold alpha
  rw [abs_neg]
  congr 1
  ring

noncomputable def inwardParam (right : Bool) (e : ℝ) (q : V) : V :=
  WithLp.toLp 2 ![toInward right e (q 0),q 1,if right then q 2 else -(q 2)]

noncomputable def outwardParam (right : Bool) (e : ℝ) (q : V) : V :=
  WithLp.toLp 2 ![toPhysical right e (q 0),q 1,if right then q 2 else -(q 2)]

theorem inward_mem (right : Bool) (e : ℝ) {q : V} (hq : q∈D) : inwardParam right e q∈D := by
  cases right
  · exact ⟨hq.1,by change -(1:ℝ)≤ -(q 2) ∧ -(q 2)≤1; constructor <;> linarith [hq.2.1,hq.2.2]⟩
  · exact hq

theorem outward_mem (right : Bool) (e : ℝ) {q : V} (hq : q∈D) : outwardParam right e q∈D := by
  cases right
  · exact ⟨hq.1,by change -(1:ℝ)≤ -(q 2) ∧ -(q 2)≤1; constructor <;> linarith [hq.2.1,hq.2.2]⟩
  · exact hq

theorem inward_outward (right : Bool) (e : ℝ) (q : V) :
    inwardParam right e (outwardParam right e q)=q := by
  ext i
  cases right <;> fin_cases i <;> simp [inwardParam,outwardParam,inward_physical]

theorem inward_cont (right : Bool) (e : ℝ) : Continuous (inwardParam right e) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  have hc (j : Fin 3) : Continuous (fun q : V ↦ q j) := PiLp.continuous_apply 2 _ j
  cases right <;> fin_cases i <;> simp [toInward,Matrix.cons_val_zero,Matrix.cons_val_succ] <;>
    first | exact hc _ | exact (hc _).sub continuous_const | exact continuous_const.sub (hc _) | exact (hc _).neg

theorem density_inward (right : Bool) (e x : ℝ) (q : V) :
    density (toInward right e x) (inwardParam right e q)=density x q := by
  cases right
  · change 2/q 1*TwoPieceStudentRegular.kernel 0 ((e-x-(e-q 0))/q 1)*
        selection (-q 2) ((e-x-(e-q 0))/q 1)=_
    rw [show e-x-(e-q 0)= -(x-q 0) by ring,neg_div,kernel_even,selection_neg]
    rfl
  · change 2/q 1*TwoPieceStudentRegular.kernel 0 ((x-e-(q 0-e))/q 1)*
        selection (q 2) ((x-e-(q 0-e))/q 1)=_
    rw [show x-e-(q 0-e)=x-q 0 by ring]
    rfl

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def translatedFit {b : ℝ} (right : Bool) (e : ℝ)
    (s : IIDSample P (translatedLaw right e 2 (sqrt 2*b))) (n : ℕ) (ω : Ω) (q : V) :=
  q∈D ∧ ∀ p∈D,(∏ i∈Finset.range n,density (s.obs i ω) p)≤∏ i∈Finset.range n,density (s.obs i ω) q

noncomputable def inwardEstimator (right : Bool) (e : ℝ) (m : EstimatorSequence Ω V) : EstimatorSequence Ω V :=
  ⟨fun n ω ↦ inwardParam right e (m.estimate n ω),fun n ↦ (inward_cont right e).measurable.comp (m.measurable_estimate n)⟩

theorem global_fit_inward {b : ℝ} (right : Bool) (e : ℝ)
    (s : IIDSample P (translatedLaw right e 2 (sqrt 2*b))) (n : ℕ) (ω : Ω) {q : V}
    (hf : translatedFit right e s n ω q) :
    globalFit (HalfNormalMLE.inwardSample right e (sqrt 2*b) s) n ω (inwardParam right e q) := by
  refine ⟨inward_mem right e hf.1,fun p hp ↦ ?_⟩
  have h := hf.2 (outwardParam right e p) (outward_mem right e hp)
  have he (i : ℕ) : (HalfNormalMLE.inwardSample right e (sqrt 2*b) s).obs i ω=toInward right e (s.obs i ω) := rfl
  have hp' (i : ℕ) : density (toInward right e (s.obs i ω)) p=density (s.obs i ω) (outwardParam right e p) := by
    rw [← density_inward right e (s.obs i ω) (outwardParam right e p),inward_outward]
  simp_rw [he,hp',density_inward]
  exact h

/-- Both translated half-normal SN faces: the physical seam and
transition width have the n-rate, and the surviving squared width
has the root-n rate. -/
theorem translated_joint_rate (right : Bool) (e : ℝ) {b : ℝ} (hb : 0<b)
    (s : IIDSample P (translatedLaw right e 2 (sqrt 2*b))) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬translatedFit right e s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    BoundedInProbability P (fun (n:ℕ) ω ↦
      let q := inwardParam right e (m.estimate n ω)
      (((n:ℝ)*q 0,(n:ℝ)*transition q),sqrt n*((q 1)^2-b^2))) := by
  let s' : IIDSample P (Q b) := HalfNormalMLE.inwardSample right e (sqrt 2*b) s
  let m' := inwardEstimator right e m
  have hfit : Tendsto (fun n ↦ P {ω | ¬globalFit s' n ω (m'.estimate n ω)}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun ω hbad hgood ↦ hbad (global_fit_inward right e s n ω hgood))
  exact HalfNormalMLE.tight_prod _ _ (global_edge_rate hb s' m' hfit)
    (boundedInProbability_of_limit (squared_width_limit hb s' m' hfit))

end Sample
#print axioms translated_joint_rate
end Asymptotics.HalfNormalSelectionReported
end
