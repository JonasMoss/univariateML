module
public import Asymptotics.Families.HalfStudentNormalBulk

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfStudentNormalReported
open HalfStudentNormalConfine HalfStudentNormalRate HalfStudentNormalBulk
open TwoPieceStudentRegular (V kernel_even)
open HalfHeldCrossingRate (toInward toPhysical translatedLaw inward_physical)

noncomputable def inwardParam (right : Bool) (e : ℝ) (q : V) : V :=
  WithLp.toLp 2 ![toInward right e (q 0),if right then q 1 else q 2,
    if right then q 2 else q 1,q 3]

noncomputable def outwardParam (right : Bool) (e : ℝ) (q : V) : V :=
  WithLp.toLp 2 ![toPhysical right e (q 0),if right then q 1 else q 2,
    if right then q 2 else q 1,q 3]

theorem inward_mem (right : Bool) (e : ℝ) {q : V} (hq : q∈D) :
    inwardParam right e q∈D := by
  cases right
  · exact ⟨hq.2.1,hq.1,by simpa [inwardParam,add_comm] using hq.2.2.1,hq.2.2.2⟩
  · exact hq

theorem outward_mem (right : Bool) (e : ℝ) {q : V} (hq : q∈D) :
    outwardParam right e q∈D := by
  cases right
  · exact ⟨hq.2.1,hq.1,by simpa [outwardParam,add_comm] using hq.2.2.1,hq.2.2.2⟩
  · exact hq

theorem inward_outward (right : Bool) (e : ℝ) (q : V) :
    inwardParam right e (outwardParam right e q)=q := by
  ext i
  cases right <;> fin_cases i <;> simp [inwardParam,outwardParam,inward_physical]

theorem inward_cont (right : Bool) (e : ℝ) : Continuous (inwardParam right e) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  have hc (j : Fin 4) : Continuous (fun q : V ↦ q j) := PiLp.continuous_apply 2 _ j
  cases right <;> fin_cases i <;> simp [toInward,Matrix.cons_val_zero,Matrix.cons_val_succ] <;>
    first | exact hc _ | exact (hc _).sub continuous_const | exact continuous_const.sub (hc _)

theorem density_inward (right : Bool) (e x : ℝ) (q : V) :
    density (toInward right e x) (inwardParam right e q)=density x q := by
  cases right
  · unfold density side inwardParam
    simp [toInward,show e-x<e-q 0 ↔ q 0<x by constructor <;> intro h <;> linarith,show e-q 0<e-x ↔ x<q 0 by constructor <;> intro h <;> linarith,
      show e-x-(e-q 0)= -(x-q 0) by ring,neg_div,kernel_even,add_comm (q 2) (q 1)]
    have hK (a : ℝ) : TwoPieceStudentRegular.kernel (q 3) ((q 0-x)/a)=TwoPieceStudentRegular.kernel (q 3) ((x-q 0)/a) := by
      rw [show (q 0-x)/a= -((x-q 0)/a) by ring,kernel_even]
    by_cases h : x<q 0
    · simp [h,not_lt_of_ge h.le,hK]
    · by_cases h' : q 0<x
      · simp [h,h',hK]
      · simp [h,h']
  · unfold density side inwardParam
    simp [toInward,show x-e<q 0-e ↔ x<q 0 by constructor <;> intro h <;> linarith,show q 0-e<x-e ↔ q 0<x by constructor <;> intro h <;> linarith,
      show x-e-(q 0-e)=x-q 0 by ring]

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def translatedFit {b : ℝ} (right : Bool) (e : ℝ)
    (s : IIDSample P (translatedLaw right e 2 (sqrt 2*b))) (n : ℕ) (ω : Ω) (q : V) :=
  q∈D ∧ ∀ p∈D,(∏ i∈Finset.range n,density (s.obs i ω) p)≤∏ i∈Finset.range n,density (s.obs i ω) q

noncomputable def inwardEstimator (right : Bool) (e : ℝ) (m : EstimatorSequence Ω V) :
    EstimatorSequence Ω V where
  estimate := fun n ω ↦ inwardParam right e (m.estimate n ω)
  measurable_estimate := fun n ↦ (inward_cont right e).measurable.comp (m.measurable_estimate n)

theorem global_fit_inward {b : ℝ} (right : Bool) (e : ℝ)
    (s : IIDSample P (translatedLaw right e 2 (sqrt 2*b))) (n : ℕ) (ω : Ω) {q : V}
    (hf : translatedFit right e s n ω q) :
    globalFit (HalfNormalMLE.inwardSample right e (sqrt 2*b) s) n ω (inwardParam right e q) := by
  refine ⟨inward_mem right e hf.1,fun p hp ↦ ?_⟩
  have h := hf.2 (outwardParam right e p) (outward_mem right e hp)
  have he (i : ℕ) : (HalfNormalMLE.inwardSample right e (sqrt 2*b) s).obs i ω=toInward right e (s.obs i ω) := rfl
  have hp' (i : ℕ) : density (toInward right e (s.obs i ω)) p=density (s.obs i ω) (outwardParam right e p) :=
    (by rw [inward_outward] : density (toInward right e (s.obs i ω)) p=density (toInward right e (s.obs i ω)) (inwardParam right e (outwardParam right e p))).trans (density_inward right e _ _)
  simp_rw [he,hp',density_inward]
  exact h

/-- Global rates in the physical inward chart for all-free SSTD
at either translated half-normal truth. The coordinate u is
b²/r²−1, a smooth invertible width coordinate at r=b. -/
theorem translated_joint_rate (right : Bool) (e : ℝ) {b : ℝ} (hb : 0<b)
    (s : IIDSample P (translatedLaw right e 2 (sqrt 2*b))) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬translatedFit right e s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    BoundedInProbability P (fun (n:ℕ) ω ↦
      let q := inwardParam right e (m.estimate n ω)
      (((n:ℝ)*q 0,(n:ℝ)*q 1),(sqrt n*uCoord b q,sqrt n*q 3))) := by
  let s' : IIDSample P (Q b) := HalfNormalMLE.inwardSample right e (sqrt 2*b) s
  let m' := inwardEstimator right e m
  have hfit : Tendsto (fun n ↦ P {ω | ¬globalFit s' n ω (m'.estimate n ω)}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    exact measure_mono (fun ω hbad hgood ↦ hbad (global_fit_inward right e s n ω hgood))
  exact HalfNormalMLE.tight_prod _ _ (global_edge_rate hb s' m' hfit) (global_bulk_rate hb s' m' hfit)

end Sample
#print axioms translated_joint_rate
end Asymptotics.HalfStudentNormalReported
end
