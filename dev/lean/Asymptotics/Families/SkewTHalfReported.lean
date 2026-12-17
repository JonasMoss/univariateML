module

public import Asymptotics.Families.SkewTHalfAttainment
public import Asymptotics.Families.HalfStudentFiniteHeldDrift

set_option linter.style.header false

/-! # Translated and reflected skew-t likelihoods

Reflection switches the signs of the location displacement and compactified
slant while preserving width and inverse degrees of freedom.

## Deviations

The fitted degrees of freedom are at least one. Both hard slants use the
inclusive convention at the join.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SkewTHalfReported
open HalfSkewStudentConfine SkewTHalfAttainment
open HalfNormalSelectionConfine (alpha)
open HalfStudentFiniteTruth (Q)
open HalfHeldCrossingRate (toInward toPhysical inward_physical)
open TwoPieceStudentRegular (V kernel_even)

theorem selection_neg (s t z : ℝ) : selection (-s) t (-z)=selection s t z := by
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
  rw [abs_neg, neg_sq]
  congr 1
  ring

noncomputable def inwardParam (right : Bool) (e : ℝ) (q : V) : V :=
  WithLp.toLp 2 ![toInward right e (q 0),q 1,if right then q 2 else -(q 2),q 3]

noncomputable def outwardParam (right : Bool) (e : ℝ) (q : V) : V :=
  WithLp.toLp 2 ![toPhysical right e (q 0),q 1,if right then q 2 else -(q 2),q 3]

theorem inward_mem (right : Bool) (e : ℝ) {q : V} (hq : q ∈ D) : inwardParam right e q ∈ D := by
  cases right
  · refine ⟨hq.1, ?_, hq.2.2⟩
    change -(1 : ℝ) ≤ -(q 2) ∧ -(q 2) ≤ 1
    constructor <;> linarith [hq.2.1.1, hq.2.1.2]
  · exact hq

theorem outward_mem (right : Bool) (e : ℝ) {q : V} (hq : q ∈ D) : outwardParam right e q ∈ D := by
  cases right
  · refine ⟨hq.1, ?_, hq.2.2⟩
    change -(1 : ℝ) ≤ -(q 2) ∧ -(q 2) ≤ 1
    constructor <;> linarith [hq.2.1.1, hq.2.1.2]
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
  cases right <;> fin_cases i
  · exact continuous_const.sub (hc 0)
  · exact hc 1
  · exact (hc 2).neg
  · exact hc 3
  · exact (hc 0).sub continuous_const
  · exact hc 1
  · exact hc 2
  · exact hc 3

theorem density_inward (right : Bool) (e x : ℝ) (q : V) :
    density (toInward right e x) (inwardParam right e q)=density x q := by
  cases right
  · change 2/q 1*TwoPieceStudentRegular.kernel (q 3) ((e-x-(e-q 0))/q 1)*
        selection (-q 2) (q 3) ((e-x-(e-q 0))/q 1)=_
    rw [show e-x-(e-q 0)= -(x-q 0) by ring,neg_div,kernel_even,selection_neg]
    rfl
  · change 2/q 1*TwoPieceStudentRegular.kernel (q 3) ((x-e-(q 0-e))/q 1)*
        selection (q 2) (q 3) ((x-e-(q 0-e))/q 1)=_
    rw [show x-e-(q 0-e)=x-q 0 by ring]
    rfl

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

noncomputable abbrev translatedLaw := HalfStudentFiniteHeldDrift.translatedLaw

noncomputable abbrev inwardSample (right : Bool) (e : ℝ) {b t : ℝ}
    (s : IIDSample P (translatedLaw right e b t)) : IIDSample P (Q b t) :=
  HalfStudentFiniteHeldDrift.inwardSample right e s

noncomputable def translatedFit {b t : ℝ} (right : Bool) (e : ℝ)
    (s : IIDSample P (translatedLaw right e b t)) (n : ℕ) (ω : Ω) (q : V) :=
  q ∈ D ∧ ∀ p ∈ D, (∏ i ∈ Finset.range n, density (s.obs i ω) p) ≤
    ∏ i ∈ Finset.range n, density (s.obs i ω) q

noncomputable def inwardEstimator (right : Bool) (e : ℝ) (m : EstimatorSequence Ω V) :
    EstimatorSequence Ω V :=
  ⟨fun n ω ↦ inwardParam right e (m.estimate n ω),
    fun n ↦ (inward_cont right e).measurable.comp (m.measurable_estimate n)⟩

theorem global_fit_inward {b t : ℝ} (right : Bool) (e : ℝ)
    (s : IIDSample P (translatedLaw right e b t)) (n : ℕ) (ω : Ω) {q : V}
    (hf : translatedFit right e s n ω q) :
    globalFit (inwardSample right e s) n ω (inwardParam right e q) := by
  refine ⟨inward_mem right e hf.1,fun p hp ↦ ?_⟩
  have h := hf.2 (outwardParam right e p) (outward_mem right e hp)
  have he (i : ℕ) : (inwardSample right e s).obs i ω=toInward right e (s.obs i ω) := rfl
  have hp' (i : ℕ) : density (toInward right e (s.obs i ω)) p =
      density (s.obs i ω) (outwardParam right e p) := by
    rw [← density_inward right e (s.obs i ω) (outwardParam right e p),inward_outward]
  simp_rw [he,hp',density_inward]
  exact h

/-- A global optimum on the inward sample maps to a physical global optimum. -/
theorem global_fit_outward (right : Bool) (e : ℝ) {b t : ℝ}
    (s : IIDSample P (translatedLaw right e b t)) (n : ℕ) (ω : Ω) {q : V}
    (hf : globalFit (inwardSample right e s) n ω q) :
    translatedFit right e s n ω (outwardParam right e q) := by
  refine ⟨outward_mem right e hf.1, fun p hp ↦ ?_⟩
  have h := hf.2 (inwardParam right e p) (inward_mem right e hp)
  have he (i : ℕ) : (inwardSample right e s).obs i ω =
      toInward right e (s.obs i ω) := rfl
  have hq (i : ℕ) : density (toInward right e (s.obs i ω)) q =
      density (s.obs i ω) (outwardParam right e q) := by
    rw [← density_inward right e (s.obs i ω) (outwardParam right e q), inward_outward]
  simp_rw [he, density_inward, hq] at h
  exact h

variable [IsProbabilityMeasure P]

/-- The same data rule works in physical units for either orientation. -/
theorem exists_translated_prefer_finite (right : Bool) (e : ℝ) {b t : ℝ}
    (s : IIDSample P (translatedLaw right e b t)) :
    ∃ m : EstimatorSequence Ω V, ∀ n, 3 ≤ n → ∀ᵐ ω ∂P,
      translatedFit right e s n ω (m.estimate n ω) ∧
      ((∃ q ∈ finiteChart, translatedFit right e s n ω q) ↔ m.estimate n ω ∈ finiteChart) := by
  obtain ⟨m, hm⟩ := lift_rule s
  refine ⟨m, fun n hn ↦ ?_⟩
  let r : IIDSample P (Q b t) := inwardSample right e s
  filter_upwards [hm n, attained_ae r hn] with ω hω ha
  obtain ⟨q, hq⟩ := ha
  obtain ⟨hp, hmax⟩ := global_fit_outward right e s n ω hq
  obtain ⟨hp', h, he⟩ := hω ⟨_, hp, isMaxOn_iff.mpr hmax⟩
  have hf : translatedFit right e s n ω (m.estimate n ω) := ⟨hp', isMaxOn_iff.mp h⟩
  refine ⟨hf, ?_, fun hi ↦ ⟨_, hi, hf⟩⟩
  rintro ⟨p, hi, _, hm⟩
  exact he.mp ⟨p, hi, isMaxOn_iff.mpr hm⟩

theorem exists_translated_ae (right : Bool) (e : ℝ) {b t : ℝ}
    (s : IIDSample P (translatedLaw right e b t)) :
    ∃ m : EstimatorSequence Ω V, ∀ n, 3 ≤ n → ∀ᵐ ω ∂P,
      translatedFit right e s n ω (m.estimate n ω) := by
  obtain ⟨m, hm⟩ := exists_translated_prefer_finite right e s
  exact ⟨m, fun n hn ↦ (hm n hn).mono (fun _ h ↦ h.1)⟩

/-- Measurable global fit with probability tending to one in physical units. -/
theorem exists_translated (right : Bool) (e : ℝ) {b t : ℝ} (_hb : 0 < b) (_ht : t ∈ Icc (0 : ℝ) 1)
    (s : IIDSample P (translatedLaw right e b t)) :
    ∃ m : EstimatorSequence Ω V,
      Tendsto (fun n ↦ P {ω | ¬ translatedFit right e s n ω (m.estimate n ω)}) atTop (𝓝 0) := by
  obtain ⟨m, hm⟩ := exists_translated_ae right e s
  refine ⟨m, tendsto_const_nhds.congr' ?_⟩
  filter_upwards [eventually_ge_atTop 3] with n hn
  exact (ae_iff.mp (hm n hn)).symm


theorem translated_consistent (right : Bool) (e : ℝ) {b t : ℝ}
    (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (s : IIDSample P (translatedLaw right e b t)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ translatedFit right e s n ω (m.estimate n ω)})
      atTop (𝓝 0)) :
    Consistent P (inwardEstimator right e m).estimate (truth b t) := by
  apply global_consistent hb ht (inwardSample right e s)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf
    (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ measure_mono
    (fun ω hbad hgood ↦ hbad (global_fit_inward right e s n ω hgood))

#print axioms exists_translated
#print axioms translated_consistent
end Sample
end Asymptotics.SkewTHalfReported
end
