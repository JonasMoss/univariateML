module

public import Asymptotics.Families.NIGIGUniform
public import Asymptotics.Families.NIGLevyModel
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform approximation of finite fits at Lévy truth

A measurable search for strict violations transfers projected score
approximations of measurable near maximizers to all sufficiently
accurate finite fits on the same high probability event.

## Deviations

The location is either free or fixed at zero in oriented coordinates.
The search doubles the likelihood tolerance from 1/(2n) to 1/n and
halves the distance threshold.
-/

public section
open Real Set Filter Topology MeasureTheory TopologicalSpace
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGLevyExpansion
open NIGDistinctEscape NIGContinuationIGLaw NIGLevyFit Face NIGSecondIGTrace

variable {h : ℝ} {held : Bool} {d : ℕ} {Ω : Type*} [MeasurableSpace Ω]
  {P : Measure Ω} [IsProbabilityMeasure P]

private theorem shift_cont (h : ℝ) : Continuous (shift h) := by
  apply (PiLp.continuous_toLp 2 _).comp
  apply continuous_pi
  intro i
  fin_cases i <;> dsimp <;> fun_prop

private theorem trials_nonempty (held : Bool) : (trials held 0).Nonempty :=
  ⟨(1,0,1,0), by norm_num [trials,feasible]⟩

private noncomputable def supLog (held : Bool) {n : ℕ} (y : Fin n → ℝ) :=
  sSup (finLogLikelihood nigLog y '' trials held 0)

private theorem supLog_measurable (held : Bool) (n : ℕ) :
    Measurable (supLog held (n := n)) := by
  apply ApproxSelector.measurable_sup (trials_nonempty held) (finLogLikelihood nigLog)
  · intro p hp
    unfold finLogLikelihood nigLog
    exact Finset.measurable_fun_sum _ fun i _ ↦
      ((observationDensity_continuous hp.1).measurable.comp (measurable_pi_apply i)).log
  · intro x
    unfold finLogLikelihood nigLog
    exact continuousOn_finsetSum _ fun i _ ↦
      (log_continuousOn_param (x i)).mono fun _ hp ↦ hp.1

private def bad (h ε : ℝ) (n : ℕ) (z : V) (p : Param) : Prop :=
  p.2.1 < 0 ∨ ε < ‖√(n : ℝ) • shift h (chart p) - z‖

private theorem bad_open (held : Bool) (h ε : ℝ) (n : ℕ) (z : V) :
    IsOpen {p : trials held 0 | bad h ε n z p} := by
  have hc : Continuous (fun p : trials held 0 ↦ chart p.val) := by
    have hpos (p : trials held 0) : p.val.1 ≠ 0 :=
      ((abs_nonneg _).trans_lt p.2.1.2).ne'
    unfold chart
    fun_prop (disch := exact hpos _)
  simp only [bad, ofPred_or]
  apply IsOpen.union
  · exact isOpen_lt (by fun_prop) continuous_const
  · apply isOpen_lt continuous_const
    apply Continuous.norm
    apply Continuous.sub _ continuous_const
    exact (show Continuous (fun _ : trials held 0 ↦ √(n : ℝ)) from continuous_const).smul
      ((shift_cont h).comp hc)

private theorem search (g : Geometry held h d) (s : IIDSample P (law h 0)) (ε : ℝ)
    (m : EstimatorSequence Ω Param) (n : ℕ) :
    ∃ f : Ω → Param, Measurable f ∧ ∀ᵐ ω ∂P,
      let A := fun p ↦ supLog held (fun i : Fin n ↦ s.obs i ω) <
        sampleLogLikelihood s nigLog n ω p + (n : ℝ)⁻¹ ∧ bad h ε n (g.projected s n ω) p
      (f ω = m.estimate n ω ∨ (f ω ∈ trials held 0 ∧ A (f ω))) ∧
      ((∃ p ∈ trials held 0, A p) → A (f ω)) := by
  have hz : AEMeasurable (g.projected s n) P :=
    (g.lift.continuous.comp (NIGNoiseDecision.continuous_fit g.J g.i)).measurable.comp_aemeasurable
      ((g.mom.clt s).forall_aemeasurable n)
  have hy : AEMeasurable (fun ω (i : Fin n) ↦ s.obs i ω) P :=
    AEMeasurable.of_eval fun i ↦ (s.law i).aemeasurable
  let z := hz.mk _
  let y := hy.mk _
  have hz' : Measurable z := hz.measurable_mk
  have hy' : Measurable y := hy.measurable_mk
  let A := fun ω p ↦ supLog held (y ω) <
    finLogLikelihood nigLog (y ω) p + (n : ℝ)⁻¹ ∧ bad h ε n (z ω) p
  have hd := trials_nonempty held
  have hm (p) (hp : p ∈ trials held 0) : MeasurableSet {ω | A ω p} := by
    have hL : Measurable fun ω ↦ finLogLikelihood nigLog (y ω) p := by
      unfold finLogLikelihood nigLog
      exact Finset.measurable_fun_sum _ fun i _ ↦
        ((observationDensity_continuous hp.1).measurable.comp
          ((measurable_pi_apply i).comp hy')).log
    simp only [A, bad, ofPred_and, ofPred_or]
    apply MeasurableSet.inter
    · exact measurableSet_lt ((supLog_measurable held n).comp hy') (hL.add_const _)
    apply MeasurableSet.union
    · exact measurableSet_lt measurable_const measurable_const
    exact measurableSet_lt measurable_const (measurable_const.sub hz').norm
  have ho (ω) : IsOpen {p : trials held 0 | A ω p} := by
    have hc : ContinuousOn (finLogLikelihood nigLog (y ω)) (trials held 0) := by
      unfold finLogLikelihood nigLog
      exact continuousOn_finsetSum _ fun i _ ↦
        (log_continuousOn_param (y ω i)).mono fun _ hp ↦ hp.1
    exact (isOpen_lt continuous_const (hc.domRestrict.add continuous_const)).inter
      (bad_open held h ε n (z ω))
  obtain ⟨f, hf, hs⟩ := ApproxSelector.open_rule hd _ (m.measurable_estimate n) A hm ho
  refine ⟨f, hf, ?_⟩
  filter_upwards [hy.ae_eq_mk, hz.ae_eq_mk] with ω hw hu
  simp only [sampleLogLikelihood_eq_fin, hw, hu]
  exact hs ω

/-- Every sufficiently accurate ordinary fit is correctly oriented and
approaches the same projected score, simultaneously with high probability. -/
theorem uniform (hh : 0 < h) (g : Geometry held h d) (s : IIDSample P (law h 0))
    (ha : ∀ m, Near held 0 s m → TendstoInMeasure P
      (fun (n : ℕ) ω ↦ √(n : ℝ) • shift h (chart (m.estimate n ω)) - g.projected s n ω)
      atTop (fun _ ↦ 0))
    {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P, ∀ p, Close held s i.1 i.2 p → 0 ≤ p.2.1 ∧
      ‖√(i.1 : ℝ) • shift h (chart p) - g.projected s i.1 i.2‖ < ε := by
  obtain ⟨m, hm⟩ := NIGLevyFit.existence
    (show ProbabilityTheory.HasLaw (fun x : ℝ ↦ (1 : ℝ) * (x - 0)) (law h 0) (law h 0) from
      ⟨by fun_prop, by simp⟩) s held
  choose f hf hs using search g s (ε/2) m
  let e : EstimatorSequence Ω Param := ⟨f, hf⟩
  have hS : ∀ᶠ i in highProbability P,
      let A := fun p ↦ supLog held (fun j : Fin i.1 ↦ s.obs j i.2) <
        sampleLogLikelihood s nigLog i.1 i.2 p + (i.1 : ℝ)⁻¹ ∧
          bad h (ε/2) i.1 (g.projected s i.1 i.2) p
      (f i.1 i.2 = m.estimate i.1 i.2 ∨ (f i.1 i.2 ∈ trials held 0 ∧ A (f i.1 i.2))) ∧
      ((∃ p ∈ trials held 0, A p) → A (f i.1 i.2)) := by
    rw [highProbability_iff]
    exact tendsto_const_nhds.congr fun n ↦ (ae_iff.mp (hs n)).symm
  have hn : ∀ᶠ i in highProbability P, m.estimate i.1 i.2 ∈ trials held 0 ∧ ∀ p ∈ trials held 0,
      sampleLogLikelihood s nigLog i.1 i.2 p ≤
      sampleLogLikelihood s nigLog i.1 i.2 (m.estimate i.1 i.2) + (i.1 : ℝ)⁻¹ := hm
  have hnear : Near held 0 s e := by
    change ∀ᶠ i in highProbability P, f i.1 i.2 ∈ trials held 0 ∧ ∀ p ∈ trials held 0,
      sampleLogLikelihood s nigLog i.1 i.2 p ≤
      sampleLogLikelihood s nigLog i.1 i.2 (f i.1 i.2) + (i.1 : ℝ)⁻¹
    filter_upwards [hS, hn] with i hi hu
    rcases hi.1 with hf | ⟨hf, ha, _⟩
    · rw [hf]
      exact hu
    refine ⟨hf, fun q hq ↦ le_trans ?_ ha.le⟩
    simp only [sampleLogLikelihood_eq_fin] at hu ⊢
    apply le_csSup _ (mem_image_of_mem _ hq)
    refine ⟨finLogLikelihood nigLog (fun j : Fin i.1 ↦ s.obs j i.2)
      (m.estimate i.1 i.2) + (i.1 : ℝ)⁻¹, ?_⟩
    rintro _ ⟨p, hp, rfl⟩
    exact hu.2 p hp
  have hclose : ∀ᶠ i in highProbability P,
      ‖√(i.1 : ℝ) • shift h (chart (e.estimate i.1 i.2)) - g.projected s i.1 i.2‖ < ε/2 := by
    rw [highProbability_iff]
    simpa only [not_lt, sub_zero] using
      (tendstoInMeasure_iff_norm.mp (ha e hnear) (ε/2) (half_pos he))
  filter_upwards [hS, hclose, NIGLevyFit.localization hh hnear one_pos,
    highProbability_atTop P (eventually_gt_atTop 0)] with i hs hc ho hn p hp
  have hn' : 0 < (i.1 : ℝ)⁻¹ := by positivity
  have hbad : ¬ bad h (ε/2) i.1 (g.projected s i.1 i.2) p := by
    intro hb
    have hd : supLog held (fun j : Fin i.1 ↦ s.obs j i.2) <
        sampleLogLikelihood s nigLog i.1 i.2 p + (i.1 : ℝ)⁻¹ := by
      refine lt_of_le_of_lt (b := sampleLogLikelihood s nigLog i.1 i.2 p +
        (i.1 : ℝ)⁻¹ / 2) ?_ (add_lt_add_right (half_lt_self hn') _)
      obtain ⟨hp, hu⟩ := hp
      simp only [sampleLogLikelihood_eq_fin] at hu ⊢
      apply csSup_le ⟨_, mem_image_of_mem _ hp⟩
      rintro _ ⟨q, hq, rfl⟩
      exact hu q hq
    exact ((hs.2 ⟨p, hp.1, hd, hb⟩).2).elim ho.1.not_gt hc.not_gt
  exact ⟨not_lt.mp fun hl ↦ hbad (.inl hl),
    lt_of_le_of_lt (not_lt.mp fun hl ↦ hbad (.inr hl)) (half_lt_self he)⟩

end Asymptotics.NIGLevyExpansion
