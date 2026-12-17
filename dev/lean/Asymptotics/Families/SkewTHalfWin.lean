module

public import Asymptotics.Families.SkewTHalfAttainment
public import Asymptotics.Families.SkewTHalfLocalization

set_option linter.style.header false

/-! # Entry into the positive skew-t slant chart

Consistency fixes the orientation of the slant with high probability.
Comparison with the truth then supplies strict positivity of the fitted
likelihood on the observed sample.

## Deviations

The estimator is required to be globally optimal with probability
tending to one. Measurable existence is proved in SkewTHalfAttainment.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SkewTHalfWin
open HalfSkewStudentConfine SkewTHalfAttainment
open SkewTHalfLocalization (win)
open HalfStudentFiniteTruth (Q H_pos)
open TwoPieceStudentRegular (V)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {b t : ℝ}

noncomputable def data (s : IIDSample P (Q b t)) (n : ℕ) (ω : Ω) : Fin n → ℝ :=
  fun i ↦ s.obs i.val ω

theorem aemeasurable_data (s : IIDSample P (Q b t)) (n : ℕ) :
    AEMeasurable (data s n) P :=
  AEMeasurable.of_eval fun i : Fin n ↦ (s.law i.val).aemeasurable

theorem win_of_global (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (s : IIDSample P (Q b t)) (n : ℕ) (ω : Ω) {q : V}
    (hx : ∀ i, 0 < s.obs i ω) (hf : globalFit s n ω q) (hs : 0 < q 2) :
    win (data s n ω) q := by
  have he (p : V) : (∏ i, density (data s n ω i) p) =
      ∏ i ∈ Finset.range n, density (s.obs i ω) p :=
    Fin.prod_univ_eq_prod_range (fun i ↦ density (s.obs i ω) p) n
  refine ⟨hf.1, hs, ?_, fun p hp ↦ ?_⟩
  · rw [he]
    apply lt_of_lt_of_le _ (hf.2 (truth b t) (truth_mem hb ht))
    apply Finset.prod_pos
    intro i _
    rw [truth_density hb (hx i)]
    exact H_pos hb _ _
  · rw [he, he]
    exact hf.2 p hp

theorem whp_win [IsProbabilityMeasure P] (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (s : IIDSample P (Q b t)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | ¬ win (data s n ω) (m.estimate n ω)}) atTop (𝓝 0) := by
  have hc : Continuous (fun q : V ↦ q 2) := PiLp.continuous_apply 2 _ 2
  have hpos := hc.continuousAt.eventually
    (lt_mem_nhds (show 0 < (truth b t) 2 by norm_num [truth]))
  obtain ⟨r, hr, hball⟩ := Metric.mem_nhds_iff.mp hpos
  have hcons := global_consistent hb ht s m hf
  rw [Consistent, tendstoInMeasure_iff_dist] at hcons
  have hl := hf.add (hcons r hr)
  rw [add_zero] at hl
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hl
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ le_trans ?_ (measure_union_le _ _)
  apply measure_mono_ae
  filter_upwards [positive_sample s] with ω hω
  intro hbad
  by_contra h
  simp only [mem_union, mem_ofPred_eq, not_or, not_not, not_le] at h
  exact hbad (win_of_global hb ht s n ω hω h.1 (hball (Metric.mem_ball.mpr h.2)))

#print axioms whp_win

end Asymptotics.SkewTHalfWin
end
