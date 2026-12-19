module

public import Asymptotics.Families.GB2CubicTransfer

set_option linter.style.header false

/-! # Global mixed-rate GB2 estimator and likelihood gain

The fitted regular vector, width and total gain converge jointly.
The limiting Gaussian score is independent of the entire width
experiment. Its contribution to the gain is half the squared norm
in the inverse information metric.

## Deviations

The observations are centered log excesses. The two fitted rates
are reported as ratios to their true values. The reference likelihood
is truth, with all three regular coordinates held at their true values.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift SgedSubunit Face
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {A B : ℝ} {H : Measure Field} [IsProbabilityMeasure H]

def fitted (s : IIDSample P (law A B)) (z : ℕ → Ω → Triple × ℝ) (n : ℕ) (ω : Ω) :=
  (shift n (z n ω).1,(z n ω).2 / step n,contrastAt s n ω (z n ω).1 (z n ω).2)

def assemble (A B : ℝ) (y : (ℝ × ℝ) × Triple) :=
  (update A B y.2,y.1.1,sharpGain A B y.2 + y.1.2)

theorem assemble_continuous (A B : ℝ) : Continuous (assemble A B) := by
  unfold assemble sharpGain
  fun_prop

theorem fitted_meas (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B))
    {z : ℕ → Ω → Triple × ℝ} (hz : ∀ n, AEMeasurable (z n) P) (n : ℕ) :
    AEMeasurable (fitted s z n) P := by
  have ho := (observed_meas hA hB s hz n).fst
  have htruth : AEMeasurable (fun ω ↦ jointLog n (data s ω) 0 (0,A,B)) P := by
    simp_rw [jointLog_sharp]
    have hm : Measurable (fun y : ℕ → ℝ ↦
        ∑ i ∈ Finset.range n, GB2DoubleParetoEnvelope.limitLog A B 0 (y i)) := by
      unfold GB2DoubleParetoEnvelope.limitLog
      fun_prop
    exact hm.comp_aemeasurable (aemeasurable_pi_iff.mpr fun i ↦ (s.law i).aemeasurable)
  have hc : Continuous (shift n) := by unfold shift; fun_prop
  refine (hc.measurable.comp_aemeasurable (hz n).fst).prodMk (ho.fst.prodMk ?_)
  exact ((ho.snd.add (baseline_meas hA hB s n)).sub htruth).congr
    (ae_of_all _ fun ω ↦ by simp [observed,contrastAt])

theorem quadratic_transfer (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B))
    {z : ℕ → Ω → Triple × ℝ}
    (hwin : ∀ᶠ i in highProbability P, Global s i.1 i.2 (z i.1 i.2)) :
    TendstoInMeasure P (fun n ω ↦ fitted s z n ω - assemble A B (observed hA hB s z n ω))
      atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have h : ∀ᶠ i in highProbability P, ‖fitted s z i.1 i.2 -
      assemble A B (observed hA hB s z i.1 i.2)‖ < ε := by
    filter_upwards [profile_transfer hA hB s hε,hwin,baseline_global hA hB s] with i hi hw hb
    obtain ⟨q,hq,he,hbest⟩ := hb
    have hc : (q,0) ∈ competitors s 0 i.1 i.2 := by
      refine ⟨hq,le_rfl,?_⟩
      rw [add_zero,← he,← regular_center]
      exact hbest _ (fixedTruth_mem (sharpModel A B))
    have hr := (hi _ (hw.competes hA hB) fun _ hq ↦ hw.compare hA hB hq hw.2.1).1
    have hg := (hi _ hc fun _ hq ↦ (hbest _ hq).trans he.le).2
    simp only [contrastAt,gain_zero,add_zero] at hg
    simp only [fitted,assemble,observed,Prod.norm_def,Prod.fst_sub,Prod.snd_sub,sub_self,
      norm_zero,Real.norm_eq_abs,max_lt_iff]
    refine ⟨hr,hε,?_⟩
    rw [he,contrastAt]
    convert hg using 2
    ring
  simpa only [sub_zero,not_lt] using highProbability_iff.mp h

def fittedLimit (A B : ℝ) (y : Field × Triple) :=
  (update A B y.2,(report y.1).1,sharpGain A B y.2 + (report y.1).2)

/-- The same limit for all measurable choices, including ties. -/
theorem joint_law {hA : 0 < A} {hB : 0 < B} {s : IIDSample P (law A B)}
    (hh : HalfLaw A B H) (hw : Windows hA hB s H) (hs : ∀ᵐ f ∂H, Solved f)
    {z : ℕ → Ω → Triple × ℝ} (hz : ∀ n, AEMeasurable (z n) P)
    (hwin : ∀ᶠ i in highProbability P, Global s i.1 i.2 (z i.1 i.2)) :
    TendstoInDistribution (fitted s z) atTop (fittedLimit A B)
      (fun _ ↦ P) (H.prod (normal A B)) :=
  limit_of_sub_tendstoInMeasure
    ((width_law hh hw hs hz hwin).continuous_comp (assemble_continuous A B))
    (fitted_meas hA hB s hz) (quadratic_transfer hA hB s hwin)

/-- The global joint law for the selector based on finite GB2 parameters. -/
theorem estimate_joint_law (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B)) :
    ∃ H : ProbabilityMeasure Field, HalfLaw A B H ∧ (∀ᵐ f ∂(H : Measure Field), Solved f) ∧
      TendstoInDistribution (fitted s (estimate s)) atTop (fittedLimit A B)
        (fun _ ↦ P) ((H : Measure Field).prod (normal A B)) := by
  obtain ⟨H,hh,hw,hs⟩ := half_line_argmax hA hB s
  exact ⟨H,hh,hs,joint_law hh hw hs (estimate_meas s)
    ((estimate_global hA hB s).mono fun _ h ↦ h.1)⟩

end
end Asymptotics.GB2Cubic
end
