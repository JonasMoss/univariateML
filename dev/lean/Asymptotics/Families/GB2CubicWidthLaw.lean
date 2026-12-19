module

public import Asymptotics.Families.GB2CubicSearchBox
import TauCeti.Analysis.SpecialFunctions.Gamma.Basic

set_option linter.style.header false

/-! # Global GB2 width, profiled gain and regular score at double Pareto

The window approximation keeps the width and gain together. The
Gaussian score is independent of this pair. The result applies to
every measurable choice which wins globally with high probability,
including the selector based on finite GB2 parameters.

## Deviations

The gain is relative to the fitted sharp benchmark. The last three
coordinates are the normalized score at truth.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift SgedSubunit Face
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {A B : ℝ} {H : Measure Field} [IsProbabilityMeasure H]

def observed (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B))
    (z : ℕ → Ω → Triple × ℝ) (n : ℕ) (ω : Ω) :=
  (((z n ω).2/step n,jointLog n (data s ω) (z n ω).2 (regular A B (z n ω).1) -
    baseline hA hB s n ω),normalizedScore s (score A B) n ω)

attribute [local fun_prop] measurable_Gamma

theorem observed_meas (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B))
    {z : ℕ → Ω → Triple × ℝ} (hz : ∀ n, AEMeasurable (z n) P) (n : ℕ) :
    AEMeasurable (observed hA hB s z n) P := by
  have hm : Measurable (fun y : (ℕ → ℝ) × (Triple × ℝ) ↦
      jointLog n y.1 y.2.2 (regular A B y.2.1)) := by
    unfold jointLog
    refine Finset.measurable_sum _ fun i _ ↦ ?_
    simp only [regular,GB2DoubleParetoEnvelope.limitLog,ratio,offset,
      GB2DoubleParetoEnvelope.correction,bump_eq,layer,LeftGB2DoubleParetoMoment.kernel]
    fun_prop
  have hd : AEMeasurable (data s) P :=
    aemeasurable_pi_iff.mpr fun i ↦ (s.law i).aemeasurable
  exact (((hz n).snd.div_const _).prodMk
    ((hm.comp_aemeasurable (hd.prodMk (hz n))).sub (baseline_meas hA hB s n))).prodMk
      (((sharp_score hA hB).clt s).forall_aemeasurable n)

theorem width_law {hA : 0 < A} {hB : 0 < B} {s : IIDSample P (law A B)}
    (hh : HalfLaw A B H) (hw : Windows hA hB s H) (hs : ∀ᵐ f ∂H, Solved f)
    {z : ℕ → Ω → Triple × ℝ} (hz : ∀ n, AEMeasurable (z n) P)
    (hwin : ∀ᶠ i in highProbability P, Global s i.1 i.2 (z i.1 i.2)) :
    TendstoInDistribution (observed hA hB s z) atTop (Prod.map report id)
      (fun _ ↦ P) (H.prod (normal A B)) := by
  refine winner_of_windows (observed_meas hA hB s hz)
    (report_meas.prodMap measurable_id).aemeasurable ?_
  intro η hη F hF
  have hη' : 0 < η/2 := ENNReal.div_pos hη.ne' (by norm_num)
  obtain ⟨M,hM,hm⟩ := global_rates hA hB s (W := 0) le_rfl hη'
  obtain ⟨j,hstab,hj⟩ := ((window_stability hh hA hB hs hη).and
    (RateupGlobalWindows.radius_tendsto.eventually (eventually_ge_atTop M))).exists
  have h := section_joint hw j (box_local hA hB hM (cap_pos j))
  have hd := h.continuous_comp (g := fun z : Paths × Triple ↦ (z,z.1)) (by fun_prop)
  let R (z : (Paths × Triple) × Window) := (outcome (cap j) z.1.1 z.2,z.1.2)
  have hc : Continuous R := ((outcome_continuous _).comp
    (continuous_fst.fst.prodMk continuous_snd)).prodMk continuous_fst.snd
  refine compact_winner_bound (a := observed hA hB s z) (b := Prod.map report id)
    hc hd ?_ hstab F hF
  have hr : Tendsto (fun n : ℕ ↦ M / sqrt (n:ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [hr.eventually (ge_mem_nhds (show (0:ℝ) < 1/2 by norm_num)),hm,
    (highProbability_iff.mp hwin).eventually (gt_mem_nhds hη'),eventually_gt_atTop 0]
    with n hn hm' hw' hn'
  have hb := ENNReal.add_lt_add hm' hw'
  rw [ENNReal.add_halves] at hb
  refine ((measure_mono ?_).trans (measure_union_le _ _)).trans hb.le
  intro ω hω
  refine or_iff_not_imp_left.mpr fun hgood hglobal ↦ ?_
  obtain ⟨p,hp,he⟩ := winning_on_box hA hB hM (s := s) (ω := ω) (z := z n ω)
    hn' hn hj hglobal (of_not_not hgood)
  exact hω ⟨p,hp,Prod.ext he rfl⟩

theorem estimate_width_law (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B)) :
    ∃ H : ProbabilityMeasure Field, HalfLaw A B H ∧ (∀ᵐ f ∂(H : Measure Field), Solved f) ∧
      TendstoInDistribution (observed hA hB s (estimate s)) atTop (Prod.map report id)
        (fun _ ↦ P) ((H : Measure Field).prod (normal A B)) := by
  obtain ⟨H,hh,hw,hs⟩ := half_line_argmax hA hB s
  exact ⟨H,hh,hs,width_law hh hw hs (estimate_meas s)
    ((estimate_global hA hB s).mono fun _ h ↦ h.1)⟩

end
end Asymptotics.GB2Cubic
end
