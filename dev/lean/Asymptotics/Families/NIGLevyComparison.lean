module

public import Asymptotics.Families.NIGLevyProjection
public import Asymptotics.Families.NIGLevyLocal
public import Asymptotics.Families.NIGLevyGainSmall
public import Asymptotics.Families.NIGLevyBest
import Mathlib.Tactic

set_option linter.style.header false

/-! # Comparison with the projected score at Lévy truth

At any consistent base the optimized rate adds the same random gain up
to a term vanishing in probability. Cancel the two gains before applying
the relative quadratic growth bound. Only the projected trial requires
a support window.

## Deviations

The data are oriented and centered. Near maximizers are measurable
finite trials within 1/n of the global supremum in total log likelihood
with probability tending to one.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGLevyExpansion
open NIGDistinctEscape NIGContinuationIGLaw NIGLevyFit NIGSecondIGTrace Face
open NIGLevySelect NIGLevyProfile NIGLevyJoint

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {h : ℝ} {held : Bool} {d : ℕ}

private theorem shrinking (R : ℝ) :
    Tendsto (fun n : ℕ ↦ R * (√(n:ℝ))⁻¹) atTop (𝓝 0) := by
  simpa using ((Real.tendsto_sqrt_atTop.comp
    (tendsto_natCast_atTop_atTop (R := ℝ))).inv_tendsto_atTop.const_mul R)

omit [IsProbabilityMeasure P] in
private theorem small {E : Type*} [NormedAddCommGroup E] {w : ℕ → Ω → E}
    (hw : TendstoInMeasure P w atTop (fun _ ↦ 0)) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P, ‖w i.1 i.2‖ < ε := by
  rw [highProbability_iff]
  simpa only [sub_zero,not_lt] using tendstoInMeasure_iff_norm.mp hw ε he

private theorem shrink_bound {x : V} {R : ℝ} (hx : ‖x‖ ≤ R) (n : ℕ) :
    ‖(√(n:ℝ))⁻¹ • x‖ ≤ R * (√(n:ℝ))⁻¹ := by
  rw [norm_smul,Real.norm_eq_abs,abs_of_nonneg (by positivity),mul_comm]
  exact mul_le_mul_of_nonneg_right hx (by positivity)

theorem approximation (hh : 0 < h) (g : Geometry held h d) (s : IIDSample P (law h 0))
    (m : EstimatorSequence Ω Param) (hm : Near held 0 s m) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ √(n:ℝ) • shift h (chart (m.estimate n ω)) -
      g.projected s n ω) atTop (fun _ ↦ 0) := by
  let u := fun n ω ↦ shift h (chart (m.estimate n ω))
  let v := fun (n : ℕ) ω ↦ (√(n:ℝ))⁻¹ • g.projected s n ω
  have hs : Continuous (shift h) := by
    apply (PiLp.continuous_toLp 2 _).comp
    apply continuous_pi
    intro i
    fin_cases i <;> dsimp <;> fun_prop
  have hum (n : ℕ) : AEMeasurable (u n) P := by
    have hm' : Measurable chart := by unfold chart; fun_prop
    exact (hs.measurable.comp (hm'.comp (m.measurable_estimate n))).aemeasurable
  have hvm (n : ℕ) : AEMeasurable (v n) P :=
    (g.projected_meas s n).const_smul (√(n:ℝ))⁻¹
  have huc : TendstoInMeasure P u atTop (fun _ ↦ 0) := by
    have hc : Tendsto (fun i ↦ chart (m.estimate i.1 i.2)) (highProbability P) (𝓝 (h,0,0,0)) :=
      Metric.tendsto_nhds.mpr fun _ hδ ↦ (localization hh hm hδ).mono fun _ hi ↦ hi.2
    have ht := hs.continuousAt.tendsto.comp hc
    rw [show shift h (h,0,0,0) = 0 by ext i; fin_cases i <;> simp [shift]] at ht
    rw [tendstoInMeasure_iff_dist]
    intro δ hδ
    simpa only [not_lt,Function.comp_apply,u] using
      highProbability_iff.mp (Metric.tendsto_nhds.mp ht δ hδ)
  have hvc : TendstoInMeasure P v atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro δ hδ
    have hv : ∀ᶠ i in highProbability P, ‖v i.1 i.2‖ < δ := by
      apply highProbability_of_bounded (g.tight s)
      intro R _
      filter_upwards [highProbability_atTop P ((shrinking R).eventually (gt_mem_nhds hδ))]
        with i hi hx
      exact (shrink_bound hx _).trans_lt hi
    simpa only [sub_zero,not_lt] using highProbability_iff.mp hv
  let I := matrixInformation g.mom.posDef
  apply tendsto_of_relative_growth (x := fun n ω ↦ √(n:ℝ) • u n ω) I.positive (g.tight s)
  intro R hR ε he
  have he' : 0 < ε/4 := by positivity
  obtain ⟨δ,hδ,hu⟩ := upper hh s he
  unfold Near at hm
  have hD := hm.and ((localization hh hm one_pos).and ((small huc hδ).and
    ((positive_average hh s u huc hum).and ((small (bonus_small hh s u huc hum) he').and
    (small (bonus_small hh s v hvc hvm) he')))))
  refine highProbability_of_ae_imp hD ?_ ?_
  · intro n
    let A := {p : V × V | ‖p.2‖ ≤ R →
      I.curvature / 2 * ‖p.1 - p.2‖^2 ≤ ε * (1 + ‖p.1‖^2)}
    have hA : MeasurableSet A := by
      simp only [A,imp_iff_not_or,not_le,Set.ofPred_or]
      apply MeasurableSet.union
      · apply measurableSet_lt <;> fun_prop
      apply measurableSet_le <;> fun_prop
    exact (((hum n).const_smul (√(n:ℝ))).prodMk (g.projected_meas s n)).nullMeasurable hA
  have hi : Tendsto (fun n : ℕ ↦ (n:ℝ)⁻¹) atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop
  filter_upwards [hu,lan hh s hR,support_window hh s] with ω hup hl hw
  filter_upwards [hup,hl _ he',hw R hR,(shrinking R).eventually (gt_mem_nhds hh),
    hi.eventually (gt_mem_nhds he'),eventually_gt_atTop 0] with n hup hl hw hr hi hn hd hb
  obtain ⟨⟨⟨hp,hm'⟩,hfit⟩,⟨hβ,_⟩,hδ',havg,hbu,hbv⟩ := hd
  have hz : 0 ≤ u n ω 2 := inv_nonneg.mpr ((abs_nonneg _).trans hp.2.le)
  have hmu : held = true → (√(n:ℝ) • u n ω) 1 = 0 := by
    intro heq
    change √(n:ℝ) * (m.estimate n ω).2.2.2 = 0
    rw [hm' heq,mul_zero]
  obtain ⟨hmv,hv⟩ := g.projected_spec s n ω
  have hz' := (le_max_left 0 _).trans_eq hv.symm
  have ht (i : Fin 3) : |v n ω i| ≤ R * (√(n:ℝ))⁻¹ :=
    (PiLp.norm_apply_le (v n ω) i).trans (shrink_bound hb n)
  have hH : 0 < h + v n ω 0 := by linarith only [hr,(abs_le.mp (ht 0)).1]
  have hy (i : Fin n) : v n ω 1 < data s n ω i :=
    (abs_le.mp (ht 1)).2.trans_lt (hw i i.isLt)
  have hv2 : 0 ≤ v n ω 2 := mul_nonneg (by positivity : 0 ≤ (√(n:ℝ))⁻¹) hz'
  have hv1 : held = true → v n ω 1 = 0 := by
    intro e
    simp only [v,PiLp.smul_apply,hmv e,smul_zero]
  have htrial := trial_le s hn hp hβ havg
  simp only [sampleLogLikelihood_eq_fin] at hfit
  have hbest := best_le hn (data s n ω) hH hv2 hv1 hy hfit
  rw [best_eq s hn ω hH hv2 hy] at hbest
  rw [sampleLogLikelihood_eq_fin] at htrial
  rw [Real.norm_eq_abs] at hbu hbv
  apply (g.growth s n ω _ hmu (mul_nonneg (sqrt_nonneg _) hz)).trans
  have hl' := (abs_le.mp (hl _ hb hz')).1
  have hup' := hup _ hδ'.le hz
  dsimp only [u,v,data] at *
  linarith only [hup',hl',hbest,htrial,hi,(abs_lt.mp hbu).2,(abs_lt.mp hbv).1]

end Asymptotics.NIGLevyExpansion
