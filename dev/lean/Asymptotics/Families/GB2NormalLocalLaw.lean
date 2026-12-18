module

public import Asymptotics.Families.GB2NormalComparison
public import Asymptotics.Basic.RelativeArgmax
import TauCeti.Analysis.SpecialFunctions.Gamma.Basic
import all UnivariateML.Family.GBTGB2

set_option linter.style.header false

/-! # Joint GB2 estimator law in a neighborhood of lognormal truth

The likelihood fit only needs to beat all trials in a sufficiently
small fixed neighborhood. Quadratic separation gives its rate. The
reported likelihood gain uses the unrestricted fitted lognormal.

## Deviations

The log observations are standardized. Attainment by the supplied
measurable estimates is assumed with probability tending to one.
For a global fit the additional requirement is ordinary consistency
in the mode, log curvature scale, skew and height coordinates.
-/

@[expose] public section
open Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.GB2Normal
open Face GB2NormalQuadratic GB2NormalScore EMGNormalMoments
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
local notation "N" => gaussianReal 0 1

def report (s : IIDSample P N) (p : ℕ → Ω → Chart) (n : ℕ) (w : Ω) : Report :=
  output (criterion logDensity s n w) (baseline s n w) (p n w)

attribute [local fun_prop] measurable_Gamma

private theorem measurable_density :
    Measurable (fun q : Chart × ℝ ↦ logDensity q.1.1 q.1.2.1 q.1.2.2.1 q.1.2.2.2 q.2) := by
  simp only [logDensity,standardLog,GB2LogLaw.logDensity_eq,UnivariateML.Beta.logBeta,
    UnivariateML.Beta.normalizer,shift,shape,invShape,radius,gammaShape]
  refine Measurable.sub (Measurable.ite (measurableSet_lt measurable_const (by fun_prop)) ?_
    (Measurable.ite (measurableSet_eq_fun (by fun_prop) measurable_const) ?_ ?_)) ?_ <;> fun_prop

private theorem criterion_measurable (s : IIDSample P N) (n : ℕ) {p : Ω → Chart}
    (hp : AEMeasurable p P) : AEMeasurable (fun w ↦ criterion logDensity s n w (p w)) P := by
  unfold criterion
  apply AEMeasurable.const_mul
  apply Finset.aemeasurable_fun_sum
  intro j _
  have hy := (s.law j).aemeasurable
  let r := √(n:ℝ)
  have hq : AEMeasurable (fun w ↦ ((p w).1/r, exp ((p w).2.1/r),
      (p w).2.2.1/r, (p w).2.2.2/r)) P := by fun_prop
  exact (measurable_density.comp_aemeasurable (hq.prodMk hy)).sub
    (measurable_density.comp_aemeasurable
      ((aemeasurable_const (b := ((0:ℝ),(1:ℝ),(0:ℝ),(0:ℝ)))).prodMk hy))

theorem report_measurable (s : IIDSample P N) {p : ℕ → Ω → Chart}
    (hp : ∀ n, AEMeasurable (p n) P) (n : ℕ) : AEMeasurable (report s p n) P := by
  have hm : AEMeasurable (moments s n) P := by
    have h : Measurable powers := by unfold powers; fun_prop
    exact (Finset.aemeasurable_fun_sum _ fun j _ ↦
      h.comp_aemeasurable (s.law j).aemeasurable).const_smul (n:ℝ)⁻¹
  have hq : AEMeasurable (normalTrial s n) P := by
    unfold normalTrial
    fun_prop
  have hL := criterion_measurable s n (hp n)
  have hB := criterion_measurable s n hq
  have hf : Measurable (fun a : Chart ↦ flags (component a.2.2.1 a.2.2.2)) := by
    simp only [component,apply_ite flags]
    exact Measurable.ite (measurableSet_lt measurable_const (by fun_prop)) measurable_const
      (Measurable.ite (measurableSet_lt measurable_const (by fun_prop)) measurable_const
        (Measurable.ite (measurableSet_lt (by fun_prop) measurable_const)
          measurable_const measurable_const))
  exact (hp n).prodMk ((hL.sub hB).prodMk (hL.prodMk (hf.comp_aemeasurable (hp n))))

variable [IsProbabilityMeasure P]

def Law (s : IIDSample P N) (p : ℕ → Ω → Chart) : Prop :=
  TendstoInDistribution (report s p) atTop result (fun _ ↦ P) law ∧
    ∀ c : Component, Tendsto (fun n ↦ P {w |
      component (p n w).2.2.1 (p n w).2.2.2 = c}) atTop (𝓝 (probability c))

/-- The radius is fixed in unscaled chart coordinates. No shrinking
window, maximizing rate or selection at ties is required. -/
theorem local_law (s : IIDSample P N) :
    ∃ δ > (0:ℝ), ∀ ρ : ℝ, 0 < ρ → ρ < δ → ∀ p : ℕ → Ω → Chart,
      (∀ n, AEMeasurable (p n) P) →
      (∀ᶠ i in highProbability P, Wins (criterion logDensity s i.1 i.2)
        (ρ * √(i.1:ℝ)) (p i.1 i.2)) → Law s p := by
  obtain ⟨δ,hd,H⟩ := likelihood_quadratic s (by norm_num : (0:ℝ) < 1/100)
  refine ⟨δ,hd,fun ρ hρ hδ p hp hw ↦ ?_⟩
  suffices h : TendstoInDistribution (report s p) atTop result (fun _ ↦ P) law from
    ⟨h,branch_probability h (C := fun n w ↦ component (p n w).2.2.1 (p n w).2.2.2)
      (fun _ _ ↦ rfl)⟩
  apply likelihood_limit s _ (report_measurable s hp)
  intro d hd'
  let T := fun z : V ↦ (fit z,normalFit z)
  have hT : Continuous T := by unfold T fit normalFit signed height; fun_prop
  have ht := boundedInProbability_of_limit ((EMGNormalMoments.joint s).continuous_comp hT)
  apply Face.highProbability_of_bounded ht
  intro B hB
  let R := B+1
  have hR : 1 ≤ R := by unfold R; linarith
  have hR' : 0 < R := zero_lt_one.trans_le hR
  let ε := d/(2*R)^2
  have he : 0 < ε := by unfold ε; positivity
  have hed : ε*(2*R)^2 ≤ d := (div_mul_cancel₀ _ (by positivity : (2*R)^2 ≠ 0)).le
  obtain ⟨η,hη,F⟩ := likelihood_quadratic s he
  have hn : Tendsto (fun n : ℕ ↦ √(n:ℝ)) atTop atTop :=
    Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hw,H,F,baseline_event s hρ,highProbability_atTop P
    ((hn.const_mul_atTop hρ).eventually (eventually_gt_atTop (4*R))),
    highProbability_atTop P ((hn.const_mul_atTop hη).eventually (eventually_gt_atTop (2*R))),
    highProbability_atTop P (eventually_gt_atTop (0:ℕ))] with i hwin hc hf hb hr hsmall hpos
  intro hZ
  let z := normalizedScore s score i.1 i.2
  change ‖(fit z,normalFit z)‖ ≤ B at hZ
  rw [Prod.norm_def,max_le_iff] at hZ
  have hBR : B ≤ R := le_add_of_nonneg_right zero_le_one
  have hrad : ρ*√(i.1:ℝ) < δ*√(i.1:ℝ) :=
    mul_lt_mul_of_pos_right hδ (by positivity)
  exact comparison hR he hed hr.le (hZ.1.trans hBR) (hZ.2.trans hBR)
    (fun q hq hh ↦ hc q hq (hh.trans_lt hrad))
    (fun q hq hh ↦ hf q hq (hh.trans_lt hsmall))
    hwin (show ‖( (normalTrial s i.1 i.2).1, (normalTrial s i.1 i.2).2.1,
      (0:ℝ),(0:ℝ))‖ ≤ _ from hb.1.le) hb.2

/-- Global maximization plus qualitative chart consistency suffices for
the full joint law, including both likelihood gains and exact branches. -/
theorem consistent_global_law (s : IIDSample P N) (p : ℕ → Ω → Chart)
    (hp : ∀ n, AEMeasurable (p n) P)
    (hw : ∀ᶠ i in highProbability P, 0 ≤ (p i.1 i.2).2.2.2 ∧
      ∀ q : Chart, 0 ≤ q.2.2.2 → criterion logDensity s i.1 i.2 q ≤
        criterion logDensity s i.1 i.2 (p i.1 i.2))
    (hc : ∀ ρ > (0:ℝ), ∀ᶠ i in highProbability P, ‖p i.1 i.2‖ ≤ ρ * √(i.1:ℝ)) :
    Law s p := by
  obtain ⟨δ,hd,H⟩ := local_law s
  apply H (δ/2) (half_pos hd) (half_lt_self hd) p hp
  filter_upwards [hw,hc _ (half_pos hd)] with i hi h
  exact ⟨hi.1,h,fun q hq _ ↦ hi.2 q hq⟩

end
end Asymptotics.GB2Normal
end
