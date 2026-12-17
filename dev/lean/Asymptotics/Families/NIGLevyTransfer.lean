module

public import Asymptotics.Families.NIGLevyLimit
public import Asymptotics.Basic.RelativeArgmax
import Mathlib.Tactic

set_option linter.style.header false

/-! # Transfer to the observed NIG fit at Lévy truth

Tightness of the projected score and the approximation in probability
give consistency of the fitted base. Slutsky then transfers both the
projection and the decision while retaining the exact profile report.

## Deviations

The likelihood approximation, decision agreement and exact profiling
on events of high probability must be established for the estimator.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGLevyExpansion
open NIGContinuationIGLaw NIGLevyProfile NIGLevyJoint Face
open NIGNoiseDecision (inward fit)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {h : ℝ} {held : Bool} {d : ℕ}

private theorem consistent_of_projection (g : Geometry held h d) (s : IIDSample P (law h 0))
    (b : ℕ → Ω → Base)
    (hp : TendstoInMeasure P (fun (n : ℕ) ω ↦
      √(n : ℝ) • baseShift h (b n ω) - g.projected s n ω) atTop (fun _ ↦ 0)) :
    TendstoInMeasure P b atTop (fun _ ↦ (h,0,0)) := by
  have hz :=
    (g.mom.clt s).continuous_comp
      (g.lift.continuous.comp (NIGNoiseDecision.continuous_fit g.J g.i))
  have ht : BoundedInProbability P (g.projected s) := boundedInProbability_of_limit hz
  have he : ∀ᶠ i in highProbability P,
      ‖√(i.1 : ℝ) • baseShift h (b i.1 i.2) - g.projected s i.1 i.2‖ < 1 := by
    rw [highProbability_iff]
    simpa only [not_lt,sub_zero] using (tendstoInMeasure_iff_norm.mp hp 1 one_pos)
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  have hx : ∀ᶠ i in highProbability P, dist (b i.1 i.2) (h,0,0) < ε := by
    apply highProbability_of_bounded ht
    intro R hR
    have hs : ∀ᶠ n : ℕ in atTop, (1+R)/ε < √(n : ℝ) :=
      (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).eventually
        (eventually_gt_atTop _)
    filter_upwards [he, highProbability_atTop P hs] with i hi hn hiR
    have hm := (norm_le_norm_sub_add (√(i.1 : ℝ) • baseShift h (b i.1 i.2))
      (g.projected s i.1 i.2)).trans_lt (add_lt_add_of_lt_of_le hi hiR)
    rw [norm_smul,Real.norm_of_nonneg (Real.sqrt_nonneg _)] at hm
    have hk : ‖baseShift h (b i.1 i.2)‖ < ε :=
      lt_of_mul_lt_mul_left (hm.trans ((div_lt_iff₀ hε).mp hn)) (Real.sqrt_nonneg _)
    have hc (j : Fin 3) := (PiLp.norm_apply_le (baseShift h (b i.1 i.2)) j).trans_lt hk
    simp only [Prod.dist_eq,Real.dist_eq,sub_zero,max_lt_iff]
    exact ⟨hc 0,hc 1,hc 2⟩
  simpa only [not_lt] using highProbability_iff.mp hx

theorem baseShift_continuous (h : ℝ) : Continuous (baseShift h) := by
  apply (PiLp.continuous_toLp 2 _).comp
  apply continuous_pi
  intro i
  fin_cases i <;> dsimp <;> fun_prop

local notation "E" => EuclideanSpace ℝ (Fin d)

theorem transfer (hh : 0 < h) (g : Geometry held h d) (s : IIDSample P (law h 0))
    (b : ℕ → Ω → Base) (a : ℕ → Ω → ℝ) (A : ℕ → Ω → Prop)
    (hb : ∀ n, AEMeasurable (b n) P) (ha : ∀ n, AEMeasurable (a n) P)
    (hA : ∀ n, NullMeasurableSet {ω | A n ω} P)
    (hp : TendstoInMeasure P (fun (n : ℕ) ω ↦
      √(n : ℝ) • baseShift h (b n ω) - g.projected s n ω) atTop (fun _ ↦ 0))
    (hf : ∀ᶠ i in highProbability P, fits (data s i.1 i.2) (b i.1 i.2) (a i.1 i.2))
    (he : ∀ᶠ i in highProbability P, A i.1 i.2 ↔ 0 < g.signal s i.1 i.2) :
    Limit hh g s b a A := by
  classical
  let _ := NIGLevyLaw.probability hh
  have hc := consistent_of_projection g s b hp
  have hj := (NIGLevyDecision.joint hh s b a hc hb ha hf g.mom g.i).1
  let D := fun n ω ↦ (if A n ω then (1 : ℝ) else 0) -
    (NIGNoiseDecision.report g.J g.i (normalizedScore s g.S n ω)).2.2.2
  have hd : TendstoInMeasure P D atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    have hh' : ∀ᶠ i in highProbability P, ‖D i.1 i.2 - 0‖ < ε := by
      filter_upwards [he] with i hi
      simp only [D,NIGNoiseDecision.report,hi,Geometry.signal,sub_self,norm_zero,hε]
    simpa only [not_lt] using highProbability_iff.mp hh'
  have hdm (n : ℕ) : AEMeasurable (D n) P := by
    have hi : AEMeasurable (fun ω ↦ if A n ω then (1 : ℝ) else 0) P := by
      apply ((aemeasurable_const (b := (1 : ℝ))).indicator₀ (hA n)).congr
      exact ae_of_all _ fun ω ↦ by by_cases H : A n ω <;> simp [H]
    exact hi.sub (hj.forall_aemeasurable n).fst.snd.snd.snd.snd
  have hpm (n : ℕ) : AEMeasurable (fun ω ↦
      √(n : ℝ) • baseShift h (b n ω) - g.projected s n ω) P :=
    (((baseShift_continuous h).measurable.comp_aemeasurable (hb n)).const_smul (√(n : ℝ))).sub
      (g.lift.continuous.measurable.comp_aemeasurable (hj.forall_aemeasurable n).fst.snd.snd.fst)
  have hz := (hj.prodMk_of_tendstoInMeasure_const _ _ _ hp hpm).prodMk_of_tendstoInMeasure_const
    _ _ _ hd hdm
  let f := fun w : (((ℝ × E × E × ℝ × ℝ) × ℝ × ℝ × ℝ × ℝ) × V) × ℝ ↦
    ((w.1.1.1.1,w.1.1.1.2.1),
      (w.1.2 + g.lift w.1.1.1.2.2.1,w.2 + w.1.1.1.2.2.2.2),w.1.1.2)
  have hfc : Continuous f := by unfold f; fun_prop
  apply (hz.continuous_comp hfc).congr
  · exact fun n ↦ ae_of_all _ fun ω ↦ by
      simp [f,D,NIGNoiseDecision.report,Geometry.projected]
  · exact ae_of_all _ fun z ↦ by simp [f,NIGNoiseDecision.report]

end Asymptotics.NIGLevyExpansion
