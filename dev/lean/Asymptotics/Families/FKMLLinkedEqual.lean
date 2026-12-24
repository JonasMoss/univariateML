module

public import Asymptotics.Families.FKMLLinkedEqualGain
public import Asymptotics.Families.FKMLLinkedPeaks
import Mathlib.Tactic

set_option linter.style.header false

/-!
# FKML location or scale alone at equal fractional shapes

Both endpoints contribute to the constrained maximum. Keep the linked
peak and the two separate peaks on the same pair of Poisson paths.

## Deviations
The common shape lies strictly between one half and one.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
open Asymptotics.Edge Asymptotics.Endpoint Asymptotics.FKMLJoint Asymptotics.FKMLHeld
namespace Asymptotics.FKMLLinked

attribute [local instance] poissonLaw_probability
variable {t c : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {Q T : ℕ → Ω → Chart} {loc : Bool}

omit [IsProbabilityMeasure P] in
private theorem line (s : IIDSample P unitLaw) (h : condition s t c T) :
    ∀ᶠ i in highProbability P, (report t t T i.1 i.2).1 = c * (report t t T i.1 i.2).2 := by
  filter_upwards [h] with i hi
  simp only [report, scaledReport, hi.2.2, mul_left_comm c]

theorem equal_endpoints (s : IIDSample P unitLaw) (ht : t ∈ Frac)
    (hn : ∀ n, AEMeasurable (T n) P) (h : Held s t t (restricted loc t t) T) :
    TendstoInDistribution (report t t T) atTop (fun z : Experiment ↦
      let y := PoissonPair.root (1/t) (1/t) (ratio loc t t) (z.1,z.2.1)
      (ratio loc t t * y,y)) (fun _ ↦ P) (experimentLaw t t) := by
  obtain ⟨hd,_,_,he⟩ := balance s ht h
  have hp := peaks s ht hn (ratio_ne ht ht loc) hd he
  have hc : Continuous (fun x : Pair × Pair × Pair × V ↦
      (ratio loc t t * x.2.2.1.1,x.2.2.1.1)) := by fun_prop
  refine limit_of_sub_tendstoInMeasure (hp.continuous_comp hc) (fun n ↦ ?_) ?_
  · have hm := ((measurable_toChart t t).comp_aemeasurable (hn n)).fst
    exact (hm.fst.const_mul _).prodMk (hm.snd.const_mul _)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  suffices hh : ∀ᶠ i in highProbability P, ‖report t t T i.1 i.2 -
      (ratio loc t t * (report t t T i.1 i.2).2,(report t t T i.1 i.2).2)‖ < ε by
    simpa only [not_lt,sub_zero,Function.comp_apply] using highProbability_iff.mp hh
  filter_upwards [line s hd] with i hi
  rw [← hi, Prod.mk.eta, sub_self, norm_zero]
  exact hε

def loss (t c : ℝ) (z : Experiment) :=
  (peak (1/t) z.1).2 + (peak (1/t) z.2.1).2 - gain (1/t) c (z.1,z.2.1)

def sampleLoss (s : IIDSample P unitLaw) (ht : t ∈ Frac) (T : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  oracleGain s ht ht n w - (objective t t (leftGaps s t t) n w (report t t T n w).1 +
    objective t t (rightGaps s t t) n w (report t t T n w).2)

private theorem losses (s : IIDSample P unitLaw) (ht : t ∈ Frac)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Maximizes (leftGaps s t t) Q)
    (hn : ∀ n, AEMeasurable (T n) P) (g : Held s t t (restricted loc t t) T) :
    TendstoInDistribution (fun n w ↦ (sampleLoss s ht T n w, fluctuation t t Q n w))
      atTop (fun z : Experiment ↦ (loss t (ratio loc t t) z,z.2.2))
      (fun _ ↦ P) (experimentLaw t t) := by
  obtain ⟨hd,_,_,he⟩ := balance s ht g
  have hp := peaks s ht hn (ratio_ne ht ht loc) hd he
  let F (x : (Pair × Pair × Pair × V) × ℝ) :=
    (x.1.1.2 + x.1.2.1.2 - (x.1.2.2.1.2 + x.2 * x.1.2.2.1.1),x.1.2.2.2)
  have hc : Continuous F := by unfold F; fun_prop
  have hl := hp.continuous_comp_prodMk_of_tendstoInMeasure_const hc he
    (tilt_measurable s t _ hn)
  have hl' := hl.congr (fun _ ↦ ae_of_all P fun _ ↦ rfl)
    (show _ =ᵐ[experimentLaw t t] fun z : Experiment ↦ (loss t (ratio loc t t) z,z.2.2) from
      ae_of_all _ fun z ↦ by simp [F,loss])
  have hz : TendstoInMeasure P (fun n w ↦ sampleLoss s ht T n w -
      (F ((((roots s ht ht n w).1,objective t t (leftGaps s t t) n w (roots s ht ht n w).1),
          ((roots s ht ht n w).2,objective t t (rightGaps s t t) n w (roots s ht ht n w).2),
          ((report t t T n w).2,tilted (objective t t (leftGaps s t t) n w)
            (objective t t (rightGaps s t t) n w) (ratio loc t t)
            (tilt s t (ratio loc t t) T n w) (report t t T n w).2),
          normalizedScore s (influence t t) n w),tilt s t (ratio loc t t) T n w)).1)
      atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp only [F,tilted,sub_add_cancel,sub_zero]
    simp_rw [← not_lt (b := ε)]
    suffices hh : ∀ᶠ i in highProbability P, ‖sampleLoss s ht T i.1 i.2 -
        (oracleGain s ht ht i.1 i.2 - (objective t t (leftGaps s t t) i.1 i.2
          (ratio loc t t * (report t t T i.1 i.2).2) +
          objective t t (rightGaps s t t) i.1 i.2 (report t t T i.1 i.2).2))‖ < ε by
      exact highProbability_iff.mp hh
    filter_upwards [line s hd] with i hi
    simp only [sampleLoss, hi, oracleGain, objective, sub_self, norm_zero, hε]
  have hmeas (n : ℕ) : AEMeasurable (sampleLoss s ht T n) P := by
    have ho := (hp.forall_aemeasurable n).fst.snd.add (hp.forall_aemeasurable n).snd.fst.snd
    have hu := ((measurable_toChart t t).comp_aemeasurable (hn n)).fst
    have h₁ (i) := ((leftGaps s t t).law i).aemeasurable
    have h₂ (i) := ((rightGaps s t t).law i).aemeasurable
    apply ho.sub
    unfold objective Window.sampleLog Window.logMark Window.sampleDistance report scaledReport
    fun_prop
  exact limit_of_sub_tendstoInMeasure hl'
    (fun n ↦ (hmeas n).prodMk (fluctuation_measurable hm n))
    (pair_small hz (asymptotic_linearity s ht ht hm h))

theorem equal_profile (s : IIDSample P unitLaw) (ht : t ∈ Frac)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Maximizes (leftGaps s t t) Q)
    (hn : ∀ n, AEMeasurable (T n) P) (g : Held s t t (restricted loc t t) T) :
    TendstoInDistribution (FKMLProfile.statistic s t t Q T) atTop
      (fun z : Experiment ↦ 2 * (quadratic t t z.2.2 + loss t (ratio loc t t) z))
      (fun _ ↦ P) (experimentLaw t t) := by
  have hc : Continuous (fun x : ℝ × V ↦ 2 * (quadratic t t x.2 + x.1)) := by
    unfold quadratic
    fun_prop
  have hl := (losses s ht hm h hn g).continuous_comp hc
  refine limit_of_sub_tendstoInMeasure hl (fun n ↦
    ((gain_measurable s t t hm n).sub (gain_measurable s t t hn n)).const_mul 2) ?_
  have h₁ := (FKMLJoint.mle s ht ht hm h).2
  unfold GainExpansion at h₁
  obtain ⟨_,ha,hb,_⟩ := balance s ht g
  have hg := equal_gain s ht g (boundedInProbability_of_limit (equal_endpoints s ht hn g)) ha hb
  have he := (h₁.sub hg).const_mul 2
  rw [sub_zero, mul_zero] at he
  have hd : Tendsto (fun i ↦ FKMLProfile.statistic s t t Q T i.1 i.2 -
      2 * (quadratic t t (fluctuation t t Q i.1 i.2) + sampleLoss s ht T i.1 i.2))
      (highProbability P) (𝓝 0) := by
    refine he.congr fun i ↦ ?_
    unfold FKMLProfile.statistic FKMLJoint.gain sampleLoss
    ring
  rw [tendstoInMeasure_iff_norm]
  intro δ hδ
  simpa only [Function.comp_apply, Metric.mem_ball, dist_zero_right, sub_zero, not_lt]
    using highProbability_iff.mp (hd.eventually (Metric.ball_mem_nhds _ hδ))

end Asymptotics.FKMLLinked
