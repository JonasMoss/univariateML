module

public import Asymptotics.Families.FKMLCrossGain
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Likelihood ratios for selected FKML endpoint gains

A restricted gain that retains only selected power maxima gives a twice
log likelihood loss consisting of the Gaussian quadratic and the omitted
power gains. If both endpoints are mobile, only the quadratic remains.

## Deviations
The restricted gain approximation is an input. Both shapes at truth
must lie strictly between one half and one.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
open Asymptotics.Edge Asymptotics.Endpoint Asymptotics.FKMLJoint
namespace Asymptotics.FKMLCross

attribute [local instance] poissonLaw_probability
variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {Q T : ℕ → Ω → Chart}

def lrLimit (t r : ℝ) (a b : Bool) (z : Experiment) :=
  2 * (quadratic t r z.2.2 + keep (!a) (peak (1 / t) z.1).2 +
    keep (!b) (peak (1 / r) z.2.1).2)

private theorem gain_pair (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Maximizes (leftGaps s t r) Q) (a b : Bool) :
    TendstoInDistribution
      (fun n w ↦ (selectedGain s ht hr a b n w, fluctuation t r Q n w)) atTop
      (fun z : Experiment ↦ (keep a (peak (1 / t) z.1).2 + keep b (peak (1 / r) z.2.1).2,
        z.2.2)) (fun _ ↦ P) (experimentLaw t r) := by
  have hc : Continuous (fun x : Pair × Pair × V ↦
      (keep a x.1.2 + keep b x.2.1.2, x.2.2)) := by
    cases a <;> cases b <;> simp only [keep, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  have hp := (optimized_joint s ht hr (finite_law s ht hr)).continuous_comp hc
  have hz : TendstoInMeasure P (fun (_ : ℕ) (_ : Ω) ↦ (0 : ℝ)) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  refine limit_of_sub_tendstoInMeasure hp
    (fun n ↦ (hp.forall_aemeasurable n).fst.prodMk (fluctuation_measurable hm n)) ?_
  change TendstoInMeasure P (fun n w ↦ (selectedGain s ht hr a b n w, fluctuation t r Q n w) -
      (selectedGain s ht hr a b n w, normalizedScore s (influence t r) n w)) atTop (fun _ ↦ 0)
  simpa only [Prod.mk_sub_mk, sub_self] using pair_small hz (asymptotic_linearity s ht hr hm h)

theorem lr_limit (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Maximizes (leftGaps s t r) Q)
    (hn : ∀ n, AEMeasurable (T n) P) {a b : Bool}
    (hg : Tendsto (fun i ↦ gain s t r T i.1 i.2 - selectedGain s ht hr a b i.1 i.2)
      (highProbability P) (𝓝 0)) :
    TendstoInDistribution (FKMLProfile.statistic s t r Q T) atTop (lrLimit t r a b)
      (fun _ ↦ P) (experimentLaw t r) := by
  have hc : Continuous (fun x : ℝ × V ↦ 2 * (quadratic t r x.2 + x.1)) := by
    unfold quadratic
    fun_prop
  have hl := (gain_pair s ht hr hm h (!a) (!b)).continuous_comp hc
  have hl' := hl.congr (fun n ↦ ae_of_all P fun _ ↦ rfl)
    (show _ =ᵐ[experimentLaw t r] lrLimit t r a b from
      ae_of_all _ fun x ↦ congrArg (fun y : ℝ ↦ 2 * y) (add_assoc _ _ _).symm)
  refine limit_of_sub_tendstoInMeasure hl' (fun n ↦
    ((gain_measurable s t r hm n).sub (gain_measurable s t r hn n)).const_mul 2) ?_
  have h₁ := (mle s ht hr hm h).2
  unfold GainExpansion at h₁
  have he := (h₁.sub hg).const_mul 2
  rw [sub_zero, mul_zero] at he
  have hd : Tendsto (fun i ↦ FKMLProfile.statistic s t r Q T i.1 i.2 -
      2 * (quadratic t r (fluctuation t r Q i.1 i.2) + selectedGain s ht hr (!a) (!b) i.1 i.2))
      (highProbability P) (𝓝 0) := by
    refine he.congr fun i ↦ ?_
    cases a <;> cases b <;> simp only [FKMLProfile.statistic, gain, selectedGain,
      oracleGain, keep, Bool.not_true, Bool.not_false, Bool.false_eq_true, ↓reduceIte] <;> ring
  rw [tendstoInMeasure_iff_norm]
  intro δ hδ
  simpa only [Function.comp_apply, Metric.mem_ball, dist_zero_right, sub_zero, not_lt]
    using highProbability_iff.mp (hd.eventually (Metric.ball_mem_nhds _ hδ))

theorem both_law (ht : t ∈ Frac) (hr : r ∈ Frac) :
    (experimentLaw t r).map (lrLimit t r true true) = chiSquareLaw 2 := by
  have h : lrLimit t r true true = (FKMLProfile.loss t r 0 ∘ Prod.snd) ∘ Prod.snd := by
    funext z
    simp [lrLimit, keep, FKMLProfile.loss, FKMLProfile.project, FKMLProfile.project_fixed]
  have hm : Measurable (FKMLProfile.loss t r 0) := by
    unfold FKMLProfile.loss FKMLProfile.project quadratic
    fun_prop
  rw [h, ← Measure.map_map (hm.comp measurable_snd) measurable_snd,
    ← Measure.map_map hm measurable_snd, experimentLaw, Measure.map_snd_prod,
    measure_univ, one_smul, Measure.map_snd_prod, measure_univ, one_smul,
    FKMLProfile.loss_law ht hr, ite_eq_left rfl]

theorem wilks_of_both (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Maximizes (leftGaps s t r) Q)
    (hn : ∀ n, AEMeasurable (T n) P)
    (hg : Tendsto (fun i ↦ gain s t r T i.1 i.2 - selectedGain s ht hr true true i.1 i.2)
      (highProbability P) (𝓝 0)) :
    TendstoInDistribution (FKMLProfile.statistic s t r Q T) atTop id (fun _ ↦ P)
      (chiSquareLaw 2) := by
  have hl := lr_limit s ht hr hm h hn hg
  refine ⟨hl.forall_aemeasurable, aemeasurable_id, ?_⟩
  simpa only [Measure.map_id, both_law ht hr] using hl.tendsto

end Asymptotics.FKMLCross
