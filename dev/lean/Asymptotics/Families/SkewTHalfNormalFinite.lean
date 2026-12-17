module

public import Asymptotics.Families.SkewTHalfFinite
public import Asymptotics.Families.SkewTHalfSelected

set_option linter.style.header false

/-! # Finite skew-Student maximum likelihood at a half-normal truth

An ordinary maximum needs a smooth slant and strictly positive inverse
degrees of freedom. In the limit the two decisions use independent
spacings and Gaussian scores. The latter decision has probability one
half. A rule preferring ordinary maximizers handles possible sample ties.

## Deviations

Degrees of freedom are restricted to [1,∞) in the ordinary fit. The
Gaussian endpoint is included in the auxiliary closure comparison.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.SkewTHalfNormalFinite

open TwoPieceStudentRegular (V)
open HalfStudentFiniteTruth (Q)
open HalfSkewStudentConfine (truth)
open SkewTHalfAttainment SkewTHalfFinite SkewTHalfReported
open SkewTHalfUnique (winner measurable_winner)
open SkewTHalfLaw (Vec limitLaw)
open SkewTHalfAgreement (Report)
open SkewTHalfMoments (info)
open SkewTHalfDecisionBound (contact)
open SkewTHalfIndependence (indicator_tendsto)
open SkewTHalfHard (exists_hard)
open SkewTHalfSelected (output result)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {b : ℝ}

theorem normal_mem : (0 : ℝ) ∈ Icc (0 : ℝ) 1 := ⟨le_rfl, zero_le_one⟩

private noncomputable def ordinary (x : ((Report × Vec) × ℝ × ℝ) × ℝ) :=
  (1 - x.1.1.1.2.2.2) * (1 - x.2)

private theorem ordinary_eq (p q : Prop) [Decidable p] [Decidable q]
    (x : ((Report × Vec) × ℝ × ℝ) × ℝ)
    (hp : x.1.1.1.2.2.2 = if p then 1 else 0) (hq : x.2 = if q then 1 else 0) :
    ordinary x = if ¬p ∧ ¬q then 1 else 0 := by
  rw [ordinary, hp, hq]
  by_cases h : p <;> by_cases g : q <;> simp [h, g]

private theorem law (hb : 0 < b) (s : IIDSample P (Q b 0)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | m.estimate n ω 2 ≠ 1 ∧ m.estimate n ω 3 ≠ 0})
      atTop (𝓝 ((1 - stdExpSpace {x | winner normal_mem x = 0}) / 2)) := by
  classical
  obtain ⟨r, hr⟩ := exists_hard hb normal_mem s
  have h := SkewTHalfSelected.global_law hb normal_mem (by simp) s m hf r hr
  have hF : Continuous ordinary := by unfold ordinary; fun_prop
  have hm : MeasurableSet {x | winner normal_mem x = 0} :=
    measurableSet_eq_fun (measurable_winner normal_mem) measurable_const
  have hz := SkewTHalfSign.contact_measurable 0
  have he : limitLaw b 0 {z | winner normal_mem z.1 ≠ 0 ∧ ¬ contact 0 z.2} =
      (1 - stdExpSpace {x | winner normal_mem x = 0}) / 2 := by
    change (stdExpSpace.prod (multivariateGaussian 0 (info b 0)))
      ({x | winner normal_mem x = 0}ᶜ ×ˢ {z | contact 0 z}ᶜ) = _
    rw [Measure.prod_prod, prob_compl_eq_one_sub hm, prob_compl_eq_one_sub hz,
      SkewTHalfSign.half hb normal_mem, ENNReal.sub_half ENNReal.one_ne_top,
      one_div, div_eq_mul_inv]
  rw [← he]
  apply indicator_tendsto (μ := limitLaw b 0)
    (fun n ω ↦ m.estimate n ω 2 ≠ 1 ∧ m.estimate n ω 3 ≠ 0)
    (fun z ↦ winner normal_mem z.1 ≠ 0 ∧ ¬ contact 0 z.2)
  refine (h.continuous_comp hF).congr ?_ ?_
  · exact fun n ↦ ae_of_all _ fun ω ↦ ordinary_eq (m.estimate n ω 2 = 1)
      (m.estimate n ω 3 = 0) (output s m r n ω) rfl rfl
  · exact ae_of_all _ fun z ↦ ordinary_eq (winner normal_mem z.1 = 0)
      (contact 0 z.2) (result normal_mem z) rfl rfl

theorem finite_translated (right : Bool) (e : ℝ) (hb : 0 < b)
    (s : IIDSample P (translatedLaw right e b 0)) :
    Tendsto (fun n ↦ P {ω | finiteMLE (fun i : Fin n ↦ s.obs i.val ω)})
      atTop (𝓝 ((1 - stdExpSpace {x | winner normal_mem x = 0}) / 2)) := by
  obtain ⟨m, hm⟩ := exists_translated_prefer_finite right e s
  have hf : Tendsto (fun n ↦ P {ω | ¬ translatedFit right e s n ω (m.estimate n ω)})
      atTop (𝓝 0) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_ge_atTop 3] with n hn
    exact (ae_iff.mp ((hm n hn).mono fun _ h ↦ h.1)).symm
  let q := (inwardEstimator right e m).estimate
  have hc : Continuous (fun v : V ↦ v 2) := PiLp.continuous_apply 2 _ 2
  have hs := hc.continuousAt.eventually
    (lt_mem_nhds (show 0 < (truth b 0) 2 by norm_num [truth]))
  obtain ⟨r, hr, hball⟩ := Metric.mem_nhds_iff.mp hs
  have hcons := translated_consistent right e hb normal_mem s m hf
  rw [Consistent, tendstoInMeasure_iff_dist] at hcons
  have hU := law hb (inwardSample right e s) (inwardEstimator right e m)
    (tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf
      (Eventually.of_forall fun _ ↦ bot_le)
      (Eventually.of_forall fun n ↦ measure_mono
        (fun ω hbad hgood ↦ hbad (global_fit_inward right e s n ω hgood))))
  have hL := ENNReal.Tendsto.sub hU (hcons r hr) (Or.inr (by simp))
  rw [tsub_zero] at hL
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' hL hU ?_ ?_
  · filter_upwards [eventually_ge_atTop 3] with n hn
    apply tsub_le_iff_right.mpr
    refine (measure_mono_ae ?_).trans (measure_union_le _ _)
    filter_upwards [hm n hn] with ω hω h
    by_cases hd : r ≤ dist (q n ω) (truth b 0)
    · exact Or.inr hd
    have hsl := hball (Metric.mem_ball.mpr (not_le.mp hd))
    have hv := inward_mem right e hω.1.1
    apply Or.inl
    apply (translated_iff right e s n ω).mpr
    apply hω.2.mpr
    apply (finite_inward right e hω.1.1).mpr
    change |q n ω 2| < 1 ∧ 0 < q n ω 3
    rw [abs_of_pos (show 0 < q n ω 2 from hsl)]
    exact ⟨lt_of_le_of_ne hv.2.1.2 h.1, lt_of_le_of_ne hv.2.2.1 h.2.symm⟩
  · filter_upwards [eventually_ge_atTop 3] with n hn
    apply measure_mono_ae
    filter_upwards [hm n hn] with ω hω h
    have hi := hω.2.mp ((translated_iff right e s n ω).mp h)
    obtain ⟨hv, ht⟩ := (finite_inward right e hω.1.1).mp hi
    exact ⟨(abs_lt.mp hv).2.ne, ht.ne'⟩

/-- In terms of the Gaussian edge experiment this is half the limiting
chance of finite-slant attainment in the corresponding skew-normal fit. -/
theorem finite_gaussian (right : Bool) (e : ℝ) (hb : 0 < b)
    (s : IIDSample P (translatedLaw right e b 0)) :
    Tendsto (fun n ↦ P {ω | finiteMLE (fun i : Fin n ↦ s.obs i.val ω)})
      atTop (𝓝 ((1 - stdExpSpace {x | LeftEMGEdgeWinner.winner x = 0}) / 2)) := by
  have he : stdExpSpace {x | winner normal_mem x = 0} =
      stdExpSpace {x | LeftEMGEdgeWinner.winner x = 0} := by
    apply measure_congr
    filter_upwards [SkewTHalfUnique.winner_zero normal_mem] with x hx
    simp only [hx.1]
  rw [← he]
  exact finite_translated right e hb s

end Asymptotics.SkewTHalfNormalFinite
