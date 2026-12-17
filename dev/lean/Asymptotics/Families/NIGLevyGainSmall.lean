module

public import Asymptotics.Families.NIGLevyBonus
import Mathlib.Tactic

set_option linter.style.header false

/-! # The common tempering gain at a consistent Lévy base

Every consistent perturbation of the shape, threshold and noise gets
the same first-order profile bonus driven by the normalized sample sum.

## Deviations

The formula for the gain is totalized. The approximation itself needs
neither feasibility nor optimality of the base.
-/

@[expose] public section
open Set Filter Topology ProbabilityTheory
open MeasureTheory hiding average
namespace Asymptotics.NIGLevyExpansion
open NIGContinuationIGLaw NIGLevyProfile NIGLevyJoint Face

variable {h : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem bonus_event (hh : 0 < h) (s : IIDSample P (law h 0)) (u : ℕ → Ω → V)
    (hc : TendstoInMeasure P u atTop (fun _ ↦ 0)) (hm : ∀ n, AEMeasurable (u n) P)
    {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P, 0 < average (fun j ↦ data s i.1 i.2 j - (u i.1 i.2) 1) ∧
      ‖bonus s i.1 i.2 (u i.1 i.2) - h / (2 * total s i.1 i.2)‖ < ε := by
  let _ := NIGLevyLaw.probability hh
  let w (n : ℕ) (ω : Ω) := average (fun j ↦ data s n ω j - (u n ω) 1)
  let err (n : ℕ) (ω : Ω) := bonus s n ω (u n ω) - h / (2 * total s n ω)
  let bad (n : ℕ) (ω : Ω) := ¬ (0 < w n ω ∧ ‖err n ω‖ < ε)
  have hs := sum_limit hh s
  have ht := hs.prodMk_of_tendstoInMeasure_const _ _ _ hc hm
  rw [highProbability_iff]
  suffices hd : TendstoInDistribution (fun n ω ↦ if bad n ω then (1 : ℝ) else 0)
      atTop (fun _ ↦ (0 : ℝ)) (fun _ ↦ P) (law h 0) by
    simpa only [ofPred_false, measure_empty] using
      BinaryDecision.indicator_tendsto bad (fun _ ↦ False) hd
  apply limit_of_successful_sequences (D := fun _ _ ↦ True) ht _ aemeasurable_const (by simp)
  · filter_upwards [NIGLevyLaw.positive_side h] with T hT k ω hk _ hz
    have hsum : Tendsto (fun j ↦ (∑ i, data s (k j) (ω j) i) / (k j : ℝ) ^ 2)
        atTop (𝓝 T) := by
      apply hz.fst_nhds.congr
      intro j
      simp only [data,total,div_eq_inv_mul,Fin.sum_univ_eq_sum_range
        (fun i ↦ s.obs i (ω j)) (k j)]
    have hv (i : Fin 3) : Tendsto (fun j ↦ u (k j) (ω j) i) atTop (𝓝 0) :=
      ((EuclideanSpace.proj (𝕜 := ℝ) i).continuous.tendsto (0 : V)).comp hz.snd_nhds
    have hw : Tendsto (fun j ↦ w (k j) (ω j) / k j) atTop (𝓝 T) := by
      apply (shifted_average (S := fun j ↦ ∑ i, data s (k j) (ω j) i) hk hsum (hv 1)).congr'
      filter_upwards [hk.eventually (eventually_gt_atTop 0)] with j hn
      have hn' : 0 < (k j : ℝ) := by exact_mod_cast hn
      simp only [w,average,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_fin,nsmul_eq_mul]
      rw [sub_div _ (_ * _) _,mul_div_cancel_left₀ _ hn'.ne']
    have hh' := (hv 0).const_add h
    rw [add_zero] at hh'
    have hd := D_limit hk hh' (hv 2) hw hT
    have hg := hh'.div (hd.add hw) (add_pos hT hT).ne'
    have hb : Tendsto (fun j ↦ bonus s (k j) (ω j) (u (k j) (ω j))) atTop
        (𝓝 (h / (2*T))) := by
      rw [two_mul]
      apply hg.congr
      intro j
      simp only [Pi.div_apply,bonus,gain,w,← add_div,div_div_eq_mul_div,← mul_div_assoc,mul_comm]
    have ht' : Tendsto (fun j ↦ total s (k j) (ω j)) atTop (𝓝 T) := hz.fst_nhds
    have her := hb.sub (tendsto_const_nhds (x := h) |>.div (ht'.const_mul 2) (by positivity))
    rw [sub_self] at her
    apply tendsto_const_nhds.congr'
    filter_upwards [hk.eventually (eventually_gt_atTop 0), hw.eventually (lt_mem_nhds hT),
      her.norm.eventually (gt_mem_nhds (by simpa using he))] with j hn hp hf
    have hn' : 0 < (k j : ℝ) := by exact_mod_cast hn
    have hp' : 0 < w (k j) (ω j) := by simpa only [zero_mul] using (lt_div_iff₀ hn').mp hp
    exact (ite_eq_right (not_not.mpr ⟨hp',hf⟩)).symm
  · intro n
    have hy (i : Fin n) : AEMeasurable (fun ω ↦ data s n ω i) P := (s.law i.val).aemeasurable
    have hu := hm n
    have hw : AEMeasurable (w n) P := by unfold w average; fun_prop
    have ht' := hs.forall_aemeasurable n
    have herr : AEMeasurable (err n) P := by
      unfold err bonus gain D average
      fun_prop
    have hi : Measurable (fun p : ℝ × ℝ ↦ if ¬ (0 < p.1 ∧ ‖p.2‖ < ε) then (1 : ℝ) else 0) :=
      Measurable.ite ((measurableSet_lt measurable_const measurable_fst).inter
        (measurableSet_lt measurable_snd.norm measurable_const)).compl
        measurable_const measurable_const
    exact hi.comp_aemeasurable (hw.prodMk herr)

theorem positive_average (hh : 0 < h) (s : IIDSample P (law h 0)) (u : ℕ → Ω → V)
    (hc : TendstoInMeasure P u atTop (fun _ ↦ 0)) (hm : ∀ n, AEMeasurable (u n) P) :
    ∀ᶠ i in highProbability P, 0 < average (fun j ↦ data s i.1 i.2 j - (u i.1 i.2) 1) :=
  (bonus_event hh s u hc hm zero_lt_one).mono fun _ hi ↦ hi.1

theorem bonus_small (hh : 0 < h) (s : IIDSample P (law h 0)) (u : ℕ → Ω → V)
    (hc : TendstoInMeasure P u atTop (fun _ ↦ 0)) (hm : ∀ n, AEMeasurable (u n) P) :
    TendstoInMeasure P (fun n ω ↦ bonus s n ω (u n ω) - h / (2 * total s n ω)) atTop
      (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  simpa only [sub_zero,not_lt] using
    highProbability_iff.mp ((bonus_event hh s u hc hm hε).mono fun _ hi ↦ hi.2)

end Asymptotics.NIGLevyExpansion
