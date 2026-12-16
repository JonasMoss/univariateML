module

public import Asymptotics.Families.GEVUnitContact
public import Asymptotics.Families.GEVUnitFit
public import Asymptotics.Families.GPDUnitProfile
import all Asymptotics.Endpoint.GEVEdge
import Mathlib.Analysis.Convex.SpecificFunctions.Basic

set_option linter.style.header false

/-!
# The regular part of the GEV endpoint score

A fractional inverse moment controls the entire small-distance region.
This gives uniform convergence even for a random endpoint arbitrarily
close to the extreme, where the individual terms need not approach one.

## Deviations

The exponent approaches one from above, including equality, and
the fitted scale stays within a fixed factor of the true scale.
Only nonnegative shifted distances are included.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory

namespace Asymptotics.Endpoint.GEV.UnitScale

open Face

variable {n : ℕ} {a b u r σ K : ℝ}

theorem drift_upper (D : Fin n → ℝ) (hn : 0 < n) (ha : 0 < a) (hσ : a / 2 ≤ σ)
    (hb : 1 ≤ b) (hb' : b ≤ 2) (hu : u ≤ 1) (hs : ∀ i, 0 ≤ D i + u)
    (hK : ∑ i, ((D i + 1) / (a / 2)) ≤ n * K) :
    drift D σ u b ≤ 1 + (b-1) * K := by
  have hσb : a / 2 ≤ σ*b := by nlinarith
  have hp : 0 < a / 2 := by positivity
  have hw := sub_nonneg.mpr hb
  rw [drift, div_le_iff₀ (by positivity : 0 < (n : ℝ))]
  calc
    _ ≤ ∑ i, (1 + (b-1) * ((D i + 1) / (a / 2))) := by
      apply Finset.sum_le_sum
      intro i _
      let x := (D i+u)/(σ*b)
      have hx : 0 ≤ x := div_nonneg (hs i) (hp.le.trans hσb)
      have he : x ≤ (D i + 1) / (a / 2) :=
        (div_le_div_of_nonneg_left (hs i) hp hσb).trans
          (div_le_div_of_nonneg_right (by linarith) hp.le)
      have h := rpow_one_add_le_one_add_mul_self (show -1 ≤ x-1 by linarith)
        hw (by linarith)
      rw [show 1+(x-1) = x by ring] at h
      exact h.trans (by gcongr; linarith)
    _ ≤ _ := by
      rw [Finset.sum_add_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
        nsmul_eq_mul, ← Finset.mul_sum]
      linarith only [mul_le_mul_of_nonneg_left hK hw]

theorem drift_lower (D : Fin n → ℝ) (hn : 0 < n) (hd : ∀ i, 0 < D i)
    (ha : 0 < a) (hσ : 0 < σ) (hσ' : σ ≤ 2 * a) (hb : 1 ≤ b) (hb' : b ≤ 2)
    (hr : 0 < r) (hu : -(r / 2) ≤ u) (hs : ∀ i, 0 ≤ D i + u)
    (hK : ∑ i, GPDJoint.Unit.moment (D i) ≤ n * K) :
    min 1 ((r/(8*a)) ^ (b-1)) - r ^ (3/4 : ℝ) * K ≤ drift D σ u b := by
  have hw := sub_nonneg.mpr hb
  have hσb : 0 < σ*b := mul_pos hσ (by linarith)
  have hσa : σ*b ≤ 4*a := by nlinarith
  have hp := rpow_pos_of_pos hr (3/4 : ℝ)
  rw [drift, le_div_iff₀ (by positivity : 0 < (n : ℝ))]
  calc
    _ ≤ ∑ i, (min 1 ((r/(8*a)) ^ (b-1)) - r ^ (3/4 : ℝ) * GPDJoint.Unit.moment (D i)) := by
      rw [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
        nsmul_eq_mul, ← Finset.mul_sum]
      linarith only [mul_le_mul_of_nonneg_left hK hp.le]
    _ ≤ _ := by
      apply Finset.sum_le_sum
      intro i _
      rcases le_total (D i) r with hi | hi
      · have hc : 1 ≤ r ^ (3/4 : ℝ) * GPDJoint.Unit.moment (D i) := by
          rw [GPDJoint.Unit.moment, rpow_neg (hd i).le, ← div_eq_mul_inv,
            one_le_div (rpow_pos_of_pos (hd i) _)]
          exact rpow_le_rpow (hd i).le hi (by norm_num)
        exact (sub_nonpos.mpr ((min_le_left _ _).trans hc)).trans
          (rpow_nonneg (div_nonneg (hs i) hσb.le) _)
      have he : r/(8*a) ≤ (D i+u)/(σ*b) := by
        apply le_trans _ (div_le_div_of_nonneg_left (hs i) hσb hσa)
        field_simp
        linarith
      have hm : 0 ≤ GPDJoint.Unit.moment (D i) := rpow_nonneg (hd i).le _
      exact (sub_le_self _ (mul_nonneg hp.le hm)).trans
        ((min_le_right _ _).trans (rpow_le_rpow (by positivity) he hw))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem mean_bound {ν : Measure ℝ} [IsProbabilityMeasure ν] (D : IIDSample P ν)
    {f : ℝ → ℝ} (hm : Measurable f) (hi : Integrable f ν) :
    ∃ K > (0 : ℝ), ∀ᶠ nw in highProbability P,
      ∑ i : Fin nw.1, f (D.obs i nw.2) ≤ nw.1 * K := by
  let K := ∫ x, f x ∂ν
  have hc : Consistent P (empiricalMean D f) K :=
    tendstoInMeasure_of_tendsto_ae (fun n ↦ by
      unfold empiricalMean
      exact ((Finset.aemeasurable_fun_sum (Finset.range n) fun i _ ↦
        hm.comp_aemeasurable (D.law i).aemeasurable).const_smul (n : ℝ)⁻¹).aestronglyMeasurable)
      (D.empiricalMean_tendsto_ae hm hi)
  refine ⟨|K| + 1, by positivity, ?_⟩
  filter_upwards [(highProbability_tendsto hc).eventually
    (Iio_mem_nhds ((le_abs_self K).trans_lt (lt_add_one _))),
    highProbability_atTop P (eventually_gt_atTop (0 : ℕ))] with nw hh hn
  change empiricalMean D f nw.1 nw.2 < |K| + 1 at hh
  rw [empiricalMean, smul_eq_mul, ← Fin.sum_univ_eq_sum_range] at hh
  exact ((inv_mul_lt_iff₀ (by positivity : 0 < (nw.1 : ℝ))).mp hh).le


theorem uniform_drift (ha : 0 < a) (s : IIDSample P (distanceLaw a 1)) :
    ∃ K > (0 : ℝ), ∀ δ > (0 : ℝ), ∃ η > (0 : ℝ), ∀ᶠ nw in highProbability P,
      let D := fun i : Fin nw.1 ↦ s.obs i nw.2
      (∀ i, 0 < D i) ∧ (∑ i, GPDJoint.Unit.moment (D i) ≤ nw.1 * K) ∧
      ∀ σ u b : ℝ, a/2 ≤ σ → σ ≤ 2*a → |u| < η → 1 ≤ b → b < 1+η →
        (∀ i, 0 ≤ D i + u) →
        |drift D σ u b - 1| ≤ δ ∧ drift D σ u b ≤ 1 + (b-1) * K := by
  let := distanceLaw_probability (α := 1) ha
  have hi : Integrable id (distanceLaw a 1) := by
    rw [unit_distance ha]
    let := isProbabilityMeasure_expMeasure (inv_pos.mpr ha)
    exact (Threshold.exponential_moments (inv_pos.mpr ha)).1.integrable one_le_two
  obtain ⟨B,hB,hupper⟩ := mean_bound s (f := fun d ↦ (d+1)/(a/2))
    (by fun_prop) ((hi.add (integrable_const 1)).div_const _)
  have hm : Integrable GPDJoint.Unit.moment (distanceLaw a 1) :=
    SupportFractionalInverseMoment.integrable_rpow_neg (edgeLaw ha one_pos)
      (edgeDensity_one_le ha le_rfl) (by norm_num) (by norm_num)
  obtain ⟨C,hC,hlower⟩ := mean_bound s (by unfold GPDJoint.Unit.moment; fun_prop) hm
  have hs : ∀ᵐ w ∂P, ∀ i, 0 < s.obs i w := by
    apply ae_all_iff.mpr
    intro i
    have h := (edgeLaw ha one_pos).distance_pos
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  let K := max B C
  have hK : 0 < K := hB.trans_le (le_max_left _ _)
  refine ⟨K,hK,?_⟩
  intro δ hδ
  have hsmall : ContinuousAt (fun r : ℝ ↦ r ^ (3/4 : ℝ) * K) 0 := by fun_prop
  have he : (0 : ℝ) ^ (3/4 : ℝ) * K < δ/2 := by
    rw [zero_rpow (by norm_num : (3/4 : ℝ) ≠ 0), zero_mul]
    positivity
  obtain ⟨r,hr,hr'⟩ := (eventually_mem_nhdsWithin.and
    (hsmall.continuousWithinAt (s := Ioi 0) (Iio_mem_nhds he))).exists
  change 0 < r at hr
  change r ^ (3/4 : ℝ) * K < δ/2 at hr'
  have hz : ContinuousAt (fun b : ℝ ↦ (r/(8*a)) ^ (b-1)) 1 := by fun_prop
  obtain ⟨ε,hε,hball⟩ := Metric.mem_nhds_iff.mp
    (hz (Ioi_mem_nhds (show 1-δ/2 < (r/(8*a)) ^ ((1 : ℝ)-1) by
      rw [sub_self, rpow_zero]; linarith)))
  let η := min (min 1 (r/2)) (min ε (δ/K))
  have hη : 0 < η := by unfold η; positivity
  refine ⟨η,hη,?_⟩
  filter_upwards [hupper, hlower, highProbability_atTop P (eventually_gt_atTop (0 : ℕ)),
    highProbability_of_ae (P := P) (Q := fun nw ↦ ∀ i, 0 < s.obs i nw.2)
      (Eventually.of_forall fun _ ↦ hs)] with nw hu hl hn hd
  let D := fun i : Fin nw.1 ↦ s.obs i nw.2
  have hl' : ∑ i, GPDJoint.Unit.moment (D i) ≤ nw.1 * K :=
    hl.trans (mul_le_mul_of_nonneg_left (le_max_right _ _) (Nat.cast_nonneg _))
  refine ⟨fun i ↦ hd i, hl', ?_⟩
  intro σ u b hσ hσ' hu' hb hb' hpos
  have hη₁ : η ≤ 1 := (min_le_left _ _).trans (min_le_left _ _)
  have hη₂ : η ≤ r/2 := (min_le_left _ _).trans (min_le_right _ _)
  have hη₃ : η ≤ ε := (min_le_right _ _).trans (min_le_left _ _)
  have hη₄ : η ≤ δ/K := (min_le_right _ _).trans (min_le_right _ _)
  obtain ⟨hum,hup⟩ := abs_lt.mp hu'
  have h₁ := drift_upper D hn ha hσ hb (by linarith) (by linarith : u ≤ 1) hpos
    (hu.trans (mul_le_mul_of_nonneg_left (le_max_left B C) (Nat.cast_nonneg _)))
  have h₂ := drift_lower D hn (fun i ↦ hd i) ha (by linarith : 0 < σ) hσ' hb
    (by linarith) hr (by linarith) hpos hl'
  have h₃ : 1-δ/2 < (r/(8*a)) ^ (b-1) :=
    hball (show b ∈ Metric.ball (1 : ℝ) ε by
      rw [Metric.mem_ball, Real.dist_eq, abs_of_nonneg (sub_nonneg.mpr hb)]
      linarith)
  have h₄ : 1-δ/2 ≤ min 1 ((r/(8*a)) ^ (b-1)) := le_min (by linarith) h₃.le
  have h₅ : (b-1)*K ≤ δ := (le_div_iff₀ hK).mp (by linarith)
  exact ⟨abs_le.mpr ⟨by linarith only [h₂,h₄,hr'], by linarith only [h₁,h₅]⟩, h₁⟩

end Asymptotics.Endpoint.GEV.UnitScale

end
