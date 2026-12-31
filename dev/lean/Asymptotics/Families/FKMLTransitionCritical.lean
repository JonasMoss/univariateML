module

public import Asymptotics.Families.FKMLTransitionFast
public import Asymptotics.Families.FKMLCriticalLocation
import all Asymptotics.Families.FKMLTransitionFast
import all Asymptotics.Families.FKMLMixedDrift
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global FKML fit with only the critical shape free

Issue #142. The opposite shape can range from one half up to one.
Fixing scale and location keeps the opposite endpoint fixed. The
centered score after removing the critical pole has finite variance.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLCritical

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {q : Chart} {Q : ℕ → Ω → Chart} {a b : Option ℝ} {t r : ℝ}

private def noise (t r p : ℝ) := remainder t r p - t * score t r p 1

private theorem noise_meas (t r : ℝ) : Measurable (noise t r) :=
  (measurable_remainder _ _).sub (measurable_const.mul
    ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).measurable.comp (measurable_score t r)))

private theorem noise_tight (s : IIDSample P unitLaw) (ht : t = 1/2)
    (hr : r ∈ Ico (1/2:ℝ) 1) :
    BoundedInProbability P (scaledSum s (noise t r) t) := by
  have ht' : t ∈ Ico (1/2:ℝ) 1 := by rw [ht]; constructor <;> norm_num
  have ht0 : t ∈ Ioo (0:ℝ) 1 := ⟨by linarith,ht'.2⟩
  have hr0 : r ∈ Ioo (0:ℝ) 1 := ⟨by linarith [hr.1],hr.2⟩
  have hd : r ∈ Icc (-1:ℝ) 1 := ⟨by linarith [hr.1],hr.2.le⟩
  have hs : MemLp (smoothTerm t r) 2 unitLaw := by
    let m := ∫ x, x⁻¹ ∂gapLaw t r
    apply (memLp_const (120 + |m|)).mono'
    · have hg := measurable_gap t r
      have hm := basePole_measurable t r
      unfold smoothTerm endpointScore FKMLFractionalDensity.score
      fun_prop
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
    simpa only [smoothTerm, basePole, poleTerm, add_zero, norm_eq_abs,
      show 1-2*t = 0 by linarith, rpow_zero, mul_one] using remainder_bound_wide ht' hr m hp
  have hm := FKMLJoint.moments_closed ht' hr
  have hc : MemLp (fun p ↦ FKMLJoint.component t r p) 2 unitLaw := by
    change MemLp (fun p ↦ FKMLJoint.central t r p 0) 2 unitLaw
    simpa [EuclideanSpace.inner_single_right] using hm.square_integrable (EuclideanSpace.single 0 1)
  have he : noise t r =ᵐ[unitLaw] fun p ↦ smoothTerm t r p - t * FKMLJoint.component t r p := by
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
    exact centered_identity ht0.1 hr0.1 hp
  have hi : MemLp (noise t r) 2 unitLaw := (hs.sub (hc.const_mul t)).ae_eq he.symm
  have hz : ∫ p, noise t r p ∂unitLaw = 0 := by
    have hc0 : ∫ p, FKMLJoint.component t r p ∂unitLaw = 0 := by
      change ∫ p, FKMLJoint.central t r p 0 ∂unitLaw = 0
      simpa [EuclideanSpace.inner_single_right] using hm.centered (EuclideanSpace.single 0 1)
    rw [integral_congr_ae he, integral_sub (hs.integrable (by norm_num))
      ((hc.const_mul t).integrable (by norm_num)), integral_const_mul, hc0, mul_zero, sub_zero]
    unfold smoothTerm
    rw [integral_sub ((endpointScore_integrable ht0 hr0).div_const _) (basePole_integrable ht0 hd),
      integral_div, endpointScore_mean_zero ht0 hr0, basePole_mean_zero ht0 hd, zero_div, sub_zero]
  rw [show scaledSum s (noise t r) t = normalizedScore s (noise t r) by
    funext n w
    simp only [scaledSum, normalizedScore, smul_eq_mul, sqrt_eq_rpow, ht, div_eq_inv_mul]]
  exact boundedInProbability_of_limit (FKMLRegular.centered_clt s (noise_meas _ _) hi hz)

private theorem control (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ico (1/2:ℝ) 1)
    (hstat : FastStationary s d q Q)
    (hk : q ∈ holds (some q.1.1) (some q.1.2) a b)
    (hs : side d b a = some (orient d q).2.2)
    (hf : HeldFit s hq q.1.1 (some q.1.2) a b Q) {k : ℝ} (hk' : 0 < k) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let x := orient d q
      let g := gaps s d q
      let v := scaledShift d q Q n w
      v ∈ FKMLJoint.region x.2.1 x.2.2 g n w ∧
      |residualAt g n w v + scaledSum (fromSide s d) (noise x.2.1 x.2.2) x.2.1 n w| ≤
        k * |residualAt g n w v - residualAt g n w 0| := by
  let x := orient d q
  let u := fromSide s d
  let ε := min k 1
  have hε : 0 < ε := lt_min hk' one_pos
  have hx := orient_domain d hq
  obtain ⟨W,hW,hI,h⟩ := fast_stationary_bound_of_event s d hq ht hstat hk hs hf
    (fast_envelope_closed hx ht hx.2.2) (ε/2) ⟨half_pos hε, by unfold ε; gcongr; exact min_le_right _ _⟩
  let K := |∫ p, W p ∂unitLaw| + 1
  have hK : 0 < K := by unfold K; positivity
  have hmean : (∫ p, W p ∂unitLaw) < K := (le_abs_self _).trans_lt (lt_add_one _)
  obtain ⟨δ,hδ,hdom⟩ := pole_dominates_closed u ht hx.2.2 (div_pos hK (half_pos hε))
  filter_upwards [h δ hδ, hdom, u.empiricalMean_tendsto_ae hW hI, FKMLRegular.sample_interior s]
    with w hw hb hl hi
  filter_upwards [hw, hb, hl.eventually (ge_mem_nhds hmean), eventually_gt_atTop 0]
    with n hn hb' hsum hn'
  obtain ⟨hsmall,hint,E,hzero,herr⟩ := hn
  let p := fun i ↦ u.obs i w
  let H := shift x (orient d (Q n w))
  have hg (i) : (gaps s d q).obs i w = gap x.2.1 x.2.2 (p i) := by
    unfold x p u
    rw [gaps_obs s d hi, fromSide_obs s d hi]
  have hn0 : (0:ℝ) < n := Nat.cast_pos.mpr hn'
  have hp := rpow_pos_of_pos hn0 x.2.1
  have hw' : ∑ i ∈ Finset.range n, W (p i) ≤ K * n := by
    simp only [empiricalMean, smul_eq_mul, inv_mul_le_iff₀ hn0] at hsum
    rwa [mul_comm K]
  constructor
  · intro i hil
    dsimp only
    rw [hg, rate, scaledShift, ← mul_add]
    exact mul_pos hp (hint i hil).2
  apply le_trans _ (mul_le_mul_of_nonneg_right (min_le_left k 1) (abs_nonneg _))
  let A := fun i ↦ poleTerm x.2.1 x.2.2 (p i) H
  let F := fun i ↦ noise x.2.1 x.2.2 (p i)
  have hc := combine (D := fun i ↦ |E i - (A i + F i)|) hε (pole_sign_closed ht hint)
    hw' (hb' H hsmall hint) (by
      intro i hil
      rw [mul_comm (W _), add_comm (|H| * _)]
      exact herr i hil)
  have hu := (Finset.abs_sum_le_sum_abs _ _).trans hc
  rw [Finset.sum_sub_distrib, hzero, zero_sub, abs_neg, Finset.sum_add_distrib] at hu
  unfold residualAt scaledShift scaledSum
  rw [score_identity _ hn' w _ hg, score_identity _ hn' w 0 hg, zero_div,
    mul_div_cancel_left₀ _ hp.ne', ← add_div, ← sub_div, abs_div, abs_div, ← mul_div_assoc]
  exact div_le_div_of_nonneg_right hu (abs_nonneg _)

/-- The fitted outward displacement tracks the centered critical reciprocal-gap sum. -/
theorem shape_error (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 = 1/2) (hr : (orient d q).2.2 ∈ Ico (1/2:ℝ) 1)
    (hk : q ∈ holds (some q.1.1) (some q.1.2) a b)
    (hd : side d a b = none) (hs : side d b a = some (orient d q).2.2)
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : HeldFit s hq q.1.1 (some q.1.2) a b Q) :
    TendstoInMeasure P (fun n w ↦ displacement d q Q n w -
      reference (leftGaps (fromSide s d) (1/2) (orient d q).2.2) n w) atTop (fun _ ↦ 0) := by
  have ht' : (orient d q).2.1 ∈ Ico (1/2:ℝ) 1 := by rw [ht]; constructor <;> norm_num
  have hr' : (orient d q).2.2 ∈ Ico (-1:ℝ) 1 := ⟨by linarith [hr.1],hr.2⟩
  let x := orient d q
  have hstat := held_fast_stationary_wide s d hq ht' hr' hk hd hf
  let D := fun n w ↦ -(residualAt (gaps s d q) n w (scaledShift d q Q n w) +
    scaledSum (fromSide s d) (noise x.2.1 x.2.2) x.2.1 n w)
  apply displacement_error s d ht
  refine stationary_transfer ht (orient_domain d hq).2.2 (fromSide s d) (gaps s d q)
    (scaledShift d q Q) D (noise_meas _ _) (noise_tight _ ht hr) (shift_measurable d q hm) ?_ ?_
  · filter_upwards [control s d hq ht' hstat hk hs hf one_pos] with w hw
    filter_upwards [hw] with n hn
    exact ⟨hn.1,add_neg_cancel _⟩
  intro k hpos R _
  filter_upwards [control s d hq ht' hstat hk hs hf hpos] with w hw
  filter_upwards [hw] with n hn a ha _
  apply (le_abs_self _).trans
  rw [abs_mul, show |a| = 1 by rcases ha with rfl|rfl <;> norm_num, one_mul]
  unfold D
  rw [abs_neg]
  exact hn.2

/-- Global critical-shape-only MLE in either orientation. -/
theorem shape_limit (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 = 1/2) (hr : (orient d q).2.2 ∈ Ico (1/2:ℝ) 1)
    (hk : q ∈ holds (some q.1.1) (some q.1.2) a b)
    (hd : side d a b = none) (hs : side d b a = some (orient d q).2.2)
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : HeldFit s hq q.1.1 (some q.1.2) a b Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ criticalRate n *
      ((orient d (Q n w)).2.1 - (orient d q).2.1)) atTop
      (fun z ↦ -z * (orient d q).2.1) (fun _ ↦ P) (gaussianReal 0 1) := by
  have hme (n : ℕ) : AEMeasurable (displacement d q Q n) P := by
    unfold displacement shift lower unit
    cases d <;> simp only [orient, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  have hp := limit_of_sub_tendstoInMeasure (reference_limit _ (orient_domain d hq).2.2)
    hme (shape_error s d hq ht hr hk hd hs hm hf)
  exact shape_of_shift s d hq (by linarith) hk hm hf criticalRate hp

end Asymptotics.FKMLCritical
