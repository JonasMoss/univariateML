module

public import Asymptotics.Families.FKMLCriticalTangent
public import Asymptotics.Families.FKMLStrongSelection
public import Asymptotics.Families.FKMLMixedGlobal
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global location MLE on either FKML critical line

## Deviations
Issue #142. Scale and both shapes are held at truth. The opposite
shape ranges over the full regular interval, including the lower face.
No uniqueness or preliminary rate assumption is imposed.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLCritical

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {q : Chart} {Q : ℕ → Ω → Chart}

theorem stationary_transfer {t r : ℝ} (ht : t = 1/2) (hr' : r ∈ Icc (-1 : ℝ) 1)
    (s : IIDSample P unitLaw) (g : IIDSample P (gapLaw t r)) (x D : ℕ → Ω → ℝ)
    {f : ℝ → ℝ} (hf : Measurable f) (hb : BoundedInProbability P (scaledSum s f t))
    (hm : ∀ n, AEMeasurable (x n) P)
    (he : ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      x n w ∈ FKMLJoint.region t r g n w ∧
      residualAt g n w (x n w) + scaledSum s f t n w + D n w = 0)
    (hd : ∀ k > (0:ℝ), ∀ R > (0:ℝ), ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      ∀ a : ℝ, (a = 1 ∨ a = -1) → (a = 1 ∨ x n w ≤ R) →
      a * D n w ≤ k * |residualAt g n w (x n w) - residualAt g n w 0|) :
    TendstoInMeasure P (fun n w ↦ factor n * x n w - residualAt g n w 0 / factor n)
      atTop (fun _ ↦ 0) := by
  subst t
  rw [tendstoInMeasure_iff_norm]
  intro δ hδ
  suffices ∀ᶠ i in highProbability P,
      |factor i.1 * x i.1 i.2 - residualAt g i.1 i.2 0 / factor i.1| < δ by
    simpa only [norm_eq_abs, sub_zero, not_lt] using highProbability_iff.mp this
  apply highProbability_of_bounded (boundedInProbability_of_limit (reference_limit g hr'))
  intro R hR
  apply highProbability_of_bounded hb
  intro B hB
  let k := min (1/2) (δ / 32 / R)
  have hk : 0 < k := by unfold k; positivity
  have hkR : k * R ≤ δ / 32 := (le_div_iff₀ hR).mp (min_le_right _ _)
  have hgood := (global_loss g hr' hδ one_pos).and (window g hr' one_pos one_pos)
  refine highProbability_of_ae_imp hgood ?_ ?_
  · intro n
    have hu : AEMeasurable (scaledSum s f (1/2) n) P := by
      have h (i : ℕ) := hf.comp_aemeasurable (s.law i).aemeasurable
      exact (Finset.aemeasurable_fun_sum (Finset.range n) fun i _ ↦ h i).div_const _
    have hg := (reference_limit g hr').forall_aemeasurable n
    have hv : AEMeasurable (fun w ↦ residualAt g n w 0) P := by
      have h (i : ℕ) := (g.law i).aemeasurable
      unfold residualAt Edge.score
      fun_prop
    simp only [imp_iff_not_or, ofPred_or]
    exact (nullMeasurableSet_le hu.norm aemeasurable_const).compl.union
      ((nullMeasurableSet_le hg.norm aemeasurable_const).compl.union
        (nullMeasurableSet_lt (show AEMeasurable (fun w ↦
          ‖factor n * x n w - residualAt g n w 0 / factor n‖) P from
            ((aemeasurable_const.mul (hm n)).sub (hv.div_const _)).norm) aemeasurable_const))
  filter_upwards [he, hd k hk R hR] with w hw hd'
  filter_upwards [hw, hd', eventually_gt_atTop 1, factor_limit.eventually (eventually_ge_atTop 1),
    factor_limit.eventually (eventually_ge_atTop (B / (δ/32)))] with n hn hD hn' hf hB' hU hbound hg
  have hp : 0 < factor n := by linarith
  change |factor n * x n w - residualAt g n w 0 / factor n| < δ
  rw [score_units g hn', mul_div_cancel_left₀ _ hp.ne']
  have hsmall : |scaledSum s f (1/2) n w| ≤ δ / 32 * factor n := by
    rw [mul_comm]
    exact le_trans hbound ((div_le_iff₀ (by positivity)).mp hB')
  exact stationary_close g hn' hR hδ hk (min_le_left _ _) hkR hf hg hsmall
    hn.1 hn.2 hD (hU.2 0 (by norm_num)).1 hU.1.1 hU.1.2.2

/-- Outward shift in units of the critical gap scale σ/t. -/
def displacement (d : Bool) (q : Chart) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  criticalRate n * shift (orient d q) (orient d (Q n w))

omit [IsProbabilityMeasure P] in
theorem displacement_error (s : IIDSample P unitLaw) (d : Bool)
    (ht : (orient d q).2.1 = 1/2)
    (h : TendstoInMeasure P (fun n w ↦ factor n * scaledShift d q Q n w -
      residualAt (gaps s d q) n w 0 / factor n) atTop (fun _ ↦ 0)) :
    TendstoInMeasure P (fun n w ↦ displacement d q Q n w -
      reference (leftGaps (fromSide s d) (1/2) (orient d q).2.2) n w) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm] at h ⊢
  intro ε hε
  refine (h ε hε).congr' ?_
  filter_upwards [eventually_gt_atTop 1] with n hn
  apply measure_congr
  filter_upwards [FKMLRegular.sample_interior s] with w hw
  have he : residualAt (gaps s d q) n w 0 =
      factor n * reference (leftGaps (fromSide s d) (1/2) (orient d q).2.2) n w := by
    rw [← score_units _ hn]
    unfold residualAt
    have hi (i : ℕ) : inside ((fromSide s d).obs i w) = mark d (s.obs i w) := by
      rw [fromSide_obs s d hw, inside, ite_eq_left (mark_mem d (hw i))]
    simp only [gaps_obs s d hw, leftGaps, hi, ht]
  have hpos : 0 < (n:ℝ) ^ ((1:ℝ)/2) := by positivity
  have hc : 0 < criticalRate n := sqrt_pos.mpr (mul_pos (by positivity)
    (log_pos (by exact_mod_cast hn)))
  have hp : 0 < factor n := by rw [factor, rate]; exact div_pos hc hpos
  simp only [he, mul_div_cancel_left₀ _ hp.ne', scaledShift, displacement,
    ht, ← mul_assoc, show factor n * (n:ℝ)^((1:ℝ)/2) = criticalRate n by
      rw [factor, rate, div_mul_cancel₀ _ hpos.ne']]

theorem location_error (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 = 1/2) (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1/2))
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : GlobalFit s hq (some q.1.2) (some q.2.1) (some q.2.2) Q) :
    TendstoInMeasure P (fun n w ↦ displacement d q Q n w -
      reference (leftGaps (fromSide s d) (1/2) (orient d q).2.2) n w) atTop (fun _ ↦ 0) := by
  have ht' : (orient d q).2.1 ∈ Ico (1/2:ℝ) 1 := by rw [ht]; constructor <;> norm_num
  have hk : q ∈ holds none (some q.1.2) (some q.2.1) (some q.2.2) := by
    simp [holds, FKMLGlobal.allowed]
  have h := stationary_transfer ht (orient_domain d hq).2.2 (fromSide s d) (gaps s d q) (scaledShift d q Q)
    (fun n w ↦ driftSum d q (Q n w) (fun i ↦ s.obs i w) n)
    (measurable_remainder _ _) (by rw [ht]; exact residual_tight hr _) (shift_measurable d q hm)
    (global_equation_closed s d hq ht' hr hk hf) (by
      intro k hk R hR
      filter_upwards [global_signed_drift_closed s d hq ht' hr hf hk hR] with w hw
      filter_upwards [hw] with n hn a ha hsafe
      exact hn a ha (hsafe.imp_right Or.inr))
  exact displacement_error s d ht h

/-- Joint law with the three fixed-endpoint scores on the same observations.
This allows the location fit to serve as a stationary reference. -/
theorem location_joint (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 = 1/2) (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1/2))
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : GlobalFit s hq (some q.1.2) (some q.2.1) (some q.2.2) Q) :
    TendstoInDistribution (fun n w ↦ (displacement d q Q n w, central s d q n w))
      atTop id (fun _ ↦ P) ((gaussianReal 0 1).prod
        (multivariateGaussian 0 (info (1/2) (orient d q).2.2))) := by
  have hj := joint_score (fromSide s d) hr
  have he := location_error s d hq ht hr hm hf
  unfold central
  rw [ht]
  refine limit_of_sub_tendstoInMeasure hj (fun n ↦ AEMeasurable.prodMk ?_
    (hj.forall_aemeasurable n).snd) ?_
  · unfold displacement shift lower unit
    cases d <;> simp only [orient, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  rw [tendstoInMeasure_iff_norm] at he ⊢
  simpa [Prod.norm_def] using he

/-- Every measurable eventual global location fit has the critical normal law. -/
theorem location_limit (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 = 1/2) (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1/2))
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : GlobalFit s hq (some q.1.2) (some q.2.1) (some q.2.2) Q) :
    TendstoInDistribution (displacement d q Q) atTop id (fun _ ↦ P) (gaussianReal 0 1) := by
  have hr' : (orient d q).2.2 ∈ Icc (-1 : ℝ) 1 := ⟨hr.1, by linarith [hr.2]⟩
  exact limit_of_sub_tendstoInMeasure (reference_limit _ hr')
    (fun n ↦ ((location_joint s d hq ht hr hm hf).forall_aemeasurable n).fst)
    (location_error s d hq ht hr hm hf)

omit [MeasurableSpace Ω] in
/-- On the held slice this is the signed location error divided by twice
the true scale. A right critical end reverses the sign convention. -/
theorem location_units (d : Bool) (ht : (orient d q).2.1 = 1/2)
    {n : ℕ} {w : Ω} (hf : Q n w ∈ holds none (some q.1.2) (some q.2.1) (some q.2.2)) :
    displacement d q Q n w = criticalRate n *
      ((if d then (Q n w).1.1 - q.1.1 else q.1.1 - (Q n w).1.1) / (2 * q.1.2)) := by
  have hs : (Q n w).1.2 = q.1.2 := hf.1.2
  have ha : (Q n w).2.1 = q.2.1 := hf.2.1
  have hb : (Q n w).2.2 = q.2.2 := hf.2.2
  cases d <;> simp [orient] at ht <;>
    simp [displacement, shift, lower, unit, orient, hs, ha, hb, ht, div_eq_mul_inv] <;> ring_nf <;> simp

theorem exists_location_limit (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 = 1/2) (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1/2)) :
    let S := holds none (some q.1.2) (some q.2.1) (some q.2.2)
    ∃ M : EstimatorSequence Ω Chart, (∀ᵐ w ∂P,
      (∀ n ≥ 3, M.estimate n w ∈ domain ∩ S ∧
        IsMaxOn (extendedTotal (FKMLRegular.observed s hq) logE n w) (domain ∩ S) (M.estimate n w)) ∧
      Tendsto (fun n ↦ M.estimate n w) atTop (𝓝 q)) ∧
    TendstoInDistribution (displacement d q M.estimate) atTop id (fun _ ↦ P)
      (gaussianReal 0 1) := by
  intro S
  have hk : q ∈ S := by simp [S, holds, FKMLGlobal.allowed]
  obtain ⟨M,hM⟩ := Strong.selection hq (FKMLRegular.observed s hq) (holds_closed _ _ _ _) hk
  refine ⟨M,hM,location_limit s d hq ht hr
    (fun n ↦ (M.measurable_estimate n).aemeasurable) ?_⟩
  filter_upwards [hM] with w hw
  filter_upwards [eventually_ge_atTop 3] with n hn using hw.1 n hn

end Asymptotics.FKMLCritical
