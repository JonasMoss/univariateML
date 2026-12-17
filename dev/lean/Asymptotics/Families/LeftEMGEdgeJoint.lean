module

public import Asymptotics.Basic.IIDMixing
public import Asymptotics.Families.LeftGammaJointRace

set_option linter.style.header false

/-!
# Joint convergence of the exponential rate score and edge observables

The negative centered spacing sum converges jointly with any fixed
measurable function of the entire exponential race. Its Gaussian limit
is independent of the race. The same conclusion holds for statistics
converging almost surely to that observable on the race coupling.

## Deviations

The output is a separable complete normed additive group. A moving
observable must converge on the common coupling. Its convergence in law
alone would be insufficient.
-/

public section

open Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.LeftEMGEdgeJoint
open LeftGammaJointRace

theorem score_clt :
    TendstoInDistribution (fun n x ↦ -bulk n x) atTop id
      (fun _ ↦ stdExpSpace) (gaussianReal 0 1) := by
  have h := bulk_clt.continuous_comp (continuous_neg : Continuous (fun x : ℝ ↦ -x))
  refine ⟨fun n ↦ (bulk_meas n).neg.aemeasurable, measurable_id.aemeasurable, ?_⟩
  have he : (gaussianReal 0 1).map ((fun z : ℝ ↦ -z) ∘ id) =
      (gaussianReal 0 1).map id := by
    rw [Function.comp_id, gaussianReal_map_neg, neg_zero, Measure.map_id]
  have ht : (⟨(gaussianReal 0 1).map id, inferInstance⟩ : ProbabilityMeasure ℝ) =
      ⟨(gaussianReal 0 1).map ((fun z : ℝ ↦ -z) ∘ id), inferInstance⟩ := by
    apply Subtype.ext
    exact he.symm
  rw [ht]
  exact h.tendsto

variable {E : Type*} [NormedAddCommGroup E] [SecondCountableTopology E]
    [CompleteSpace E] [MeasurableSpace E] [BorelSpace E] {Y : (ℕ → ℝ) → E}

/-- The observable may depend on infinitely many marks and may be
discontinuous, including a measurable exact support decision. -/
theorem joint (hY : Measurable Y) :
    TendstoInDistribution (fun n x ↦ (Y x, -bulk n x)) atTop
      (fun p : (ℕ → ℝ) × ℝ ↦ (Y p.1, p.2))
      (fun _ ↦ stdExpSpace) (stdExpSpace.prod (gaussianReal 0 1)) := by
  refine IIDMixing.joint_of_splice (U := splice) (V := even) (W := odd)
    (fun n ↦ ⟨splice_meas n, splice_law n⟩) ⟨even_meas, even_law⟩ odd_meas
    even_odd_law ?_ (fun n ↦ (bulk_meas n).neg) score_clt ?_ hY
  · refine ae_of_all _ fun w ↦ tendsto_pi_nhds.mpr fun i ↦ ?_
    apply tendsto_const_nhds.congr'
    filter_upwards [sqrt_tends.eventually (eventually_gt_atTop i)] with n hn
    exact (ite_eq_left hn).symm
  · filter_upwards [splice_bulk_ae] with w hw
    simpa only [Pi.neg_apply, neg_sub, neg_zero, neg_sub_neg] using hw.neg

theorem joint_score (hY : Measurable Y) :
    TendstoInDistribution (fun (n : ℕ) x ↦ (Y x,
      (Real.sqrt n)⁻¹ * ∑ i ∈ Finset.range n, (1 - x i))) atTop
      (fun p : (ℕ → ℝ) × ℝ ↦ (Y p.1, p.2))
      (fun _ ↦ stdExpSpace) (stdExpSpace.prod (gaussianReal 0 1)) := by
  apply (joint hY).congr _ (ae_of_all _ fun _ ↦ rfl)
  intro n
  refine ae_of_all _ fun x ↦ Prod.ext rfl ?_
  dsimp only [bulk]
  rw [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_range, nsmul_eq_mul,
    mul_one, ← mul_neg, neg_sub]

theorem joint_moving {A : ℕ → (ℕ → ℝ) → E} (hY : Measurable Y)
    (hA : ∀ n, AEMeasurable (A n) stdExpSpace)
    (h : ∀ᵐ x ∂stdExpSpace, Tendsto (fun n ↦ A n x) atTop (𝓝 (Y x))) :
    TendstoInDistribution (fun n x ↦ (A n x, -bulk n x)) atTop
      (fun p : (ℕ → ℝ) × ℝ ↦ (Y p.1, p.2))
      (fun _ ↦ stdExpSpace) (stdExpSpace.prod (gaussianReal 0 1)) := by
  have hpair (n : ℕ) := (hA n).prodMk (bulk_meas n).neg.aemeasurable
  refine tendstoInDistribution_of_tendstoInMeasure_sub _ _ (joint hY) ?_ hpair
  apply tendstoInMeasure_of_tendsto_ae
  · exact fun n ↦ ((hpair n).sub ((joint hY).forall_aemeasurable n)).aestronglyMeasurable
  filter_upwards [h] with x hx
  have hl : Tendsto (fun n ↦ A n x - Y x) atTop (𝓝 0) := by
    simpa only [sub_self] using hx.sub_const (Y x)
  have hr : Tendsto (fun n ↦ -bulk n x - -bulk n x) atTop (𝓝 0) := by
    simpa only [sub_self] using (tendsto_const_nhds (f := atTop) (x := (0 : ℝ)))
  exact hl.prodMk_nhds hr

end Asymptotics.LeftEMGEdgeJoint

end
