module

public import Asymptotics.Families.FKMLPivotTrial
import all Asymptotics.Families.FKMLPivotTrial
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint nuisance coordinate for the fast FKML shape

## Deviations
Issue #114. The slow shape is fixed and may equal minus one. The input
is the joint endpoint and fast-shape limit. Location is measured in
units of the true scale, after orienting the fractional end to the left.
Scale is measured by its relative change.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLMixed

attribute [local instance] poissonLaw_probability

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {q : Chart} {Q : ℕ → Ω → Chart}

/-- Root-n relative scale error when scale varies, or root-n standardized
location error in the oriented coordinates when location varies. -/
def pivotNuisance (d : Bool) (q : Chart) (k : Bool) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  let z := orient d q
  let v := orient d (Q n w)
  √(n : ℝ) * (if k then v.1.2 / z.1.2 - 1 else (v.1.1 - z.1.1) / z.1.2)

private def nuisanceMap (k : Bool) (t : ℝ) (z : (ℝ × ℝ) × (ℝ × ℝ × ℝ)) : ℝ × ℝ × ℝ :=
  (z.1.1, z.1.2, if k then (z.1.2 + z.2.1 * z.1.1 * z.2.2.1) / t
    else -(z.1.2 * z.2.2.2 + z.2.1 * z.1.1) / t)

private theorem recover_limit (k : Bool) (t H G : ℝ) :
    nuisanceMap k t ((H,G),0,t,t⁻¹) = (H,G,if k then G / t else -G / t ^ 2) := by
  cases k <;> simp [nuisanceMap]
  ring

omit [MeasurableSpace Ω] in
private theorem recover_sample (d k : Bool) (hq : q ∈ domain) (ht : 0 < (orient d q).2.1)
    {n : ℕ} {w : Ω} (hn : 0 < n) (ha : 0 < (orient d (Q n w)).2.1)
    (hh : Q n w ∈ pivotHolds d k q) :
    let t := (orient d q).2.1
    let a := (orient d (Q n w)).2.1
    (scaledShift d q Q n w, pivotError d q Q n w, pivotNuisance d q k Q n w) =
      nuisanceMap k t ((scaledShift d q Q n w, pivotError d q Q n w),
        (n : ℝ) ^ (1 / 2 - t), a, a⁻¹) := by
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hs := (orient_domain d hq).1
  have hr : (n : ℝ) ^ (1 / 2 - (orient d q).2.1) * scaledShift d q Q n w =
      √(n : ℝ) * shift (orient d q) (orient d (Q n w)) := by
    rw [scaledShift, rpow_sub hn', ← sqrt_eq_rpow, ← mul_assoc,
      div_mul_cancel₀ _ (rpow_pos_of_pos hn' _).ne']
  have h := ((pivot_holds_iff d k).mp hh).1
  cases k <;>
    simp only [nuisanceMap, Bool.false_eq_true, ↓reduceIte, hr, pivotNuisance, Prod.mk.injEq,
      true_and] at h ⊢ <;>
    simp only [pivotError,shift,lower,unit,h] <;> field_simp <;> ring

variable [IsProbabilityMeasure P]

/-- At root-n scale the nuisance coordinate is a deterministic multiple
of the fast-shape limit. The fractional endpoint retains its faster rate
and is independent of both Gaussian coordinates. -/
theorem pivot_nuisance_of_limit (s : IIDSample P unitLaw) (d k : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (_hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : PivotFit s hq d k Q)
    (hj : TendstoInDistribution (fun n w ↦ (scaledShift d q Q n w, pivotError d q Q n w)) atTop
      (Prod.map (poissonRoot (1 / (orient d q).2.1)) id) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (gaussianReal 0 ((pivotInfo k (orient d q).2.1 (orient d q).2.2)⁻¹).toNNReal))) :
    TendstoInDistribution (fun n w ↦
      (scaledShift d q Q n w, pivotError d q Q n w, pivotNuisance d q k Q n w)) atTop
      (fun z : PoissonSpace × ℝ ↦ (poissonRoot (1 / (orient d q).2.1) z.1, z.2,
        if k then z.2 / (orient d q).2.1 else -z.2 / (orient d q).2.1 ^ 2))
      (fun _ ↦ P) ((poissonLaw (1 / (orient d q).2.1)).prod
        (gaussianReal 0 ((pivotInfo k (orient d q).2.1 (orient d q).2.2)⁻¹).toNNReal)) := by
  let t := (orient d q).2.1
  have ht0 : 0 < t := by unfold t; linarith [ht.1]
  let a := fun n w ↦ (orient d (Q n w)).2.1
  let U := fun (n : ℕ) w ↦ ((n : ℝ) ^ (1 / 2 - t), a n w, (a n w)⁻¹)
  have hU (n) : AEMeasurable (U n) P := by
    have ha : AEMeasurable (a n) P := by
      cases d
      · exact (hm n).snd.fst
      exact (hm n).snd.snd
    exact aemeasurable_const.prodMk (ha.prodMk ha.inv)
  have hrate : Tendsto (fun n : ℕ ↦ (n : ℝ) ^ (1 / 2 - t)) atTop (𝓝 0) := by
    simpa only [neg_sub, Function.comp_def, t] using
      (tendsto_rpow_neg_atTop (sub_pos.mpr ht.1)).comp tendsto_natCast_atTop_atTop
  have hc := pivot_coordinates s d k hq ht0 hf
  have hu : TendstoInMeasure P U atTop (fun _ ↦ ((0 : ℝ),t,t⁻¹)) := by
    apply tendstoInMeasure_of_tendsto_ae (fun n ↦ (hU n).aestronglyMeasurable)
    filter_upwards [hc] with w hw
    exact hrate.prodMk_nhds (hw.2.2.prodMk_nhds (hw.2.2.inv₀ ht0.ne'))
  have hcont : Continuous (nuisanceMap k t) := by
    cases k <;> unfold nuisanceMap <;> simp only [Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  have hl := hj.continuous_comp_prodMk_of_tendstoInMeasure_const hcont hu hU
  have hQ (n : ℕ) : AEMeasurable (fun w ↦
      (scaledShift d q Q n w, pivotError d q Q n w, pivotNuisance d q k Q n w)) P := by
    have hm' := hj.forall_aemeasurable n
    refine hm'.fst.prodMk (hm'.snd.prodMk ?_)
    unfold pivotNuisance
    cases d <;> cases k <;> simp only [orient, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  refine limit_of_sub_tendstoInMeasure (hl.congr (fun _ ↦ .rfl)
    (ae_of_all _ fun z ↦ recover_limit k t _ _)) hQ ?_
  apply tendstoInMeasure_of_tendsto_ae
  · intro n
    exact ((hQ n).sub (hl.forall_aemeasurable n)).aestronglyMeasurable
  filter_upwards [hc,hf] with w hw hfit
  apply tendsto_const_nhds.congr'
  filter_upwards [eventually_gt_atTop 0,hw.2.2.eventually_const_lt ht0,hfit] with n hn ha hf'
  exact (sub_eq_zero.mpr (recover_sample d k hq ht0 hn ha hf'.1.2)).symm

end Asymptotics.FKMLMixed
