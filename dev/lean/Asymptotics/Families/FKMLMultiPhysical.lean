module

public import Asymptotics.Families.FKMLMultiLimit
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Physical-coordinate laws for the mixed FKML model

## Deviations
Issues #114 and #142. Both location and scale errors are in units of true scale.
Location is reflected when the fast side is on the right, and the
shape errors are ordered fast, then slow. This theorem converts a joint
limit in endpoint coordinates without further likelihood assumptions.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLMixed

attribute [local instance] poissonLaw_probability

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {q : Chart} {Q : ℕ → Ω → Chart}

def endpointErrors (d : Bool) (q : Chart) (Q : ℕ → Ω → Chart) (H : ℕ → Ω → ℝ)
    (n : ℕ) (w : Ω) :=
  let z := orient d q
  let a := orient d (Q n w)
  (H n w, √(n : ℝ) * ((a.1.1 - z.1.1) / z.1.2),
    √(n : ℝ) * (a.1.2 / z.1.2 - 1), √(n : ℝ) * (a.2.1 - z.2.1),
    √(n : ℝ) * (a.2.2 - z.2.2))

def physicalErrors (d : Bool) (q : Chart) (Q : ℕ → Ω → Chart) :=
  endpointErrors d q Q (scaledShift d q Q)

def physicalTangent (t : ℝ) (h : ℝ) (v : V) :=
  (h, (v 0 - v 1 / t) / t, v 0, v 1, v 2)

private def physicalTransfer (k : Bool) (t : ℝ) (z : (ℝ × V) × (ℝ × ℝ × ℝ)) :=
  let h := z.1.1
  let v := z.1.2
  let R := z.2.1 * h
  let L := z.2.2.1 * v 0
  let S := if k then v 0 + R * (1 + L) else v 0 * dslope exp 0 L
  (h, (S - v 1 / t) * z.2.2.2 - R / t, S, v 1, v 2)

private theorem transfer_continuous (k : Bool) (t : ℝ) : Continuous (physicalTransfer k t) := by
  have h : Continuous (dslope exp 0) := by
    rw [continuous_iff_continuousAt]
    intro x
    by_cases hx : x = 0
    · subst x
      exact continuousAt_dslope_same.mpr differentiableAt_exp
    exact (continuousAt_dslope_of_ne hx).mpr continuous_exp.continuousAt
  cases k <;> unfold physicalTransfer <;> simp only [Bool.false_eq_true, ↓reduceIte] <;> fun_prop

private theorem transfer_zero (k : Bool) (t h : ℝ) (v : V) :
    physicalTransfer k t ((h,v),0,0,t⁻¹) = physicalTangent t h v := by
  simp [physicalTransfer, physicalTangent, dslope_same, Real.deriv_exp, div_eq_mul_inv]

private theorem scale_from_block (k : Bool) {p : Chart} {N : ℝ} (hN : 0 < N)
    (hq : 0 < q.1.2) (ha : 0 < p.1.2) (ht : 0 < q.2.1) (hp : 0 < p.2.1)
    (hk : k = true → p.1.1 = q.1.1) :
    let x := N * multiCoord k q p 0
    (if k then x + N * shift q p * (1 + N⁻¹ * x) else x * dslope exp 0 (N⁻¹ * x)) =
      N * (p.1.2 / q.1.2 - 1) := by
  dsimp only
  rw [inv_mul_cancel_left₀ hN.ne']
  cases k
  · have hs := sub_smul_dslope exp 0 (log (p.1.2 / q.1.2))
    rw [sub_zero, smul_eq_mul, exp_zero, exp_log (div_pos ha hq)] at hs
    simp [multiCoord, mul_assoc, hs]
  simp only [↓reduceIte, shift, lower, unit, hk rfl, multiCoord,
    WithLp.ofLp_toLp, Matrix.cons_val_zero]
  field_simp
  ring

omit [MeasurableSpace Ω] in
private theorem transfer_sample (d k : Bool) (hq : q ∈ domain) (ht : 0 < (orient d q).2.1)
    {n : ℕ} {w : Ω} (hn : 0 < n) (ha : 0 < (orient d (Q n w)).2.1)
    (hz : Q n w ∈ domain)
    (hk : k = true → (orient d (Q n w)).1.1 = (orient d q).1.1) :
    ∀ (D B : ℝ), B * D = √(n : ℝ) * shift (orient d q) (orient d (Q n w)) →
    endpointErrors d q Q (fun _ _ ↦ D) n w =
      physicalTransfer k (orient d q).2.1 ((D, multiError d k q Q n w),
        B, (√(n : ℝ))⁻¹, (orient d (Q n w)).2.1⁻¹) := by
  intro D B hr
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hs := (orient_domain d hq).1
  have he := scale_from_block k (sqrt_pos.mpr hn') hs (orient_domain d hz).1 ht ha hk
  dsimp only at he
  simp only [physicalTransfer, endpointErrors, hr, multiError, PiLp.smul_apply, smul_eq_mul, he,
    Prod.mk.injEq,true_and]
  simp [multiCoord, shift, lower, unit]
  field_simp
  ring

variable [IsProbabilityMeasure P]

/-- Recover the coefficient block for any endpoint rate faster than root n.
The scalar factor converts the reported displacement to its root-n value. -/
theorem endpoint_physical_of_limit {Ω' : Type*} [MeasurableSpace Ω'] {μ : Measure Ω'}
    [IsProbabilityMeasure μ] {Y : Ω' → ℝ × V} {H : ℕ → Ω → ℝ} {B : ℕ → ℝ}
    (s : IIDSample P unitLaw) (d k : Bool) (f : Free) (hq : q ∈ domain)
    (ht0 : 0 < (orient d q).2.1) (hk : k = true → f.loc = false)
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : MultiFit s hq d f Q)
    (hrate : Tendsto B atTop (𝓝 0))
    (he : ∀ᶠ n in atTop, ∀ w, B n * H n w = √(n : ℝ) * shift (orient d q) (orient d (Q n w)))
    (hj : TendstoInDistribution (fun n w ↦ (H n w, multiError d k q Q n w)) atTop
      Y (fun _ ↦ P) μ) :
    TendstoInDistribution (endpointErrors d q Q H) atTop
      (fun z ↦ physicalTangent (orient d q).2.1 (Y z).1 (Y z).2) (fun _ ↦ P) μ := by
  let t := (orient d q).2.1
  let a := fun n w ↦ (orient d (Q n w)).2.1
  let U := fun (n : ℕ) w ↦ (B n, (√(n : ℝ))⁻¹, (a n w)⁻¹)
  have hU (n) : AEMeasurable (U n) P := by
    have ha : AEMeasurable (a n) P := by
      cases d
      · exact (hm n).snd.fst
      exact (hm n).snd.snd
    exact aemeasurable_const.prodMk (aemeasurable_const.prodMk ha.inv)
  have hs : Tendsto (fun n : ℕ ↦ (√(n : ℝ))⁻¹) atTop (𝓝 0) :=
    (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  have hc := multi_coordinates s d f hq ht0 hf
  have hu : TendstoInMeasure P U atTop (fun _ ↦ ((0 : ℝ),0,t⁻¹)) := by
    apply tendstoInMeasure_of_tendsto_ae (fun n ↦ (hU n).aestronglyMeasurable)
    filter_upwards [hc] with w hw
    exact hrate.prodMk_nhds (hs.prodMk_nhds (hw.1.snd_nhds.fst_nhds.inv₀ ht0.ne'))
  have hl := hj.continuous_comp_prodMk_of_tendstoInMeasure_const
    (transfer_continuous k t) hu hU
  have hQ (n : ℕ) : AEMeasurable (endpointErrors d q Q H n) P := by
    refine (hj.forall_aemeasurable n).fst.prodMk ?_
    cases d <;> simp only [orient, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  refine limit_of_sub_tendstoInMeasure (hl.congr (fun _ ↦ .rfl)
    (ae_of_all _ fun z ↦ transfer_zero k t _ _)) hQ ?_
  apply tendstoInMeasure_of_tendsto_ae
  · intro n
    exact ((hQ n).sub (hl.forall_aemeasurable n)).aestronglyMeasurable
  filter_upwards [hc,hf] with w hw hfit
  apply tendsto_const_nhds.congr'
  filter_upwards [eventually_gt_atTop 0,hw.1.snd_nhds.fst_nhds.eventually_const_lt ht0,hfit,he]
    with n hn ha hf' he'
  have hmem : orient d (Q n w) ∈ multiHolds f (orient d q) := hf'.1.2
  exact (sub_eq_zero.mpr (transfer_sample d k hq ht0 hn ha hf'.1.1
    (fun h ↦ (multiHolds_iff.mp hmem).1 (hk h)) (H n w) (B n) (he' w))).symm

/-- Recover all four errors jointly with the endpoint in either orientation. -/
theorem multi_physical_of_limit (s : IIDSample P unitLaw) (d : Bool) (f : Free) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : MultiFit s hq d f Q)
    (hj : TendstoInDistribution (fun n w ↦
      (scaledShift d q Q n w, multiError d (!f.loc) q Q n w)) atTop
      (fun z : PoissonSpace × V ↦ (poissonRoot (1 / (orient d q).2.1) z.1,
        optimizer ht hr f z.2)) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (multivariateGaussian 0 (info (orient d q).2.1 (orient d q).2.2)))) :
    TendstoInDistribution (physicalErrors d q Q) atTop
      (fun z : PoissonSpace × V ↦ physicalTangent (orient d q).2.1
        (poissonRoot (1 / (orient d q).2.1) z.1) (optimizer ht hr f z.2)) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (multivariateGaussian 0 (info (orient d q).2.1 (orient d q).2.2))) := by
  let t := (orient d q).2.1
  have hrate : Tendsto (fun n : ℕ ↦ (n : ℝ) ^ (1 / 2 - t)) atTop (𝓝 0) := by
    simpa only [neg_sub, Function.comp_def, t] using
      (tendsto_rpow_neg_atTop (sub_pos.mpr ht.1)).comp tendsto_natCast_atTop_atTop
  refine endpoint_physical_of_limit s d (!f.loc) f hq (by linarith [ht.1])
    (by simp) hm hf hrate ?_ hj
  filter_upwards [eventually_gt_atTop 0] with n hn w
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  rw [scaledShift, rpow_sub hn', ← sqrt_eq_rpow, ← mul_assoc,
    div_mul_cancel₀ _ (rpow_pos_of_pos hn' _).ne']

end Asymptotics.FKMLMixed
