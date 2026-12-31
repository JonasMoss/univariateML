module

public import Asymptotics.Families.FKMLJointJacobian
public import Asymptotics.Basic.RelativeArgmax
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The slower pole under a linked endpoint displacement

When the shift is bounded on the faster scale, the sum of a suitable
power of the rescaled inverse gaps tends to zero. This ensures strict
support and controls the change of the centered inverse score.

## Deviations
The slower shape may be critical. The faster shape is strictly fractional.
Tightness of the displacement on the faster scale is assumed.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Filter Topology Real Asymptotics.Face
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint
namespace Asymptotics.FKMLLinked

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {t r p : ℝ}

private theorem gap_pos_closed (ht : t ∈ Ico (1/2:ℝ) 1) (hr : r ∈ Frac)
    {x : ℝ} (hx : x ∈ Ioo (0:ℝ) 1) : 0 < gap t r x :=
  (gap_inside (by linarith [ht.1] : 0 < t) (by linarith [hr.1] : 0 < r) hx).1

private theorem small_power (s : IIDSample P unitLaw) (ht : t ∈ Ico (1/2:ℝ) 1) (hr : r ∈ Frac)
    (hp : ∀ j w, s.obs j w ∈ Ioo (0 : ℝ) 1) (hp0 : 0 < p)
    (hpt : t * p < 1) (hpr : 1 < r * p) :
    Tendsto (fun i : ℕ × Ω ↦ ∑ j ∈ Finset.range i.1,
      ((gap t r (s.obs j i.2))⁻¹ / (i.1 : ℝ)^r)^p) (highProbability P) (𝓝 0) := by
  let f (x : ℝ) := ((gap t r x)⁻¹)^p
  have hm : Measurable f := by
    have h := measurable_gap t r
    unfold f
    fun_prop
  have h₀ : Integrable (fun x : ℝ ↦ x ^ (-(t * p))) unitLaw :=
    (intervalIntegral.integrableOn_Ioo_rpow_iff zero_lt_one).mpr (by linarith)
  have hi : Integrable f unitLaw := by
    apply h₀.mono' hm.aestronglyMeasurable
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with x hx
    have h₁ := power_le_gap (by linarith [ht.1] : 0 < t)
      (show r ∈ Icc (-1 : ℝ) 1 from ⟨by linarith [hr.1], hr.2.le⟩) ⟨hx.1.le, hx.2⟩
    have h₂ := inv_anti₀ (rpow_pos_of_pos hx.1 t) h₁
    unfold f
    rw [Real.norm_eq_abs, abs_of_pos (rpow_pos_of_pos (inv_pos.mpr (gap_pos_closed ht hr hx)) p),
      rpow_neg hx.1.le, rpow_mul hx.1.le, ← inv_rpow (rpow_pos_of_pos hx.1 t).le]
    exact rpow_le_rpow (inv_pos.mpr (gap_pos_closed ht hr hx)).le h₂ hp0.le
  have hmean : Tendsto (fun i : ℕ × Ω ↦ empiricalMean s f i.1 i.2) (highProbability P)
      (𝓝 (∫ x, f x ∂unitLaw)) := by
    rw [Metric.tendsto_nhds]
    intro e he
    simpa only [Real.dist_eq] using s.empiricalMean_highProbability hm hi he
  have htop : Tendsto (fun i : ℕ × Ω ↦ i.1) (highProbability P) atTop :=
    fun _ ha ↦ highProbability_atTop P ha
  have ha := hmean.mul ((tendsto_rpow_neg_atTop (sub_pos.mpr hpr)).comp
    ((tendsto_natCast_atTop_atTop (R := ℝ)).comp htop))
  rw [mul_zero] at ha
  refine ha.congr' ?_
  filter_upwards [highProbability_atTop P (eventually_gt_atTop 0)] with i hn
  have hn' : 0 < (i.1 : ℝ) := Nat.cast_pos.mpr hn
  simp only [Function.comp_apply, empiricalMean, smul_eq_mul, neg_sub, rpow_sub hn', rpow_one,
    rpow_mul hn'.le, f]
  rw [mul_comm _ (∑ _ ∈ _, _), mul_assoc, ← mul_div_assoc, inv_mul_cancel₀ hn'.ne',
    ← div_eq_mul_one_div, Finset.sum_div]
  apply Finset.sum_congr rfl
  intro j _
  exact (Real.div_rpow (inv_pos.mpr (gap_pos_closed ht hr (hp j i.2))).le
    (rpow_pos_of_pos hn' r).le p).symm

private theorem reciprocal_step {d R y u : ℝ} (hd : 0 < d) (hR : 0 < R) (hy : 0 < y)
    (hu : |u| ≤ R) (hp : p ≤ 2) (hs : y⁻¹ / d < 1 / (2 * R + 1)) :
    0 < y + u/d ∧ |(y + u/d)⁻¹ - y⁻¹| / d ≤ 2*R * (y⁻¹ / d)^p := by
  have h1 : y⁻¹ / d ≤ 1 := hs.le.trans (div_le_self zero_le_one (by linarith))
  have h2 : 2*R+1 < y*d := by
    field_simp at hs
    linarith
  have h3 : y/2 ≤ y+u/d := by
    rw [← sub_le_iff_le_add', le_div_iff₀ hd]
    linarith [(abs_le.mp hu).1]
  have hz := (half_pos hy).trans_le h3
  refine ⟨hz, ?_⟩
  have h4 := Real.rpow_le_rpow_of_exponent_ge (by positivity) h1 hp
  rw [rpow_two] at h4
  apply le_trans _ (mul_le_mul_of_nonneg_left h4 (by positivity))
  have hpos : 0 < d*y+u := by nlinarith [(abs_le.mp hu).1]
  have hpos' : 0 < y*d+u := by nlinarith [(abs_le.mp hu).1]
  rw [show (y+u/d)⁻¹-y⁻¹ = -(u/d) / ((y+u/d)*y) by field_simp; ring,
    abs_div, abs_neg, abs_div, abs_of_pos hd, abs_of_pos (mul_pos hz hy)]
  field_simp
  nlinarith [mul_le_mul_of_nonneg_right hu (mul_pos hd hy).le,
    mul_lt_mul_of_pos_left h2 hR, mul_le_mul_of_nonneg_left (abs_le.mp hu).1 hR.le]

theorem small_shift_closed (s : IIDSample P unitLaw) (ht : t ∈ Ico (1/2:ℝ) 1) (hr : r ∈ Frac)
    (hlt : t < r) (hp : ∀ j w, s.obs j w ∈ Ioo (0 : ℝ) 1)
    {Y : ℕ → Ω → ℝ} (hb : BoundedInProbability P Y) {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ i in highProbability P,
      Interior t r (fun j ↦ s.obs j i.2) i.1 (Y i.1 i.2 / (i.1 : ℝ)^r) ∧
      |∑ j ∈ Finset.range i.1, poleTerm t r (s.obs j i.2) (Y i.1 i.2 / (i.1 : ℝ)^r)| ≤
        ε * (i.1 : ℝ)^r := by
  obtain ⟨u,htu,hur⟩ := exists_between hlt
  have hu : 0 < u := by linarith [ht.1]
  let p := 1/u
  have hp0 : 0 < p := by unfold p; positivity
  have hp2 : p ≤ 2 := (div_le_iff₀ hu).mpr (by linarith [ht.1])
  have ht' : t*p < 1 := by unfold p; rw [← mul_div_assoc,mul_one]; exact (div_lt_one hu).mpr htu
  have hr' : 1 < r*p := by unfold p; rw [← mul_div_assoc,mul_one]; exact (one_lt_div hu).mpr hur
  have small := small_power s ht hr hp hp0 ht' hr'
  have hbase := (basePole_moment_closed ht hr (sub_pos.mpr hlt)).small s
  rw [add_sub_cancel] at hbase
  let β := 1/t-1
  have hβ : 0 < β := sub_pos.mpr ((one_lt_div (by linarith [ht.1] : 0 < t)).mpr ht.2)
  apply highProbability_of_bounded hb
  intro R hR
  have hz := (small.const_mul (β * (2*R))).add hbase.abs
  rw [mul_zero,abs_zero,zero_add] at hz
  filter_upwards [highProbability_atTop P (eventually_gt_atTop 0),
    small.eventually (gt_mem_nhds (show 0 < (1/(2*R+1))^p by positivity)),
    hz.eventually (gt_mem_nhds hε)] with i hn hsmall he hy
  rw [Real.norm_eq_abs] at hy
  let d := (i.1 : ℝ)^r
  let x j := gap t r (s.obs j i.2)
  let f j := (x j)⁻¹ / d
  have hd := rpow_pos_of_pos (Nat.cast_pos.mpr hn : 0 < (i.1:ℝ)) r
  have hx (j) : 0 < x j := gap_pos_closed ht hr (hp j _)
  have hf (j) : 0 < f j := div_pos (inv_pos.mpr (hx j)) hd
  have hs (j) (hj : j ∈ Finset.range i.1) : f j < 1 / (2*R+1) := by
    have h : (f j)^p < (1/(2*R+1))^p := (Finset.single_le_sum
      (f := fun k ↦ (f k)^p) (fun k _ ↦ (rpow_pos_of_pos (hf k) _).le) hj).trans_lt hsmall
    exact lt_of_not_ge fun h' ↦ h.not_ge (rpow_le_rpow (by positivity) h' hp0.le)
  have hstep := fun j hj ↦ reciprocal_step hd hR (hx j) hy hp2 (hs j hj)
  refine ⟨fun j hj ↦ ⟨hx j, (hstep j (Finset.mem_range.mpr hj)).1⟩, ?_⟩
  let F j := poleTerm t r (s.obs j i.2) (Y i.1 i.2 / d)
  let G j := basePole t r (s.obs j i.2)
  have hdiff : ∀ j ∈ Finset.range i.1,
      |F j / d - G j / d| ≤ β * (2*R) * (f j)^p := by
    intro j hj
    unfold F G basePole poleTerm
    rw [add_zero, ← sub_div, ← mul_sub, sub_sub_sub_cancel_right, mul_div_assoc, abs_mul,
      abs_div, abs_of_pos hd, abs_of_pos hβ, mul_assoc β]
    exact mul_le_mul_of_nonneg_left (hstep j hj).2 hβ.le
  have hsum := (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum hdiff)
  rw [Finset.sum_sub_distrib, ← Finset.sum_div, ← Finset.sum_div, ← Finset.mul_sum] at hsum
  rw [← div_le_iff₀ hd, ← abs_of_pos hd, ← abs_div, abs_of_pos hd]
  have hfinal := add_le_add hsum (le_refl |(∑ j ∈ Finset.range i.1, G j) / d|)
  refine le_trans ?_ (hfinal.trans (le_of_lt he))
  simpa only [sub_add_cancel] using abs_add_le
    ((∑ j ∈ Finset.range i.1, F j) / d - (∑ j ∈ Finset.range i.1, G j) / d)
    ((∑ j ∈ Finset.range i.1, G j) / d)

theorem small_shift (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hlt : t < r) (hp : ∀ j w, s.obs j w ∈ Ioo (0 : ℝ) 1)
    {Y : ℕ → Ω → ℝ} (hb : BoundedInProbability P Y) {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ i in highProbability P,
      Interior t r (fun j ↦ s.obs j i.2) i.1 (Y i.1 i.2 / (i.1 : ℝ)^r) ∧
      |∑ j ∈ Finset.range i.1, poleTerm t r (s.obs j i.2) (Y i.1 i.2 / (i.1 : ℝ)^r)| ≤
        ε * (i.1 : ℝ)^r :=
  small_shift_closed s ⟨ht.1.le,ht.2⟩ hr hlt hp hb hε

end Asymptotics.FKMLLinked
