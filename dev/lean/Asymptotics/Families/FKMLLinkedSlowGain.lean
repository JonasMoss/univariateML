module

public import Asymptotics.Families.FKMLLinkedSmall
public import Asymptotics.Families.FKMLJointGainSample
import all Asymptotics.Families.FKMLJointGainSample
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Vanishing likelihood gain for a slow linked endpoint

Both shifts are bounded on the faster scale. The slower endpoint then
contributes a negligible canonical gain by concavity of the logarithm.
The correction uses only the fixed cutoff one, because even the slower
shifted pole sum is small on the faster scale.

## Deviations
The faster endpoint has strict support with high probability. The slower
endpoint has a strictly smaller fractional shape.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Filter Topology Real Asymptotics.Face
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Edge
open Asymptotics.FKMLFractional.Gain
namespace Asymptotics.FKMLLinked

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {t r h k p : ℝ} {n : ℕ} {w : Ω}

private theorem tangents (ht : t ∈ Frac) (hy : 0 < gap t r p) (hh : 0 < gap t r p + h) :
    h * poleTerm t r p h ≤ centeredGain t r p h ∧
    centeredGain t r p h ≤ h * basePole t r p := by
  let y := gap t r p
  have he : (y+h)/y = 1 + h/y := by unfold y; field_simp
  have hu := log_le_sub_one_of_pos (div_pos hh hy)
  have hl := log_le_sub_one_of_pos (div_pos hy hh)
  rw [show gap t r p / (gap t r p + h) = (1+h/y)⁻¹ by rw [← he, inv_div],
    Real.log_inv, ← he, inv_div,
    show y / (y+h) - 1 = -h * (y+h)⁻¹ by unfold y; field_simp; ring] at hl
  change log ((y+h)/y) ≤ (y+h)/y-1 at hu
  rw [he,add_sub_cancel_left,div_eq_mul_inv] at hu
  rw [he,div_eq_mul_inv] at hl
  have hβ := sub_pos.mpr (exponent ht).1
  unfold centeredGain basePole poleTerm
  rw [add_zero,div_eq_mul_inv h]
  unfold y at hl hu
  constructor <;> linarith only [mul_le_mul_of_nonneg_left hu hβ.le,
    mul_le_mul_of_nonneg_left hl hβ.le]

private theorem side_bound (s : IIDSample P unitLaw) (y : IIDSample P (gapLaw t r))
    (ht : t ∈ Frac) (hy : ∀ j, y.obs j w = gap t r (s.obs j w))
    (A : Control t r) (hn : 0 < n)
    (hp : ∀ j < n, s.obs j w ∈ Ioo (0 : ℝ) 1)
    (hk : ∀ j < n, 0 < gap r t (1 - s.obs j w) + k)
    (hi : Interior t r (fun j ↦ s.obs j w) n h)
    {R : ℝ} (hR : 0 < R) (hbox : max |h| |k| < A.ε)
    (hD : max |h| |k| ≤ R / (n : ℝ) ^ r) :
    |sideError s t r n w h k + Window.sampleLog 1 (1/t) y ((n:ℝ)^t * h) n w| ≤
      R * ((A.C + 1) * (|(∑ j ∈ Finset.range n, poleTerm t r (s.obs j w) h) / (n:ℝ)^r| +
          |scaledSum s (basePole t r) r n w|) +
        A.C * R * ((n:ℝ)^(-(2*r-1)) * empiricalMean s A.G n w) +
        |scaledSum s (smoothTerm t r) r n w|) := by
  let p j := s.obs j w
  let U := ∑ j ∈ Finset.range n, poleTerm t r (p j) h
  let V := ∑ j ∈ Finset.range n, basePole t r (p j)
  let W := ∑ j ∈ Finset.range n, smoothTerm t r (p j)
  let d := (n:ℝ)^r
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have hd : 0 < d := by unfold d; positivity
  have hC := A.C_pos
  have hc (j : ℕ) (hj : j ∈ Finset.range n) :
      |correction t r (p j) k h| ≤
        (A.C * |poleTerm t r (p j) h - basePole t r (p j)| +
          A.C * (R/d) * A.G (p j)) * (R/d) := by
    have hj' := Finset.mem_range.mp hj
    have hh := A.bound (hp j hj') (hi j hj').2 (hk j hj') hbox
      (show (1:ℝ) ∈ Ioc 0 1 from ⟨one_pos, le_rfl⟩)
    simp only [one_rpow, mul_one] at hh
    apply hh.trans
    have hg := A.nonneg (p j)
    refine mul_le_mul (add_le_add le_rfl (mul_le_mul_of_nonneg_right
      (mul_le_mul_of_nonneg_left hD hC.le) hg)) ((le_max_left _ _).trans hD)
      (abs_nonneg _) (by positivity)
  have hsum := (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum hc)
  rw [← Finset.sum_mul, Finset.sum_add_distrib, ← Finset.mul_sum, ← Finset.mul_sum,
    pole_abs_sum ht hi] at hsum
  have hsum' := hsum.trans (mul_le_mul_of_nonneg_right
    (add_le_add (mul_le_mul_of_nonneg_left (abs_sub U V) hC.le) le_rfl) (by positivity))
  have he : sideError s t r n w h k = (∑ j ∈ Finset.range n, correction t r (p j) k h) +
      h * W := by
    unfold sideError correction W p
    rw [Finset.mul_sum, ← Finset.sum_add_distrib]
    simp only [sub_add_cancel]
  have hlog : |∑ j ∈ Finset.range n, centeredGain t r (p j) h| ≤ R/d * (|U| + |V|) := by
    have hl := fun j (hj : j ∈ Finset.range n) ↦ tangents ht
      (hi j (Finset.mem_range.mp hj)).1 (hi j (Finset.mem_range.mp hj)).2
    have h₁ := Finset.sum_le_sum fun j hj ↦ (hl j hj).1
    have h₂ := Finset.sum_le_sum fun j hj ↦ (hl j hj).2
    rw [← Finset.mul_sum] at h₁ h₂
    have hh : |h| ≤ R/d := (le_max_left _ _).trans hD
    have hu := mul_le_mul_of_nonneg_right hh (abs_nonneg U)
    have hv := mul_le_mul_of_nonneg_right hh (abs_nonneg V)
    rw [← abs_mul] at hu hv
    rw [abs_le, mul_add]
    exact ⟨(by linarith only [neg_abs_le (h * U), hu, hv, abs_nonneg (h * V)] :
      -(R/d * |U| + R/d * |V|) ≤ h * U).trans h₁,
      h₂.trans ((le_abs_self (h * V)).trans (by linarith only [hu,hv,abs_nonneg (h * U)]))⟩
  have hw : |h*W| ≤ R/d * |W| := by
    rw [abs_mul]
    exact mul_le_mul_of_nonneg_right ((le_max_left _ _).trans hD) (abs_nonneg _)
  rw [he, ← centeredGain_sum y hn hy]
  refine (abs_add_le _ _).trans ((add_le_add ((abs_add_le _ _).trans (add_le_add hsum' hw))
    hlog).trans_eq ?_)
  unfold scaledSum empiricalMean U V W d p
  rw [abs_div,abs_div,abs_div,abs_of_pos hd,smul_eq_mul,
    show -(2*r-1) = 1-(r+r) by ring,rpow_sub hn',rpow_add hn',rpow_one]
  field_simp
  ring

variable [IsProbabilityMeasure P]

theorem slow_gain (s : IIDSample P unitLaw) (y : IIDSample P (gapLaw t r))
    (ht : t ∈ Frac) (hr : r ∈ Frac) (hlt : t < r)
    (hp : ∀ j w, s.obs j w ∈ Ioo (0 : ℝ) 1) (hy : ∀ j w, y.obs j w = gap t r (s.obs j w))
    {H K : ℕ → Ω → ℝ} (hb : BoundedInProbability P (fun (n : ℕ) w ↦ (n : ℝ) ^ r * H n w))
    (hk : BoundedInProbability P (fun (n : ℕ) w ↦ (n : ℝ) ^ r * K n w))
    (hi : ∀ᶠ i in highProbability P, ∀ j < i.1, 0 < gap r t (1 - s.obs j i.2) + K i.1 i.2) :
    Tendsto (fun i ↦ sideError s t r i.1 i.2 (H i.1 i.2) (K i.1 i.2) +
      Window.sampleLog 1 (1/t) y ((i.1:ℝ)^t * H i.1 i.2) i.1 i.2)
      (highProbability P) (𝓝 0) := by
  obtain ⟨A⟩ := control_exists ht hr
  have htend : Tendsto (fun i : ℕ × Ω ↦ i.1) (highProbability P) atTop :=
    fun _ ha ↦ highProbability_atTop P ha
  have hnat := (tendsto_natCast_atTop_atTop (R := ℝ)).comp htend
  have hbase := (basePole_moment ht hr (sub_pos.mpr hlt)).small s
  rw [add_sub_cancel] at hbase
  have hf : Tendsto (fun i ↦ scaledSum s (smoothTerm t r) r i.1 i.2)
      (highProbability P) (𝓝 0) := by
    have hh := ((true_remainder ht hr).small s).mul
      ((tendsto_rpow_neg_atTop (sub_pos.mpr hlt)).comp hnat)
    rw [zero_mul] at hh
    refine hh.congr' ?_
    filter_upwards [highProbability_atTop P (eventually_gt_atTop 0)] with i hn
    have hn' : 0 < (i.1:ℝ) := Nat.cast_pos.mpr hn
    simp only [Function.comp_apply, scaledSum, neg_sub, rpow_sub hn']
    field_simp
  have hg : Tendsto (fun i ↦ empiricalMean s A.G i.1 i.2) (highProbability P)
      (𝓝 (∫ x, A.G x ∂unitLaw)) := by
    rw [Metric.tendsto_nhds]
    intro e he
    simpa only [Real.dist_eq] using s.empiricalMean_highProbability A.measurable A.integrable he
  have hrate := (tendsto_rpow_neg_atTop (show 0 < 2*r-1 by linarith [hr.1])).comp hnat
  have hs (ε : ℝ) (hε : 0 < ε) : ∀ᶠ i in highProbability P,
      Interior t r (fun j ↦ s.obs j i.2) i.1 (H i.1 i.2) ∧
      |∑ j ∈ Finset.range i.1, poleTerm t r (s.obs j i.2) (H i.1 i.2)| ≤ ε * (i.1 : ℝ)^r := by
    filter_upwards [small_shift s ht hr hlt hp hb hε,
      highProbability_atTop P (eventually_gt_atTop 0)] with i he hn
    simpa only [mul_div_cancel_left₀ _ (rpow_pos_of_pos (Nat.cast_pos.mpr hn) r).ne'] using he
  have hu : Tendsto (fun i ↦ (∑ j ∈ Finset.range i.1,
      poleTerm t r (s.obs j i.2) (H i.1 i.2)) / (i.1 : ℝ)^r) (highProbability P) (𝓝 0) := by
    rw [Metric.tendsto_nhds]
    intro ε hε
    filter_upwards [hs _ (half_pos hε), highProbability_atTop P (eventually_gt_atTop 0)]
      with i he hn
    have hn' := rpow_pos_of_pos (Nat.cast_pos.mpr hn : 0 < (i.1:ℝ)) r
    rw [Real.dist_eq, sub_zero, abs_div, abs_of_pos hn']
    exact ((div_le_iff₀ hn').mpr he.2).trans_lt (half_lt_self hε)
  rw [Metric.tendsto_nhds]
  intro ε hε
  apply highProbability_of_bounded hb
  intro U hU
  apply highProbability_of_bounded hk
  intro V hV
  let R := max U V
  have hR : 0 < R := hU.trans_le (le_max_left _ _)
  have hrad := (tendsto_rpow_atTop (show 0 < r by linarith [hr.1])).comp hnat
  have hbox := (hrad.inv_tendsto_atTop).const_mul R
  rw [mul_zero] at hbox
  have hlim := ((((hu.abs.add hbase.abs).const_mul (A.C + 1)).add
    ((hrate.mul hg).const_mul (A.C * R))).add hf.abs).const_mul R
  simp only [abs_zero, zero_add, zero_mul, mul_zero] at hlim
  filter_upwards [hi, hs 1 one_pos, hbox.eventually (gt_mem_nhds A.ε_pos),
    hlim.eventually (gt_mem_nhds hε), highProbability_atTop P (eventually_gt_atTop 0)]
    with i hz hu' ha he hn
  intro hv hu''
  have hn' := rpow_pos_of_pos (Nat.cast_pos.mpr hn : 0 < (i.1:ℝ)) r
  rw [Real.norm_eq_abs,abs_mul,abs_of_pos hn',mul_comm,← le_div_iff₀ hn'] at hv hu''
  have hd : max |H i.1 i.2| |K i.1 i.2| ≤ R / (i.1:ℝ)^r :=
    max_le (hu''.trans (div_le_div_of_nonneg_right (le_max_left _ _) hn'.le))
      (hv.trans (div_le_div_of_nonneg_right (le_max_right _ _) hn'.le))
  rw [Real.dist_eq,sub_zero]
  exact (side_bound s y ht (fun j ↦ hy j i.2) A hn (fun j _ ↦ hp j i.2)
    hz hu'.1 hR (hd.trans_lt (by rw [div_eq_mul_inv]; exact ha)) hd).trans_lt he

end Asymptotics.FKMLLinked
