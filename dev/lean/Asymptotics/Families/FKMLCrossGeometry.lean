module

public import Asymptotics.Families.FKMLHeldGeometry
import all Asymptotics.Families.FKMLHeldGeometry
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Mixed physical and shape restrictions in the fractional FKML chart

Fixing one physical coordinate and either shape leaves no root-n motion.
Both physical and shape errors are controlled by the larger endpoint error.

## Deviations
Requires consistency in endpoint coordinates and tightness of the two
endpoint reports. The restrictions hold at the normalized truth.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory Filter Topology Real Asymptotics.Face
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLJoint
open Asymptotics.FKMLHeld
namespace Asymptotics.FKMLCross

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {Q : ℕ → Ω → Chart}

private theorem combine {x y a b : ℝ} (ha : |a| ≤ 2) (hb : |b| ≤ 2) :
    |a*x + b*y| ≤ 2 * (|x| + |y|) := by
  apply (abs_add_le _ _).trans
  rw [abs_mul, abs_mul, mul_add]
  gcongr

private theorem unit_bound {x : ℝ} (hx : x ∈ Frac) : |x| ≤ 2 := by
  rw [abs_le]
  constructor <;> linarith [hx.1, hx.2]

private theorem ratio_bound {a : ℝ} (ha : a ∈ Frac) (ht : t ∈ Frac) (hr : r ∈ Frac) :
    |a*t/r| ≤ 2 := by
  have ha0 : 0 < a := by linarith [ha.1]
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  rw [abs_of_pos (by positivity), div_le_iff₀ hr0]
  nlinarith [hr.1, ha.2, ht.2]

theorem chart_bound (ht : t ∈ Frac) (hr : r ∈ Frac) {q : Chart}
    (ha : q.2.1 ∈ Frac) (hb : q.2.2 ∈ Frac)
    (hp : q.1.1 = 1 ∨ q.1.2 = t) (hs : q.2.1 = t ∨ q.2.2 = r) :
    ‖q - trueParam t r‖ ≤ 2 * (|(toChart t r q).1.1| + |(toChart t r q).1.2|) := by
  let x := (toChart t r q).1.1
  let y := (toChart t r q).1.2
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have ha0 : 0 < q.2.1 := by linarith [ha.1]
  have hb0 : 0 < q.2.2 := by linarith [hb.1]
  have hx : |x| ≤ 2 * (|x| + |y|) := by linarith [abs_nonneg x, abs_nonneg y]
  have hy : |y| ≤ 2 * (|x| + |y|) := by linarith [abs_nonneg x, abs_nonneg y]
  have hz : 0 ≤ 2 * (|x| + |y|) := by positivity
  change ‖q - trueParam t r‖ ≤ 2 * (|x| + |y|)
  simp only [trueParam, Prod.norm_def, Prod.fst_sub, Prod.snd_sub, Real.norm_eq_abs,
    max_le_iff]
  rcases hp with hμ | hσ <;> rcases hs with hl | hu
  · rw [hμ, hl, sub_self, sub_self, abs_zero]
    refine ⟨⟨hz, ?_⟩, hz, ?_⟩
    · rw [show q.1.2 - t = t*x by simp only [x, toChart, hl, hμ]; field_simp]
      simpa using combine (x := x) (y := y) (unit_bound ht) (show |(0 : ℝ)| ≤ 2 by norm_num)
    · rw [show q.2.2 - r = r*x + (-q.2.2)*y by
        simp only [x, y, toChart, hl, hμ]; field_simp; ring]
      exact combine (unit_bound hr) (by rw [abs_neg]; exact unit_bound hb)
  · rw [hμ, hu, sub_self, sub_self, abs_zero]
    refine ⟨⟨hz, ?_⟩, ?_, hz⟩
    · rw [show q.1.2 - t = t*y by simp only [y, toChart, hu, hμ]; field_simp; ring]
      simpa using combine (x := x) (y := y) (show |(0 : ℝ)| ≤ 2 by norm_num) (unit_bound ht)
    · rw [show q.2.1 - t = (-q.2.1)*x + t*y by
        simp only [x, y, toChart, hu, hμ]; field_simp; ring]
      exact combine (by rw [abs_neg]; exact unit_bound ha) (unit_bound ht)
  · rw [hσ, hl, sub_self, abs_zero]
    refine ⟨⟨?_, hz⟩, hz, ?_⟩
    · rw [show q.1.1 - 1 = -x by simp [x, toChart, hl, hσ, ht0.ne'], abs_neg]
      exact hx
    · rw [show q.2.2 - r = -(q.2.2*r/t)*x + (-q.2.2)*y by
        simp only [x, y, toChart, hl, hσ]; field_simp; ring]
      exact combine (by rw [abs_neg]; exact ratio_bound hb hr ht)
        (by rw [abs_neg]; exact unit_bound hb)
  · rw [hσ, hu, sub_self, sub_self, abs_zero]
    refine ⟨⟨?_, hz⟩, ?_, hz⟩
    · rw [show q.1.1 - 1 = (t/r)*y by simp only [y, toChart, hu, hσ]; field_simp; ring]
      have hr' : |t/r| ≤ 2 := by
        rw [abs_of_pos (by positivity), div_le_iff₀ hr0]; linarith [ht.2, hr.1]
      simpa using combine (x := x) (y := y) (show |(0 : ℝ)| ≤ 2 by norm_num) hr'
    · rw [show q.2.1 - t = (-q.2.1)*x + -(q.2.1*t/r)*y by
        simp only [x, y, toChart, hu, hσ]; field_simp; ring]
      exact combine (by rw [abs_neg]; exact unit_bound ha)
        (by rw [abs_neg]; exact ratio_bound ha ht hr)

variable (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hlim : Tendsto (fun i ↦ toChart t r (Q i.1 i.2)) (highProbability P) (𝓝 (truth t r)))
    (hb : BoundedInProbability P (report t r Q))
    (hh : ∀ᶠ i in highProbability P,
      ((Q i.1 i.2).1.1 = 1 ∨ (Q i.1 i.2).1.2 = t) ∧
      ((Q i.1 i.2).2.1 = t ∨ (Q i.1 i.2).2.2 = r))

include ht hr hlim hh in
private theorem error_bound :
    ∀ᶠ i in highProbability P, ‖Q i.1 i.2 - trueParam t r‖ ≤
      2 * (|(toChart t r (Q i.1 i.2)).1.1| + |(toChart t r (Q i.1 i.2)).1.2|) := by
  have hf : (Frac ×ˢ Frac : Set Pair) ∈ 𝓝 (t, r) :=
    (isOpen_Ioo.prod isOpen_Ioo).mem_nhds ⟨ht, hr⟩
  filter_upwards [hh, hlim.snd_nhds.eventually hf] with i hi hf'
  exact chart_bound ht hr hf'.1 hf'.2 hi.1 hi.2

include ht hr hlim hb hh

theorem zero_geometry : Geometry P t r Q 0 := by
  apply geometry_of_error ht hr 0 (fun _ ↦ 0)
  simp only [zero_smul, sub_zero]
  obtain ⟨hl, hu⟩ := endpoints ht hr hb
  have he := (hl.abs.add hu.abs).const_mul 2
  rw [abs_zero, zero_add, mul_zero] at he
  rw [tendsto_zero_iff_norm_tendsto_zero]
  refine squeeze_zero' (Eventually.of_forall fun _ ↦ norm_nonneg _) ?_ he
  filter_upwards [error_bound ht hr hlim hh] with i hi
  rw [norm_smul, Real.norm_of_nonneg (sqrt_nonneg _)]
  refine (mul_le_mul_of_nonneg_left ((norm_snd_le _).trans hi) (sqrt_nonneg _)).trans_eq ?_
  simp only [abs_mul, abs_of_nonneg (sqrt_nonneg _)]
  ring

/-- The full parameter error is tight at the slower of the two endpoint rates. -/
theorem tight_rate :
    BoundedInProbability P (fun (n : ℕ) w ↦ (n : ℝ) ^ min t r • (Q n w - trueParam t r)) := by
  intro η hη
  have hη' : 0 < η / 2 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
  obtain ⟨R, hR, hb'⟩ := hb _ hη'
  refine ⟨4 * R, by positivity, ?_⟩
  have he := highProbability_iff.mp (error_bound ht hr hlim hh)
  filter_upwards [hb', he.eventually (gt_mem_nhds hη'), eventually_ge_atTop 1] with n hn he' hn'
  refine lt_of_le_of_lt (le_trans (measure_mono ?_) (measure_union_le _ _))
    ((ENNReal.add_lt_add hn he').trans_le (ENNReal.add_halves η).le)
  intro w hw
  by_contra hs
  simp only [mem_union, mem_ofPred_eq, not_or, not_lt, not_not] at hs
  have h1 : 1 ≤ (n : ℝ) := by exact_mod_cast hn'
  have h2 : 0 ≤ (n : ℝ) := by positivity
  have hl := Real.rpow_le_rpow_of_exponent_le h1 (min_le_left t r)
  have hu := Real.rpow_le_rpow_of_exponent_le h1 (min_le_right t r)
  change 4 * R < ‖(n : ℝ) ^ min t r • (Q n w - trueParam t r)‖ at hw
  apply hw.not_ge
  rw [norm_smul, Real.norm_of_nonneg (by positivity)]
  refine (mul_le_mul_of_nonneg_left hs.2 (by positivity)).trans ?_
  have hmax := hs.1
  simp only [report, scaledReport, Prod.norm_def, Real.norm_eq_abs, max_le_iff,
    abs_mul, abs_of_nonneg (Real.rpow_nonneg h2 _)] at hmax
  have hL := (mul_le_mul_of_nonneg_right hl (abs_nonneg _)).trans hmax.1
  have hU := (mul_le_mul_of_nonneg_right hu (abs_nonneg _)).trans hmax.2
  linarith only [hL, hU]

end Asymptotics.FKMLCross
