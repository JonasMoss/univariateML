module

public import Asymptotics.Families.GB2EdgeLaw

set_option linter.style.header false

/-! # A lower tail bound for the maximized GB2 edge gain

Placing a double Pareto join at the second arrival leaves only one
nonzero penalty. A sufficiently large first spacing forces a gain
above any specified nonnegative threshold.

## Deviations

The bound concerns the limiting experiment. It does not distinguish
which nonhard component wins or require uniqueness.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge
noncomputable section

theorem kink_area : area (penalty 0 1) = -1 := by
  have he : (fun z : ℝ ↦ (Ioi (0:ℝ)).indicator (fun _ ↦ (1:ℝ)) z -
      exp (-penalty 0 1 z)) = (Iic (0:ℝ)).indicator (fun z ↦ -exp (1*z)) := by
    ext z
    rcases lt_or_ge 0 z with hz|hz
    · simp [penalty, hz, not_le.mpr hz, max_eq_right (neg_nonpos.mpr hz.le)]
    · simp [penalty, hz, not_lt.mpr hz]
  rw [area, he, integral_indicator measurableSet_Iic, integral_neg, integral_exp_mul_Iic one_pos]
  simp

theorem first_spacing {E : ℕ → ℝ} (h : StrictMono E) {m : ℝ} (hm : 0 ≤ m)
    (hg : (1 + √(1 + m)) ^ 2 < E 1 - E 0) : ∃ p : Trial, m < score E p.w p.u p.k p.b := by
  let g := E 1 - E 0
  let w := 1 + √(1 + m)
  have hw : 1 < w := lt_add_of_pos_right _ (sqrt_pos.mpr (by positivity))
  have hw' := zero_lt_one.trans hw
  have h0 : 0 < g := sub_pos.mpr (h (by norm_num))
  refine ⟨⟨w,0,1,g/w,hw',le_rfl,zero_le_one,zero_add _⟩, ?_⟩
  have hs : (∑' i, penalty 0 1 ((E i - E 0) / w - g/w)) = g/w := by
    rw [tsum_eq_single 0]
    · simp [penalty, max_eq_left (div_pos h0 hw').le]
    · intro i hi
      have hgi : g ≤ E i - E 0 := sub_le_sub_right (h.monotone (Nat.one_le_iff_ne_zero.mpr hi)) _
      have hh := div_le_div_of_nonneg_right hgi hw'.le
      simp [penalty, hh]
  change m < score E w 0 1 (g/w)
  rw [score, kink_area, hs, mul_add, mul_div_cancel₀ _ hw'.ne']
  have he : m = w ^ 2 - 2*w := by
    unfold w
    nlinarith [sq_sqrt (by positivity : 0 ≤ 1 + m)]
  have hpos := mul_pos (sub_pos.mpr hw) (sub_pos.mpr (show w ^ 2 < g from hg))
  rw [he, lt_sub_iff_add_lt, ← lt_sub_iff_add_lt', div_lt_iff₀ hw']
  nlinarith

/-- Every measurable version of the limiting maximum satisfies this bound.
At zero the bound is exp(-4). -/
theorem gain_tail {M : Path → ℝ}
    (hv : ∀ᵐ x ∂stdExpSpace, ∀ t, limit (marks x) t ≤ M x) {m : ℝ} (hm : 0 ≤ m) :
    ENNReal.ofReal (exp (-((1 + √(1 + m)) ^ 2))) ≤ stdExpSpace {x | m < M x} := by
  let a := (1 + √(1 + m)) ^ 2
  have ha : 0 ≤ a := sq_nonneg _
  have ht : stdExpSpace {x | a < x 1} = ENNReal.ofReal (exp (-a)) := by
    have hl : stdExpSpace.map (fun x : Path ↦ x 1) = expMeasure 1 :=
      (LeftGammaJointRace.stdSample.law 1).map_eq
    rw [← show (fun x : Path ↦ x 1) ⁻¹' Ioi a = {x | a < x 1} from rfl,
      ← Measure.map_apply (measurable_pi_apply 1) measurableSet_Ioi,hl,
      TauCeti.Probability.measure_Ioi_expMeasure one_pos]
    simp [ha]
  rw [← show stdExpSpace {x | a < x 1} = ENNReal.ofReal (exp (-((1 + √(1 + m)) ^ 2))) from ht]
  apply measure_mono_ae
  filter_upwards [arrival_ae, hv] with x hx hvx
  intro hg
  have hd : a < marks x 1 - marks x 0 := by
    simp only [marks,OrderedArrivals.times,Finset.sum_range_succ,Finset.sum_range_zero,
      zero_add,add_sub_cancel_left]
    exact hg
  obtain ⟨p,hp⟩ := first_spacing hx.strict hm hd
  exact hp.trans_le (hvx (some p))

/-- The maximum in the gain law satisfies the bound even in the presence of ties. -/
theorem maximum_tail {M : Path → ℝ}
    (hw : ∀ᵐ x ∂stdExpSpace, ∀ q, Wins (limit (marks x)) q → M x = limit (marks x) q)
    {m : ℝ} (hm : 0 ≤ m) :
    ENNReal.ofReal (exp (-((1 + √(1 + m)) ^ 2))) ≤ stdExpSpace {x | m < M x} := by
  apply gain_tail _ hm
  filter_upwards [arrival_ae,hw] with x hx hwx
  obtain ⟨q,hq⟩ := attained hx
  intro t
  rw [hwx q hq]
  exact hq t

/-- The fourth coordinate of the joint law is the maximized gain. -/
theorem winner_tail {W : Path → Report}
    (hw : ∀ᵐ x ∂stdExpSpace, ∀ q, Wins (limit (marks x)) q → W x = report 1 (limit (marks x)) q)
    {m : ℝ} (hm : 0 ≤ m) :
    ENNReal.ofReal (exp (-((1 + √(1 + m)) ^ 2))) ≤ stdExpSpace {x | m < (W x).2.2.2.1} := by
  apply maximum_tail (M := fun x ↦ (W x).2.2.2.1) _ hm
  filter_upwards [hw] with x hx
  intro q hq
  rw [hx q hq]
  cases q <;> rfl

end
end Asymptotics.GB2Edge
end
