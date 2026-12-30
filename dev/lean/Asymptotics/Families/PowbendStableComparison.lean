module

public import Asymptotics.Families.PowbendStableUniform
public import Asymptotics.Families.PowbendStableTransfer
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Stable comparison probabilities for the power-bend cutoff

The centered ranks converge in distribution. Uniform control
of the deterministic drift on root-n windows allows fitted and
fixed exponents in the same score test.

## Deviations

This is a scalar threshold comparison, including zero for a
finite first moment. No joint law with the fitted exponent is
asserted.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Stable

noncomputable section

open Boundary Heavy

variable {n : ℕ}

variable {s u a b : ℝ}
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {Q : Measure ℝ} [IsProbabilityMeasure Q] (sample : IIDSample P (μ s))

theorem fluctuation_event (hs : 1 < s) (hu : s < 3)
    (hQ : charFun Q = characteristic s) (t : ℝ) :
    Tendsto (fun n ↦ P {ω | t ≤ fluctuation sample n ω}) atTop (𝓝 (Q (Ici t))) := by
  have h := fluctuation_limit sample hs hu hQ
  let _ := atomless hs hu hQ
  have hnull : Q.map id (frontier (Ici t)) = 0 := by
    rw [Measure.map_id,frontier_Ici,measure_singleton]
  have ht := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' h.tendsto hnull
  change Tendsto (fun n ↦ (P.map (fluctuation sample n)) (Ici t))
    atTop (𝓝 (Q.map id (Ici t))) at ht
  rw [Measure.map_id] at ht
  exact ht.congr fun n ↦
    Measure.map_apply_of_aemeasurable (fluctuation_meas sample n) measurableSet_Ici

omit [IsProbabilityMeasure P] in
theorem drift_probability (hs : 1 < s) (hu : s < 3) (h : Window s a b u)
    {S : ℕ → Ω → ℝ} (hb : BoundedInProbability P
      (fun n ω ↦ sqrt (n : ℝ) * (S n ω - s))) {ε : ℝ} (hε : 0 < ε) :
    Tendsto (fun n ↦ P {ω | ε ≤ |shift s u (S n ω) n - drift s u|}) atTop (𝓝 0) := by
  refine tendsto_order.2 ⟨fun _ ha ↦ .of_forall fun _ ↦ ha.trans_le bot_le, ?_⟩
  intro η hη
  obtain ⟨R,hR,hr⟩ := hb η hη
  filter_upwards [hr,uniform hs hu h hR hε] with n hn hw
  refine lt_of_le_of_lt (measure_mono ?_) hn
  intro ω hω
  change R < ‖sqrt (n : ℝ) * (S n ω - s)‖
  rw [Real.norm_eq_abs,abs_mul,abs_of_nonneg (sqrt_nonneg _)]
  exact lt_of_not_ge fun hbad ↦ (hw _ hbad).not_ge hω

omit [IsProbabilityMeasure P] in
theorem comparison_iff (u q : ℝ) (hn : 0 < n) (ω : Ω) :
    (n : ℝ) * mean q (u / scale s n) ≤ total (data sample n ω) ↔
      -shift s u q n ≤ fluctuation sample n ω := by
  rw [fluctuation_eq,shift]
  have h := scale_pos s hn
  field_simp
  constructor <;> intro <;> linarith

theorem compare_window (hs : 1 < s) (hu : s < 3)
    (hQ : charFun Q = characteristic s) {S : ℕ → Ω → ℝ}
    (hb : BoundedInProbability P (fun n ω ↦ sqrt (n : ℝ) * (S n ω - s)))
    (h : Window s a b u) : Comparison sample S Q (drift s) u := by
  let _ := atomless hs hu hQ
  have hc := PositiveThresholds.ici (Q := Q) (fun x ↦ measure_singleton x)
  let d := -drift s u
  apply tendsto_order.2
  constructor
  · intro y hy
    have h' : ∀ᶠ t in 𝓝 d, y < Q (Ici t) :=
      (hc.continuousAt (x := d)).eventually (Ioi_mem_nhds hy)
    obtain ⟨t,ht,ht'⟩ := ((h'.filter_mono nhdsWithin_le_nhds).and
      (self_mem_nhdsWithin (s := Ioi d))).exists
    have hε : 0 < t - d := sub_pos.mpr ht'
    have hz := ENNReal.Tendsto.sub (fluctuation_event sample hs hu hQ t)
      (drift_probability hs hu h hb hε) (Or.inr ENNReal.zero_ne_top)
    rw [tsub_zero] at hz
    filter_upwards [hz.eventually (Ioi_mem_nhds ht),eventually_gt_atTop (0 : ℕ)] with n hm hn
    refine lt_of_lt_of_le hm (tsub_le_iff_right.mpr
      ((measure_mono ?_).trans (measure_union_le _ _)))
    intro ω hω
    change t ≤ fluctuation sample n ω at hω
    by_cases he : t - d ≤ |shift s u (S n ω) n - drift s u|
    · exact Or.inr he
    left
    apply (comparison_iff sample u (S n ω) hn ω).mpr
    unfold d at he
    linarith [(abs_lt.mp (not_le.mp he)).1]
  intro y hy
  have h' : ∀ᶠ t in 𝓝 d, Q (Ici t) < y :=
    (hc.continuousAt (x := d)).eventually (Iio_mem_nhds hy)
  obtain ⟨t,ht,ht'⟩ := ((h'.filter_mono nhdsWithin_le_nhds).and
    (self_mem_nhdsWithin (s := Iio d))).exists
  have hε : 0 < d - t := sub_pos.mpr ht'
  have hz := (fluctuation_event sample hs hu hQ t).add (drift_probability hs hu h hb hε)
  rw [add_zero] at hz
  filter_upwards [hz.eventually (Iio_mem_nhds ht),eventually_gt_atTop (0 : ℕ)] with n hm hn
  refine lt_of_le_of_lt ((measure_mono ?_).trans (measure_union_le _ _)) hm
  intro ω hω
  have hω' := (comparison_iff sample u (S n ω) hn ω).mp hω
  by_cases he : d - t ≤ |shift s u (S n ω) n - drift s u|
  · exact Or.inr he
  left
  change t ≤ fluctuation sample n ω
  unfold d at he
  linarith [(abs_lt.mp (not_le.mp he)).2]

theorem comparison (hs : 1 < s) (hu : s < 3)
    (hQ : charFun Q = characteristic s) (S : ℕ → Ω → ℝ)
    (hb : BoundedInProbability P (fun n ω ↦ sqrt (n : ℝ) * (S n ω - s)))
    (u : ℝ) (hp : 0 < u) : Comparison sample S Q (drift s) u :=
  compare_window sample hs hu hQ hb
    (show Window s u u u from ⟨hp.le,le_rfl,le_rfl,Or.inr hp⟩)

theorem compare_zero (hs : 2 < s) (hu : s < 3)
    (hQ : charFun Q = characteristic s) (S : ℕ → Ω → ℝ)
    (hb : BoundedInProbability P (fun n ω ↦ sqrt (n : ℝ) * (S n ω - s))) :
    Comparison sample S Q (drift s) 0 :=
  compare_window sample (by linarith) hu hQ hb
    (show Window s 0 0 0 from ⟨le_rfl,le_rfl,le_rfl,Or.inl hs⟩)

end
end Asymptotics.Powbend.Stable
end
