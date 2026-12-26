module

public import Asymptotics.Families.FKMLUniformLift
import all Asymptotics.Families.FKMLUniformSelection
import all Asymptotics.Families.FKMLUniformSingle
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact selection probabilities for the centered uniform FKML fit

## Deviations
The center is held at truth. Scale and both shapes are free. The fit
must be measurable and almost surely eventually globally maximizing.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.Threshold
namespace Asymptotics.FKMLGlobal.Uniform
open TukeyLambdaRegular

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {m S : ℝ} (y : IIDSample P (Strong.law (param m S)))

private abbrev Data := (ℝ × ℝ) × ℝ

open Classical in
private theorem transfer (hs : 0 < S) (A : ℕ → Set Ω) (hm : ∀ n, MeasurableSet (A n))
    (g : Data → ℝ) (hc : Continuous g) (hnul : ∀ᵐ z ∂source S, g z ≠ 0)
    (hp : ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, StrictMono N → ∀ z,
      Tendsto (fun j ↦ inputs y (N j) w) atTop (𝓝 z) → g z ≠ 0 →
      ∀ᶠ j in atTop, w ∈ A (N j) ↔ 0 < g z) :
    Tendsto (fun n ↦ P (A n)) atTop (𝓝 (source S {z | 0 < g z})) := by
  let := source_prob hs
  have hx := inputs_limit y hs
  let X := fun n ↦ (hx.forall_aemeasurable n).mk (inputs y n)
  have hX (n) : Measurable (X n) := (hx.forall_aemeasurable n).measurable_mk
  have hx' := hx.congr (fun n ↦ (hx.forall_aemeasurable n).ae_eq_mk) (ae_of_all _ fun _ ↦ rfl)
  let B := fun n w ↦ |g (X n w)| + 1 / ((n : ℝ) + 1)
  let Y := fun n w ↦ if w ∈ A n then B n w else -(B n w)
  have hy (n) : Measurable (Y n) := by
    have hb : Measurable (B n) := (hc.abs.measurable.comp (hX n)).add measurable_const
    exact Measurable.ite (hm n) hb hb.neg
  have h : TendstoInDistribution Y atTop (g ∘ id) (fun _ ↦ P) (source S) := by
    refine limit_of_pathwise_subsequences hc hx' hX hy ?_
    filter_upwards [hp, ae_all_iff.mpr (fun n ↦ (hx.forall_aemeasurable n).ae_eq_mk)]
      with w hw hobs N hn z hz
    have hz' : Tendsto (fun j ↦ inputs y (N j) w) atTop (𝓝 z) :=
      hz.congr fun j ↦ (hobs _).symm
    have ht : Tendsto (fun j ↦ g (X (N j) w)) atTop (𝓝 (g z)) := (hc.tendsto _).comp hz
    have hb : Tendsto (fun j ↦ B (N j) w) atTop (𝓝 |g z|) := by
      simpa only [add_zero] using! ht.abs.add (tendsto_one_div_add_atTop_nhds_zero_nat.comp
        hn.tendsto_atTop)
    rcases lt_trichotomy 0 (g z) with hl|he|hr
    · rw [abs_of_pos hl] at hb
      refine hb.congr' ?_
      filter_upwards [hw N hn z hz' hl.ne'] with j hj
      exact (ite_eq_left (hj.mpr hl)).symm
    · rw [← he, abs_zero] at hb
      rw [← he]
      rw [tendsto_zero_iff_norm_tendsto_zero]
      simp only [Real.norm_eq_abs]
      refine hb.congr fun j ↦ ?_
      have h0 : 0 ≤ B (N j) w := by unfold B; positivity
      unfold Y
      split <;> simp [abs_of_nonneg h0]
    · have hh := hb.neg
      rw [abs_of_neg hr, neg_neg] at hh
      refine hh.congr' ?_
      filter_upwards [hw N hn z hz' hr.ne] with j hj
      exact (ite_eq_right (mt hj.mp hr.not_gt)).symm
  have hz : (source S).map (g ∘ id) (frontier (Ioi 0)) = 0 := by
    rw [frontier_Ioi, Measure.map_apply_of_aemeasurable h.aemeasurable_limit
      (measurableSet_singleton _)]
    change source S {z | g z = 0} = 0
    simpa [ae_iff] using hnul
  have ht := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' h.tendsto hz
  change Tendsto (fun n ↦ P.map (Y n) (Ioi 0)) atTop (𝓝 ((source S).map g (Ioi 0))) at ht
  rw [Measure.map_apply hc.measurable measurableSet_Ioi] at ht
  refine ht.congr fun n ↦ ?_
  rw [Measure.map_apply (hy n) measurableSet_Ioi]
  congr 1
  ext w
  have hb : 0 < B n w := by unfold B; positivity
  by_cases hw : w ∈ A n <;> simp [Y, hw, hb, hb.not_gt]

private def GoodLimit (z : Data) : Prop :=
  0 < z.1.1 ∧ 0 < z.1.2 ∧ z.1.1 ≠ z.1.2 ∧ z.2 ≠ 0

private theorem good_limit (hs : 0 < S) : ∀ᵐ z ∂source S, GoodLimit z := by
  let μ := expMeasure (1 / (2 * S))
  have hr : 0 < 1 / (2 * S) := by positivity
  let : IsProbabilityMeasure μ := isProbabilityMeasure_expMeasure hr
  let : NullSingletonClass μ := by unfold μ expMeasure gammaMeasure; infer_instance
  have he := Threshold.exp_tail hr 0
  simp only [le_refl, ite_true, mul_zero, neg_zero, exp_zero, measureReal_def,
    ENNReal.toReal_eq_one_iff] at he
  have hp : ∀ᵐ x ∂μ, 0 < x := by
    rw [ae_iff]
    change μ (Ioi 0)ᶜ = 0
    rw [measure_compl measurableSet_Ioi (measure_ne_top _ _), measure_univ,
      show μ (Ioi 0) = 1 from he,
      tsub_self]
  have hh : ∀ᵐ e ∂μ.prod μ, 0 < e.1 ∧ 0 < e.2 ∧ e.1 ≠ e.2 := by
    filter_upwards [Measure.quasiMeasurePreserving_fst.ae hp,
      Measure.quasiMeasurePreserving_snd.ae hp, off_diag μ] with e h1 h2 h3
    exact ⟨h1, h2, h3⟩
  have hz : ∀ᵐ x ∂Alias.normal, x ≠ 0 := by simp [ae_iff]
  change ∀ᵐ z ∂(μ.prod μ).prod Alias.normal, _
  filter_upwards [Measure.quasiMeasurePreserving_fst.ae hh,
    Measure.quasiMeasurePreserving_snd.ae hz] with z h1 h2
  exact ⟨h1.1, h1.2.1, h1.2.2, h2⟩

private def region (b : Option Bool) (z : Data) :=
  match b with
  | none => 0 < z.2
  | some j => z.2 < 0 ∧ pick (!j) z.1 < pick j z.1

private theorem mass (hs : 0 < S) (b : Option Bool) :
    source S {z | region b z} = if b.isSome then 1 / 4 else 1 / 2 := by
  let μ := expMeasure (1 / (2 * S))
  let : IsProbabilityMeasure μ := isProbabilityMeasure_expMeasure (one_div_pos.mpr (by positivity))
  let : NullSingletonClass μ := by unfold μ expMeasure gammaMeasure; infer_instance
  have hg : Alias.normal (Iic 0) = 1 / 2 :=
    Face.gaussian_half_nonpositive _ (Real.toNNReal_pos.mpr Alias.info_pos).ne'
  change (μ.prod μ).prod Alias.normal _ = _
  cases b with
  | none =>
    rw [show {z | region none z} = univ ×ˢ Ioi 0 by ext; simp [region],
      Measure.prod_prod, measure_univ, one_mul, ← compl_Iic,
      prob_compl_eq_one_sub measurableSet_Iic, hg, ENNReal.sub_half ENNReal.one_ne_top]
    rfl
  | some j =>
    let A := {e : ℝ × ℝ | pick (!j) e < pick j e}
    have ha : (μ.prod μ) A = 1 / 2 := by
      have hh : (μ.prod μ) {e | event (fun i ↦ i == j) e} = 1 / 2 := by
        cases j <;> simp [event_prob]
      rw [← hh]
      apply measure_congr
      filter_upwards [off_diag μ] with e he
      cases j <;> simp [A, pick, event]; grind
    have hb : Alias.normal (Iio 0) = 1 / 2 := by
      rw [← hg]
      apply measure_congr
      have hz : ∀ᵐ x ∂Alias.normal, x ≠ 0 := by simp [ae_iff]
      filter_upwards [hz] with x hx
      simp [le_iff_lt_or_eq, hx]
    rw [show {z | region (some j) z} = A ×ˢ Iio 0 by ext; simp [region, A, and_comm],
      Measure.prod_prod, ha, hb]
    change (1 / 2:ENNReal) * (1 / 2) = 1 / 4
    apply (ENNReal.toReal_eq_toReal_iff' (by finiteness) (by simp)).mp
    norm_num [ENNReal.toReal_mul, ENNReal.toReal_div]

private def signal (b : Option Bool) (z : Data) :=
  max 0 (min z.1.1 z.1.2) * |z.1.1 - z.1.2| * |z.2| *
    match b with
    | none => z.2
    | some j => min (-z.2) (pick j z.1 - pick (!j) z.1)

private theorem signal_good {z : Data} {b : Option Bool} (h : signal b z ≠ 0) : GoodLimit z := by
  simp only [signal, ne_eq, mul_eq_zero, abs_eq_zero, sub_eq_zero, not_or] at h
  have ht := lt_of_le_of_ne (le_max_left _ _) (Ne.symm h.1.1.1)
  simp only [lt_max_iff, lt_self_iff_false, false_or, lt_min_iff] at ht
  exact ⟨ht.1, ht.2, h.1.1.2, h.1.2⟩

private theorem signal_spec {z : Data} (h : GoodLimit z) (b : Option Bool) :
    signal b z ≠ 0 ∧ (0 < signal b z ↔ region b z) := by
  have ht : 0 < max 0 (min z.1.1 z.1.2) * |z.1.1 - z.1.2| * |z.2| :=
    mul_pos (mul_pos (lt_max_of_lt_right (lt_min h.1 h.2.1))
      (abs_pos.mpr (sub_ne_zero.mpr h.2.2.1))) (abs_pos.mpr h.2.2.2)
  unfold signal
  rw [mul_pos_iff_of_pos_left ht]
  constructor
  · apply mul_ne_zero ht.ne'
    cases b with
    | none => exact h.2.2.2
    | some j =>
      have hd : pick j z.1 ≠ pick (!j) z.1 := by
        cases j
        · exact h.2.2.1
        · exact h.2.2.1.symm
      simp only [min_def]
      split
      · exact neg_ne_zero.mpr h.2.2.2
      · exact sub_ne_zero.mpr hd
  · cases b <;> simp [region, lt_min_iff]

/-- None means both shapes below one. Some b means only side b equals one,
where false denotes left and true denotes right. -/
def selected (b : Option Bool) (q : Chart) : Prop :=
  match b with
  | none => q.2.1 < 1 ∧ q.2.2 < 1
  | some j => shape j q = 1 ∧ shape (!j) q < 1

theorem shape_selection_probability (hs : 0 < S) (q : ℕ → Ω → Chart)
    (hm : ∀ n, Measurable (q n))
    (hf : ∀ᵐ w ∂P, ∀ᶠ n in atTop, maxFit y m (q n w) n w)
    (b : Option Bool) :
    Tendsto (fun n ↦ P {w | selected b (q n w)}) atTop
      (𝓝 (if b.isSome then 1 / 4 else 1 / 2)) := by
  have hc : Continuous (signal b) := by
    have hl := pick_cont false
    have hr := pick_cont true
    unfold signal
    rcases b with _|(_|_)
    · fun_prop
    · simp only [Bool.not_false]
      fun_prop
    · simp only [Bool.not_true]
      fun_prop
  have ha (n) : MeasurableSet {w | selected b (q n w)} := by
    cases b with
    | none =>
      exact (measurableSet_lt (hm n).snd.fst measurable_const).inter
        (measurableSet_lt (hm n).snd.snd measurable_const)
    | some j =>
      exact (measurableSet_eq_fun ((shape_cont j).measurable.comp (hm n))
        measurable_const).inter
        (measurableSet_lt ((shape_cont (!j)).measurable.comp (hm n)) measurable_const)
  have hmass : source S {z | 0 < signal b z} = if b.isSome then 1 / 4 else 1 / 2 := by
    rw [← mass hs b]
    exact measure_congr ((good_limit hs).mono fun _ h ↦ (signal_spec h b).2)
  rw [← hmass]
  refine transfer y hs _ ha (signal b) hc ((good_limit hs).mono fun _ h ↦ (signal_spec h b).1) ?_
  filter_upwards [positive_interior y hs, negative_choice y hs q hf, hf]
    with w hp hn hfit N hN z hz hg
  have h := signal_good hg
  simp only [(signal_spec h b).2]
  rcases h.2.2.2.lt_or_gt with hneg|hpos
  · have hh := hn N hN z.1 z.2 hz.fst_nhds hz.snd_nhds h.1 h.2.1 hneg
    rcases h.2.2.1.lt_or_gt with hl|hr
    · filter_upwards [hh true hl] with j hj
      rcases b with _|(_|_) <;> simp [selected, region, pick, shape] at hj ⊢ <;> grind
    · filter_upwards [hh false hr] with j hj
      rcases b with _|(_|_) <;> simp [selected, region, pick, shape] at hj ⊢ <;> grind
  · filter_upwards [hp N hN z.1 z.2 hz.fst_nhds hz.snd_nhds h.1 h.2.1 hpos,
      hN.tendsto_atTop.eventually hfit] with j hj hk
    have hl := hj _ hk.1 hk.2 false
    have hr := hj _ hk.1 hk.2 true
    rcases b with _|(_|_) <;> simp [selected, region, pick, shape] at hl hr ⊢ <;> grind

end Asymptotics.FKMLGlobal.Uniform
