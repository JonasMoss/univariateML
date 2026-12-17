module

public import Asymptotics.Families.GedLocalRace
import all Asymptotics.Families.GedWinnerContact

set_option linter.style.header false

/-! # Compact containment for every competitive GED and fixed-skew SGED fit

On the marked race the physical endpoints of all finite fits that
beat the best covering interval are tight. Conversion to the mean chart
moves either displacement by at most a bounded multiple of the total
temperature. Contact at the covering interval supplies a deterministic
temperature gap for both a free and a fixed mean.

## Deviations

The skew fraction is fixed strictly inside the unit interval. The
probability bound applies to all competing trials simultaneously.
To deduce convergence for a selected sequence we require that it really
maximizes the closed likelihood with probability tending to one.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
open scoped ENNReal
namespace Asymptotics.GedLocal
open BhattRace BhattExperiment GedMovingGain GedMovingSelection
open Twopiece3SgedUniformTight Twopiece3SgedUniformChart Threshold
open UnivariateML.TwoPiece2SGED (freeShapeLogLik)

variable {n : ℕ} {r A B : ℝ} {w : Path} {p : Point} {held : Bool}

theorem temperature_gap (hr : r ∈ Ioo (0 : ℝ) 1) :
    ∃ δ > 0, ∀ (held : Bool) (w : Path) (n : ℕ) (A : ℝ) (p : Point),
      0 < n → w ∈ anchored held n A → p ∈ finite r held w n →
      0 ≤ score r held w n p → δ ≤ p.2 := by
  obtain ⟨ε,hε,hbound⟩ := GedWinnerContact.competitive_temperature_gap hr
  refine ⟨min 1 ε, lt_min one_pos hε, ?_⟩
  intro held w n A p hn ha hp hc
  let : Nonempty (Fin n) := ⟨⟨0,hn⟩⟩
  let x := obs (1/2) (1/2) n w
  let W := width r held w n p
  let c := center r held w n p
  let v := (n : ℝ) / p.2
  have ht := hp.1.1
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hv : 0 < v := div_pos hn' ht
  have he : (n : ℝ) / v = p.2 := by unfold v; field_simp
  have hlen : 0 < BhattCover.length held (1/2) x := by
    rw [ha.2.2]
    exact sub_pos.mpr ((div_lt_one hn').mpr ha.2.1)
  have hh : -(n:ℝ) * log (BhattCover.length held (1/2) x) ≤ freeShapeLogLik x r v c W := by
    rw [ha.2.2]
    rw [score, ite_eq_left ht, gain, hardValue, drift, sub_zero] at hc
    exact le_of_sub_nonneg hc
  rw [← he]
  cases held
  · obtain ⟨i,hi⟩ : ∃ i, x i = ⨅ j, x j := exists_eq_ciInf_of_finite
    obtain ⟨j,hj⟩ : ∃ i, x i = ⨆ j, x j := exists_eq_ciSup_of_finite
    simp only [BhattCover.length, Bool.false_eq_true, ↓reduceIte, ← hi, ← hj] at hlen hh
    exact (min_le_left _ _).trans
      (Rate2EndpointCriterion.competitive_temperature_gap hn x i j hr hp.2.2 hv hlen hh)
  · obtain ⟨i,hi⟩ : ∃ i, |x i - 1/2| = ⨆ j, |x j - 1/2| := exists_eq_ciSup_of_finite
    simp only [BhattCover.length, ↓reduceIte, ← hi] at hlen hh
    have hm : c + halfExt (1/v) * (1-2*r) * W = 1/2 := by
      rw [show 1/v = p.2/n by unfold v; field_simp]
      exact held_mean r w hn hp.1
    exact (min_le_right _ _).trans (hbound hn x i hv hp.2.2 hm hlen hh)

theorem physical (hn : 0 < n) (ha : w ∈ anchored held n A)
    (hb : obs (1 / 2) (1 / 2) n w ∉ far r B n) (hp : p ∈ finite r held w n)
    (hc : 0 ≤ score r held w n p) :
    p.2 ≤ B ∧ ∀ b, |out r held w n p b| ≤ B := by
  let W := width r held w n p
  let c := center r held w n p
  let v := (n : ℝ) / p.2
  have ht := hp.1.1
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hv : 1 ≤ v := (one_le_div ht).mpr hp.2.1
  have hh : 0 < hard held w n := add_pos (ha.1 true).1 (ha.1 false).1
  have hlog := log_neg (sub_pos.mpr ((div_lt_one hn').mpr ha.2.1))
    (sub_lt_self 1 (div_pos hh hn'))
  rw [score, ite_eq_left ht, gain, hardValue, drift, sub_zero] at hc
  have hll := lt_of_lt_of_le (mul_pos_of_neg_of_neg (neg_neg_of_pos hn') hlog)
    (le_of_sub_nonneg hc)
  have hnorm : ‖coordinates n 0 1 c W v r‖ ≤ B :=
    le_of_not_gt fun h ↦ hb ⟨c,W,v,hp.2.2,hv,hll,h⟩
  have he : coordinates n 0 1 c W v r =
      (-out r held w n p true, out r held w n p false, p.2) := by
    simp only [coordinates, c, W, v, GedMovingGain.center, width, Rate2EndpointCriterion.join,
      Rate2EndpointCriterion.totalWidth]
    ext <;> dsimp only <;> field_simp <;> ring
  rw [he] at hnorm
  simp only [Prod.norm_def, Real.norm_eq_abs, abs_neg, abs_of_pos ht, max_le_iff] at hnorm
  refine ⟨hnorm.2.2, ?_⟩
  rintro (_ | _)
  · exact hnorm.2.1
  · exact hnorm.1

theorem offset_eq (r : ℝ) (held : Bool) (w : Path) (hn : 0 < n) (p : Point)
    (ht : 0 < p.2) (b : Bool) :
    offset held w n p b =
      fraction r b * width r held w n p *
        (n * (1 - 2 * halfExt (p.2 / n))) - out r held w n p b := by
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have he : 0 < halfExt (p.2 / n) := by
    unfold halfExt
    exact div_pos (Gamma_pos_of_pos (by positivity))
      (mul_pos two_pos (Gamma_pos_of_pos (by positivity)))
  rw [width_eq r held w hn, out, scaleError]
  field_simp
  ring


private theorem half_uniform (hB : 0 < B) :
    ∀ᶠ n : ℕ in atTop, ∀ t ∈ Ioc (0 : ℝ) B, |(n : ℝ) * (1 - 2 * halfExt (t / n))| ≤ 2 * B := by
  have h := GedWinnerContact.half_bound
  obtain ⟨N,hN⟩ := eventually_atTop.mp h
  filter_upwards [eventually_gt_atTop (0:ℕ),
    (tendsto_natCast_atTop_atTop.atTop_div_const hB).eventually (eventually_ge_atTop N)]
    with n hn hnB
  intro t ht
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have ht' := ht.1
  have he := hN (n/t) (hnB.trans (div_le_div_of_nonneg_left hn'.le ht' ht.2))
  rw [show 1 / (n/t) = t/n by field_simp] at he
  rw [show 1 - 2 * halfExt (t / n) = -2 * (halfExt (t / n) - 1/2) by ring,
    abs_mul, abs_mul, abs_neg, abs_of_pos hn', abs_of_pos (two_pos : (0:ℝ)<2)]
  refine le_trans (mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left he zero_le_two) hn'.le) ?_
  rw [show (n:ℝ) * (2 * (t/n)) = 2*t by field_simp]
  exact mul_le_mul_of_nonneg_left ht.2 zero_le_two

theorem displacement (hr : r ∈ Ioo (0 : ℝ) 1) (hB : 0 < B) :
    ∀ᶠ n : ℕ in atTop, ∀ {w p}, w ∈ anchored held n A →
      obs (1/2) (1/2) n w ∉ far r B n → p ∈ finite r held w n →
      0 ≤ score r held w n p → p.2 ≤ B ∧ ∀ b, |side p.1 b| ≤ 5 * B + A := by
  filter_upwards [half_uniform hB, eventually_gt_atTop 0,
    tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop (2 * B))] with n hh hn hnb
  intro w p ha hb hp hc
  obtain ⟨ht,ho⟩ := physical hn ha hb hp hc
  have hW : width r held w n p ≤ 2 := by
    unfold width Rate2EndpointCriterion.totalWidth
    have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
    apply le_trans (b := (1:ℝ) + 1) _ (by norm_num)
    refine add_le_add le_rfl ((div_le_one hn').mpr ?_)
    linarith only [hnb, (abs_le.mp (ho true)).2, (abs_le.mp (ho false)).2]
  refine ⟨ht, fun b ↦ ?_⟩
  have hf : fraction r b ≤ 1 := by
    cases b
    · exact sub_le_self _ hr.1.le
    · exact hr.2.le
  have hw := hp.2.2
  have hwb : fraction r b * width r held w n p ≤ 2 :=
    le_trans (mul_le_of_le_one_left hw.le hf) hW
  have hbound : |offset held w n p b| ≤ 5 * B := by
    rw [offset_eq r held w hn p hp.1.1]
    refine le_trans (abs_sub _ _) ?_
    rw [abs_mul, abs_of_pos (mul_pos (fraction_pos hr b) hw)]
    have h := mul_le_mul hwb (hh p.2 ⟨hp.1.1,ht⟩) (abs_nonneg _) zero_le_two
    linarith only [h,ho b]
  rw [show side p.1 b = offset held w n p b - start held w n b by
    unfold offset; abel]
  exact (abs_sub _ _).trans (add_le_add hbound (by
    rw [abs_of_pos (ha.1 b).1]; exact (ha.1 b).2))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {Λ : Type*} [MeasurableSpace Λ] {μ : Measure Λ} [IsProbabilityMeasure μ]
  {W : Ω → Path}

/-- Simultaneous compact containment of every competitive finite trial. -/
theorem localization (s : IIDSample μ (uniformLaw 0 1)) (hW : MeasurePreserving W P law)
    (held : Bool) (hr : r ∈ Ioo (0 : ℝ) 1) :
    ∀ η : ℝ≥0∞, 0 < η → ∃ K : Set Point, IsCompact K ∧ K ⊆ smooth held ∧
      ∀ᶠ n in atTop, P {ω | ∃ p ∈ finite r held (W ω) n,
        0 ≤ score r held (W ω) n p ∧ p ∉ K} < η := by
  intro η hη
  have he : 0 < η / 2 := ENNReal.div_pos hη.ne' (by norm_num)
  obtain ⟨B,hB,hb⟩ := tight s hW hr _ he
  obtain ⟨A,_,ha⟩ := anchored_tight hW held _ he
  obtain ⟨δ,hδ,hgap⟩ := temperature_gap hr
  let M := 5 * B + A
  let K : Set Point := ((Icc (-M) M ×ˢ Icc (-M) M) ×ˢ Icc δ B) ∩
    {p | held = true → p.1.1 = p.1.2}
  refine ⟨K, ?_, fun _ h ↦ ⟨hδ.trans_le h.1.2.1, h.2⟩, ?_⟩
  · apply ((isCompact_Icc.prod isCompact_Icc).prod isCompact_Icc).inter_right
    cases held
    · simp
    · simp only [true_implies]
      exact isClosed_eq (by fun_prop) (by fun_prop)
  filter_upwards [hb, ha, displacement (held := held) (A := A) hr hB,
    eventually_gt_atTop 0] with n hnB hnA hd hn
  have hlt := ENNReal.add_lt_add hnB hnA
  rw [← two_mul, ENNReal.mul_div_cancel (by norm_num) (by norm_num)] at hlt
  refine lt_of_le_of_lt (measure_mono ?_) ((measure_union_le _ _).trans_lt hlt)
  rintro ω ⟨p,hp,hc,hnot⟩
  by_contra h
  have hw := not_not.mp (fun hg ↦ h (Or.inr hg))
  obtain ⟨ht,hs⟩ := hd hw (fun h' ↦ h (Or.inl h')) hp hc
  exact hnot ⟨⟨⟨abs_le.mp (hs true), abs_le.mp (hs false)⟩,
    hgap held _ n A p hn hw hp hc, ht⟩,hp.1.2⟩

/-- The hypothesis needed for the joint law now follows from exact
optimization with probability tending to one. -/
theorem containment (s : IIDSample μ (uniformLaw 0 1)) (hW : MeasurePreserving W P law)
    (held : Bool) (hr : r ∈ Ioo (0 : ℝ) 1) (z : ℕ → Ω → Point)
    (hz : Tendsto (fun n ↦ P {ω | ¬ (z n ω ∈ insert 0 (finite r held (W ω) n) ∧
        IsMaxOn (score r held (W ω) n) (insert 0 (finite r held (W ω) n)) (z n ω))})
      atTop (𝓝 0)) :
    ∀ η : ℝ≥0∞, 0 < η → ∃ K : Set Point, IsCompact K ∧ K ⊆ smooth held ∧
      ∀ᶠ n in atTop, P {ω | ¬ (z n ω ∈ insert 0 K ∧
        z n ω ∈ insert 0 (finite r held (W ω) n) ∧
        IsMaxOn (score r held (W ω) n) (insert 0 (finite r held (W ω) n)) (z n ω))} < η := by
  intro η hη
  have he : 0 < η / 2 := ENNReal.div_pos hη.ne' (by norm_num)
  obtain ⟨K,hk,hs,hb⟩ := localization s hW held hr _ he
  refine ⟨K,hk,hs,?_⟩
  filter_upwards [hb,hz.eventually (gt_mem_nhds he)] with n hn hn'
  have hlt := ENNReal.add_lt_add hn hn'
  rw [← two_mul, ENNReal.mul_div_cancel (by norm_num) (by norm_num)] at hlt
  refine lt_of_le_of_lt (measure_mono ?_) ((measure_union_le _ _).trans_lt hlt)
  intro ω h
  by_contra hc
  have hg := not_not.mp (fun hg ↦ hc (Or.inr hg))
  refine h ⟨?_,hg⟩
  rcases hg.1 with h0 | hp
  · exact Or.inl h0
  have hv := hg.2 (mem_insert (0 : Point) _)
  have hpos : 0 ≤ score r held (W ω) n (z n ω) := by simpa [score] using hv
  exact Or.inr (not_not.mp fun hnot ↦ hc (Or.inl ⟨z n ω,hp,hpos,hnot⟩))

end Asymptotics.GedLocal
