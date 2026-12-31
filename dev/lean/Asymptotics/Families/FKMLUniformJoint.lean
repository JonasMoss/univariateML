module

public import Asymptotics.Families.FKMLUniformChoice
import all Asymptotics.Families.FKMLUniformNegative
import all Asymptotics.Families.FKMLUniformPositive
import all Asymptotics.Families.FKMLUniformMotion
import all Asymptotics.Families.FKMLUniformSingle
import all Asymptotics.Families.FKMLUniformSlice
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint localization and optimal likelihood for the centered uniform MLE

## Deviations
Location is held at uniform truth. Scale and both shapes are free.
Statements are pathwise along convergent input subsequences.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.Threshold
namespace Asymptotics.FKMLGlobal.Uniform
open TukeyLambdaRegular

private theorem optimize {V X Y L R d f Z E A G B : ℕ → ℝ} {l r z : ℝ}
    (hl : Tendsto L atTop (𝓝 l)) (hr : Tendsto R atTop (𝓝 r))
    (hd : Tendsto d atTop (𝓝 1)) (hf : Tendsto f atTop (𝓝 1))
    (hz : Tendsto Z atTop (𝓝 z)) (he : Tendsto E atTop (𝓝 0))
    (ha : Tendsto A atTop (𝓝 0))
    (hb : Tendsto B atTop (𝓝 (Alias.quadratic z (z / Alias.information) + (l + r) / 2)))
    (hh : ∀ᶠ j in atTop, 0 ≤ L j ∧ 0 ≤ R j ∧ X j ≤ L j ∧ Y j ≤ R j ∧
      0 ≤ E j ∧ B j ≤ G j ∧
      G j ≤ Alias.quadratic (Z j) (V j) + A j * (V j) ^ 2 +
        ((X j * d j + Y j * f j) / 2 + (|X j| + |Y j| + (V j) ^ 2) * E j)) :
    Tendsto V atTop (𝓝 (z / Alias.information)) ∧
    Tendsto X atTop (𝓝 l) ∧ Tendsto Y atTop (𝓝 r) ∧
    Tendsto G atTop (𝓝 (Alias.quadratic z (z / Alias.information) + (l + r) / 2)) := by
  let J := Alias.information
  have hi : 0 < J := Alias.info_pos
  let C := fun j ↦ J - 2 * (A j + E j)
  let t := fun j ↦ Z j / C j
  have hc : Tendsto C atTop (𝓝 J) := by
    simpa using! (((ha.add he).const_mul 2).const_sub J)
  have ht : Tendsto t atTop (𝓝 (z / J)) := hz.div hc hi.ne'
  let U := fun j ↦ t j * Z j - C j * (t j) ^ 2 / 2 +
    (L j * d j + R j * f j) / 2 + (L j + R j) * E j
  have hu : Tendsto U atTop (𝓝 (Alias.quadratic z (z / J) + (l + r) / 2)) := by
    have h := ((((ht.mul hz).sub ((hc.mul (ht.pow 2)).div_const 2)).add
      (((hl.mul hd).add (hr.mul hf)).div_const 2))).add ((hl.add hr).mul he)
    simpa only [mul_one, mul_zero, add_zero] using! h
  have hbound : ∀ᶠ j in atTop, X j ≤ L j ∧ Y j ≤ R j ∧ B j ≤ G j ∧
      J / 4 * (V j - t j) ^ 2 + ((L j - X j) + (R j - Y j)) / 4 ≤ U j - G j := by
    filter_upwards [hh, hc.eventually (lt_mem_nhds (show J / 2 < J by linarith)),
      hd.eventually (lt_mem_nhds (by norm_num : (3 : ℝ) / 4 < 1)),
      hf.eventually (lt_mem_nhds (by norm_num : (3 : ℝ) / 4 < 1)),
      he.eventually (gt_mem_nhds (by norm_num : (0 : ℝ) < 1 / 8))]
      with j h hc' hd' hf' he'
    obtain ⟨hl', hr', hx, hy, he0, hg, hg'⟩ := h
    refine ⟨hx, hy, hg, ?_⟩
    have ht' : C j * t j = Z j := mul_div_cancel₀ _ (by linarith : C j ≠ 0)
    have h1 := one_cost hl' hx hd'.le he'.le he0
    have h2 := one_cost hr' hy hf'.le he'.le he0
    have h3 := mul_le_mul_of_nonneg_right hc'.le (sq_nonneg (V j - t j))
    have h4 := congrArg (fun a ↦ a * (V j - t j)) ht'
    have h5 : C j * (V j) ^ 2 = (J - 2 * (A j + E j)) * (V j) ^ 2 := rfl
    unfold U
    unfold Alias.quadratic at hg'
    unfold J at *
    linarith
  have hupper : ∀ᶠ j in atTop, G j ≤ U j := by
    filter_upwards [hbound] with j h
    linarith [h.1, h.2.1, h.2.2.2, mul_nonneg hi.le (sq_nonneg (V j - t j))]
  have hg := tendsto_of_tendsto_of_tendsto_of_le_of_le' hb hu
    (hbound.mono fun j h ↦ h.2.2.1) hupper
  have hdiff := hu.sub hg
  rw [sub_self] at hdiff
  obtain ⟨hv, hx, hy⟩ := pinch (V := fun j ↦ (V j - t j) ^ 2) (X := X) (Y := Y)
    (show 0 < J / 4 by positivity) hl hr hdiff
    (hbound.mono fun j h ↦ ⟨sq_nonneg _, h.1, h.2.1, h.2.2.2⟩)
  have hv' : Tendsto (fun j ↦ V j - t j) atTop (𝓝 0) := by
    rw [tendsto_zero_iff_norm_tendsto_zero]
    simpa only [sqrt_sq_eq_abs, sqrt_zero, Real.norm_eq_abs] using hv.sqrt
  exact ⟨by simpa only [sub_add_cancel, zero_add] using hv'.add ht, hx, hy, hg⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {S m : ℝ} (y : IIDSample P (Strong.law (param m S)))

private theorem relative_error (hs : 0 < S) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, Tendsto N atTop atTop → ∀ s : ℕ → ℝ,
      Tendsto s atTop (𝓝 1) → (∀ᶠ j in atTop, s j ≤ 1) →
      ∃ A : ℕ → ℝ, Tendsto A atTop (𝓝 0) ∧ ∀ᶠ j in atTop,
        let v := √(N j : ℝ) * (1 - s j)
        gain y S (N j) w (diagonal m S (s j)) ≤
          Alias.quadratic (normalizedScore y (common m S) (N j) w) v + A j * v ^ 2 := by
  filter_upwards [ae_all_iff.mpr fun k : ℕ ↦
    (diagonal_expansion y hs
      (one_div_pos.mpr (show 0 < (k : ℝ) + 1 by positivity))).choose_spec.2.2]
    with w hw N hn s ht hle
  let V := fun j ↦ √(N j : ℝ) * (1 - s j)
  let D := fun j ↦ gain y S (N j) w (diagonal m S (s j)) -
    Alias.quadratic (normalizedScore y (common m S) (N j) w) (V j)
  have hb (k : ℕ) : ∀ᶠ j in atTop, |D j| ≤ 1 / ((k : ℝ) + 1) * (V j) ^ 2 := by
    let a := diagonal_expansion y hs (one_div_pos.mpr (show 0 < (k : ℝ) + 1 by positivity))
    filter_upwards [hn.eventually (hw k), hle, ht.eventually (lt_mem_nhds
      (show 1 - a.choose < 1 by linarith [a.choose_spec.1]))] with j hj h1 h2
    exact (hj _ ⟨h2.le, h1⟩).2
  refine ⟨fun j ↦ |D j| / (V j) ^ 2, Metric.tendsto_nhds.mpr ?_, ?_⟩
  · intro ε hε
    obtain ⟨k, hk⟩ := exists_nat_one_div_lt hε
    filter_upwards [hb k] with j hj
    rw [Real.dist_eq, sub_zero, abs_of_nonneg (by positivity : 0 ≤ |D j| / (V j) ^ 2)]
    by_cases h : V j = 0
    · simpa [h] using hε
    exact lt_of_le_of_lt ((div_le_iff₀ (by positivity)).mpr hj) hk
  · filter_upwards [hb 0] with j hj
    change _ ≤ _ + |D j| / (V j) ^ 2 * (V j) ^ 2
    rw [← sub_le_iff_le_add']
    change D j ≤ _
    by_cases h : V j = 0
    · simp only [h, zero_pow (by decide : 2 ≠ 0), mul_zero] at hj ⊢
      exact (le_abs_self _).trans hj
    rw [div_mul_cancel₀ _ (by positivity)]
    exact le_abs_self _

variable [IsProbabilityMeasure P]

private theorem lower_path (hs : 0 < S) (q : ℕ → Ω → Chart)
    (hf : ∀ᵐ w ∂P, ∀ᶠ n in atTop, maxFit y m (q n w) n w) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, Tendsto N atTop atTop → ∀ (e : ℝ × ℝ) (z : ℝ),
      Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 e) →
      Tendsto (fun j ↦ normalizedScore y (common m S) (N j) w) atTop (𝓝 z) →
      0 < e.1 → 0 < e.2 → 0 < z →
      ∃ B : ℕ → ℝ, Tendsto B atTop
        (𝓝 (Alias.quadratic z (z / Alias.information) + (e.1 / S + e.2 / S) / 2)) ∧
        ∀ᶠ j in atTop, B j ≤ gain y S (N j) w (q (N j) w) := by
  filter_upwards [moving_expansion y hs, motion_nonnegative y hs, hf]
    with w hw hm hfit N hn e z he hz hl hr hpos
  let v := z / Alias.information
  have hv := div_pos hpos Alias.info_pos
  have ht : Tendsto (fun j ↦ min 0 (motionError y v (N j) w)) atTop (𝓝 0) := by
    apply tendsto_order.mpr
    constructor
    · intro r h
      obtain ⟨t, h1, h2⟩ := exists_between h
      filter_upwards [hm N hn e he hl hr v hv t h2] with j hj
      exact lt_min h (h1.trans_le hj)
    · exact fun _ h ↦ Eventually.of_forall fun _ ↦ (min_le_left _ _).trans_lt h
  have h := (hw N hn e z he hz v hv).add ht
  rw [add_zero, show (e.1 + e.2) / (2 * S) = (e.1 / S + e.2 / S) / 2 by ring] at h
  refine ⟨_, h, ?_⟩
  filter_upwards [(moving_trial y hs hv hn he).1, hn.eventually hfit] with j hj hk
  have hle := (full_compare y hk.1 hk.2 hj.1 hj.2.1).2
  unfold v
  linarith [min_le_right (0 : ℝ) (motionError y (z / Alias.information) (N j) w)]

theorem positive_fit (hs : 0 < S) (q : ℕ → Ω → Chart)
    (hf : ∀ᵐ w ∂P, ∀ᶠ n in atTop, maxFit y m (q n w) n w) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, StrictMono N → ∀ (e : ℝ × ℝ) (z : ℝ),
      Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 e) →
      Tendsto (fun j ↦ normalizedScore y (common m S) (N j) w) atTop (𝓝 z) →
      0 < e.1 → 0 < e.2 → 0 < z →
      Tendsto (fun j ↦ endpoints S (N j) (q (N j) w)) atTop
        (𝓝 (z / Alias.information, e)) ∧
      Tendsto (fun j ↦ gain y S (N j) w (q (N j) w)) atTop
        (𝓝 (Alias.quadratic z (z / Alias.information) + (e.1 / S + e.2 / S) / 2)) := by
  obtain ⟨p, _, hp⟩ := exists_pair y hs
  filter_upwards [hf, Strong.consistent (mem m hs) y, regular_sample y false hs,
    regular_sample y true hs, square_limit y hs, moment_limit y hs, hp false, hp true,
    positive_interior y hs, relative_error y hs, lower_path y hs q hf] with
    w hfit hcons hL hR hW hM hfl hfr hint hdiag hlow N hN e z he hz hleft hright hpos
  have hn := hN.tendsto_atTop
  have ht : param m S ∈ centered m (fun _ ↦ true) := ⟨mem m hs, ⟨rfl, trivial⟩, trivial, trivial⟩
  let Q := fun j ↦ q (N j) w
  have hq : Tendsto Q atTop (𝓝 (param m S)) := (hcons (fun n ↦ q n w) (fun _ ↦ 0)
    tendsto_const_nhds (by
      filter_upwards [hfit] with n h
      exact ⟨h.1.1, by simpa using isMaxOn_iff.mp h.2 _ ht⟩)).comp hn
  obtain ⟨W, hW⟩ := hW
  obtain ⟨M, hM⟩ := hM
  let E := fun j ↦ lossRate y (N j) w (Q j)
  have hE : Tendsto E atTop (𝓝 0) := rate_zero y hn hs hq hW hM
  let L := fun j ↦ limitCap y (N j) w false
  let R := fun j ↦ limitCap y (N j) w true
  have hl : Tendsto L atTop (𝓝 (e.1 / S)) := he.fst_nhds.div_const S
  have hr : Tendsto R atTop (𝓝 (e.2 / S)) := he.snd_nhds.div_const S
  have hd := hL.2.1.comp hn
  have hu := hR.2.1.comp hn
  have hscale : Tendsto (fun j ↦ (Q j).1.2 / S) atTop (𝓝 1) := by
    simpa [param, div_self hs.ne'] using hq.fst_nhds.snd_nhds.div_const S
  have ha : Tendsto (fun j ↦ (Q j).2.1) atTop (𝓝 1) := hq.snd_nhds.fst_nhds
  have hb : Tendsto (fun j ↦ (Q j).2.2) atTop (𝓝 1) := hq.snd_nhds.snd_nhds
  have hc : ∀ᶠ j in atTop, Positive y (N j) w (Q j) ∧ (Q j).1.2 / S ≤ 1 := by
    filter_upwards [hn.eventually hfit, hn.eventually hfl, hn.eventually hfr,
      hn.eventually (eventually_gt_atTop 0)] with j hj h1 h2 hn'
    have h := compare_best y hs hn' hL.1 hj (p := p) (by rintro (_|_) <;> assumption)
    exact ⟨h.1, (div_le_one hs).mpr h.2.1⟩
  obtain ⟨A, hA, hg⟩ := hdiag N hn _ hscale (hc.mono fun _ h ↦ h.2)
  obtain ⟨B, hB, hb'⟩ := hlow N hn e z he hz hleft hright hpos
  have H := optimize (V := fun j ↦ localScale S (N j) (Q j))
    (X := fun j ↦ shift S (N j) (Q j) false) (Y := fun j ↦ shift S (N j) (Q j) true)
    (G := fun j ↦ gain y S (N j) w (Q j)) hl hr hd hu hz hE hA hB
  suffices H' : Tendsto (fun j ↦ localScale S (N j) (Q j)) atTop (𝓝 (z / Alias.information)) ∧
      Tendsto (fun j ↦ shift S (N j) (Q j) false) atTop (𝓝 (e.1 / S)) ∧
      Tendsto (fun j ↦ shift S (N j) (Q j) true) atTop (𝓝 (e.2 / S)) ∧
      Tendsto (fun j ↦ gain y S (N j) w (Q j)) atTop
        (𝓝 (Alias.quadratic z (z / Alias.information) + (e.1 / S + e.2 / S) / 2)) by
    obtain ⟨hv, hx, hy, ht'⟩ := H'
    exact ⟨hv.prodMk_nhds ((reach_limit (Q := Q) hs false ha hx).prodMk_nhds
      (reach_limit (Q := Q) hs true hb hy)), ht'⟩
  apply H
  filter_upwards [hn.eventually hfit, hc, hg, hb', hn.eventually (eventually_gt_atTop 0),
    hint N hN e z he hz hleft hright hpos,
    hscale.eventually (lt_mem_nhds (by norm_num : (1 : ℝ) / 2 < 1)),
    ha.eventually (lt_mem_nhds (by norm_num : (1 : ℝ) / 2 < 1)),
    hb.eventually (lt_mem_nhds (by norm_num : (1 : ℝ) / 2 < 1))]
    with j hj hc' hgj hbj hn' hi hs' ha' hb''
  have h1 : (Q j).1.2 / S ∈ Icc (1 / 2 : ℝ) 1 := ⟨hs'.le, hc'.2⟩
  have h3 : (Q j).2.1 ∈ Ico (1 / 2 : ℝ) 1 := ⟨ha'.le, hi _ hj.1 hj.2 false⟩
  have h4 : (Q j).2.2 ∈ Ico (1 / 2 : ℝ) 1 := ⟨hb''.le, hi _ hj.1 hj.2 true⟩
  obtain ⟨hl0, hl1⟩ := shift_le y hs hn' hL.1 hj.1 hc'.1 false h3
  obtain ⟨hr0, hr1⟩ := shift_le y hs hn' hL.1 hj.1 hc'.1 true h4
  have he0 : 0 ≤ E j := by unfold E lossRate remainderRate spread; positivity
  have hg' := local_upper y hn' hs hL.1 hj.1.2.1.1 hc'.1 h1 h3 h4
  exact ⟨hl0, hr0, hl1, hr1, he0, hbj, (sub_le_iff_le_add'.mp hg').trans
    (add_le_add_left hgj _)⟩

private theorem negative_gain (hs : 0 < S) (q : ℕ → Ω → Chart)
    (hf : ∀ᵐ w ∂P, ∀ᶠ n in atTop, maxFit y m (q n w) n w) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, StrictMono N → ∀ (e : ℝ × ℝ) (z : ℝ),
      Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 e) →
      Tendsto (fun j ↦ normalizedScore y (common m S) (N j) w) atTop (𝓝 z) →
      0 < e.1 → 0 < e.2 → z < 0 →
      Tendsto (fun j ↦ 2 * gain y S (N j) w (q (N j) w)) atTop (𝓝 ((e.1 + e.2) / S)) := by
  obtain ⟨p, _, hp⟩ := exists_pair y hs
  filter_upwards [hf, hp false, hp true, regular_sample y false hs, negative_boundary y hs q hf,
    best_path y hs hp] with w hw hl hr hx hb ht N hn e z he hz h1 h2 hz0
  refine (ht N hn e he).congr' ?_
  have hN := hn.tendsto_atTop
  filter_upwards [hN.eventually hw, hN.eventually hl, hN.eventually hr,
    hN.eventually (eventually_gt_atTop 0), hb N hn e z he hz h1 h2 hz0] with j hj hL hR h0 hj'
  have h := compare_best y hs h0 hx.1 hj (p := p) (by rintro (_|_) <;> assumption)
  refine h.2.2.antisymm ?_
  have hu := boundary_upper y (q := p) (by rintro (_|_) <;> assumption) hj.1 h.1
  rcases hj' with h'|h'
  · exact hu false h'
  · exact hu true h'

/-- Scale and endpoint shortfalls, shape shortfalls and contrast, twice log likelihood gain. -/
def jointReport (q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  let p := q n w
  (endpoints S n p, (√(n : ℝ) * (1 - shape false p), √(n : ℝ) * (1 - shape true p),
    (n : ℝ) * (shape false p - shape true p)), 2 * gain y S n w (safe p))

def jointTarget (S : ℝ) (z : (ℝ × ℝ) × ℝ) :=
  let v := max z.2 0 / Alias.information
  ((v, z.1), (v, v, (z.1.1 - z.1.2) / S), (z.1.1 + z.1.2) / S + (max z.2 0) ^ 2 / Alias.information)

theorem joint_path (hs : 0 < S) (q : ℕ → Ω → Chart)
    (hf : ∀ᵐ w ∂P, ∀ᶠ n in atTop, maxFit y m (q n w) n w) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, StrictMono N → ∀ z,
      Tendsto (fun j ↦ inputs y (N j) w) atTop (𝓝 z) →
      0 < z.1.1 → 0 < z.1.2 → z.2 ≠ 0 →
      Tendsto (fun j ↦ jointReport y q (N j) w) atTop (𝓝 (jointTarget S z)) := by
  filter_upwards [positive_fit y hs q hf, negative_endpoints y hs q hf,
    negative_gain y hs q hf, hf] with w hp hn' hg hw N hn z ht hl hr hz
  let Q := fun j ↦ q (N j) w
  have h : Tendsto (fun j ↦ endpoints S (N j) (Q j)) atTop (𝓝 (jointTarget S z).1) ∧
      Tendsto (fun j ↦ 2 * gain y S (N j) w (Q j)) atTop (𝓝 (jointTarget S z).2.2) := by
    have he := ht.fst_nhds
    have hZ := ht.snd_nhds
    rcases hz.lt_or_gt with h|h
    · simp only [jointTarget, max_eq_right h.le, zero_div, sq, zero_mul, add_zero]
      exact ⟨hn' N hn z.1 z.2 he hZ h, hg N hn z.1 z.2 he hZ hl hr h⟩
    obtain ⟨hv, hg'⟩ := hp N hn z.1 z.2 he hZ hl hr h
    simp only [jointTarget, max_eq_left h.le]
    refine ⟨hv, ?_⟩
    have hi := Alias.info_pos
    convert hg'.const_mul 2 using 2
    unfold Alias.quadratic
    field_simp
    ring
  have hf' := hn.tendsto_atTop.eventually hw
  obtain ⟨ha, hb⟩ := shape_rates (q := Q) (e := z.1) hs hn.tendsto_atTop
    (hf'.mono fun _ hj ↦ hj.1.1.1) h.1.fst_nhds (by
      rintro (_|_)
      · exact h.1.snd_nhds.fst_nhds
      · exact h.1.snd_nhds.snd_nhds)
  refine (h.1.prodMk_nhds (((ha false).prodMk_nhds ((ha true).prodMk_nhds hb)).prodMk_nhds
    h.2)).congr' ?_
  filter_upwards [hf'] with j hj
  simp only [jointReport, safe, ite_eq_left hj.1.1, Q]

end Asymptotics.FKMLGlobal.Uniform
