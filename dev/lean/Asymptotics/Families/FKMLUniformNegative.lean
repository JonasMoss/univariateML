module

public import Asymptotics.Families.FKMLUniformUpper
import all Asymptotics.Families.FKMLUniformPositive
import all Asymptotics.Families.FKMLUniformMotion
import all Asymptotics.Families.FKMLUniformSingle
import all Asymptotics.Families.FKMLUniformSlice
import all Asymptotics.Families.FKMLUniform
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Negative score localization for the centered uniform FKML fit

## Deviations
Uniform truth and held center. The conclusion covers all eventual global
maximizers but does not assert exact selection.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.Threshold
namespace Asymptotics.FKMLGlobal.Uniform
open TukeyLambdaRegular

private theorem one_cost {X L d E : ℝ} (hL : 0 ≤ L) (hx : X ≤ L) (hd : 3 / 4 ≤ d)
    (he : E ≤ 1 / 8) (he0 : 0 ≤ E) :
    X * d / 2 + |X| *E + (L - X) / 4 ≤ L * d / 2 + L * E := by
  have h : |X| ≤ L + (L - X) := abs_le.mpr ⟨by linarith, by linarith⟩
  linarith [mul_le_mul_of_nonneg_right h he0,
    mul_le_mul_of_nonneg_left he (sub_nonneg.mpr hx),
    mul_le_mul_of_nonneg_left hd (sub_nonneg.mpr hx)]

private theorem squeeze_cost {X Y L R d f E v B G H z k : ℝ}
    (hL : 0 ≤ L) (hR : 0 ≤ R) (hx : X ≤ L) (hy : Y ≤ R)
    (hd : 3 / 4 ≤ d) (hf : 3 / 4 ≤ f) (he : E ≤ 1 / 8) (he0 : 0 ≤ E)
    (hi : E ≤ Alias.information / 4) (hz : z ≤ -k) (hv : 0 ≤ v)
    (hb : B ≤ 2 * G)
    (hg : G - H ≤ (X * d + Y * f) / 2 + (|X| + |Y| + v ^ 2) * E)
    (hh : H ≤ Alias.quadratic z v + Alias.information / 4 * v ^ 2) :
    k * v + ((L - X) + (R - Y)) / 4 ≤ (L * d + R * f - B) / 2 + (L + R) * E := by
  unfold Alias.quadratic at hh
  linarith [one_cost hL hx hd he he0, one_cost hR hy hf he he0,
    mul_le_mul_of_nonneg_left hz hv, mul_le_mul_of_nonneg_left hi (sq_nonneg v)]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {S m : ℝ} (y : IIDSample P (Strong.law (param m S))) {w : Ω} {n : ℕ}

def maxFit (m : ℝ) (q : Chart) (n : ℕ) (w : Ω) :=
  q ∈ centered m (fun _ ↦ true) ∧
  IsMaxOn (extendedTotal y logE n w) (centered m (fun _ ↦ true)) q

private theorem compare_best (hs : 0 < S) (hn : 0 < n)
    (hx : ∀ i, y.obs i w ∈ Ioo (m - S) (m + S))
    {q : Chart} (hq : maxFit y m q n w) {p : Bool → ℕ → Ω → Chart}
    (hf : ∀ b, p b n w ∈ single b m ∧
      IsMaxOn (extendedTotal y logE n w) (single b m) (p b n w)) :
    Positive y n w q ∧ q.1.2 ≤ S ∧ (profile y p n w).2.2 ≤ 2 * gain y S n w q := by
  have ht : param m S ∈ centered m (fun _ ↦ true) := ⟨mem m hs, ⟨rfl, trivial⟩, trivial, trivial⟩
  have hp : Positive y n w (param m S) := fun i ↦
    (pos hs).mpr ⟨(hx i).1.le, (hx i).2.le⟩
  have h := full_compare y hq.1 hq.2 ht hp
  refine ⟨h.1, ?_, ?_⟩
  · have hq0 := hq.1.1.1
    change 0 < q.1.2 at hq0
    have ht0 : 0 < prodL y n w (param m S) := Finset.prod_pos fun i _ ↦ hp i
    have hg := h.2
    unfold gain at hg
    have hl : log (prodL y n w (param m S)) ≤ log (prodL y n w q) := by unfold prodL; linarith
    rw [prod_eq y hs ht0] at hl
    have hu := hl.trans (log_le_log (Finset.prod_pos fun i _ ↦ h.1 i)
      (peak_product y hq.1.1))
    rw [log_pow, log_pow, log_inv, log_inv] at hu
    have hh := le_of_mul_le_mul_left hu (by positivity)
    have := (log_le_log_iff (by positivity : 0 < 2 * q.1.2) (by positivity : 0 < 2 * S)).mp
      (neg_le_neg_iff.mp hh)
    linarith
  · have hle (b) : 2 * gain y S n w (safe (p b n w)) ≤ 2 * gain y S n w q := by
      obtain ⟨hk, hm⟩ := hf b
      have ht' : param m S ∈ single b m := by
        refine ⟨mem m hs, ⟨rfl, trivial⟩, ?_⟩
        cases b <;> simp [mask, allowed, param]
      have hpos := (compare_gain y (S :=S) hk hm ht' hp).1
      have hi : p b n w ∈ centered m (fun _ ↦ true) := ⟨hk.1, hk.2.1, trivial, trivial⟩
      rw [safe, ite_eq_left hk.1]
      exact mul_le_mul_of_nonneg_left (full_compare y hq.1 hq.2 hi hpos).2 (by norm_num)
    exact max_le (hle false) (hle true)

def shift (S : ℝ) (n : ℕ) (q : Chart) (b : Bool) :=
  (n : ℝ) * (shape b q - q.1.2 / S)

def limitCap (n : ℕ) (w : Ω) (b : Bool) := pick b (spacing y n w) / S

private theorem shift_le (hs : 0 < S) (hn : 0 < n)
    (hx : ∀ i, y.obs i w ∈ Ioo (m - S) (m + S)) {q : Chart}
    (hq : q ∈ centered m (fun _ ↦ true)) (hp : Positive y n w q)
    (b : Bool) (ha : shape b q ∈ Ico (1 / 2 : ℝ) 1) :
    0 ≤ limitCap y n w b ∧ shift S n q b ≤ limitCap y n w b := by
  obtain ⟨i, hi⟩ := (radius_spec y b m hn w).2
  have h := (density_pos_iff hq.1).mp (hp i)
  have hm : q.1.1 = m := hq.2.1.1
  have h1 : radius y m b n w ≤ q.1.2 / shape b q ∧ radius y m b n w ≤ S := by
    have := hx i
    cases b <;> simp [shape, orient, side, hm, mem_Ioo] at ha hi h this ⊢ <;> grind
  have h2 := (le_div_iff₀ (by linarith [ha.1] : 0 < shape b q)).mp h1.1
  rw [limitCap, picked, shift]
  refine ⟨div_nonneg (mul_nonneg (Nat.cast_nonneg _) (sub_nonneg.mpr h1.2)) hs.le, ?_⟩
  rw [mul_div_assoc]
  apply mul_le_mul_of_nonneg_left _ (Nat.cast_nonneg _)
  rw [sub_le_iff_le_add, ← add_div, le_div_iff₀ hs]
  nlinarith [ha.2]

def lossRate (n : ℕ) (w : Ω) (q : Chart) :=
  let s := q.1.2 / S
  remainderRate s (spread s q.2.1 q.2.2)
    (empiricalMean y (squareDepth m S) n w) (empiricalMean y (moment m S) n w)

def localScale (S : ℝ) (n : ℕ) (q : Chart) := √(n : ℝ) * (1 - q.1.2 / S)

private theorem local_upper (hn : 0 < n) (hs : 0 < S)
    (hx : ∀ i, y.obs i w ∈ Ioo (m - S) (m + S)) {q : Chart}
    (hm : q.1.1 = m) (hp : Positive y n w q)
    (hc : q.1.2 / S ∈ Icc (1 / 2 : ℝ) 1)
    (ha : q.2.1 ∈ Ico (1 / 2 : ℝ) 1) (hb : q.2.2 ∈ Ico (1 / 2 : ℝ) 1) :
    gain y S n w q - gain y S n w (diagonal m S (q.1.2 / S)) ≤
      (shift S n q false * empiricalMean y (depth false m S) n w +
       shift S n q true * empiricalMean y (depth true m S) n w) / 2 +
       (|shift S n q false| + |shift S n q true| + localScale S n q ^ 2) * lossRate y n w q := by
  have he : ((m, S * (q.1.2 / S)), q.2.1, q.2.2) = q := by
    rw [mul_div_cancel₀ _ hs.ne', ← hm]
  have ht := sample_upper y hn hs hc ha hb hx (by rw [he]; exact hp)
  rw [he] at ht
  refine ht.trans ?_
  have hd : 0 ≤ spread (q.1.2 / S) q.2.1 q.2.2 := by unfold spread; positivity
  refine le_trans (mul_le_mul_of_nonneg_left (add_le_add le_rfl (allowance_bound hc.2 hd _ _))
    (Nat.cast_nonneg n)) ?_
  simp only [shift, shape, Bool.false_eq_true, ite_false, ite_true, lossRate, localScale, mul_pow,
    sq_sqrt (Nat.cast_nonneg n), abs_mul,
    abs_of_nonneg (show (0 : ℝ) ≤ n from Nat.cast_nonneg n), spread]
  exact le_of_eq (by ring)

private theorem rate_zero {N : ℕ → ℕ} (hn : Tendsto N atTop atTop)
    {q : ℕ → Chart} (hs : 0 < S) (hq : Tendsto q atTop (𝓝 (param m S)))
    {W M : ℝ} (hW : Tendsto (fun n ↦ empiricalMean y (squareDepth m S) n w) atTop (𝓝 W))
    (hM : Tendsto (fun n ↦ empiricalMean y (moment m S) n w) atTop (𝓝 M)) :
    Tendsto (fun j ↦ lossRate y (N j) w (q j)) atTop (𝓝 0) := by
  have hc : Tendsto (fun j ↦ (q j).1.2 / S) atTop (𝓝 1) := by
    simpa [param, div_self hs.ne'] using hq.fst_nhds.snd_nhds.div_const S
  have ha : Tendsto (fun j ↦ (q j).2.1) atTop (𝓝 1) := hq.snd_nhds.fst_nhds
  have hb : Tendsto (fun j ↦ (q j).2.2) atTop (𝓝 1) := hq.snd_nhds.snd_nhds
  have hd := (ha.sub hc).abs.add (hb.sub hc).abs
  simp only [sub_self, abs_zero, add_zero] at hd
  exact remainder_zero hc hd (hW.comp hn) (hM.comp hn)

private theorem pinch {V X Y L R T : ℕ → ℝ} {k l r : ℝ}
    (hk : 0 < k) (hl : Tendsto L atTop (𝓝 l)) (hr : Tendsto R atTop (𝓝 r))
    (ht : Tendsto T atTop (𝓝 0))
    (hh : ∀ᶠ j in atTop, 0 ≤ V j ∧ X j ≤ L j ∧ Y j ≤ R j ∧
      k * V j + ((L j - X j) + (R j - Y j)) / 4 ≤ T j) :
    Tendsto V atTop (𝓝 0) ∧ Tendsto X atTop (𝓝 l) ∧ Tendsto Y atTop (𝓝 r) := by
  have ht' := ht.div_const k
  rw [zero_div] at ht'
  have hl' := hl.sub (ht.const_mul 4)
  have hr' := hr.sub (ht.const_mul 4)
  rw [mul_zero, sub_zero] at hl' hr'
  refine ⟨tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht'
    (hh.mono fun j hj ↦ hj.1) ?_,
    tendsto_of_tendsto_of_tendsto_of_le_of_le' hl' hl ?_ (hh.mono fun j hj ↦ hj.2.1),
    tendsto_of_tendsto_of_tendsto_of_le_of_le' hr' hr ?_ (hh.mono fun j hj ↦ hj.2.2.1)⟩
  · filter_upwards [hh] with j hj
    rw [le_div_iff₀ hk]
    linarith [hj.2.1, hj.2.2.1, hj.2.2.2]
  all_goals
    filter_upwards [hh] with j hj
    linarith [hj.2.1, hj.2.2.1, hj.2.2.2, mul_nonneg hk.le hj.1]

variable [IsProbabilityMeasure P]

theorem negative_localization (hs : 0 < S) (q : ℕ → Ω → Chart)
    (hf : ∀ᵐ w ∂P, ∀ᶠ n in atTop, maxFit y m (q n w) n w) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, StrictMono N → ∀ (e : ℝ × ℝ) (z : ℝ),
      Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 e) →
      Tendsto (fun j ↦ normalizedScore y (common m S) (N j) w) atTop (𝓝 z) →
      z < 0 → (∀ᶠ j in atTop, ∀ b, shape b (q (N j) w) < 1) →
      Tendsto (fun j ↦ localScale S (N j) (q (N j) w)) atTop (𝓝 0) ∧
      Tendsto (fun j ↦ shift S (N j) (q (N j) w) false) atTop (𝓝 (e.1 / S)) ∧
      Tendsto (fun j ↦ shift S (N j) (q (N j) w) true) atTop (𝓝 (e.2 / S)) := by
  obtain ⟨p, _, hp⟩ := exists_pair y hs
  have hi := div_pos Alias.info_pos (show (0 : ℝ) < 4 by norm_num)
  obtain ⟨δ, hδ, hhalf, hex⟩ := diagonal_expansion y hs hi
  filter_upwards [hf, Strong.consistent (mem m hs) y, regular_sample y false hs,
    regular_sample y true hs, square_limit y hs, moment_limit y hs, hp false, hp true,
    best_path y hs hp, hex] with
    w hfit hcons hL hR hW hM hfl hfr hbest hdiag N hN e z he hz hz0 hint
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
  have hT := ((((hl.mul hd).add (hr.mul hu)).sub (hbest N hN e he)).div_const 2).add
    ((hl.add hr).mul hE)
  rw [show (e.1 / S * 1 + e.2 / S * 1 - (e.1 + e.2) / S) / 2 + (e.1 / S + e.2 / S) * 0 = 0 by
    ring] at hT
  let k := -z / 2
  have hk : 0 < k := by unfold k; linarith
  have hscale : Tendsto (fun j ↦ (Q j).1.2 / S) atTop (𝓝 1) := by
    simpa [param, div_self hs.ne'] using hq.fst_nhds.snd_nhds.div_const S
  have ha : Tendsto (fun j ↦ (Q j).2.1) atTop (𝓝 1) := hq.snd_nhds.fst_nhds
  have hb : Tendsto (fun j ↦ (Q j).2.2) atTop (𝓝 1) := hq.snd_nhds.snd_nhds
  refine pinch hk hl hr hT ?_
  filter_upwards [hn.eventually hfit, hn.eventually hfl, hn.eventually hfr,
    hn.eventually hdiag, hn.eventually (eventually_gt_atTop 0), hint,
    hscale.eventually (lt_mem_nhds (show 1-δ < 1 by linarith)),
    ha.eventually (lt_mem_nhds (by norm_num : (1 : ℝ) / 2 < 1)),
    hb.eventually (lt_mem_nhds (by norm_num : (1 : ℝ) / 2 < 1)),
    hz.eventually (gt_mem_nhds (show z < -k by unfold k; linarith)),
    hd.eventually (lt_mem_nhds (by norm_num : (3 : ℝ) / 4 < 1)),
    hu.eventually (lt_mem_nhds (by norm_num : (3 : ℝ) / 4 < 1)),
    hE.eventually (gt_mem_nhds (by norm_num : (0 : ℝ) < 1 / 8)),
    hE.eventually (gt_mem_nhds hi)]
    with j hqj hlj hrj hgj hn' hj hs' ha' hb' hz' hd' hu' he' hi'
  obtain ⟨hpos, hcap, hcomp⟩ := compare_best y hs hn' hL.1 hqj (p :=p)
    (by rintro (_|_) <;> assumption)
  have h1 : (Q j).1.2 / S ≤ 1 := (div_le_one hs).mpr hcap
  have h2 : 1 / 2 ≤ (Q j).1.2 / S := by linarith
  have h3 : (Q j).2.1 ∈ Ico (1 / 2 : ℝ) 1 := ⟨ha'.le, hj false⟩
  have h4 : (Q j).2.2 ∈ Ico (1 / 2 : ℝ) 1 := ⟨hb'.le, hj true⟩
  obtain ⟨hl0, hl1⟩ := shift_le y hs hn' hL.1 hqj.1 hpos false h3
  obtain ⟨hr0, hr1⟩ := shift_le y hs hn' hL.1 hqj.1 hpos true h4
  have hv : 0 ≤ localScale S (N j) (Q j) := mul_nonneg (sqrt_nonneg _) (sub_nonneg.mpr h1)
  have he0 : 0 ≤ E j := by unfold E lossRate remainderRate spread; positivity
  have hg := local_upper y hn' hs hL.1 hqj.1.2.1.1 hpos ⟨h2, h1⟩ h3 h4
  have hh := (abs_le.mp (hgj _ ⟨hs'.le, h1⟩).2).2
  refine ⟨hv, hl1, hr1, ?_⟩
  exact squeeze_cost hl0 hr0 hl1 hr1 hd'.le hu'.le he'.le he0 hi'.le hz'.le hv
    hcomp hg (sub_le_iff_le_add'.mp hh)


def endpoints (S : ℝ) (n : ℕ) (q : Chart) :=
  (localScale S n q, (n : ℝ) * (S - reach false q), (n : ℝ) * (S - reach true q))

private theorem face_path (hs : 0 < S) (q : ℕ → Ω → Chart)
    (hf : ∀ᵐ w ∂P, ∀ᶠ n in atTop, maxFit y m (q n w) n w) (b : Bool) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, StrictMono N → ∀ (e : ℝ × ℝ),
      Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 e) →
      (∀ᶠ j in atTop, shape (!b) (q (N j) w) = 1) →
      Tendsto (fun j ↦ endpoints S (N j) (q (N j) w)) atTop (𝓝 (0, e)) := by
  classical
  obtain ⟨p, _, hp⟩ := exists_pair y hs
  let r := fun n w ↦ if shape (!b) (q n w) = 1 then q n w else p b n w
  have hr : ∀ᵐ w ∂P, ∀ᶠ n in atTop, r n w ∈ single b m ∧
      IsMaxOn (extendedTotal y logE n w) (single b m) (r n w) := by
    filter_upwards [hf, hp b] with w hw h
    filter_upwards [hw, h] with n hn hk
    unfold r
    split
    · rename_i he
      refine ⟨⟨hn.1.1, hn.1.2.1, ?_⟩, isMaxOn_iff.mpr fun t ht ↦ isMaxOn_iff.mp hn.2 t
        ⟨ht.1, ht.2.1, trivial, trivial⟩⟩
      cases b <;> simpa [shape, mask, allowed] using he
    exact hk
  filter_upwards [path y b hs r hr, best_path y hs hp, hf, hp false, hp true, regular_sample y b hs]
    with w hw hbest hfit hl hR hx N hN e he hface
  have hn := hN.tendsto_atTop
  have h : Tendsto (fun j ↦ report y b q (N j) w) atTop (𝓝 (singleLimit b S e)) := by
    refine (hw N hN e he).congr' ?_
    filter_upwards [hface] with j hj
    simp [report, r, hj]
  have hle := le_of_tendsto_of_tendsto (hbest N hN e he) h.snd_nhds.snd_nhds.snd_nhds
    (by
      filter_upwards [hn.eventually hfit, hn.eventually hl, hn.eventually hR,
        hn.eventually (eventually_gt_atTop 0)] with j hj hL hR' hn'
      have ht := (compare_best y hs hn' hx.1 hj (p :=p) (by rintro (_|_) <;> assumption)).2.2
      simpa only [report, safe, ite_eq_left hj.1.1] using ht)
  change (e.1 + e.2) / S ≤ (min (pick b e) (pick (!b) e) + pick (!b) e) / S at hle
  have hmin : min (pick b e) (pick (!b) e) = pick b e := by
    have h' := (div_le_div_iff_of_pos_right hs).mp hle
    cases b <;> simp [pick] at h' ⊢ <;> grind
  have h1 : Tendsto (fun j ↦ (N j : ℝ) * (S - (q (N j) w).1.2)) atTop (𝓝 (pick (!b) e)) :=
    h.fst_nhds
  have h2 : Tendsto (fun j ↦ (N j : ℝ) * (S - reach b (q (N j) w))) atTop (𝓝 (pick b e)) := by
    simpa only [singleLimit, hmin, report] using h.snd_nhds.fst_nhds
  have h3 : Tendsto (fun j ↦ (N j : ℝ) * (S - reach (!b) (q (N j) w))) atTop (𝓝 (pick (!b) e)) := by
    refine h1.congr' ?_
    filter_upwards [hface] with j hj
    rw [reach, hj, div_one]
  have hN' : Tendsto (fun j ↦ (N j : ℝ)) atTop atTop := tendsto_natCast_atTop_atTop.comp hn
  have h4 : Tendsto (fun j ↦ localScale S (N j) (q (N j) w)) atTop (𝓝 0) := by
    have ht := (h1.div_const S).div_atTop (tendsto_sqrt_atTop.comp hN')
    refine ht.congr' ?_
    filter_upwards [hN'.eventually (eventually_gt_atTop 0)] with j hj
    simp only [Function.comp_apply, localScale]
    field_simp
    rw [sq_sqrt hj.le]
    ring
  cases b
  · exact h4.prodMk_nhds (h2.prodMk_nhds h3)
  · exact h4.prodMk_nhds (h3.prodMk_nhds h2)

omit [IsProbabilityMeasure P] in
private theorem reach_limit {N : ℕ → ℕ} {Q : ℕ → Chart} {e : ℝ}
    (hs : 0 < S) (b : Bool) (ha : Tendsto (fun j ↦ shape b (Q j)) atTop (𝓝 1))
    (hx : Tendsto (fun j ↦ shift S (N j) (Q j) b) atTop (𝓝 (e / S))) :
    Tendsto (fun j ↦ (N j : ℝ) * (S - reach b (Q j))) atTop (𝓝 e) := by
  have ht := (hx.mul_const S).div ha one_ne_zero
  rw [div_one, div_mul_cancel₀ _ hs.ne'] at ht
  refine ht.congr' ?_
  filter_upwards [ha.eventually (lt_mem_nhds zero_lt_one)] with j hj
  simp only [Pi.div_apply, shift, reach]
  field_simp

/-- The negative-score localization applies even to sequences switching
between the two upper faces and the interior. -/
theorem negative_endpoints (hs : 0 < S) (q : ℕ → Ω → Chart)
    (hf : ∀ᵐ w ∂P, ∀ᶠ n in atTop, maxFit y m (q n w) n w) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, StrictMono N → ∀ (e : ℝ × ℝ) (z : ℝ),
      Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 e) →
      Tendsto (fun j ↦ normalizedScore y (common m S) (N j) w) atTop (𝓝 z) →
      z < 0 → Tendsto (fun j ↦ endpoints S (N j) (q (N j) w)) atTop (𝓝 (0, e)) := by
  filter_upwards [negative_localization y hs q hf, face_path y hs q hf false,
    face_path y hs q hf true, hf, Strong.consistent (mem m hs) y]
    with w hi hl hr hfit hcons N hN e z he hz hz0
  have ht : param m S ∈ centered m (fun _ ↦ true) := ⟨mem m hs, ⟨rfl, trivial⟩, trivial, trivial⟩
  have hq := hcons (fun n ↦ q n w) (fun _ ↦ 0) tendsto_const_nhds (by
    filter_upwards [hfit] with n h
    exact ⟨h.1.1, by simpa using isMaxOn_iff.mp h.2 _ ht⟩)
  apply tendsto_of_subseq_tendsto
  intro φ hφ
  obtain ⟨ψ, _, hψ⟩ := strictMono_subseq_of_tendsto_atTop hφ
  let J := φ ∘ ψ
  have hJ : StrictMono J := hψ
  let Q := fun j ↦ q (N (J j)) w
  by_cases hR : ∀ᶠ j in atTop, shape true (Q j) ≠ 1
  · by_cases hL : ∀ᶠ j in atTop, shape false (Q j) ≠ 1
    · have hnj := hN.comp hJ
      have hint : ∀ᶠ j in atTop, ∀ b, shape b (Q j) < 1 := by
        filter_upwards [hR, hL, hnj.tendsto_atTop.eventually hfit] with j h1 h2 h b
        cases b
        · exact h.1.1.2.1.2.lt_of_ne h2
        · exact h.1.1.2.2.2.lt_of_ne h1
      obtain ⟨hv, hx, hy⟩ := hi _ hnj e z (he.comp hJ.tendsto_atTop)
        (hz.comp hJ.tendsto_atTop) hz0 hint
      have hc : Tendsto Q atTop (𝓝 (param m S)) := hq.comp hnj.tendsto_atTop
      exact ⟨ψ, hv.prodMk_nhds ((reach_limit (Q :=Q) hs false hc.snd_nhds.fst_nhds hx).prodMk_nhds
        (reach_limit (Q :=Q) hs true hc.snd_nhds.snd_nhds hy))⟩
    obtain ⟨u, hu, hu'⟩ := extraction_of_frequently_atTop (not_eventually.mp hL)
    exact ⟨ψ ∘ u, hr _ (hN.comp (hJ.comp hu)) e (he.comp (hJ.comp hu).tendsto_atTop)
      (Eventually.of_forall fun j ↦ not_not.mp (hu' j))⟩
  obtain ⟨u, hu, hu'⟩ := extraction_of_frequently_atTop (not_eventually.mp hR)
  exact ⟨ψ ∘ u, hl _ (hN.comp (hJ.comp hu)) e (he.comp (hJ.comp hu).tendsto_atTop)
    (Eventually.of_forall fun j ↦ not_not.mp (hu' j))⟩

theorem negative_shapes (hs : 0 < S) (q : ℕ → Ω → Chart)
    (hf : ∀ᵐ w ∂P, ∀ᶠ n in atTop, maxFit y m (q n w) n w) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, StrictMono N → ∀ (e : ℝ × ℝ) (z : ℝ),
      Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 e) →
      Tendsto (fun j ↦ normalizedScore y (common m S) (N j) w) atTop (𝓝 z) →
      z < 0 →
      (∀ b, Tendsto (fun j ↦ √(N j : ℝ) * (1 - shape b (q (N j) w))) atTop (𝓝 0)) ∧
      Tendsto (fun j ↦ (N j : ℝ) * ((q (N j) w).2.1 - (q (N j) w).2.2))
        atTop (𝓝 ((e.1 - e.2) / S)) := by
  filter_upwards [negative_endpoints y hs q hf, hf] with w hw hfit N hn e z he hz hneg
  have h := hw N hn e z he hz hneg
  exact shape_rates (q :=fun j ↦ q (N j) w) (e :=e) hs hn.tendsto_atTop
    ((hn.tendsto_atTop.eventually hfit).mono fun _ hj ↦ hj.1.1.1) h.fst_nhds
    (by
      rintro (_|_)
      · exact h.snd_nhds.fst_nhds
      · exact h.snd_nhds.snd_nhds)

end Asymptotics.FKMLGlobal.Uniform
