module

public import UnivariateML.Generic.CT1FixedLog
public import Mathlib.Tactic.Inclusion.Extension.IntervalDyadicReal.Exp
public import Mathlib.Data.Rat.BigOperators
import Mathlib.Tactic

/-! A rational logarithm enclosure for dyadic interval comparisons. -/

@[expose] public section

namespace UnivariateML.CX1Intervals

open Set
open Inclusion
open Inclusion.IntervalDyadicReal

def logTwo : ℚ × ℚ := (69314718055/100000000000, 69314718057/100000000000)

private theorem logTwo_sound :
    Real.log 2 ∈ Icc (logTwo.1 : ℝ) (logTwo.2 : ℝ) := by
  have h := W1Bounds.log_mem_Icc (by norm_num : (1 : ℝ) ≤ 2) 12
  norm_num [Finset.sum_range_succ] at h
  unfold logTwo
  push_cast
  exact ⟨by linarith [h.1], by linarith [h.2]⟩

def logRat (q : ℚ) : ℕ → Option (ℚ × ℚ)
  | 0 => none
  | n+1 =>
    let c := logTwo
    if q < 1 then (logRat (2*q) n).map (fun p ↦ (p.1-c.2, p.2-c.1))
    else if 2 < q then (logRat (q/2) n).map (fun p ↦ (p.1+c.1, p.2+c.2))
    else some (CT1FixedLog.bounds q)

private theorem logRat_sound {q : ℚ} {fuel : ℕ} {p : ℚ × ℚ}
    (hq : 0 < q) (h : logRat q fuel = some p) :
    Real.log (q : ℝ) ∈ Icc (p.1 : ℝ) (p.2 : ℝ) := by
  induction fuel generalizing q p with
  | zero => simp [logRat] at h
  | succ n ih =>
    have hc := logTwo_sound
    have hqp : (0 : ℝ) < (q : ℝ) := by exact_mod_cast hq
    rw [logRat] at h
    split_ifs at h with h₁ h₂
    · rcases he : logRat (2*q) n with _ | a
      · simp [he] at h
      · simp only [he, Option.map_some, Option.some.injEq] at h
        subst p
        have ha := ih (mul_pos (by norm_num) hq) he
        simp only [Rat.cast_mul, Rat.cast_ofNat, Real.log_mul (by norm_num : (2 : ℝ) ≠ 0)
          hqp.ne'] at ha hc ⊢
        push_cast
        exact ⟨by linarith [hc.2, ha.1], by linarith [hc.1, ha.2]⟩
    · rcases he : logRat (q/2) n with _ | a
      · simp [he] at h
      · simp only [he, Option.map_some, Option.some.injEq] at h
        subst p
        have ha := ih (div_pos hq (by norm_num)) he
        simp only [Rat.cast_div, Rat.cast_ofNat, Real.log_div hqp.ne'
          (by norm_num : (2 : ℝ) ≠ 0)] at ha hc ⊢
        push_cast
        exact ⟨by linarith [hc.1, ha.1], by linarith [hc.2, ha.2]⟩
    · cases h
      exact CT1FixedLog.bounds_ok (le_of_not_gt h₁) (le_of_not_gt h₂)

def logPoint (x : Dyadic) (prec : ℕ) : Interval Dyadic :=
  match logRat x.toRat 24 with
  | none => ⟨⊥, ⊤⟩
  | some p => ⟨(rat p.1 prec).lb, (rat p.2 prec).ub⟩

private theorem logPoint_sound {x : Dyadic} (hx : 0 < x.toReal) (prec : ℕ) :
    Real.log x.toReal ∈ logPoint x prec := by
  have hq : 0 < x.toRat := by
    change (0 : ℝ) < (x.toRat : ℝ) at hx
    exact_mod_cast hx
  unfold logPoint
  split
  · exact ⟨bot_le, le_top⟩
  · rename_i p hp
    have hB := logRat_sound hq hp
    have hlo := ratCast_mem p.1 prec
    have hhi := ratCast_mem p.2 prec
    rw [mem_iff_mem_map, Interval.mem_map_iff] at hlo hhi ⊢
    exact ⟨fun d hd ↦ (hlo.1 d hd).trans hB.1, fun d hd ↦ hB.2.trans (hhi.2 d hd)⟩

/-- Enclose the logarithm of a positive member of a dyadic interval.
Finite positive endpoints use the fixed-denominator atanh series after scaling by powers of two. -/
def log (I : Interval Dyadic) (prec : ℕ := 40) : Interval Dyadic :=
  ⟨match I.lb with
    | some l => if 0 < l then (logPoint l prec).lb else ⊥
    | ⊥ => ⊥,
   match I.ub with
    | some u => if 0 < u then (logPoint u prec).ub else ⊤
    | ⊤ => ⊤⟩

theorem log_mem {x : ℝ} {I : Interval Dyadic} (hx : x ∈ I) (hp : 0 < x) (prec : ℕ) :
    Real.log x ∈ log I prec := by
  rw [mem_iff_mem_map, Interval.mem_map_iff] at hx ⊢
  rcases I with ⟨lo,hi⟩
  constructor
  · intro l hl
    rcases lo with _ | d
    · simp [log] at hl
    ·
      by_cases hd : 0 < d
      · have hd' : 0 < d.toReal := by
          simpa [Dyadic.toReal] using (Dyadic.toReal_lt_toReal.mpr hd)
        have hmem := logPoint_sound hd' prec
        rw [mem_iff_mem_map, Interval.mem_map_iff] at hmem
        have hl' : (logPoint d prec).lb = l := by simpa [log, hd] using hl
        exact (hmem.1 l hl').trans (Real.log_le_log hd' (hx.1 d rfl))
      · simp [log, hd] at hl
  · intro u hu
    rcases hi with _ | d
    · simp [log] at hu
    ·
      have hd' : 0 < d.toReal := hp.trans_le (hx.2 d rfl)
      have hd : 0 < d := Dyadic.toReal_lt_toReal.mp (by simpa [Dyadic.toReal] using hd')
      have hmem := logPoint_sound hd' prec
      rw [mem_iff_mem_map, Interval.mem_map_iff] at hmem
      have hu' : (logPoint d prec).ub = u := by simpa [log, hd] using hu
      exact (Real.log_le_log hp (hx.2 d rfl)).trans (hmem.2 u hu')

/-- Endpoint exponential enclosure with a short power after Taylor reduction. -/
def quickExpPoint (x : Dyadic) (prec : ℕ) : Interval Dyadic :=
  let r := x.toRat
  let m := r.num.natAbs / r.den + 1
  let w := prec + 12 + 2 * (r.num.toNat / r.den)
  roundOut ((expRatTaylor r.num (r.den*m) 16 w).pow m) prec

private theorem quickExpPoint_mem (x : Dyadic) (prec : ℕ) :
    Real.exp x.toReal ∈ quickExpPoint x prec := by
  have hb : x.toRat.den ≠ 0 := x.toRat.den_nz
  dsimp only [quickExpPoint]
  generalize hm : x.toRat.num.natAbs / x.toRat.den + 1 = m
  have hm0 : m ≠ 0 := hm ▸ Nat.succ_ne_zero _
  have hred : Real.exp x.toReal = Real.exp (x.toRat.num / (x.toRat.den*m : ℕ)) ^ m := by
    rw [← Real.exp_nat_mul, Dyadic.toReal, Rat.cast_def]
    push_cast
    field_simp
  have hab : x.toRat.num.natAbs ≤ x.toRat.den*m := by
    rw [← hm]
    simpa [mul_comm] using (Nat.lt_mul_div_succ x.toRat.num.natAbs (Nat.pos_of_ne_zero hb)).le
  rw [hred]
  exact roundOut_mem (pow_mem m (expRatTaylor_mem x.toRat.num
    (Nat.mul_ne_zero hb hm0) hab (by norm_num) _)) prec

/-- Exponential enclosure by monotonicity at each finite endpoint. -/
def quickExp (I : Interval Dyadic) (prec : ℕ) : Interval Dyadic where
  lb := match I.lb with
    | some l => (quickExpPoint l prec).lb
    | ⊥ => 0
  ub := match I.ub with
    | some u => (quickExpPoint u prec).ub
    | ⊤ => ⊤

theorem quickExp_mem {x : ℝ} {I : Interval Dyadic} (hx : x ∈ I) (prec : ℕ) :
    Real.exp x ∈ quickExp I prec := by
  rw [mem_iff_mem_map, Interval.mem_map_iff] at hx
  have h0 : Dyadic.toReal 0 ≤ Real.exp x := by simpa [Dyadic.toReal] using (Real.exp_pos x).le
  have hz := Interval.mem_map_singleton (0 : Dyadic) Dyadic.toReal
  rw [mem_iff_mem_map]
  rcases I with ⟨_ | l, _ | u⟩ <;> simp only [quickExp]
  · exact Interval.mem_Ici_of_le h0 hz
  · exact Interval.mem_Icc_of_le hz h0 (Real.exp_le_exp.mpr (hx.2 u rfl)) (quickExpPoint_mem u prec)
  · exact Interval.mem_Ici_of_le (Real.exp_le_exp.mpr (hx.1 l rfl)) (quickExpPoint_mem l prec)
  · exact Interval.mem_Icc_of_le (quickExpPoint_mem l prec) (Real.exp_le_exp.mpr (hx.1 l rfl))
      (Real.exp_le_exp.mpr (hx.2 u rfl)) (quickExpPoint_mem u prec)

/-- A reciprocal enclosure for positive members of a dyadic interval. -/
def invPos (I : Interval Dyadic) (prec : ℕ) : Interval Dyadic :=
  ⟨match I.ub with
    | some u => if 0 < u then (rat u.toRat⁻¹ prec).lb else ⊥
    | ⊤ => 0,
   match I.lb with
    | some l => if 0 < l then (rat l.toRat⁻¹ prec).ub else ⊤
    | ⊥ => ⊤⟩

theorem invPos_mem {I : Interval Dyadic} {x : ℝ} (hx : x ∈ I) (hp : 0 < x) (prec : ℕ) :
    x⁻¹ ∈ invPos I prec := by
  rw [mem_iff_mem_map, Interval.mem_map_iff] at hx ⊢
  have hbound (d : Dyadic) : d.toReal⁻¹ ∈ rat d.toRat⁻¹ prec := by
    simpa only [Dyadic.toReal,Rat.cast_inv] using ratCast_mem d.toRat⁻¹ prec
  rcases I with ⟨lo,hi⟩
  constructor
  · intro l hl
    cases hi with
    | top =>
      have he : (0 : Dyadic) = l := by simpa [invPos, eq_comm] using hl
      subst l
      simpa [Dyadic.toReal] using (inv_pos.mpr hp).le
    | coe d =>
      have hd : 0 < d.toReal := hp.trans_le (hx.2 d rfl)
      have hd' : 0 < d := Dyadic.toReal_lt_toReal.mp (by simpa [Dyadic.toReal] using hd)
      have h := hbound d
      rw [mem_iff_mem_map, Interval.mem_map_iff] at h
      exact (h.1 l (by simpa [invPos, hd'] using hl)).trans (inv_anti₀ hp (hx.2 d rfl))
  · intro u hu
    cases lo with
    | bot => simp [invPos] at hu
    | coe d =>
      by_cases hd : 0 < d
      · have hd' : 0 < d.toReal := by
          simpa [Dyadic.toReal] using (Dyadic.toReal_lt_toReal.mpr hd)
        have h := hbound d
        rw [mem_iff_mem_map, Interval.mem_map_iff] at h
        exact (inv_anti₀ hd' (hx.1 d rfl)).trans (h.2 u (by simpa [invPos,hd] using hu))
      · simp [invPos,hd] at hu

abbrev Box := Fin 3 → Interval Dyadic

def width (I : Interval Dyadic) : Dyadic :=
  match I.lb, I.ub with
  | some l, some u => u-l
  | _, _ => 0

def halves (I : Interval Dyadic) : Interval Dyadic × Interval Dyadic :=
  match I.lb, I.ub with
  | some l, some u => let m := midpoint l u; (⟨l,m⟩,⟨m,u⟩)
  | _, _ => (I,I)

private theorem mem_halves {x : ℝ} {I : Interval Dyadic} (hx : x ∈ I) :
    x ∈ (halves I).1 ∨ x ∈ (halves I).2 := by
  rcases I with ⟨_ | l, _ | u⟩
  all_goals try exact Or.inl hx
  let m := midpoint l u
  by_cases h : x ≤ m.toReal
  · exact Or.inl ⟨hx.1, WithTop.coe_le_coe.mpr h⟩
  · exact Or.inr ⟨WithBot.coe_le_coe.mpr (le_of_not_ge h), hx.2⟩

def verify (axis : Box → Fin 3) (acceptable : Box → Bool) : ℕ → Box → Bool
  | 0, B => acceptable B
  | n+1, B =>
    if acceptable B then true
    else
      let i := axis B
      let w := halves (B i)
      verify axis acceptable n (Function.update B i w.1) &&
        verify axis acceptable n (Function.update B i w.2)

theorem verify_sound (axis : Box → Fin 3) (acceptable : Box → Bool) {P : (Fin 3 → ℝ) → Prop}
    (h : ∀ B, acceptable B = true → ∀ x : Fin 3 → ℝ, (∀ i, x i ∈ B i) → P x)
    {n : ℕ} {B : Box} (hb : verify axis acceptable n B = true) {x : Fin 3 → ℝ}
    (hx : ∀ i, x i ∈ B i) : P x := by
  induction n generalizing B with
  | zero => exact h B hb x hx
  | succ n ih =>
    rw [verify] at hb
    split at hb
    · rename_i ha
      exact h B ha x hx
    · let i := axis B
      let w := halves (B i)
      have hc : verify axis acceptable n (Function.update B i w.1) = true ∧
          verify axis acceptable n (Function.update B i w.2) = true := Bool.and_eq_true_iff.mp hb
      rcases mem_halves (hx i) with h₁ | h₂
      · apply ih hc.1
        intro j
        by_cases hj : j = i
        · subst j
          simpa only [Function.update_self] using h₁
        · simpa only [Function.update_of_ne hj] using hx j
      · apply ih hc.2
        intro j
        by_cases hj : j = i
        · subst j
          simpa only [Function.update_self] using h₂
        · simpa only [Function.update_of_ne hj] using hx j

theorem lt_of_isTrue {X Y : Interval Dyadic} {x y : ℝ}
    (hx : x ∈ X) (hy : y ∈ Y) (h : (X.lt Y).isTrue = true) : x < y := by
  exact Inclusion.true_of_mem_intervalBool_eq_true (lt_mem hx hy)
    (IntervalBool.eq_true_of_isTrue_eq_true h)

/-- The lower endpoint of the first interval and upper endpoint of the
second cover the segment between any two enclosed real numbers. -/
theorem segment_mem {I J : Interval Dyadic} {a b x : ℝ} (ha : a ∈ I) (hb : b ∈ J)
    (hx : x ∈ Icc a b) : x ∈ (⟨I.lb,J.ub⟩ : Interval Dyadic) := by
  rw [mem_iff_mem_map, Interval.mem_map_iff] at ha hb ⊢
  exact ⟨fun d hd ↦ (ha.1 d hd).trans hx.1,fun d hd ↦ hx.2.trans (hb.2 d hd)⟩

end UnivariateML.CX1Intervals

end
