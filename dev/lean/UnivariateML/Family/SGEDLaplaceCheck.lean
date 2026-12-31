module

public import UnivariateML.Family.GEDLocationCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fixed-skew shape-one SGED in public coordinates

The left and right widths are t and k*t with k equal to squared skew.
The objective omits a fixed constant and uses the average log likelihood.

## Deviations

Input conversion is external. The checker requires finite words
and a positive optimum width for joint fits.
-/

@[expose] public section
namespace UnivariateML.SGEDLaplaceCheck

open Real Set Generic.Binary64
open GEDLocationCheck (boundary)

variable {n : ℕ} {x : Fin n → ℚ} {a b k s : ℚ}

def loss {K : Type} [Field K] [LinearOrder K] (x : Fin n → K) (k m : K) :=
  ∑ i, max (m-x i) ((x i-m)/k)

def slope (_x : Fin n → ℚ) (k : ℚ) (p : Fin n → Prop) [DecidablePred p] :=
  ∑ i, if p i then (1 : ℚ) else -(1/k)

def Modes (x : Fin n → ℚ) (k a b : ℚ) :=
  0 < n ∧ 0 < k ∧ a ≤ b ∧ loss x k a = loss x k b ∧
  slope x k (fun i ↦ x i < a) < 0 ∧ 0 < slope x k (fun i ↦ x i ≤ b) ∧
  (a = b ∨ ((∀ i, x i ≤ a ∨ b ≤ x i) ∧ slope x k (fun i ↦ x i ≤ a) = 0))

instance : Decidable (Modes x k a b) := by unfold Modes; infer_instance

def data (x : Fin n → ℚ) (i : Fin n) : ℝ := x i

private theorem support (hk : 0 < k) (p : Fin n → Prop) [DecidablePred p]
    (h : ∀ i, (p i → x i ≤ a) ∧ (¬p i → a ≤ x i)) (m : ℝ) :
    ((loss x k a : ℚ) : ℝ) + slope x k p * (m-a) ≤ loss (data x) (k:ℝ) m ∧
    ((∀ i, (p i → (x i:ℝ) ≤ m) ∧ (¬p i → m ≤ x i)) →
      loss (data x) (k:ℝ) m = ((loss x k a : ℚ) : ℝ) + slope x k p * (m-a)) := by
  have pos : (0:ℝ) < k := Rat.cast_pos.mpr hk
  unfold loss slope data
  push_cast
  rw [Finset.sum_mul,← Finset.sum_add_distrib]
  constructor
  · apply Finset.sum_le_sum
    intro i _
    by_cases hi : p i
    · have r := Rat.cast_le (K := ℝ) |>.mpr ((h i).1 hi)
      rw [ite_eq_left hi,max_eq_left (le_trans (div_nonpos_of_nonpos_of_nonneg
        (sub_nonpos.mpr r) pos.le) (sub_nonneg.mpr r))]
      exact le_trans (by push_cast; linarith : _ ≤ m-x i) (le_max_left _ _)
    · have r := Rat.cast_le (K := ℝ) |>.mpr ((h i).2 hi)
      rw [ite_eq_right hi,max_eq_right (le_trans (sub_nonpos.mpr r)
        (div_nonneg (sub_nonneg.mpr r) pos.le))]
      apply le_trans _ (le_max_right _ _)
      exact le_of_eq (by push_cast; ring)
  · intro hm
    apply Finset.sum_congr rfl
    intro i _
    by_cases hi : p i
    · have r := Rat.cast_le (K := ℝ) |>.mpr ((h i).1 hi)
      have t := (hm i).1 hi
      rw [ite_eq_left hi,max_eq_left (le_trans (div_nonpos_of_nonpos_of_nonneg
        (sub_nonpos.mpr t) pos.le) (sub_nonneg.mpr t)),
        max_eq_left (le_trans (div_nonpos_of_nonpos_of_nonneg
        (sub_nonpos.mpr r) pos.le) (sub_nonneg.mpr r))]
      push_cast
      ring
    · have r := Rat.cast_le (K := ℝ) |>.mpr ((h i).2 hi)
      have t := (hm i).2 hi
      rw [ite_eq_right hi,max_eq_right (le_trans (sub_nonpos.mpr t)
        (div_nonneg (sub_nonneg.mpr t) pos.le)),
        max_eq_right (le_trans (sub_nonpos.mpr r) (div_nonneg (sub_nonneg.mpr r) pos.le))]
      push_cast
      ring

theorem Modes.sound (ok : Modes x k a b) (m : ℝ) :
    ((loss x k a : ℚ) : ℝ) ≤ loss (data x) (k:ℝ) m ∧
    (loss (data x) (k:ℝ) m = ((loss x k a : ℚ) : ℝ) ↔ m ∈ Icc (a:ℝ) b) := by
  obtain ⟨_,hk,ab,eq,l,r,flat⟩ := ok
  rcases lt_or_ge m (a:ℝ) with h|ha
  · have t := (support (a := a) hk (fun i ↦ x i < a)
      (fun _ ↦ ⟨le_of_lt,le_of_not_gt⟩) m).1
    have lt := (lt_add_of_pos_right _ (mul_pos_of_neg_of_neg
      (Rat.cast_lt_zero.mpr l) (sub_neg.mpr h))).trans_le t
    exact ⟨lt.le,iff_of_false lt.ne' (fun z ↦ h.not_ge z.1)⟩
  rcases lt_or_ge (b:ℝ) m with h|hb
  · have t := (support (a := b) hk (fun i ↦ x i ≤ b)
      (fun _ ↦ ⟨id,le_of_not_ge⟩) m).1
    rw [← eq] at t
    have lt := (lt_add_of_pos_right _ (mul_pos (Rat.cast_pos.mpr r) (sub_pos.mpr h))).trans_le t
    exact ⟨lt.le,iff_of_false lt.ne' (fun z ↦ h.not_ge z.2)⟩
  suffices e : loss (data x) (k:ℝ) m = ((loss x k a : ℚ) : ℝ) from
    ⟨e.ge,iff_of_true e ⟨ha,hb⟩⟩
  rcases flat with h|⟨gap,zero⟩
  · subst b
    rw [le_antisymm hb ha]
    simp [loss,data]
  have e := (support (a := a) hk (fun i ↦ x i ≤ a)
    (fun _ ↦ ⟨id,le_of_not_ge⟩) m).2 (fun i ↦
      ⟨fun h ↦ (Rat.cast_le.mpr h).trans ha,
       fun h ↦ hb.trans (Rat.cast_le.mpr ((gap i).resolve_left h))⟩)
  simpa [zero] using e

/-- Average log likelihood up to a fixed additive constant, with
public mean M and left width t. The public SD is t * √(1+k²). -/
noncomputable def score (x : Fin n → ℚ) (k : ℚ) (M t : ℝ) :=
  -log t - (loss (data x) (k:ℝ) (M - (k-1)*t) / n) / t

noncomputable def width (k s : ℚ) : ℝ := s / √(1+(k:ℝ)^2)

def optimum (x : Fin n → ℚ) (k a : ℚ) := loss x k a / n

private theorem compareAt (ok : Modes x k a b) (M : ℝ) {t : ℝ} (ht : 0 < t) :
    score x k M t ≤ -log t - (optimum x k a : ℝ)/t ∧
    (score x k M t = -log t - (optimum x k a : ℝ)/t ↔
      M ∈ Icc ((a:ℝ)+(k-1)*t) ((b:ℝ)+(k-1)*t)) := by
  have hn : (0:ℝ) < n := by exact_mod_cast ok.1
  have z := ok.sound (M - (k-1)*t)
  unfold score optimum
  rw [Rat.cast_div,Rat.cast_natCast]
  refine ⟨sub_le_sub_left (div_le_div_of_nonneg_right
    (div_le_div_of_nonneg_right z.1 hn.le) ht.le) _,?_⟩
  rw [sub_right_inj,div_left_inj₀ ht.ne',div_left_inj₀ hn.ne',z.2]
  simp only [mem_Icc,le_sub_iff_add_le,sub_le_iff_le_add]

theorem held (ok : Modes x k a b) {t : ℝ} (ht : 0 < t) (M : ℝ) :
    IsMaxOn (fun u ↦ score x k u t) univ M ↔
      M ∈ Icc ((a:ℝ)+(k-1)*t) ((b:ℝ)+(k-1)*t) := by
  rw [← (compareAt ok M ht).2]
  constructor
  · intro h
    have e := (compareAt ok ((a:ℝ)+(k-1)*t) ht).2.mpr
      ⟨le_rfl,add_le_add_left (Rat.cast_le.mpr ok.2.2.1) _⟩
    exact le_antisymm (compareAt ok M ht).1 (e ▸ h (mem_univ _))
  · intro h u _
    exact (compareAt ok u ht).1.trans_eq h.symm

theorem joint (ok : Modes x k a b) (hd : 0 < optimum x k a) (M t : ℝ) (ht : 0 < t) :
    (∀ u v : ℝ, 0 < v → score x k u v ≤ score x k M t) ↔
    t = (optimum x k a : ℝ) ∧ M ∈ Icc ((a:ℝ)+(k-1)*t) ((b:ℝ)+(k-1)*t) := by
  let d : ℝ := optimum x k a
  have pos : 0 < d := Rat.cast_pos.mpr hd
  have strict (v : ℝ) (hv : 0 < v) (ne : v ≠ d) :
      -log v - d/v < -log d - d/d := by
    have h := log_lt_sub_one_of_pos (div_pos pos hv) (fun e ↦
      ne (by simpa using ((div_eq_iff hv.ne').mp e).symm))
    rw [Real.log_div pos.ne' hv.ne'] at h
    rw [div_self pos.ne']
    linarith
  constructor
  · intro h
    refine ⟨?_,(held ok ht M).mp ?_⟩
    · by_contra ne
      have e := (compareAt ok ((a:ℝ)+(k-1)*d) pos).2.mpr
        ⟨le_rfl,add_le_add_left (Rat.cast_le.mpr ok.2.2.1) _⟩
      exact ((compareAt ok M ht).1.trans_lt (strict t ht ne)).not_ge
        (e.ge.trans (h _ d pos))
    · exact fun u _ ↦ h u t ht
  · rintro ⟨eq,mem⟩ u v hv
    rw [(compareAt ok M ht).2.mpr mem,eq]
    apply (compareAt ok u hv).1.trans
    by_cases e : v = d
    · rw [e]
    · exact (strict v hv e).le

open Generic.RationalExp

variable {z : Box} {w l r : ℕ}

def Root (z : Box) (q : ℚ) :=
  0 ≤ z.lo ∧ 0 ≤ z.hi ∧ z.lo^2 ≤ q ∧ q ≤ z.hi^2

instance {q : ℚ} : Decidable (Root z q) := by unfold Root; infer_instance

private theorem root {q : ℚ} {t : ℝ} (ok : Root z q) (ht : 0 < t) (e : t ^ 2 = q) :
    z.Has t := by
  have u : (z.lo:ℝ)^2 ≤ q := by exact_mod_cast ok.2.2.1
  have v : (q:ℝ) ≤ (z.hi:ℝ)^2 := by exact_mod_cast ok.2.2.2
  have h : (0:ℝ) ≤ z.hi := Rat.cast_nonneg.mpr ok.2.1
  constructor <;> nlinarith

def Word (a k : ℚ) (z : Box) (w : ℕ) :=
  let u := a + min (k*z.lo) (k*z.hi)
  let v := a + max (k*z.lo) (k*z.hi)
  finite w ∧ (boundary (left w) < u ∨ boundary (left w) = u ∧ mag w % 2 = 0) ∧
    (v < boundary (right w) ∨ v = boundary (right w) ∧ ownsRight w)

instance : Decidable (Word a k z w) := by unfold Word finite ownsRight; infer_instance

theorem Word.sound {t : ℝ} (ok : Word a k z w) (ht : z.Has t) :
    rounds ((a:ℝ)+k*t) w := by
  obtain ⟨hw,lo,hi⟩ := ok
  let u := a + min (k*z.lo) (k*z.hi)
  let v := a + max (k*z.lo) (k*z.hi)
  have bounds : (u:ℝ) ≤ (a:ℝ)+k*t ∧ (a:ℝ)+k*t ≤ v := by
    simp only [u,v,Rat.cast_add,Rat.cast_mul,Rat.cast_min,Rat.cast_max]
    refine ⟨add_le_add_right ?_ _,add_le_add_right ?_ _⟩
    · rcases le_total (0:ℝ) k with h|h
      · exact min_le_of_left_le (mul_le_mul_of_nonneg_left ht.1 h)
      · exact min_le_of_right_le (mul_le_mul_of_nonpos_left ht.2 h)
    · rcases le_total (0:ℝ) k with h|h
      · exact le_max_of_le_right (mul_le_mul_of_nonneg_left ht.2 h)
      · exact le_max_of_le_left (mul_le_mul_of_nonpos_left ht.1 h)
  have eq (j) : (boundary j : ℝ) = (j:ℝ)*unit := by simp [boundary,unit]
  apply signed_cell hw
  constructor
  · rw [← eq]
    rcases lo with lt|⟨e,even⟩
    · exact Or.inl ((Rat.cast_lt.mpr lt).trans_le bounds.1)
    rw [e]
    exact bounds.1.lt_or_eq.imp_right fun h ↦ ⟨h,even⟩
  · rw [← eq]
    rcases hi with lt|⟨e,even⟩
    · exact Or.inl (bounds.2.trans_lt (Rat.cast_lt.mpr lt))
    rw [← e]
    exact bounds.2.lt_or_eq.imp_right fun h ↦ ⟨h,even⟩

def Held (x : Fin n → ℚ) (k a b s : ℚ) (z : Box) (l r : ℕ) :=
  Modes x k a b ∧ 0 < s ∧ Root z (s^2/(1+k^2)) ∧
  Word a (k-1) z l ∧ Word b (k-1) z r

instance : Decidable (Held x k a b s z l r) := by unfold Held; infer_instance

theorem Held.correct (h : Held x k a b s z l r) :
    let t := width k s
    let L := (a:ℝ)+(k-1)*t
    let R := (b:ℝ)+(k-1)*t
    {M | IsMaxOn (fun u ↦ score x k u t) univ M} = Icc L R ∧
      rounds L l ∧ rounds R r := by
  obtain ⟨ok,hs,hz,hl,hr⟩ := h
  have pos : 0 < width k s := div_pos (Rat.cast_pos.mpr hs) (by positivity)
  have box := root hz pos (by
    unfold width
    rw [div_pow,Real.sq_sqrt (by positivity)]
    push_cast
    rfl)
  refine ⟨Set.ext (fun M ↦ held ok pos M),?_,?_⟩
  · simpa using hl.sound box
  · simpa using hr.sound box

def Joint (x : Fin n → ℚ) (k a b : ℚ) (z : Box) (l r w : ℕ) :=
  let d := optimum x k a
  Modes x k a b ∧ 0 < d ∧ Root z ((1+k^2)*d^2) ∧
    Word a (k-1) ⟨d,d⟩ l ∧ Word b (k-1) ⟨d,d⟩ r ∧ Word 0 1 z w

instance : Decidable (Joint x k a b z l r w) := by unfold Joint; infer_instance

theorem Joint.correct (h : Joint x k a b z l r w) :
    let d : ℝ := optimum x k a
    let L := (a:ℝ)+(k-1)*d
    let R := (b:ℝ)+(k-1)*d
    0 < d ∧ rounds L l ∧ rounds R r ∧ rounds (√(1+(k:ℝ)^2)*d) w ∧
    ∀ M t : ℝ, 0 < t → ((∀ u v : ℝ, 0 < v → score x k u v ≤ score x k M t) ↔
      t = d ∧ M ∈ Icc L R) := by
  obtain ⟨ok,hd,hz,hl,hr,hw⟩ := h
  let d := optimum x k a
  have pos : (0:ℝ) < d := Rat.cast_pos.mpr hd
  have box : (⟨d,d⟩ : Box).Has (d:ℝ) := ⟨le_rfl,le_rfl⟩
  have sd := root hz (show (0:ℝ) < √(1+(k:ℝ)^2)*(d:ℝ) by positivity) (by
    rw [mul_pow,Real.sq_sqrt (by positivity)]
    simp [d])
  refine ⟨pos,?_,?_,?_,?_⟩
  · simpa [d] using hl.sound box
  · simpa [d] using hr.sound box
  · simpa [d] using hw.sound sd
  · intro M t ht
    rw [joint ok hd M t ht]
    exact and_congr_right fun e ↦ by rw [e]

end UnivariateML.SGEDLaplaceCheck
