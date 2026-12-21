module

public import UnivariateML.Family.LogisticBracket
public import UnivariateML.Family.LogisticInterval
public import UnivariateML.Family.LogisticSymmetry
public import UnivariateML.Family.WeibullCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Logistic rectangle certificates in location and precision

## Deviations
The checker verifies proposed finite words. Rejection is inconclusive.
Symmetric inputs may supply an involution to avoid the vertical face
tests. The horizontal tests still cover the entire location interval.
-/

@[expose] public section

namespace UnivariateML.Logistic.Check

open Set Generic.Binary64 Generic.RationalExp Weibull.Check

variable {n m d : ℕ}

structure Witness (n : ℕ) where
  c : Box
  k : Box
  left : Fin n → Box
  right : Fin n → Box
  bottom : Fin n → Box
  top : Fin n → Box

def pointBox (q : ℚ) : Box := ⟨q, q⟩

private theorem point_has (q : ℚ) : (pointBox q).Has q := ⟨le_rfl, le_rfl⟩

def Vertical (m d : ℕ) (z : Fin n → Box) (w : Witness n) :=
  Bounds.Valid m d z (pointBox w.c.lo) w.k w.left ∧
  Bounds.Valid m d z (pointBox w.c.hi) w.k w.right ∧
  0 ≤ (Bounds.location w.left).lo ∧ (Bounds.location w.right).hi ≤ 0

instance (m d : ℕ) (z : Fin n → Box) (w : Witness n) : Decidable (Vertical m d z w) := by
  unfold Vertical
  infer_instance

def Valid (m d : ℕ) (z : Fin n → Box) (w : Witness n) (sym : Bool) :=
  w.c.lo ≤ w.c.hi ∧ 0 < w.k.lo ∧ w.k.lo ≤ w.k.hi ∧
  (sym = true ∨ Vertical m d z w) ∧
  Bounds.Valid m d z w.c (pointBox w.k.lo) w.bottom ∧
  Bounds.Valid m d z w.c (pointBox w.k.hi) w.top ∧
  (Bounds.scale z w.c (pointBox w.k.lo) w.bottom).hi ≤ 0 ∧
  0 ≤ (Bounds.scale z w.c (pointBox w.k.hi) w.top).lo

instance (m d : ℕ) (z : Fin n → Box) (w : Witness n) (sym : Bool) :
    Decidable (Valid m d z w sym) := by
  unfold Valid
  infer_instance

theorem valid_correct {z : Fin n → Box} {w : Witness n} {sym : Bool} {x : Fin n → ℝ}
    (h : Valid m d z w sym) (hx : ∀ i, (z i).Has (x i)) (hne : LocationScale.Nonconstant x)
    (hs : sym = true → ∃ t, w.c.Has t ∧ ∀ s : ℝ, Logistic.loc x t s = 0)
    {p : ℝ × ℝ} (hp : p ∈ LocationScale.domain ∧
      IsMaxOn (LocationScale.logLik LocScaleInstances.logisticLoss x) LocationScale.domain p) :
    w.c.Has p.1 ∧ w.k.Has p.2⁻¹ := by
  obtain ⟨hc, ha, hk, hv, bot, top, hb, ht⟩ := h
  have lo (t : ℝ) (h : w.c.Has t) : spread x t w.k.lo ≤ 0 :=
    (Bounds.correct bot hx h (point_has _)).2.2.trans (Rat.cast_nonpos.mpr hb)
  have hi (t : ℝ) (h : w.c.Has t) : 0 ≤ spread x t w.k.hi :=
    (Rat.cast_nonneg.mpr ht).trans (Bounds.correct top hx h (point_has _)).2.1
  have ha' : 0 < (w.k.lo : ℝ) := Rat.cast_pos.mpr ha
  have hk' : (w.k.lo : ℝ) ≤ w.k.hi := Rat.cast_le.mpr hk
  rcases hv with h | ⟨vl, vr, hl, hr⟩
  · obtain ⟨t, ht', hz⟩ := hs h
    have sub : Icc t t ⊆ Icc (w.c.lo : ℝ) (w.c.hi : ℝ) := Icc_subset_Icc ht'.1 ht'.2
    have r := bracket hne (le_refl t) ha' hk' (fun s _ ↦ (hz s).ge) (fun s _ ↦ (hz s).le)
      (fun u hu ↦ lo u (sub hu)) (fun u hu ↦ hi u (sub hu)) hp
    exact ⟨sub r.1, r.2⟩
  · exact bracket hne (Rat.cast_le.mpr hc) ha' hk'
      (fun _ h ↦ (Rat.cast_nonneg.mpr hl).trans (Bounds.correct vl hx (point_has _) h).1.1)
      (fun _ h ↦ (Bounds.correct vr hx (point_has _) h).1.2.trans (Rat.cast_nonpos.mpr hr))
      lo hi hp


/-- A whole location interval must fit the cell, including endpoint ownership.
This permits exact ties at either parity and gives exact zero to +0. -/
def Fits (c : Box) (w : ℕ) :=
  (lowerCut w < c.lo ∨ lowerCut w = c.lo ∧ mag w % 2 = 0) ∧
  (c.hi < upperCut w ∨ c.hi = upperCut w ∧ ownsRight w)

instance (c : Box) (w : ℕ) : Decidable (Fits c w) := by
  unfold Fits ownsRight
  infer_instance

theorem fits_correct {c : Box} {w : ℕ} {t : ℝ} (hw : finite w)
    (h : Fits c w) (ht : c.Has t) : rounds t w := by
  apply signed_cell hw
  have hl : (lowerCut w : ℝ) = left w * unit := by
    unfold lowerCut unit
    push_cast
    rfl
  have hu : (upperCut w : ℝ) = right w * unit := by
    unfold upperCut unit
    push_cast
    rfl
  rw [← hl, ← hu]
  constructor
  · rcases h.1 with lt | ⟨eq, even⟩
    · exact .inl ((Rat.cast_lt.mpr lt).trans_le ht.1)
    · rw [eq]
      exact ht.1.lt_or_eq.imp_right fun e ↦ ⟨e, even⟩
  · rcases h.2 with lt | ⟨eq, even⟩
    · exact .inl (ht.2.trans_lt (Rat.cast_lt.mpr lt))
    · rw [← eq]
      exact ht.2.lt_or_eq.imp_right fun e ↦ ⟨e, even⟩

def Reflection (x : Fin n → ℚ) (c : Box) (pair : Option (Fin n → Fin n)) :=
  match pair with
  | none => True
  | some r => c.lo = c.hi ∧ Sym.Add x r c.lo

instance (x : Fin n → ℚ) (c : Box) (pair : Option (Fin n → Fin n)) :
    Decidable (Reflection x c pair) := by
  cases pair <;> unfold Reflection <;> infer_instance

def Accept (m d : ℕ) (xs : Fin n → ℕ) (w : Witness n)
    (pair : Option (Fin n → Fin n)) (mu sigma : ℕ) :=
  (∀ i, finite (xs i)) ∧ (∃ i j, rational (xs i) ≠ rational (xs j)) ∧
  finite mu ∧ finite sigma ∧ Fits w.c mu ∧
  lowerCut sigma < w.k.hi⁻¹ ∧ w.k.lo⁻¹ < upperCut sigma ∧
  Reflection (rational ∘ xs) w.c pair ∧
  Valid m d (fun i ↦ pointBox (rational (xs i))) w pair.isSome

instance (m d : ℕ) (xs : Fin n → ℕ) (w : Witness n)
    (pair : Option (Fin n → Fin n)) (mu sigma : ℕ) :
    Decidable (Accept m d xs w pair mu sigma) := by
  unfold Accept finite
  infer_instance

def check (m d : ℕ) (xs : Fin n → ℕ) (w : Witness n)
    (pair : Option (Fin n → Fin n)) (mu sigma : ℕ) : Bool :=
  decide (Accept m d xs w pair mu sigma)

theorem check_correct {xs : Fin n → ℕ} {w : Witness n}
    {pair : Option (Fin n → Fin n)} {mu sigma : ℕ}
    (h : check m d xs w pair mu sigma = true) :
    (∀ i, finite (xs i)) ∧
    ∃! p : ℝ × ℝ, (p ∈ LocationScale.domain ∧ IsMaxOn
      (LocationScale.logLik LocScaleInstances.logisticLoss (decode ∘ xs)) LocationScale.domain p) ∧
      rounds p.1 mu ∧ rounds p.2 sigma := by
  obtain ⟨hf, ⟨i, j, hij⟩, hm, hv, fit, hl, hu, hr, hw⟩ := of_decide_eq_true h
  refine ⟨hf, ?_⟩
  rw [← data_rational]
  have ne : LocationScale.Nonconstant (data (rational ∘ xs)) := by
    refine ⟨i, j, ?_⟩
    simp only [data, Function.comp_apply]
    exact_mod_cast hij
  obtain ⟨p, hp, uniq⟩ := LocScaleInstances.logistic_existsUnique_mle ne
  have hs : pair.isSome = true → ∃ t, w.c.Has t ∧
      ∀ s : ℝ, loc (data (rational ∘ xs)) t s = 0 := by
    cases pair with
    | none => simp
    | some r =>
      intro _
      obtain ⟨eq, hpair⟩ := hr
      exact ⟨w.c.lo, ⟨le_rfl, (congrArg (fun x : ℚ ↦ (x : ℝ)) eq).le⟩, Sym.add_correct hpair⟩
  obtain ⟨hc, hk⟩ := valid_correct hw (fun _ ↦ point_has _) ne hs hp
  refine ⟨p, ⟨hp, fits_correct hm fit hc, signed_cell hv (Weibull.Check.interior ?_ ?_)⟩,
    fun q hq ↦ uniq q hq.1⟩
  · have hlt : (lowerCut sigma : ℝ) < (w.k.hi : ℝ)⁻¹ := by exact_mod_cast hl
    simpa only [inv_inv] using hlt.trans_le (inv_anti₀ (inv_pos.mpr hp.1.2) hk.2)
  · have hlt : (w.k.lo : ℝ)⁻¹ < (upperCut sigma : ℝ) := by exact_mod_cast hu
    simpa only [inv_inv] using (inv_anti₀ (Rat.cast_pos.mpr hw.2.1) hk.1).trans_lt hlt

end UnivariateML.Logistic.Check
