module

public import UnivariateML.Family.LogLogistic
public import UnivariateML.Family.LogisticCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Log-logistic shape and scale certification from binary64 words

The logistic location on the log sample is log scale. Its precision is
the public shape. The certificate compares these exact coordinates to
the original shape cuts and logarithms of the public scale cuts.

## Deviations
This checks positive nonconstant samples. Strict cut tests may defer
at ties or when the lower scale cut is nonpositive. Even with an exact
pairing the checker requires enclosures for the public scale cuts.
Rejection is inconclusive.
The proof covers the rational checker and leaves compiled native
arithmetic and witness generation outside its scope.
-/

@[expose] public section

namespace UnivariateML.LogLogistic.Check

open Real Set Generic.Binary64 Generic.RationalExp Weibull.Check
open LocScaleInstances (logisticLoss)

variable {n m d : ℕ}

private theorem transfer {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) {p : ℝ × ℝ}
    (hp : p ∈ domain ∧ IsMaxOn (logLik x) domain p) :
    toLogistic p ∈ LocationScale.domain ∧ IsMaxOn
      (LocationScale.logLik logisticLoss (fun i ↦ log (x i))) LocationScale.domain
      (toLogistic p) := by
  exact ⟨toLogistic_bijOn.mapsTo hp.1, (Transfer.isMaxOn_iff toLogistic_bijOn
    (fun q hq ↦ (logLik_transfer hx hq).trans (sub_eq_add_neg _ _)) hp.1).mp hp.2⟩

private theorem scale_rounds {v : ℕ} {α : ℝ} {l u c : Box} (hv : finite v)
    (hα : 0 < α) (hl : 0 < lowerCut v) (hu : 0 < upperCut v)
    (hlo : LogCheck m d (lowerCut v) l) (hhi : LogCheck m d (upperCut v) u)
    (h₁ : l.hi < c.lo) (h₂ : c.hi < u.lo) (hc : c.Has (log α)) : rounds α v := by
  apply signed_cell hv
  apply Weibull.Check.interior
  · apply (Real.log_lt_log_iff (Rat.cast_pos.mpr hl) hα).mp
    exact lt_of_le_of_lt (log_correct hl hlo).2 ((Rat.cast_lt.mpr h₁).trans_le hc.1)
  · apply (Real.log_lt_log_iff hα (Rat.cast_pos.mpr hu)).mp
    exact lt_of_le_of_lt hc.2 ((Rat.cast_lt.mpr h₂).trans_le (log_correct hu hhi).1)

def Symmetric (m d : ℕ) (x : Fin n → ℚ) (c : Box)
    (pair : Option ((Fin n → Fin n) × ℚ)) : Prop :=
  match pair with
  | none => True
  | some (r, q) => 0 < q ∧ Logistic.Sym.Mul x r q ∧ LogCheck m d q ⟨2 * c.lo, 2 * c.hi⟩

instance (m d : ℕ) (x : Fin n → ℚ) (c : Box) (pair : Option ((Fin n → Fin n) × ℚ)) :
    Decidable (Symmetric m d x c pair) := by
  rcases pair with _ | ⟨r, q⟩ <;> unfold Symmetric <;> infer_instance

private theorem symmetric_correct {x : Fin n → ℚ} {c : Box}
    {pair : Option ((Fin n → Fin n) × ℚ)} (hx : ∀ i, 0 < x i)
    (h : Symmetric m d x c pair) (hs : pair.isSome = true) :
    ∃ t, c.Has t ∧ ∀ k : ℝ, Logistic.loc (fun i ↦ log (x i : ℝ)) t k = 0 := by
  rcases pair with _ | ⟨r, q⟩
  · contradiction
  obtain ⟨hq, hm, hl⟩ := h
  refine ⟨log q / 2, ?_, Logistic.Sym.mul_correct hx hm⟩
  have hc := log_correct hq hl
  simp only [Box.Has, mem_Icc, Rat.cast_mul, Rat.cast_ofNat] at hc
  exact ⟨by linarith [hc.1], by linarith [hc.2]⟩

def Accept (m d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box) (w : Logistic.Check.Witness n)
    (l u : Box) (pair : Option ((Fin n → Fin n) × ℚ)) (shape scale : ℕ) :=
  (∀ i, finite (xs i) ∧ 0 < rational (xs i)) ∧ (∃ i j, rational (xs i) ≠ rational (xs j)) ∧
  finite shape ∧ finite scale ∧ lowerCut shape < w.k.lo ∧ w.k.hi < upperCut shape ∧
  0 < lowerCut scale ∧ 0 < upperCut scale ∧ l.hi < w.c.lo ∧ w.c.hi < u.lo ∧
  LogCheck m d (lowerCut scale) l ∧ LogCheck m d (upperCut scale) u ∧
  (∀ i, LogCheck m d (rational (xs i)) (z i)) ∧
  Symmetric m d (rational ∘ xs) w.c pair ∧ Logistic.Check.Valid m d z w pair.isSome

instance (m d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box) (w : Logistic.Check.Witness n)
    (l u : Box) (pair : Option ((Fin n → Fin n) × ℚ)) (shape scale : ℕ) :
    Decidable (Accept m d xs z w l u pair shape scale) := by
  unfold Accept finite
  infer_instance

def check (m d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box) (w : Logistic.Check.Witness n)
    (l u : Box) (pair : Option ((Fin n → Fin n) × ℚ)) (shape scale : ℕ) : Bool :=
  decide (Accept m d xs z w l u pair shape scale)

/-- Both public words round the same unique maximizer of the log-logistic likelihood. -/
theorem check_correct {xs : Fin n → ℕ} {z : Fin n → Box} {w : Logistic.Check.Witness n}
    {l u : Box} {pair : Option ((Fin n → Fin n) × ℚ)} {shape scale : ℕ}
    (h : check m d xs z w l u pair shape scale = true) :
    (∀ i, finite (xs i) ∧ 0 < decode (xs i)) ∧
    ∃! p : ℝ × ℝ, (p ∈ domain ∧ IsMaxOn (logLik (decode ∘ xs)) domain p) ∧
      rounds p.1 shape ∧ rounds p.2 scale := by
  obtain ⟨hx, ⟨i, j, hij⟩, hw, hv, ha, hb, hl, hu, h₁, h₂, hlo, hhi, hz, hs, hr⟩ :=
    of_decide_eq_true h
  have hpos : ∀ i, 0 < (rational ∘ xs) i := fun i ↦ (hx i).2
  have hy : ∀ i, 0 < data (rational ∘ xs) i := fun i ↦ Rat.cast_pos.mpr (hpos i)
  have ne : data (rational ∘ xs) i ≠ data (rational ∘ xs) j := by
    simp only [data, Function.comp_apply]
    exact_mod_cast hij
  have hne : LocationScale.Nonconstant (fun i ↦ log (data (rational ∘ xs) i)) :=
    ⟨i, j, fun he ↦ ne (log_injOn_pos (hy i) (hy j) he)⟩
  obtain ⟨p, hp, uniq⟩ := jointMLE hy ⟨i, j, ne⟩
  obtain ⟨hc, hk⟩ := Logistic.Check.valid_correct hr
    (fun i ↦ log_correct (hpos i) (hz i)) hne (symmetric_correct hpos hs) (transfer hy hp)
  change w.c.Has (log p.2) at hc
  change w.k.Has p.1⁻¹⁻¹ at hk
  rw [inv_inv] at hk
  refine ⟨fun i ↦ ⟨(hx i).1, ?_⟩, ?_⟩
  · rw [← cast_rational]
    exact hy i
  rw [← data_rational]
  exact ⟨p, ⟨hp, signed_cell hw (Weibull.Check.interior ((Rat.cast_lt.mpr ha).trans_le hk.1)
    (hk.2.trans_lt (Rat.cast_lt.mpr hb))), scale_rounds hv hp.1.2 hl hu hlo hhi h₁ h₂ hc⟩,
    fun q hq ↦ uniq q hq.1⟩

end UnivariateML.LogLogistic.Check
