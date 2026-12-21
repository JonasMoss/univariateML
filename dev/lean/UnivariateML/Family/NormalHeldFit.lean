module

public import UnivariateML.Family.NormalFit
public import UnivariateML.Family.NormalDistance
import Mathlib.Tactic

set_option linter.style.header false

/-!
# One-free-coefficient normal fits from binary64 words

## Deviations
Inputs are word indices, including a fixed parameter. Squared distances
use exact natural arithmetic. The signed mean uses the joint normal
comparator. This does not verify compiled C++ or its environment checks.
-/

@[expose] public section

namespace UnivariateML.Normal.HeldFit

open Generic.Binary64 Generic.ExactAccumulator Generic.ScalarFit

variable {n : ℕ}

def Valid (d : Fin n → ℕ) (fixed : ℕ) : Prop :=
  WordFit.ValidInput d ∧ finite fixed

instance (d : Fin n → ℕ) (fixed : ℕ) : Decidable (Valid d fixed) := by
  unfold Valid finite
  infer_instance

/-- Estimate the unrestricted mean with the standard deviation held positive. -/
def fitMean (d : Fin n → ℕ) (s : ℕ) : Result :=
  if Valid d s ∧ 0 < coord s then
    let total := signed (coord ∘ d)
    match Search.result (WordFit.meanCmp n total.natAbs) (decide (total < 0)) with
    | none => .overflow
    | some w => .certified w true
  else .invalid

def MeanCorrect (d : Fin n → ℕ) (s : ℕ) (r : Result) : Prop :=
  let x := decode ∘ d
  let valid := Valid d s ∧ 0 < decode s
  match r with
  | .invalid => ¬ valid
  | .certified w ok => valid ∧
      (∀ t, IsMaxOn (fun u ↦ logLik x u (decode s)) Set.univ t ↔ t = mean x) ∧
      rounds (mean x) w ∧ ok = true
  | _ => False

/-- Valid samples always have a unique mean maximizer in range, even for
constant observations. -/
theorem fitMean_correct (d : Fin n → ℕ) (s : ℕ) : MeanCorrect d s (fitMean d s) := by
  unfold fitMean
  split
  · rename_i h
    have hd := h.1.1
    have hs := (coord_pos s).mp h.2
    have hm := (WordFit.exact_comparators hd).1
    have hsign := (WordFit.signs hd.1 hd.2.1 d hd.2.2).2.2.1
    dsimp only
    split
    · rename_i he
      have hbound := (WordFit.range_bounds hd.1 d hd.2.2).1
      exact (hbound.not_ge ((Search.overflow_iff hm _).mp he)).elim
    · rename_i w he
      exact ⟨⟨h.1, hs⟩, heldSd hd.1 _ hs,
        Search.result_rounds hm (decide_eq_true_iff.trans hsign) he, rfl⟩
  · rename_i h
    exact fun v ↦ h ⟨v.1, (coord_pos s).mpr v.2⟩

/-- Estimate the positive standard deviation at a fixed finite mean. -/
def fitSd (d : Fin n → ℕ) (c : ℕ) : Result :=
  if Valid d c then rms d c else .invalid

def SdCorrect (d : Fin n → ℕ) (c : ℕ) (r : Result) : Prop :=
  let x := decode ∘ d
  let μ := decode c
  let peak := ∀ t, t ∈ Set.Ioi (0 : ℝ) ∧ IsMaxOn (logLik x μ) (Set.Ioi 0) t ↔
    t = sd x μ
  match r with
  | .invalid => ¬ Valid d c
  | .multiple => False
  | .unbounded => Valid d c ∧ (∀ i, x i = μ) ∧ ¬ BddAbove (logLik x μ '' Set.Ioi 0)
  | .overflow => Valid d c ∧ peak ∧ (cut (stop - 1) : ℝ) * unit ≤ sd x μ
  | .certified w ok => Valid d c ∧ peak ∧ rounds (sd x μ) w ∧ (ok = true ↔ 0 < decode w)

/-- Zero residual gives unbounded likelihood. Otherwise the unique maximum
can round to zero or overflow, both distinct from nonexistence. -/
theorem fitSd_correct (d : Fin n → ℕ) (c : ℕ) : SdCorrect d c (fitSd d c) := by
  unfold fitSd
  split
  · rename_i hd
    have hn := hd.1.1
    have h := rms_correct hn d c
    generalize rms d c = r at h ⊢
    cases r with
    | invalid | multiple => exact False.elim h
    | unbounded => exact ⟨hd, h, heldMean_unbounded hn h⟩
    | overflow => exact ⟨hd, heldMean hn h.2, h.1⟩
    | certified w ok => exact ⟨hd, heldMean hn h.1, h.2⟩
  · rename_i h
    exact h

end UnivariateML.Normal.HeldFit
