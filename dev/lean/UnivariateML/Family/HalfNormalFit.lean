module

public import UnivariateML.Family.Transfers2
public import UnivariateML.Family.NormalDistance
public import UnivariateML.Family.NormalOutcome
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Translated half-normal fits from binary64 words

## Deviations
The model takes the minimum by comparing signed grid coordinates. It
canonicalizes a zero minimum to positive zero and evaluates the residual
RMS using exact natural numbers. The proofs concern mathematical words,
not C++ object representation or execution.
-/

@[expose] public section

namespace UnivariateML.HalfNormal.WordFit

open Generic.Binary64
open Normal.WordFit (ValidInput Outcome)

variable {n : ℕ}

private theorem coord_le (a b : ℕ) : coord a ≤ coord b ↔ decode a ≤ decode b := by
  have hp := unit_pos
  rw [decode, decode, mul_le_mul_iff_left₀ (by positivity : 0 < 2 * unit)]
  exact Int.cast_le.symm

def canonical (w : ℕ) := if mag w = 0 then 0 else w

private theorem canonical_spec {w : ℕ} (hw : finite w) :
    decode (canonical w) = decode w ∧ rounds (decode w) (canonical w) := by
  have hp := unit_pos
  have hpoint : |decode w| = point unit (mag w) := by
    rw [decode, abs_mul, abs_of_pos (by positivity : 0 < 2 * unit)]
    unfold coord point
    split <;> simp
  have hmag : mag (canonical w) = mag w := by
    unfold canonical
    split
    · rename_i h
      rw [h]
      rfl
    · rfl
  have hs : canonical w < 2 ^ 63 ↔ 0 ≤ decode w := by
    unfold canonical
    split
    · rename_i h
      rw [h, show point unit 0 = 0 by rw [point, show grid 0 = 0 by decide]; simp] at hpoint
      exact iff_of_true (by decide) (abs_eq_zero.mp hpoint).ge
    · rename_i h
      have ht := grid_strict (Nat.pos_of_ne_zero h)
      have hpos : 0 < grid (mag w) := (Nat.zero_le _).trans_lt ht
      unfold decode coord
      split
      · rename_i lt
        exact iff_of_true lt (by positivity)
      · rename_i ge
        rw [Int.cast_neg, Int.cast_natCast, neg_mul]
        exact iff_of_false ge (not_le_of_gt (neg_neg_of_pos (by positivity)))
  have he : decode (canonical w) = decode w := by
    unfold canonical
    split
    · rename_i h
      rw [h, show point unit 0 = 0 by rw [point, show grid 0 = 0 by decide]; simp] at hpoint
      rw [abs_eq_zero.mp hpoint, decode, show coord 0 = 0 by decide]
      simp
    · rfl
  refine ⟨he, ⟨?_, hmag ▸ hw.2⟩, hs, ?_⟩
  · unfold canonical
    split
    · decide
    · exact hw.1
  rw [hmag, hpoint]
  intro j _ ne
  left
  rw [sub_self, zero_pow (by decide : 2 ≠ 0)]
  exact sq_pos_of_ne_zero (sub_ne_zero.mpr ((point_strict hp).injective.ne ne.symm))

def minimum (hn : 0 < n) (d : Fin n → ℕ) : ℕ :=
  canonical ((List.ofFn d).minOn coord (by simp [hn.ne']))

private theorem minimum_spec (hn : 0 < n) (d : Fin n → ℕ) (hf : ∀ i, finite (d i)) :
    let c := minimum hn d
    (∀ i, decode c ≤ decode (d i)) ∧ (∃ i, decode (d i) = decode c) ∧
    rounds (decode c) c := by
  let m := (List.ofFn d).minOn coord (by simp [hn.ne'])
  have hm : m ∈ List.ofFn d := List.minOn_mem
  obtain ⟨i, hi⟩ := List.mem_ofFn.mp hm
  obtain ⟨eq, hr⟩ := canonical_spec (show finite m from hi ▸ hf i)
  change (∀ j, decode (canonical m) ≤ decode (d j)) ∧
    (∃ j, decode (d j) = decode (canonical m)) ∧ rounds (decode (canonical m)) (canonical m)
  rw [eq]
  refine ⟨fun j ↦ (coord_le _ _).mp ?_, ⟨i, by rw [hi]⟩, hr⟩
  exact List.apply_minOn_le_of_mem (List.mem_ofFn.mpr ⟨j, rfl⟩)

private theorem minimum_eq (hn : 0 < n) (d : Fin n → ℕ) (hf : ∀ i, finite (d i)) :
    decode (minimum hn d) = Endpoint.sampleMin hn (decode ∘ d) := by
  obtain ⟨le, ⟨i, hi⟩, _⟩ := minimum_spec hn d hf
  unfold Endpoint.sampleMin
  apply le_antisymm
  · obtain ⟨j, _, hj⟩ := Finset.mem_image.mp
      (Finset.min'_mem (Finset.univ.image (decode ∘ d))
        ⟨_, Finset.mem_image.mpr ⟨i, Finset.mem_univ _, rfl⟩⟩)
    rw [← hj]
    exact le j
  · rw [← hi]
    exact Finset.min'_le _ _ (Finset.mem_image.mpr ⟨i, Finset.mem_univ _, rfl⟩)

open Generic.ScalarFit (Result)
open Normal.HeldFit (rms rms_correct coord_pos)
open Set


/-- Hold a positive spread and estimate the lower endpoint. -/
def heldSpread (d : Fin n → ℕ) (s : ℕ) : Result :=
  letI : Decidable (finite s) := by unfold finite; infer_instance
  if h : ValidInput d ∧ finite s ∧ 0 < coord s then
    .certified (minimum h.1.1 d) true
  else .invalid

def SpreadCorrect (d : Fin n → ℕ) (s : ℕ) (r : Result) : Prop :=
  let x := decode ∘ d
  let A := {μ | ∀ i, μ ≤ x i}
  let valid := ValidInput d ∧ finite s ∧ 0 < decode s
  match r with
  | .invalid => ¬ valid
  | .certified w ok => valid ∧ ok = true ∧ rounds (decode w) w ∧
      ∀ μ, μ ∈ A ∧ IsMaxOn (fun t ↦ logLik x t (decode s)) A μ ↔ μ = decode w
  | _ => False

theorem heldSpread_correct (d : Fin n → ℕ) (s : ℕ) :
    SpreadCorrect d s (heldSpread d s) := by
  unfold heldSpread
  split
  · rename_i h
    have hs := (coord_pos s).mp h.2.2
    refine ⟨⟨h.1, h.2.1, hs⟩, rfl, (minimum_spec h.1.1 d h.1.2.2).2.2, fun μ ↦ ?_⟩
    rw [minimum_eq h.1.1 d h.1.2.2]
    exact heldScale h.1.1 _ hs μ
  · rename_i h
    exact fun he ↦ h ⟨he.1, he.2.1, (coord_pos s).mpr he.2.2⟩

/-- Hold the lower endpoint, rejecting any observation below it. -/
def heldCenter (d : Fin n → ℕ) (c : ℕ) : Result :=
  letI : Decidable (finite c) := by unfold finite; infer_instance
  if ValidInput d ∧ finite c ∧ ∀ i, coord c ≤ coord (d i) then rms d c
  else .invalid

def CenterCorrect (d : Fin n → ℕ) (c : ℕ) (r : Result) : Prop :=
  let x := decode ∘ d
  let μ := decode c
  let valid := ValidInput d ∧ finite c ∧ ∀ i, μ ≤ x i
  let unique := ∀ σ, σ ∈ Ioi 0 ∧ IsMaxOn (logLik x μ) (Ioi 0) σ ↔ σ = scale x μ
  match r with
  | .invalid => ¬ valid
  | .multiple => False
  | .unbounded => valid ∧ (∀ i, x i = μ) ∧ ¬ BddAbove (logLik x μ '' Ioi 0)
  | .overflow => valid ∧ unique ∧ (cut (stop - 1) : ℝ) * unit ≤ scale x μ
  | .certified w ok => valid ∧ unique ∧ rounds (scale x μ) w ∧ (ok = true ↔ 0 < decode w)

theorem heldCenter_correct (d : Fin n → ℕ) (c : ℕ) :
    CenterCorrect d c (heldCenter d c) := by
  unfold heldCenter
  split
  · rename_i h
    have le (i) := (coord_le c (d i)).mp (h.2.2 i)
    have uniq (hx : ∃ i, decode (d i) ≠ decode c) :=
      heldLocation h.1.1 (x := decode ∘ d) le
        (show ∃ i, decode c < decode (d i) from
          hx.imp fun i hi ↦ (le i).lt_iff_ne'.mpr hi)
    have hr := rms_correct h.1.1 d c
    generalize rms d c = r at hr ⊢
    cases r with
    | invalid | multiple => exact False.elim hr
    | unbounded => exact ⟨⟨h.1, h.2.1, le⟩, hr, heldLocation_unbounded h.1.1 hr⟩
    | overflow => exact ⟨⟨h.1, h.2.1, le⟩, uniq hr.2, hr.1⟩
    | certified w ok => exact ⟨⟨h.1, h.2.1, le⟩, uniq hr.1, hr.2⟩
  · rename_i h
    exact fun he ↦ h ⟨he.1, he.2.1, fun i ↦ (coord_le _ _).mpr (he.2.2 i)⟩

/-- Estimate both the lower endpoint and spread. -/
def fit (d : Fin n → ℕ) : Outcome :=
  if h : ValidInput d then
    let c := minimum h.1 d
    match rms d c with
    | .unbounded => .unbounded
    | .overflow => .overflow
    | .certified s ok => .certified c s ok
    | _ => .invalid
  else .invalid

def Correct (d : Fin n → ℕ) (r : Outcome) : Prop :=
  let x := decode ∘ d
  let ll := fun p : ℝ × ℝ ↦ logLik x p.1 p.2
  let unique := fun μ ↦ ∀ p, p ∈ domain x ∧ IsMaxOn ll (domain x) p ↔ p = (μ, scale x μ)
  match r with
  | .invalid => ¬ ValidInput d
  | .unbounded => ValidInput d ∧ (∀ i j, x i = x j) ∧ ¬ BddAbove (ll '' domain x)
  | .overflow => ValidInput d ∧ ∃ μ, unique μ ∧ (cut (stop - 1) : ℝ) * unit ≤ scale x μ
  | .certified c s ok =>
    ValidInput d ∧ unique (decode c) ∧ rounds (decode c) c ∧ rounds (scale x (decode c)) s ∧
      (ok = true ↔ (decode c, decode s) ∈ domain x)

theorem fit_correct (d : Fin n → ℕ) : Correct d (fit d) := by
  unfold fit
  split
  · rename_i h
    let c := minimum h.1 d
    obtain ⟨le, ⟨j, hj⟩, rc⟩ := minimum_spec h.1 d h.2.2
    have he : decode c = Endpoint.sampleMin h.1 (decode ∘ d) := minimum_eq h.1 d h.2.2
    have uniq (hx : ∃ i, decode (d i) ≠ decode c) (p : ℝ × ℝ) :
        p ∈ domain (decode ∘ d) ∧
        IsMaxOn (fun q ↦ logLik (decode ∘ d) q.1 q.2) (domain (decode ∘ d)) p ↔
        p = (decode c, scale (decode ∘ d) (decode c)) := by
      rw [he]
      obtain ⟨i, hi⟩ := hx
      exact jointMLE h.1 ⟨i, j, fun heq ↦ hi (heq.trans hj)⟩ p
    have hr := rms_correct h.1 d c
    dsimp only
    generalize rms d c = r at hr ⊢
    cases r with
    | invalid | multiple => exact False.elim hr
    | unbounded =>
      have eq (i j) := (hr i).trans (hr j).symm
      exact ⟨h, eq, constant_unbounded h.1 fun ⟨i, j, ne⟩ ↦ ne (eq i j)⟩
    | overflow => exact ⟨h, decode c, uniq hr.2, hr.1⟩
    | certified s ok =>
      exact ⟨h, uniq hr.1, rc, hr.2.1,
        hr.2.2.trans ⟨fun pos ↦ ⟨le, pos⟩, fun hd ↦ hd.2⟩⟩
  · rename_i h
    exact h

end UnivariateML.HalfNormal.WordFit
