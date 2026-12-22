module

public import UnivariateML.Family.PortableExact
public import UnivariateML.Family.StudentScaleCheck
public import UnivariateML.Family.StudentHalf
public import UnivariateML.Family.FatigueSearch
public import UnivariateML.Family.WeibullCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Rational U1 searches from original binary64 words

The held center and shape enter the score as exact rationals. A free
half-law threshold uses the canonical minimum word, including at zero.
Birnbaum–Saunders excesses are differences of rationals.

## Deviations
The typed results below cover the mathematical searches on admissible
samples. String dispatch, status rendering, resource limits, parsing and
the compiled producer are outside the proofs.
-/

@[expose] public section

namespace UnivariateML.PortableRational

open Generic.Binary64
open Weibull.Check (rational cast_rational)
open HalfNormal.WordFit (minimum minimum_spec)
open PortableExact (flag)
open Set

variable {n : ℕ}

def ok (w : ℕ) := decide (w < 2 ^ 64 ∧ mag w < stop)

def student (x : Fin n → ℕ) (c : ℕ) (v : ℚ) (half sd pair : Bool) : String :=
  let y := rational ∘ x
  let m := rational c
  if !ok c || v ≤ 0 || (sd && v ≤ 2) || (half && decide (∃ i, y i < m)) then
    "invalid"
  else
    match TDist.Check.fit y m v (if sd then v - 2 else v) with
    | .unbounded => "unbounded"
    | .unattained => "unattained"
    | .rounded none => "overflow"
    | .rounded (some w) =>
      let startText := if pair then s!"ok {c}" else "ok"
      s!"{startText} {w} {flag (w != 0)}"

def excess (x : Fin n → ℕ) (c : ℕ) := fun i ↦ rational (x i) - rational c

def fatigue (x : Fin n → ℕ) (c : ℕ) : String :=
  let t := excess x c
  if !ok c || decide (∃ i, t i ≤ 0) then "invalid"
  else if ∀ i j, t i = t j then "unbounded"
  else
    match Fatigue.Search.fit t with
    | (some a, some b) => s!"ok {a} {b} {flag (a != 0 && b != 0)}"
    | _ => "overflow"

/-- Match the precise hold count before checking any statistical outcome. -/
def run (family : String) (x : Fin n → ℕ) (holds : List ℕ) : Option String := do
  let kind ← match family, holds with
    | "cauchy_scale", [c] => some (fun _ : 0 < n ↦ student x c 1 false false false)
    | "hcauchy_scale", [c] => some (fun _ : 0 < n ↦ student x c 1 true false false)
    | "hcauchy", [] => some (fun h : 0 < n ↦ student x (minimum h x) 1 true false true)
    | "lst_scale", [c, v] => some (fun _ : 0 < n ↦ student x c (rational v) false false false)
    | "std_sd", [c, v] => some (fun _ : 0 < n ↦ student x c (rational v) false true false)
    | "ht_scale", [c, v] => some (fun _ : 0 < n ↦ student x c (rational v) true false false)
    | "ht", [v] => some (fun h : 0 < n ↦ student x (minimum h x) (rational v) true false true)
    | "fatigue", [c] => some (fun _ : 0 < n ↦ fatigue x c)
    | _, _ => none
  if hn : 0 < n then
    if holds.all ok && decide (∀ i, ok (x i) = true) then return kind hn
    else return "invalid"
  else return "invalid"

theorem excess_cast (x : Fin n → ℕ) (c : ℕ) (i : Fin n) :
    (excess x c i : ℝ) = decode (x i) - decode c := by
  rw [excess, Rat.cast_sub, cast_rational, cast_rational]

theorem fatigue_correct (hn : 0 < n) {x : Fin n → ℕ} {c : ℕ}
    (hx : ∀ i, decode c < decode (x i)) (hd : ∃ i j, decode (x i) ≠ decode (x j)) :
    let t := fun i ↦ decode (x i) - decode c
    let L := fun q : ℝ × ℝ ↦ Fatigue.logLik t q.2 q.1
    let out := Fatigue.Search.fit (excess x c)
    ∃ p ∈ Fatigue.domain, IsMaxOn L Fatigue.domain p ∧
      (∀ q ∈ Fatigue.domain, IsMaxOn L Fatigue.domain q → q = p) ∧
      Fatigue.Search.Correct out.1 p.2 ∧ Fatigue.Search.Correct out.2 p.1 := by
  have ht (i) : 0 < excess x c i := Rat.cast_pos (K := ℝ) |>.mp
    (by rw [excess_cast]; exact sub_pos.mpr (hx i))
  obtain ⟨i, j, hij⟩ := hd
  have hne : excess x c i ≠ excess x c j := by
    intro he
    have he' := congrArg (fun q : ℚ ↦ (q : ℝ)) he
    simp only [excess_cast, sub_left_inj] at he'
    exact hij he'
  simpa only [excess_cast] using Fatigue.Search.fit_correct hn ht ⟨i, j, hne⟩

theorem ordinary {x : Fin n → ℕ} {c : ℕ} {v : ℚ} (hv : 0 < v)
    (he : 0 < TDist.Check.boundary (rational ∘ x) (rational c) v) :
    TDist.Check.Solves (TDist.Check.fit (rational ∘ x) (rational c) v v)
      (TDist.logLik (decode ∘ x) (decode c) v) := by
  have hd : TDist.Check.data (rational ∘ x) = decode ∘ x := funext fun i ↦ cast_rational _
  rw [← hd, ← cast_rational c]
  exact TDist.Check.ordinary hv he

theorem standardized {x : Fin n → ℕ} {c : ℕ} {v : ℚ} (hv : 2 < v)
    (he : 0 < TDist.Check.boundary (rational ∘ x) (rational c) v) :
    TDist.Check.Solves (TDist.Check.fit (rational ∘ x) (rational c) v (v - 2))
      (TDist.stdLogLik (decode ∘ x) (decode c) v) := by
  have hd : TDist.Check.data (rational ∘ x) = decode ∘ x := funext fun i ↦ cast_rational _
  rw [← hd, ← cast_rational c]
  exact TDist.Check.standardized hv he

/-- At a free threshold, both reported words belong to the same optimum. -/
theorem half_joint (hn : 0 < n) {x : Fin n → ℕ} (hf : ∀ i, finite (x i))
    {v : ℚ} (hv : 0 < v)
    (he : 0 < TDist.Check.boundary (rational ∘ x) (rational (minimum hn x)) v) :
    let y := decode ∘ x
    let c := minimum hn x
    let D := {p : ℝ × ℝ | (∀ j, p.1 ≤ y j) ∧ 0 < p.2}
    let L := fun p : ℝ × ℝ ↦ SkewLSHalfT.logLik y p.1 v p.2
    ∃ p ∈ D, IsMaxOn L D p ∧ (∀ q ∈ D, IsMaxOn L D q → q = p) ∧
      rounds p.1 c ∧ TDist.Check.Correct (TDist.Check.fit (rational ∘ x) (rational c) v v) p.2 := by
  intro y c D L
  obtain ⟨hl, ⟨i, hi⟩, hr⟩ := minimum_spec hn x hf
  have hm : ∀ j, y i ≤ y j := fun j ↦ hi.trans_le (hl j)
  have hν : 0 < (v : ℝ) := Rat.cast_pos.mpr hv
  have hE : 0 < TDist.exponent y (y i) v := by
    have H := (Rat.cast_pos (K := ℝ)).mpr he
    rw [TDist.Check.boundary_cast, cast_rational] at H
    have hd : TDist.Check.data (rational ∘ x) = y := funext fun j ↦ cast_rational _
    rw [hd, ← hi] at H
    exact H
  obtain ⟨p, ⟨hp, hmax⟩, hu⟩ := (SkewLSHalfT.held_shape y hν hm).mpr hE
  have hfix : IsMaxOn (fun a ↦ SkewLSHalfT.likelihood y a v p.2)
      {a | ∀ j, a ≤ y j} p.1 := by
    intro a ha
    have h := hmax (show (a, p.2) ∈ D from ⟨ha, hp.2⟩)
    exact mul_le_mul_of_nonneg_left (Real.exp_le_exp.mpr (le_of_add_le_add_right h))
      (by positivity)
  obtain ⟨j, hj, hcrit⟩ := StudentHalf.held_shape_scale_endpoint y hn hν hp.2
  have hc : p.1 = decode c :=
    ((hcrit p.1).mp ⟨hp.1, hfix⟩).trans ((le_antisymm (hj i) (hm j)).trans hi)
  obtain ⟨s, _, _, hs, hout⟩ := ordinary hv he
  have hs' : p.2 = s := by
    apply hs _ hp.2
    intro t ht
    have H := hmax (show (p.1, t) ∈ D from ⟨hp.1, ht⟩)
    rw [← show p.1 = decode (minimum hn x) from hc]
    exact le_of_add_le_add_right H
  exact ⟨p, hp, hmax, fun q hq h ↦ hu q ⟨hq, h⟩, hc.symm ▸ hr, hs'.symm ▸ hout⟩

/-- Equality belongs to the half-law support. The threshold comparison uses
the original input words even when their signs of zero differ. -/
theorem support {x : Fin n → ℕ} {c : ℕ} :
    (¬ ∃ i, rational (x i) < rational c) ↔ ∀ i, decode c ≤ decode (x i) := by
  simp only [not_exists, not_lt]
  exact forall_congr' fun i ↦ by rw [← cast_rational, ← cast_rational, Rat.cast_le]

theorem boundary {x : Fin n → ℕ} {c : ℕ} {v : ℚ} :
    (TDist.Check.boundary (rational ∘ x) (rational c) v : ℝ) =
      TDist.exponent (decode ∘ x) (decode c) v := by
  have hd : TDist.Check.data (rational ∘ x) = decode ∘ x := funext fun i ↦ cast_rational _
  rw [TDist.Check.boundary_cast, hd, cast_rational]

/-- On compatible data the half-law log likelihood differs from the
ordinary log likelihood by a term independent of the scale. -/
theorem half_held {x : Fin n → ℕ} {c : ℕ} {v : ℚ} (hv : 0 < v)
    (h : ¬ ∃ i, rational (x i) < rational c)
    (he : 0 < TDist.Check.boundary (rational ∘ x) (rational c) v) :
    (∀ i, decode c ≤ decode (x i)) ∧
    TDist.Check.Solves (TDist.Check.fit (rational ∘ x) (rational c) v v)
      (SkewLSHalfT.logLik (decode ∘ x) (decode c) v) := by
  obtain ⟨s, hs, hm, hu, hr⟩ := ordinary hv he
  refine ⟨support.mp h, s, hs, ?_, ?_, hr⟩
  · exact fun t ht ↦ add_le_add_left (hm ht) _
  · intro t ht ht'
    exact hu t ht (fun u h' ↦ le_of_add_le_add_right (ht' h'))

end UnivariateML.PortableRational
