module

public import Asymptotics.Families.ZipfMandelbrotRecovery
public import Asymptotics.Families.ZipfMandelbrotProfile
public import Asymptotics.Basic.FiniteSmooth

set_option linter.style.header false

/-!
# Regular information for the finite Zipf–Mandelbrot model with unknown shift

Adjacent log odds separate power and shift derivatives on three ranks.
With known nonzero power a single log odds suffices.

## Deviations

The endpoint is the true finite support size in these information calculations.
The shift is unidentifiable at power zero. The unrestricted two-rank case has
only one identifiable coordinate, treated in the profile module.
-/

@[expose] public section

open Set Filter Topology MeasureTheory Real UnivariateML.ZipfMandelbrot
open Asymptotics.FiniteSmooth

namespace Asymptotics.ZipfMandelbrot.Exponent

noncomputable section

local notation "V" => EuclideanSpace ℝ (Fin 1)
local notation "W" => EuclideanSpace ℝ (Fin 2)
variable {d r : ℕ} {v : ℝ} {s : V}
local notation "E" => EuclideanSpace ℝ (Fin d)

def logMass (a b : E → ℝ) (x : Fin (r + 1)) (q : E) :=
  log (prob r (a q) (b q) x)

theorem smooth_mass {a b : E → ℝ} (ha : ContDiff ℝ 2 a) (hb : ContDiff ℝ 2 b)
    (x : Fin (r + 1)) (q : E) (hq : -1 < b q) :
    ContDiffAt ℝ 2 (logMass a b x) q := by
  have hw (k : ℕ) : ContDiffAt ℝ 2 (fun z ↦ weight (a z) (b z) (k + 1)) q := by
    have hk : (1 : ℝ) ≤ ((k + 1 : ℕ) : ℝ) := by exact_mod_cast Nat.succ_pos k
    exact (ha.contDiffAt.neg.mul
      ((contDiffAt_const.add hb.contDiffAt).log (by dsimp; linarith))).exp
  have hp : ContDiffAt ℝ 2 (fun z ↦ partition (a z) (b z) (r + 1)) q :=
    ContDiffAt.sum (fun k _ ↦ hw k)
  unfold logMass prob mass
  simp only [ite_eq_left (show 0 < x.val + 1 ∧ x.val + 1 ≤ r + 1 from
    ⟨Nat.succ_pos _, x.isLt⟩)]
  exact ((hw x.val).div hp (partition_pos _ _ (Nat.succ_pos _)).ne').log
    (div_pos (exp_pos _) (partition_pos _ _ (Nat.succ_pos _))).ne'

private theorem adjacent (a b : E → ℝ) {k : ℕ} (hk : k + 1 < r + 1) (q : E) :
    logMass a b (⟨k, by omega⟩ : Fin (r + 1)) q - logMass a b (⟨k+1, hk⟩ : Fin (r+1)) q =
      a q * (log (b q + (k + 1 : ℝ) + 1) - log (b q + (k + 1 : ℝ))) := by
  have he (x : Fin (r + 1)) : logMass a b x q =
      -a q * log (((x.val + 1 : ℕ) : ℝ) + b q) - log (partition (a q) (b q) (r + 1)) := by
    rw [logMass, prob, mass, ite_eq_left ⟨Nat.succ_pos _,x.isLt⟩, weight,
      log_div (exp_pos _).ne' (partition_pos _ _ (Nat.succ_pos _)).ne', log_exp]
  rw [he, he]
  push_cast
  ring_nf

theorem adjacent_zero {a b : E → ℝ} (ha : ContDiff ℝ 2 a) (hb : ContDiff ℝ 2 b)
    {q t : E} (hq : -1 < b q)
    (ht : ∀ x : Fin (r + 1), fderiv ℝ (logMass a b x) q t = 0)
    {k : ℕ} (hk : k + 1 < r + 1) :
    let x := b q + (k + 1 : ℝ)
    fderiv ℝ a q t * (x * (x + 1) * (log (x + 1) - log x)) = a q * fderiv ℝ b q t := by
  let x := b q + (k + 1 : ℝ)
  have hx : 0 < x := by dsimp [x]; linarith [Nat.cast_nonneg (α := ℝ) k]
  have hy : 0 < x + 1 := by linarith
  let i : Fin (r + 1) := ⟨k, by omega⟩
  let j : Fin (r + 1) := ⟨k + 1, hk⟩
  have hL (u : Fin (r + 1)) :=
    ((smooth_mass ha hb u q hq).differentiableAt (by norm_num)).hasFDerivAt
  have hleft := (hL i).sub (hL j)
  have hd := ((hb.contDiffAt (x := q)).differentiableAt (by norm_num)).hasFDerivAt.add_const
    (k + 1 : ℝ)
  have hright := ((ha.contDiffAt (x := q)).differentiableAt (by norm_num)).hasFDerivAt.mul
    (((hd.add_const 1).log hy.ne').sub (hd.log hx.ne'))
  have he := congrArg (fun f : E →L[ℝ] ℝ ↦ f t) (hleft.unique
    (hright.congr_of_eventuallyEq (f₁ := logMass a b i - logMass a b j)
      (Eventually.of_forall (adjacent a b hk))))
  change fderiv ℝ (logMass a b i) q t - fderiv ℝ (logMass a b j) q t =
    a q * ((x + 1)⁻¹ * fderiv ℝ b q t - x⁻¹ * fderiv ℝ b q t) +
      (log (x + 1) - log x) * fderiv ℝ a q t at he
  rw [ht, ht, sub_zero] at he
  field_simp at he
  change fderiv ℝ a q t * (x * (x + 1) * (log (x + 1) - log x)) = _
  linarith only [he]

private theorem between {x : ℝ} (hx : 0 < x) :
    x < x * (x + 1) * (log (x + 1) - log x) ∧
      x * (x + 1) * (log (x + 1) - log x) < x + 1 := by
  have hy : 0 < x + 1 := by linarith
  have hu := Real.log_lt_sub_one_of_pos (div_pos hy hx)
    (ne_of_gt ((one_lt_div hx).mpr (by linarith)))
  have hl := Real.log_lt_sub_one_of_pos (div_pos hx hy)
    (ne_of_lt ((div_lt_one hy).mpr (by linarith)))
  rw [log_div hy.ne' hx.ne'] at hu
  rw [log_div hx.ne' hy.ne'] at hl
  field_simp at hu hl
  constructor
  · convert mul_lt_mul_of_pos_left (show 1 < (x + 1) * (log (x + 1) - log x) by
      linarith only [hl]) hx using 1 <;> ring
  · convert mul_lt_mul_of_pos_left (show x * (log (x + 1) - log x) < 1 by
      linarith only [hu]) hy using 1 <;> ring

def pairPoint (s : V) (v : ℝ) (hv : -1 < v) : InteriorPoint W :=
  ⟨{q | -1 < q 1}, isOpen_lt continuous_const (EuclideanSpace.proj 1).continuous,
    !₂[s 0,v], hv⟩

def shiftPoint (v : ℝ) (hv : -1 < v) : InteriorPoint V :=
  ⟨{q | -1 < q 0}, isOpen_lt continuous_const (EuclideanSpace.proj 0).continuous,
    !₂[v], hv⟩

def jointLog (x : Fin (r + 1)) : W → ℝ :=
  logMass (fun q ↦ q 0) (fun q ↦ q 1) x

def shiftLog (s : V) (x : Fin (r + 1)) : V → ℝ :=
  logMass (fun _ ↦ s 0) (fun q ↦ q 0) x

private theorem log_norm (a b : E → ℝ) (q : E) :
    ∑ x : Fin (r + 1), exp (logMass a b x q) = 1 := by
  refine Eq.trans (Finset.sum_congr rfl fun x _ ↦ ?_) (prob_sum r (a q) (b q))
  exact exp_log (mass_pos _ _ x)

private theorem log_law (x : Fin (r + 1)) :
    ((model r v).law s).real {x} = exp (log (prob r (s 0) v x)) := by
  rw [measureReal_def, singleton_mass, ENNReal.toReal_ofReal (mass_pos _ _ x).le,
    prob, exp_log (mass_pos _ _ x)]

theorem joint_regular (hr : 3 ≤ r + 1) (hv : -1 < v) (hs : s 0 ≠ 0) :
    FiniteSmooth.Regular ((model r v).law s) (pairPoint s v hv) jointLog := by
  have ha : ContDiff ℝ 2 (fun q : W ↦ q 0) :=
    (EuclideanSpace.proj 0 : W →L[ℝ] ℝ).contDiff
  have hb : ContDiff ℝ 2 (fun q : W ↦ q 1) :=
    (EuclideanSpace.proj 1 : W →L[ℝ] ℝ).contDiff
  refine ⟨fun x q hq ↦ smooth_mass ha hb x q hq, fun q _ ↦ log_norm _ _ q,
    fun x ↦ log_law x, ?_⟩
  intro t ht
  have hz (k : ℕ) (hk : k + 1 < r + 1) :
      let x := v + (k + 1 : ℝ)
      t 0 * (x * (x + 1) * (log (x + 1) - log x)) = s 0 * t 1 := by
    have he := adjacent_zero ha hb (q := !₂[s 0,v]) (t := t) hv ht hk
    have hf (i : Fin 2) : fderiv ℝ (fun z : W ↦ z i) !₂[s 0,v] t = t i := by
      rw [show fderiv ℝ (fun z : W ↦ z i) !₂[s 0,v] = EuclideanSpace.proj i from
        ((EuclideanSpace.proj i : W →L[ℝ] ℝ).hasFDerivAt (x := !₂[s 0,v])).fderiv]
      rfl
    simpa [hf] using he
  have h₀ := hz 0 (by omega)
  have h₁ := hz 1 (by omega)
  norm_num only [Nat.cast_zero, Nat.cast_one, zero_add] at h₀ h₁
  rw [show v + 2 = v + 1 + 1 by ring] at h₁
  have hlt := ((between (x := v + 1) (by linarith)).2.trans
    (between (x := v + 1 + 1) (by linarith)).1)
  have ht0 := (mul_eq_mul_left_iff.mp (h₀.trans h₁.symm)).resolve_left hlt.ne
  have ht1 := (mul_eq_zero.mp (h₀.symm.trans (by rw [ht0, zero_mul]))).resolve_left hs
  ext i
  fin_cases i
  · exact ht0
  · exact ht1

theorem shift_regular (hr : 2 ≤ r + 1) (hv : -1 < v) (hs : s 0 ≠ 0) :
    FiniteSmooth.Regular ((model r v).law s) (shiftPoint v hv) (shiftLog s) := by
  have ha : ContDiff ℝ 2 (fun _ : V ↦ s 0) := contDiff_const
  have hb : ContDiff ℝ 2 (fun q : V ↦ q 0) :=
    (EuclideanSpace.proj 0 : V →L[ℝ] ℝ).contDiff
  refine ⟨fun x q hq ↦ smooth_mass ha hb x q hq, fun q _ ↦ log_norm _ _ q,
    fun x ↦ log_law x, ?_⟩
  intro t ht
  have he := adjacent_zero ha hb (q := (!₂[v] : V)) (t := t) hv ht (k := 0) (by omega)
  have hf : fderiv ℝ (fun z : V ↦ z 0) (!₂[v] : V) t = t 0 := by
    rw [show fderiv ℝ (fun z : V ↦ z 0) (!₂[v] : V) = EuclideanSpace.proj 0 from
      ((EuclideanSpace.proj 0 : V →L[ℝ] ℝ).hasFDerivAt (x := (!₂[v] : V))).fderiv]
    rfl
  have hh : s 0 * t 0 = 0 := by simpa [hf] using he.symm
  ext i
  fin_cases i
  exact (mul_eq_zero.mp hh).resolve_left hs

end
end Asymptotics.ZipfMandelbrot.Exponent
end
