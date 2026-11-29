module

public import UnivariateML.Generic.W1Bounds
public import Mathlib.Data.Rat.Floor
public import Mathlib.Data.Rat.BigOperators
public import Mathlib.Algebra.BigOperators.Field

/-! A fixed denominator replay of the logarithm series on [1,2]. -/

@[expose] public section

namespace UnivariateML.CT1FixedLog

open Finset Real Set

def scale : ℕ := 10^12

def grid (x : ℚ) : ℕ := (⌊(x-1)/(x+1)*(scale : ℚ)⌋).toNat

def term (t i : ℕ) : ℕ :=
  (2*t^(2*i+1))/((2*i+1)*scale^(2*i))

def bounds (x : ℚ) : ℚ × ℚ :=
  let g := grid x
  (((∑ i ∈ range 14, term g i : ℕ) : ℚ)/(scale : ℚ),
   ((∑ i ∈ range 14, (term (g+1) i+1 : ℕ)) + 1 : ℕ)/(scale : ℚ))

private theorem grid_ok {x : ℚ} (h : 1 ≤ x) :
    (grid x : ℝ)/(scale:ℝ) ≤ ((x:ℝ)-1)/((x:ℝ)+1) ∧
      ((x:ℝ)-1)/((x:ℝ)+1) ≤ ((grid x : ℝ)+1)/(scale:ℝ) := by
  let t : ℚ := (x-1)/(x+1)
  have htn : 0 ≤ t := div_nonneg (sub_nonneg.mpr h) (by linarith)
  have hN : 0 ≤ ⌊t*(scale : ℚ)⌋ := Int.floor_nonneg.mpr (by positivity)
  have he : (grid x : ℚ) = (⌊t*(scale : ℚ)⌋ : ℚ) := by
    change ((⌊t*(scale : ℚ)⌋).toNat : ℚ) = (⌊t*(scale : ℚ)⌋ : ℚ)
    calc
      _ = (((⌊t*(scale : ℚ)⌋).toNat : ℤ) : ℚ) := (Int.cast_natCast _).symm
      _ = _ := congrArg (fun i : ℤ ↦ (i : ℚ)) (Int.toNat_of_nonneg hN)
  have lo : (grid x : ℚ) ≤ t*(scale : ℚ) := he.le.trans (Int.floor_le _)
  have hi : t*(scale : ℚ) ≤ (grid x : ℚ)+1 := by
    rw [he]
    exact (Int.lt_floor_add_one _).le
  have hscale : (0 : ℚ) < scale := by norm_num [scale]
  have hL := (div_le_iff₀ hscale).mpr lo
  have hU := (le_div_iff₀ hscale).mpr hi
  dsimp [t] at hL hU
  have hL' := (Rat.cast_le (K := ℝ)).2 hL
  have hU' := (Rat.cast_le (K := ℝ)).2 hU
  push_cast at hL' hU'
  exact ⟨hL',hU'⟩

private theorem term_ok (t i : ℕ) :
    (term t i : ℝ)/(scale:ℝ) ≤
        2*((t : ℝ)/(scale:ℝ))^(2*i+1)/(2*(i:ℝ)+1) ∧
    2*((t : ℝ)/(scale:ℝ))^(2*i+1)/(2*(i:ℝ)+1) ≤
        ((term t i : ℝ)+1)/(scale:ℝ) := by
  let N := 2*t^(2*i+1)
  let D := (2*i+1)*scale^(2*i)
  have hD : 0 < D := by
    unfold D
    exact Nat.mul_pos (by omega) (pow_pos (by norm_num [scale]) _)
  have hK : 0 < (scale:ℝ) := by norm_num [scale]
  have hlo : (N / D : ℕ) * D ≤ N := Nat.div_mul_le_self _ _
  have hhi : N ≤ (N / D + 1) * D := by
    simpa [mul_comm] using (Nat.lt_mul_div_succ (a := N) hD).le
  have hDR : (0 : ℝ) < (D:ℝ) := by exact_mod_cast hD
  have hL : ((N / D : ℕ) : ℝ) ≤ (N:ℝ)/(D:ℝ) :=
    (le_div_iff₀ hDR).mpr (by exact_mod_cast hlo)
  have hU : (N:ℝ)/(D:ℝ) ≤ ((N / D : ℕ) : ℝ)+1 :=
    (div_le_iff₀ hDR).mpr (by exact_mod_cast hhi)
  have he : (N:ℝ)/(D:ℝ)/(scale:ℝ) =
      2*((t:ℝ)/(scale:ℝ))^(2*i+1)/(2*(i:ℝ)+1) := by
    unfold N D
    push_cast
    rw [div_pow,pow_succ (scale:ℝ)]
    field_simp
    <;> ring
  rw [← he]
  exact ⟨div_le_div_of_nonneg_right hL hK.le,div_le_div_of_nonneg_right hU hK.le⟩

theorem bounds_ok {x : ℚ} (h : 1 ≤ x) (h' : x ≤ 2) :
    ((bounds x).1 : ℝ) ≤ log (x:ℝ) ∧ log (x:ℝ) ≤ ((bounds x).2 : ℝ) := by
  let t : ℝ := ((x:ℝ)-1)/((x:ℝ)+1)
  have hX : 1 ≤ (x:ℝ) := by exact_mod_cast h
  have hX' : (x:ℝ) ≤ 2 := by exact_mod_cast h'
  have ht : 0 ≤ t := div_nonneg (sub_nonneg.mpr hX) (by linarith)
  have ht' : t ≤ 1/3 := by
    exact (div_le_iff₀ (by linarith : 0 < (x:ℝ)+1)).mpr (by linarith)
  have ⟨hlo,hhi⟩ := grid_ok h
  change (grid x : ℝ)/(scale:ℝ) ≤ t at hlo
  change t ≤ ((grid x : ℝ)+1)/(scale:ℝ) at hhi
  have hr := W1Bounds.log_mem_Icc hX 14
  have hL i : (term (grid x) i : ℝ)/(scale:ℝ) ≤ 2*(t^(2*i+1)/(2*(i:ℝ)+1)) := by
    have hh := (term_ok (grid x) i).1
    rw [mul_div_assoc] at hh
    exact hh.trans (by
      have hpos : (0:ℝ) < scale := by norm_num [scale]
      gcongr)
  have hU (i : ℕ) : 2*(t^(2*i+1)/(2*(i:ℝ)+1)) ≤
      ((term (grid x+1) i : ℝ)+1)/(scale:ℝ) := by
    have h := (term_ok (grid x+1) i).2
    rw [mul_div_assoc] at h
    push_cast at h
    exact (show _ ≤ _ by gcongr).trans h
  have hT : 2*(t^29/(1-t^2)) ≤ 1/(scale:ℝ) := by
    calc
      _ ≤ 2*((1/3:ℝ)^29/(1-(1/3:ℝ)^2)) := by
        have hx : 0 ≤ t^2 := sq_nonneg _
        have hs : t^2 ≤ (1/3:ℝ)^2 := pow_le_pow_left₀ ht ht' _
        gcongr
      _ ≤ _ := by norm_num [scale]
  have hLS : ((∑ i ∈ range 14, (term (grid x) i : ℝ))/(scale:ℝ)) ≤
      2*(∑ i ∈ range 14, t^(2*i+1)/(2*(i:ℝ)+1)) := by
    simpa only [sum_div,mul_sum] using
      sum_le_sum (s := range 14) (fun i _ ↦ hL i)
  have hUS : 2*(∑ i ∈ range 14, t^(2*i+1)/(2*(i:ℝ)+1)) ≤
      (∑ i ∈ range 14, ((term (grid x+1) i : ℝ)+1))/(scale:ℝ) := by
    simpa only [sum_div,mul_sum] using
      sum_le_sum (s := range 14) (fun i _ ↦ hU i)
  have hr₁ := hr.1
  have hr₂ := hr.2
  push_cast at hr₁ hr₂
  unfold bounds
  push_cast
  constructor
  · exact hLS.trans hr₁
  · rw [add_div]
    linarith only [hr₂,hUS,hT]

end UnivariateML.CT1FixedLog

end
