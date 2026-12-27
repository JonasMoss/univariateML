module

public import UnivariateML.Family.GammaRatioCheck
public import UnivariateML.Family.GEDLossBox
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Public GED standard deviation at arbitrary positive shape

## Deviations

The checker needs a finite positive candidate, exact rational inputs
and strict separation at both cuts. The location can be interval-valued.
-/

@[expose] public section
namespace UnivariateML.GEDScaleCheck

open Generic.ArbReplay Generic.RationalExp Generic.Binary64 Real Set Ged
open GEDKnotCheck (data)

variable {n : ℕ} {p u a : ℚ} {x : Fin n → ℚ} {m : ℝ} {b : Box} {w : ℕ}

structure Witness (n : ℕ) where
  powers : GEDLossBox.Evidence n
  gamma : GammaRatioCheck.Witness
  low : LogBall
  high : LogBall
  leftCut : LogBall
  rightCut : LogBall

def Valid (x : Fin n → ℚ) (p u : ℚ) (b : Box) (w : ℕ) (c : Witness n) :=
  let d := GEDLossBox.loss p c.powers
  let g := GammaRatioCheck.value (1/p) (3/p) c.gamma
  0 < n ∧ 0 < w ∧ w < stop ∧
    c.leftCut.Valid (edge (w-1) / u) ∧ c.rightCut.Valid (edge w / u) ∧
    GEDLossBox.Valid x p u b c.powers ∧
    GammaRatioCheck.Valid (1/p) (3/p) c.gamma ∧
    c.low.Valid d.lo ∧ c.high.Valid d.hi ∧
    c.leftCut.value.hi < g.lo / 2 + c.low.value.lo / p ∧
    g.hi / 2 + c.high.value.hi / p < c.rightCut.value.lo

variable {c : Witness n}

instance : Decidable (Valid x p u b w c) := by unfold Valid; infer_instance

private theorem log_scale {p u m : ℝ} {y : Fin n → ℝ} (hp : 0 < p) (hu : 0 < u)
    (h : 0 < p * residualSum p y m / n / u ^ p) :
    0 < bestScale p y m ∧
    log (bestScale p y m / u) = log (Real.Gamma (3/p) / Real.Gamma (1/p)) / 2 +
      log (p * residualSum p y m / n / u ^ p) / p := by
  have hv := (div_pos_iff_of_pos_right (rpow_pos_of_pos hu p)).mp h
  have hg := div_pos (Gamma_pos_of_pos (show 0 < 3/p by positivity))
    (Gamma_pos_of_pos (show 0 < 1/p by positivity))
  have ha := Real.sqrt_pos.mpr hg
  have ht := rpow_pos_of_pos hv p⁻¹
  unfold bestScale sdFactor
  refine ⟨mul_pos ha ht,?_⟩
  rw [Real.log_div (mul_pos ha ht).ne' hu.ne',Real.log_mul ha.ne' ht.ne',
    Real.log_sqrt hg.le,Real.log_rpow hv,Real.log_div hv.ne' (rpow_pos_of_pos hu p).ne',
    Real.log_rpow hu]
  field_simp
  ring

theorem Valid.sound (ok : Valid x p u b w c) (hm : b.Has m) :
    rounds (bestScale p (data x) m) w := by
  obtain ⟨hn,hw,fin,l,r,powers,gamma,low,high,left,right⟩ := ok
  have hp : 0 < (p : ℝ) := Rat.cast_pos.mpr powers.1
  have hu : 0 < (u : ℝ) := Rat.cast_pos.mpr powers.2.1
  have d := GEDLossBox.sound powers hm
  have pos := (Rat.cast_pos.mpr low.1).trans_le d.1
  obtain ⟨ht,eq⟩ := log_scale hp hu pos
  have g := GammaRatioCheck.Valid.sound gamma
  simp only [Rat.cast_div,Rat.cast_ofNat,Rat.cast_one] at g
  have gl := add_le_add (div_le_div_of_nonneg_right g.1 (by norm_num : (0:ℝ) ≤ 2))
    (div_le_div_of_nonneg_right ((LogBall.sound low).1.trans
      (Real.log_le_log (Rat.cast_pos.mpr low.1) d.1)) hp.le)
  have gh := add_le_add (div_le_div_of_nonneg_right g.2 (by norm_num : (0:ℝ) ≤ 2))
    (div_le_div_of_nonneg_right ((Real.log_le_log pos d.2).trans (LogBall.sound high).2) hp.le)
  have lo := (Rat.cast_lt (K := ℝ)).mpr left
  have hi := (Rat.cast_lt (K := ℝ)).mpr right
  simp only [Rat.cast_add,Rat.cast_div,Rat.cast_ofNat] at lo hi
  have ll := (LogBall.sound l).2.trans_lt ((lo.trans_le gl).trans_eq eq.symm)
  have rr := eq.trans_lt (gh.trans_lt (hi.trans_le (LogBall.sound r).1))
  have lt := (Real.log_lt_log_iff (Rat.cast_pos.mpr l.1) (div_pos ht hu)).mp ll
  have gt := (Real.log_lt_log_iff (div_pos ht hu) (Rat.cast_pos.mpr r.1)).mp rr
  rw [Rat.cast_div] at lt gt
  have bit := fin.trans (show stop < 2^63 by decide)
  have magw : mag w = w := Nat.mod_eq_of_lt bit
  refine ⟨⟨bit.trans (by decide),magw.symm ▸ fin⟩,iff_of_true bit ht.le,?_⟩
  rw [magw,abs_of_pos (show 0 < bestScale p (data x) m from ht)]
  apply cell_nearest unit_pos
  have cut_eq (k) : (edge k : ℝ) = (cut k : ℝ) * unit := by simp [edge,unit]
  rw [cut_eq] at lt gt
  exact ⟨Or.inl (by rw [lower,ite_eq_right hw.ne']; exact (div_lt_div_iff_of_pos_right hu).mp lt),
    Or.inl ((div_lt_div_iff_of_pos_right hu).mp gt)⟩

def Held (x : Fin n → ℚ) (p u a : ℚ) (w : ℕ) (c : Witness n) :=
  (∃ i, x i ≠ a) ∧ Valid x p u ⟨a,a⟩ w c

instance : Decidable (Held x p u a w c) := by unfold Held; infer_instance

theorem Held.correct (ok : Held x p u a w c) :
    rounds (bestScale p (data x) a) w ∧ 0 < bestScale p (data x) a ∧
    ∀ t > 0, IsMaxOn (fun s ↦ logLik p (data x) (a,s)) (Ioi 0) t ↔
      t = bestScale p (data x) a := by
  obtain ⟨⟨i,h⟩,ok⟩ := ok
  exact ⟨ok.sound ⟨le_rfl,le_rfl⟩, heldLocation (Rat.cast_pos.mpr ok.2.2.2.2.2.1.1)
    ok.1 ⟨i,by simpa [data] using h⟩⟩

end UnivariateML.GEDScaleCheck
