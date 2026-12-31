module

public import UnivariateML.Family.GammaRatioCheck
import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Gamma-dependent constants of three skew families

## Deviations

These are standalone rounding results for positive constants at rational
shape inputs. They do not certify a fitted parameter or permit replacing
a real intermediate by its rounded word in a downstream proof.
-/

@[expose] public section

namespace UnivariateML.SkewGammaCheck
open Generic.ArbReplay Generic.RationalExp Generic.Binary64 Real
open GammaRatioCheck (Witness Valid value)

structure CutsProof where
  l : LogBall
  r : LogBall

def Inside (b : Box) (w : ℕ) (c : CutsProof) :=
  0 < w ∧ w < stop ∧ c.l.Valid (edge (w-1)) ∧ c.r.Valid (edge w) ∧
  c.l.value.hi < b.lo ∧ b.hi < c.r.value.lo

variable {b : Box} {w : ℕ} {c : CutsProof} {p : ℚ} {a d : Witness} {g : LogBall}

instance : Decidable (Inside b w c) := by unfold Inside; infer_instance

theorem Inside.sound {t : ℝ} (h : Inside b w c) (ht : 0 < t) (hb : b.Has (log t)) :
    rounds t w := by
  obtain ⟨hw,fin,l,r,lo,hi⟩ := h
  have lt := (Real.log_lt_log_iff (Rat.cast_pos.mpr l.1) ht).mp
    ((LogBall.sound l).2.trans_lt ((Rat.cast_lt.mpr lo).trans_le hb.1))
  have gt := (Real.log_lt_log_iff ht (Rat.cast_pos.mpr r.1)).mp
    (hb.2.trans_lt ((Rat.cast_lt.mpr hi).trans_le (LogBall.sound r).1))
  have bit := fin.trans (show stop < 2^63 by decide)
  have em : mag w = w := Nat.mod_eq_of_lt bit
  refine ⟨⟨bit.trans (by decide),em.symm ▸ fin⟩,iff_of_true bit ht.le,?_⟩
  rw [em,abs_of_pos ht]
  apply cell_nearest unit_pos
  have eq (k) : (edge k : ℝ) = (cut k : ℝ) * unit := by simp [edge,unit]
  rw [eq] at lt gt
  exact ⟨Or.inl (by rw [lower,ite_eq_right hw.ne']; exact lt),Or.inl gt⟩

private theorem half (h : Valid (1 / 2) 1 d) :
    (value (1 / 2) 1 d).Has (-log (√π)) := by
  have t := h.sound
  rw [Rat.cast_one,Rat.cast_div,Rat.cast_one,Rat.cast_ofNat,Gamma_one,
    Gamma_one_half_eq,one_div (√π),Real.log_inv] at t
  exact t

def SGED (p : ℚ) (a d : Witness) (w : ℕ) (c : CutsProof) :=
  let u := value (1/p) (2/p) a
  let v := value (2/p) (3/p) d
  0 < p ∧ Valid (1/p) (2/p) a ∧ Valid (2/p) (3/p) d ∧
    Inside ⟨(u.lo-v.hi)/2,(u.hi-v.lo)/2⟩ w c

instance : Decidable (SGED p a d w c) := by unfold SGED; infer_instance

theorem SGED.sound (h : SGED p a d w c) :
    rounds (Gamma (2/(p:ℝ)) / √(Gamma (1/(p:ℝ))*Gamma (3/(p:ℝ)))) w := by
  obtain ⟨hp,ha,hd,ok⟩ := h
  have pos : (0:ℝ) < p := Rat.cast_pos.mpr hp
  have x := Gamma_pos_of_pos (show (0:ℝ) < 1/(p:ℝ) by positivity)
  have y := Gamma_pos_of_pos (show (0:ℝ) < 2/(p:ℝ) by positivity)
  have z := Gamma_pos_of_pos (show (0:ℝ) < 3/(p:ℝ) by positivity)
  have r := Real.sqrt_pos.mpr (mul_pos x z)
  apply ok.sound (div_pos y r)
  have u := ha.sound
  have v := hd.sound
  simp only [Rat.cast_div,Rat.cast_one,Rat.cast_ofNat,Real.log_div y.ne' x.ne',
    Real.log_div z.ne' y.ne'] at u v
  rw [Real.log_div y.ne' r.ne',Real.log_sqrt (mul_pos x z).le,Real.log_mul x.ne' z.ne']
  unfold Box.Has
  simp only [Set.mem_Icc,Rat.cast_div,Rat.cast_sub,Rat.cast_ofNat]
  constructor <;> linarith only [u.1,u.2,v.1,v.2]

def ST (p : ℚ) (a d : Witness) (w : ℕ) (c : CutsProof) :=
  let u := value ((p+1)/2) ((p+2)/2) a
  let v := value (1 / 2) 1 d
  0 < p ∧ Valid ((p+1)/2) ((p+2)/2) a ∧ Valid (1 / 2) 1 d ∧
    Inside ⟨u.lo+v.lo,u.hi+v.hi⟩ w c

instance : Decidable (ST p a d w c) := by unfold ST; infer_instance

theorem ST.sound (h : ST p a d w c) :
    rounds (Gamma (((p:ℝ)+2)/2) / (Gamma (((p:ℝ)+1)/2)*√π)) w := by
  obtain ⟨hp,ha,hd,ok⟩ := h
  have pos : (0:ℝ) < p := Rat.cast_pos.mpr hp
  have x := Gamma_pos_of_pos (show (0:ℝ) < ((p:ℝ)+1)/2 by positivity)
  have y := Gamma_pos_of_pos (show (0:ℝ) < ((p:ℝ)+2)/2 by positivity)
  have z := Real.sqrt_pos.mpr pi_pos
  apply ok.sound (div_pos y (mul_pos x z))
  have u := ha.sound
  have v := half hd
  simp only [Rat.cast_div,Rat.cast_add,Rat.cast_one,Rat.cast_ofNat,Real.log_div y.ne' x.ne'] at u
  rw [Real.log_div y.ne' (mul_pos x z).ne',Real.log_mul x.ne' z.ne']
  unfold Box.Has
  simp only [Set.mem_Icc,Rat.cast_add]
  constructor <;> linarith only [u.1,u.2,v.1,v.2]

def SSTD (p : ℚ) (a d : Witness) (g : LogBall) (w : ℕ) (c : CutsProof) :=
  let u := value ((p-1)/2) (p/2) a
  let v := value (1 / 2) 1 d
  2 < p ∧ Valid ((p-1)/2) (p/2) a ∧ Valid (1 / 2) 1 d ∧ g.Valid (p-2) ∧
    Inside ⟨v.lo-u.hi+g.value.lo/2,v.hi-u.lo+g.value.hi/2⟩ w c

instance : Decidable (SSTD p a d g w c) := by unfold SSTD; infer_instance

theorem SSTD.sound (h : SSTD p a d g w c) :
    rounds (Gamma (((p:ℝ)-1)/2) / Gamma ((p:ℝ)/2) * √(((p:ℝ)-2)/π)) w := by
  obtain ⟨hp,ha,hd,hg,ok⟩ := h
  have pos : (2:ℝ) < p := by exact_mod_cast hp
  have x := Gamma_pos_of_pos (show (0:ℝ) < ((p:ℝ)-1)/2 by linarith)
  have y := Gamma_pos_of_pos (show (0:ℝ) < (p:ℝ)/2 by linarith)
  have z := div_pos (sub_pos.mpr pos) pi_pos
  have r := Real.sqrt_pos.mpr z
  apply ok.sound (mul_pos (div_pos x y) r)
  have u := ha.sound
  have v := half hd
  have t := LogBall.sound hg
  simp only [Rat.cast_div,Rat.cast_sub,Rat.cast_one,Rat.cast_ofNat,Real.log_div y.ne' x.ne'] at u t
  rw [Real.log_mul (div_pos x y).ne' r.ne',Real.log_div x.ne' y.ne',
    Real.log_sqrt z.le,Real.log_div (sub_pos.mpr pos).ne' pi_pos.ne']
  rw [Real.log_sqrt pi_pos.le] at v
  unfold Box.Has
  simp only [Set.mem_Icc,Rat.cast_add,Rat.cast_sub,Rat.cast_div,Rat.cast_ofNat]
  constructor <;> linarith only [u.1,u.2,v.1,v.2,t.1,t.2]

end UnivariateML.SkewGammaCheck
