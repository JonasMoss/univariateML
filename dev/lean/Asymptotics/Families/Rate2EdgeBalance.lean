module
public import Mathlib.Analysis.SpecialFunctions.Log.Basic
public import Mathlib.Analysis.SpecialFunctions.Pow.Real
public import Mathlib.NumberTheory.Harmonic.EulerMascheroni
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.FieldSimp

set_option linter.style.header false
@[expose] public section
open Real Set
namespace Asymptotics.Rate2EdgeBalance

/-- The two physical edges may have different effective temperatures.
The positive-temperature criterion in the two outward displacements
separates exactly. -/
noncomputable def edge (p A d : ℝ) := -d+p*eulerMascheroniConstant-A*exp (-d/p)

noncomputable def optimalDisplacement (p A : ℝ) := p*log (A/p)

/-- Strict maximization in an edge displacement for every positive
temperature and positive edge sum. -/
theorem edge_unique {p A : ℝ} (hp : 0<p) (hA : 0<A) (d : ℝ) :
    edge p A d≤edge p A (optimalDisplacement p A) ∧
      (edge p A d=edge p A (optimalDisplacement p A) →
        d=optimalDisplacement p A) := by
  let b := optimalDisplacement p A
  have he : A*exp (-b/p)=p := by
    dsimp [b,optimalDisplacement]
    rw [show -(p*log (A/p))/p= -log (A/p) by field_simp [hp.ne']]
    rw [exp_neg,exp_log (div_pos hA hp)]
    field_simp [hp.ne',hA.ne']
  have he' : A*exp (-d/p)=p*exp ((b-d)/p) := by
    rw [show (b-d)/p= -d/p+b/p by ring,exp_add]
    have hb : p*exp (b/p)=A := by
      calc
        p*exp (b/p) = (A*exp (-b/p))*exp (b/p) := congrArg (fun x : ℝ ↦ x*exp (b/p)) he.symm
        _ = A := by rw [mul_assoc,←exp_add,show -b/p+b/p=0 by ring,exp_zero,mul_one]
    calc
      _ = A*exp (-d/p) := rfl
      _ = p*exp (b/p)*exp (-d/p) := by rw [hb]
      _ = _ := by ring
  have hh : edge p A b-edge p A d=p*(exp ((b-d)/p)-1-(b-d)/p) := by
    unfold edge
    rw [he,he']
    field_simp [hp.ne']
    <;> ring
  have h := add_one_le_exp ((b-d)/p)
  constructor
  · have hnon : 0≤p*(exp ((b-d)/p)-1-(b-d)/p) := mul_nonneg hp.le (by linarith)
    linarith
  · intro hEq
    by_contra hne
    have hz : (b-d)/p≠0 := div_ne_zero (sub_ne_zero.mpr (Ne.symm hne)) hp.ne'
    have hstrict := add_one_lt_exp hz
    have hpos : 0<p*(exp ((b-d)/p)-1-(b-d)/p) := mul_pos hp (by linarith)
    linarith

theorem edge_profile {p A : ℝ} (hp : 0<p) (hA : 0<A) :
    edge p A (optimalDisplacement p A)=
      p*(eulerMascheroniConstant-1+log p-log A) := by
  unfold edge optimalDisplacement
  rw [show -(p*log (A/p))/p= -log (A/p) by field_simp [hp.ne'],
    exp_neg,exp_log (div_pos hA hp),log_div hA.ne' hp.ne']
  field_simp [hp.ne',hA.ne']
  <;> ring

#print axioms edge_unique
#print axioms edge_profile
end Asymptotics.Rate2EdgeBalance
