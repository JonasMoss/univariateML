module

public import Asymptotics.Families.FKMLContactRegularLocScaleScore
public import Asymptotics.Families.FKMLFastDerivative
import Mathlib.Tactic

set_option linter.style.header false

/-! # FKML profile scores when the left shape varies, issue #142

The two profiles preserve the left endpoint by varying location or
scale. At contact they share a common anchored term and have opposite
coefficients for the remaining score.
-/

@[expose] public section
noncomputable section
open Real Set
open Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

def profiled (L : Bool) (t a p : ℝ) :=
  if L then (locationScore a t p-a^2*leftScore a t p)/t
  else scaleScore a t p+a*leftScore a t p

def J (t p : ℝ) :=
  leftScore 1 t p - locationScore 1 t p + t*anchoredScore t p/(1+t)

variable {a t p : ℝ}

theorem profiled_true (ha : 0 < a) (hp : p ∈ Ioo (0:ℝ) 1) :
    profiled true t a p =
      (p^a*(1-a*log p)*locationScore a t p -
        a^2*p^(a-1)*log p*displacement a t p)/t := by
  simp only [profiled,↓reduceIte,leftScore,FKMLMixed.fast_velocity ha hp]
  congr 1
  field_simp
  ring

theorem profiled_false (ha : 0 < a) (hp : p ∈ Ioo (0:ℝ) 1) :
    profiled false t a p =
      (tail t (1-p)+p^a*log p)*locationScore a t p +
        a*p^(a-1)*log p*displacement a t p - 1 := by
  simp only [profiled,Bool.false_eq_true,↓reduceIte,scaleScore,quantile,leftScore,
    FKMLMixed.fast_velocity ha hp,show tail a p = (1-p^a)/a by simp [tail,ha.ne']]
  field_simp
  ring

theorem profiled_true_one (ht : 0 < t) (p : ℝ) :
    profiled true t 1 p = anchoredScore t p/(1+t) - J t p/t := by
  simp only [profiled,↓reduceIte,J]
  field_simp
  ring

theorem profiled_false_one (ht : 0 < t) (p : ℝ) :
    profiled false t 1 p = anchoredScore t p/(1+t) + J t p := by
  simp only [profiled,Bool.false_eq_true,↓reduceIte,J,anchoredScore]
  field_simp
  ring

end Asymptotics.FKMLContact
