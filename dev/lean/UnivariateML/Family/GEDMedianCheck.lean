module

public import UnivariateML.Family.Ged
public import UnivariateML.Generic.ArbReplay
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Shape-one GED in public standard deviation coordinates

## Deviations

Location endpoints are exact rationals. The caller converts binary64 data
and endpoints to rationals. Scale uses strict signs at positive cuts.
-/

@[expose] public section
namespace UnivariateML.GEDMedianCheck
open Set Real Generic.ArbReplay Ged Laplace

variable {n : ℕ} {x : Fin n → ℚ} {a b s : ℚ} {p : Fin n → Fin n} {out : Option ℕ}

def data (x : Fin n → ℚ) (i : Fin n) : ℝ := x i

def Middle (x : Fin n → ℚ) (p : Fin n → Fin n) (a b : ℚ) :=
  ∃ hn : 0 < n, (∀ i j, p i = p j → i = j) ∧
    (∀ i j, i ≤ j → x (p i) ≤ x (p j)) ∧
    x (p ⟨(n-1)/2, by omega⟩) = a ∧ x (p ⟨n/2, by omega⟩) = b

instance : Decidable (Middle x p a b) := by unfold Middle; infer_instance

private theorem middle (ok : Middle x p a b) (hn : 0 < n) :
    lowerMedian (data x) hn = a ∧ upperMedian (data x) hn = b := by
  obtain ⟨_,inj,m,l,h⟩ := ok
  let e := Equiv.ofBijective p (Finite.injective_iff_bijective.mp (show Function.Injective p from
    fun i j ↦ inj i j))
  have eq : data x ∘ e = data x ∘ Tuple.sort (data x) :=
    Tuple.comp_sort_eq_comp_iff_monotone.mpr fun i j le ↦ Rat.cast_le.mpr (m i j le)
  have atRank (i : Fin n) : orderStat (data x) i = x (p i) := congrFun eq.symm i
  simp only [lowerMedian,upperMedian,atRank,l,h,and_self]

theorem Middle.correct (ok : Middle x p a b) (hs : 0 < s) :
    {m | IsMaxOn (fun u ↦ Ged.logLik 1 (data x) (u,s)) univ m} = Icc (a : ℝ) b := by
  have hn := ok.choose
  obtain ⟨l,h⟩ := middle ok hn
  rw [heldScale_one hn _ (Rat.cast_pos.mpr hs),medianSet,l,h]

def deviation (x : Fin n → ℚ) (a : ℚ) := (∑ i, |x i - a|) / n

def Scale (x : Fin n → ℚ) (a : ℚ) (out : Option ℕ) :=
  0 < n ∧ (∃ i, x i ≠ a) ∧ Cuts (fun q ↦
    let z := 2 * deviation x a ^ 2 - q^2
    ⟨z,z⟩) out

instance : Decidable (Scale x a out) := by unfold Scale; infer_instance

theorem Scale.correct (ok : Scale x a out) :
    Result out (bestScale 1 (data x) a) ∧
    ∀ t > 0, IsMaxOn (fun u ↦ Ged.logLik 1 (data x) (a,u)) (Ioi 0) t ↔
      t = bestScale 1 (data x) a := by
  obtain ⟨hn,⟨i,h⟩,cut⟩ := ok
  obtain ⟨pos,opt⟩ := heldLocation one_pos hn
    (show ∃ i, data x i ≠ (a : ℝ) from ⟨i,by simpa [data] using h⟩)
  have sq : bestScale 1 (data x) a ^ 2 = 2 * (deviation x a : ℝ)^2 := by
    rw [bestScale_one,mul_pow,sq_sqrt (by norm_num)]
    simp [deviation,meanAbsDev,data]
  refine ⟨cut.sound pos.le (S := fun q ↦ bestScale 1 (data x) a ^ 2 - q^2) ?_ ?_,opt⟩
  · intro q _
    simp [Generic.RationalExp.Box.Has,sq]
  · intro z hz
    constructor <;> intro hsign <;> nlinarith

theorem joint (ok : Middle x p a b) (scale : Scale x a out) :
    jointMaximizers 1 (data x) = Icc (a : ℝ) b ×ˢ {bestScale 1 (data x) a} ∧
    Result out (bestScale 1 (data x) a) := by
  have hn := scale.1
  obtain ⟨l,h⟩ := middle ok hn
  obtain ⟨i,hi⟩ := scale.2.1
  have nc : LocationScale.Nonconstant (data x) := by
    refine ⟨i,Tuple.sort (data x) ⟨(n-1)/2,by omega⟩,?_⟩
    change data x i ≠ lowerMedian (data x) hn
    rw [l]
    simpa [data] using hi
  rw [joint_one hn nc,medianSet,l,h,bestScale_one]
  exact ⟨rfl,by simpa only [bestScale_one] using (Scale.correct scale).1⟩

end UnivariateML.GEDMedianCheck
