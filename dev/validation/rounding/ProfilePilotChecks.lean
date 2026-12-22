import UnivariateML.Family.AsymmetricLogisticCheck
import UnivariateML.Family.GompertzCheck

open UnivariateML Generic.RationalExp Logistic.Bounds Logistic.Check

-- Assemble all four exponential enclosures from the transformed sample.
private def x : Fin 2 → Box := ![pointBox (-1), pointBox 1]
private def faces (c k : Box) (i : Fin 2) : Box :=
  let t := product k (diff (x i) c)
  ⟨(bounds 4 12 t.lo).lo, (bounds 4 12 t.hi).hi⟩

private def rect : Witness 2 :=
  let c : Box := ⟨75/100, 765/1000⟩
  let k : Box := ⟨133/100, 136/100⟩
  ⟨c, k, faces (pointBox c.lo) k, faces (pointBox c.hi) k,
    faces c (pointBox k.lo), faces c (pointBox k.hi)⟩

#guard decide (AsymmetricLogistic.Check.Accept 4 12 2 1 x rect)
#guard !decide (AsymmetricLogistic.Check.Accept 4 12 1 2 x rect)

-- Bracket the growth rate for [1, 2]. Check both words and reject a one-ulp mutation.
#guard decide (Gompertz.Check.Interior ![1, 2])
#guard !decide (Gompertz.Check.Interior ![0, 1, 1, 4])
private def checkG (a b : ℕ) : Bool := decide (Gompertz.Check.Accept 8 24 ![1, 2]
  (225346694426565227683/10^20) (225346694426565227684/10^20) a b)
#guard checkG 0x3fa781ce52e1adc1 0x40020719ad61e77d
#guard !(checkG 0x3fa781ce52e1adc2 0x40020719ad61e77d)
#guard !(checkG 0x3fa781ce52e1adc1 0x40020719ad61e77c)
