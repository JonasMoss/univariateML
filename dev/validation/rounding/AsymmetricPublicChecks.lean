import UnivariateML.Family.AsymmetricGap
import UnivariateML.Family.AsymmetricLogisticPublic

open UnivariateML Generic.RationalExp Logistic.Bounds Logistic.Check AsymmetricLogistic.Public

-- The two excesses 1/2 and 2, with positive and negative log locations.
private def pair : Fin 2 → ℕ := ![0x3fe0000000000000, 0x4000000000000000]
private def shifted : Fin 2 → ℕ := ![0x3ff8000000000000, 0x4008000000000000]

private def box (a b : ℚ) : Box := ⟨(a - b)/10^22, (a + b)/10^22⟩

private def z : Fin 2 → Box :=
  ![box (-6931471805599453094172) 1, box 6931471805599453094172 1]

private def powerBox (t : Box) : Box :=
  ⟨(bounds 4 24 t.lo).lo, (bounds 4 24 t.hi).hi⟩

private def face (c k : Box) (i : Fin 2) := powerBox (product k (diff (z i) c))

private def rect (rev : Bool) : Witness 2 :=
  let a : ℚ := 5250855150996819003559
  let c := box (if rev then -a else a) 1000
  let k := box 19425137226720594678930 3000
  ⟨c, k, face (pointBox c.lo) k, face (pointBox c.hi) k,
    face c (pointBox k.lo), face c (pointBox k.hi)⟩

private def test (f : Model) (xs : Fin 2 → ℕ) (rev := false)
    (power := 0x3fff148944ee85fa) (scale := 0x3ffb0cb62a6ff95e) : Bool :=
  decide (Accept 4 24 f xs z (rect rev) (powerBox (rect rev).c) power scale)

#guard test (.gb2 2 1) pair
#guard test (.fpareto 2 1 1) shifted
#guard test (.burr 2) pair
#guard test (.pareto4 2 1) shifted
#guard test (.invburr 2) pair true (scale := 0x3fe2ed9b6e7bcd9f)
#guard !(test (.gb2 1 2) pair)
#guard !(test (.fpareto 2 1 0) shifted)
#guard !(test (.burr 2) pair (power := 0x3fff148944ee85fb))
#guard !(test (.burr 2) pair (scale := 0x3ffb0cb62a6ff95d))

-- Both endpoints of every paired sum must fit, including log uncertainty.
open UnivariateML.AsymmetricLogistic.Check in
#guard paired z (box 0 1)
open UnivariateML.AsymmetricLogistic.Check in
#guard !(paired z (box 1 1))
open UnivariateML.AsymmetricLogistic.Check in
#guard !(paired z (box (-1) 1))
open UnivariateML.AsymmetricLogistic.Check in
#guard !(paired ![z 0, z 0, z 1] (box 0 1))

#guard decide (InvalidExcess (.fpareto 2 1 (3/2)) shifted)
#guard decide (InvalidExcess (.pareto4 2 (3/2)) shifted)
#guard !(decide (InvalidExcess (.pareto4 2 1) shifted))
#guard !(decide (InvalidExcess (.pareto4 0 2) shifted))

-- Retain the old saturated range and strengthen both tails beyond it.
open UnivariateML.AsymmetricLogistic
#guard Tail.cutoff ⟨1500, 1700⟩ == 2048
#guard Tail.cutoff ⟨-1700, -1600⟩ == 2304
#guard decide (Tail.Valid ⟨1500, 1700⟩ ⟨4097, ⟨0, 0⟩⟩)
#guard decide (Tail.Valid ⟨-1700, -1600⟩ ⟨-4097, ⟨0, 0⟩⟩)
#guard !(decide (Tail.Valid ⟨1400, 1700⟩ ⟨4097, ⟨0, 0⟩⟩))

-- One correction covers a near tie plus a distant term. Two near ties
-- exceed the same budget, even though every argument is saturated.
private def gap (outer : ℚ) : Fin 4 → Box :=
  ![pointBox (-4000), pointBox (-2000), pointBox (2000 + 1/10^18), pointBox outer]
#guard decide (Gap.Test 1 1 (gap (10^9)))
#guard !(decide (Gap.Test 1 1 (gap 2001)))

-- One negative and two positive terms balance at a 1:2 shape ratio.
private def third : Fin 3 → Box :=
  ![pointBox (-2000), pointBox 2001, pointBox 4000]
#guard decide (Gap.Test 1 2 third)
#guard !(decide (Gap.Test 2 1 third))

-- With two near ties on the right both corrections on the left matter.
private def repeated (other gap : ℚ) : Fin 4 → Box :=
  ![pointBox (-2000), pointBox other, pointBox (2000+gap), pointBox (2000+gap)]
#guard decide (Gap.Test 1 1 (repeated (-2000) (1/2)))
#guard !(decide (Gap.Test 1 1 (repeated (-4000) (1/2))))
-- At gap one the sharper estimate proves that even one term suffices.
#guard decide (Gap.Test 1 1 (repeated (-4000) 1))

-- Two negative corrections can dominate one slightly larger positive
-- correction up to the log 2 threshold, even when the gap is negative.
private def uneven (g : ℚ) : Fin 4 → Box :=
  ![pointBox (-2000), pointBox (-2000), pointBox (2000-g), pointBox (10^9)]
#guard decide (Gap.Test 1 1 (uneven (69/100)))
#guard !(decide (Gap.Test 1 1 (uneven (70/100))))
