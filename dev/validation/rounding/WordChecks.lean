import UnivariateML.Family.FatigueSearch
import UnivariateML.Generic.Binary64Search
import UnivariateML.Generic.FixedMagnitude
import UnivariateML.Generic.FixedProduct

/- Executable regression checks, separate from the axiom audit. -/
open UnivariateML.Generic.Binary64
open UnivariateML.Generic.FixedMagnitude

private def searchAt (k : ℕ) (negative : Bool := false) :=
  Search.result (fun c ↦ compare k c) negative

-- Exact zero, ties with each parity, and a signed underflow.
#guard searchAt 0 == some 0
#guard searchAt 1 == some 0
#guard searchAt 1 true == some (2 ^ 63)
#guard searchAt 3 == some 2
#guard searchAt 5 == some 2
-- Last subnormal, the transition at 1 and the last finite word.
#guard searchAt (cut (2 ^ 52 - 1)) == some (2 ^ 52)
#guard searchAt (cut (1023 * 2 ^ 52 - 1)) == some (1023 * 2 ^ 52)
#guard searchAt (cut (stop - 1) - 1) == some (stop - 1)
#guard searchAt (cut (stop - 1)) == none

-- Carry and borrow through two full words, including exact cancellation.
#guard addAt 0 1 [base - 1, base - 1, 0] == [0, 0, 1]
#guard pending 0 1 [base - 1, base - 1] == 1
#guard deposit 63 3 [0, 0] == [2 ^ 63, 1]
#guard subtractWords [0, 0, 1] [1, 0, 0] 0 == ([base - 1, base - 1, 0], 0)
#guard subtractWords [0, 1] [0, 1] 0 == ([0, 0], 0)

open UnivariateML.Generic.FixedProduct

-- All four half-word products contribute. The two-word square is (base² - 1)².
#guard product (base - 1) (base - 1) == (1, base - 2)
#guard multiply 4 [base - 1, base - 1] [base - 1, base - 1] == [1, 0, base - 2, base - 1]

-- Equal counts at two levels give the geometric mean scale.
#guard UnivariateML.Fatigue.Search.fit ![1, 16] ==
  (some 0x3ff8000000000000, some 0x4010000000000000)

-- Scale 3 * (1 + 2^-52) is exactly halfway, the larger word is even.
#guard (UnivariateML.Fatigue.Search.fit ![1 + 1 / 2^52, 9 * (1 + 1 / 2^52)]).2 ==
  some 0x4008000000000002
