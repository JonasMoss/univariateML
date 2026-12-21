import UnivariateML.Family.StudentScaleCheck

/- Executable regression checks after support and endpoint reduction.
   From dev/lean run lake env lean ../validation/rounding/StudentScaleChecks.lean. -/
open UnivariateML.TDist.Check

private def oneWord : ℕ := 1023 * 2 ^ 52

-- Held location Cauchy. Exact adjacent midpoints, with opposite parity.
#guard fit ![1] (-(2 : ℚ)^(-53 : ℤ)) 1 1 == .rounded (some oneWord)
#guard fit ![1] (-3 / 2^53) 1 1 == .rounded (some (oneWord + 2))

-- Half-Cauchy with a held threshold, then with the threshold at the minimum.
#guard fit ![3, 3] 2 1 1 == .rounded (some oneWord)
#guard fit ![2, 3, 3] 2 1 1 == .rounded (some 0x3fe279a74590331c) -- sqrt(1/3)

-- Held location and shape. Ordinary scale is 1, public SD is sqrt(2).
#guard fit ![-1, 1] 0 4 4 == .rounded (some oneWord)
#guard fit ![-1, 1] 0 4 2 == .rounded (some 0x3ff6a09e667f3bcd)

-- Half-Student with a held threshold, then with a fitted threshold.
#guard fit ![1, 1] 0 (1/2) (1/2) == .rounded (some oneWord)
#guard fit ![1, 3] 1 2 2 == .rounded (some oneWord)

#guard fit ![0, 1] 0 1 1 == .unattained
#guard fit ![0, 0, 1] 0 1 1 == .unbounded
#guard fit ![0, 0] 0 4 2 == .unbounded

private def tiny : ℚ := 1 / 2^1074
private def top : ℚ := 2^1024 - 2^971

-- Underflow, least subnormal, and the overflow midpoint itself.
#guard fit ![0, 0, tiny, tiny, tiny] 0 1 1 == .rounded (some 0)
#guard fit ![0, tiny, tiny] 0 1 1 == .rounded (some 1)
#guard fit ![top] (-(2^970)) 1 1 == .rounded none
