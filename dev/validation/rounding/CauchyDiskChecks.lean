import UnivariateML.Family.CauchyDiskCheck

open UnivariateML.Cauchy.Disk.Check

-- The five levels are -2, -1, 1, 2 and 3. Use the rational Newton proposal
-- from cauchy.py and explicit upper bounds for the two moment lengths.
private def sample : Fin 5 → ℕ :=
  ![0xc000000000000000, 0xbff0000000000000, 0x3ff0000000000000,
    0x4000000000000000, 0x4008000000000000]

private def m : ℚ := 392530054786926334052951338013063444087 / 2^128
private def s : ℚ := 462239882580505692703636387879993862595 / 2^128
private def r : ℚ := 1 / 2^122
private def check (a b : ℕ) (U : ℚ := r) : Bool :=
  decide (Accept sample m s r U 2 a b)

#guard check 0x3ff274e89e587db4 0x3ff5bc029c33a365
#guard !(check 0x3ff274e89e587db5 0x3ff5bc029c33a365)
#guard !(check 0x3ff274e89e587db4 0x3ff5bc029c33a364)
#guard !(check 0x3ff274e89e587db4 0x3ff5bc029c33a365 0)

-- An ordinary disk cannot isolate exact zero at this radius. Prove
-- reflection from the unordered multiset, while retaining the scale test.
private def reflected (a : ℕ) : Bool :=
  decide (Accept ![0x4000000000000000, 0xc000000000000000, 0x3ff0000000000000, 0xbff0000000000000]
    0 (141421356237309504880168872420969807856967187537694 / 10^50)
    (7 / 10^50) (3 / 10^50) (311111111111111111111111111111111111111111111111112 / 10^50)
    a 0x3ff6a09e667f3bcd)

#guard reflected 0
#guard !(reflected 0x8000000000000000)

-- Signed zeros coincide, while the smallest subnormals are distinct.
#guard decide (Majority ![0, 2^63, 1])
#guard decide (Balanced ![1, 0, 2^63, 1])
#guard decide (Split ![0, 1, 2^63, 2])
#guard !(decide (Balanced ![0, 1, 2^63, 2]))
#guard !(decide (Split ![0, 1, 2^63, 1]))
#guard !(decide (Majority ![0, 2^63, 0x7ff0000000000000]))
