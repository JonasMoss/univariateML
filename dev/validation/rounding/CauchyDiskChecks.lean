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
