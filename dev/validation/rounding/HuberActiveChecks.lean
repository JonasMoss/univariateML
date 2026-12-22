import UnivariateML.Family.HuberActive

open UnivariateML.Huber.Active

-- Positive irrational scale, negative affine location, exact zero.
#guard word 0 2 0 1 == some 0x3ff6a09e667f3bcd
#guard word 0 2 0 (-1) == some 0xbff6a09e667f3bcd
#guard word 1 0 1 (-1) == some 0

-- Both midpoint parities, signed underflow and overflow.
#guard word 1 0 (1/2^53) 1 == some 0x3ff0000000000000
#guard word 1 0 (-3/2^53) (-1) == some 0xbff0000000000002
#guard word 1 0 0 (-1/2^1075) == some 0x8000000000000000
#guard word 1 0 (2^1024 - 2^970) 0 == none
