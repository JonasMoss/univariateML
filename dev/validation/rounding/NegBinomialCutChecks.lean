import UnivariateML.Family.NegBinomialCut

/-!
# Joint negative-binomial cut replay

The exact sample (0,4) has mean two. Computing probability from rounded
size rounds one word too low here. For each altered word supply fresh
log boxes so that the score sign itself must exclude it.

Reproduce proposals in Python from dev/validation/rounding.

```python
from math import nextafter, inf
from mpmath import mp
from count_fit import fit
from verifier import bits, cell
mp.dps = 100
_, (r, p) = fit('nbinom', (0,4))
for t in (r,p):
    print(int(bits(t),16))
    for cut in (cell(nextafter(t,0.)).lower, cell(t).lower,
                cell(t).upper, cell(nextafter(t,inf)).upper):
        u = cut if t == r else 2*cut/(1-cut)
        print(int(mp.log1p(2*mp.mpf(u.denominator)/u.numerator)*10**28))
```
-/

open UnivariateML.NegBinomial.Cut UnivariateML.Generic.RationalExp
open UnivariateML.Weibull.Check (lowerCut upperCut)

private def box (j : ℕ) : Box := ⟨j / 10^28, (j+1 : ℚ) / 10^28⟩

private def size := 4603830248657046320
private def probability := 4597775913107569834

private def sl' := box 14316389840970936643694233036
private def sl := box 14316389840970935297842664488
private def sh := box 14316389840970933951991095941
private def sh' := box 14316389840970932606139527394
private def pl' := box 14316389840970935620135237127
private def pl := box 14316389840970934458410734679
private def ph := box 14316389840970933296686232230
private def ph' := box 14316389840970932134961729781

private def sample : Fin 2 → ℕ := ![0,4]

private def check (a b : ℕ) (l h u v : Box) : Bool :=
  decide (Accept sample 2 32 a b l h u v)

#guard check size probability sl sh pl ph
#guard decide (LogCheck 2 32 (1 + 2 / lowerCut (size - 1)) sl')
#guard decide (LogCheck 2 32 (1 + 2 / upperCut (size + 1)) sh')
#guard decide (LogCheck 2 32 (1 + 2 / fromProb sample (lowerCut (probability - 1))) pl')
#guard decide (LogCheck 2 32 (1 + 2 / fromProb sample (upperCut (probability + 1))) ph')
#guard !(check size (probability - 1) sl sh pl' pl)
#guard !(check size (probability + 1) sl sh ph ph')
#guard !(check (size - 1) probability sl' sl pl ph)
#guard !(check (size + 1) probability sh sh' pl ph)
