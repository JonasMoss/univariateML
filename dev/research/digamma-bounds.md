# Positive digamma bounds from the recurrence

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Lean proof](../lean/UnivariateML/Family/DigammaBounds.lean) ·
[Native enclosures and replay](../validation/rounding/native/digamma.md)

The familiar first terms of the digamma expansion give a useful pair
of **global** bounds. We can prove the signs directly without importing
a Stirling expansion. Write $G(x)=\log x-\psi(x)$ and define

$$
U(u)=\frac u2+\frac{u^2}{12}-\frac{u^4}{120}+\frac{u^6}{252}
      -\frac{u^8}{240}+\frac{u^{10}}{132},
\qquad L(u)=U(u)-\frac{691u^{12}}{32760}.
$$

For every real $x>0$, Lean proves $L(1/x)\le G(x)\le U(1/x)$.

## Proof

For either polynomial $P$, let $E(x)=P(1/x)-G(x)$. By
$\psi(x+1)=\psi(x)+1/x$, its one-step difference is

$$
E(x)-E(x+1)=D_P(u)=P(u)-P\left(\frac u{1+u}\right)-u+\log(1+u),
\qquad u=1/x.
$$

Both differences vanish at $u=0$. On $u\ge0$, clear the positive
denominator in the derivative and collect powers. For $P=U$ the
coefficients are nonnegative, and for $P=L$ they are nonpositive.
Lean checks these polynomial signs by normalization. Thus $E(x+n)$
decreases for $U$ and increases for $L$, in the weak sense. Both
sequences tend to zero by the [gamma score limit](../lean/UnivariateML/Family/Gamma.lean).
Their initial signs give the claimed bounds.

## Using the result

Shift to $y=x+k$ and subtract $\sum_{i=0}^{k-1}1/(x+i)$ from the
bounds on $\psi(y)$. The polynomial contribution to interval width is
$691/(32760 y^{12})$. With $k=64$ this is below $2^{-77}$ for every
positive input. Each doubling of $y$ buys twelve bits of absolute
accuracy. The log enclosure and any arithmetic rounding contribute
separately. Increasing only the arithmetic precision cannot remove
the polynomial width.

The [four-family checker](../validation/rounding/native/gamma64.md) applies these bounds.
The gamma profile score uses $G$ directly. At large shape the polynomial
bounds avoid cancellation between two nearly equal logarithmic terms.
For held-rate scores, the digamma enclosure itself can be used. A sign
test needs to allow unresolved comparisons when a target is inside
the interval. The bounds alone do not establish separation from a
binary64 rounding midpoint.

## Beta rectangles

For the [joint beta fit](../validation/rounding/native/beta64.md), let
$u,v$ be the sample means of $\log x$ and $\log(1-x)$. The first score
$\psi(a+b)-\psi(a)+u$ increases with $b$, and the second increases
with $a$. Thus a positive lower-left and a negative upper-right score
for each free coordinate give the same signs across the respective
faces. This is the [two-corner criterion](https://github.com/JonasMoss/cr-mle/blob/main/BETA.md).

The [Lean proof](../lean/UnivariateML/Family/BetaRectangle.lean) clamps
an existing maximizer to the rectangle. By concavity the derivative
from that point toward the maximizer is nonnegative. Each coordinate
outside its interval contributes a strictly negative term, while a
coordinate inside contributes zero. Hence both coordinates lie inside.
This also proves the held cases by taking a singleton interval for the
fixed coordinate. Its displacement is zero regardless of its score.
