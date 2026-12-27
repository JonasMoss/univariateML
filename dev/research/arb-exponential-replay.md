# Replaying exponential enclosures from Arb

[ArbReplay](../lean/UnivariateML/Generic/ArbReplay.lean) separates three
claims. Each exponential lies in a submitted interval. A family score
lies in an interval computed from those enclosures. The score signs imply
the advertised rounded result for the global optimum. Only the middle
claim and the statistical interpretation of the signs depend on the model.

## Exponential enclosure

For rational $x$ and an integer $m>0$, set $y=x/m$. Require $|y|\le1$.
With $n>0$ terms, [RationalExp](../lean/UnivariateML/Generic/RationalExp.lean)
bounds the Taylor remainder by
$|y|^n(n+1)/(n!n)$. Require the proposed base interval $[l,h]$ to
contain that enclosure and $l\ge0$. Then

$$
l^m\le \exp(x)=\exp(y)^m\le h^m.
$$

The submitted final interval must contain both rational powers. The
intermediate dyadic interval keeps large powers of Taylor denominators
out of the calculation. A separate rule for $x\le-1024$ uses
$0<\exp(x)\le 2^{-1024}$ from $e\ge2$. It avoids forming a dyadic
denominator with exponentially many bits when the argument is enormous.

## From signs to a word

For a nonnegative optimum $t$, a family supplies an enclosure of $S(q)$
for positive rational $q$ and proves that positive scores imply $q<t$
and negative scores imply $t<q$. A finite positive word needs a strictly
positive lower-cut score and a strictly negative upper-cut score. At zero
only the upper comparison is needed. A strictly positive score at the
overflow cut excludes all finite words. The checker can reject a correctly
rounded midpoint tie. It never assigns the midpoint to the wrong word.

## Shifted Gompertz

At held rate $b>0$, set $v_i=\exp(-b x_i)$. For $q>0$ the shape score is
the sum of $(1-v_i)/(1+q(1-v_i))-v_i$. This term decreases with $v_i$
on $v_i\le1$. The [family checker](../lean/UnivariateML/Family/ShiftedGompertzCheck.lean)
clips each upper bound at one and evaluates opposite endpoints for the
two score bounds. The same exponential witnesses work at both cuts.
The shape score is nonincreasing and is zero at an interior optimum or
nonpositive at a boundary optimum. This proves both sign implications,
including the all-zero sample.

See the [wire format and replay commands](../validation/rounding/native/arb64.md#exponential-certificates).
