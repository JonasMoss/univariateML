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

For $x\le-4096$ the same argument gives $2^{-4096}$. The stronger
bound can matter when both data and a coefficient are near overflow.

## Logarithms and powers

For $x>0$, propose $[l,h]$ for $\log x$. Verify $\exp(l)\le x$ using
the upper endpoint of the first exponential enclosure and $x\le\exp(h)$
using the lower endpoint of the second. Monotonicity proves inclusion.
For rational $y$, order $ly$ and $hy$ before enclosing their exponentials.
This covers either sign of $y$ and zero. The theorem encloses the real
power $x^y$. Rounding a fitted coefficient still needs a family argument.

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

At held shape $a\ge0$ and positive exposure, the rate score

$$
S(q)=n/q-\sum_i x_i+a\sum_i x_i v_i
\left(1+\frac{1}{1+a(1-v_i)}\right),\qquad v_i=\exp(-q x_i)
$$

is strictly decreasing with a unique zero. Each correction increases with
$v_i$ on $[0,1]$. Each cut needs its own witnesses. For $z=q x_i$,
intersect the proposal with $[\max(0,1-z),1/(1+z)]$, using the tangent
inequality for $\exp$ at both signs of $z$. This preserves information
about $1-v_i$ even when $z$ is tiny. Missing or invalid proposals leave
the elementary bounds alone. At $a=0$ the correction vanishes.

When at least half the data are zero the survival sum is at least $n/2$
at every positive rate. The best shape is zero throughout, so the same
rate proof and an exact positive-zero word suffice for the joint result
when exposure is positive. Constant joint samples and all-zero samples
at held shape have separate divergence proofs.

See the [wire format and replay commands](../validation/rounding/native/arb64.md#exponential-certificates).

## Signed location cuts

[GED](../lean/UnivariateML/Family/GEDLocationCheck.lean) at held standard
deviation and shape $p>1$ minimizes a strictly convex sum. At each signed
cut $c$, enclose

$$
\sum_i \operatorname{sign}(c-x_i)(|x_i-c|/u)^{p-1}.
$$

Multiplication by $p u^{p-1}>0$ recovers the derivative. Taking $u$ equal
to the largest absolute observation keeps the powers manageable across
binary64 exponents. A negative upper bound at the left cut and a positive
lower bound at the right cut place the unique global minimum inside the
cell. This test requires nonzero residuals at the cuts.

[Prentice generalized gamma](../lean/UnivariateML/Family/GenGammaLocationCheck.lean)
at held scale $s$ and nonzero shape $Q$ has $t=Q/s$ and optimal location
$m$ satisfying $n\exp(tm)=\sum_i x_i^t$. The strict inequality
$\exp(z)>1+z$ for nonzero $z$ proves global optimality by taking
$z=t(m-u)$ for a competing location $u$. Compare the same sum to
$n\exp(tc)$ at both signed cuts, reversing order when $t<0$. The
certificate preserves the exact rational quotient $Q/s$.

With $Q=s=1$ and observations $1,1+2^{-52}$, the answer is
$\log(1+2^{-53})$. Its distance above the lower cut of $2^{-53}$ is
about $2^{-159}/3$, from the cubic term of the series. A log proposal
padded by $2^{-145}$ failed here. Padding by $2^{-170}$ with 256-bit
working precision gives strict separation in the replay.

[Exact zero](../lean/UnivariateML/Family/PowerLocationZero.lean) has
separate checks. A reflection permutation sends the unique GED optimum
to its negative. In the Prentice equation all-one data, or $Q=s$ with
sample mean one, force $\exp(tm)=1$. Both checks require positive zero.

At GED shape one, [the median checker](../lean/UnivariateML/Family/GEDMedianCheck.lean)
verifies a sorting permutation and both endpoints of the maximizing
interval. Its scale comparisons use $2D^2-c^2$, where $D$ is mean
absolute deviation from the held center or lower median. This eliminates
the square root while preserving signs at positive cuts. At shape two,
[the normal identity](../lean/UnivariateML/Family/GEDNormal.lean) includes
the normalizing constant and transports all three optimization problems.
