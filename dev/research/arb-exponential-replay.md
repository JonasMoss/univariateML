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

## Prentice scale and joint certificates

Write $y_i=\log x_i$ and fix $Q\ne0$. At [held location](../lean/UnivariateML/Family/GenGammaScaleCheck.lean)
put $a_i=Q(y_i-\mu)$. For inverse scale $r=1/s$, the increasing score

$$
\sum_i a_i(\exp(a_i r)-1)-nQ^2/r
$$

vanishes at the unique optimum when some residual is nonzero. A checked
log interval separated from $\mu$ suffices. The verifier uses rational
products and exponential enclosures at the reciprocal rounding cuts.

For a [joint fit](../lean/UnivariateML/Family/GenGammaProfile.lean), at
trial scale $s$ put $t=Q/s$ and take the conditional maximizing location
$m$. Then $d=\exp(tm)=\sum_i\exp(ty_i)/n$. Define

$$
S(s)=\sum_i [t(ny_i-\sum_j y_j)-nQ^2]\exp(ty_i).
$$

For any competing pair $(b,u)$ the tangent inequalities for log and exp
bound the gain in **summed** log likelihood multiplied by $dQ^2$ by
$-(s/u-1)S(s)/n$. The coefficient of the location difference cancels
by the identity for $d$. At the global maximizer the gain is nonnegative.
Thus $S(s)>0$ implies $s\le u$, and $S(s)<0$ implies $u\le s$.
Continuity lets us move a positive probe slightly right or a negative
one slightly left, so both comparisons are strict.

The [numerical proof](../lean/UnivariateML/Family/GenGammaJointCheck.lean)
first brackets the true scale strictly inside its rounding cell. Over
that entire bracket it encloses $t$ and the weights and checks the sign
of $t(\sum_i\exp(ty_i)-n\exp(tc))$ at each signed location cut $c$.
This sign equals the sign of $m-c$ for either sign of $Q$. Using the
rounded scale in the conditional formula would lose that guarantee.

In the seeded campaign a binary64 square of the held value 0.7 shifted
five proposed scale brackets away from the root. Lean rejected those
proposals. Squaring after converting the input to multiprecision keeps
the same binary64 shape throughout the search.

## GED below shape one

The [knot checker](../lean/UnivariateML/Family/GEDKnotCheck.lean)
uses strict concavity between observations to reduce the location
search to the observed knots. For $0<p<1$ and a positive common unit
$u$ it bounds $\sum_j (|x_i-x_j|/u)^p$ at each candidate $x_i$.
Zero distances contribute exactly zero. For two winners $a,b$, an
injective permutation with $x_{r(i)}=a+b-x_i$ proves exact equality.
The common upper bound must beat every distinct losing knot.

At [shape one half](../lean/UnivariateML/Family/GEDHalfCheck.lean)
the squared public standard deviation is
$120(\sum_i\sqrt{|x_i-a|}/(2n))^4$ because $\Gamma(6)/\Gamma(2)=120$.
The verifier checks nonnegative root bounds by squaring. Reflection
preserves the sum and hence the same scale serves both winners.

## Shifted gamma ratios and GED scale

For rational $0<x\le y$, choose an integer $k\ge1$. Put $a=x+k$,
$b=y+k$ and $C=\prod_{i=0}^{k-1}(x+i)/(y+i)$.
[Recurrence](../lean/UnivariateML/Family/GammaRatioShift.lean) gives

$$
\log(\Gamma(y)/\Gamma(x))=\log\Gamma(b)-\log\Gamma(a)+\log C.
$$

Define
$$
M(z)=(z-1/2)\log z-z+\frac1{12z}-\frac1{360z^3}
+\frac1{1260z^5}-\frac1{1680z^7}+\frac1{1188z^9},
\qquad E(z)=\frac{691}{360360z^{11}}.
$$

The [digamma bounds](../lean/UnivariateML/Family/GammaPrimitive.lean)
give $M'\le (\log\Gamma)'\le (M-E)'$ on the positive axis.
Thus $M(b)-M(a)+\log C$ is a lower bound, and adding $E(a)-E(b)$
gives an upper bound. The unknown additive constant cancels.
The [checker](../lean/UnivariateML/Family/GammaRatioCheck.lean) recomputes
$C$ exactly and checks the three logarithms. Both shifted arguments
exceed one, so their logarithm coefficients are positive.

For GED shape $p>0$ and unit $u>0$, write
$D(m)=\frac pn\sum_i(|x_i-m|/u)^p$. At positive loss the public
standard deviation satisfies

$$
\log(\sigma/u)=\tfrac12\log(\Gamma(3/p)/\Gamma(1/p))+\log D(m)/p.
$$

The [loss enclosure](../lean/UnivariateML/Family/GEDLossBox.lean)
uses minimum and maximum distances to the whole location bracket.
This includes a zero minimum for any observation inside it. Substituting
the rounded location for the real minimizer could change the scale word.
The [scale checker](../lean/UnivariateML/Family/GEDScaleCheck.lean)
compares the resulting interval strictly with both logged rounding cuts
in the same unit. The [joint proof](../lean/UnivariateML/Family/GEDJointCheck.lean)
uses a refined signed bracket or exact symmetry above shape one.
Below one, a reflected pair of optimal knots has the same loss and
therefore the same optimal scale.

## Skew-family constants

Write $R(x,y)=\log(\Gamma(y)/\Gamma(x))$ and
$H=R(1/2,1)=-\log\sqrt{\pi}$. The latter identity allows the same
ratio checker to handle the Gaussian factor. For the three pilots,
[SkewGammaCheck](../lean/UnivariateML/Family/SkewGammaCheck.lean)
encloses the log of each constant as follows.

| Pilot | Positive constant | Log enclosure formula |
|---|---|---|
| SGED, $p>0$ | $\Gamma(2/p)/\sqrt{\Gamma(1/p)\Gamma(3/p)}$ | $(R(1/p,2/p)-R(2/p,3/p))/2$ |
| Standardized skew Student, $\nu>2$ | $\Gamma((\nu-1)/2)\sqrt{(\nu-2)/\pi}/\Gamma(\nu/2)$ | $H-R((\nu-1)/2,\nu/2)+\log(\nu-2)/2$ |
| Azzalini skew-t, $\nu>0$ | $\Gamma((\nu+2)/2)/(\Gamma((\nu+1)/2)\sqrt{\pi})$ | $H+R((\nu+1)/2,(\nu+2)/2)$ |

For a positive finite binary64 candidate, strict inequalities against
both logged midpoint cuts prove nearest rounding. The first two
quantities set the shift and spread in the standardized models. The last
normalizes the density used in the slant score. A downstream enclosure
must propagate uncertainty in these quantities. Substituting a rounded
intermediate as an exact constant could change the fitted word.
See the [standalone checks](../validation/rounding/native/skew_gamma.md).

## Shape-one skew GED

For skew $r>0$ put $k=r^2$ and let $t$ be the left width. The right
width is $kt$, so the public mean and SD at join $m$ are
$M=m+(k-1)t$ and $S=t\sqrt{1+k^2}$. Up to a fixed constant the average
log likelihood is

$$
-\log t-\frac{L(m)}{nt},\qquad
L(m)=\sum_i\max\{m-x_i,(x_i-m)/k\}.
$$

[SGEDLaplaceCheck](../lean/UnivariateML/Family/SGEDLaplaceCheck.lean)
checks proposed endpoints $a\le b$ by selecting one affine branch
per observation. At $a$ take the negative slope at a tie and require
a strictly negative total. At $b$ take the positive slope at a tie
and require a strictly positive total. Each selection gives a global
lower bound that agrees with the loss at its endpoint. Equal endpoint
losses therefore exclude all points outside the interval. For $a<b$,
verify the open gap contains no observation and the slope on it is
zero. This proves the whole maximizing set even with repeated levels.

At held SD translate the interval by $(k-1)S/\sqrt{1+k^2}$. For a joint
fit let $d=L(a)/n>0$. The strict log tangent inequality at $d/t$ proves
that every optimum has $t=d$. The mean shift is then rational for
binary64 inputs. Enclose the square root in the held width or joint SD
by squaring rational endpoints, and check signed rounding cells with
nearest-even endpoint ownership. Distinct real endpoints can round to
the same word.

Two seeded joint means fell on exact midpoint cuts. With nine data
and skew ½ or 2 the factor $r-1/r$ cancels an odd factor of nine.
Multiplying the original raw loss sum by this factor before dividing
by nine preserved both exact dyadic shifts. Dividing first had caused
the [pilot](../validation/rounding/native/skewged64.md) to defer both.

## Skew GED above shape one

[SGEDPowerCheck](../lean/UnivariateML/Family/SGEDPowerCheck.lean)
uses the [two-piece likelihood](../lean/UnivariateML/Family/TwoPieceSGED.lean)
in join and total width coordinates. Write $w=1/(1+r^2)$ for the
left width fraction at skew $r>0$. For a join $m$, let $L(m)$ be the
sum of $|x_i-m|^p$ divided termwise by $w^p$ to its left and
$(1-w)^p$ to its right.

For $p>1$ the loss is strictly convex. Suppose $a<b$, $c=(a+b)/2$
and $L(c)<\min(L(a),L(b))$. Convexity puts the unique minimizer $m$
inside the bracket. Its reflection $2c-m$ is also in the bracket, so

$$
2L(c)-\max(L(a),L(b))\le L(m)\le L(c).
$$

This gives both a location enclosure and a minimum loss enclosure from
the same three sets of power witnesses. The code checks the comparisons
on rational intervals. The lower bound uses the lower midpoint loss and
the larger upper endpoint loss. The test loses resolution when the
bracket is so narrow that the loss differences cannot be separated.

For total width $t$ the left and right widths are $wt$ and $(1-w)t$.
Their mixture weights are $w$ and $1-w$. Let
$G_j=\Gamma(j/p)/\Gamma(1/p)$. The first moment about the join in units
of $t$ is $H=G_2(1-2w)$ and the second is $G_3(w^3+(1-w)^3)$. Thus

$$
D=\sqrt{G_3(w^3+(1-w)^3)-H^2},\qquad M=m+Ht,\qquad S=Dt.
$$

At held SD set $t=S/D$. For a nonconstant joint fit the profiled
width satisfies $t^p=pL(m)/n$. The checker bounds the two gamma ratios
by comparing their shifted log enclosures with logged rational endpoints,
then verifies the square-root interval by squaring. It propagates these
bounds and the entire join and width intervals into the signed binary64
cells for the public coefficients. The skew-normal pilot uses $p=2$.
See [reproduction](../validation/rounding/native/skewged64.md#above-shape-one).
