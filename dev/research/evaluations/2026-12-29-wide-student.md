# Certifying a Cauchy maximum for widely separated Student observations

For [#121](https://github.com/JonasMoss/univariateML/issues/121), consider
`mllst(x)` or equivalently `mlst(x, alpha = 0)`. Location $m$ and scale
$s>0$ are free, and the fitted degrees of freedom satisfy $\nu\ge1$.
A few distant observations can make the Cauchy peak extremely narrow in
units of the empirical standard deviation. On $x=(0,1,2,3,10^9)$ even
the first conditional solve in those units failed.

The [implementation](../../../univariateML-cpp/include/cppunivariate/distributions/lst/wide_cauchy.hpp)
works in the original units. It needs both a certificate for the Cauchy
fit and a separate argument excluding every larger shape. The statements
below hold in real arithmetic. The implementation uses the same practical
binary64 margins as the main Student certificate.

## A sufficient condition from paired gaps

Let $L$ be a lower bound on the **mean** log likelihood at any feasible
Cauchy fit. Pair the smallest and largest observations, the next smallest
and next largest, and so on. Write $g_j$ for the strictly positive
differences within pairs. If

$$
\sum_j \max(0,\log g_j + L + \log 4)>n\log 2,
$$

then every global maximizer has $\nu=1$. In fact any disjoint pairs
suffice. Rescaling observations by a factor $b\ne0$ increases the log gaps
by $\log|b|$ and decreases the corresponding $L$ by the same amount.

**Proof.** For a rival with ordinary scale $s$, put $h=2s$ and define

$$
T=\sum_i \log(1+((x_i-m)/h)^2).
$$

The mode of a standard Student density is at most $1/\sqrt{2\pi}<1/2$
by log convexity of the gamma function,
$\Gamma(a+1/2)^2\le\Gamma(a)\Gamma(a+1)$ with $a=\nu/2$.
For $1\le\nu\le4$ the log density penalty
$(\nu+1)\log(1+z^2/\nu)/2$, with $z=(x_i-m)/s$, is at least
$\log(1+z^2/4)$. For $\nu\ge4$ it is at least **twice** this quantity
because $v\log(1+z^2/v)$ is nondecreasing. The latter bound also holds in
the normal limit. Hence a rival that achieves mean log likelihood at least
$L$ satisfies

$$
L\le -\log h-T/n.
$$

For one pair of residuals $u,w$ in units of $h$,
$(1+u^2)(1+w^2)=(u-w)^2+(1+uw)^2\ge(g_j/h)^2$.
Take the $k$ pairs giving positive terms in the test. Summing over these
disjoint pairs gives $\sum_j\log(g_j/h)\le T/2$ on that subset. Thus
the left hand side of the test is at most

$$
T/2 + k(\log 4-T/n).
$$

If $T\le n\log 4$, this expression is at most $n\log 2$ since $k\le n/2$.
Consequently **every competitive rival has $T>n\log 4$**.

For $\nu\ge4$, including the normal limit, its total log likelihood is
at most $-n\log h-2T$. A Cauchy with location $m$ and scale $h$ attains
$-n\log h-n\log\pi-T$, strictly higher since $4>\pi$.

For $1<\nu\le4$ compare with the Cauchy at scale $a=s\sqrt{\nu}\le h$.
At fixed $m,a$ the log likelihood as a function of $v$ is

$$
n\left(\log\frac{\Gamma((v+1)/2)}{\sqrt{\pi}\Gamma(v/2)}
       -\log a\right)
-\frac{v+1}{2}\sum_i\log(1+((x_i-m)/a)^2).
$$

The derivative of the log gamma ratio is decreasing because trigamma is
decreasing. At $v=1$ the derivative equals $\log 2$ by digamma duplication.
The sum is at least $T$, so the derivative of the whole expression is
at most $n\log 2-T/2<0$ on $[1,\nu]$. The Cauchy again wins strictly.
This completes the comparison. The argument requires freedom to change
scale and a lower shape bound of one.

## Locating the Cauchy fit

We first require that each atom has strictly less than half of the mass.
The [Cauchy disk argument](2026-12-21-rounding-frontier/cauchy.md#a-disk-containing-a-stationary-point)
then identifies the unique joint maximum. For $z_i=(x_i-m)/s$ use

$$
u_i=\frac{z_i-i}{z_i+i},\qquad U=\sum_i u_i,\qquad V=\sum_i u_i^2,
$$

where the $i$ in the fraction denotes the imaginary unit. For
$|z_i|>1$ divide both numerator and denominator by $z_i$ before evaluating
the real and imaginary components. The moments stay bounded even for
extreme ratios. Starting at the sample median and median absolute
deviation, solve $nw-V\bar w=U$ for a Newton proposal and damp the
tangent displacement $2isw$ so its componentwise absolute sum is at most
$s/2$. Only a successful disk test accepts the proposed coefficients.

For $r=\min(\mathrm{tol},10^{-10})/4$ the test requires

$$
|U|+r|V| < nr-2nr^2/(1-r).
$$

The displacement of either coefficient is at most $2sr/(1-r)$ and
the true scale is at least $s(1-r)/(1+r)$. The error relative to the
true scale is therefore at most $2r(1+r)/(1-r)^2<\mathrm{tol}$. This
also suffices for the location accuracy floor. We use the represented
point's Cauchy log likelihood for the paired-gap test, with the lower
end of its enclosure for $L$.

The disk calculation uses padded moment sums. The pair test uses log
differences to avoid overflow. Neither calculation requires squaring an
unbounded standardized observation. If the shape test is inconclusive,
the conditional maximum alone cannot certify a free-shape estimate.
The ordinary checked fallback remains available. If that also fails,
the fit retains the Cauchy point and reports the unresolved comparison
with larger degrees of freedom.
