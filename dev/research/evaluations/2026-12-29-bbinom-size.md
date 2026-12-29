# Certifying beta-binomial fits with unknown trial count

For [#124](https://github.com/JonasMoss/univariateML/issues/124), let $X$
have the empirical law of the observations, $h$ their number, $M=\max X$
and $\mu=EX$. Write $a=\alpha$, $b=\beta$ and $N$ for size. At least
one shape is held. The results below justify the exclusions in
[the size search](../../../univariateML-cpp/include/cppunivariate/distributions/bbinom/size_profile.hpp)
in exact arithmetic. The implementation uses margins on floating-point
inequalities. Each sign or ordering must survive its margin.

For all zeros $N=0$ attains likelihood one for every allowed pair of shapes.
With one shape held and a positive constant sample, $N=M$ and the upper
atom give a supremum of one, unattained. For a nonconstant sample and one
held shape we first reduce to a bounded interval of sizes and possibly
one limiting law. The finite profile can have several peaks.

## Both shapes held

Consider the step from $n-1$ to $n>M$. If $b\le1$ every mass decreases.
Otherwise set $w=b-1$, $t=n+w$, $v_x=wx/[t(n-x)]$. By the
[adjacent ratio](../bbinom-trials.md) the sign of the log likelihood
increment is the sign of
$$
 t E\log(1+v_X)-t\log(1+a/t).
$$
The second term before subtraction increases strictly. Each first term
has derivative
$$
 \log(1+v_x)-\frac{v_x}{1+v_x}\left(1+\frac{t}{n-x}\right)\le0
$$
since $t/(n-x)>v_x$. The difference tends to $-a$. Hence there is one
crossing at most. We double the right endpoint and bisect the crossing.
Strict signs isolate the unique integer maximum. Equality at $n$ gives
precisely $n-1,n$. For constant counts the implementation checks the sign
of $x(b-1)-a(n-x)$ with an error-free expansion. For mixed samples a
numerically ambiguous step between strict neighbours retains both as
candidates without asserting equality.

## Conditional optimum for real trial counts

Extend the log likelihood by the log gamma formula to real $N\ge M$.
Each derivative below concerns the mean log likelihood. Put
$D_d(z)=\psi(z+d)-\psi(z)$, $T=N+b$ and
$$
 R(N)=E\sum_{j<X}\frac N{N-j},\qquad
 P(T)=E\sum_{j<X}\frac T{T-j-1}
$$
with $j$ starting at zero. Both functions decrease weakly. The scores are
$$
 S_a=E D_X(a)-D_N(a+b),\qquad
 S_b=D_a(b)-D_a(T)-P(T)/T,\qquad
 S_N=R(N)/N-D_a(T)-P(T)/T .
$$

The [single-crossing proof](2026-11-27-uniq-atlas-math-report.md#bbinom-held-alphasize)
applies to real sizes as written. For free shape $s$, held shape $q$
and $Y=X$ or $N-X$, the score is $ED_Y(s)-D_N(s+q)$.
The ratio $e^{qt} E(1-e^{-Yt})/(1-e^{-Nt})$ increases strictly from
$EY/N<1$ to infinity. This gives one sign change in its Laplace kernel.
The score is positive near zero and asymptotic to $(EY-N)/s$ at infinity.
At its zero the derivative is strictly negative by subtracting the
sign-change location from $t$ in the derivative integral. Thus the unique
optimum varies smoothly. At fixed $a$, $S_a$ decreases in $N$ with $b$
held. At fixed $b$, $S_b$ increases in $N$ with $a$ held. The roots
$a(N)$ and $b(N)$ therefore decrease and increase respectively.
Opposite score signs at each end of a size interval enclose the shape
throughout it.

The optimized derivative is $S_N$ by stationarity. A strict sign over
a whole interval orders every integer step in it. Bisect uncertain
intervals down to individual steps. An integer can win only if its
incoming step can be nonnegative and its outgoing step can be nonpositive,
with the analogous one-sided tests at the ends. A strict winner among
all retained peaks has a unique shape and size.

## Holding beta

For $b>1$ the [harmonic cutoff](2026-12-14-bbinom-beta.md#isolating-the-exceptional-holds)
excludes every size greater than $K$ once
$$
 \Pr(X>0)(K+1-M)>M(b-1)\{1/b+\log(1+K/b)\}.
$$
Here the probability is empirical and the braces bound
$\sum_{j=0}^K1/(b+j)$ from above by integral comparison. The ratio of
$K+1-M$ to that harmonic sum increases with $K$. For $b\le1$ take $K=M$.

On $[l,r]$ enclose $a(N)$ in $[u,v]$. Bound the terms in
$NS_N=R-(N/T)P-ND_a(T)$ by monotonicity in the separate factors.
When $b$ is large a sharper enclosure uses
$$
 NS_N-aS_a=R-aE D_X(a)-(N/T)P+aD_N(a+b)-ND_a(N+b).
$$
The factor $a E D_X(a)$ increases since $X$ is integral. The last
difference equals
$$
 aN\int_0^1 [\psi'(b+a+Ns)-\psi'(b+N+as)]\,ds.
$$
It is $(N-a)$ times a positive factor between
$ul/[2(b+v+r)^2]$ and $vr(1+2/b)/(2b^2)$, by integrating
$(1-s)$ and using $1/z^2\le-\psi''(z)\le1/z^2+2/z^3$ from the
polygamma series.

### A step too small for subtraction

For the adjacent step to $n$ write $v=a(n-1)$, $u=a(n)$ and
$t=n+b-1$. First change the size at $v$ using the log ratio above,
then add $\int_v^u S_a(n,s)\,ds$. The score at the two endpoints is
$-1/(t+v)$ and zero. The trapezoid contribution $(v-u)/[2(t+v)]$
has absolute error at most
$$
 \frac{(v-u)^3}{6}\left(\frac{\mu}{u^3}+\frac n{(u+b)^3}\right)
$$
by twice differentiating the finite reciprocal sums for the score.
Use the outer shape brackets for the width and denominators. A sign
that remains ambiguous leaves both endpoints eligible.

## Holding alpha

The [only competitive growing-size law](2026-11-27-uniq-atlas-math-report.md#bbinom-held-alpha)
is the negative binomial with shape $a$ and mean $\mu$. Write $F$ for
its total log likelihood. For $N>M$, compare the mass at any $b$ with
the negative binomial at $p=(a+b)/(N+a+b)$. At zero,
$$
 -\log P_N(0)=\sum_{j<N}\log(1+a/(b+j))
 \ge a\sum_{j<N}(a+b+j)^{-1}\ge -a\log p.
$$
For each successive count step the relative factor is
$$
 \frac{(N-j)(N+a+b)}{N(N+b-j-1)}
 =1+\frac{a+1-j(a+b)/N}{N+b-j-1}
 \le 1+\frac{a+1}{N-M}.
$$
Maximizing the comparison law gives the uniform bound
$F+h\mu\log(1+(a+1)/(N-M))$. A strict finite witness above this bound
excludes the whole remaining tail.

### Signing the tail even when the limit wins

Put $c=b/N$, $k=1/N$, $A(z)=zD_a(z)$, $G(z)=z(A(z)-a)$,
$f=EX(X-1)/2$ and $g=f+\mu$. The score identities give
$$
 T S_b = a/c-\mu +(1+1/c)G(b)/b-G(T)/T
         -E\sum_{j<X}\frac{j+1}{T-j-1},
$$
$$
 N(NS_N+bS_b)=
 E\sum_{j<X}\left(\frac{j}{1-jk}-\frac{j+1}{1+c-(j+1)k}\right)
 +G(b)/c-G(T)/(1+c).
$$
For $y\ge z>0$,
$$
 -a^2/2+\frac a{2(1+a/z)}
 \le G(y) \le
 -a^2/2+a/2+\frac{a^3}{3z}+\frac a{6z}.
$$
Indeed, integration of $1/t+1/(2t^2)\le\psi'(t)\le
1/t+1/(2t^2)+1/(6t^3)$ from $y$ to $y+a$ and the quadratic and
cubic bounds for $\log(1+a/y)$ give these inequalities. The trigamma
bounds follow from the Laplace kernel $s/(1-e^{-s})$ between
$1+s/2$ and $1+s/2+s^2/12$ by the partial fraction expansion of
$\coth(s/2)$.

Take $N\ge K$, $l=(1-w)a/\mu$, $r=(1+w)a/\mu$ with $0<w<1$.
Use $z=lK$ and let $B$ be the larger absolute bound for $G$.
For $l\le c\le r$ the remainder after $a/c-\mu$ in $TS_b$ is at most
$$
 B\left(\frac{1+1/l}{z}+\frac1{(1+l)K}\right)
 +\frac{g}{K(1+l-M/K)}
$$
in absolute value. When this is below $\mu w/(1+w)$, opposite endpoint
signs enclose the optimum in this cone at **every** later size.
In the second identity the positive sum ranges from $f$ to
$f/[1-(M-1)/K]$ and the subtracted sum from $g/(1+r)$ to
$g/(1+l-M/K)$. Bound both $G$ terms as above with their signs.
A strict positive sign gives an increasing tail converging to $F$,
so no tail size attains $F$. A strict negative sign gives a decreasing
tail. These tests may be inconclusive, for example when the limiting
derivative vanishes. The [higher-order enumeration](2026-12-13-bbinom-tails.md)
is separate.

### A vanishing first coefficient at unit alpha

When $a=1$ and $f=\mu^2$, the preceding test loses its leading sign.
The implementation checks $h\sum_i x_i(x_i-1)=2(\sum_i x_i)^2$ in
unsigned integers when $hM\le 2\cdot10^9$, so both products fit.
At the conditional optimum $S_N=R/N-1/b$ since $D_1(b)=1/b$.
Consequently the sign of $S_N$ there equals the sign of $S_b$ tested
at $b=N/R$. Write $q=R/(1+R)$ at this test point and put
$J=E\sum_{j<X}j^2$, $J_+=J+2f+\mu$. Then
$$
 TS_b=R-\mu-kqg-k^2q^2 E\sum_{j<X}\frac{(j+1)^2}{1-(j+1)kq}.
$$
For $N\ge K$ let $d=1-(M-1)/K$, $r=\mu+f/(Kd)$,
$q_0=\mu/(1+\mu)$ and $p=r/(1+r)$. The identities
$$
 R-\mu=kf+k^2 E\sum_{j<X}\frac{j^2}{1-jk},\qquad
 q-q_0=\frac{R-\mu}{(1+R)(1+\mu)}
$$
give $kf\le R-\mu\le kf/d$ and $q_0\le q\le p$. Cancel $f=q_0g$
and obtain
$$
 J-\frac{gf}{d(1+\mu)^2}-\frac{J_+p^2}{1-Mp/K}
 \le \frac{TS_b}{k^2}\le
 \frac{J}{d}-\frac{gf}{(1+\mu)(1+r)}-J_+q_0^2.
$$
For $(0,0,0,2)$ the lower bound tends to $1/36$, proving eventual
increase. The finite comparison certifies the
[unattained maximum](2026-12-13-bbinom-tails.md#infinitely-many-exact-adjacent-ties)
at the fitted negative binomial. A small change in the held shape can
move the optimum back to a finite trial count.

### Finite intervals

For size in $[L,U]$ and beta in $[u,v]$ use $u/U\le c\le v/L$.
Each summand of the second identity increases with $c$. At an endpoint
of this $c$ interval it equals
$$
 \frac{jc-1}{(1-jk)(1+c-(j+1)k)} .
$$
Split the sum at $j=\lceil 1/c\rceil$. Each part has a fixed sign and
increases in magnitude with $k$. Both partial sums are differences of
scaled digamma increments. Finally bound $N(A(b)-A(T))$ by endpoint
values. The function $A(z)$ is monotone since it is the expectation of
$(1-e^{-at})/(1-e^{-t})$ at an exponential variable of rate $z$.
This integrand is monotone for each $a>0$.

## Numerical checks and limits of the claim

The public tolerance controls each free shape bracket. The trial count
is an integer. For each candidate the library evaluates the log mass at
the bracket midpoint. Comparing different peaks or the fitted limit
uses a separate margin of $4096\epsilon(h+|\ell|)$ at the best finite
total log likelihood $\ell$. A tie inside that margin has no uniqueness
certificate. A failed tail test, unresolved limit comparison or exhausted
interval search cannot certify a grid endpoint. The searches can exhaust
their work or representable size ranges. The one-free-shape doubling
search stops before exceeding $2^{52}$ and the held-shape crossing
search before exceeding $2^{53}$.

Run `python3 dev/validation/silent-failures/fits.py --check` to reproduce
the independent 50- and 75-digit likelihoods in
[the regression tests](../../../univariateML-cpp/tests/test_fit_regressions.cpp).
For `TALL` at $b=10^9$, size $564234131$ wins over its immediate
neighbours by about $1.048\cdot10^{-18}$ and $1.052\cdot10^{-18}$ in
total log likelihood. Size $10^7$ gives $-27.85133735$ and the winner
gives $-27.26480231$. The independent checks verify these pointwise
comparisons. Excluding the remaining integers uses the bounds above.
The family tests also distinguish a budget stop from a limit and exercise
the held-shape ratio crossing.

Run `python3 dev/research/evaluations/2026-12-29-bbinom-size.py` for the
[short enumeration check](2026-12-29-bbinom-size.py). It solves the
conditional shape equations independently with SciPy at each of 251
consecutive sizes from $M$, adding the reported size and both neighbours
for a more distant winner. It checks the negative-binomial height whenever
alpha alone is held. The tolerances are $10^{-6}$ for the finite
log likelihoods and $10^{-8}$ for the limit, allowing for cancellation
in the independent log gamma calculation. This check targets missed peaks
and incorrect stops. It cannot resolve the tiny adjacent differences
in the high-precision examples.
