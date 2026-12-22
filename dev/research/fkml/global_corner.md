# A unique nonuniform global FKML fit with both shapes free

[Issue #114](https://github.com/JonasMoss/univariateML/issues/114).
Consider the fitted square $[-1,1]^2$ and a sample of size $2k+1$,
$12\le k\le20$. After translation, positive rescaling and possibly
reflection, suppose the observations are

$$
0=z_1\le\cdots\le z_k\le 2^{-16},\qquad 1,\qquad
2^{40}\le y_1\le\cdots\le y_k .
$$

Then the unique global maximum in these coordinates has $a=1,b=-1$,
$\mu=\sigma$, and scale given by the scalar equation below. Reflection
swaps the shapes. The hypotheses are sufficient and deliberately
conservative. Ties are optional. This also solves restrictions keeping
the winning shapes available and both location and scale free.

## Localizing every possible winner

Write $s=\sigma,c=1-a,d=1-b$, so $D(u)=u^{-c}+(1-u)^{-d}$.
By [strict sub-half attainment](subsets.md) a maximum exists. Use the
[spacing and envelope inequalities](../evaluations/2026-11-25-gld2-math-report.md)
$f(t)f(x)(x-t)^2\le1$ and $f(x)\le\min(1/(2s),s/(x-\mu)^2)$.
Set $P_i=(y_i-z_i)^2 f(z_i)f(y_i)$ and let $P$ be their geometric mean.
The objective up to a data constant is $B=f(1)P^k$.

For the left-contact corner with $s=1$, the density at distance $x$
is $(1-x/\sqrt{x^2+4})/2$. Thus $f(1)>.27$, $f(z_i)>.49999$ and
$(y_i-z_i)^2 f(y_i)>.99999$ by rationalizing the density. This gives
$B>2^{-k}/4$. Any maximizer has $f(1)>2^{-k}/4$ since $P\le1$.
Hence $s<2^{21}$ and $|\mu-1|<2^{22}$. In particular
$(y_i-z_i)^2 f(y_i)\le1.001s$ and $P_i\le1.001/2$.
It follows that $f(1)>.24$.

Apply the spacing inequality from 1 to both members of each pair to get
$f(1)\sqrt{P_i}\le(y_i-z_i)/[(1-z_i)(y_i-1)]<1.001$.
Therefore $P^{k-1/2}>2^{-k}/4.004$, which gives $P>.43$ already
at $k=12$ (and the bound increases with $k$).
Choose a pair with $P_i>.43$. Its near probability $u_i=F(z_i)$
satisfies $D(u_i)<1.001/.43<2.34$. Also
$f(z_i)>.42/s$, so spacing against 1 gives $s>.09$.

## The right exponent must be large

At every far observation $v=1-F(y)$ is below $3\cdot10^{-6}$, since
$(y-\mu)/s\le 1/v-1$ by integrating the right term at exponent two.
For the chosen pair write $G=(y_i-z_i)/s>5\cdot10^5$ and
$R=G/\sqrt{D(1-v)}=\sqrt{P_i D(u_i)}>.9$.
The left integral over the pair is at most $D(u_i)<2.34$.
If $d\le1$, inequality (3) in the spacing report gives
$R\le16G/(G-2.34)^2<.01$. Otherwise

$$
R\le v^{d/2}\left(2.34+\int_v^1 w^{-d}\,dw\right).
$$

This bound is convex in $d$. At 1 and $3/2$ it is below $.1$,
using respectively $\sqrt v(2.34-\log v)$ and
$2.34v^{3/4}+2v^{1/4}$. Thus $d>3/2$.

Now $(1-u_i)^{-d}<1.34$ implies $u_i<.18$ and $u_i^{-c}<1.34$
implies $c<.2$. All near probabilities are below $.2$ because their
spread is at most $2^{-16}/(2s)$.

## The left exponent vanishes

Suppose $c>0$, so $p=F(0)>0$. Hold $p,s,d$ fixed, varying location
to keep the anchor. At $u=F(x)$ implicit differentiation of
$x/s=\int_p^u D$ gives

$$
\partial_c\log f(x)=
-\frac{u^{-c}}{D(u)}\log(1/u)
+\frac{D'(u)}{D(u)^2}\int_p^u w^{-c}\log(1/w)\,dw.
$$

The integral is at most $1/(1-c)^2<1.563$, and below $.01$ at
near observations by integrating $w^{-.2}\log(1/w)$ up to
$2^{-16}/(.18)$ (the integrand decreases).
The derivative multiplier is at most $2(1-u)^{d-1}$.
At near points the first term is at most
$-\log(5)/(1+.8^{-2})<-.62$. Each near derivative is therefore
below $-.60$, the middle one below $3.13$, and each far one below
$.006$. Their sum is negative, contradicting maximality. Hence $c=0$.
The density is then strictly decreasing on its support, forcing left
contact by translation.

## The right exponent reaches two

At contact $x/s=1-v+\int_v^1 w^{-d}\,dw$. With $h=d-1$ and
$T=-\log v$, the log density derivative at fixed scale and contact is

$$
-\frac{T}{1+v^d}
+\frac{d}{(1+v^d)^2}
\left(\frac{T}{h}-\frac{1-v^h}{h^2}\right).
$$

This follows by differentiating the integral with the lower endpoint
implicit. Each far derivative is at least $-T+1.99(T-2)>8$ because
$T>12.7$ and $1/2<h\le1$. All other derivatives are at least
$-T\ge-x/s$ since $d>1$. Their total loss is at most
$(1+k2^{-16})/.09<12$. Thus the sum is positive and $d=2$.

## Unique scale and numerical checks

At the corner $x/s=1/v-v$, $f(x)=v^2/[s(1+v^2)]$.
The log-scale score vanishes when

$$
\sum_x \frac{2(1-v_x^2)}{(1+v_x^2)^2}=2k+1 .
$$

The left side strictly decreases with scale from at least $2(k+1)$
to zero. This proves uniqueness. The [implementation](global_corner.hpp)
checks the sample inequalities in exact binary64 integer units.
It uses bisection only to propose a scale, then verifies both score
signs with outward intervals under the [scalar arithmetic assumptions](scalar_certificate.md).
Survival brackets are checked by substitution into $v(v+x/s)=1$.
The interval likelihood covers both the full maximizing scale bracket
and the actual rounded coefficients, with support checked separately.
The reported log likelihood must be within $9\cdot10^{-11}$ of both.
Scale and location errors must be at most the requested tolerance times
the smaller of one and the lower scale bound. Failed checks leave the
remaining budget for the ordinary search.

[Replay](corner_replay.py) uses 75-digit numerical differentiation of
the explicit corner log likelihood for 36 samples, covering
all nine sizes, both orientations, and tied and distinct observations.
Run the [verification script](verify.sh) for the replay, budget tests
and one-ulp perturbations outside the separation thresholds.
