# A unique nonuniform global FKML fit with both shapes free

[Issue #114](https://github.com/JonasMoss/univariateML/issues/114).
Consider the fitted square $[-1,1]^2$ and a sample of size $2k+1$,
$k\ge10$. After translation, positive rescaling and possibly
reflection, suppose the observations are

$$
0=z_1\le\cdots\le z_k\le 1/512,\qquad 1,\qquad
y_1\le\cdots\le y_k,\quad y_j\ge64\cdot 2^j.
$$

Also require $\sum_i z_i\le1/32$. Then the unique global maximum in these coordinates has $a=1,b=-1$,
$\mu=\sigma$, and scale given by the scalar equation below. Reflection
swaps the shapes. The hypotheses are sufficient and deliberately
conservative. Ties are optional. This also solves restrictions keeping
the winning shapes available and both location and scale free.

## A scale-free pair cutoff

Write $s=\sigma,c=1-a,d=1-b$, so $D(u)=u^{-c}+(1-u)^{-d}$.
Use the [spacing and envelope inequalities](../evaluations/2026-11-25-gld2-math-report.md)
$f(t)f(x)(x-t)^2\le1$ and $f(x)\le\min(1/(2s),s/(x-\mu)^2)$.

**Lemma.** At standardized separation $G=(x-t)/s\ge32$ the pair
product $P=(x-t)^2 f(t)f(x)$ is at most $1/2$ throughout the square.

Otherwise orient by reflection so the right endpoint is at least $Gs/2$
to the right of location. Write $p=F(t),v=1-F(x)$.
The envelope gives $D(1-v)\ge G^2/4$, hence $D(p)<8$ since
$P=G^2/[D(p)D(1-v)]>1/2$. The same envelope gives
$|(t-\mu)/s|\le\sqrt{D(p)}$. Since $(x-\mu)/s\le1/v-1$ by
integrating the right term at exponent two, $v<.034$.
The left integral $C=\int_p^{1-v}u^{-c}du\le\sqrt{D(p)-1}$
by Jensen applied to $(u^{-2})^{c/2}$ over $[p,1]$ (use $C\le1$
if $c=0$).

Put $R=G/\sqrt{D(1-v)}$. For $d\le1$ inequality (3) in the spacing
report gives $R\le16G/(G-3)^2<1$. For $1\le d\le2$ bound $R$ by
the convex function $\Phi_d=v^{d/2}(C+\int_v^{1-p}w^{-d}dw)$.
At 1, Cauchy–Schwarz gives
$\Phi_1/\sqrt{D(p)}\le\sqrt{v(1+\log^2 v)}<.66$.
At 2, inequality (1) gives $\Phi_2\le1+.034H\le\sqrt{1+H/2}$
with $H=D(p)-2\in[0,6]$. Thus $P\le1/2$, a contradiction.

## Localizing every possible winner

By [strict sub-half attainment](subsets.md) a maximum exists.
Set $P_i=(y_i-z_i)^2 f(z_i)f(y_i)$ and let $P$ be their geometric mean.
The objective up to a data constant is $B=f(1)P^k$.

At the left-contact corner with $s=.64$, the density is
$(1-x/\sqrt{x^2+4s^2})/(2s)$ for $x\ge0$. Hence $f(1)>.30$,
$2sf(z_i)\ge1-z_i/(2s)$, and by rationalizing,
$(y_i-z_i)^2f(y_i)/s\ge1-2z_i/y_i-4s^2/y_i^2$.
The total of these losses is below $.026$ by the near sum and geometric
far thresholds. Thus $B>.27\cdot2^{-k}$.

Suppose $j$ pairs have gap below $32s$. The lemma bounds all other
pair products by $1/2$, so $f(1)>.27\cdot2^{-j}$ and $s<1.86\cdot2^j$.
If $j\ge1$, one short pair has far index at least $j$, forcing
$32s>64\cdot2^j-1/512$, impossible. Consequently $j=0$, $f(1)>.27$,
$s<1.86$ and $|\mu-1|<2.63$ by the envelope.

Spacing from 1 to both members of each pair gives
$f(1)\sqrt{P_i}\le(y_i-z_i)/[(1-z_i)(y_i-1)]<1.011$.
Thus $P^{k-1/2}>.27\cdot2^{-k}/1.011$, giving $P>.419$ at $k=10$
and a stronger bound thereafter. Choose a pair with $P_i>.419$ and
write $u_i=F(z_i)$. Since $(y_i-z_i)^2f(y_i)\le1.06s$ by the
envelope, $D(u_i)<2.54$ and $f(z_i)>.395/s$. Spacing against 1
gives $s>.10$.

## The right exponent must be large

Every far probability $v=1-F(y)$ satisfies $v<.015$ from the bounds
on location and scale and $(y-\mu)/s\le1/v-1$.
For the chosen pair $G>68$, $C<2.54$ and $R=\sqrt{P_iD(u_i)}>.91$.
Inequality (3) rules out $d\le1$. At 1 and $7/4$ the convex upper
bound above is below $.86$, using $\sqrt v(2.54-\log v)$ and
$2.54v^{7/8}+4v^{1/8}/3$. Thus $d>7/4$.
At 2, $\Phi_2\le1+.015\cdot.54$, so $D(u_i)\le(1+.015\cdot.54)^2/.419<2.44$.
Now $(1-u_i)^{-d}<1.44$ gives $u_i<.19$ and $u_i^{-c}<1.44$
gives $c<.22$. Near probabilities differ by at most $1/(1024s)<.01$,
hence all are below $.2$.

## The left exponent vanishes

Suppose $c>0$, so $p=F(0)>0$. Hold $p,s,d$ fixed, varying location
to keep the anchor. At $u=F(x)$ implicit differentiation of
$x/s=\int_p^u D$ gives

$$
\partial_c\log f(x)=
-\frac{u^{-c}}{D(u)}\log(1/u)
+\frac{D'(u)}{D(u)^2}\int_p^u w^{-c}\log(1/w)\,dw.
$$

The integral is at most $1/(1-c)^2<1.65$, and below $.21$ at
near observations by integrating $w^{-.22}\log(1/w)$ up to
$.01$ (the integrand decreases).
The derivative multiplier is at most $2v^{3/4}/(1+v^2)^2<1$
where $v=1-u$ (maximize at $v^2=3/13$).
At near points the first term is at most
$-\log(5)/(1+.8^{-2})<-.62$. Each near derivative is therefore
below $-.41$, the middle one below $1.65$, and each far one below
$.15$ using $v<.015$. Their sum is negative, contradicting maximality. Hence $c=0$.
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
implicit. Each far derivative is at least $-T+1.99(T-4/3)>1.49$
because $T>4.19$ and $3/4<h\le1$. All other derivatives are at least
$-T\ge-x/s$ since $d>1$. Their total loss is at most
$(1+1/32)/.10<11$. Thus the sum is positive and $d=2$.

## Unique scale and numerical checks

At the corner $x/s=1/v-v$, $f(x)=v^2/[s(1+v^2)]$.
The log-scale score vanishes when

$$
\sum_x \frac{2(1-v_x^2)}{(1+v_x^2)^2}=2k+1 .
$$

The left side strictly decreases with scale from at least $2(k+1)$
to zero. This proves uniqueness. The [implementation](../../../univariateML-cpp/include/cppunivariate/distributions/fkml/global_corner.hpp)
checks the sample inequalities in exact binary64 integer units.
The running near sum times 32 is below $2^{2168}$ in these units.
The far threshold doubles only after comparison with a binary64 span,
so the next value is below $2^{2100}$. Both fit 67 limbs.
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
the explicit corner log likelihood for 64 samples, covering
the original 36 cases and the relaxed thresholds, both orientations, and tied and distinct observations.
Run the [verification script](verify.sh) for the replay, budget tests
and one-ulp perturbations outside the separation thresholds.
