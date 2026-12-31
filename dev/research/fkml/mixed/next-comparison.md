# A common fast-end comparison for the four triples and full fit (#114)

[FKMLMultiReport](../../../lean/Asymptotics/Families/FKMLMultiReport.lean)
proves the five estimator laws. This note describes the calculation.
Lean uses the scalar reference gap as the independent variable and
keeps the candidate gap multiplier on the right of the implicit equation.
See the
[mixed-regime analysis](../asymptotics.md) for conventions.

## One chart for the five fits

Orient the fast end to the left, with $1/2<t<1$ and $-1\le r<1/2$.
Use $g$ for a normalized gap at truth and $m$ for the outward shift in
units $\sigma/t$. Put $a=t+x$, $c=r+w$, $y=\log(\sigma'/\sigma)$. Then

$$
\frac{\mu_*'-\mu_*}{\sigma}=\frac{\exp(y)}{a}-\frac{1+m}{t},
\qquad v=\frac at\exp(-y)(g+m)
$$

give the oriented location and the candidate gap. Use the following central
coordinates $z$ and tangent maps $L$ in the order log scale, fast shape,
slow shape.

| Held coordinate | $z$ | $Lz$ |
|---|---|---|
| Fast shape | $(y,w)$ | $(y,0,w)$ |
| Slow shape | $(y,x)$ | $(y,x,0)$ |
| Scale | $(x,w)$ | $(0,x,w)$ |
| Location | $(x,w)$ | $(x/t,x,w)$ |
| None | $(y,x,w)$ | $(y,x,w)$ |

When location is held, use the exact $y=\log(1+m)+\log(a/t)$.
Set any held shape increment or held log scale to zero.

## Remove the singular term

Let $F(c,p)=\int_0^1(1-sp)^{c-1}\,ds$. This is smooth near $p=0$
even at $c=0$ and equals $[1-(1-p)^c]/(cp)$ where defined.
Then $v=p^a+a p F(c,p)$. Put $\beta=1/a-1$, $U=v^{1/a}$,
$V=v^\beta$ and $p=U W$. The implicit equation becomes

$$
W^a+a V W F(c,U W)=1.
$$

At $U=V=0$ and $W=1$ its $W$ derivative is $a>0$. Thus $W$ is
smooth and positive near $(a,c,U,V)=(t,r,0,0)$. Monotonicity gives
the genuine inverse. The exact log density is

$$
\ell=-\log\sigma-y+\beta\log v+R,\qquad
R=(1-a)\log W-\log\big(1+V W^{1-a}(1-U W)^{c-1}\big).
$$

In a sufficiently small fixed neighborhood, $e=g+m>0$ gives
$\ell=\beta\log e+B(m,z)+R$ for smooth $B$ with bounded derivatives.
Write $D=e\,\partial_m$ at fixed $z$. Differentiating
$\log v=\log e+\log(a/t)-y$ shows that all derivatives of $U,V$
through order two in $D,\partial_z$ are
$O(e^\delta(1+|\log e|^2))$ for some uniform $\delta>0$. Consequently

$$
e^2\ell_{mm}=(D^2-D)\ell=-\beta+o(1),\quad
\|\ell_{mz}\|\le C/e,\quad \|\ell_{zz}\|\le C(1+|\log e|).
$$

Choose $\kappa>0$ with $e^2\ell_{mm}\le-2\kappa$.

## Compare to a reference fit

Assume $g+b\ge jg$ for the reference shift $b$, where $0<j\le1$.
Put $M=\max(g+b,g+m)$. Taylor expansion in $m$ at fixed $z$
costs at least $\kappa((m-b)/M)^2$ versus the tangent. Replacing its
slope by $\ell_m(b,0)$ adds at most $C|m-b|\|z\|/(jg)$.
Expand the rest in $z$ at $(b,0)$ and use the mixed derivative on the
segment from $0$ to $b$ to replace $\ell_z(b,0)$ by $\ell_z(0,0)$.
This gives

$$
\begin{aligned}
&\ell(m,z)-\ell(b,0)-(m-b)\ell_m(b,0)-\ell_z(0,0)\cdot z\\
&\qquad\le C_j\,\frac{m^2+b^2+\|z\|^2}{g}
-\kappa\left(\frac{m-b}{g+|m|+|b|}\right)^2.
\end{aligned}
$$

At $m=b$ the absolute remainder is at most $C_j(b^2+\|z\|^2)/g$.
The envelope is integrable since $g\ge p_{\rm true}^t$ and $t<1$.
The competing gap only needs to be positive. The reference derivative
sums to zero by location-only or scale-only stationarity.

Use information $L^\top I L$ and project in this metric onto $w\ge0$
if the slow shape is free at $r=-1$. Lean combines the [integrated Hessian](../../../lean/Asymptotics/Families/FKMLMultiScoreInfo.lean),
[trial support](../../../lean/Asymptotics/Families/FKMLMultiTrial.lean) and
[global comparison](../../../lean/Asymptotics/Families/FKMLMultiOptimizer.lean). The
[numerical check](check-comparison.js) compares the two inverse
representations and samples the sign of the scaled curvature.
