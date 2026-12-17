# Exactly when two paralogistic levels can tie

For [#80](https://github.com/JonasMoss/univariateML/issues/80). Both parameters free. Write $w$ for the fraction at the lower of two distinct positive levels, and $\Delta$ for the log of their ratio, larger over smaller. For inverse paralogistic use the fraction at the higher level instead.

**Theorem.** There is a single critical fraction $w_c$. Its numerical value is about $0.13252673288819$.

* For $0<w<w_c$ there is exactly **one** spacing $\Delta_*(w)$ with two global fits. The larger shape wins for smaller spacings and the smaller shape wins for larger spacings when both peaks exist. Each of the two peaks at the tie is nondegenerate.
* For $w\ge w_c$ every positive spacing has a unique fit. Only at $w=w_c$ and one particular spacing is this maximum degenerate. The first nonzero shape derivative of the profile there is the fourth, which is negative.

The defining equations below are exact. The classification uses the [analytic shape bound](2026-12-16-paralogistic-shape.md) and [fourth derivative estimate](2026-12-16-paralogistic-bounds.md#the-fourth-derivative-at-a-turn-of-the-curvature). The decimal is for orientation. In particular $1/8<w_c<1/7$, consistent with the first possible tie at eight observations.

## Shape as a parameter for stationary fits

Use $a$ for shape, $u=a/(1+a)$, $\mu=1-u$, $v=1-w$. Write $F(a,\Delta,w)$ for the log likelihood profiled over scale. For each $u,w\in(0,1)$ there is a unique stationary spacing $\Delta=C(u,w)$ by the [power-path proof](2026-12-16-paralogistic.md#free-scale-and-the-order-of-all-winning-shapes) applied to log levels zero and one. It is analytic, tends from infinity to zero as $u$ increases from zero to one, and $F_{a\Delta}<0$. Thus $F_a$ has the sign of $C-\Delta$.

At the optimizing intercept let $x$ be the logistic probability at the lower level and $y$ the complementary probability at the higher level. Recall the [two-level score and curvature](2026-12-16-paralogistic-bounds.md#two-levels-with-arbitrary-counts). Define
$$
\begin{aligned}
 S&=\mu u^2,\qquad L=wx/S,\qquad R=vy/S,\qquad Q=L(1-x),\qquad N=R(1-y),\\
 z&=u\log\frac{(1-x)(1-y)}{xy}=ua\Delta,\qquad b=1-u^2 L-\mu u R,\\
 D&=a[-w\log(1-x)-v\log y]+zb,\\
 P&=2(Q+N)+2zL(1-u^2 L)(1-x-y)+z^2 QN.
\end{aligned}
$$
Then $aF_a=2-D$ and $a^2F_{aa}=(1-P)/(Q+N)$. In particular $C_u$ is a strictly positive smooth factor times $1-\widehat P$, where $\widehat P(u,w)$ denotes $P$ at $\Delta=C(u,w)$.

We determine the whole curve of degenerate stationary fits
$$
 D=2,\qquad P=1 .
$$
Its image in $(u,w)$ is the zero set of $\widehat P-1$. We first give it a global parameter and then prove that $w$ has exactly one turn on it.

## A direction along which the curvature changes sign

Use coordinates $u,t=L+R,c=L/(L+R)$. They are smooth with smooth inverse on the physical open domain. Indeed the intercept equation $u=w-wx+vy$ gives
$$
 M=1+\mu u(L-R),\quad V=1+u^2(R-L),\quad
 w=uM,\quad v=\mu V,\quad x=\mu u L/M,\quad y=u^2 R/V.
$$
Require $u,w\in(0,1)$, $L,R>0$ and $x,y>0$, $x+y<1$. The logits determine $\Delta=z/(ua)$ and give the optimizing intercept.

In the rest of this section evaluate all derivatives at $D=2,P=1$. Write $A=\partial_{\log u}$ and $B=\partial_{\log t}$ holding the other coordinates fixed, in particular $c$. We will show
$$
 BD<0,\qquad \mathcal D P>0,\qquad \mathcal D w>0,
 \qquad \mathcal D=A+J B,\quad J=-AD/BD .
$$
Thus $\mathcal D$ is tangent to the stationary surface $D=2$.

### Bounds used for differentiation

The [candidate bound](2026-12-16-paralogistic-bounds.md#sharpening-to-u138) gives $u<.138$. Since $Q+N\le1/2$, $x\le\mu u/2$ and $y\le u^2/2$, we have
$$
 x<.06,\quad y<.01,\quad L<.54,\quad R<.51,\quad
 .935<M<1.065,\quad .989<V<1.011,\quad b>.925 .
$$
Set $k=u\log((1-x)/y)$, so $0<k<z$. Then
$2=-a\log(1-x)+Vk+zb$, giving $.98<z<2.17$.

For $E=A,B$ use $X_E=E\log x$, $Y_E=E\log y$, $T_E=X_E/(1-x)+Y_E/(1-y)$. Direct differentiation gives
$$
\begin{array}{c|ccccc}
 E& X_E&Y_E&Ew& Ez& Eb\\ \hline
 A&(1-a)/M&2/V&u+(2-a)S(L-R)& z-uT_A&-2u^2L-(1-a)\mu uR\\
 B&1/M&1/V&S(L-R)&-uT_B&-u^2L-\mu uR
\end{array}
$$
In particular $T_A<3.2$, $1.92<T_B<2.17$, $0<Aw<1.13u$ and $|Ab|<.083$. Now
$$
 ED=1_{\{E=A\}}\frac{2-zb}{\mu}
 +a\left(\frac{wxX_E}{1-x}-vY_E\right)
 -\frac{k}{\mu} Ew+b Ez+z Eb .
$$
This gives
$$
 .70<AD<2.33,\qquad 2.59<-BD/u<4.6 .
$$
For detail, $vY_A=2\mu$ and $vY_B=\mu$. For the lower bound on $AD$ use
$2-2(.138)-2.17(1.13)(.161)-3.2(.138)-2.17(.083)>.70$.
For the upper bound use $2/.862+.161(.15)(.06)(1.07)/.94<2.33$. For $-BD/u$ the bounds follow from
$$
 1-\frac{(.15)(.06)(1.07)}{(.862)(.94)}
 -2.17(.138)(.54)+.925(1.92)>2.59,\qquad
 1+2.17(.138)(.54)+2.17+2.17(.54)<4.6 .
$$

### Signs on the stationary surface

It follows that $J>1$ and $uJ<.91$. In particular
$$
 \mathcal D w/u=1+\mu(L-R)[(2-a)u+uJ]>0.
$$
Termwise logarithmic differentiation gives
$$
\begin{aligned}
 \mathcal D\log z &>.54-.31J,\\
 \mathcal D\log Q,\ \mathcal D\log N &>J-.07(1+J),\\
 \mathcal D\log(1-x-y)&>-.10-.09J,\qquad
 \mathcal D\log(1-u^2L)>-.011(2+J).
\end{aligned}
$$
Indeed use $\mathcal D\log z=1-u(T_A+JT_B)/z$, $\mathcal D\log x\le1.07(1+J)$ and $\mathcal D\log y\le1.012(2+J)$. Each positive summand of $P$ therefore increases strictly along $\mathcal D$. This proves the claimed signs.

## A single curve with a single highest weight

The signs imply that the Jacobian of $(D,P)$ in $(\log u,\log t)$ is nonsingular on the joint level set. Hence each solution is locally an analytic graph over $0<c<1$.

Over any compact subinterval of $0<c<1$ the solution set is compact. Indeed $t$ is bounded above and separated from zero by the formula for $P=1$ with bounded $z,L,R$, so both $L,R$ stay positive and bounded away from zero there. If $u$ tended to zero, $x$ and $y$ would have orders $u$ and $u^2$, forcing $z\to0$, impossible. All other boundaries are excluded by the displayed bounds. Thus the finite number of solutions over $c$ is locally constant, by compactness and the local graphs.

There is at least one solution. The [eight-observation tie](2026-12-16-paralogistic-bounds.md#a-tie-at-eight-observations) gives two nondegenerate local maxima, with a stationary minimum between. Equivalently, $C$ has two decreasing crossings of a horizontal line, so $C_u$ vanishes somewhere. At $c=1/2$ we have $w=u$ identically. Along the unique stationary spacing at $w=u$, every zero of $\widehat P(u,u)-1$ crosses strictly upwards by $\mathcal D P>0$ and $\mathcal D u=u$. There is at most one such zero. Consequently there is exactly one solution for every $0<c<1$.

As $c$ tends to either endpoint, $w(c)$ tends to zero. Otherwise $u$ stays away from zero on a subsequence and one of $x,y$ tends to zero, contradicting bounded $z$. Thus the positive function $w(c)$ has an interior maximum.

At any critical point of $w(c)$ the tangent in $(u,w)$ is nonzero and horizontal. Therefore $\widehat P_u=0$ and $\widehat P_w>0$ by $\mathcal D P>0$ and $\mathcal D w>0$. Here $C_u=C_{uu}=0$, so $\widehat P_{uu}$ is just the second $u$ derivative at fixed $w,\Delta$, and likewise for the first derivative. At fixed spacing $F_{aa}=F_{aaa}=0$ here by the curvature formula. Both extreme levels have $q<.1$, so the [fourth derivative estimate](2026-12-16-paralogistic-bounds.md#the-fourth-derivative-at-a-turn-of-the-curvature) gives $F_{aaaa}<0$. The curvature formula now yields $\widehat P_{uu}>0$. Hence $w''(c)=-\widehat P_{uu}u'(c)^2/\widehat P_w<0$. Every critical point is a strict maximum, so there is exactly one. Define $w_c$ to be its value.

## Reading off the fits

For $w>w_c$ the spacing curve $C$ is strictly decreasing with no horizontal tangent. At $w=w_c$ it remains strictly decreasing, with a single horizontal inflection where $C_{uuu}<0$. At that spacing $F_a$ has a zero of order three with negative leading coefficient since it is a positive smooth factor times $C-\Delta$. This gives the quartic maximum.

For $0<w<w_c$ there are exactly two simple turns. The curve decreases, increases and decreases, as follows from its endpoint limits and the two transverse intersections of the weight line with the degeneracy curve. Between the two turning spacings there are two nondegenerate maxima separated by a minimum. At either turning spacing the merged stationary point is not a maximum, since its score keeps the same sign on both sides. Thus the surviving maximum strictly dominates at that endpoint. The larger-shape height minus the smaller-shape height is continuous and decreases strictly by $F_{a\Delta}<0$. Its endpoint limits have opposite signs, giving exactly one tie. The strict bounds on $w_c$ follow from the eight-observation tie and the exclusion of even a degenerate stationary point at $w\ge1/7$.

## The least spacing for a degenerate stationary point

The same point of the curve minimizes $\Delta$, strictly. To see this write $z_1,z_2$ for the logits, $g=1-x-y$ and $Z=z_2-z_1=z/u$. At fixed $u,\Delta$ the intercept derivative in $w$ is $g/(Eq)$ by the intercept equation. Differentiating $D=aEh+E[(p/\mu-1)z_i]$ where $p$ denotes the logistic and $q=p'$, we obtain
$$
 \mu D_w=g(T-z_1)-(u-y)Z-k,\qquad
 T=\frac{E[q z_i]+\mu u}{E q},\quad k=u\log((1-x)/y).
$$
Indeed the direct change in weights gives $-(\mu-x)z_1-(u-y)z_2-k$ and the intercept change adds $gT$. On the degeneracy curve $T-z_1\ge 2/u$ since $Eq\le\mu u^2/2$. Thus $\mu D_w>.93(2/u)-2z>0$. Also $D_\Delta>0$ by the strict mixed derivative. Hence $C_w<0$ there. Along the curve $d\Delta/dc=C_w\,dw/dc$ since $C_u=0$. This gives the unique minimum $\Delta_c$ at $w_c$.

In particular any two-level stationary point with nonnegative curvature requires $w\le w_c$ and $\Delta\ge\Delta_c$, with equality in either bound only at the critical point. Indeed on the increasing arc of $C$ the spacing lies between the two turning spacings. Both turning spacings tend to $\Delta_c$ as $w$ increases to $w_c$, so the tie spacing also tends to $\Delta_c$.

## Enclosing the critical point

Use the three equations
$$
 D-2=P-1=\det\frac{\partial(D,P,w)}{\partial(u,L,R)}=0 .
$$
The determinant vanishes exactly at a critical point of $w$ on the regular curve. The [interval check](2026-12-16-paralogistic/folds.py) gives
$$
 .13252673288818<w_c<.13252673288819,\qquad
 62.47587487392<\Delta_c<62.47587487393.
$$
Run `python3 folds.py` in the companion directory with SymPy and mpmath. SymPy differentiates the equations exactly. The script evaluates expressions by interval arithmetic including the logarithms, with all constants supplied as integers, rationals or decimal strings. For the system $G$ and the decimal center $p$ in the script, put $A=G'(p)^{-1}$. An interval determinant check justifies the inverse. For the closed cube $B$ of radius $10^{-25}$ around zero the script verifies
$$
 -AG(p)+[I-A G'(p+B)]B\subset\operatorname{int}B.
$$
Thus $s\mapsto s-AG(p+s)$ maps $B$ into itself by the mean value formula. A fixed point gives a physical solution. Uniqueness follows from the curve argument above.
