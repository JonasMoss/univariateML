# An analytic bound on the shape at nonnegative curvature and score

For [#80](https://github.com/JonasMoss/univariateML/issues/80). Use the [paralogistic profile notation](2026-12-16-paralogistic-bounds.md#the-intercept-and-the-shape-profile). We prove
$$
 F'\ge0,\quad F''\ge0\quad\Longrightarrow\quad u=a/(1+a)<.138 .
$$
The argument needs no interval subdivision program. The final table has seven rows of elementary logarithms. An [independent interval proof](2026-12-16-paralogistic-bounds.md#sharpening-to-u138) is also available.

## First reduce to two levels

The [elementary Jensen argument](2026-12-16-paralogistic-bounds.md#all-candidates-have-small-shape) gives $u<.28$ and $\rho\le u/2$ since $aEh+u(s-r)\le2$. We first improve this to $u<.22$. The [log-sum inequality](2026-11-25-paralogis-math-report.md#cheap-sufficient-sample-conditions) gives
$$
 s-r\ge(1-\rho)\log\frac{(1-u\rho)(1-\mu\rho)}{\mu u\rho^2}.
$$
The right side decreases in $\rho$. Using $aEh\ge-u\log(u\rho)$ and $\mu=1-u$ yields
$$
 2\ge -u\log(u^2/2)+u(1-u/2)H,\qquad
 H=\log\frac{4(1-u^2/2)(1-\mu u/2)}{\mu u^3}.
$$
On $[.22,.28]$ the right side is strictly increasing. Indeed $H>5$, $uH'>-3.2$ by direct differentiation and $-\log(u^2/2)>3$. At $.22$ the right side exceeds $2.005$.

Now apply just the [support reduction](2026-12-16-paralogistic-counts.md#reduction-to-two-levels), stopping before the step restoring stationarity. For clarity about dependencies, this step requires only $u<.22$, $T>1/u$ and the two inequalities $Ef\le2\mu$, $Eg\le-2\mu$ in that proof. Here $T>1/u$ follows from the curvature formula and $s>0$. We obtain a binary distribution at the same $u$ still satisfying both profile inequalities. Thus it suffices to rule out such binary distributions for $.138\le u<.22$.

## Binary constraints

Use only the [algebraic score and curvature identities](2026-12-16-paralogistic-bounds.md#two-levels-with-arbitrary-counts). With lower probability $x$, upper complementary probability $y$, lower mass $w$ and $v=1-w$, write
$$
\begin{aligned}
 L&=wx/(\mu u^2),\qquad R=vy/(\mu u^2),\\
 M&=1+\mu u(L-R),\qquad V=1+u^2(R-L),\\
 w&=uM,\qquad v=\mu V,\qquad x=\mu uL/M,\qquad y=u^2R/V,\\
 Z&=\log\frac{(1-x)(1-y)}{xy}
   =\log\frac{(1-\mu uR)(1-u^2L)}{\mu u^3 LR},\qquad z=uZ,\\
 b&=1-u^2L-\mu uR,\qquad k=u\log((1-x)/y).
\end{aligned}
$$
The conditions are
$$
\begin{aligned}
 D&=-a\log(1-x)+Vk+zb\le2,\\
 P&=2[L(1-x)+R(1-y)]+2zL(1-u^2L)(1-x-y)+z^2LR(1-x)(1-y)\le1 .
\end{aligned}
$$
Curvature gives $x\le\mu u/2<.09$, $y\le u^2/2<.025$. Therefore $L<.55$, $R<.52$, $.91<M<1.10$, $.973<V<1.026$ and $b>.88$.
In particular
$$
 1\ge P\ge(1.82+1.71z)L+1.95R,\qquad
 Z>\log\frac{.88\cdot7.8(1.82+1.71z)}{\mu u^3}
$$
by bounding $LR$ by the arithmetic-geometric mean inequality. This gives $Z>7.3$ even with $z$ replaced by zero, using $u\le.22$. Multiplying by $u$ gives $z>1.29$ after two substitutions. Indeed for a constant $c$ in place of $z$ on the right, $u$ times that logarithm increases in $u$ on this range, so evaluate at $.138$, first with $c=0$ to get $z>1.188$, then with $c=1.188$.

## It suffices to check the endpoint

Decrease $u$ to $.138$ keeping $L/\sqrt u$ and $R/\sqrt u$ fixed. We claim that both $D$ and $P$ decrease. Use dots for derivatives in $\log u$ along this curve, so we want positive derivatives. We have
$$
 X=\dot{\log x}=(1.5-a)/M<1.65,\qquad
 Y=\dot{\log y}=2.5/V<2.57,\qquad
 \dot{\log z}=1-\frac{X/(1-x)+Y/(1-y)}Z>.39.
$$
Both $X,Y$ are positive. The losses in the other logarithmic derivatives are bounded by
$$
\begin{aligned}
 -\dot{\log(1-x)} &<.164,\qquad -\dot{\log(1-y)}<.066,\\
 -\dot{\log(1-x-y)}&<.241,\qquad -\dot{\log(1-u^2L)}<.069,\\
 -\dot{\log b}&=\{2.5u^2L+(1.5-a)\mu uR\}/b<.24 .
\end{aligned}
$$
So each term of $P$ increases with $u$, as do $zb$ and $-a\log(1-x)$. Finally
$$
 \frac{\dot{(Vk)}}u=[1+3.5(V-1)]\log((1-x)/y)-V x X/(1-x)-2.5>0
$$
since $\log(.91/.025)>3.59$. These strict signs continue down to $.138$ since they hold wherever both constraints hold, and the bounds keep all variables in the physical domain.

## Seven elementary lower bounds at $u=.138$

Now $x<.06$, $y<.01$, $L<.54$, $R<.51$. Substituting $z>1.29$ into $P$ gives
$$
 L\le \frac{1-1.98R}{4.2+1.5R}.
$$
Thus $L<.24$, and $LR\le1/(7.92\cdot4.2)$. The exact formula for $Z$ gives $z>1.31$, using $1-\mu uR>.939$ and $1-u^2 L>.995$.

On each interval $l\le R\le h$ of the table set
$$
\begin{aligned}
 L_0&=\frac{1-1.98l}{4.2+1.5l},\qquad
 x_0=\frac{\mu u L_0}{1-.51\mu u},\qquad y_0=\frac{u^2 h}{1-u^2L_0},\\
 A&=2(1-x_0)+2(1.31)(1-u^2L_0)(1-x_0-y_0)
      +(1.31)^2(1-x_0)(1-y_0)l,\\
 B&=2(1-y_0),\qquad b_0=1-u^2L_0-\mu u h,\qquad V_0=1+u^2(l-L_0),\\
 C&=\frac{(1-\mu u h)(1-u^2L_0)A}{\mu u^3}.
\end{aligned}
$$
We have $L\le L_0$, $x\le x_0$, $y\le y_0$ and $1\ge P\ge AL+BR$. Thus $Z\ge\log(C/[R(1-BR)])$. Using the original second-level term $-uV\log y$ in $D$ and dropping the nonnegative first-level contribution gives
$$
 D\ge u\left[b_0\log\frac C{R(1-BR)}+V_0\log\frac{V_0}{u^2 R}\right].
$$
The right side is strictly convex on $0<R<1/B$. Its minimum on the allowed part of the row occurs at $(V_0+b_0)/(B(V_0+2b_0))$ clipped to $[l,h]$.

| $l$ | $h$ | Lower bound on $D$ |
|---:|---:|---:|
| 0 | .25 | 2.0165 |
| .25 | .30 | 2.0115 |
| .30 | .34 | 2.0037 |
| .34 | .37 | 2.0017 |
| .37 | .40 | 2.0024 |
| .40 | .45 | 2.0075 |
| .45 | .51 | 2.0522 |

For example, reduce each log argument to $[1,2]$ by powers of two and use $2\sum_{j=0}^9 t^{2j+1}/(2j+1)$ with $t=(x-1)/(x+1)$ as a lower bound for $\log x$, including for $\log 2$. The error is at most $2t^{21}/(21(1-t^2))$. The [rational calculation](2026-12-16-paralogistic/shape.py) reproduces the rows. All contradict $D\le2$, completing the proof.
