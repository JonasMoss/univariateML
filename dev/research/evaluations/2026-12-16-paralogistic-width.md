# Two sharp bounds on paralogistic shapes

For [#80](https://github.com/JonasMoss/univariateML/issues/80). Take a nonconstant positive sample with any positive frequency weights. Shape and scale are both free. The results also apply to inverse paralogistic after reciprocation.

* **Every stationary fit** lies in a single open shape interval $(b/2,b)$, where $b$ is determined by a strictly monotone scalar equation. The factor two is sharp even for two local maxima on two levels.
* **Every global fit** lies in $(a_{\rm last}/\sqrt e,a_{\rm last}]$, where $a_{\rm last}$ is the largest stationary shape, whether or not it wins. In particular any two winning shapes have ratio strictly below $\sqrt e$. The constant is sharp already for two levels.
* More generally, if stationary shapes $a_1<a_2$ have $a_2/a_1\ge\sqrt e$, the larger shape has strictly greater likelihood.

These are finite-sample statements. They use only analytic inequalities. In particular the second bound strengthens the [asymptotic ratio bound](2026-12-16-paralogistic-clusters.md#what-equality-requires). Neither bound limits the number of peaks inside the interval.

## A monotone bracket for all stationary shapes

Use the [profile notation](2026-12-16-paralogistic-bounds.md#the-intercept-and-the-shape-profile). Thus $E$ is empirical averaging, $y=\log x$, $z=a(y-\theta)$ with $\theta$ the optimizing log scale, $h(z)=\log(1+e^z)$, $p=h'$, $q=p(1-p)$, $\mu=Ep=1/(1+a)$ and $u=1-\mu$. Put
$$
 s=E[pz]/\mu,\qquad r=E[(1-p)z]/u,\qquad
 I=E[h-pz],\qquad K=E[(p/\mu-1)y]=\mu(s-r).
$$
Here $I$ is mean binary entropy. The shape profile has derivative $F'=2/a-K-Eh$. By the [positive covariance calculation](2026-12-16-paralogistic.md#free-scale-and-the-order-of-all-winning-shapes) at power one, $K$ is positive and strictly increasing. Also $K$ is bounded by the log range since it is a difference of weighted means.

Define $L(a)=\log(1+1/a)=-\log u$. We have
$$
 L(a)<Eh<K+L(a).
$$
The first inequality is strict Jensen applied to $-\log(1-p)$. For the second, $Eh-K=I+\mu r$. Strict concavity gives $I<-\mu\log\mu-u\log u$, and $r\le\log(\mu/u)$ follows by Jensen on $e^z$ under the weights proportional to $1-p$.

Let $b$ be the unique solution of
$$
 K(b)=2/b-L(b).
$$
The right side decreases strictly from infinity to zero. For $a\ge b$ we have $F'<0$. For $a\le b/2$,
$$
 F'>2/a-2K(a)-L(a)\ge 2L(2a)-L(a)>0
$$
because $(1+1/(2a))^2>1+1/a$. Hence the open bracket. Each evaluation of $K$ needs only the usual monotone intercept equation. No stationary point is needed to define $b$.

## Comparing heights

At a stationary shape the score gives $2=2us-ur+aI$. Substitution into the profile yields
$$
 F=2\log a-2+B,\qquad
 B=us-I=1+ur/2-(1+a/2)I .
$$
We prove $B_1-B_2<1$ for any ordered pair of stationary shapes. This suffices for the height comparison.

### Upper bound at the smaller shape

At any stationary shape
$$
 1-B\ge I-ur/2\ge (1/2+\log 2)u>1.19u .
$$
Indeed divide the middle expression by $u$ and use the weights proportional to $1-p$. The integrand becomes
$$
 g(z)=h(z)-z/2+e^z h(-z).
$$
It tends to infinity at both ends and $g'=e^z h(-z)-1/2$. At a minimum the last term in $g$ is $1/2$, and $h(z)-z/2=\log(2\cosh(z/2))\ge\log 2$.

### A low-probability group at the larger shape

There is a stationary $a_*\in[a_1,a_2]$ with $F''(a_*)\ge0$. Either an endpoint suffices or both endpoints are strict local maxima with a minimum between. The [elementary candidate bounds](2026-12-16-paralogistic-bounds.md#all-candidates-have-small-shape) give
$$
 u_*<.28,\qquad C_*=E q_* \le\mu_*u_*^2/2.
$$
The bracket just proved gives $a_2<2a_1\le2a_*$, so $m=\mu_2>9/16$. For $a\in[a_*,a_2]$ the logit derivative satisfies
$$
 az'=z-T,\qquad T=\frac{E[q(z+\mu/p)]}{E q}\ge1+\mu+\log\mu>0.98
$$
by minimizing over $z$. Thus logits starting at or below $.98$ cannot increase past their starting values. For higher starting logits use $p_2\le1$. In either case $p_2\le(1+e^{-.98})p_*$. Under the probability weights with density $(1-p_*)/u_*$ the mean of $p_2$ is therefore
$$
 x=\frac{E[(1-p_*)p_2]}{u_*}
 \le (1+e^{-.98}) C_*/u_* <.14.
$$
Here $u_*(1-u_*)\le .28\cdot .72$.

### Lower bound at the larger shape

For $0<t<1$ set
$$
 f_m(t)=-(1-m)\log(1-t)+t\log t+(1-t)\log(1-t).
$$
Then $mB_2=E f_m(p_2)$ since $B=aEh-(1+a)I$. This function is strictly convex. Subtract its tangent at $m$ to obtain the nonnegative function
$$
 D_m(t)=t\log(t/m)+(m-t)\left(1+\log\frac{1-t}{1-m}\right).
$$
Since $Ep_2=m$ and $f_m(m)=m\log m$, retain just the portion with weights $1-p_*$ and apply Jensen. This gives
$$
 m B_2=m\log m+E D_m(p_2)\ge m\log m+u_*D_m(x)
 \ge m\log m+u_1D_m(.14).
$$
For $9/16\le m<1$,
$$
 D_m(.14)>(1+m)\sqrt m-1.19m .
$$
At $9/16$ the left side exceeds $.513$ and the right side is $.5025$. The left derivative with respect to $m$ is
$1-.14/m+\log(.86/(1-m))+(m-.14)/(1-m)>1$,
whereas the right derivative $(1+3m)/(2\sqrt m)-1.19$ is less than one. The numerical log comparisons here and above follow for example from the [log series with remainder](2026-12-16-paralogistic-bounds.md#a-tie-at-eight-observations).

Finally $-m\log m\le(1-m)\sqrt m$ by $2\sinh(t/2)\ge t$ for $t=-\log m$. The factor-two bracket implies
$$
 \frac{1-m}{u_1}=1+(a_2/a_1-1)m<1+m.
$$
Combining yields $B_2>-1.19u_1$ and hence $B_1-B_2<1$. Thus $F(a_2)-F(a_1)>2\log(a_2/a_1)-1$, proving the assertions.

## Sharpness

For the stationary bound use log levels $-1/\epsilon^2,0$ of masses $\epsilon w,1-\epsilon w$, with rational $1<w<\sqrt2$ and sufficiently small rational $\epsilon>0$. Put $a=\epsilon r$. After subtracting $2\log\epsilon$ the profile converges locally with two derivatives to
$$
 2\log r-r^2\quad (0<r<w),\qquad
 2\log r-wr\quad (r>w)
$$
by the [intercept calculation on each branch](2026-12-16-paralogistic.md#passing-from-knots-to-smooth-maxima). Both strict maxima persist since $1<w<2/w$. The shape ratio tends to $2/w$. Taking $w$ arbitrarily close to one proves sharpness.

For the winning bound the [two-level exact tie construction](2026-12-16-paralogistic.md#equalizing-the-heights-with-integer-counts) has limiting scaled shapes $1,\sqrt e$. In both arguments the weights can be cleared to integer counts. Neither limiting ratio is attained.
