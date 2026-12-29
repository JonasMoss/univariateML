# Sinh–arcsinh likelihood limits and geometry

[Conditional limits #154](https://github.com/JonasMoss/univariateML/issues/154)
· [Coverage #151](https://github.com/JonasMoss/univariateML/issues/151)
· [Family dossier](../../../univariateML-cpp/include/cppunivariate/distributions/sas/README.md)
· [Original likelihood derivation](2026-12-29-sas.md)

Let $U=\operatorname{asinh} Z$ for standard normal $Z$. Its density
is $\exp(g(u))/\sqrt{2\pi}$ with
$g(u)=\log\cosh u-\sinh^2(u)/2$. Write $H=-g'=\sinh^2 u\tanh u$,
a strictly increasing odd function. The model has quantile transform
$X=\mu+\sigma\sinh((U+\epsilon)/\delta)$ for $\sigma,\delta>0$.
At $x_i$ write $y_i=x_i-\mu$, $h_i=\sqrt{\sigma^2+y_i^2}$,
$a_i=\operatorname{asinh}(y_i/\sigma)$, $u_i=\delta a_i-\epsilon$.
The average log likelihood apart from $-\log(2\pi)/2$ is
$$
 \log\delta-\overline{\log h}+\overline{g(u)}.
$$

## Two-level comparisons

These tests concern **held location and free scale**, without hits.
First let $\delta$ be free. If all distances equal $r>0$, put
$a=\operatorname{asinh}(r/\sigma)>0$, $t=\delta a$.
Then $\delta/h_i=(t/r)\tanh(a)/a$ and $u_i=\operatorname{sign}(y_i)t-\epsilon$.
At fixed $t,\epsilon$ the factor $\tanh(a)/a<1$ approaches one
as scale diverges. The supremum is the likelihood of
$$
 X=\mu+b(\epsilon+U),\qquad b=r/t .
$$
It is finite with held $\epsilon$ or with both signs observed,
by strict concavity of $\log t+\overline{g(\operatorname{sign}(y)t-\epsilon)}$
and the [shape coercivity argument](2026-12-29-sas.md#shape-parameters).
With free $\epsilon$ and only one sign this is the original constant
sample spike. The held-asymmetry root equates
$t[pH(t+\epsilon)+(1-p)H(t-\epsilon)]$ to one, where $p$ is the
fraction below $\mu$. The derivative changes sign between zero
and $|\epsilon|+2$.

Now let both shapes be free and consider two levels $l<h$ of
frequencies $p,q=1-p$. Write $a_l=m-t,\ a_h=m+t$ with $t>0$.
Optimizing the two shapes amounts to choosing ordered values of
$u_l,u_h$. Apart from constants this gives
$$
 \max_{A+B>0}\{\log(A+B)+p g(-A)+q g(B)\}
 -\log(2t h_l^p h_h^q).
$$
The unique solution has $A,B>0$ and
$p H(A)=q H(B)=1/(A+B)$. For $p\ge q$ eliminate $B=1/(pH(A))-A$.
The remaining difference $qH(B)-pH(A)$ is strictly decreasing
from infinity to a negative value by $A=2$. Exchange the two
roles when $q>p$. The same two numbers give the location-scale
fit of $U$ to any ordered pair, with scale equal to its gap divided
by $A+B$ and location $A$ scales above the lower level.

Put $z=\tanh t$, $K=(l+h-2\mu)/(h-l)=\tanh m/\tanh t$. Since
$h-l=2\sigma\cosh m\sinh t$, the quantity to **minimize** is
$$
 F=\frac{2t h_l^p h_h^q}{h-l}
   =\frac{\operatorname{atanh} z}{z}(1-Kz^2)^p(1+Kz^2)^q .
$$

* If the levels straddle $\mu$ with ratio of larger to smaller
  distance at most $3/2$, then $|K|\le1/5$. Therefore
  $F\ge(1+z^2/3)(1-z^2/5)>1$ at every finite scale. The infimum
  one is approached at infinite scale. The fitted limit is $M+bU$
  with location and scale given by the two-level fit above.
* If both are on the same side, reflect if necessary to take
  $\mu<l$. Suppose $p\ge1/2$. For equal weights the same expression
  is
  $$
  \frac{t}{\sinh t}\sqrt{1+\frac{\sinh^2 t}{\cosh^2 m}}.
  $$
  As $\sigma$ decreases to zero, $2t$ increases to
  $\log((h-\mu)/(l-\mu))$ by integrating $1/\sqrt{y^2+\sigma^2}$
  over the gap. Also $m\to\infty$. The first factor decreases
  strictly and the second exceeds one with limit one. For larger
  $p$ multiply by $[(1-Kz^2)/(1+Kz^2)]^{p-1/2}$, also nonincreasing.
  Only the zero-scale limit can win. Fit $M+bU$ to log distances,
  so the limiting variable is $\mu+\exp(M+bU)$ or its reflection
  about $\mu$. The log likelihood includes the log-distance Jacobian.

## Small log range

Keep location held outside the sample, $\delta$ held, and
$\sigma,\epsilon$ free. Reflect to use $r_i=|y_i|>0$ on the
positive side. The best zero-scale limit has
$\log r=M+U/\delta$. Put $v_i=\delta(\log r_i-M)$ at the optimum,
so $\sum H(v_i)=0$. This determines a unique $M$ between the extreme
log distances, including their common value for constant data.

At finite scale set
$$
 D_i=\log((1+\sqrt{1+\sigma^2/r_i^2})/2),\qquad
 E_i=\tfrac12\log(1+\sigma^2/r_i^2).
$$
Then $0<D_i<E_i$ and $u_i=v_i+\delta D_i+c$ for a common shift
$c$. Concavity bounds the gain in total log likelihood over the
limit by $\sum(-\delta H(v_i)D_i-E_i)$, strictly negative if
$\delta H(w)\le1$ for $w=\delta\log(r_{\max}/r_{\min})$.
The fitter uses $w\le1/2$ and $\delta w^3\le1/4$,
since $H(w)\le2w^3$ there. This includes constant data. The
limiting likelihood is approached by taking
$\epsilon=\delta(\log(2/\sigma)+M)$ after reflection to the positive
side. Failing this sufficient test says nothing about attainment.
