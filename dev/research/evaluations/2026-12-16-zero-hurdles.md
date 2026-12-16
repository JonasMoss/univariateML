# Zero truncation and zero modification with fixed parents and the logarithmic series

[Issue #80](https://github.com/JonasMoss/univariateML/issues/80) asks for every
global maximum. Here are the remaining four implemented zero-truncation
masks and twelve zero-modification masks. We count parameter vectors and
require positive likelihood. All statements concern exact real arithmetic
and nonempty samples of nonnegative integer counts.

## Fixed parent

Write $z$ for the number of zeros and $x_1,\ldots,x_k$ for the positive
counts. Let $g$ be the specified positive law, including the endpoints in
the following table. An atom at $j$ permits only $j$ among positive counts.

| Parent | Held domain | Positive support and endpoint law |
| --- | --- | --- |
| Poisson | $\lambda\ge 0$ | All positive integers for $\lambda>0$. At zero use the atom at one. |
| Geometric | $0<p\le 1$ | $p(1-p)^{x-1}$ for $x\ge1$. At $p=1$ use the atom at one. |
| Binomial | integer $N\ge1$, $0\le p\le1$ | $1,\ldots,N$ in the interior. At $p=0$ use the atom at one and at $p=1$ the atom at $N$. |
| Negative binomial | $r\ge0$, $0<p\le1$ | All positive integers for $p<1$, including the logarithmic series with $\theta=1-p$ at $r=0$. At $p=1$ use the atom at one for every $r$. |
| Logarithmic series (modified only) | $0\le\theta<1$ | All positive integers for $\theta>0$. At zero use the atom at one. |

For a parent mass $f$ with $f(0)<1$ the first four laws are
$g(x)=f(x)/(1-f(0))$ on positive integers. The other values follow by
continuity. For instance the conditional mass of one tends to one as
$\lambda\downarrow0$ or binomial $p\downarrow0$ by cancellation of the
linear term in the denominator. For the negative binomial the mass at
$x\ge1$ is

$$
\frac{r(r+1)\cdots(r+x-1)}{x!}\frac{(1-p)^x}{p^{-r}-1}.
$$

At fixed $p<1$, division by $r$ gives $(1-p)^x/[x(-\log p)]$ in the
limit. As $p\uparrow1$ the mass of one tends to one, also on that
logarithmic edge.

Zero truncation requires $z=0$. With every parent parameter held the
likelihood is the single value $L=\prod_i g(x_i)$. Thus exactly one
positive fit exists iff every observation lies in the specified support.

For zero modification, $w=p_0$ is the **total** probability of zero. The
likelihood is

$$
w^z(1-w)^k L,\qquad 0\le w\le1,
$$

with empty products and zeroth powers equal to one. Compatibility means
that the parent is in its declared domain, each positive count has positive
mass and a held $w$ satisfies $w\in[0,1]$, $w>0$ if $z>0$ and $w<1$ if
$k>0$. On all-zero data the positive support test is vacuous.

For a compatible hold retain $w$. For free $w$ the unique maximizer is
$z/(z+k)$. When both counts are positive the log derivative has the sign
of $z-(z+k)w$ and both endpoints lose. When one count vanishes the
factor is strictly monotone, with maximum at the included endpoint.
This gives the unique maximizing vector for each compatible fixed parent,
including all-zero samples. An incompatible support or weight gives no
positive likelihood anywhere. There is no unattained positive supremum.

## Logarithmic series with free shape

The same weight calculation applies. A compatible held weight or the
optimal free weight has strictly positive Bernoulli factor. If $k=0$,
every $\theta\in[0,1)$ maximizes, even for a held $0<w<1$. The likelihood
is then $w^z$. If $k>0$, maximizing over $\theta$ amounts to fitting

$$
g_\theta(x)=\frac{\theta^x}{x[-\log(1-\theta)]}
\quad(0<\theta<1),\qquad g_0(x)=\mathbf1_{\{x=1\}}.
$$

If all positive counts equal one, $-\log(1-\theta)>\theta$ at every
interior point, so only $\theta=0$ wins. The ordinary logarithmic-series
model excludes this point and has an unattained supremum on ones.

Otherwise $\bar x>1$ and the endpoint has likelihood zero. Put
$u=-\log(1-\theta)$. The mean positive log likelihood has derivative

$$
\frac{1}{\theta}\left(\bar x-\frac{e^u-1}{u}\right).
$$

The secant slope $(e^u-1)/u$ increases strictly from one to infinity by
strict convexity and exponential growth. The unique mean match therefore
gives the unique global maximum. Every compatible sample attains. In the
all-zero case one can still send $\theta$ to one along a sequence of
maximizers.

For example, $(0,1,1)$ gives exactly $(\theta,w)=(0,1/3)$ with both
parameters free. On $(0,0)$ the maximizing set is $[0,1)\times\{1\}$,
or $[0,1)\times\{0.4\}$ if $w$ is held at $0.4$. On $(0,2)$ a hold
$\theta=0$ is incompatible.

## Formal scope

[ZeroHurdle.lean](../../lean/UnivariateML/Family/ZeroHurdle.lean) proves
the singleton and weight arguments for arbitrary fixed positive-part
likelihoods. The support table supplies the compatibility hypothesis for
each family. The Lean declarations do not derive that table from the
parent mass functions. For the free logarithmic shape the theorem uses
the positive sample and zero count explicitly, combining the
[interior mean equation](../../lean/UnivariateML/Family/Discrete2.lean)
with the [hurdle factorization](../../lean/UnivariateML/Family/Zero6.lean)
and the included endpoint. These proofs make no claim about floating-point
error or iteration budgets.
