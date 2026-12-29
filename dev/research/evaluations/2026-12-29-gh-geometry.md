# Generalized hyperbolic likelihood and geometry

Follow-up to the [initial evaluation](2026-12-28-gh.md) for
[#155](https://github.com/JonasMoss/univariateML/issues/155) and
[#151](https://github.com/JonasMoss/univariateML/issues/151).
Use its $Z$ integral and write $Y=X-\mu$, $y=x-\mu$,
$r=\sqrt{\delta^2+y^2}$, $\gamma^2=\alpha^2-\beta^2$. Then
$$
f(x)=\frac{e^{\beta y}Z(\lambda-1/2,r^2,\alpha^2)}
           {\sqrt{2\pi}Z(\lambda,\delta^2,\gamma^2)},\qquad
Y=\beta W+\sqrt W U,\quad W\sim{\rm GIG}(\lambda,\delta^2,\gamma^2)
$$
with $U$ independent standard normal. All holds here fix admissible
interior coefficients. The limiting law can be outside that domain.

## Joint spikes

The [fixed-rate test](2026-12-28-gh.md#the-spike) misses a second
mechanism. Take the minimum as location, with $m$ hits among $n$ data.
Let $\alpha=t,\ \beta=t-c,\ \delta=1/t$ for fixed $c>0$. At a hit,
substitution $w=u/t^2$ gives a numerator proportional to $t^{1-2\lambda}$.
At each miss the large-argument Bessel equivalent gives
$\sqrt{2\pi}\,t^{-\lambda}y^{\lambda-1}e^{-cy}$ for the tilted numerator.
The denominator $Z$ is equivalent to
$\Gamma(\lambda)(ct)^{-\lambda}$ for positive index, $\log t$ at zero
and $\Gamma(-\lambda)(2t^2)^{-\lambda}$ for negative index. Thus the
likelihood, up to a factor converging to a strictly positive constant, is

| Index | Likelihood |
| --- | --- |
| $\lambda>0$ | $t^{m(1-\lambda)}$ |
| $\lambda=0$ | $t^m/(\log t)^n$ |
| $\lambda<0$ | $t^{m+\lambda(n-m)}$ |

Reflection gives the maximum. This needs both rates and scale free,
and location free or held at the chosen extreme. For example, at
$\lambda=-0.6$ two zeros followed by $1,2,3$ give exponent $0.2$,
where the fixed-rate exponent was $-1.6$. Equality alone gives no
divergence. A fused multiply-add preserves the sign near equality.

For a constant sample at displacement $y$, the rates alone suffice.
Fix the remaining coefficients, take $\gamma=t$, $\beta=ty/\delta$
and $\alpha=tr/\delta$. In the two Bessel equivalents the exponential
terms cancel since $\beta y-\alpha r+t\delta=0$. The remaining density
is asymptotic to $\sqrt{t\delta/(2\pi r^2)}$, including for $y\ne0$.

## Constant data

Hold $\alpha$ and $\lambda>1/2$, and free $\delta$. At a held central
hit the conditional density $(2\pi W)^{-1/2}e^{-\beta^2W/2}$ decreases
strictly in $W$. Increasing $\delta$ increases $W$ in likelihood ratio
order. Increasing $|\beta|$ does likewise and reduces the integrand.
Hence the supremum uses $\delta\downarrow0$ and, if possible, zero tilt.
If location is free and zero tilt is allowed, dropping the Gaussian
exponential gives the same sharp bound at the sample center. The limit
is VG with shape $\lambda$, rates $\alpha,\beta$ and location the data
value. The integral is finite since the limiting gamma mixing law has
a negative half moment. With free location and a held nonzero tilt the
last bound need not be sharp and this detector does not apply.

## Tilt alone

The per-observation log likelihood has derivative $\bar y-\beta E_\beta W$
and second derivative $-\operatorname{Var}_\beta Y<0$. At the right
endpoint, the mixing law tends to inverse gamma with shape $p=-\lambda$
and scale $\delta^2/2$ when $p>0$. For $p\le0$ all bounded intervals
lose mass as the normalizer diverges. Consequently the upper mean is
infinite for $p\le1$ and $\alpha\delta^2/[2(p-1)]$ otherwise, by
monotone tilting or direct integration. The lower mean is its negative.
There is exactly one interior maximum except when
$$
p>1,\qquad 2(p-1)|\textstyle\sum_i y_i|\ \ge\ n\alpha\delta^2 .
$$
Even equality gives only the skew t limit with $\beta$ of the indicated
sign and magnitude $\alpha$. Its density uses $Z(-p,\delta^2,0)=
\Gamma(p)(2/\delta^2)^p$. The code compares the two sides exactly for
binary64 inputs, including cancellation in the centered sum. It retains
the four independent coefficients of the limit. The public GH density
continues to require strict interior parameters.

## Location alone

Every fixed positive scale gives a continuous, strictly positive density
decaying to zero at both ends. The location likelihood therefore attains
its maximum. For $\lambda\ge1$ it is strictly log concave. Indeed, the
untilted radial factor $Z(\lambda-1/2,r^2,\alpha^2)$ is proportional to
the symmetric VG density at $r$. This is a convolution of two reflected
gamma partners of shape $\lambda$, hence log concave by marginalization.
It decreases strictly for $r>0$ by the defining integral. Composing its
log with the strictly convex $\sqrt{\delta^2+y^2}$ gives strict concavity,
preserved by the linear tilt. The existing classical hyperbolic and NIG
reductions keep their own numerical contracts.
