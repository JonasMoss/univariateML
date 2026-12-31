# Weighted pair bound for the fitted GEV

[EVGEV.two_level](../lean/UnivariateML/Family/EVGEV.lean) treats a sample
with exactly two levels $m<M$. Put $d=M-m$ and let $w$ be the fraction
at $m$. If $0<w\le 1/2$, the unique maximum over $-1\le\xi\le1$ is
$(\mu,\sigma,\xi)=(M-wd,wd,-1)$.

For strictly supported observations, write their two rates as
$e^{v+u},e^{v-u}$ with $u\ge0$. The log density at log-rate $z$ is
$-\log\sigma+(1+\xi)z-e^z$. The existing pair argument gives

$$
d=2\sigma e^{-\xi v}D,\qquad
D=\sinh(\xi u)/\xi < \cosh u,
$$

with $D=u$ for $\xi=0$. Reweighting the lower observation from $1/2$
to $w$ reduces the linear term by $(1-2w)(1+\xi)u\ge0$. The weighted
mean rate is $2we^v\cosh u+(1-2w)e^{v-u}\ge A=2we^v\cosh u$.
Consequently the mean log likelihood satisfies

$$
\bar\ell + \log(wd)
\le \log(2we^vD)-A < \log A-A \le -1.
$$

The reverse exponential permits contact at the maximum. Its unique fit
has mean log likelihood $-1-\log(wd)$, proving the claim including
the equal-count case. A strict majority at the minimum instead gives
unbounded likelihood at shape one, even with additional higher levels.

[ExtremeValueCheck](../lean/UnivariateML/Family/ExtremeValueCheck.lean)
checks the exact counts, sample levels and signed nearest-even words
for the [native pilot](../validation/rounding/native/extremevalue64.md).
