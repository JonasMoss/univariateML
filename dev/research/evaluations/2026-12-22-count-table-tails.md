# Masses and tails of the 2x2-table count laws

Scope: `special/count_tails.hpp`, used by `hyper`, `nhyper`, `bbinom` and `bnbinom` (masses, tails, quantiles)
and by `cmb` (masses). Date: 2026-12-22.

## One mass formula

For positive cells $A,B,C,D$ with margins $R_1=A+B$, $R_2=C+D$, $C_1=A+C$, $C_2=B+D$ and total $T$, put

$$G=\sum_{\text{cells}} c\log\frac{c}{e},\qquad e=\frac{\text{row}\cdot\text{column}}{T}.$$

Since $\log z!=z\log z-z+\tfrac12\log(2\pi z)+s(z)$ and the linear terms cancel over a table,

$$\log\frac{R_1!R_2!C_1!C_2!}{T!\,A!B!C!D!}=-G+\text{(half logs)}+\text{(Stirling remainders)}.$$

Replacing $z!$ by $\Gamma(z)=z!/z$ changes half logs only. This covers three families.

| law | cells $A,B;C,D$ | $AD-BC$ |
|---|---|---|
| hypergeometric | $x,\ m-x;\ k-x,\ N-m-k+x$ | $xN-mk$ |
| beta-binomial | $x,\ n-x;\ \alpha,\ \beta$ | $x\beta-(n-x)\alpha$ |
| beta negative binomial | $r,\ x;\ \alpha,\ \beta$ | $r\beta-x\alpha$ |

Every cell satisfies $c=e\pm d$ with the same $d=(AD-BC)/T$, so

$$G=\sum_{\text{cells}}\left(c\log\frac ce-(c-e)\right),$$

a sum of four nonnegative terms. With $AD-BC$ formed in two words, $d$ is relatively accurate, and so is $G$. The
log mass then has absolute error of a few ulps of $G$ plus a few ulps of the logs of the margins, at any size.
For $|v|<0.3$, $v=d/(c+e)$, a term is $dv+2cv^3(1/3+v^2/5+\dots)$, from $\log(c/e)=2\,\mathrm{artanh}\,v$.

The Conway--Maxwell binomial weight with $\nu>0$ is $(\binom Nk p^k(1-p)^{N-k})^\nu$ up to a constant, with
$\operatorname{logit}p=\eta/\nu$. Its binomial deviance is the same sum with two cells.

## Tails

The mass ratio is an exact rational function. Sum outward from the argument on the lighter side, and take the other
tail as the complement. Two routes alternate.

**Exact ratios**, while the mass varies on fewer than about 1000 cells (or for up to 4096 terms). Cut at a proved
bound for the uncomputed rest, relative to $10^{-17}$ of the sum:

- Hypergeometric: the ratio $h$ decreases, so the rest is at most $f(x)\,h/(1-h)$.
- Beta-binomial, $h(x)=\frac{\alpha+x}{x+1}\cdot\frac{y}{y+\beta-1}$ with $y=n-x$. For $\alpha,\beta\ge1$ both factors
  decrease. For $\alpha<1\le\beta$ the first is below one and the second decreases. For $\beta<1$ the mass can rise at
  the end, so the sum always runs to the end.
- Beta negative binomial, downwards: $h(x)-1=\dfrac{r\beta-T_0-(\alpha+1)x}{(x+1)(T_0+x)}$ with $T_0=\alpha+\beta+r$
  decreases while it is positive, so below the mode the inverse ratios are geometrically bounded.
- Beta negative binomial, upwards: with $V(j)=f(j)(j+T_0-1)$,
  $$V(j)-V(j+1)=f(j)\left(\alpha-\frac{(r-1)(\beta-1)}{j+1}\right),$$
  so $\sum_{j\ge k}f(j)\le V(k)/(\alpha-(r-1)^+(\beta-1)/(k+1))$ whenever the denominator is positive.

**Quadrature**, where the mass varies slowly. Euler--Maclaurin in midpoint form gives

$$\sum_{j\ge a}f(j)=\int_{a-1/2}^\infty f+\frac{\delta f}{24}-\frac{17\,\delta^3f}{5760}+\frac{367\,\delta^5f}{967680}-\cdots,$$

with central differences at $a-\tfrac12$, which the exact ratios supply. The route needs a local scale of at least 100
cells; the next term is then below $10^{-17}$ of the sum. Scale means
$1/(|\log\text{-slope}|+\sqrt{|\text{curvature}|}+1/\text{distance to an end})$. The slope is formed from $AD-BC$, since
the difference of a rounded ratio from one would overstate it near the mode. Panels start at four scales, double, and
are halved until a 16-point Gauss rule and its two halves agree to $10^{-10}$ of the sum. The halves are kept. This
agreement is a numerical check, not a proof; the ratio bounds and the end corrections are proved or have explicit
omitted terms.

**Series for the power tail.** The upper beta negative binomial tail decays as $x^{-\alpha}$, which quadrature cannot
finish for small $\alpha$. Thomae's transformation gives, for either order $(s,t)$ of the count shapes and $k=x+1$,

$$\sum_{j\ge k}\frac{f(j)}{f(k)}=\frac k\alpha\,
\frac{\Gamma(k)\Gamma(k+s+\alpha+t)}{\Gamma(k+s)\Gamma(k+\alpha+t)}\;
{}_3F_2\!\left(\begin{matrix}1-s,\ \alpha+t,\ \alpha\\ \alpha+1,\ \alpha+t+k\end{matrix};1\right).$$

Its terms alternate up to $j=s-1$. The old code used it everywhere from $x=300$ on, where the cancellation grows as
$e^{2c}$ with $c=s(\alpha+t)/(\alpha+t+k)$. That was the source of finite wrong tails. It is now used only for
$c\le2$, with $s=\min(r,\beta)$, and only when the sum of absolute terms is below 64 times the total. The gamma ratio
is a mixed difference of log gamma and is evaluated without cancellation (`mixed_log_gamma`).

## Quantiles

Safeguarded Newton steps on the log of the smaller tail, whose derivative is mass over tail. Every fourth step
halves the bracket. The answer is decided by the bracket `reached(lo)=0`, `reached(hi)=1` alone, so the tie rule of
2026-12-22 is unchanged. Laws that are symmetric at the cut return exactly one half.

## Evidence

[Independent references](../../validation/silent-failures/counts-a.py) use log gammas at 60 and 90 digits, with plain
sums or `mpmath` quadrature. Its `masses` mode compares 600 log masses with shapes drawn separately from 1e-3 to 1e18:
the old code missed the $10^{-10}$ contract in 209, the new code in none (worst 1.1e-15). Its `skewed` mode compares
masses and both tails at moderate counts and unequal shapes: old misses 357 of 1500, new none (worst 2.7e-14). Results are
the same with double-only Boost. These are checks at sampled points, not a proof of the error bound.

Its `heavy` mode reaches counts up to $10^{30}$ at small power-tail indices, without a miss.

Not covered: counts above $10^{30}$ have no independent tail reference. `qbnbinom` returned NaN at one of about 2400
sampled points with shapes between $10^{-300}$ and $10^{300}$. `cmb` tails still enumerate the support.
