# The first beta-binomial size tie with beta held

For [#80](https://github.com/JonasMoss/univariateML/issues/80), take a nonconstant sample of nonnegative integers, with maximum $M$ and length $h$. Hold $b=\beta>0$ and fit $a=\alpha>0$ and the integer size $N\ge M$ without a cap. Write $a_N(b)$ for the conditional optimizer and $H_N(b)$ for the optimized joint likelihood.

* All holds giving multiple global winners are algebraic. There are only finitely many in any bounded interval, and on a prescribed bounded algebraic interval one can isolate them and recover every winning size.
* On $(7,8,13)$ the first tie is at a unique $2.11821697197<b_*<2.11821697199$. The entire set of winning sizes on $0<b\le5/2$ is $\{13\}$ below $b_*$, $\{13,14\}$ at $b_*$ and $\{14\}$ above it. Each size contributes just its conditional optimizer. The two laws differ since only one assigns positive probability to 14.

This sharpens the [earlier existence argument](2026-11-27-uniq-atlas-math-report.md#bbinom-held-beta). The first assertion concerns beta held. With [alpha held](2026-12-13-bbinom-tails.md#infinitely-many-exact-adjacent-ties), exceptional holds can accumulate at one.

## Isolating the exceptional holds

The [conditional score proof](2026-11-27-uniq-atlas-math-report.md#bbinom-held-alphasize), with shapes exchanged and counts reflected at each fixed size, gives a unique root with negative score derivative. Indeed, at the root subtract the sign-change point $t_0$ from $t$ in the derivative integral. The factor $-(t-t_0)$ times the sign-changing integrand is strictly negative off $t_0$. Differentiation is justified locally by the exponential tail and bounded integrand near zero.

Hence $a_N$ is real analytic on $(0,\infty)$. Both it and $H_N$ are semialgebraic over the rationals, since the score and likelihood are rational functions and the positive root is unique. Here one must use the likelihood product for semialgebraicity. At $b=1$ the mass ratio from $N$ to $N+1$ at common $a$ is $(N+1)/(N+1+a)<1$. Evaluating at the latter optimizer proves strict ordering of every pair of sizes. By analyticity, a pairwise equality set contains no interval. A semialgebraic subset of the line over the rationals with this property consists of finitely many real algebraic points.

For $b\le1$ the same ratio only decreases at fixed $a$ as $b$ decreases, so size $M$ wins alone. On $1\le b\le B$, take $u$ positive observations and choose $K\ge M$ with
$$
 u(K+1-M)>hM(B-1)\sum_{j=1}^{K+1}1/j.
$$
The [size cutoff](2026-11-27-uniq-atlas-math-report.md#bbinom-held-beta) then gives $H_N>H_{N+1}$ for every $N\ge K$ uniformly in the hold. Thus only finitely many pairs matter. Real closed field elimination on their root and likelihood equations, retaining only equalities at the greatest height, proves the effective assertion. No transcendence assumption enters.

## Certifying the first switch

For $X=(7,8,13)$ and $B=5/2$, $K=128$ satisfies the cutoff. Write $D(z,k)=\sum_{j=0}^{k-1}1/(z+j)$ and
$$
 S_N(a,b)=\sum_{x\in X} D(a,x)-3D(a+b,N).
$$
This alpha score increases strictly in $b$ at fixed $a$, so $a_N(b)$ increases strictly. At its zero the envelope derivative is
$$
 (\log H_N)'(b)=T_N(a_N(b),b),\qquad
 T_N(a,b)=\sum_{x\in X}\{D(b,N-x)-D(a,x)\}.
$$
Thus $T_N$ increases in its first argument and decreases in its second.

The [rational check](2026-12-14-bbinom-beta/first.py) covers $[1,5/2]$ by 192 closed intervals $[l,r]$ of width $1/128$. On each one it verifies the following strict inequalities.

1. For every $15\le N\le128$ find a positive multiple $c$ of $1/64$ such that
   $$
   S_N(c,l)>0,\qquad
   \prod_{x\in X} N\left(1+\frac{r-1}{N-x}\right)<(N+c+l-1)^3 .
   $$
   The first gives $a_N(b)>c$. The second bounds the likelihood ratio of sizes $N$ and $N-1$ at this same $a_N(b)$ strictly below one by the adjacent mass formula. Reoptimizing at $N-1$ therefore gives $H_{N-1}>H_N$.
2. Bracket $a_{14}(l)$ from below by $p$ and $a_{13}(r)$ from above by $q$ by score bisection. Verify $T_{14}(p,r)>T_{13}(q,l)$. It follows that $\log(H_{14}/H_{13})$ increases strictly throughout the cover.

Finally, at the two stated decimal endpoints, taken as exact rationals, bracket both optimizers by 80 bisections from $[0,8]$. For a bracket $[p,q]$ a lower likelihood bound uses $p$ in the numerator rising products and $q$ in the denominator. Reversing them gives an upper bound. The size-13 lower bound exceeds the size-14 upper bound at the left endpoint, and the reverse holds at the right. Continuity and strict increase prove the claimed unique switch.

Run `nice -n 10 python3 dev/research/evaluations/2026-12-14-bbinom-beta/first.py` with Python 3 and `python-flint==0.9.0`. All comparisons use exact rationals. The enclosure does not decide whether $b_*$ is rational or representable in binary64. Later switches beyond $5/2$ have not been enumerated here.
