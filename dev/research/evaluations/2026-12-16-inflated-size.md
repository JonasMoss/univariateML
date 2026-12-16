# Four global binomial sizes from two observations

For [#80](https://github.com/JonasMoss/univariateML/issues/80). Hold the public parent probability $p$ in a zero-inflated count model and fit the size. This complements the [fixed-size classification](2026-12-16-inflated-counts.md). The inflation probability $\pi$ may be held or free. We count parameter vectors and assume nonempty compatible samples.

With at least one positive observation the sharp bounds are

| Parent | Held inflation | Free inflation |
| --- | --- | --- |
| Binomial | Four sizes | Two consecutive sizes at most |
| Negative binomial | Two sizes | One size |

In particular, for the binomial sample $(0,9)$, **$p=1/2$ and $\pi=3/32771$ give exactly sizes 13, 14, 15 and 16**. The size ranges over integers. The negative binomial size ranges over reals. These results leave the ordinary binomial problem with free probability separate.

## The four winners

The [Lean proof](../../lean/UnivariateML/Family/ZeroInflatedSize.lean) uses the full zero-inflated likelihood. Put $c=\pi/(1-\pi)=3/32768$. After dividing by $(1-\pi)^2$ and multiplying by $2^{29}$, the likelihood is
$$
 2^{29}\binom N9 2^{-N}(c+2^{-N}).
$$

| $N$ | 9 | 10 | 11 | 12 | 13 | 14 | 15 | 16 | 17 |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| Scaled likelihood | 2144 | 5600 | 8360 | 9680 | 10010 | 10010 | 10010 | 10010 | $158015/16$ |

For $N\ge17$ the first size-dependent factor $\binom N9 2^{-N}$ has successive ratio $(N+1)/(2(N-8))\le1$ and the last factor decreases strictly. Smaller sizes than nine are incompatible. Both holds are rational. The stated inflation is not exactly representable in binary64.

## Size profile

Write $z$ for the number of zeros, $k>0$ for the number of positives, $n=z+k$, $S$ for their sum and $m$ for the largest count. Take $0<p<1$ and let $t$ denote size. Use the following continuous profiles, restricting the binomial back to integer sizes for the actual fit.

| Parent | Domain for the calculation | $w$ | $d_j$ |
| --- | --- | --- | --- |
| Binomial | $t>m-1$ | $-\log(1-p)$ | $j$ |
| Negative binomial | $t>0$ | $-\log p$ | $-j$ |

The parent zero mass is $e^{-wt}$. Falling or rising factorials in the positive counts give
$$
 P(t)=\prod_{x_i>0}\prod_{j=0}^{x_i-1}(t-d_j),
 \qquad J(t)=P'(t)/P(t)=\sum_{j=0}^{m-1}\frac{h_j}{t-d_j},
 \qquad h_j=\#\{i:x_i>j\}.
$$
All residues are positive and $h_0=k$. At fixed $\pi<1$, up to a positive constant independent of size, the likelihood is
$$
 L(t,c)=P(t)e^{-kwt}(c+e^{-wt})^z,\qquad c=\pi/(1-\pi).
$$
It vanishes at both ends of the continuous domain. At infinity the decay is uniform in inflation for the original likelihood since each zero factor is at most one and the positive factors include $(1-\pi)^k$. Thus size escape cannot win. For $z=0$ or $\pi=0$ the log likelihood is strictly concave with a unique continuous optimum at $J=kw$ or $J=nw$, respectively.

## Held inflation

Take $z>0$ and $0<\pi<1$. The score is
$$
 J(t)-kw-\frac{zw}{1+ce^{wt}} .
$$
Let $a<b$ be the roots of $J=nw$ and $J=kw$ to the right of all poles. They exist uniquely by strict decrease from infinity to zero. The score is positive up to $a$, negative from $b$ onwards, and on $(a,b)$ has the sign of $\log c-H(t)$, where
$$
 H(t)=-wt+\log(nw-J(t))-\log(J(t)-kw).
$$

**Key observation.** $H'$ is strictly convex on $(a,b)$. Order the poles increasingly. On every gap between poles $J$ decreases from positive infinity to negative infinity. Thus $J=nw$ and $J=kw$ have one root each there, in that order. Including the last interval, write
$$
 a_1<b_1<a_2<b_2<\dots<a_m=a<b_m=b .
$$
These account for all roots, since clearing the denominators gives degree $m$ in each equation. The common denominator cancels from the log ratio, so
$$
 H'=-w+\sum_{i=1}^m\left(\frac1{t-a_i}-\frac1{t-b_i}\right).
$$
Twice differentiating this expression gives $H'''/2$ as the sum of the corresponding differences of inverse cubes. Pair the negative term for $b_i$ with the positive one for $a_{i+1}$ for each $i<m$. Each pair is positive since $b_i<a_{i+1}<t$. The remaining terms $1/(t-a_1)^3$ and $-1/(t-b_m)^3$ are positive too.

Consequently $H'$ tends to positive infinity at both ends and has a unique minimum. If that minimum is nonnegative, $H$ increases strictly from negative to positive infinity, including the case of an isolated horizontal tangent. The continuous optimum is unique. Otherwise $H$ has two turning points, giving at most three stationary points of the likelihood and at most two continuous maxima.

**Negative binomial.** When the minimum is negative, exactly one $\pi$ gives two winners. Indeed, let $l<u$ be the local minimum and maximum heights of $H$. For $\log c$ in $(l,u)$ let $t_-<t_+$ be the outer solutions. They are strict maxima and extend continuously by monotone inversion. At $l$ the upper branch ends at a tangency strictly below the lower peak, by the negative score between them. At $u$ the reverse holds by the positive score. The difference in log heights, upper minus lower, has derivative
$$
 z\left(\frac1{c+e^{-wt_+}}-\frac1{c+e^{-wt_-}}\right)>0
$$
because both scores vanish. Thus it changes sign exactly once, determining the winner on each side. Outside the interval only one peak can win. This gives a classification by monotone equations, including the turning levels themselves.

For example take four zeros and one 12 at $p=1/2$. At $t=3$, summing $1/j$ and $1/j^2$ for $3\le j\le14$ gives $1.75<J<1.76$ and $-J'<.33$. With $.69<w=\log 2<.70$ we have $kw<J<nw$ and
$$
 H'=-w-J'\left(\frac1{nw-J}+\frac1{J-kw}\right)
 <-.69+.33(1/1.69+1/1.05)<0.
$$
Thus two sizes really can tie at one interior inflation.

**Binomial.** Five distinct winning integers would give at least four distinct stationary points by Rolle's theorem, an impossibility. Equivalently, the increasing and decreasing pieces around each continuous peak restrict the candidates to its floor and ceiling within the integer domain $N\ge m$. Tangencies without a sign change add no peaks. The four-winner example proves sharpness.

For an exact discrete rule one can dispense with continuous root isolation. For $N\ge\lceil m/p\rceil$ every positive count $x$ has successive parent mass ratio $(1-p)(N+1)/(N+1-x)<1$. The zero mass cannot increase. Thus only $m\le N\le\lceil m/p\rceil$ is needed, uniformly in $\pi$. With $z>0$ put $A_N=\prod_{x_i>0}\Pr_N(X=x_i)$ for ordinary binomial probabilities. Raising the likelihood divided by $(1-\pi)^n$ to power $1/z$ gives the lines
$$
 A_N^{1/z}(c+(1-p)^N).
$$
Keep exactly the sizes whose line is on the upper envelope at $c$, including lines meeting it only at a single point. Intersecting pairwise linear inequalities gives each size's full winning interval. As $c$ increases, switches are always towards larger sizes since the ratio of the larger size's line to the smaller one's increases strictly. At $z=0$ simply maximize $A_N$. These finite comparisons are algebraic for algebraic holds.

## Free inflation

For each size the unique maximizing total zero mass is $\max(e^{-wt},z/n)$ by Bernoulli profiling. Recover $\pi$ by subtracting the parent zero mass and dividing by $1-e^{-wt}$. Where the parent mass is at least the zero fraction the profile score is $J-nw$. Where it is lower the positive conditional likelihood gives score
$$
 U(t)=J(t)-\frac{kw}{1-e^{-wt}}.
$$
These scores agree at the join. Both are strictly decreasing, since
$$
 U'=J'+\frac{kw^2}{4\sinh^2(wt/2)}
 \le-\frac{k}{t^2}+\frac{kw^2}{4\sinh^2(wt/2)}<0
$$
by $h_0=k$ and $\sinh y>y$ for $y>0$. The initial score is positive by the first pole and the final score tends to $-kw$. Thus the negative binomial fit is unique. For the binomial compare the adjacent feasible integers bracketing the root, retaining both at equality. This is sharp, for one observation equal to one at $p=1/2$ has $\pi=0$ and sizes one and two tied by the ordinary binomial ratio. The same finite prefix works since the fixed-inflation bound is uniform.

## Endpoints and zero samples

With positives, $\pi=1$, binomial $p=0$ or negative binomial $p=1$ is incompatible. The negative binomial requires $p>0$. At binomial $p=1$ all positives must be the same count, which fixes the size. The fitted inflation is then $z/n$ if free. If held, zeros require positive inflation. Every compatible fit in this paragraph is unique.

With only zeros and free size, the complete maximizing set consists of all admissible tuples satisfying at least one of size zero, inflation one, or a parent probability forcing the zero atom (binomial $p=0$ or negative binomial $p=1$). This follows directly from the zero mass. Some maximizing sequences may diverge on a flat set, but no compatible sample lacks a maximizer.

## Positive truncation and hurdle models

For the negative binomial with $0<p<1$ held, the same $U$ is the positive-truncated score on the entire positive size axis. Its strict decrease is also proved in the [earlier certificate report](2026-11-06-nbfam-cert-report.md#implemented-certificate-and-existence-results). By expanding $w/(1-e^{-wt})=1/t+w/2+O(t)$ the limiting score at zero is
$$
 U(0+)=\sum_{j=1}^{m-1}h_j/j-kw/2 .
$$
At size zero the positive conditional law is the included logarithmic-series limit, since $(t)_x/t\to(x-1)!$ for rising factorials and $(1-p^t)/t\to w$. Thus size zero wins uniquely if $U(0+)\le0$, otherwise the unique positive root wins. At $p=1$ only ones are compatible and every size wins. In a zero-modified model, fit or hold the Bernoulli zero weight separately. Its free optimum is $z/n$. A compatible held weight gives the same size ranking. With no positives all sizes tie.

## Fixed parent

For any fully specified compatible parent let $f$ be its zero mass. With free inflation and $f<1$, the likelihood factors into the positive conditional likelihood times a Bernoulli likelihood in $v=f+(1-f)\pi$ on $[f,1]$. Thus $\pi=(\max(f,z/n)-f)/(1-f)$ uniquely. If $f=1$, only zeros are compatible and all inflation probabilities win. The [Lean theorem](../../lean/UnivariateML/Family/ZeroInflatedParent.lean) takes the parent masses and compatibility as inputs. For the four implemented families the zero masses are $(1-p)^N$, $p^r$, $p$ and $e^{-\lambda}$ for binomial, negative binomial, geometric and Poisson respectively, with size zero interpreted as the zero atom. With inflation also held, a compatible specification is a singleton and just evaluates the likelihood. In every case the maximum is attained.
