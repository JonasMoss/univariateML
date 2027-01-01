# One theorem for a vanishing index

Part of [Uniform Wilks sets](README.md). [Simulation](check_index.py). Written 2027-01-01. Not reviewed.

The [gamma](gamma.md) and the [Lomax](lomax.md) were done by hand. This chapter gives a condition on the family that replaces the hand work near the edge where the index tends to zero.

## Setup

Let $Z=s+Y$, where $Y$ has index $a\in(0,\infty)$ and density $f_a$. Both $s$ and $a$ are unknown. Typically $Z=\pm\log X$ and $s$ is plus or minus the log scale. For $a\le\bar a$ write
$$f_a(y)=c_a\,e^{-ay-r_a(y)},\qquad r_a(y)\to0\ \text{ as }y\to\infty.$$
So far out $Y$ looks exponential with rate $a$, and $r_a$ describes the *knee* near $0$, which is what locates $s$.

**Conditions.**

1. Every $f_a$ is log-concave, and $\sup_yf_a(y)$ is bounded below over $a>\bar a$.
2. On $a\le\bar a$, $r_a(y)$ is finite and smooth in $(a,y)$, and $r_a,r_a',r_a''$ converge locally uniformly as $a\to0$, with limit $r_0$. Also $|\partial_a\partial_yr_a|\le C$.
3. There is a $g$ that bounds $r_a$, $|r_a'|$, $(r_a')^2$, $r_a''$, $|\partial_ar_a|$ and $|\partial_a^2r_a|$ at all $y+u$ with $|u|\le1$, for all $a\le\bar a$. It is bounded and integrable on $[0,\infty)$, and $\int_{-\infty}^0(1+y^2+g^2)e^{-ay-r_a}dy\le C$.

Since $\log f_a$ is concave, $r_a$ is convex. With limit $0$ at $\infty$ it is nonnegative and nonincreasing.

**Theorem 9.** Take $n$ independent observations with true index $a_0$. As $n\to\infty$ and $a_0\to0$, at any relative rates:

1. The statistic for $s$ satisfies $D_s=K+o_P(1)$, where $K$ is the statistic with the index known. So $\limsup P(D_s>c)\le e^{-c/2}$, and $5.99$ is valid for $s$. No smaller constant is, since $K\to\chi^2_2$ when $na_0\to0$.
2. The statistic for $a$ tends to $\chi^2_1$, so $3.84$ is right for $a$.
3. Part 1 also holds for every parameter $s+\rho(\log a)$ with $\rho$ Lipschitz.
4. At fixed $n\ge2$, $\liminf_{a_0\to0}P(D_s>c)\ge e^{-c(n-1)/(2n)}$. So a cutoff valid at sample size $n$ is at least $5.99\,n/(n-1)$.

## Which families

| Family | $Z$ | $r_a(y)$ | Parameters covered |
|---|---|---|---|
| gamma | $-\log X$ | $e^{-y}$ | scale, mean |
| inverse gamma | $\log X$ | $e^{-y}$ | scale |
| Nakagami | $-2\log X$ | $e^{-y}$ | mean square |
| Lomax | $\log X$ | $(a+1)\log(1+e^{-y})$ | scale |
| generalized Pareto, threshold known, $\xi=1/a\ge0$ | $\log X$ | the same | $\sigma$, since $\log\sigma=s-\log a$ |
| inverse Pareto | $-\log X$ | the same | scale |
| normal plus exponential, $\sigma$ known | $X$ | $-\log\Phi(y-a)$ | location |

The conditions are immediate in each row: $r_a$ and its derivatives decay exponentially or faster to the right, and to the left they grow at most like $e^{|y|}$ when $r_a$ does, and like $y^2$ otherwise. In the last row the mean is $s+1/a$, which is not of the form in part 3 and is not covered.

**Not covered.** The knee must have a known shape. If a third parameter sets its width, as the power in GB2, Burr and the generalized gamma or $\sigma$ in the full EMG, then only the $O_P(na_0)$ observations at the knee inform about it, just as for $s$. It is then not known in the limit, and Theorem 7 does not apply. That case is open, and the cutoff may be larger. In the paralogistic the index itself sets the width.

The theorem is about $a_0\to0$. Uniformity over a whole family also needs the other indices, as in [Case 2 for the Lomax](lomax.md#case-2-the-index-stays-away-from-zero).

## Proof

Take $s_0=0$ and put $\lambda=na_0$, $\beta=a/a_0$, and $\ell_a(s)=\sum\{\log f_a(Z_i-s)-\log f_a(Z_i)\}$. Let $N(a)\le0$ be the log-likelihood at $(0,a)$ minus its maximum over $a$, attained at $\hat\beta$. Then
$$\tfrac12D_s=\sup_{a,s}\{N(a)+\ell_a(s)\},\qquad \tfrac12K=\sup_s\ell_{a_0}(s).$$
Each $\ell_a$ is concave with $\ell_a(0)=0$. Taking the supremum over $s$ first is what makes several peaks in the profile harmless. Constants $c,C$ change from line to line. Statements hold with probability close to one. By passing to subsequences let $\lambda$ have a limit in $[0,\infty]$.

**Preliminaries.** Condition 3 gives $1/c_a=1/a+b(a)$ with $b=O(1)$, $b'=O(1/a)$, $b''=O(1/a^2)$. So $c_a/a\to1$ and $a^2(\log c_a)''\to-1$. Under the truth $a_0Z$ tends to a unit exponential, with all moments needed. For $g$ as in condition 3, $E\sum g(Z_i)\le C\lambda$.

**Step 1. The index has the right order.** A log-concave density with maximum $h$ at $m$ satisfies
$$f(x)\le h\,e^{1-h|x-m|}.$$
Indeed, if $f(x)=he^{-t}$ then $f$ lies above the exponential interpolation between $m$ and $x$, so $1\ge h|x-m|(1-e^{-t})/t\ge h|x-m|/(1+t)$.

So any fit whose density has height $h$ has log-likelihood at most $n\log h+n-h\sum|Z_i-m|$. Here $a_0n^{-1}\sum|Z_i-m|$ is at least its value at the sample median, which tends to $\log2$. The true parameters have log-likelihood at least $n\log a_0-n(1+o_P(1))$. Hence a competitor trails by order $n$ unless $c\le h/a_0\le C$. This holds for all competitors at once.
By condition 1 and the preliminaries $h$ is of exact order $a$ for $a\le\bar a$ and bounded below otherwise. So every competitive $a$ has $\beta$ in a fixed compact $I\subset(0,\infty)$.

**Step 2. The index at $s=0$.** In $\beta$, the second derivative of $N$ is $-n\{\beta^{-2}+o(1)\}$ plus at most $a_0^2\sum g(Z_i)=O_P(a_0^2\lambda)=o_P(n)$, uniformly on $I$. The score at $\beta=1$ has mean zero and variance $O(n)$. So
$$N(a)\le-cn(\beta-\hat\beta)^2\ \text{ on }I,\qquad \hat\beta-1=O_P(n^{-1/2}),\qquad -2N(a_0)\to\chi^2_1.$$

**Step 3. The location has the right order.** With $R=M(1+1/\lambda)$ and $M$ large, $\ell_a(\pm R)<0$ for all $\beta\in I$. By concavity the maximizers over $s$ then lie in $[-R,R]$.

- *Left.* $\ell_a(-R)\le-naR+\sum g(Z_i)\le-c\lambda R+C\lambda<0$.
- *Right.* $\ell_a(R)=naR-\sum\{r_a(Z_i-R)-r_a(Z_i)\}$, and all terms of the sum are nonnegative. Since $f_a$ is integrable, $r_0$ is not constant. So there are $\delta,y_0>0$ with $r_a(y)\ge\delta(-y-y_0)$ for small $a$.
  Each $Z_i\in[0,R/4]$ then contributes at least $\delta R/2$. As $a_0R\to0$, the number of them is binomial with mean at least $c\lambda R\ge cM$, so it is at least half its mean. Hence $\ell_a(R)\le C\lambda R-c\lambda R^2<0$.

**Step 4. Comparison.** By the bound on $\partial_a\partial_yr_a$,
$$|\ell_a(s)-\ell_{a_0}(s)|\le C\lambda|\beta-1||s|.\tag{1}$$

*$\lambda<\infty$.* On $|s|\le R$ the right side of (1) is at most $C_M(1+\lambda)|\beta-1|$. So
$$N(a)+\ell_a(s)\le\tfrac12K+\sup_\beta\{C|\beta-1|-cn(\beta-\hat\beta)^2\}=\tfrac12K+O_P(n^{-1/2}).$$

*$\lambda=\infty$.* Now $R\le2M$. The score $\ell_{a_0}'(0)=\lambda+\sum r_{a_0}'(Z_i)$ has mean zero and variance at most $C\lambda$. Since $r_0$ is not linear, $r_0''>0$ on some interval, and the number of $Z_i$ in any translate of half its length by at most $2M$ is at least $c\lambda$, simultaneously for a finite cover of translates. So $-\ell_{a_0}''\ge c\lambda$ on $[-R,R]$, and
$$N(a)+\ell_a(s)\le-cn(\beta-\hat\beta)^2+O_P(\sqrt\lambda)|s|-c\lambda s^2+C\lambda|\beta-1||s|.$$
Since $\lambda=na_0=o(n)$, the quadratic form is negative definite. So a competitive pair has $\beta-1=O_P(n^{-1/2})$ and $s=O_P(\lambda^{-1/2})$, and then (1) is $O_P(\sqrt{a_0})$.

So $D_s\le K+o_P(1)$. For the other direction use $\hat\beta$ and the maximizer of $\ell_{a_0}$, which has the same order. By [Theorem 7](location.md) $P(K>c)\le e^{-c/2}$. This proves validity in part 1.

**Step 5. The index.** With $a=a_0$ held, the maximum over $s$ is $N(a_0)+\tfrac12K$ on the same scale. So $D_a=D_s-K-2N(a_0)=-2N(a_0)+o_P(1)$, which gives part 2.

**Step 6. Other parameters.** For $\varphi=s+\rho(\log a)$ the null fits have $|s|\le C|\beta-1|$ on $I$. Fits with $|\beta-1|$ bounded away from $0$ still trail by order $n$, by Steps 2 and 4. For the rest, by (1) and condition 3, $N(a)+\ell_a(s)$ differs from $N(a)$ there by at most $O_P(\lambda|\beta-1|)$ if $\lambda<\infty$, and by $O_P(\sqrt\lambda)|\beta-1|+C\lambda(\beta-1)^2$ if $\lambda=\infty$.
Both are $o_P(1)+o(n)(\beta-\hat\beta)^2$. So the null maximum is $o_P(1)$, as for $s$, and $D_\varphi=D_s+o_P(1)$.

**Step 7. The corner.** Let $na_0\to0$ and let $Z_{(1)}$ be the smallest observation. Put $s=Z_{(1)}-b$ with $b$ fixed. The other observations are at distances of order $1/a_0$, so $\sum_ig(Z_i-s)\le g(b)+o_P(1)$, with $g$ taken nonincreasing on $[0,\infty)$; $\sup_ar_a$ is, and it is enough here.

- *$n\to\infty$.* $\tfrac12K\ge\ell_{a_0}(s)\ge\lambda Z_{(1)}-\lambda b-g(b)-o_P(1)$, and $\lambda Z_{(1)}$ tends to a unit exponential. With $b\to\infty$ and Theorem 7, $K\to\chi^2_2$. This completes part 1.
- *$n$ fixed.* Since $r_a\ge0$, the null maximum is at most $\sup_a\{n\log c_a-a\sum Z_i\}$. Inserting the same $s$ in the full likelihood gives
$$D_s\ge2n\log\frac{\sum Z_i}{\sum(Z_i-Z_{(1)})}-2g(b)-o_P(1).$$
  The ratio tends to $1+E/G$ with $E\sim\Gamma(1)$ and $G\sim\Gamma(n-1)$ independent, as in the [gamma corner](gamma.md#finite-samples). This is part 4. $\square$

**The model behind the corner.** If the knee is a wall, $r=\infty$ on $y<0$ and $0$ on $y>0$, then $Z$ is a shifted exponential and $X$ a Pareto with unknown minimum. There $D_s=2n\log(1+E/G)$ exactly, for every $a_0$. Near $a_0=0$ all the families above look like this one.

## Simulation

The ex-Gaussian with $\sigma=1$ known, which neither earlier chapter covers. Rejection rates in percent, with 2000 samples for $n=20$ and 1000 for $n=200$; the standard error at 5 percent is $.5$ and $.7$.

| $n$ | $na_0$ | $s$: 3.84 | $s$: 5.99 | index: 3.84 | median of $\lvert D_s-K\rvert$ |
|---:|---:|---:|---:|---:|---:|
| 20 | .001 | 16.8 | 6.4 | 5.9 | .18 |
| 20 | .5 | 9.0 | 3.3 | 5.9 | .15 |
| 20 | 2 | 6.4 | 1.7 | 5.1 | .25 |
| 20 | 10 | 5.8 | 2.1 | 5.7 | .46 |
| 200 | .001 | 13.8 | 5.5 | 4.3 | .06 |
| 200 | .5 | 8.3 | 2.3 | 4.4 | .04 |
| 200 | 2 | 6.8 | 1.7 | 6.2 | .08 |
| 200 | 10 | 4.6 | 1.7 | 4.6 | .18 |

The corner formula of part 4 gives $16.1$ and $5.8$ for $n=20$, and $14.8$ and $5.1$ for $n=200$. The gap $|D_s-K|$ shrinks about as $n^{-1/2}$, as in Step 4. For $s+\log a$ the cutoff $5.99$ rejects at the same rates within $.2$ points.
