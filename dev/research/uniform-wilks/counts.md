# Count families

Part of [Uniform Wilks sets](README.md). [Exact sums and simulation](check_count_cutoffs.py). Written 2027-01-02. Reviewed once by an independent AI agent, whose corrections are included.

**Answer.** For the negative binomial with both coefficients free, the mean needs $5.99$, and computation says that this is enough. The size and the success probability need at least $6.19$.
The Poisson problem leaves the mean and returns in the other two. Their information can sit in a few observations equal to two, and the number of those is Poisson.
One-parameter count families need between $5.99$ and $6.33$ at each $n$ we computed, except a binomial with few trials, which needs up to $6.93$.

**Status.**

- *Proved:* no cutoff below $5.99$ is valid for the mean, and none below $6.185$ for the size or the probability. For the mean, $5.99$ is valid along every sequence of truths except those where $n\cdot$size and $n\cdot$mean both have positive finite limits, or $n\cdot$mean does and $n\cdot$size tends to infinity. The limit law in the excepted cases.
- *Computed:* in the excepted cases the worst size of $5.99$ for the mean on a grid of exact sums is $2.3\%$. The grid leaves out a corner where the size tends to exactly $5\%$, and there simulation finds it approached [from below](#numbers). So $c^*=5.99$ for the mean is not proved. The one-parameter table is also computed.
- *Expected, not proved:* $c^*=6.185$ for the size and the probability. What is missing is listed under [Open](#open).

## One-parameter families

Let $T$ be the sufficient statistic of an exponential family. [Chapter 8](rare.md) gives $5.99\le c\le7.38$ when there is an atom at an end.

**Where the supremum sits.** The accepted values form an interval $l\le T\le u$, because $D$ grows on both sides of the mean. While $l$ and $u$ stay fixed, $P_\theta(l\le T\le u)$ rises and then falls in $\theta$, by total positivity. So its infimum is at an end of the piece.
Hence the worst coverage is a one-sided limit at a truth where some atom has $D=c$ exactly, or at an end of the parameter space. The script solves for those truths and adds up the probabilities. It uses no grid over $\theta$. It takes the first 250 atoms, so truths with a much larger mean are not checked. There the information is large or, near a heavy tail, $T$ has nearly a gamma law, and the cutoff should be smaller. For the zeta 250 atoms reach only $T=\log250$, so the cutoff is checked again with 2000.

**The Poisson value.** The total is Poisson with mean $m=n\mu$, so the answer does not depend on $n$. It is
$$c_{\mathrm{Poi}}=2m=6.185,\qquad e^{-m}+P(\mathrm{Poi}(m)\ge9)=.05,\quad m=3.09.$$
At $m$ just above this value a total of zero is rejected together with totals of nine or more. We round up to $6.19$.

**Smallest valid cutoff at each $n$,** to the nearest $.01$

| Family | $n=1$ | $5$ | $20$ | $100$ | worst size of $3.84$, these $n$ |
|---|---:|---:|---:|---:|---:|
| Poisson mean | 6.19 | 6.19 | 6.19 | 6.19 | 16.0% |
| Binomial, $n$ trials in total | 5.99 | 6.93 | 6.18 | 6.13 | 14.7 to 18.5% |
| Geometric; negative binomial with total size $n$ | 6.11 | 6.14 | 6.23 | 6.26 | 15.8 to 16.9% |
| Logarithmic | 6.01 | 6.12 | 6.21 | 6.33 | 15.1 to 16.3% |
| Zeta | 6.11 | 6.17 | 6.20 | 6.23 | 15.9 to 16.5% |

- The binomial with $m$ trials each and the negative binomial with size $r$ each depend only on the total $nm$ or $nr$, so one row covers every known size.
- The worst truth is nearly always the one where the end atom has probability $e^{-c/2}$: no successes, all counts equal to one. The mean number of events is then about $3$ for large $n$. For one observation it is far out: mean $20$ for the geometric and about $3\cdot10^7$ for the logarithmic.
- *Few trials.* With $n$ trials and success probability $\tfrac12$, the samples "no success" and "all successes" both have $D=2n\log2$ and together have probability $2^{1-n}$. That is above $5$ percent for $n\le5$. So five trials need $10\log2=6.93$, not far below the general bound $7.38$. The effect fades slowly: seven trials need $6.63$ and twelve $6.45$. It also gives $3.84$ a size of $25\%$ at $n=3$.
- As $n\to\infty$ each row tends to at least $6.185$, since rare events give a Poisson limit. Equality holds for the Poisson, the binomial, the negative binomial with known size, the geometric and the zeta, by [Theorem 32](recipe.md#the-one-count-type). For the logarithmic family it is open. The approach is not monotone.

The Yule–Simon law is not an exponential family, so the bound $7.38$ does not apply to it. Rare events again give the Poisson limit, so $c^*\ge6.185$. It was not tabulated.

## Negative binomial: setup

Mean $\mu$, size $r$, probability $p=r/(r+\mu)$, $q=1-p$. The closure adds the Poisson laws at $r=\infty$ and the point mass at $0$. Write
$$T=\sum x_i,\quad K=\#\{x_i\ge1\},\quad \lambda=n\mu,\quad R=nr,\quad \kappa=-\log P(\text{all }x_i=0)=R\log\tfrac1p .$$
If $K=0$ the point mass at $0$ fits perfectly with any one coefficient held, so $D=0$ for all three parameters. So nothing is rejected when $\kappa\to0$.

For known size, $T$ is sufficient for the mean, the estimate of $\lambda$ is $T$, and the statistic for the mean is
$$d_R(T,\lambda)=2\Big\{T\log\frac T\lambda-(T+R)\log\frac{T+R}{\lambda+R}\Big\},\qquad d_\infty=2\Big\{T\log\frac T\lambda-T+\lambda\Big\}.$$
With $u=(T+R)/(\lambda+R)$ we have $\tfrac12\partial_Rd_R=u-1-\log u\ge0$. This decreases in $R$, since $u$ moves towards $1$. So $d_R$ is increasing and concave in $R$, and it is $0$ at $R=0$.

**Lemma 1 (sandwich).** Let $\hat r$ maximize the likelihood, and $\tilde r$ the likelihood with the true mean held, with $\infty$ allowed. For $T>0$ and every $n$,
$$d_{n\tilde r}(T,\lambda)\le D_\mu\le d_{n\hat r}(T,\lambda)\le\max(1,\hat r/r)\,d_{nr}(T,\lambda).$$

*Proof.* Use the same size in both maxima: $\hat r$ in the null gives the upper bound, $\tilde r$ in the full model the lower one. The last step is concavity with $d_0=0$. $\square$

So the mean behaves as if the size were known, unless the size is badly overestimated.

## The four regimes

Along any sequence of truths, a subsequence falls in one of these.

| Regime | Limit | Mean | Size | Probability |
|---|---|---|---|---|
| $\kappa\to0$ | all counts zero | $0$ | $0$ | $0$ |
| $\kappa\to\kappa_\infty\in(0,\infty)$ | [rare counts](#rare-counts) | size of 5.99 at most 5% (corner proved, rest computed) | cutoff 5.19 at the corner, less than 6.19 elsewhere on the grid | at most 7.38 |
| $\kappa\to\infty$, $n\mu^2(1+1/r)$ bounded | [rare twos](#rare-twos) | at most 3.84 | Poisson, 6.185 (proved for one sequence) | the same |
| $\kappa\to\infty$, $n\mu^2(1+1/r)\to\infty$ | size estimated well | 5.99 valid, and 3.84 if $R\to\infty$ | 3.84 expected | 3.84 expected if $R\to\infty$, else up to 5.99 |

### Rare counts

Let $n\to\infty$ with $R>0$ and $p\in(0,1)$ fixed, so the size is $R/n\to0$. Then $K$ tends to a Poisson variable with mean $\kappa$, and the positive counts to independent logarithmic variables with parameter $q$. Given $T=t$ and $K=k$ the likelihood is
$$p^Rq^tR^k\cdot\text{const},\qquad P(K=k,T=t)=p^Rq^tR^k\,|s(t,k)|/t!,$$
with Stirling numbers of the first kind. At $R=\infty$ with $\lambda$ fixed it is the Poisson model, and then $T=K$.

**Proposition (rare limit).** In this limit, and also when $R\to\infty$ with $\lambda$ bounded, the three statistics converge in law to those of this two-parameter model, with its Poisson face included.

*Proof.* Fix the positive counts. Up to a constant, the log-likelihood at size $R'/n$ is that of the limit model plus
$$\rho_n(R')=\sum_i\sum_{1\le j<x_i}\log\Big(1+\frac{R'}{nj}\Big),\qquad0\le\rho_n\le(T-K)\log(1+R'/n).$$
This tends to $0$ uniformly for bounded $R'$. For $T=K$ it vanishes. For $T>K$ and $\lambda'$ bounded the limit log-likelihood is at most $C-(T-K)\log R'$, so the sum is at most $C-(T-K)\log\{R'/(1+R'/n)\}$, which is small for all large $R'$ and $n$. When $p$ is held, the term $R'\log p$ beats $\rho_n\le(T-K)R'/n$.
So every maximum converges for each sample. The data are discrete and tight. In the second case all counts are $0$ or $1$ with probability tending to one. $\square$

Two consequences for the limit model:

- **The probability.** Maximizing over $R$ given $K=k\ge1$ leaves the statistic of $k$ logarithmic observations. So $P(D_p>c)=\sum_kP(K=k)\,s_k(c,q)$, where $s_k$ is the size in the logarithmic row of the table. By [chapter 8](rare.md) this is at most $2e^{-c/2}$, and $7.38$ is valid here. It is also valid if $R\to0$ and $p\to0$ with $n$: as $\rho_n\ge0$ only raises the null maximum, and the full one converges because the profile has one peak, $D_p$ is at most its value in the limit model plus $o(1)$.
- **The corner.** Let $R\to0$ and $p\to0$ with $\kappa$ fixed, and let $L=\log(1/p)$. Given $K=k$, the $\log x_i/L$ tend to independent uniform variables, and $\log T/L$ to their maximum $V$.
  Up to the same constant, the profile over the mean and the log-likelihood with the mean held are
  $$k\log R'-R'\log(1+a/R')-T\log(1+R'/a),\qquad a=T\text{ or }a=\lambda.$$
  With $R'=s/L$ they tend to $k\log s-sV$ and $k\log s-s$, apart from the constant $-k\log L$, locally uniformly in $s$. The last term tends to $0$: it is at least $-R'$ for $a=T$, and $T/\lambda\to0$ for $a=\lambda$.
  Large $s$ do not matter. For $a=T$ the derivative in $\log R'$ is $k-R'\log(1+T/R')$, which decreases, so there is one peak. For $a=\lambda$ there are three ranges. If $R'\le\sqrt\lambda$, then $\log(1+\lambda/R')\ge\tfrac12\log\lambda\sim L/2$, and the value is at most $k\log s-s/3$ up to the constant. If $\sqrt\lambda\le R'\le\lambda$, it is at most $k\log\lambda-\tfrac12\sqrt\lambda\log\lambda$. If $R'\ge\lambda$, it is at most $k\log\lambda-\lambda\log2$, because $T\ge k$. So the maxima converge:
  $$D_\mu\to-2k\log V=-2\log V^k\sim\chi^2_2\ \text{ given }k\ge1,\qquad D_r\to2\Big\{k\log\frac k{\kappa V}-k+\kappa V\Big\}.$$
  Hence $P(D_\mu>c)\to(1-e^{-\kappa})e^{-c/2}$. For the size, $\kappa V$ is the last point before $\kappa$ of a unit Poisson process with $k$ points, and integrating over it gives the cutoff $5.19$.

### Rare twos

Let $\mu=n^{-2/3}$ and $r=n\mu^2/(2m)$ with $m>0$ fixed. Then $\lambda=n^{1/3}\to\infty$ and $n\mu^2\to0$. The number $J$ of twos tends to a Poisson variable with mean $n\mu^2(1+1/r)/2\to m$. The expected number of larger counts is of order $\lambda(\mu/r)^2=4m^2/\lambda\to0$.

**Proposition (rare twos).** Here $D_r$ and $D_p$ both tend to the Poisson statistic $2\{J\log(J/m)-J+m\}$ with $J\sim\mathrm{Poi}(m)$. So no cutoff below $6.185$ is valid for the size or the probability.

*Proof.* Put $\theta=1/r$. With all counts at most $2$, the profile over the mean is exact, with $\hat\mu=\bar x$:
$$f(\theta)=\text{const}-T\Big(1+\frac1v\Big)\log(1+v)+J\log(1+\theta),\qquad v=\bar x\theta.$$
For small $v$ the middle term is $-T-Tv/2+O(Tv^2)$. Put $m'=Tv/2=T^2\theta/(2n)$. Since $2n/T^2\to\infty$, $f$ tends to $J\log m'-m'$ plus a constant, uniformly for $m'$ in compact subsets of $(0,\infty)$, and of $[0,\infty)$ if $J=0$.
Since $(1+1/v)\log(1+v)-1\ge c\min(v,1)$, and is at least $c\log v$ for large $v$, the rest is negligible. For $v\ge1$ the loss is at least $cT\{1+\log v\}$, and the gain at most $J\{\log(2v)+\log(1/\bar x)\}$, where $\log(1/\bar x)=O(\log n)$ and $T\sim n^{1/3}$. At the truth $m'=m(1+O_P(\lambda^{-1/2}))$. This gives $D_r$.

For $D_p$ put $v_0=1/p-1=\mu\theta$, so $\lambda v_0\to2m$. With $v_0$ held, the log-likelihood in the mean $\mu'$ is
$$-\Big(\frac{n\mu'}{v_0}+T\Big)\log(1+v_0)+T\log\mu'+J\log(1+v_0/\mu').$$
Without the last term the maximum is at $\mu'=\bar xv_0/\log(1+v_0)$, and equals $T\log\bar x-T-Tv_0/2+O(Tv_0^2)$, where $Tv_0^2\to0$. The last term moves the maximizer by a relative $O(J/T)$ and the value by $o(1)$ beyond $J\log(1+v_0/\bar x)$. So the null maximum is $J\log m-m+o(1)$ with the same constant as before, and $D_p-D_r\to0$.

The Poisson computation above shows that every $c<6.185$ has size above 5 percent at some $m$. $\square$

If $n\mu^2\to2b>0$ the Poisson law itself produces twos. Then $J$ has mean $b(1+\theta)\ge b$, a Poisson mean bounded below. The bound can only lower $D$, because the null point is allowed, so we expect this case to be no worse.

## The mean needs 5.99

**Theorem 17 (negative binomial mean).** Both coefficients are free and $n\to\infty$.

1. Every $c<5.99$ has worst asymptotic size above 5 percent for the mean.
2. Let the truths vary with $n$ so that neither $\lambda$ and $R$ both tend to limits in $(0,\infty)$, nor $\lambda$ does while $R\to\infty$, along any subsequence. Then $\limsup P(D_\mu>c)\le e^{-c/2}$ for every $c>0$, so $5.99$ is valid.
3. In the excepted cases $D_\mu$ has the law of the rare limit.

Part 1 is the corner with $\kappa$ large, and part 3 is the proposition on the rare limit. For part 2 pass to subsequences. The case $\kappa\to0$ is trivial.

**$\kappa\to\kappa_\infty\in(0,\infty)$.** By the exceptions $R\to0$, and then $p\to0$. This is the corner, now with $n$ and $R$ moving together. Only an upper bound on $D_\mu$ is needed, so the null maximum may be replaced by its value at $s=K$. In the full profile $\rho_n(R')\le K(R'/n)(1+\log T)\to0$ for $R'=s/L$ with $s$ bounded.
The profile has one peak at every $n$ ([dossier](../../../univariateML-cpp/include/cppunivariate/distributions/nbinom/README.md)), so its maximum converges. Thus $\limsup P(D_\mu>c)\le(1-e^{-\kappa_\infty})e^{-c/2}$.

**$\kappa\to\infty$ and $p\to1$.** Then $\lambda\ge\kappa\to\infty$ and $R=\lambda p/q\to\infty$. By Lemma 1 $D_\mu\le d_\infty(T,\lambda)$. Since $T$ is asymptotically normal with variance $\lambda/p\sim\lambda$, this tends to $\chi^2_1$.

**$\kappa\to\infty$ and $p\le1-\delta$.** This uses a bound on overestimation.

**Lemma 2.** In this case $P(\hat r>(1+\varepsilon)r)\to0$ for every $\varepsilon>0$.

Given the lemma, Lemma 1 gives $D_\mu\le(1+\varepsilon)d_R(T,\lambda)$ with probability tending to one, where now the size is known. The limits of $d_R$:

- $R\to\infty$: then $\lambda\ge\delta R\to\infty$, $T$ is asymptotically normal, and $d_R\to\chi^2_1$.
- $R\to R_\infty\in(0,\infty)$: then $p\to0$ and $pT\to G\sim\Gamma(R_\infty)$. So $d_R$ tends to the statistic for the scale of $G$ with known shape. Since $\log G$ has a log-concave density, [Theorem 7](location.md) gives the bound $e^{-c/2}$.
- $R\to0$: by concavity $d_R\le2R(w-1-\log w)$ with $w=T/\lambda$. Here $R\log(1/w)$ tends to a unit exponential, because $P(T\le t)\approx(pt)^R$, and $Rw\to0$ in probability. So the limit of the bound is $\chi^2_2$.

Let $\varepsilon\to0$. Since $P(\chi^2_1>c)\le e^{-c/2}$ for all $c>0$, part 2 follows. $\square$

*Proof of Lemma 2.* Let $r_1=(1+\varepsilon)r$ and let $H^2=\sum_x(\sqrt{f_0}-\sqrt{f_1})^2$ for one observation, with $f_0$ the truth and $f_1$ having size $r_1$ and any probability $p_1$.

*Claim:* $H^2\ge c_{\varepsilon,\delta}\min\{1,r\log(1/p)\}$ for all $r>0$, $p\le1-\delta$ and all $p_1$. Otherwise the ratio tends to $0$ along a sequence. Pass to subsequences and put $k=r\log(1/p)$. Below we compare limits of $x$ or of a function of it. That is enough, because mapping can only reduce the Hellinger distance, and it is lower semicontinuous under weak convergence, also for measures divided by $k$.

- *$r\to\infty$.* $f_0$ is asymptotically normal with mean $\mu$ and variance $\mu(1+\mu/r)\to\infty$, of smaller order than $\mu^2$. So $f_1$ must have mean $\mu_1\sim\mu$ and the same variance to first order. But its variance is $\mu_1\{1+\mu_1/(r(1+\varepsilon))\}$ and $\mu/r\ge\delta$, a contradiction.
- *$r\to r_\infty\in(0,\infty)$.* The limits, of $x$ or of $px$, are negative binomial or gamma laws with different sizes, hence different.
- *$r\to0$, $k\to k_\infty\in(0,\infty]$.* Then $p\to0$. Put $v=\log x/\log(1/p)$, and $v=0$ for $x=0$. The distribution function of $v$ tends to $e^{-k(1-v)}$ on $[0,1]$, and under $f_1$ it is $e^{-\{k_1-(1+\varepsilon)kv\}_+}$ with some $k_1$. These differ. If $k_\infty=\infty$ compare $k(1-v)$, which is exponential with rate $1$ or $1+\varepsilon$.
- *$r\to0$, $k\to0$.* Divide the masses on $x\ge1$ by $k$. If $p$ has a positive limit, $f_0(j)/r\to q^j/j$ and $f_1(j)/r\to(1+\varepsilon)\zeta q_1^j/j$ with $\zeta=\lim p_1^{r_1}\le1$. They agree for all $j$ only if $q_1=q<1$ and $\zeta=1/(1+\varepsilon)$. But $\zeta<1$ needs $p_1\to0$, so $q_1=1$.
  If $p\to0$, $v$ has limiting density $1$ on $(0,1)$ under $f_0$, and $(1+\varepsilon)\zeta$ up to some endpoint under $f_1$. They agree on $(0,1)$ only if $\zeta=1/(1+\varepsilon)$ and the endpoint is at least $1$. But with that $\zeta$ and $k\to0$ the endpoint tends to infinity, and $f_1$ has mass about $1-\zeta$ on $v>1$, where $f_0$ has $o(k)$. Then $H^2$ is bounded below.

So $nH^2\ge c\min(n,\kappa)\to\infty$, and for one fixed $p_1$ the affinity bound gives
$$P\{\ell(f_1)\ge\ell(f_0)-1\}\le e^{1/2}(1-H^2/2)^n\to0.$$

*All means at once.* The profile has one peak, so $\hat r>r_1$ implies $\ell(r_1,T/n)\ge\ell(r,T/n)\ge\ell(r,\mu)$. With $R_1=nr_1$, replacing $T$ by $\lambda'=Te^y$ with $y\ge0$ costs $\tfrac12d_{R_1}(T,\lambda')\le R_1(e^{-y}-1+y)\le R_1\min(y,y^2/2)$, which is at most $1$ if $y\le\max(R_1^{-1},R_1^{-1/2})$. So a grid in $\log\lambda'$ with that step covers every $T$ in its range.
If $R\ge1$, $\log(T/\lambda)$ is $O_P(R^{-1/2})$, because $\lambda\ge\delta R$. If $R\le1$, $\log(T/\lambda)$ is bounded above in probability, and $R\log(\lambda/T)$ is too. So with probability at least $1-\eta$ a number $M_\eta$ of grid points is enough, whatever $n$ and the truth. The union bound finishes the proof. $\square$

## Numbers

**Exact sums for the rare limit.** The largest sizes on a grid with $.02\le R\le1000$, $p\ge3\cdot10^{-4}$ and at most 90 positive counts. Points where the sums miss more than $10^{-3}$ of the mass are left out, among them all with $\kappa$ above about $64$: 211 of 2025 points for the mean and 586 of 2700 for the other two.

| Cutoff | mean | size | probability |
|---:|---:|---:|---:|
| 3.84 | 8.2% | 8.3% | 10.5% |
| 5.99 | 2.3% | 2.6% | 2.8% |
| 6.185 | 2.2% | 2.0% | 2.5% |

These are smaller than the limits because convergence to the bad cases is slow: like $1/\log(1/p)$ at the corner, and like $\lambda^{-1/2}$ for the rare twos. So the room that $5.99$ has on this grid says nothing about the limits, which lie outside it.

**The corner that the grid leaves out.** For the mean the size of $5.99$ tends to $5(1-e^{-\kappa})$ percent as $R\to0$. With $\kappa$ large too this is exactly $5$, and nothing proved here excludes that it is approached from above. Simulation of the limit model, 200 000 samples per cell, standard error at most $.02$:

| $R$ | $\kappa$ | size of $5.99$ | $5(1-e^{-\kappa})(1-R\log\frac1R)$ |
|---:|---:|---:|---:|
| .03 | 20 | 4.40 | 4.47 |
| .01 | 7 | 4.67 | 4.77 |
| .01 | 40 | 4.74 | 4.77 |
| .001 | 15 | 4.96 | 4.97 |

It is approached from below. The last column is a heuristic. In the profile $\log(1+T/R')/L$ is $V+\log(L/s)/L$ rather than $V$, which lowers $D_\mu$ by a relative order $R\log(1/R)$.

**Rare twos.** Simulated with $n=10^{13}$ and $n\mu=10^6$, cutoff $6$: at $m=3.05$ it is $5.3\%$ for the size and for the probability, and $5.2\%$ for the Poisson.

**Full fits at $n=200$,** separate code, 10 000 samples, percent rejected at $3.84$ and $5.99$:

| mean | size | mean | size | probability |
|---:|---:|---:|---:|---:|
| .05 | .005 | 2.9 / 0.4 | 4.5 / 1.3 | 6.9 / 0.8 |
| .5 | .005 | 5.5 / 2.0 | 4.8 / 1.3 | 5.7 / 2.2 |
| 40 | .0004 | 5.1 / 0.5 | 4.5 / 1.7 | 5.0 / 0.6 |

The script repeats these with 4000 samples.

## Prior work

From recall, not checked for this chapter: that coverage of a lattice family is worst at interval endpoints is used by Wang (2007) and Chen (2007), cited in the [README](README.md#prior-work). The law of $K$ given $T$ in the rare limit is the Ewens distribution of the number of types, with $R$ as its parameter. We know of no uniform cutoff for the negative binomial, but have not searched for one.

## Open

- A proof that the size of $5.99$ for the mean stays below 5 percent in the rare limit, instead of the tables. Near $R=\infty$ with $\lambda\to\infty$, and near $p=0$ with $R$ bounded below, the limits leave strict room. As $R\to0$ and $\kappa\to\infty$ they do not. There the loss $R\log(1/R)$ must be proved with an error $O(R)$ uniform in $\kappa$. Only then does a compact set of truths remain.
- The Gaussian regime for the size and the probability: a uniform quadratic expansion of the one-dimensional profile $f(\theta)$ when $n\mu^2(1+1/r)\to\infty$, with a face at $\theta=0$. Rare twos must also be treated along general sequences, including $n\mu^2$ with a positive limit, and so must rare counts with $\kappa$ large, where the size of $6.185$ tends to 5 percent. Together with the corner below this would give $c^*=6.185$.
- The corner with $\kappa\to\infty$ and $R$ bounded for the probability. We expect the gamma scale law with known shape, hence $5.99$.
- The limit of each row of the one-parameter table, and Yule–Simon and Zipf–Mandelbrot.
