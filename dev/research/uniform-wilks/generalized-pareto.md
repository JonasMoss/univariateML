# The generalized Pareto with a known threshold

Part of [Uniform Wilks sets](README.md). Uses [Theorem 7](location.md), [Theorem 9](vanishing-index.md) and [Theorem 4](interest.md). [Numerical check](check_generalized_pareto.py). Written 2027-01-02. Reviewed once by an independent AI agent, whose corrections are included.

**Status.** The theorem below is proved over the whole closed model $\xi\ge-1$. The proof cites a standard rate theorem for maximum likelihood from recall and uses Theorem 9 for $\xi\to\infty$. Extreme quantiles have an upper bound only. Simulation is a small check: full fits move towards the limits, slowly.

Excesses have density $\frac1\sigma(1+\xi x/\sigma)^{-1-1/\xi}$ with $\sigma>0$ and $\xi\ge-1$ unknown. Below $-1$ the likelihood is unbounded, and $\xi=-1$ is the uniform on $[0,\sigma]$. The maximum over $\xi\ge-1$ is [attained](../../../univariateML-cpp/include/cppunivariate/distributions/gpd/README.md#details).

**Theorem 12 (generalized Pareto).** The smallest 95 percent cutoffs that are valid uniformly over all $(\sigma,\xi)$ with $\xi\ge-1$, as $n\to\infty$, are

| Parameter | Cutoff | Where it binds |
|---|---:|---|
| shape $\xi$ | $3.84$ | every fixed $\xi>-1$ |
| endpoint $-\sigma/\xi$, with value $\infty$ for $\xi\ge0$ | $5.99$ | $\xi\to-1$ |
| scale $\sigma$ | $7.05$ | $\xi=-1$ |
| mean $\sigma/(1-\xi)$, with value $\infty$ for $\xi\ge1$ | $7.05$ | $\xi=-1$ |
| quantile at any fixed level | $7.05$ | $\xi=-1$ |

Here $7.05$ is the 95 percent point of $\tfrac12\chi^2_2+\tfrac12\chi^2_3$. Uniformly over truths with $\xi\ge-1+\varepsilon$, still fitting over $\xi\ge-1$, $3.84$ is enough for the mean and the quantile, and $5.99$ for $\sigma$, where $\xi\to\infty$ now binds.

At the uniform, $3.84$ has limiting size $21.3$ percent and $5.99$ has $8.1$ percent for $\sigma$, the mean and a quantile. *Valid* means that the limit superior of the worst size is at most 5 percent.

## Why

For $\xi<0$ use the endpoint $\theta=-\sigma/\xi$ and $a=-1/\xi\ge1$, so that $f(x)=\frac a\theta(1-x/\theta)^{a-1}$. For $a<2$ the endpoint is learned at rate $n^{-1/a}$, from the few largest observations. The index $a$ is learned at rate $n^{-1/2}$, from all of them. In the limit the two are independent experiments.

- The statistic for $\theta$ becomes that of a log-concave location, at most $\chi^2_2$. At $a=1$ it is exactly $\chi^2_2$.
- The scale, the mean and a quantile are smooth functions of both. At the rate of the endpoint $a$ is fixed, so the null can still move $\theta$ freely and loses only the information about $a$. This gives $\chi^2_1$.
- At $a=1$ that freedom is cut in half. The null $\sigma=\sigma_0$ is $\theta=a\sigma_0$, and $a\ge1$ forces $\theta\ge\theta_0$. The fit wants a smaller endpoint and the null cannot follow. Both gains count: $\chi^2_2$ from the endpoint, and $\tfrac12\chi^2_0+\tfrac12\chi^2_1$ from the index, which lies on its boundary.

## Setup

All five parameters are equivariant, so only $n$ and the true $\xi_0$ matter. It is enough to treat sequences with $\xi_0\to\xi_*\in[-1,\infty]$. Cases 1 and 2 have $\xi_*<0$.

Let $\theta_0=1$, $y_i=1-x_i$, $1+t'=\theta/\theta_0$ and $u=a-a_0$. Since $1-x/\theta=(y+t')/(1+t')$, the log-likelihood relative to the truth is exactly
$$\ell=A(a)+T(t')-u\,R(t'),\tag{1}$$
$$A(a)=n\Bigl\{\log\frac a{a_0}-\frac u{a_0}\Bigr\}+uW,\quad W=\sum\Bigl(\log y_i+\frac1{a_0}\Bigr),\quad R(t')=\sum\Bigl\{\log(1+t')-\log\Bigl(1+\frac{t'}{y_i}\Bigr)\Bigr\},$$
$$T(t')=-n\log(1+t')-(a_0-1)R(t').$$
$A$ is the log-likelihood of $a$ with the endpoint known, and $T$ that of the endpoint with $a$ known. Three facts hold for every $n$.

- $A$ is concave, and $2\sup_{a>0}A\to\chi^2_1$ uniformly in $a_0$, since $-a_0\log y_i$ are unit exponentials.
- $T$ is concave in $1/\theta$, and $T(0)=0$.
- $P(2\sup T>c)\le e^{-c/2}$ by Theorem 7, since $\log X$ has a log-concave density for known $a\ge1$.

**Lemma 1 (rates).** Let $a_0\to a_*\in[1,\infty)$ and put $\omega(t)=|t|^{a_0}+t^2\int_{|t|}^1y^{a_0-3}dy$. Every fit at least as good as the truth satisfies $u=O_P(n^{-1/2})$ and $\omega(t')=O_P(1/n)$, uniformly over such fits.

*Proof.* *Consistency.* Every density is at most $g(\xi)/x\le1/x$ with $g(\xi)\to0$ as $\xi\to\infty$, and at most $1/\sigma$. As $\sigma\to0$ with $\xi$ bounded, $f(x)\to0$ for each $x>0$. So $f\to0$ pointwise whenever the parameters leave compact sets. Densities are upper semicontinuous in the parameters, also at $\xi=-1$, and $E\log^2X$ is bounded. Wald's argument puts all such fits in any neighborhood of $(1,a_*)$, with probability tending to one.

*Hellinger distance.* In a small neighborhood $c(u^2+\omega)\le H^2\le C(u^2+\omega)$. For the upper bound, moving $a$ alone costs $C|u|$. Moving $\theta$ alone costs at most $C\sqrt\omega$: the part $y\le2|t'|$ has mass $O(|t'|^{a_0})$, and elsewhere the root of the density ratio differs from $1$ by at most $C|t'|/y$.

For the lower bound suppose $H^2/(u^2+\omega)\to0$ along a sequence. If $\omega\le cu^2$ with $c$ small, the triangle inequality gives a contradiction, since moving $a$ alone has $H\ge c'|u|$. So let $u^2\le C\omega$.
- If $a_*<2$, then $\omega\asymp|t'|^{a_0}$. One of the two densities vanishes beyond the smaller endpoint, where the other has mass $|t'|^{a_0}$ or $\{t'/(1+t')\}^{a}$. That mass is a lower bound for $H^2$. It is of order $|t'|^{a_0}$ because $u\log|t'|\to0$.
- If $a_*>2$, the model is differentiable in quadratic mean with nonsingular information.
- If $a_*=2$, then $\omega/|t'|^{a_0}\to\infty$. On $y\ge K|t'|$ the difference of root densities is $\tfrac12\{u(\log y+1/a_0)+t'((a_0-1)/y-a_0)\}\sqrt{f_0}$, with an error of norm $o(\sqrt\omega)$. The cross term is $O(ut')=o(\omega)$, so the squared norm is at least $c(u^2+\omega)$.

*Entropy.* For $a_1\le a\le a_2$ and $b_1\le1/\theta\le b_2$ the density lies between $a_1b_1(1-b_2x)_+^{a_2-1}$ and $a_2b_2(1-b_1x)_+^{a_1-1}$. By the upper bound this bracket has Hellinger size at most $C(a_2-a_1)+C\sqrt{\omega(b_2/b_1-1)}$. Here $\omega$ has $a$ in place of $a_0$, which costs at most a small power of the increment. Since $\omega(\lambda t)\le C\lambda\,\omega(t)$ for $\lambda\le1$, a Hellinger ball of radius $r$ is covered by $C\varepsilon^{-C}$ brackets of size $\varepsilon r$. All constants are uniform in $a_0$ near $a_*$. The rate theorem for maximum likelihood (van der Vaart and Wellner 1996, Theorems 3.4.1 and 3.4.4, from recall) then gives $H=O_P(n^{-1/2})$ for all fits at least as good as the truth. $\square$

The null contains the truth, so the lemma applies to the null fits as well.

## Case 1: $-1\le\xi_*<-1/2$

So $a_*\in[1,2)$. Put $t=n^{1/a_0}t'$ and $v_i=n^{1/a_0}y_i$, with $v_1$ the smallest. Then $v_1^{a_0}\to\mathrm{Exp}(1)$. By Lemma 1, $t=O_P(1)$ and $u=O_P(n^{-1/2})$.

**Step 1. The coupling vanishes.** Fix $\delta\in(0,1)$ and $B$. On $-(1-\delta)v_1\le t\le B$,
$$|R|\le Cn^{1-1/a_0}+C_\delta\sum\frac1{v_i}=O_P(n^{1-1/a_0}\log n)=o_P(\sqrt n),$$
because $O_P(1)$ of the $v_i$ are below $1$, and $E\sum_{v_i>1}v_i^{-1}\le a_0\int_1^{n^{1/a_0}}v^{a_0-2}dv$. So $uR=o_P(1)$ there.

*Close to $-v_1$* compare $t\le-(1-\delta)v_1$ with $t+\delta v_1$, for $\delta<\tfrac12$. Dropping the gain of $v_1$ itself, which is nonnegative because $a\ge1$, (1) gives
$$\ell(t+\delta v_1,a)-\ell(t,a)\ge\delta v_1\Bigl\{(a-1)\sum_{i\ge2}\frac1{v_i}-a\,n^{1-1/a_0}\Bigr\}-o_P(1).$$
For $a=a_0$ the bracket is bounded below in probability: $\sum_{v_i>1}v_i^{-1}$ has variance at most $\int_1^\infty a_0v^{a_0-3}dv$, and $a_0-1$ times its mean is $a_0n^{1-1/a_0}-a_0$. The change from $a_0$ to $a$ is $o_P(1)$, as above. So moving away from $-v_1$ loses at most $\delta\,O_P(1)$, in $\ell$ and in $T$. Letting $\delta\to0$,
$$\sup\ell=\sup_{a\ge1}A+\sup T+o_P(1).\tag{2}$$

**Step 2. Endpoint, shape, both.** With $t'=0$ the coupling is zero, so the null fit for $\theta$ is $\sup_{a\ge1}A$ and $D_\theta=2\sup T+o_P(1)$. With $u=0$ the null fit for $\xi$ is $\sup T$ and $D_\xi=2\sup_{a\ge1}A+o_P(1)$. So $5.99$ is valid for the endpoint and $3.84$ for the shape.

The two are asymptotically independent. Up to small probability, $\sup T$ depends on the $O_P(1)$ observations with $v_i\le V$ and on a remainder whose variance tends to zero as $V\to\infty$. Given those, the other observations are independent and $W$ has the same normal limit.

**Step 3. Functions of both.** For $\sigma$, the mean and the quantile at level $p$, the null is the curve $\theta/\theta_0=\psi(a)/\psi(a_0)$ on $a\ge1$, with
$$\psi(a)=a,\qquad a+1,\qquad 1/\{1-(1-p)^{1/a}\}.$$
Each $\psi$ is smooth with $\psi'>0$. On the null, $t=O_P(1)$ means $u=O_P(n^{-1/a_0})=o_P(n^{-1/2})$, so $A=o_P(1)$ and $\ell=T+o_P(1)$. What remains of $a\ge1$ is the constraint
$$t\ge-\tau_n,\qquad\tau_n=n^{1/a_0}\{1-\psi(1)/\psi(a_0)\}.$$
The shift in Step 1 only moves $t$ up, so it respects this. Therefore
$$D_\psi=2\sup_{a\ge1}A+2\Bigl\{\sup T-\sup_{t\ge-\tau_n}T\Bigr\}+o_P(1).\tag{3}$$

*If $\tau_n\to\infty$,* the second term vanishes and $D_\psi$ is at most $\chi^2_1$ in the limit. This covers every fixed $\xi_0$ in $(-1,-\frac12)$.

*If $\tau_n\to\tau<\infty$,* then $a_0-1=O(n^{-1/a_0})$, which gives $n^{1/a_0}/n\to1$ and $a_0-1=O(1/n)$. Now $T(t)\to-t$ on $t>-v_1$, and $\sup_{a\ge1}A\to\tfrac12Z_+^2$ with $Z\sim N(0,1)$ independent of $v_1$. So
$$D_\psi\to2(v_1-\tau)_++Z_+^2.$$
This is largest at $\tau=0$, where $2v_1\sim\chi^2_2$ and the sum is $\tfrac12\chi^2_2+\tfrac12\chi^2_3$. So $7.05$ is valid.

**Sharpness.** At $\xi_0=-1$ we have $\tau_n=0$ for every $n$, so $7.05$ cannot be lowered for the three functions. There also $T=-n\log\theta$ on $\theta\ge\max x_i$, so $D_\theta\to\chi^2_2$ and $5.99$ cannot be lowered for the endpoint. $\square$

## Case 2: $\xi_*=-1/2$

Let $m(s)=\int_s^1a_0y^{a_0-3}dy$ and let $s$ solve $n\,s^2m(s)=1$. At $a_0=2$ this is the known $\sqrt{n\log n}$ rate. As $a_0\to2$ from either side, $m(s)\to\infty$ and $n\,s^{a_0}\to0$.

So with probability tending to one no observation has $y_i$ within a fixed multiple of $s$. Put $t'=hs$. Then $\sum s^2y_i^{-2}\to1$ in probability by truncation at $y=s$, $\sum s^3y_i^{-3}\to0$, and $s\sum(1/y_i-E\,1/y_i)$ is asymptotically $N(0,1)$ by Lyapunov's theorem for the truncated terms. It is asymptotically independent of $W/\sqrt n$, because their covariance is $O(s\sqrt n)=O(m(s)^{-1/2})$. Since $ns^2\to0$,
$$T(hs)\to hG-\tfrac12h^2,\qquad uR=O_P\bigl(n^{-1/2}\,ns\bigr)=O_P(m(s)^{-1/2})\to0.$$
By concavity the convergence is uniform on compact sets of $h$, and Lemma 1 gives $h=O_P(1)$. So $\ell$ is a sum of two Gaussian experiments with the same separation as before, and no boundary is near. Hence $D_\theta=2\sup T\to\chi^2_1$ and $D_\xi=2\sup A\to\chi^2_1$. For the other three, $u=O(s)=o(n^{-1/2})$ on the null, so $D_\psi\to\chi^2_1$.

## Case 3: $-1/2<\xi_*<\infty$

The model is regular, and $\xi=0$ is an interior point in the coordinates $\eta=1/\sigma$ and $b=\xi/\sigma$. We check the conditions of Theorem 4, with no faces.

- *For $\xi_*<0$:* Lemma 1 gives the rate $n^{-1/2}$. In (1), $T$ is concave in $1/\theta$ and $\sum\log(1+t'/y_i)$ is concave in $t'$, so pointwise quadratic expansions are uniform on compact sets. They hold pointwise because $E\,y^{-2}<\infty$ uniformly near $a_*>2$ and $\max_i|t'|/y_i\to0$.
- *For $\xi_*\ge0$:* consistency is as in Lemma 1. For $\xi\ge-\frac14$ near $\xi_*$ the gradient of $\sqrt f$ in $(\eta,b)$ has a square-integrable envelope on a small box, and the information is nonsingular and continuous. So brackets have size proportional to their side, and the same theorem gives the rate $n^{-1/2}$. At that scale a Taylor expansion applies. For $\xi_*>0$ the third derivatives are bounded by powers of $\log(1+x)$.
  For $\xi_*=0$ put $\sigma_0=1$. They are bounded by $C(1+x)^k\{1+(1+bx)^{-3}\}$, and $1+bx_i$ may come close to $0$ if $\xi_0\uparrow0$ slowly. But for $\xi_0<0$, $\min_i(1+b_0x_i)=n^{\xi_0}e^{O_P(|\xi_0|)}=n^{-o(1)}$ and $\max x_i=O_P(\log n)$, since $x\le-\log(1+b_0x)/|b_0|$, a unit exponential. So $1+bx_i\ge\frac12(1+b_0x_i)$ for all $i$ when $|b-b_0|\le Cn^{-1/2}$, with probability tending to one. The bound then has bounded mean, because $E(1+b_0X)^{-m}=a_0/(a_0-m)$ and $a_0\to\infty$.

The level sets are regular in $(\eta,b)$. For $\xi$ and $\sigma$ this is clear. The endpoint fixes $b$. The mean fixes $1/\text{mean}=\eta-b$, which is linear, also through $\xi=1$. A quantile is smooth with nonzero gradient. So each null is locally a line, or the half-plane $b\ge0$ or $\eta-b\le0$ when the true endpoint or mean is infinite. Theorem 4 gives $\chi^2_1$ for the lines. A half-plane contains the truth, so its limit is at most the squared distance to a half-plane, which is below $\chi^2_1$.

In particular $3.84$ is exact in the limit for the shape at every fixed $\xi_0>-1$, and it cannot be lowered.

## Case 4: $\xi_*=\infty$

Let $a_0=1/\xi_0\to0$, and let $s$ be the logarithm of the Lomax scale $\sigma/\xi$, with true value $0$.

*Fits with $\xi\le0$ lose.* Let $M=\max x_i$. Such a fit has log-likelihood at most $-n\log M+n\log n$: at fixed $b\in[-1/M,0]$ the best mean log-likelihood is at most $-\log M+\max(0,-\log\mathcal D)$, where $\mathcal D=n^{-1}\sum\log(1+bx_i)/(bM)\ge n^{-1}\sum x_i/M\ge1/n$. With unit exponentials $E_i=a_0\log(1+x_i)$ the truth is ahead by at least
$$n\bigl\{(\max E_i-\bar E)/a_0-\log(n/a_0)-O_P(1)\bigr\}\to\infty.$$

So Theorem 9 applies. Its statistic for $s$ equals $K+o_P(1)$, with $K$ the known-index statistic and $P(K>c)\le e^{-c/2}$. By its part 3 this also holds for $\log\sigma=s-\log a$, so $5.99$ is valid for $\sigma$, and $7.05$ too. For $\xi$ the limit is $\chi^2_1$. The best fit has $\xi>1$ with probability tending to one, so the statistics for the endpoint and the mean are $0$.

*A quantile.* Let $L=-\log(1-p)>0$. The null is $s+\log(e^{L/a}-1)=\log(e^{L/a_0}-1)$, so $a/a_0-1=(a_0s/L)\{1+o(1)\}$. Let $\hat s$ attain $K$. With $\lambda=na_0$, $\hat s=O_P(1)$ times $1+1/\lambda$ if $\lambda$ stays bounded, and times $\lambda^{-1/2}$ if $\lambda\to\infty$. So on the null at $\hat s$ the relative change of $a$ is $O_P(1/n)$ or $O_P(\sqrt{a_0/n})$, which is $o_P(n^{-1/2})$. The loss in the index part is then $o_P(1)$, and so is the coupling: by inequality (1) in the proof of Theorem 9 it is $O(\lambda|a/a_0-1||\hat s|)$, which is $O_P(1/n)$ or $O_P(a_0)$. So the null reaches at least $K/2-o_P(1)$, and $D_p\le D_\xi+o_P(1)$. $\square$

## Extreme quantiles and other functions

When $1-p$ tends to zero with $n$, a quantile turns into the endpoint. The change happens where $\kappa=\sqrt n\,(1-p)\log\frac1{1-p}$ is of order one. That is an ordinary case: for $p=.99$ and $n=1000$, $\kappa=1.5$.

**Proposition (monotone curves).** Let the null be the graph of a continuous monotone curve between $\theta$ and $a\ge1$ through the truth, with no endpoint inside $\{\theta>0,a\ge1\}$. It may change with $n$. The level curves of $\sigma$, the mean and every quantile are of this kind. Then along every sequence with $\xi_*\in[-1,-\frac12]$
$$\limsup P(D>c)\le\tfrac12\bigl\{P(\chi^2_3>c)+P(\max(\chi^2_1,\chi^2_2)>c)\bigr\},$$
with the two variables in the maximum independent. So $7.21$ is valid.

*Proof.* Let $\hat t$ and $\hat a$ maximize $T$ and $A$ over $a\ge1$. Take an increasing curve. If $\hat t$ and $\hat a-a_0$ have the same sign, follow the curve from the truth until it leaves the rectangle between $(0,a_0)$ and $(\hat t,\hat a)$. If it leaves where $a=\hat a$, the null gains at least $\sup A$, since $T\ge0$ between $0$ and $\hat t$. If it leaves where $t=\hat t$, it gains at least $\sup T$. So $D\le2\max(\sup T,\sup A)+o_P(1)$ by (2). If $\hat t$ is too close to $-v_1$, use the shifted point of Step 1. With opposite signs $D\le2\sup T+2\sup A+o_P(1)$.
In the limit $A$ comes from a normal $Z$ that is independent of $T$, $\hat a-a_0$ has the sign of $Z$ or is zero, and $2\sup A\le Z^2$. The sign of $Z$ is independent of $|Z|$ and $T$, so each case has probability one half. A decreasing curve is the same with the signs exchanged. Finally $2\sup T$ is stochastically at most $\chi^2_2$. $\square$

In the limit near $\xi=-1$ the quantile statistic is explicit: $T=-t$ on $t\ge-v_1$, the null is $t=\kappa\alpha$, and $\alpha=\sqrt n(a-a_0)\ge-\alpha_0$. Numerically its 95 percent point is largest at or very near $\alpha_0=0$, where it rises from $5.99$ at $\kappa=0$ to $7.05$. There $D\le2v_1+Z_+^2$, which proves the bound for $\alpha_0=0$. So $7.05$ probably holds for all levels at once.

**Both parameters together** need $7.81$, the value of $\chi^2_3$, for $\xi_*\in[-1,-\frac12]$. By Step 2 the joint statistic is $2\sup T+2\sup_{a\ge1}A+o_P(1)$, with independent parts that are at most $\chi^2_2$ and $\chi^2_1$. It is attained as $a_0\to1$ with $\sqrt n(a_0-1)\to\infty$: then the constraint on $a$ is out of reach, and $T(t)\to-t$.

## Small samples

Size in percent of $3.84$ and $5.99$ over full fits with a global search, 2000 samples per row. The standard error is about $.5$ at 5 percent. The quantile is at $p=.99$.

| $n$ | $\xi_0$ | $\xi$ | $\sigma$ | endpoint | mean | quantile |
|---:|---:|---:|---:|---:|---:|---:|
| 20 | $-1$ | .4, .1 | 15.9, 5.9 | 7.5, 1.3 | 15.7, 5.5 | 8.9, 1.9 |
| 20 | $-.75$ | 10.8, 1.5 | 6.1, 1.1 | 15.1, 4.0 | 9.7, 2.8 | 15.7, 4.7 |
| 20 | $-.5$ | 17.5, 7.3 | 12.0, 3.8 | 18.4, 7.2 | 11.3, 4.2 | 16.9, 7.1 |
| 20 | $0$ | 11.2, 5.1 | 8.8, 3.4 | 10.3, 4.9 | 7.4, 2.5 | 10.9, 4.9 |
| 200 | $-1$ | .7, .1 | 18.6, 6.9 | 11.6, 3.6 | 18.6, 6.9 | 14.9, 4.9 |
| 200 | $-.995$ | .9, .2 | 7.2, 2.1 | 11.5, 3.5 | 11.4, 4.1 | 13.6, 4.5 |
| 200 | $-.9$ | 8.1, 1.5 | 6.3, 1.0 | 13.4, 4.7 | 5.5, 1.1 | 12.6, 4.4 |
| 200 | $-.75$ | 7.5, 2.6 | 7.0, 2.1 | 9.8, 2.8 | 6.3, 1.7 | 10.2, 3.0 |
| 200 | $-.5$ | 7.1, 2.2 | 6.4, 1.9 | 5.5, 1.6 | 5.7, 1.5 | 5.9, 1.8 |
| 200 | $0$ | 5.2, 1.7 | 4.7, 1.1 | 3.7, 1.2 | 4.4, 1.3 | 5.9, 1.7 |
| 10000 | $-1$ | | 19.7, 7.4 | 14.0, 4.8 | | |
| limit | $-1$ | 2.5, .7 | 21.3, 8.1 | 14.7, 5.0 | 21.3, 8.1 | 21.3, 8.1 |

- At the uniform the sizes rise slowly to the limit, from below. The error there is of order $\log n/\sqrt n$.
- At $n=20$ the worst case for the shape, the endpoint and the quantile is around $\xi=-\frac12$. For $\sigma$ and the mean it is still the uniform. At $-\frac12$ the cutoff $3.84$ fails for all five parameters, the shape included. That is a small-sample effect and not an edge: no limit law predicts it. At $n=200$ it is mostly gone.

## Prior work

From recall, no sources reread: Smith (1985) has the three regimes at $\alpha=-1/\xi$ below, at and above $2$, and the asymptotic independence of endpoint and shape for $1<\alpha<2$. The exact $\chi^2_2$ law for the endpoint of a uniform is older (Hogg 1956). We know of no uniform cutoff for this model and no statement of the law $\tfrac12\chi^2_2+\tfrac12\chi^2_3$ at the uniform.

## Open

- Whether $7.05$ is valid uniformly over all quantile levels. Proved for $\xi_*\in[-1,-\frac12]$: at most $7.21$. Levels tending to $0$ while $\xi\to\infty$ are not treated.
- Error bounds. The neglected terms are of order $n^{1/2-1/a_0}\log n$, which is very slow near $\xi=-1/2$, so the limits say little about moderate $n$.
- The same structure, one endpoint and one $\sqrt n$ parameter that meet a boundary at the uniform, should occur for the beta with an unknown endpoint and for power-function families. Not checked.
