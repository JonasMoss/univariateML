# The gamma over its whole parameter space

Part of [Uniform Wilks sets](README.md). [Numerical checks](check_gamma.py). Written 2027-01-01; reviewed once by an independent AI agent, corrections included.

Take $n\ge2$ independent observations from the gamma with shape $\alpha_0>0$, scale $\theta_0>0$ and mean $\mu_0=\alpha_0\theta_0$, all unknown.

**Theorem.** As $n\to\infty$, uniformly over all $(\alpha_0,\theta_0)$:

| Parameter | Smallest valid 95 percent cutoff | Limit law of $D$ |
|---|---:|---|
| shape | $3.84$ | $\chi^2_1$ everywhere |
| scale, mean | $5.99$ | $D_\lambda$ when $n\alpha_0\to\lambda$; here $D_0\sim\chi^2_2$ and $D_\infty\sim\chi^2_1$ |

A cutoff is *valid* if the limit superior of its worst size is at most 5 percent. At each fixed $n$ the worst size of $5.99$ is slightly above that, see [Finite samples](#finite-samples).

Here $D_\lambda=2\lambda h(r)$ with $h(x)=x-1-\log x$ and $\lambda r\sim\Gamma(\lambda)$: the statistic when the shape is known. For the mean there is a bound at every $n$:
$$P(D>c)\le e^{-c/2}+c\sqrt{1/n+1/n^2}.$$

So the scale and mean are hard only because $n\alpha_0$, the information about the log scale, can stay bounded.

## Step 1. The known-shape statistic is below $\chi^2_2$

**Lemma 1.** For every $\lambda>0$, $\lambda h(r)$ is below a unit exponential in likelihood-ratio order. So $P(D_\lambda>c)\le e^{-c/2}$.

*Proof.* The density of $r$ is $C\,r^{-1}e^{-\lambda h(r)}$. Each $s>0$ has two solutions $a<1<b$ of $h=s$, and $|h'(r)|=|r-1|/r$. So $h(r)$ has density
$$C\,w(s)\,e^{-\lambda s},\qquad w=\frac1{1-a}+\frac1{b-1}.$$
As $s$ grows, $a$ falls and $b$ rises, so $w$ decreases. Hence the density divided by $\lambda e^{-\lambda s}$ decreases. $\square$

As $\lambda\to0$ we get $\chi^2_2$, so the bound cannot be improved. Numerically the tail of $D_\lambda$ decreases in $\lambda$, from $\chi^2_2$ to $\chi^2_1$; we have not proved this and do not use it.

## Step 2. The likelihood splits

Let $W=\log\bar x-\overline{\log x}$ and $k(\alpha)=\log\alpha-\psi(\alpha)$. Apart from terms without parameters, the log-likelihood is
$$P(\alpha)-n\alpha\,h(\bar x/\mu),\qquad P(\alpha)=n\{\alpha\log\alpha-\alpha-\log\Gamma(\alpha)-\alpha W\}.$$
The full fit has $\hat\mu=\bar x$ and $k(\hat\alpha)=W$. This fit and the ones below exist and are unique: each maximizes a strictly concave function of $\alpha$ with slope $+\infty$ at $0$ and limit $-\infty$ at $\infty$, since $W>0$ almost surely. By Basu's theorem $W$ is independent of $\bar x$. Let $r=\bar x/\mu_0$ and $\lambda=n\alpha_0$, so that $\lambda r\sim\Gamma(\lambda)$.

Put $m(\alpha)=\alpha^2\psi'(\alpha)-\alpha$. Then $\tfrac12<m<1$, with limits $1$ at $0$ and $\tfrac12$ at $\infty$, and $-\alpha^2P''(\alpha)=n\,m(\alpha)$. The upper bound is $\psi'(\alpha+1)<1/\alpha$; the lower one is the standard $\psi'(\alpha)>1/\alpha+1/(2\alpha^2)$. We also use $0<k(\alpha)<1/\alpha$.

**Lemma 2.** $E\{\alpha_0/\hat\alpha-1\}^2\le4(1/n+1/n^2)$ for every $\alpha_0$.

*Proof.* Since $W$ and $\log\bar x$ are independent, with $E\log\sum x_i=\psi(\lambda)+\log\theta_0$ and variance $\psi'(\lambda)$,
$$EW=k(\alpha_0)-k(\lambda),\qquad \alpha_0^2\operatorname{Var}W=\frac{m(\alpha_0)}n-\frac{m(\lambda)}{n^2}\le\frac1n.$$
Also $\alpha_0k(\lambda)\le\alpha_0/\lambda=1/n$. So $\alpha_0^2E\{W-k(\alpha_0)\}^2\le1/n+1/n^2$. As a function of $1/\alpha$, $k$ has derivative $m\ge\tfrac12$. Hence $|1/\hat\alpha-1/\alpha_0|\le2|W-k(\alpha_0)|$. $\square$

## Step 3. The mean

Here $D=2\min_\alpha\{P(\hat\alpha)-P(\alpha)+n\alpha h(r)\}$. Let $A=2n\hat\alpha h(r)=(\hat\alpha/\alpha_0)D_\lambda$. Then
$$n\log(1+A/n)\le D\le A.$$
The upper bound takes $\alpha=\hat\alpha$. For the lower bound, $-P''\ge n/(2\alpha^2)$ gives $P(\hat\alpha)-P(\alpha)\ge\tfrac n2h(\alpha/\hat\alpha)$. Then minimize $n h(q)+qA$ over $q=\alpha/\hat\alpha$.

The two factors of $A$ are independent. By Lemma 1, with $v=\alpha_0/\hat\alpha$,
$$P(D>c)\le E e^{-cv/2}\le e^{-c/2}+\tfrac c2E|v-1|,$$
and Lemma 2 gives the bound in the theorem. By the same lemma $D=D_\lambda(1+o_P(1))$ uniformly, so the limits follow. Since $D_\lambda\to\chi^2_2$ as $\lambda\to0$, no cutoff below $5.99$ is valid. $\square$

## Step 4. The shape

Let $T=\sqrt n\,\alpha_0\{W-k(\alpha_0)\}$ and $y_i=x_i/\mu_0$. Since $\log r=r-1-h(r)$,
$$T=\frac1{\sqrt n}\sum_i\{\alpha_0h(y_i)-E\alpha_0h(y_i)\}-\frac{D_\lambda}{2\sqrt n}.$$
By Lemma 1 with $\lambda=\alpha_0$, each $\alpha_0h(y_i)$ is below a unit exponential. So its third moment is at most $6$, the centred absolute one is bounded too, and its variance is $m(\alpha_0)>\tfrac12$. By Berry–Esseen $T/\sqrt{m(\alpha_0)}$ is asymptotically standard normal, uniformly in $\alpha_0$.

For $\alpha=\alpha_0(1+\delta/\sqrt n)$ we have $P(\alpha)-P(\alpha_0)=-T\delta-\tfrac12m(\alpha_0)\delta^2+o(1)$, uniformly in $\alpha_0$ and in bounded $\delta$, because $m$ is continuous in $\log\alpha$ with limits at both ends, hence uniformly continuous. Since $P$ is concave, the maximum is $T^2/2m(\alpha_0)+o_P(1)$. So $D\to\chi^2_1$. $\square$

## Step 5. The scale

The null log-likelihood is $f(\alpha)=P(\alpha)-n\alpha h(\bar x/(\alpha\theta_0))$, which is concave in $\alpha$. It is enough to treat sequences with $n\alpha_0\to\lambda\in[0,\infty]$.

**$\lambda<\infty$.** Then $\alpha_0\to0$. With $q=\alpha/\hat\alpha$ and $v=\alpha_0/\hat\alpha$, the argument of $h$ is $rv/q$. Taking $q=1$,
$$D\le2n\hat\alpha h(rv)=2n\hat\alpha\{h(r)+r(v-1)-\log v\}=D_\lambda+o_P(1),$$
since $n\hat\alpha r=O_P(1)$ and $v\to1$. Also $D\ge\min_q\{nh(q)+2n\hat\alpha q\,h(rv/q)\}$. As $D$ is bounded in probability, the minimizer has $h(q)=O_P(1/n)$, so $q\to1$ and the same expansion gives $D\ge D_\lambda+o_P(1)$.

**$\lambda=\infty$.** Let $z=\sqrt\lambda(r-1)$ and $Z=-T/\sqrt{m(\alpha_0)}$. They are independent with standard normal limits. Put
$$\alpha=\alpha_0\Bigl(1+\frac d{\sqrt{n(m+\alpha_0)}}\Bigr),\qquad e^2=\frac m{m+\alpha_0},\qquad g^2=1-e^2,\qquad m=m(\alpha_0).$$
For bounded $d$, $f(\alpha)-P(\alpha_0)=eZd-\tfrac12e^2d^2-\tfrac12(z-gd)^2+o_P(1)$. By concavity its maximum is $\tfrac12(eZ+gz)^2-\tfrac12z^2+o_P(1)$. Step 4 gives $2\{P(\hat\alpha)-P(\alpha_0)\}=Z^2+o_P(1)$. So
$$D=Z^2+z^2-(eZ+gz)^2+o_P(1)=(gZ-ez)^2+o_P(1)\to\chi^2_1.$$
Here $(e,g)$ is a unit vector. Along a subsequence it converges, and the limit of $gZ-ez$ is standard normal whatever $(e,g)$ is.

All limit laws are $D_\lambda$ with $\lambda\in[0,\infty]$, so Lemma 1 makes $5.99$ valid, and $\lambda\to0$ makes it necessary. $\square$

## A cutoff that adapts

Let $q(\lambda)$ be the 95 percent quantile of $D_\lambda$. It is computable from the gamma distribution function:

| $\lambda$ | 0 | .1 | .5 | 1 | 2 | 5 | 10 | 50 | $\infty$ |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| $q(\lambda)$ | 5.99 | 5.48 | 4.76 | 4.41 | 4.15 | 3.97 | 3.91 | 3.85 | 3.84 |

**Corollary.** For the scale and the mean, the cutoff $q(n\hat\alpha)$ gives coverage tending to exactly 95 percent, uniformly over the gamma family.

*Proof.* $\hat\alpha/\alpha_0\to1$ uniformly by Lemma 2. The law of $D_\lambda$ is weakly continuous on $[0,\infty]$ and always has a positive density on $(0,\infty)$, so $q$ is continuous there. So $q(n\hat\alpha)$ tends to the quantile of the limit law, which is continuous. $\square$

No constant can do this, since $q(0)\ne q(\infty)$. The unknown $\lambda$ can be estimated here because the shape is learned from all $n$ observations, however small the total information about the scale.

## Finite samples

**The corner limit at fixed $n$.** Take $\theta_0=1$ and let $\alpha_0\to0$. Then $-\alpha_0\log x_i$ tend to unit exponentials $E_i$, so $-\alpha_0\log\bar x\to\min E_i$ and $\alpha_0W\to\bar E-\min E_i$. Put $\alpha=\beta\alpha_0$. Apart from a common constant, the full log-likelihood tends to $n\log\beta-\beta G$, and both null log-likelihoods to $n\log\beta-\beta(G+E)$, with $E$ and $G$ below. All are concave in $\beta$, so the maxima converge, and for the scale and the mean
$$D\to2n\log\Bigl(1+\frac{E}{G}\Bigr),\qquad E=n\min E_i\sim\Gamma(1),\quad G=\sum E_i-n\min E_i\sim\Gamma(n-1)$$
independent (Rényi's representation).
So $P(D>c)\to e^{-c(n-1)/(2n)}$, and the cutoff must be at least $5.99\,n/(n-1)$.

Simulated rejection rates in percent, 40,000 samples each (10,000 for $n=500$); the nominal rate is 5. The worst is over $n\alpha_0$ from $10^{-4}$ to $1000n$.

| $n$ | scale, mean: 3.84 | scale, mean: 5.99 | shape: 3.84 | scale, mean: $q(n\hat\alpha)$ | $e^{-c(n-1)/2n}$ at 3.84, 5.99 |
|---:|---:|---:|---:|---:|---:|
| 20 | 15.9 | 5.8 | 6.4 | 6.2 | 16.1, 5.8 |
| 100 | 15.0 | 5.3 | 5.3 | 5.3 | 14.9, 5.1 |
| 500 | 14.8 | 4.9 | 5.3 | 5.2 | 14.7, 5.0 |

For the scale and the mean with $5.99$ the worst case was always the corner. The error of $3.84$ for them does not vanish. The error of $3.84$ for the shape and of $q(n\hat\alpha)$ for the scale and mean is the ordinary small-sample kind and does.

**Conjecture.** For the scale and the mean $P(D>c)\le e^{-c(n-1)/(2n)}$ for all $n\ge2$, $c$ and $\alpha_0$. Then $5.99\,n/(n-1)$ would be the exact cutoff at every $n$. A direct search at $n=2,3,5,10$ found no violation.

**A reduction for the mean.** Let $N(\alpha)=\alpha\psi(\alpha)-\alpha-\log\Gamma(\alpha)$, so $dN=(m/\alpha)d\alpha$ and $dk=-dN/\alpha$. The null fit $\alpha_1$ solves $k(\alpha_1)=W+h(r)$, and $D=2n\{N(\hat\alpha)-N(\alpha_1)\}$.
The density of $W$ is proportional to $\kappa(w)e^{-n\alpha_0w}$ with $\kappa$ free of $\alpha_0$. So $D>c$ means $h(r)>H(W)$ for a function $H$, and Lemma 1 bounds the conditional probability by $e^{-n\alpha_0H(W)}$. Now substitute $w'=w+H(w)$, for which $dw'/dw=\hat\alpha/\alpha_1$. The conjecture follows, for all $c$ and $\alpha_0$, if
$$\frac{\kappa'(w)}{\kappa(w)}\ge\alpha\Bigl(n-1-\frac1{m(\alpha)}\Bigr)\quad\text{at }w=k(\alpha),\ \text{for all }\alpha>0.$$
For $n=2$, $\kappa=(1-e^{-2w})^{-1/2}$ and this reads $1/(e^{2k(\alpha)}-1)\le\alpha(1-m)/m$. It holds numerically for $n=2$, with equality to leading order at both ends. The reviewer also found it to hold for $n=3,4,5,10$ on part of the range; that script is not kept. It is not proved, and the scale is not covered.

## Scope

The theorem is about gamma truths. The closure also contains point masses. They have likelihood zero unless all observations are equal, so they do not affect $D$.

Lemma 1 and the split use the gamma likelihood. The mechanism is wider: an index that may vanish, estimated at rate $\sqrt n$, next to a scale whose information is $n$ times that index. The [Lomax](lomax.md) has the same corner law, and [Theorem 7](location.md) extends Lemma 1 to all log-concave location models.
