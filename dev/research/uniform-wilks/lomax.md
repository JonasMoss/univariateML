# The Lomax over its whole parameter space

Part of [Uniform Wilks sets](README.md). Uses [Theorem 7](location.md). [Numerical check](check_lomax.py). Written 2027-01-01; reviewed once by an independent AI agent, corrections included.

Density $\frac a\sigma(1+x/\sigma)^{-a-1}$ on $x>0$, with index $a>0$ and scale $\sigma>0$ both unknown. The model closure adds the exponentials, as $a,\sigma\to\infty$ with $a/\sigma$ fixed.

**Theorem 8.** (Other functions: [below](#every-function).) The smallest 95 percent cutoffs that are valid uniformly over all $(a,\sigma)$ as $n\to\infty$ are

| Parameter | Cutoff | Where it binds |
|---|---:|---|
| index $a$ | $3.84$ | every fixed $a$ |
| scale $\sigma$ | $5.99$ | $na\to0$ |

Valid means that the limit superior of the worst size is at most 5 percent. At each fixed $n$ the worst size of $5.99$ is slightly above that.

Coverage depends on $n$ and the true index $a_0$ only, so take $\sigma_0=1$. It is enough to treat sequences with $a_0\to a_*\in[0,\infty]$.

## Notation

Let $z_i=\log x_i$ and $s=\log\sigma$. Put
$$Y(s)=\sum\log(1+e^{z_i-s}),\qquad M(s)=\sum\frac1{1+e^{z_i-s}},\qquad G(s)=\int_0^sM.$$
Then $Y(0)-Y(s)=ns-G(s)$. Write $Y_0=Y(0)$; $a_0Y_0\sim\Gamma(n)$. With $\sigma$ held at 1 the fitted index is $\tilde a=n/Y_0$, so $\tilde a/a_0=1+O_P(n^{-1/2})$ uniformly. Relative to the null fit, the profile log-likelihood of $\sigma$ and the log-likelihood with the index known are
$$L(s)=-n\log\frac{Y(s)}{Y_0}-G(s),\qquad \ell(s)=(a_0+1)\{Y_0-Y(s)\}-ns.$$
Let $D_\sigma=2\sup L$ and $K=2\sup\ell$. By Theorem 7, $P(K>c)\le e^{-c/2}$ for every $n$ and $a_0$. The statistic for the index is
$$D_a=2n\,h(a_0Y_0/n)+D_\sigma-K,\qquad h(x)=x-1-\log x,$$
and its first term tends to $\chi^2_1$ uniformly in $a_0$.

The profile $L$ can have [several peaks](../evaluations/2026-12-13-lomax-three.md), so concavity cannot localize it.

## Case 1: the index tends to zero

Let $\lambda=na_0$, with a limit in $[0,\infty]$.

**Step 1. Localization:** $|\hat s|=O_P(1+1/\lambda)$. Below, $c,C$ are positive constants and statements hold with probability close to one.

*To the left.* Let $s=-r$ and $B=\sum\log(1+1/x_i)$. Then $-G(-r)\le B$, and $EB\le na_0\int_0^\infty\frac{\log(1+u)}{u(1+u)}du=\lambda\pi^2/6$. So
$$L(-r)\le-n\log\{1+\tilde ar-B/Y_0\}+B,$$
which is negative unless $r=O_P(1)$.

*To the right, $s\le1/(2\tilde a)$.* Let $N(s)=\#\{z_i\le s\}$. Then $M\ge N/2$ and $EN(s)\ge c\lambda s$. By Chebyshev at the points where $EN=T2^k$, $k=0,1,\dots$, all have $N\ge EN/2$ with probability at least $1-8/T$. Since $N$ is monotone, $N\ge EN/4\ge c\lambda s$ in between, with a new $c$.
Hence $G(s)\ge c\lambda s^2$ for $s\ge2T/\lambda$. Since $1-Y(s)/Y_0\le\tilde as\le\tfrac12$,
$$L(s)\le n\tilde as+n\tilde a^2s^2-c\lambda s^2\le2\lambda s+(2a_0-c)\lambda s^2,$$
which is negative for $s>C+2T/\lambda$.

*Further right.* Now $G(s)\ge cns$. Write $E_i=a_0\log(1+x_i)$, unit exponentials, and $z_{\max}$ for the largest $z_i$.

- If $a_0s\le\frac14\log n$, at least $cne^{-a_0s}$ of the $E_i$ exceed $a_0s+2$, by the Dvoretzky–Kiefer–Wolfowitz inequality. Each such $E_i$ adds at least $1/a_0$ to $Y(s)$. So $Y(s)\ge cY_0e^{-a_0s}$, so $L(s)\le n(a_0s+C)-cns<0$.
- If $a_0s>\frac14\log n$ and $s\le z_{\max}$, then $Y(s)\ge\log2$, so $L(s)\le n\log(Cn/a_0)-cn\log n/(4a_0)$, which tends to $-\infty$ faster than $n$.
- If $s>z_{\max}$, put $R=-Y'$. Then $R\le Y$ and $L'=R(1+n/Y)-n\le R$, so $L$ rises by at most $Y(z_{\max})\le n\log2$ and stays negative. This includes the exponential fit at $s=\infty$. $\square$

**Step 2. $\lambda<\infty$.** With $\delta=1-Y(s)/Y_0$ we have $|\delta|\le\tilde a|s|$, and
$$L(s)-\ell(s)=(\tilde a-a_0)\{Y_0-Y(s)\}+O(n\delta^2).$$
At $\hat s$ the first term is $O_P(n^{-1/2}\lambda|\hat s|)$ and the second $O_P(\lambda^2\hat s^2/n)$. Both tend to zero. So $D_\sigma\le K+o_P(1)$. This is all that validity needs: $5.99$ is valid for the scale by Theorem 7, and $D_a\le2nh(a_0Y_0/n)+o_P(1)$, so $3.84$ is valid for the index.

In fact $D_\sigma=K+o_P(1)$. The bounds of Step 1 give $\ell(s)\le\lambda s-c\lambda s^2$ for $2T/\lambda\le s\le1/(2\tilde a)$ and $\ell(-r)\le-\lambda r+(a_0+1)B$. Since $\ell$ is concave, its maximizer is also $O_P(1+1/\lambda)$, and the same comparison applies there. So $D_a\to\chi^2_1$.

**Step 3. $\lambda=\infty$.** Now $\hat s=O_P(1)$. On compact sets the difference above is $|s|\,O_P(\sqrt{\lambda a_0})+s^2O_P(\lambda a_0)$, small next to $\sqrt\lambda|s|$ and $\lambda s^2$.
With $p$ the logistic function, $-\ell''(s)=(a_0+1)\sum p(1-p)(z_i-s)$, and $-\ell''/\lambda$ converges uniformly on compacts to $\int p(u)\,p'(u-s)\,du>0$, which is $\tfrac12$ at $s=0$. The score $\ell'(0)$ is a sum of bounded independent terms with mean zero and variance $na_0/(a_0+2)\sim\lambda/2\to\infty$, so it is asymptotically normal.
Hence $\hat s=O_P(\lambda^{-1/2})$, $D_\sigma=K+o_P(1)\to\chi^2_1$ and $D_a\to\chi^2_1$.

## Case 2: the index stays away from zero

Use $\eta=a/\sigma$ and $\xi=1/\sigma\ge0$, so that $\xi=0$ is the exponential face. Rescale to $\eta_0=1$; then $\xi_0=1/a_0$ stays in a compact set $[0,\xi_{\max}]$.

*Consistency.* Every Lomax density satisfies $f(x)\le\{a/(a+1)\}^{a+1}/x\le1/(ex)$, and $E|\log X|$ is bounded over the truths. As the parameters leave compact sets of $(0,\infty)\times[0,\infty)$, $f\to0$ pointwise. So Wald's argument gives consistency, uniformly over the truths.

*Expansion.* The log density is smooth in $(\eta,\xi)$ up to $\xi=0$. Near $\xi=0$, say $\xi<1/20$, its derivatives of order up to three are bounded by powers of $x$ with uniformly bounded moments, since $a_0$ is large there. For $\xi$ away from $0$ they are bounded by powers of $\log(1+x)$. The information is nonsingular: at the exponential the scores are $1-x$ and $x^2/2-x$, and for $\xi_0>0$ they are linearly independent combinations of $1$, $\log(1+\xi_0x)$ and $1/(1+\xi_0x)$. By continuity the smallest eigenvalue is bounded below on $[0,\xi_{\max}]$.

*Nulls.* For $\sigma$ the null is $\xi=\xi_0$, parallel to the face. For $a$ it is $\xi=\xi_0\eta$, whose normal tends to that of the face when $\xi_0\to0$. So projecting onto the null stays in the model, and by [Theorem 1](criterion.md#case-1-no-correction) $D$ is asymptotically at most $\chi^2_1$. Away from the face it is $\chi^2_1$.

## Neither cutoff can be lowered

For the index, take any fixed $a_0$. For the scale, fix $n\ge2$ and let $a_0\to0$, so that $a_0z_i$ tend to unit exponentials $E_i$. Put $s=\tau/a_0$. For $0<\tau<\min E_i$, $G\to0$ and $L\to-n\log(1-n\tau/\sum E_i)$. For $\min E_i<\tau\le\max E_i$, $G$ grows like $1/a_0$ and the logarithm only like $\log(1/a_0)$, so $L\to-\infty$. Beyond $z_{\max}$ it rises by at most $n\log2$, as in Step 1. For $\tau<0$ the limit is negative. Just above $\min E_i$ the logarithm is continuous and $G\ge0$, so the supremum converges. Hence
$$D_\sigma\to2n\log\Bigl(1+\frac EG\Bigr),\qquad P(D_\sigma>c)\to e^{-c(n-1)/(2n)},$$
with $E,G$ as in the [gamma corner](gamma.md#finite-samples). It is the same law, and at every $n\ge2$ the cutoff must be at least $5.99\,n/(n-1)$. $\square$

## Simulation

Rejection rates in percent, full two-parameter fits with a global search, 4000 samples per entry. The standard error is about $.35$ at 5 percent.

| True index | $n=20$: scale 3.84, 5.99; index 3.84 | $n=100$ | $n=300$ |
|---|---|---|---|
| $.001/n$ | 15.8, 5.9; 7.1 | 14.6, 5.0; 5.6 | 15.0, 5.0; 4.7 |
| $.1/n$ | 12.9, 4.6; 6.1 | 12.0, 4.4; 5.2 | 11.4, 4.0; 5.8 |
| $.5/n$ | 8.0, 2.9; 4.7 | 8.0, 2.8; 5.1 | 8.0, 2.5; 5.6 |
| $2/n$ | 5.2, 1.6; 5.3 | 5.4, 1.3; 5.0 | 5.1, 1.8; 5.6 |
| $10/n$ | 6.3, 1.9; 6.7 | 4.7, 1.4; 4.8 | 5.4, 1.7; 5.2 |
| 1 | 7.3, 2.3; 6.9 | 5.1, 1.6; 5.4 | 4.9, 1.5; 4.9 |
| 5 | 1.3, .4; 1.1 | 5.1, 1.0; 5.1 | 5.6, 1.7; 5.6 |
| 50 | 1.0, .3; 1.0 | 1.7, .5; 1.7 | 1.8, .5; 1.8 |
| corner formula | 16.1, 5.8 | 14.9, 5.2 | 14.7, 5.1 |

Near the exponential the sets are conservative. There the limit law is a half-half mixture of $0$ and $\chi^2_1$, which gives 2.5 percent, and it is approached slowly.

## Every function

Added and reviewed 2027-01-02. By [Theorem 28](vanishing-index.md#every-function-of-the-parameters), with $s=\log\sigma$, and by Case 2, the conditions of [Theorem 27](interest.md#any-function-one-limit-per-family) hold for every sequence of truths. In Case 2 the limits are regular with at most one face. So the cutoff of any function follows from its level sets.

| Function | Cutoff | Where it binds |
|---|---:|---|
| index, and the mean | $3.84$ | every fixed $a$; for the mean every fixed $a>1$ |
| scale | $5.99$ | $na\to0$ |
| $p$-quantile, $p$ fixed | $c(\rho_p)$: $3.84$ for the median, $3.86$ at 99%, $3.95$ at 99.9% | the exponential face |
| $P(X>x_0)$ at a fixed $x_0$ | at least $6.06$, by quadrature | $na\to0$ |
| any function, or both parameters | $7.81$ | $na\to0$ |

- *Quantiles.* Put $t=-\log(1-p)$. Then $\log q_p=s+t/a+\log(1-e^{-t/a})$, so $s$ has slope about $t/a$ in $\log a$ as $a\to0$. Hence $\tau=\kappa=\infty$, the null is $\delta=0$ whatever the limit of $na$, and $D\to\chi^2_1$. At a fixed index the limit is regular and again $\chi^2_1$. At the exponential face $\log P(X>x)=-\eta x+\eta\xi x^2/2+\dots$ gives the gradient $(-t,t^2/2)$ in $(\eta,\xi)$, and the information is $\begin{pmatrix}1&-1\\-1&2\end{pmatrix}$. So
$$\rho_p=\frac{t/2-1}{\sqrt{1+(1-t/2)^2}},$$
which up to sign is the value for the [Gompertz](interest.md#quantiles). By [Theorem 2](criterion.md#case-2-one-smooth-face) the cutoff is $c(\rho_p)$, below $4.23$.
- *The mean* is $\sigma/(a-1)$ for $a>1$ and infinite otherwise. This edge is harmless. Let $a_0>1$, $\epsilon=a_0-1$, and use $h=\sqrt n(a-a_0)$ and $y=\sqrt n\,s$. The level set is $h=\epsilon\sqrt n(e^{y/\sqrt n}-1)=\epsilon y\,(1+o(1))$ on bounded sets, a line in the limit even when $\epsilon\to0$. So $D\to\chi^2_1$.
  As $a_0\to\infty$ the mean is $1/(\eta-\xi)$ with gradient proportional to $(-1,1)$, and $\rho=0$. So $D$ is at most $\chi^2_1$ by [Theorem 1](criterion.md#case-1-no-correction).
  If the true mean is infinite, the null is $\{a\le1\}$. In the limit it is the whole plane, or a half-plane that contains the truth, and $D$ is again at most $\chi^2_1$.
- *Tail probabilities.* $P(X>x_0)=(1+x_0/\sigma)^{-a}$. With $u=\log(x_0/\sigma_0)\to\infty$ the slope is $u$, so $\tau=\lim\sqrt n\,a_0u$ can be any number. As $na_0\to0$ the worst line has the cutoff $6.06$. In [simulations of the Poisson limits](check_lomax.py) with $na_0\to\lambda_*$ between $.01$ and $3$ the size of $6.06$ stays below 5 percent and falls with $\lambda_*$. That $6.06$ is enough is not proved. At most $7.81$ is needed.
- *Everything.* If $na_0\to\infty$, in particular for every index bounded below, both parameters together need at most $\chi^2_2$. For bounded $na_0$ they need more: in the limit $5.99$ has size .11 for $na_0=.01$, .07 for $.5$ and .055 for $3$.

[Full fits](check_lomax.py) with $n=200$, 95 percent points (12,000 samples in the first row, 3000 in the others; the standard error is about $.15$, less in the first row):

| True index | median | 99% quantile | both parameters | mean | $P(X>x_0)$, $\tau=1$ |
|---:|---:|---:|---:|---:|---:|
| $.01/n$ | 3.98 | 3.94 | 7.95 |  | 5.89 |
| $1/n$ | 3.91 | 3.90 | 6.26 |  | 4.38 |
| 1 | 3.84 | 3.88 | 6.28 | 2.85 | |
| 1.02 | 3.92 | 3.88 | 5.81 | 3.93 | |
| 1.2 | 3.65 | 3.73 | 5.75 | 3.73 | |
| 2 | 3.85 | 3.82 | 6.08 | 3.97 | |
| 10 | 3.47 | 3.56 | 5.39 | 3.63 | |
| 40 | 3.49 | 3.11 | 4.87 | 3.69 | |

The values $3.86$ and $3.95$ for quantiles come from quadrature of the limit. The fits do not confirm them: for a large index convergence is slow, and the finite-sample values lie below the limit.

## What is left

- Between the corner and the regular case the limit of $D_\sigma$ is the statistic for the location of a Poisson process with intensity $\lambda p(u)$. It differs from the gamma limit $D_\lambda$, so the gamma table for the adaptive cutoff does not apply. The exact conditional cutoff in [chapter 10](location.md) is the natural replacement. It is exact for a known index; its validity with the estimated index is not proved.
- The argument used an index that is known in the limit, a log-concave scale and control of the far tails. The first two hold in many families. The third was done by hand here; [Theorem 9](vanishing-index.md) replaces it with a condition on the family.
