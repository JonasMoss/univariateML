# When does fixed zero inflation give two global MLEs?

For [#80](https://github.com/JonasMoss/univariateML/issues/80). Hold the inflation probability $\pi$ and, for binomial and negative binomial, the size. Fit the remaining parent parameter. This extends the [Poisson calculation](2026-11-27-trunc-expfam-math-report.md#pois-free-zeroinflated) to all three families, including a binomial endpoint.

## Classification

In a mixed sample let $n$ be its size, $k$ its number of positive counts, $z=n-k$, $S$ its sum, $a=S/n$, $b=S/k$ and $D=b-a$. Assume compatible counts and positive parent size. Write $t$ for the parent mean.

| Parent | $t$ | $d$ | $P_0(t)$ |
| --- | --- | --- | --- |
| Binomial size $N$ | $Np$ | $-1/N$ | $(1-t/N)^N$ |
| Poisson | $\lambda$ | $0$ | $e^{-t}$ |
| Negative binomial size $r$ | $r(1-p)/p$ | $1/r$ | $(1+t/r)^{-r}$ |

Here $p$ is the public probability. In the negative binomial Lean likelihood the coordinate is $1-p$. Put
$$
 C=(\sqrt{1+da}+\sqrt{1+db})^2 .
$$

* If $D\le C$, every $0\le\pi<1$ has a unique global fit.
* If $D>C$, exactly one $\pi_*\in(0,1)$ gives **two** global fits. Every other $0\le\pi<1$ gives one. At the crossing the smaller mean wins on the lower side and the larger on the upper side. The equations below determine the switch and all winners by monotone scalar solves.

The existence and location of a switch depend on the counts only through $a,b$. In particular the Poisson cutoff is 4. For the same pair of sample means, the binomial cutoff is smaller and the negative binomial cutoff larger. With $r\le1$ a negative binomial tie is impossible since $C>b/r\ge b>D$.

The two fits reflect two explanations for the zeros. A smaller parent mean lets the parent itself produce more of them. A larger one fits the positives more closely and relies more heavily on inflation. The score below quantifies when both explanations can win.

## Score in the mean coordinate

At $\pi=0$ the ordinary MLE is $a$. For $0<\pi<1$ put $c=\pi/(1-\pi)$. Drop the factor $(1-\pi)^n$ and all parent carrier constants. The log likelihood becomes
$$
 F(t,c)=\sum_{x_i>0}\log f_t(x_i)+z\log(c+P_0(t)).
$$
In the interior the parent log mass has derivative $(x-t)/[t(1+dt)]$ and $P_0'=-P_0/(1+dt)$. Thus
$$
 t(1+dt)(c+P_0)F_t=k(b-t)c-n(t-a)P_0 .
$$
The score is positive up to $a$ and negative from $b$ onwards wherever interior. At zero a positive count is impossible. At a finite upper endpoint $N>b$ some positive count below $N$ has zero probability. On $(a,b)$ the sign is that of $\log c-H(t)$ where
$$
 H(t)=\log(n/k)+\log(t-a)-\log(b-t)+\log P_0(t),
 \qquad
 (1+dt)H'(t)=\frac{1+da}{t-a}+\frac{1+db}{b-t}-1 .
$$

## Two interior branches

Suppose $B=1+db>0$. Then $H$ runs from $-\infty$ to $+\infty$. With $A=1+da$, the sum $A/(t-a)+B/(b-t)$ is strictly convex with minimum $C/D$ at the split $(t-a):(b-t)=\sqrt A:\sqrt B$. Thus for $D\le C$, $H$ is strictly increasing even at equality, where the derivative vanishes at only one point. Its single crossing gives the unique maximum.

For $D>C$, the two roots of $H'=0$ separate three intervals with signs $+,-,+$. Write $L<U$ for the local minimum and maximum values of $H$. For $\log c$ outside $[L,U]$ there is just one stationary point. For $\log c$ inside $(L,U)$ the two outer roots $t_-<t_+$ are strict maxima, the middle one a minimum. At $\log c=L$ the upper pair coalesces at a tangency strictly below the lower peak, since the score is negative between them. At $U$ the lower pair coalesces strictly below the upper peak by the reverse sign. The two peak branches extend continuously to the turning levels by monotone inversion. On the open interval
$$
 \frac{d}{dc}[F(t_+,c)-F(t_-,c)]
 =z\left[\frac1{c+P_0(t_+)}-\frac1{c+P_0(t_-)}\right]>0 .
$$
The score terms vanish and the branches are differentiable there. Hence the height difference has exactly one zero, determining $c_*$ and $\pi_*=c_* /(1+c_*)$.

## Binomial endpoint

If $B=0$, all positive counts are $N=b$. For $N=1$ the Bernoulli success mass is $(1-\pi)p$, so $p=\min(1,k/[n(1-\pi)])$ uniquely and $D=C$. For $N>1$, $C=D/N<D$ and
$$
 e^{H(t)}=(n/k)(t-a)(N-t)^{N-1}/N^N .
$$
This increases from zero to a strict maximum at $t=a+D/N$ and decreases to zero. Below its maximum level the smaller root of $e^H=c$ is a local maximum, the larger a minimum, and $t=N$ is the competing endpoint maximum. At or above the maximum level the likelihood increases strictly to $N$, even at the isolated tangency. As $c\downarrow0$ the smaller root tends to $a$ with positive likelihood, whereas the endpoint likelihood tends to zero because $z>0$. The same height derivative with $t_+=N$ and $P_0(N)=0$ is strictly positive. This proves the unique switch including this endpoint.

## Other samples and holds

For positive counts without zeros and $\pi<1$, the inflation factor is constant in the mean and the ordinary sample mean wins uniquely. Positives are incompatible with $\pi=1$ or parent size zero. With all observations zero, $\pi=1$ or size zero makes the likelihood flat over the admissible parent parameter. Otherwise maximizing $P_0$ gives the binomial $p=0$ or negative binomial $p=1$. The Poisson domain excludes zero rate and only the limit $\lambda\downarrow0$ wins.

## A golden ratio example

For counts $(0,2)$ at $N=2$ take $\pi=(13-5\sqrt 5)/22$. Removing the positive factor $(1-\pi)^2$ leaves $G(p)=p^2[c+(1-p)^2]$. Direct expansion gives
$$
 G(1)-G(p)=(1-p)(p+\sqrt5-2)(p-(\sqrt5-1)/2)^2 .
$$
The middle factor is strictly positive on $[0,1]$. The exact winning set is $\{(\sqrt5-1)/2,1\}$.

[Lean proof of the example](../../lean/UnivariateML/Family/ZeroInflatedGolden.lean) using the full likelihood, including its factor $(1-\pi)^2$. The general classification above is a written proof.
