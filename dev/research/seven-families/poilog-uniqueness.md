# Uniqueness of the Poisson-lognormal fit

[Issue 176](https://github.com/JonasMoss/univariateML/issues/176) · [check](poilog_uniqueness_check.py) ·
[dossier](../../../univariateML-cpp/include/cppunivariate/distributions/poilog/README.md)

| Regime | Verdict | Evidence |
|---|---|---|
| `meanlog` held | **Settled by a tie.** Ten zeros and one 2 have two global fits at some held value in $(-0.11,-0.09)$. A finite procedure finds every maximizer | proof with rigorous interval arithmetic |
| all free | **Open.** A finite procedure finds every maximizer. No two fits can merge at the Poisson face, and some samples provably have a unique Poisson fit | proof for the partial results, numerics for the conjecture |

Attainment, held `sdlog` and samples on adjacent counts were settled before and are used here. Every sample below has
at least one positive count.

## Notation

Write $\lambda=e^\mu$, $h=\sigma^2/2$ and $f_k(t)=e^{kt-e^t}/k!$. Then
$$
p_k(\mu,h)=\mathrm{E} f_k(\mu+\sqrt{2h}\,N),\qquad N\sim N(0,1),\qquad \partial_h p_k=\partial_\mu^2p_k .
$$
All derivatives of $f_k$ are bounded, so $p_k$ is smooth on $\mathbb R\times[0,\infty)$, with one-sided derivatives at
$h=0$. The log likelihood is $\ell=\sum_i\log p_{x_i}$. Primes are derivatives in $\mu$. Put $A=(\log p_k)'$ and
$D=-A'$. Known log concavity gives $D>0$. The scores of one observation are $A$ in $\mu$ and $A^2-D$ in $h$.

A positive count $k$ has $p_k\le 1/(k\sigma\sqrt{2\pi})$, and all $p_j\le1$. This gives an explicit $H$ with every
maximizer in $h\le H$.

## Held meanlog: two global fits

**Theorem 1.** Let the sample be ten zeros and one 2. For some $\mu\in(-0.11,-0.09)$ the likelihood in
$\sigma\ge0$ has at least two global maximizers, one at $\sigma=0$ and one with $\sigma>1$.

*Proof.* The check establishes three facts in ball arithmetic.

1. $\ell(\mu,h)<\ell(\mu,0)$ for every $\mu\in[-0.11,-0.09]$ and $0<h\le1/2$.
2. $\ell(-0.11,h)<\ell(-0.11,0)$ for every $h\ge1/2$.
3. $\ell(-0.09,9/2)>\ell(-0.09,0)$, by more than $0.056$.

Let $V(\mu)=\max_{h\ge1/2}\ell(\mu,h)-\ell(\mu,0)$. The bound on $p_2$ makes the maximum attained and confines it to a
fixed compact range of $h$ for $\mu$ in the interval, so $V$ is continuous. Facts 2 and 3 give $V(-0.11)<0<V(-0.09)$. Take a zero $\mu_0$
of $V$. By fact 1 no $h$ in $(0,1/2]$ reaches $\ell(\mu_0,0)$. So $h=0$ and some $h>1/2$ both attain the
global maximum. The laws differ, since the variance of the first equals its mean and that of the second does not. $\square$

**How the three facts are enclosed.** Masses at points are integrals of entire functions over $|z|\le9$, computed by
`acb.integral`, plus the tail bound $e^{-81/2}$. Boxes use
$$
|\partial_\mu p_k|\le\sup|f_k'|,\qquad
|\partial_hp_k|\le\min\Bigl(\sup|f_k''|,\ \mathrm{TV}(f_k)\,\frac{e^{-1/2}}{2h\sqrt{2\pi}}\Bigr).
$$
The second bound in the minimum comes from $\partial_hp_k=-\int f_k'(\mu+x)G_h'(x)\,dx$, with $G_h$ the normal density of
variance $2h$. For $0<h\le1/64$ use $\log(1+x)\le x$:
$$
\ell(\mu,h)-\ell(\mu,0)\le h\sum_i\{(x_i-\lambda)^2-\lambda\}+\frac{h^2}{2}\sum_i\frac{\sup|f_{x_i}''''|}{p_{x_i}(\mu,0)}<0 .
$$
In fact 2 the range $\sigma\ge12$ follows from $p_0\le\max(e^{-\lambda},1/2)=1/2$, proved in the dossier, and the
bound on $p_2$.

Numerically the tie is near $\mu=-0.1006$, with second scale near $\sigma=2.99$ and common log likelihood near
$-10.842$. The likelihood between the two fits drops by about $0.09$. These decimals are not part of the proof.

## Every maximizer can be found

**Theorem 2.** With `meanlog` held, or with everything free, there are finitely many maximizers, and a
finite procedure with exact real comparisons lists them.

*Everything free.* For each $h\ge0$ the location fit $\hat\mu(h)$ is unique and $\ell_{\mu\mu}<0$ there. By the implicit
function theorem $G(h)=\ell(\hat\mu(h),h)$ is smooth on $[0,\infty)$ and analytic on $(0,\infty)$. Its maximizers
are the fits. Theorem 3 gives $G'(0)=n(v-\bar x)$, where $v$ is the variance with divisor $n$, and $G''(0)=-2n\bar x^2$
when $G'(0)=0$. So one of the first two derivatives at zero is nonzero. A computable bound on the next derivative
gives an explicit $\varepsilon$ such that $G'$ has no zero in $(0,\varepsilon]$.

*Meanlog held.* Let $g(h)=\ell(\mu,h)$ and $u_i=x_i-\lambda$. Then
$$
g'(0)=\sum_i(u_i^2-\lambda),\qquad g''(0)=\sum_i(-4\lambda u_i^2-4\lambda u_i+2\lambda^2-\lambda).
$$
Both can vanish. Lemma 1 below shows that some derivative at zero is nonzero. The search over orders therefore stops,
and Taylor's formula with the bounds on the derivatives of $f_k$ again gives an explicit $\varepsilon$.

*The compact part.* On $[\varepsilon,H]$ the function is analytic and not constant, since it tends to $-\infty$. Cover
the interval by finitely many discs in a complex neighbourhood on which the function is analytic, with no zero of the derivative on the
circles. In each disc contour integrals of $z^mg''/g'$ give the number of zeros of $g'$ and their power sums, hence the monic
polynomial with exactly those zeros. Sturm's method isolates its real roots. Compare the finitely many values,
including the value at $h=0$. The same argument applies to $G$. $\square$

**Lemma 1.** With $\mu$ held, the derivatives of $\ell$ in $h$ at zero cannot all vanish.

*Proof.* Let $F(h)=\prod_ip_{x_i}(\mu,h)$, and suppose all its derivatives at zero vanish, which is equivalent.
Constants $C,a,B,\delta>0$ below depend on the sample and $\mu$ only and may change.

*A uniform expansion.* Since $f_k$ is bounded on the real line, $p_k(\mu,h)=\int f_k(\mu+x)G_h(x)\,dx$ extends analytically to $\mathrm{Re}\,h>0$, where
$G_h(x)=e^{-x^2/4h}/\sqrt{4\pi h}$. Let $s=\pm1$ be the sign of $\arg h$. Move the contour to
$x=r+\tfrac{is}2\max(-1,\min(1,r))$ for real $r$. This is allowed since $|\mathrm{Im}\,x|\le1/2$, where $f_k(\mu+x)$ stays bounded, and the
Gaussian factor decays. On the contour, with $\varphi=|\arg h|\le\pi/2$,
$$
\mathrm{Re}\frac{x^2}{h}=\frac{r^2}{|h|}\Bigl(\tfrac34\cos\varphi+\sin\varphi\Bigr)\ge\frac{3r^2}{4|h|}\quad(|r|\le1),
$$
$$
\mathrm{Re}\frac{x^2}{h}=\frac{(r^2-\frac14)\cos\varphi+|r|\sin\varphi}{|h|}\ge\frac{3|r|}{4|h|}\quad(|r|\ge1).
$$
The function $f_k(\mu+x)$ is entire, so Cauchy's bound on $|x|\le3$ gives Taylor coefficients at most $C3^{-j}$. On the
part $|r|\le1$, where $|x|<3/2$, the remainder after degree $2N-1$ is at most $C|x|^{2N}$. On $|r|\ge1$ it is also at
most $C|x|^{2N}$, since $f_k$ is bounded there and $|x|\ge1$. Integrating these bounds, and the polynomial exactly,
$$
p_k(\mu,h)=T_N(h)+O\bigl(C(BN|h|)^N\bigr),\qquad T_N(h)=\sum_{j<N}t_jh^j,\quad |t_j|\le CB^jj!,
$$
uniformly for $\mathrm{Re}\,h>0$ and $BN|h|\le1$, after enlarging $B$. The outer part contributes at most $C B^{2N}(2N)!\,|h|^{2N}$, which is smaller.
Take $N=\lfloor1/(eB|h|)\rfloor$. The error is at most $Ce^{-a/|h|}$.

*Products.* Multiply the $n$ expansions. The coefficients of $h^i$ with $1\le i<N$ are those of $F$ at zero, so they vanish. A product
of terms of total degree $i\ge N$ is at most $C\prod_j(BN|h|)^{i_j}\le Ce^{-i}$, and there are at most $(i+1)^n$
of them. Hence $|F(h)-F(0)|\le Ce^{-a/|h|}$ for $\mathrm{Re}\,h>0$ and $|h|<\delta$.

*Conclusion.* Put $w=1/h$ and $\omega(w)=F(1/w)-F(0)$. On the half-plane $\mathrm{Re}\,w>1/\delta$, $\omega$ is
bounded and analytic with $|\omega(w)|\le Ce^{-a|w|}$, also on vertical lines inside it. A nonzero bounded analytic function on
a half-plane has $\int\log|\omega|/(1+y^2)\,dy>-\infty$ on such a line, and here the integral is $-\infty$. So
$\omega=0$ and $F$ is constant on $(0,\delta)$, hence on $(0,\infty)$ by analyticity. This contradicts
$F(h)\to0$ as $h\to\infty$. $\square$

## Everything free: what is proved

**Theorem 3 (the Poisson face).** With everything free, $G'(0)=n(v-\bar x)$. If $v=\bar x$ then
$G''(0)=-2n\bar x^2<0$. So the Poisson fit is a strict local maximum if and only if $v\le\bar x$.

*Proof.* At $h=0$ put $u=k-\lambda$. Differentiating $\partial_hp=p''$ and the Poisson mass gives for one
observation
$$
S_h=u^2-\lambda,\quad S_{hh}=-4\lambda u^2-4\lambda u+2\lambda^2-\lambda,\quad S_{h\mu}=-2\lambda u-\lambda,\quad S_{\mu\mu}=-\lambda .
$$
At $\lambda=\bar x$ the mean of $u$ is zero. If also $v=\lambda$ then
$G''(0)/n=(-4\lambda^2+2\lambda^2-\lambda)+\lambda^2/\lambda=-2\lambda^2$. For the last claim, if $G'(0)<0$ or
$G'(0)=0>G''(0)$ then $G(h)<G(0)$ for small $h>0$, and $\ell(\mu,h)\le G(h)$. If $G'(0)>0$ the claim fails. $\square$

So a second fit never branches off beside a Poisson local maximum. With `meanlog` held it can, because then
$g''(0)=-n\lambda(2\lambda+1+4(\bar x-\lambda))$ at $g'(0)=0$ is positive when $\bar x<(2\lambda-1)/4$.

**Theorem 4 (no close pairs near the face).** For each $K$ and $m_0>0$ there is $h_0>0$ such that for every sample, of any
size, with counts at most $K$ and mean at least $m_0$, $G$ has at most one stationary point in $[0,h_0]$. It is a strict local
maximum. In particular at most one global fit has $\sigma^2\le2h_0$.

*Proof.* Divide by $n$ and allow all weights $w$ on $\{0,\ldots,K\}$ with mean at least $m_0$, a compact set. The
derivatives $G_w'$ and $G_w''$ are jointly continuous in $(w,h)$ for $h\in[0,1]$. If $G_w'(h)=0$ did not force $G_w''(h)<0$ for all
small $h$, there would be $w_j\to w$ and $h_j\to0$ with $G_{w_j}'(h_j)=0\le G_{w_j}''(h_j)$. Then $G_w'(0)=0\le G_w''(0)$,
against $G_w''(0)\le-2m_0^2$. Two stationary points in $[0,h_0]$ that are both strict local maxima would have a
stationary minimum between them. A tie of two global fits in $[0,h_0]$ likewise forces a minimum between them. $\square$

Compactness gives no value for $h_0$.

**Theorem 5 (a sufficient condition).** Let $m=\bar x$ and
$$
\Phi(u)=\frac1n\sum_ie^{m-u}(u/m)^{x_i}.
$$
If $\Phi(u)\le1$ for all $u>0$, the Poisson law with mean $m$ is the unique fit with everything free.

*Proof.* Let $U=e^{\mu+\sigma N}$. By the inequality between geometric and arithmetic means the likelihood ratio to the Poisson
fit is at most $(\mathrm{E}\,\Phi(U))^n\le1$. For $\sigma>0$ the last inequality is strict, since $\Phi$ is analytic and
tends to zero. For $\sigma=0$ the Poisson fit is unique. $\square$

Beyond adjacent counts, take one zero, one 2 and $N\ge1$ ones. Then $m=1$ and $\Phi'(u)$ has the sign of
$(1-u)(u+N-1)$. So $\Phi\le\Phi(1)=1$ and the fit is unique.

## Everything free: what stays open

Two distinct fits have not been excluded, and no integer tie is known. The following inequality would settle uniqueness.

**Theorem 6 (reduction).** Suppose that for all $\mu$, all $h>0$, all real $c$ and all finitely supported weights $w\ge0$ on the counts that are not all zero,
$$
\sum_kw_kA_k=0,\ \sum_kw_k(A_k^2-D_k)=0\ \Longrightarrow\ \sum_kw_k\,\frac{(e^{c\mu}p_k^2D_k)''}{e^{c\mu}p_k^2}>0. \tag{1}
$$
Then every sample with a positive count has exactly one fit with everything free.

*Proof.* Put $p_h=p''$ in the second derivatives of $\log p_k$. An identity check gives
$$
S_{hh}+2cS_{h\mu}+c^2S_{\mu\mu}=-\frac{(e^{c\mu}p_k^2D_k)''}{e^{c\mu}p_k^2}=-\{D(2A+c)^2+2D'(2A+c)+D''-2D^2\}.
$$
At a stationary point of $G$, $G''$ is the largest value over $c$ of $\ell_{hh}+2c\ell_{h\mu}+c^2\ell_{\mu\mu}$. So (1) makes
$G''<0$ at every stationary point with $h>0$, and Theorem 3 covers $h=0$. Between two maximizers $G$ would have an interior
minimum, a stationary point with $G''\ge0$. $\square$

At $h=0$ inequality (1) holds with a constant: after adding
$4\lambda(A^2-D)+4\lambda(1+c)A$ to the left side of the identity every count gives exactly $-2\lambda^2-\lambda(1+c)^2$.

**Numerics.** For fixed $(\lambda,\sigma,c)$ the smallest value of the sum in (1) is a linear program in $w$. The check
solves it for $\sigma$ from $0.3$ to $5$, $\lambda$ from $0.01$ to $1000$, 105 values of $c$, and counts on a grid
that thins out for large $k$. The smallest value, relative to the sizes of the terms, was $0.0056$. The margin tends to zero as $\lambda\to0$
with $c=-1$, so floating point says little there. This supports (1) and proves nothing.

**Why standard inequalities stop short.** Up to a factor, (1) compares the posterior variance of $q(t)=(t-\mu)^2/2+\beta(t-\mu)$, averaged over the
sample, with its prior variance $\sigma^4/2+\beta^2\sigma^2$. The posterior is more log concave than the prior. The
Brascamp-Lieb inequality alone gives only $\sigma^4+\beta^2\sigma^2$. Its refinement for centred gradients leaves an excess
$\frac{\sigma^2}2\sum_kw_k(\mathrm{E}_kt-\mu)^2$ with $\sum_k w_k=1$. Normal observations with unequal variances have the same structure
and can have several modes, so a proof must use that the posterior curvature $\sigma^{-2}+e^t$ grows with $t$.

## Check

```sh
OMP_NUM_THREADS=1 python3 dev/research/seven-families/poilog_uniqueness_check.py
```

It takes about 20 seconds and needs python-flint, sympy, numpy and scipy. `algebra` verifies the face derivatives and the
identity in Theorem 6 exactly. `tie` proves the three facts in Theorem 1. `numerics` is the floating-point linear program.
Theorems 2 to 6 and Lemma 1 are written proofs, not in Lean.
