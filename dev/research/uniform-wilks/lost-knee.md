# Scale and knee width lost together

Part of [Uniform Wilks sets](README.md). [Simulation](check_knee.py). Written 2027-01-01. Theorem 10 reviewed once by an independent AI agent, corrections included.

**Status.** [Theorem 10](#a-finite-cutoff) proves that a finite cutoff exists. The numbers are from simulation of a heuristic limit that agrees with full fits for one family.

[Theorem 9](vanishing-index.md) needs a knee of known shape. In the transformed gamma, the Burr and the full ex-Gaussian a third parameter sets its width. When the index $a_0$ tends to zero, only the observations near the knee inform about the scale or the width, and there are $O_P(1)$ of them when $na_0\times\text{width}$ is bounded.

**Answer.** $5.99$ is no longer enough for the scale. The largest 95 percent quantiles we found, over a coarse grid of truths, are

| Family | Scale or location | Width |
|---|---:|---:|
| transformed gamma | 6.7 to 6.9 | 6.8 to 6.9 |
| Burr, first shape vanishing | 6.5 to 6.6 | 7.0 to 7.1 |
| ex-Gaussian | 6.5 to 6.6 | 6.9 to 7.0 |

The excess is modest: $5.99$ has size at most about $7.6$ percent for the scale and $8.7$ percent for the width. With $3.84$ the size reaches $22$ and $24$ percent. The constants depend on the family, so there is no universal number as in Theorem 9.

## The limit model

Write $Z=s+Y$ with $\log f=\log c_a-ay-r(cy)$, where $1/c$ is the width and $\log c_a=\log a+\kappa a/c+\dots$ Let $n\to\infty$ and $a_0\to0$ with $na_0/c_0\to\mu$. The index is still learned from all $n$ observations. In units of the true width the rest is a Poisson process with intensity $\mu e^{-r(u)}$ on the line, and
$$\ell(s,c)=\mu\Bigl(s+\frac\kappa c\Bigr)-\sum_ir\{c(u_i-s)\}.$$

| Family | $r(y)$ | $\kappa$ |
|---|---|---:|
| transformed gamma, $Z=-\log X$ | $e^{-y}$ | Euler's $\gamma$ |
| Burr, $Z=\log X$ | $\log(1+e^{-y})$ | 0 |
| ex-Gaussian, $Z=X$ | $-\log\Phi(y)$ | 0 |

The law depends on $\mu$ only. For the transformed gamma $\mu=nk_0$, with $k_0$ the first shape. The fit may choose $c=\infty$, a sharp wall at the smallest point, which is a shifted exponential for $Z$.

For the transformed gamma $s$ maximizes out: $\sup_s\ell=\mu\{\kappa-1-\log(cS/\mu)\}/c$ with $S=\sum e^{-cu_i}$.

## Simulation

Size in percent of $3.84$ and $5.99$, and the 95 percent quantile of $D$. 6000 samples per cell, 1600 for $\mu\ge24$. The standard error is about $.3$ for a size of 5 percent and $.1$ for a quantile.

| Family | $\mu$ | Scale: 3.84 | 5.99 | quantile | Width: 3.84 | 5.99 | quantile |
|---|---:|---:|---:|---:|---:|---:|---:|
| transformed gamma | .1 | 10.7 | 2.9 | 4.99 | .2 | .0 | .67 |
| | 1 | 17.9 | 4.9 | 5.93 | .4 | .0 | 3.07 |
| | 2 | 21.6 | 6.7 | 6.43 | 13.1 | .3 | 4.52 |
| | 4 | 20.2 | 7.4 | 6.74 | 21.9 | 5.2 | 6.05 |
| | 6 | 17.1 | 6.8 | 6.70 | 19.9 | 6.9 | 6.50 |
| | 8 | 14.8 | 6.1 | 6.41 | 17.4 | 7.4 | 6.86 |
| | 12 | 9.8 | 3.9 | 5.30 | 11.8 | 5.4 | 6.17 |
| | 48 | 5.2 | 1.5 | 3.90 | 5.0 | 1.3 | 3.83 |
| Burr | .1 | 16.0 | 5.4 | 6.12 | .2 | .1 | .78 |
| | 2 | 19.9 | 6.9 | 6.56 | 24.4 | 3.0 | 5.61 |
| | 4 | 14.5 | 5.2 | 6.11 | 19.7 | 8.3 | 7.09 |
| | 8 | 8.8 | 3.5 | 5.04 | 9.3 | 4.0 | 5.32 |
| | 48 | 5.2 | 1.4 | 3.87 | 4.2 | 1.3 | 3.57 |
| ex-Gaussian | .1 | 14.8 | 5.6 | 6.16 | .2 | .0 | .46 |
| | 2 | 20.3 | 6.7 | 6.55 | 11.9 | .4 | 4.31 |
| | 4 | 17.9 | 6.0 | 6.35 | 24.0 | 4.9 | 5.97 |
| | 8 | 13.5 | 5.3 | 6.10 | 18.1 | 8.0 | 7.01 |
| | 48 | 5.2 | 1.6 | 3.87 | 5.1 | 1.4 | 3.87 |

**Full fits.** All three parameters of the transformed gamma, maximized globally over the power, 8000 samples per cell. This code shares only the peak interpolation with the limit simulation.

| $n$ | $nk_0$ | Scale: 3.84 | 5.99 | quantile | Width: 3.84 | 5.99 | quantile |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 50 | 1 | 19.4 | 5.6 | 6.16 | 1.3 | .3 | 3.17 |
| 50 | 4 | 20.1 | 7.5 | 6.76 | 21.6 | 4.3 | 5.82 |
| 300 | .1 | 10.7 | 2.8 | 5.07 | .4 | .1 | .68 |
| 300 | 1 | 18.2 | 4.6 | 5.86 | 1.0 | .2 | 3.12 |
| 300 | 4 | 19.8 | 7.6 | 6.86 | 21.4 | 5.0 | 5.97 |
| 300 | 8 | 14.7 | 5.9 | 6.37 | 17.4 | 7.5 | 6.91 |

## What it shows

- **The worst case moves.** With a known width it is the corner $\mu\to0$. Here it is at $\mu$ between 2 and 8, a handful of observations at the knee.
- **The corner need not give $\chi^2_2$.** For the transformed gamma the quantile there is about $4.9$, probably because the null fit can also change its width and $\kappa>0$ rewards that.
- **Large $\mu$ is regular.** The quantiles return to $3.84$.

## A finite cutoff

The limit model is heuristic, but a finite cutoff can be proved for the actual likelihood. Let
$$f(z)=a\,C(k)\,e^{-a(z-s)-(1+\tau k)\,r((z-s)/w)},\qquad k=aw,\quad a>0,\ s\in\mathbb R,\ w\ge0,$$
with a fixed $\tau\ge0$ and $C$ the normalizer, over the $k$ for which it exists (all $k$ in the three families below). At $w=0$ the knee is a wall: $f=ae^{-a(z-s)}$ on $z>s$. Conditions on $r$:

1. $r$ is $C^1$, convex and nonincreasing, $r\to0$ at $+\infty$, and $y^3|r'(y)|$ is bounded for $y\ge1$.
2. For some $\delta_0<\frac12$ let $M(y)$ and $\bar h(y)$ be the suprema of $(1+|x|)|r'(x)|+r(x)$ and $e^{-r(x)}$ over $|x-y|\le2\delta_0(1+|y|)$. Then $\int_{-\infty}^0(1+|y|+M^4)\,\bar h^\varepsilon\,dy<\infty$ for every $\varepsilon>0$.
3. No sequence of members with $k$ bounded away from $0$, after any changes of location and scale, converges to a density $\alpha e^{-\alpha(x-m)}$ on $x>m$.

| Family | $r(y)$ | $\tau$ | $C(k)$ | Limits as $k\to\infty$ |
|---|---|---:|---|---|
| transformed gamma, $Z=-\log X$ | $e^{-y}$ | 0 | $1/\Gamma(1+k)$ | normal |
| Burr, $Z=\log X$ | $\log(1+e^{-y})$ | 1 | $1$ | log of a Weibull |
| ex-Gaussian, $s=\text{mean of the normal}+aw^2$ | $-\log\Phi(y)$ | 0 | $e^{-k^2/2}$ | normal |

**Theorem 10.** Let $D$ be the full likelihood ratio statistic for all three parameters. For every $\lambda<1$ there is $C_\lambda$, depending only on $r$, $\tau$ and $\lambda$, with
$$\limsup P(D>c)\le C_\lambda e^{-\lambda c/2}\qquad\text{for all }c,$$
as $n\to\infty$ and $k_0\to0$ at any relative rates. Every $D_\varphi$, for any function $\varphi$ of the parameters, is at most $D$. So each has a finite cutoff that is valid along all such sequences.

The theorem gives no usable number: $C_\lambda$ comes from compactness. The tail rate $e^{-c/2}$, up to $\lambda$, is that of every $\chi^2$.

**Joint sets.** With $s$ and $w$ held together and the index free, the limit model gives quantiles up to about 8.6, at $\mu$ between 4 and 8. That number then serves every function of $(s,w)$ at once, subject to the limit model.

## Proof

[check_knee.py](check_knee.py) evaluates the ratio in (1) on a grid of directions with $\delta$ from $10^{-2}$ to $10^4$: it is at least $.039$ in all three families.

A truth with $w_0=0$ is covered as a limit: for fixed $n$ the model tends to the wall in total variation and the log-likelihood at the truth converges, so $P_0(D>c)\le\liminf P_{k_0}(D>c')$ as $k_0\to0$ for $c'<c$. Let therefore $w_0>0$.

By a change of scale and location the truth is $s_0=0$, $w_0=1$, $a_0=k_0$. Put $\mu=na_0$, $q=a/a_0-1$, $\delta=|s|+|w-1|$. Let $\ell$ be the log-likelihood minus its value at the truth, $H_\theta(z)=e^{-r((z-s)/w)}$ and $H_0=e^{-r}$. Constants $c,C>0$ depend only on $r,\tau,\lambda$ and change from line to line. By condition 1, $r$ grows at least linearly to the left, since $f$ is integrable for small $k$ by condition 2 and $r$ is not constant. To the right $r\le C/y^2$. So
$$\frac1{C(k)}=1+k\Bigl\{\int_0^\infty e^{-ky}(e^{-(1+\tau k)r}-1)dy+\int_{-\infty}^0e^{-ky-(1+\tau k)r}dy\Bigr\}$$
gives $C(k)=1+O(k)$, with bounded $C'$ near $0$. All densities are log-concave.

**Step 1. Far fits lose.** Fix $\eta>0$. Fits with $|q|+a_0\delta>\eta$ have $\ell<0$, with probability tending to one.

Measure in units of $1/a_0$; the truth tends to a unit exponential. By the inequality $f\le he^{1-h|x-m|}$ of [Theorem 9](vanishing-index.md#proof), Step 1, a fit with $\ell\ge0$ has height $h$ and mode $m$ in a fixed compact set. The log-concave densities with such $h,m$ lie under one envelope $Ce^{-c|x|}$ and are unimodal. They are therefore covered by finitely many brackets $f\le U$ with $\int U\le1+\varepsilon$.
If a bracket contains a density at squared Hellinger distance at least $\varepsilon_0$ from the truth, then $\int\sqrt{Uf_0}\le1-\varepsilon_0/2+\sqrt\varepsilon<1$ for small $\varepsilon$. By Markov applied to $\prod\sqrt{U/f_0}$, all its members have $\ell<0$, except with exponentially small probability.

It remains that $|q|+a_0\delta>\eta$ forces a distance bounded below. If not, a sequence of such members converges to the unit exponential. Then $k\to0$ by condition 3. The height lies between $ca$ and $Ca$ (in the same units), so $a$ stays bounded away from $0$ and $\infty$ and $w=k/a\to0$. The limit is an exponential with rate $\lim a$ shifted by $\lim s$, so $q\to0$ and $a_0\delta\to0$, a contradiction.

From here on $|q|+a_0\delta\le\eta$, with $\eta$ and $k_0$ small, also relative to $\lambda$. In particular $k\le C(\eta+k_0)$.

**Step 2. Geometry of the knee.** There are $A$ and $c$ with
$$\int_{|z|\le A(1+\delta)}\bigl(\sqrt{H_\theta}-\sqrt{H_0}\bigr)^2dz\ge c\min(\delta,\delta^2)\quad\text{for all }s\in\mathbb R,\ w\ge0.\tag{1}$$

- *$\delta\to0$.* Divided by $\delta$, the integrand's root tends pointwise to $-(\sigma+\omega z)(\sqrt{H_0})'(z)$, where $(\sigma,\omega)$ is the limit of $(s,w-1)/\delta$. This is not identically zero, because $\sqrt{H_0}$ is continuous and not constant. Use Fatou.
- *$\delta\to\infty$.* With $z=\delta x$ the functions tend to $\sqrt{H_0}((x-\sigma)/\omega)$, with $\omega\ge0$, and to $1\{x>0\}$. These differ, since $(\sigma,\omega)\ne0$. So the integral is at least $c\delta$.
- *Between.* The integral is continuous on the compact set of remaining $\theta$, and positive for large $A$, because $\theta$ is identified.

**Step 3. Hellinger distance.** For small $\eta,k_0$,
$$\mathcal H^2=\int(\sqrt f-\sqrt{f_0})^2\ge c\{q^2+a_0\min(\delta,\delta^2)\}.\tag{2}$$

- *Index.* Put $x=a_0z\in[1,2]$. There $\log(f/f_0)=p-qx+e$ with $p$ constant in $x$. The error $e$ comes from $r$ at arguments of order at least $1/\{a_0(1+\delta)\}$. By condition 1, $|e|\le Ca_0\delta$ if $\delta\le1$ and $|e|\le C(a_0\delta)^2$ otherwise, plus $C(a_0+\eta)|q|$ from the change of $k$ when $\tau>0$. If $|p|\ge1$ then $\mathcal H^2\ge c$. Otherwise use $|e^{t/2}-1|\ge c|t|$ for bounded $t$ and $\int_1^2(p-qx)^2dx\ge q^2/12$:
$$\mathcal H^2\ge cq^2-C(a_0+\eta)\,a_0\min(\delta,\delta^2).$$
- *Knee.* On $|z|\le A(1+\delta)$, $\sqrt f=\sqrt{a_0}\,(1+\epsilon_\theta)\sqrt{H_\theta}$ up to the factor $H^{\tau k/2}$, and $|\epsilon_\theta-\epsilon_0|\le C(|q|+a_0\delta)$. The factor changes $\sqrt{H_\theta}-\sqrt{H_0}$ by at most the same order. For $\delta>\delta_0$ this holds because $H^{1/2}|\log H|$ is bounded and $k\le Ca_0(1+\delta)$. For $\delta\le\delta_0$ the change of $k$ gives $Ca_0(|q|+\delta)$. At fixed $k$, with $u=\sqrt{H_\theta}$ and $p=1+\tau k$, the gradient of $u^p-u$ in $(s,w)$ is at most $Ck(1+r)Me^{-r/2}\le Ca_0$. With (1),
$$\mathcal H^2\ge ca_0\min(\delta,\delta^2)-Ca_0(1+\delta)(q^2+a_0^2\delta^2),$$
and the last term is at most $C(a_0+\eta)\{q^2+a_0\min(\delta,\delta^2)\}$.

Adding the two gives (2). For $0<\lambda<1$ the inequality $\lambda u+(1-\lambda)v-u^\lambda v^{1-\lambda}\ge\min(\lambda,1-\lambda)(\sqrt u-\sqrt v)^2$ then gives
$$\int f^\lambda f_0^{1-\lambda}\le1-c\{q^2+a_0\min(\delta,\delta^2)\}.\tag{3}$$

Put $b=\sqrt n\,q$. The $n$-th power of (3) is at most $\exp[-c\{b^2+\mu\min(\delta,\delta^2)\}]$.

**Step 4. Near the truth, $\mu\ge\mu_1$ and $\delta\le\delta_0/2$.** Here $\mu_1=16/\delta_0^2$. Use coordinates $\xi=(b,v)$ with $v=\sqrt\mu(s,w-1)$. A unit cube that meets this region stays within $\delta\le\delta_0$, so widths stay above $\frac12$ and condition 2 applies. On such a cube $Q$ in $\mathbb R^3$, Sobolev's inequality with exponent $4>3$, applied to $e^{\lambda\ell/4}$, gives
$$E\sup_Qe^{\lambda\ell}\le C\int_QE\,e^{\lambda\ell}(1+|\nabla_\xi\ell|^4)\,d\xi.$$
Now $E\,e^{\lambda\ell}F=(\int f^\lambda f_0^{1-\lambda})^nE_pF$, where $E_p$ means $n$ independent draws from $p\propto f^\lambda f_0^{1-\lambda}$.

- *Score for $(s,w)$.* One observation contributes $\mu^{-1/2}\{\psi(z)+O(a_0)(1+a_0|z|)\}$ with $|\psi|\le CM$ at the knee. So the centred sum has fourth moment at most $C\mu^{-2}(na_0+n^2a_0^2)\le C$.
  The score has mean zero under $f$. Its mean under $p$ is then at most $\mu^{-1/2}n\int|\psi||p-f|\le C\mu^{-1/2}na_0(|q|+\delta)\le C(|b|+|v|)$.
- *Score for $b$.* One observation contributes $n^{-1/2}$ times a variable with bounded fourth moment, and the mean is at most $C\sqrt n(|q|+a_0\delta)\le C(|b|+|v|)$.

So $E\sup_Qe^{\lambda\ell}\le C(1+|\xi|)^4e^{-c|\xi|^2}$, and the sum over all cubes is at most $C$.

**Step 5. The other near fits.** These have $\delta>\delta_0/2$ or $\mu<\mu_1$. Cut the $(s,w)$ half-plane in squares $B$ of side $1/\mu$, and the $b$ axis in unit intervals. Let $U_B=\sup_{\theta\in B}H_\theta$, let $w_-$ be the smallest width in $B$, and let $(s_B,w_B)\in B$ be its centre. For all $\theta\in B$
$$f(z)\le m(z):=e^{C/n}\,a\,C(aw_B)\,e^{-a(z-s_B)}\,U_B(z)^{1+\tau aw_-},$$
since $a/\mu=O(1/n)$ and $U_B\le1$. This bound is smooth in $a$.

- *The bound costs a constant.* $H_\theta(z)=H_0((z-s)/w)$ with $H_0$ increasing. So $U_B$ uses the smallest $s$, and the largest or smallest $w$ according to the side of it. Hence for every power $\varepsilon>0$ and $\theta\in B$, $\int|U_B^\varepsilon-H_\theta^\varepsilon|dz\le C/\mu$. The weight $e^{-a(z-s_B)}$ is harmless on the left, where it is $e^{k|y|}$ with $k$ small against an exponentially decaying $U_B$. This gives $\int m^\lambda f_0^{1-\lambda}\le\int f^\lambda f_0^{1-\lambda}+Ca_0/\mu+C/n$, and $a_0/\mu=1/n$. By (3) the $n$-th power is at most $C\exp[-c\{b^2+\mu\min(\delta,\delta^2)\}]$.
- *The index.* The one-dimensional inequality $\sup_I|F|\le\int_I(|F|+|F'|)$, with $F=\prod(m/f_0)^\lambda$, needs the first absolute moment of $\partial_b\log F$ under the tilted law. It is at most $C\{1+|b|+\sqrt n\,a_0(1+\delta)\}$. Here $\sqrt n\,a_0\delta\le\mu\delta$, and $\sqrt n\,a_0=\sqrt{\mu a_0}$ is bounded for $\mu<\mu_1$ and at most $\mu\le2\mu\delta/\delta_0$ otherwise. So the moment is at most $C(1+|b|+\mu\delta)$.
- *Counting.* At most $C(j+1)$ squares have $j\le\mu\delta<j+1$. For $\mu\ge\mu_1$ and $\delta>\delta_0/2$, $\mu\min(\delta,\delta^2)\ge\frac12\delta_0j$. For $\mu<\mu_1$ and $j\ge1$ it is at least $\min(j,j^2/\mu_1)\ge cj$. So
$$E\sup e^{\lambda\ell}\le C\sum_{b\in\mathbb Z}\sum_{j\ge0}(j+1)(2+|b|+j)e^{-c(b^2+j)}\le C.$$

Steps 4 and 5 give $P(2\sup\ell>c)\le Ce^{-\lambda c/2}$ over the near fits, and Step 1 removes the far ones. $\square$

**Where the log-concavity went.** Theorem 9 used concavity in $s$ to compare with a one-parameter problem. Here it only enters Step 1, and convexity of $r$ the growth to the left. The near fits are handled by counting: the number of distinguishable knees grows like $j$, while each is excluded at rate $e^{-cj}$. The same would work with more knee parameters, as long as (1), condition 3 and the moment and bracketing bounds of Steps 4 and 5 hold for them.

## Open

- Prove the limit model. Theorem 10 supplies the tightness that this needs.
- An explicit bound. $C_\lambda$ could be computed for one family from the constants in (1) to (3), but would be far from sharp.
- An adaptive cutoff from the estimated $\mu$. The width is not estimated consistently when $\mu$ is bounded, so the [gamma construction](gamma.md#a-cutoff-that-adapts) does not carry over.
- GB2 with its second shape free: a fourth parameter changes the shape of the knee as well. The counting argument may extend, see the end of the proof.
- Combinations such as the mean.
