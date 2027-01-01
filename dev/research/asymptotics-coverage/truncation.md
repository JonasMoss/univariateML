# Truncated models: fixed truths and uniform Wilks intervals

[#179](https://github.com/JonasMoss/univariateML/issues/179), 2027-01-01. Written proofs, no Lean.
[Numerical check](check_truncation.py). Finite-sample existence is in the
[exponential family report](../evaluations/2026-11-27-trunc-expfam-math-report.md).

**Main results.** Let $X$ be normal, conditioned on a window $A=[a,b]$ with at least one finite end.

1. A nondegenerate law at the edge (exponential, truncated exponential or uniform) is an ordinary
   one-sided (Chernoff) face. At such a truth a finite MLE exists with probability tending to $1/2$.
2. On a half-line, the Wilks set for the mean or the SD has at least its nominal level
   asymptotically, **uniformly over the whole model**.
3. On a bounded window this still holds for the SD but fails slightly for the mean. The worst limiting coverage of the
   95 percent set is exactly $93.84\%$, near the uniform law. The cutoff $4.23$ gives 95 percent uniformly.
4. Estimating the bounds does not change the limit for the other coefficients.

## Setup

Write $T=(x,x^2)$, $\theta=(\mu/\sigma^2,\,-1/(2\sigma^2))$ and
$\psi(\theta)=\log\int_A e^{\theta\cdot T}dx$. The likelihood per observation is
$\ell_n(\theta)=\theta\cdot\bar T-\psi(\theta)$, and the model is $\theta_2<0$. Let
$N_A=\{\psi<\infty\}$ and $\bar\Theta=\{\theta_2\le0\}\cap N_A$. For bounded $A$, $N_A=\mathbb R^2$.
For $A=[a,\infty)$ the edge part is $\theta_2=0,\ \theta_1<0$. The case $(-\infty,b]$ is its reflection.

**Law closure.** *The Hellinger closure of the model is $\{P_\theta:\theta\in\bar\Theta\}$.*
Let $P_{\theta_k}\to P$. Then $P$ has a density on $A$, and along a subsequence the densities converge almost
everywhere. Pick three distinct points where the limits are positive and finite. The log ratios
determine $\theta_k$ linearly with a Vandermonde matrix, so $\theta_k$ converges to some finite $\theta$. Hence
$e^{\theta_k\cdot T}$ converges everywhere, the normalizers converge because one density does, and
$P$ has density proportional to $e^{\theta\cdot T}$, so $\theta\in N_A$ and $\theta_2\le0$. The converse is dominated
convergence along a segment. In particular, point masses and spreading sequences are not Hellinger limits.

All derivatives of $\psi$ exist on $\bar\Theta$, one-sided at the edge, and are continuous there: on a half-line the factor
$e^{\theta_1x}$ with $\theta_1<-c$ dominates every moment for $\theta_2\le0$. The
covariance $V=\nabla^2\psi$ is positive definite. By the finite-sample report, nonconstant data have a unique
maximizer $\hat\theta\in\bar\Theta$. It is a finite normal fit exactly when $\hat\theta_2<0$.

## Fixed truth, known bounds, both coefficients free

Let the truth be $\theta^*\in\bar\Theta$ and $G\sim N(0,V^{-1})$.

**Theorem 1.** $\hat\theta\to\theta^*$ almost surely. If $\theta^*_2<0$, then $\sqrt n(\hat\theta-\theta^*)\Rightarrow G$.
If $\theta^*_2=0$, then
$$\sqrt n(\hat\theta-\theta^*)\Rightarrow G-\frac{G_2^+}{\tau^2}V^{-1}e_2,\qquad \tau^2=(V^{-1})_{22},$$
the projection of $G$ on $\{h_2\le0\}$ in the metric $V$. The finite MLE exists with probability tending to $1/2$,
and the likelihood ratio of edge against closure tends to $\tfrac12\chi^2_0+\tfrac12\chi^2_1$.

*Proof.* On a small relative sphere around $\theta^*$ in $\bar\Theta$, which is compact, $\ell_n$ converges
uniformly to its expectation, which is strictly below the value at $\theta^*$. Concavity puts the maximizer
inside the sphere. With $Z_n=\sqrt n(\bar T-E T)\Rightarrow N(0,V)$, Taylor expansion gives
$n\{\ell_n(\theta^*+h/\sqrt n)-\ell_n(\theta^*)\}=h\cdot Z_n-\tfrac12h'Vh+o(1)$, uniformly for bounded admissible $h$. These
are concave functions with a strictly concave limit on a half-plane (or plane), so maximizers and maxima converge. $\square$

Here $1/\tau^2$ is the residual variance of $X^2$ given a linear regression on $X$.

**Exponential truth.** On $[a,\infty)$ with rate $\lambda$, the residual variance is $20/\lambda^4-16/\lambda^4=4/\lambda^4$, so
$\tau=\lambda^2/2$. Given existence, with $Z\sim N(0,1)$,
$$\frac{\hat\sigma^2}{\sqrt n}\Rightarrow\frac1{\lambda^2|Z|},\qquad \frac{\hat\mu}{\sqrt n}\Rightarrow-\frac1{\lambda|Z|}.$$
The fitted mean and SD run off to infinity while the fitted law converges. In the same way, at a truncated exponential truth with tilt
$\kappa\neq0$, $\hat\mu/\sqrt n\Rightarrow\kappa/(2\tau|Z|)$.

**Uniform truth.** On a window with width $w$ and midpoint $m$, the centered statistics $x-m$ and $(x-m)^2$ are
uncorrelated with variances $w^2/12$ and $w^4/180$. Given existence, $\hat\sigma^2$ is still of order $\sqrt n$, but
$$\hat\mu\Rightarrow m+\frac{w}{2\sqrt{15}}\,C,\qquad C\ \text{standard Cauchy}.$$
The mean is a ratio of two independent normal errors, because the uniform law does not identify it.

**Holds.** With $\mu$ held, $T=(x-\mu)^2$ has tilt $\theta_2$. On a bounded window the uniform law is a scalar Chernoff
face: $\sqrt n\,\hat\theta_2\Rightarrow-Z^-/\operatorname{sd}_{\rm unif}(T)$, and a finite MLE exists with probability tending to $1/2$. On a half-line there is no face. With
$\sigma$ held the tilt $\mu/\sigma^2$ ranges over $\mathbb R$, every truth is interior, and
$\sqrt n(\hat\mu-\mu)\Rightarrow N(0,\sigma^4/\operatorname{Var}X)$. The proof is the same.

## Uniform Wilks sets on a half-line

Let $D(\mu)=2n\{\sup\ell_n-\sup_\sigma\ell_n(\mu,\cdot)\}$, where the first supremum includes the exponential edge. The Wilks set is
$\{\mu:D(\mu)\le c\}$, and it contains $-\infty$ when the edge likelihood is within $c$.

**Theorem 2.** For $A=[a,\infty)$ and $c=\chi^2_{1,1-\alpha}$,
$$\lim_{n\to\infty}\ \inf_{\mu\in\mathbb R,\ \sigma>0}P_{\mu,\sigma}\{D(\mu)\le c\}=1-\alpha,$$
and the same holds for $D(\sigma)$.

*Proof.* Take $a=0$. Scaling the data leaves $D$ unchanged, so coverage depends on $n$ and $\delta=\mu/\sigma$ only. Choose $\delta_n$ nearly
attaining the infimum and pass to a subsequence with $\delta_n\to\delta\in[-\infty,\infty]$.

- *$\delta>-\infty$.* Scale to $\sigma=1$ and center at $\mu$. The window is $[-\delta_n,\infty)$ and the truth is
  $(0,-1/2)$, at a fixed distance from the edge. The functions $\psi_n$ and their derivatives converge uniformly near the truth, to
  those of the normal law when $\delta=\infty$. The null hypothesis is a line in $\theta$ ($\theta_1=0$, or $\theta_2=-1/2$ for the SD). The
  expansion in Theorem 1 holds along the sequence, so $D\Rightarrow\chi^2_1$.
- *$\delta=-\infty$.* Scale so that $\theta_1=-1$. The truth is $(-1,-1/(2\delta_n^2))$, which tends to the unit exponential. For the mean, the
  null is the line through the origin and the truth, with slope $1/(2\delta_n^2)\to0$. For the SD it is horizontal. Pass to a
  further subsequence with $\sqrt n/(2\delta_n^2\tau)\to d\in[0,\infty]$. Third derivatives of $\psi$ are bounded near $(-1,0)$ in $\bar\Theta$, so the
  expansion is uniform. In the limit the free fit is a projection on a half-plane whose edge is $d$ standard units away, and the null is
  the line through the truth parallel to that edge. Hence
  $$D\Rightarrow D_d=\begin{cases}Z^2,&Z\le d,\\2dZ-d^2,&Z>d,\end{cases}\qquad D_d\le Z^2.$$

Both limits are at most $\chi^2_1$ in distribution and have no atom at $c>0$, so the limiting coverage is at least $1-\alpha$. Any fixed $\delta$ attains it. $\square$

The exact 95 percent cutoff for $D_d$ rises from $2.71$ at $d=0$ to $3.84$ by $d=2$ ($2.75$, $3.31$ and $3.73$ at $d=0.5,1,1.5$).
Since $d$ cannot be estimated consistently, the constant $3.84$ is the simple uniform choice. At the edge its coverage is $97.5\%$.
Under the exponential law the set is unbounded below with about that probability. This agrees with Gleser and Hwang (1987):
no interval with uniform positive coverage for $\mu$ can always be bounded.

Simulated coverage for the mean, 20,000 samples each (standard error about $0.0015$):

| $n$ | $\delta=-100$ | $-20$ | $-8$ | $-4$ | $-2$ | $0$ | $2$ | $4$ | $8$ |
|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| 50 | .959 | .959 | .957 | .959 | .959 | .948 | .942 | .945 | .948 |
| 200 | .967 | .965 | .966 | .964 | .951 | .952 | .949 | .949 | .950 |
| 1000 | .971 | .971 | .971 | .955 | .952 | .951 | .951 | .950 | .951 |

## Where Wilks fails: the uniform corner

On a bounded window the null for the mean is the ray $\theta_1=-2\mu\theta_2$, $\theta_2<0$, which starts at the uniform law $\theta=0$. Every $\mu$ has
laws arbitrarily close to the uniform one, so the limit at the uniform law applies to sequences inside the model.

**Proposition 3.** At the uniform law let $g\sim N(0,I_2)$ be the error in the information metric, $H$ the half-plane and $R$ the ray for $\mu$.
Then $D(\mu)\Rightarrow\operatorname{dist}(g,R)^2-\operatorname{dist}(g,H)^2$. As $\mu\to\pm\infty$, $R$ tends to the edge of $H$ and
$$P(D>c)\to\tfrac12P(\chi^2_1>c)+\tfrac14P(\chi^2_2>c).$$

*Proof.* The expansion in Theorem 1 gives the first claim. For the second, take $R=\{(r,0):r\ge0\}$ and split by quadrant. For $g$ in $H$, $D=g_2^2$ if
$g_1>0$ and $|g|^2$ otherwise. For $g$ outside $H$, $D=0$ if $g_1>0$ and $g_1^2$ otherwise. Each quadrant has probability $1/4$. $\square$

At $c=3.84$ this is $0.0616$. Level $0.05$ there needs $c=4.23$. At $\mu=m$ the ray is perpendicular to the edge and $D\Rightarrow\chi^2_1$ exactly.

## The corner is the worst case

Write $q=\sqrt c$, $\bar\Phi=1-\Phi$ and $\kappa(c)=\bar\Phi(q)+\tfrac14e^{-c/2}$, the corner value in Proposition 3. Let the truth be at distance $t\ge0$ along a
ray $R$ at angle $\varphi$ to the edge of $H$, and $G$ the truth plus $N(0,I_2)$ noise. Put
$P(\varphi,t)=P\{\operatorname{dist}(G,R)^2-\operatorname{dist}(G,H)^2>c\}$. By reflection take $0\le\varphi\le\pi/2$.

**Proposition 5.** For $c\ge2.7$ and all $\varphi,t$, $P(\varphi,t)\le\kappa(c)=P(0,0)$.

*Step 1: only $t=0$ and $t=\infty$ matter.* Let $0<\varphi<\pi/2$, $s=\sin\varphi$, $k=\cos\varphi$. Let $a$ and $v$ be the coordinates of $G$ along and across the ray, so
$a\sim N(t,1)$, $v\sim N(0,1)$, $G_2=as+vk$ and
$$D=v^2+(a^-)^2-(G_2^-)^2.$$
Let $M(a)=P(D>c\mid a)$.

- For $a\ge0$, $v>0$ contributes $\bar\Phi(q)$. For $v=-w<0$, $D=w^2-((wk-as)^+)^2$ increases in both $w$ and $a$. So $M$ increases on
  $[0,\infty)$, from $\bar\Phi(q)+\bar\Phi(q/s)$ to $2\bar\Phi(q)$.
- For $a=-\alpha<0$ and $v=-w<0$, $D=(ws-\alpha k)^2$. For $v>0$, $D=v^2+\alpha^2$ if $vk\ge\alpha s$ and $(\alpha k+vs)^2$ otherwise. Hence
  $$M(-\alpha)=\begin{cases}\bar\Phi(\sqrt{c-\alpha^2})+\bar\Phi((q+\alpha k)/s),&\alpha\le qk,\\
  \bar\Phi((q-\alpha k)/s)+\bar\Phi((q+\alpha k)/s),&\alpha>qk.\end{cases}$$
  The second line increases in $\alpha$, because $|q-\alpha k|<q+\alpha k$. The derivative of the first line has the sign of
  $$\frac{\alpha e^{\alpha^2/2}}{\sqrt{c-\alpha^2}}-\frac ks\exp\Bigl(\frac{q^2}2-\frac{(q+\alpha k)^2}{2s^2}\Bigr),$$
  an increasing function minus a decreasing one, negative at $\alpha=0$. So $M(-\alpha)$ first decreases and then increases.

Thus $M$ is continuous, decreasing up to some $a_0\le0$ and increasing after it. With $\phi$ the normal density,
$$\partial_tP(\varphi,t)=\int\phi(a-t)\,dM(a)=\phi(t-a_0)\int\phi(a-a_0)e^{(a-a_0)(t-a_0)}\,dM(a).$$
The last integral increases in $t$, since the exponential falls where $dM\le0$ and rises where $dM\ge0$. So $P(\varphi,\cdot)$ has at
most one turning point, a minimum, and
$$\sup_{t\ge0}P(\varphi,t)=\max\{P(\varphi,0),\,2\bar\Phi(q)\}.$$
At $\varphi=\pi/2$, $D=v^2$ and $P=2\bar\Phi(q)$ for every $t$. At $\varphi=0$, $P(\varphi,t)$ is the limit as $\varphi\downarrow0$ at fixed $t$.

*Step 2: $t=0$.* Now $G$ has a uniform angle and $|G|^2/2$ is unit exponential. Integrating $e^{-c/(2h)}$ over the angle, where $D=|G|^2h$, gives with $\gamma=c/2$
$$2\pi e^{\gamma}\{P(\varphi,0)-\kappa(c)\}=F_\gamma(\varphi):=2\int_0^\varphi e^{-\gamma\cot^2x}dx
+\int_\varphi^{\pi/2}\exp\Bigl\{-\gamma\Bigl(\frac1{\sin\varphi\sin x}-1\Bigr)\Bigr\}dx-\varphi.$$
The second integral comes from the sector outside $H$ nearest the ray, where $h=\sin\varphi\,\sin(2y+\varphi)$ at angle $y$ below the edge.

**Lemma 6.** $F_\gamma(\varphi)\le0$ for $0\le\varphi\le\pi/2$ and $\gamma\ge1.35$.

*Proof.* Every exponent is nonpositive, so $F_\gamma$ decreases in $\gamma$. Take $\gamma=1.35$. The integrands increase in $x$, which gives
$$F_\gamma(\varphi)\le2\int_0^\varphi e^{-\gamma\cot^2x}dx+\Bigl(\frac\pi2-\varphi\Bigr)e^{-\gamma(1/\sin\varphi-1)}-\varphi.$$
For $\varphi\le1/2$, divide by $\varphi$. The bound is at most $2e^{-\gamma\cot^2\varphi}+\frac{\pi}{2\varphi}e^{-\gamma(1/\sin\varphi-1)}-1$. Both exponential terms increase
on $(0,1/2]$, the second because $\gamma\varphi\cos\varphi\ge\sin^2\varphi$ there. At $1/2$ they sum to less than $0.75$. For $\varphi\ge1/2$ an upper Riemann sum on 400 cells in
interval arithmetic bounds the right side by $-0.244$ ([check](check_truncation.py)). $\square$

*Step 3.* Step 2 gives $P(\varphi,0)\le\kappa(c)$. At $\varphi=\pi/2$ it reads $2\bar\Phi(q)\le\kappa(c)$, which covers $t=\infty$. $\square$

## Uniform Wilks sets on a bounded window

**Theorem 7.** Let $A=[a,b]$ be bounded and $c\ge2.7$. Then
$$\lim_{n\to\infty}\ \inf_{\mu,\sigma}P_{\mu,\sigma}\{D(\mu)\le c\}=1-\tfrac12P(\chi^2_1>c)-\tfrac14P(\chi^2_2>c),\qquad
\lim_{n\to\infty}\ \inf_{\mu,\sigma}P_{\mu,\sigma}\{D(\sigma)\le c\}=P(\chi^2_1\le c).$$

*Proof.* Take truths $\theta_n$ nearly attaining the infimum and pass to subsequences.

*Bounded $\theta_n\to\theta_0$.* All derivatives of $\psi$ are bounded near $\theta_0$, so the expansion is uniform. The null for $\mu$ is the ray from the origin through $\theta_n$, and the null for
$\sigma$ is the line through $\theta_n$ parallel to the edge.

- If $\theta_0$ is off the edge, both nulls are lines locally and $D\Rightarrow\chi^2_1$.
- If $\theta_0\ne0$ is on the edge, the ray turns parallel to the edge and $D\Rightarrow D_d$ as in Theorem 2, with $D_d\le\chi^2_1$ in distribution. The same holds for $\sigma$ at any edge point, including $\theta_0=0$.
- If $\theta_0=0$ and $\sqrt n\,\theta_n$ is bounded, the limit for $\mu$ is the corner experiment with some $(\varphi,t)$, and Proposition 5 applies.
- If $\theta_0=0$ and $\sqrt n\,|\theta_n|\to\infty$, the endpoint of the ray recedes. The limit is $D_d$ or $\chi^2_1$ according to whether the distance to the edge stays bounded.

*Unbounded $\theta_n$.* Along a subsequence $\theta_n/|\theta_n|\to u$ with $u_2\le0$. The function $u\cdot T$ has a unique maximizer $x_0$ on $[a,b]$, so the law concentrates at $x_0$.

- If $x_0$ is interior, $u_2<0$, $\sigma\to0$, and both ends are infinitely many SDs from $\mu$. After standardizing, $\psi_n$ and its derivatives converge to those of the normal law and $D\Rightarrow\chi^2_1$.
- If $x_0$ is an end, say $a$, put $\delta_n=(\mu_n-a)/\sigma_n\to\delta$ along a subsequence. Rescale about $a$ as in Theorem 2. The other end is at a distance tending to infinity
  on that scale: this is immediate from $\sigma_n\to0$ when $\delta>-\infty$. When $\delta=-\infty$ the scale is $\sigma_n^2/|\mu_n-a|$, which tends to zero. Otherwise it stays bounded below on a subsequence,
  which forces $\sigma_n\to\infty$ and keeps $\theta_n$ bounded. So $\psi_n$ converges with its derivatives to the half-line version, on $\theta_2\le0$ near the truth. A ray for $\mu$ stays a ray under this rescaling, and the proof of Theorem 2 applies.

Every limit has tail at most $\max\{\kappa(c),2\bar\Phi(q)\}=\kappa(c)$ for $\mu$ and $2\bar\Phi(q)$ for $\sigma$, with no atom at $c$. For attainment in the first claim take $|\mu_n|\to\infty$ and
$\sqrt n\,\theta_n\to0$ on the corresponding rays. Then $(\varphi,t)\to(0,0)$ and $P\to\kappa(c)$. For the second take any fixed truth. $\square$

**Cutoffs.** Solving $\kappa(c)=\alpha$ gives a uniformly valid and asymptotically exact Wilks set for the mean. At $\alpha=0.05$, $c=4.23$. If the best truncated exponential is within $c$, the set
is unbounded on that side. If the uniform law is within $c$, the set is all of $\mathbb R$, since every ray starts there. Theorem 7 covers $\alpha\le0.1$, and every cutoff there exceeds $2.7$.

## Estimated bounds

**Theorem 4.** Let the law have tilt $\theta^*\in\bar\Theta$ on $[a,b]$, and estimate one or both bounds by the sample extremes $m$ and $M$. Then
$\sqrt n(\hat\theta-\theta^*)$ has the limit in Theorem 1. For finite true bounds,
$n(m-a)$ and $n(b-M)$ tend to exponential variables with rates $f(a)$ and $f(b)$. These and the limit of $\hat\theta$ are independent.

*Proof.* Profiling over the bounds gives the tight window. Its $\psi_{m,M}$ differs from $\psi_{a,b}$ in the gradient by the contribution of the
removed tails. Uniformly for $\theta\in\bar\Theta$ near $\theta^*$ this is $O_p(1/n)$ at a finite bound. At an infinite one, take neighborhoods of radius $K/\sqrt n$:
the lost probability is $O_p(1/n)$ and the lost first and second moments are $O_p(\log^kn/n)$ for some $k$. All are $o_p(n^{-1/2})$, so the local expansions agree and concavity carries over the maximizers.
The spacing limits are standard. Given $(m,M)$ the other observations are independent draws from the law on $[m,M]$, and their sum has the same
normal limit for almost every sequence of extremes, which gives independence. $\square$

The argument uses only a concave local expansion, a continuous positive density at the finite cuts and light tails at the infinite ones. It therefore extends to other
continuous exponential families with a window, at truths where the one-sided expansion holds.

## The count families

With size held where there is one, these are scalar families with tilt $\eta$ and statistic $T$.

| Family | $\eta$, $T$ | Nondegenerate face |
|---|---|---|
| `pois` | $\log\lambda$, $k$ | none |
| `binom`, size held | $\operatorname{logit}p$, $k$ | none |
| `geom` | $\log(1-p)\le0$, $k$ | finite window: discrete uniform |
| `nbinom`, size $r$ held | $\log(1-p)\le0$, $k$ | finite window: $P(k)\propto\binom{k+r-1}{k}$ |
| `zeta`, window $[1,N]$ | $-s\in\mathbb R$, $\log k$ | none |

Assume the window has at least two cells. At an interior truth $\sqrt n(\hat\eta-\eta)\Rightarrow N(0,1/\operatorname{Var}T)$. At a face in the table
$\sqrt n\,\hat\eta\Rightarrow-Z^-/\operatorname{sd}(T)$, with a finite MLE in the limit half the time. The proof is that of Theorem 1. For infinite windows `geom` and `nbinom` have no such face.
The other limits are point masses at a finite end of the window. There the sample is constant and the closure fit is exact.

Estimated finite bounds equal the true ones with probability tending to one exponentially fast, so the laws are unchanged. For an infinite upper
bound the light-tail argument in Theorem 4 applies to the first three families and to `nbinom`.

## Still open

- `binom` and `nbinom` with size free under truncation.
- Uniform statements with estimated bounds.
