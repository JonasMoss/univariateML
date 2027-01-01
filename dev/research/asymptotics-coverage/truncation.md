# Truncated models at a fixed truth

[#179](https://github.com/JonasMoss/univariateML/issues/179), 2027-01-01. Written proofs, no Lean.
[Numerical check](check_truncation.py). Finite-sample existence is in the
[exponential family report](../evaluations/2026-11-27-trunc-expfam-math-report.md). Uniform coverage is in
[the truncated normal chapter](../uniform-wilks/truncated-normal.md) of the Wilks paper.

Let $X$ be normal, conditioned on a window $A=[a,b]$ with at least one finite end.

1. A nondegenerate law at the edge (exponential, truncated exponential or uniform) is an ordinary
   one-sided (Chernoff) face. At such a truth a finite MLE exists with probability tending to $1/2$.
2. Estimating the bounds does not change the limit for the other coefficients.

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

## Estimated bounds

**Theorem 2.** Let the law have tilt $\theta^*\in\bar\Theta$ on $[a,b]$, and estimate one or both bounds by the sample extremes $m$ and $M$. Then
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
bound the light-tail argument in Theorem 2 applies to the first three families and to `nbinom`.

## Still open

- `binom` and `nbinom` with size free under truncation.
