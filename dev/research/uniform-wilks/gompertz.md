# Gompertz over its whole parameter space

Part of [Uniform Wilks sets](README.md). Uses [interest parameters](interest.md). [Simulation](check_interest.py).

Hazard $ae^{bx}$ on $x>0$ with $a>0$, $b\ge0$. The edge $b=0$ is the exponential.

**Theorem 6.** With the usual 95 percent cutoff $3.84$, the infimum over **all** $a>0$, $b\ge0$ of the coverage of the Wilks set converges to

| Interest parameter | Limit of the smallest coverage |
|---|---:|
| $b$ | 95% |
| mean | 95% |
| $a$ | 94.98% |
| a fixed quantile | $95\%$ if $\lvert\rho_p\rvert$ is small, otherwise $1-P(\varphi_p,0)$: 94.95% for the 99% quantile, 94.7% for the 99.9% quantile |

The constant $4.23$ is valid for all of them. Here $\cos\varphi_p=|\rho_p|$, with $\rho_p$ from [the quantile table](interest.md#quantiles) and $P(\varphi,0)$ from [Theorem 2](criterion.md#case-2-one-smooth-face).

## Proof

**Concavity.** With $\lambda=\log a$ the log-likelihood of one observation is
$$\lambda+bx-\int_0^xe^{\lambda+bu}\,du,$$
which is jointly concave in $(\lambda,b)$, and stays so under linear changes of these coordinates. A concave process that has a quadratic expansion at each fixed $h$ has it uniformly on compact sets, and its
value outside a large ball is below its value at the truth with high probability (the convexity lemma; Hjort and Pollard). So conditions 1 and 2 of Theorem 4 follow from a **pointwise** expansion at each $h$.

**Compactness.** Rescaling the data maps the family to itself and keeps each interest parameter up to an increasing transformation. So coverage depends on $n$ and $\xi=b/a\in[0,\infty)$ only. Take $\xi_n\to\xi\in[0,\infty]$.

*Case $\xi<\infty$.* Scale to $a=1$. Then $W=(e^{bX}-1)/b$ is standard exponential and $X\le W$. Third derivatives of the log-likelihood with $|\lambda|\le\varepsilon$ and $|b-\xi_n|\le\varepsilon$ are at most a constant times
$(1+X)^4e^{(\xi_n+\varepsilon)X}\le(1+W)^4(1+\xi_nW)e^{\varepsilon W}$, which is integrable uniformly in $n$ for small $\varepsilon$. The scores have bounded fourth moments in the same way. So the pointwise expansion
holds, with information continuous in $\xi$ and nonsingular. If $\xi>0$ there is no face nearby. If $\xi=0$ there is one, $b\ge0$.

*Case $\xi=\infty$.* Scale to $b=1$, so $a_n\to0$. Put $m_n=-\log a_n$ and $y=x-m_n$, so that $e^Y=W+a_n$. Use the linear coordinates $\Lambda=\lambda+bm_n$ and $b$, with truth $(0,1)$. The log-likelihood is
$$\Lambda+by-\int_{-m_n}^ye^{\Lambda+bv}\,dv,$$
and it converges with its derivatives to that of a Gumbel law for minima, with $e^Y$ exponential. The derivatives are bounded by a constant times $1+(1+|\log W|^k)(1+W)^{1+\varepsilon}$, with moments of all orders. The limit information is that of a
Gumbel location-scale model, which is nonsingular. The face $b=0$ is at infinite local distance. So the limit has no boundary.

**Interest parameters.** The nulls for $a$ and $b$ are straight lines in all these coordinates. For $a$ when $\xi=\infty$, the line $\Lambda-bm_n=\text{const}$ has normal proportional to $(1,-m_n)$, which converges in direction.
With cumulative hazard $H$ and survival function $S$, $\partial_\lambda EX=-\int HS\,dx<0$, and a quantile $x_p$ has $\partial_\lambda x_p=-H(x_p)/H'(x_p)<0$. When $\xi=\infty$, after subtracting $m_n$, both functions converge with their
derivatives, and $\partial_\Lambda$ tends to $-1/b$. So the gradients stay away from zero and Theorem 4 applies:

- $\xi>0$, including infinity: $D\Rightarrow\chi^2_1$.
- $\xi=0$: the information for $(\lambda,b)$ is $\begin{pmatrix}1&1\\1&2\end{pmatrix}$. The null for $b$ is parallel to the face, so $D\le\chi^2_1$. The mean has $\rho=0$ by Proposition 5. For $a$, $\rho=-1/\sqrt2$.
  For a quantile, $\partial_b$ of the cumulative hazard $a(t+bt^2/2)$ gives $\rho_p$. Theorem 2 gives the supremum over local distances to the face.

Interior sequences have coverage tending to 95 percent, which gives the stated limits. $\square$

## Simulation

Coverage of $3.84$ at $n=200$, 8000 replications, standard error about $0.24$ points:

| $b/a$ | $a$ | $b$ | mean | median | 99% quantile |
|---|---:|---:|---:|---:|---:|
| 0 | 94.4 | 96.2 | 94.4 | 94.6 | 93.2 |
| 0.05 | 95.6 | 95.8 | 94.6 | 95.2 | 94.8 |
| 0.2 | 95.1 | 94.7 | 95.2 | 95.3 | 94.8 |
| 1 | 94.9 | 95.1 | 95.1 | 94.9 | 95.1 |
| 10 | 95.2 | 95.3 | 95.0 | 95.1 | 95.5 |
| 1000 | 95.0 | 95.2 | 94.9 | 94.9 | 95.0 |

The low value for the 99% quantile at the exponential is a small-sample effect: larger runs give $93.0$, $94.3$ and $94.8$ at $n=200$, $1000$ and $5000$, against a limit of $94.95$.
So at ordinary sample sizes the error of the normal approximation is larger than the error from ignoring the boundary.

## Which other families?

The argument needs a group that makes the remaining parameter space compact, regular limits at both of its ends, and localization, which concavity gave for free. An end where the information vanishes stops it. For example
Lomax passes at its exponential end, but when the tail index tends to zero the information about the scale vanishes, so this argument breaks down there. In a simulation coverage fails there too ([vanishing information](rare.md)).
