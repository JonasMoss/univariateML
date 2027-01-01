# Which interest parameters?

Part of [Uniform Wilks sets](README.md). [Numerical check](check_interest.py). Worked through for one family in [Gompertz](gompertz.md).

**Answer.** The interest parameter may be any smooth function $g(\theta)$ of the parameters: a mean, an SD, a quantile, a survival probability. The Wilks set profiles over the level set
$\{g=g_0\}$ and uses no delta method. Its cutoffs are those of the earlier chapters, under two conditions on $g$: a nonzero gradient, and a gradient linearly independent of the normals of the boundaries that meet at the point.
Means of suitable statistics need no correction at all.

## Uniform coverage for a smooth function

Uniform coverage over a set of truths is the same as coverage along every sequence of truths in it, because one can choose a sequence that nearly attains the infimum. So it is enough to understand all limits of
sequences. That is why the whole closure matters, and why one irregular edge spoils uniformity over the family.

Call a limit **regular** if, in local coordinates around the truths $\theta_n$,

1. the log-likelihood ratio at $\theta_n+h/\sqrt n$ is $\Delta_n\cdot h-\tfrac12h^\top Ih+o_P(1)$ uniformly on compact sets, with $\Delta_n\Rightarrow N(0,I)$ and $I$ nonsingular,
2. for every $\varepsilon$ there is an $R$ such that, with limiting probability at least $1-\varepsilon$, no $h$ outside the ball of radius $R$ has a likelihood as large as the truth,
3. near the limit point the model is given by $b_1,\dots,b_m\ge0$ for some of the coordinates, with $m$ possibly zero, and
4. up to increasing transformations, the interest function in these coordinates converges, uniformly with its first derivatives in a neighborhood of the limit point, to a $C^1$ function $g$.

**Theorem 4.** Suppose every sequence of truths has a subsequence with a regular limit with at most $m$ faces. Suppose also that, at each limit point, either
$\nabla g,\nabla b_1,\dots,\nabla b_j$ are linearly independent, for the $j$ faces containing the point (so $\nabla g\ne0$ when $j=0$), or $j=1$ and [Proposition 3](criterion.md#a-quick-test-one-value-on-the-face) applies. Then the Wilks set for $g$ with the
scalar cutoff for $m$ faces ($3.84$, $4.23$, $6.25$, ...) has uniform asymptotic coverage at least nominal, as long as that cutoff is at least $m+1$.

*Proof.* By 2, both maximizers are in a fixed ball with probability near one, since the null contains the truth. When the gradients are independent, use $(g,b_1,\dots,b_j)$ as the first coordinates.
Then the null is exactly a hyperplane intersected with the model, up to a $C^1$ change of variables whose derivative is asymptotically constant over the ball. So the local sets converge to
$C$ and $C\cap L$, and 1 gives (R). Use [Theorem A](faces.md), or Theorem 1 when there are no faces. Limits with fewer than $m$ faces
have smaller tails, since $\kappa_N(c)$ increases in $N$ and $P(\chi^2_1>c)\le\kappa_2(c)$ for $c\ge2$. In the other case Proposition 3 gives $\chi^2_1$. $\square$

The independence condition cannot hold at a full corner with $j=d$ faces, so the theorem says nothing there.

- **No delta method.** $D$ depends on $g$ only through its level sets, so every increasing transformation gives the same set. The gradient is needed only to compute $\rho$ and the sharper cutoff $c(\rho)$:
  $$\rho=\frac{\nabla g^\top I^{-1}\nabla b}{\sqrt{\nabla g^\top I^{-1}\nabla g}\,\sqrt{\nabla b^\top I^{-1}\nabla b}}.$$
- **Always available.** Since the null contains the truth, $D\le|G|^2$ in every regular limit, whatever $g$ is. So $\chi^2_d$ is valid for every function, smooth or not.

## Means need no correction

**Proposition 5.** Consider one face $b=0$ with the other coordinates $\eta$, and interest in $g(\theta)=E_\theta w(X)$. At the face let $\beta_b$ be the coefficient of the score for $b$ in the least squares regression of $w$ on all the scores. Then
$\rho$ has the sign of $\beta_b$, and $\rho=0$ exactly when the projection of $w$ on the scores uses only the scores for $\eta$.

*Proof.* The gradient is $\operatorname{Cov}(w,S)=I\beta$, so $\nabla g^\top I^{-1}\nabla b=\beta_b$. $\square$

So if the face is a family in which $w$ is a linear combination of the scores and a constant, the usual $3.84$ is enough there for $E\,w(X)$. The same holds for any smooth function of such means
whose gradient is not zero, because that gradient has the same form. Expectations are assumed differentiable up to the face.

| Edge | No correction for smooth functions, with nonzero gradient, of |
|---|---|
| exponential | the mean |
| normal | the mean and variance |
| lognormal | the mean and variance of $\log X$ |
| Poisson, geometric, negative binomial | the mean |
| gamma | the means of $X$ and $\log X$ |
| inverse gamma | the means of $1/X$ and $\log X$ |
| zeta | the mean of $\log X$ |

This holds for **every** larger family with a regular edge there, whatever the extra coefficient does. The mean must exist near the edge and vary smoothly. It explains why the SD parametrization of the t and the mean
of the negative binomial were fine in the [survey](survey.md), while the ordinary t scale was not. In terms of what to report: means and variances are safer than native coefficients.

## Quantiles

Quantiles have no such protection, and far into the tail $|\rho|$ grows toward one. The size of $3.84$ is $5.0\%$ to three digits except where given.

| Edge | 1% | 10% | 50% | 90% | 99% | 99.9% |
|---|---:|---:|---:|---:|---:|---:|
| Gompertz → exponential | $.71$ | $.69$ | $.55$ | $-.15$ | $-.79$ (5.1%) | $-.93$ (5.3%) |
| t → normal | $-.51$ | $.26$ | $0$ | $-.26$ | $.51$ | $.86$ (5.1%) |
| beta prime → exponential | $.47$ | $.24$ | $-.37$ | $-.05$ | $.70$ | $.89$ (5.2%) |

For the Gompertz, with $t=-\log(1-p)$, $\rho=(1-t/2)/\sqrt{1+(1-t/2)^2}$. The one-face worst case $4.23$ is approached by extreme quantiles.

A survival probability at a fixed $x_0$ has the same local null as the quantile there. But over the whole family $x_0$ runs through all quantiles, so $|\rho|\to1$ is reached along sequences. Then the limit of the
smallest coverage of $3.84$ is at most $93.8\%$, and $4.23$ is needed.

## Where a smooth function goes wrong

**A zero gradient.** At a critical point the null is not locally a hyperplane. For $g=\theta_1^2+\theta_2^2$ near zero, $3.84$ has size up to $14.6\%$, because the null shrinks to a point and $D$ becomes $\chi^2_2$.
Signal strengths and squared distances behave like this. With gradient zero, use $\chi^2_d$.

**A level set tangent to the boundary.** Let $g=b+\eta^2$ with $b\ge0$. Near the origin the level set is an arc that leaves the model at both ends, so the null can be arbitrarily short at the local scale while the
model is a half-plane. In the limit of a single point, $D\sim\tfrac12\chi^2_1+\tfrac12\chi^2_2$. Here $3.84$ has size $9.8\%$ and $4.23$ has size $8.0\%$, so **one face is not enough for $4.23$ without the tangency condition**.
It is a condition on $g$ along the face: $g$ restricted to the face must have no critical point there, or be constant on the face as in Proposition 3.

**If the arc bends the other way, $4.23$ survives but $3.84$ does not.** Let $g=b-\eta^2$. The null through the truth then always contains a ray from a point on the face, or a whole line, so the one-face bound applies. But the
level set $b=\eta^2-\varepsilon^2$ meets the face at $\eta=\pm\varepsilon$ at a vanishing angle. Truths there, with $\varepsilon\to0$ and $\sqrt n\,\varepsilon\to\infty$, give the worst case: $3.84$ has size $6.2\%$.

For example $P(s<X<t)$ has a critical point on the exponential edge, where it is largest over the rate, and there $\partial_bP=\tfrac12te^{-t}(t-s)>0$ at unit rate. So in the Gompertz family it needs $4.23$.
The [check](check_interest.py) shows $\rho\to1$ as the rate approaches the critical one.
