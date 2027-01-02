# Which interest parameters?

Part of [Uniform Wilks sets](README.md). [Numerical check](check_interest.py). Worked through for one family in [Gompertz](gompertz.md).

**Answer.** The interest parameter may be any smooth function $g(\theta)$ of the parameters: a mean, an SD, a quantile, a survival probability. The Wilks set profiles over the level set
$\{g=g_0\}$ and uses no delta method. Its cutoffs are those of the earlier chapters, under two conditions on $g$: a nonzero gradient, and a gradient linearly independent of the normals of the boundaries that meet at the point.
Means of suitable statistics need no correction at all.
Without these conditions [Theorem 27](#any-function-one-limit-per-family) still gives the limit law, for any function: work out the limits of a family once, then only the limit of the level sets is left.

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

## Any function: one limit per family

Written 2027-01-02. Reviewed once by an independent AI agent, corrections included. It uses the notation of [limits](limits.md). Theorem 27, Lemma 2 and Proposition 6 are [proved in Lean](../../lean/Asymptotics/Uniform/AnyFunctionCutoff.lean), with (H1) stated as almost sure convergence on a common probability space.

**Answer.** The probability is done once per family. After that every function of the parameters, smooth or not, has limit laws that are read off from the limits of its level sets. Closed sets always have convergent subsequences, so no condition on the function is needed, provided the limit likelihood has no isolated random peaks. Continuous limits and walls have none ([Lemma 2](#visibility-is-automatic-for-walls)). With such peaks the claim is [false](#visibility-is-automatic-for-walls).

**Setup.** Let $p_n\in M_n$ be the truths, and $H$ a metric space whose closed balls are compact, in practice $\mathbb R^d$ with its own scale for each coordinate. Let $p_{n,t}$, $t\in T_n\subset H$, be members of $M_n$, with $p_{n,o_n}=p_n$ and $o_n\to o$. Put $\ell_n(t)=\sum_i\log\{p_{n,t}(X_i)/p_n(X_i)\}$ on $T_n$ and $-\infty$ elsewhere, upper semicontinuous with values in $[-\infty,\infty)$. Three conditions, none of which mentions a function of interest:

- **(H1)** $\ell_n\Rightarrow\ell$ as random upper semicontinuous functions with the hypo-topology, where $\ell<\infty$.
- **(H2)** $\ell_n(t_n)\Rightarrow\ell(t)$ whenever $t_n\in T_n$ are fixed points with $t_n\to t$.
- **(H3)** For every $\delta>0$ there is a compact $K\subset H$ such that $\limsup_nP(\ell_n\ge0\text{ somewhere outside }K)\le\delta$. Here "outside $K$" includes members of $M_n$ that are not among the $p_{n,t}$. If the truth has several parameters $t$, they must all stay in a compact set.

Hypo-convergence $f_n\to f$ means that $\limsup f_n(t_n)\le f(t)$ for all $t_n\to t$, and that for each $t$ some $t_n\to t$ has $f_n(t_n)\to f(t)$. Uniform convergence on compact sets gives (H1) and (H2) when $\ell$ is continuous on a closed set $T$ with $T_n\to T$, and $-\infty$ elsewhere.

Let $\varphi$ be any function on $M_n$, with level set $F_n=\{t\in T_n:\varphi(p_{n,t})=\varphi(p_n)\}$. Write $F_n\to F$ if $F$ is the set of limits of convergent sequences $t_n\in F_n$, and also the set of all limits along subsequences. Every sequence of sets in $H$ has a subsequence that converges in this sense, to a closed set.

A closed $F$ is *visible* to $\ell$ if it has a countable subset $F'$, not random, with $\sup_{F'}\ell=\sup_F\ell$ almost surely.

**Theorem 27.** Let (H1) to (H3) hold, and let $F_n\to F$ along a subsequence. Then $o\in F$, and if $F$ is visible,
$$D_\varphi\Rightarrow D(F)=2\bigl\{\sup\nolimits_H\ell-\sup\nolimits_F\ell\bigr\}$$
along it. So if (H1) to (H3) hold along a subsequence of every sequence of truths, and the limits of the level sets are visible, then
$$c^*(\varphi)=\sup\{95\%\text{ quantile of }D(F)\}$$
over all pairs $(\ell,F)$ that arise. And $D(F)\le D(\{o\})$, so a cutoff for the whole parameter vector is valid for every function.

*Proof.* Let $F'=\{t^1,t^2,\dots\}$ and choose $t_n^j\in F_n$ with $t^j_n\to t^j$.

*One probability space.* By (H3) we may replace $D_\varphi$ by the same statistic over $T_n\cap K$ and $F_n\cap K$, for a compact $K$ that contains all $o_n$, at the cost of probability $\delta$ in the limit. It is a function of $\ell_n$. The upper semicontinuous functions with the hypo-topology form a compact metrizable space. So along a further subsequence $(\ell_n,\ell_n(t_n^1),\ell_n(t_n^2),\dots)$ converges jointly in law to some $(\ell,x_1,x_2,\dots)$, and by Skorokhod's theorem we may take almost sure convergence, with maps that preserve outer probabilities (van der Vaart and Wellner, 1996, Theorem 1.10.4). Then $x_j\le\ell(t^j)$ by hypo-convergence. By (H2) the two have the same law, so they are equal almost surely. ((H2) speaks of full sequences. If $t^j$ is a limit of points of $T_n$ along the subsequence only, then (H1) forces $\ell(t^j)=-\infty$ and equality is immediate.) The same argument for $o_n$ gives $\ell(o)=0$, and $o\in F$ because $o_n\in F_n$.

*The null, from above.* Take $s_n\in F_n\cap K$ with $\ell_n(s_n)$ within $1/n$ of the supremum there, or below $-n$ if that is $-\infty$. Limit points $s$ of $s_n$ lie in $F$, and $\limsup\ell_n(s_n)\le\sup_F\ell$. By (H3) and $\ell_n(o_n)=0$, the original null supremum is the one over $F_n\cap K$, with probability at least $1-2\delta$ for large $n$.

*The null, from below.* For every $J$, $\liminf\sup_{F_n}\ell_n\ge\lim\max_{j\le J}\ell_n(t_n^j)=\max_{j\le J}\ell(t^j)$. As $J\to\infty$ this tends to $\sup_{F'}\ell=\sup_F\ell$. So the null supremum converges in probability to $\sup_F\ell$.

*The model.* The upper bound is the same with $F$ replaced by $H$. The lower bound needs no countable set, since hypo-convergence supplies a sequence for each $t$, which may be random. Also $0\le\sup_F\ell\le\sup_H\ell<\infty$, because the last supremum is attained in a compact set: if $\ell(t)>0$ for some $t\notin K$, then $\ell_n>0$ somewhere outside $K$ for large $n$, which (H3) makes unlikely. The formula for $c^*$ is [Lemma 1](limits.md#the-cutoff-and-the-limit-laws). The last claim is $o\in F$; the inequality $D_\varphi\le2\sup\ell_n$ even holds at every $n$. $\square$

Events that are not measurable are read with outer probability, in Lemma 1 too. The model needs no visibility, so the point null of the [spike example](limits.md#why-s-is-needed) is covered: the limit there is $G$, and the theorem gives the correct $10.60$.

### Visibility is automatic for walls

If $\ell$ is almost surely continuous, every $F$ is visible: take $F'$ dense in $F$. This covers all Gaussian limits. Walls do no harm either. Random peaks do.

**Example.** In the spike model let $t=n\theta$, so that $\ell(t)=t$ for $t<U$ and $\ell(U)=U+\log10$. For a constant function $F_n=F=\mathbb R$ and $D=0$. For $\varphi(\theta)=1\{n^2\theta\in\mathbb Z\}$ the null is a grid in $t$ of mesh $1/n$, so again $F_n\to\mathbb R$. But the grid misses the spike, which is far narrower, and $D\Rightarrow2\log10$. So here $(\ell,F)$ does not determine the law. Indeed $\mathbb R$ is not visible, since every countable set misses $U$.

**Lemma 2.** Let $H$ be a countable union of $\sigma$-compact sets $H_k$, and suppose that on each
$$\ell(t)=C(t)-\sum_j\kappa_j\,1\{s_j(t)>U_j\},\qquad\kappa_j\in(0,\infty],$$
where $C$ is random and continuous with values in $[-\infty,\infty)$ and the $s_j$ are continuous and not random. Suppose that near each point all but finitely many of the indicators are constant, and that each finite set of the $U_j$ has a joint density. All parts may depend on $k$. Then every closed $F$ is visible.

*Proof.* Fix $k$, let $G=F\cap H_k$ and let $F'_k$ be countable and dense in $G$. We show that almost surely every $t\in G$ is a limit of points $t'\in F'_k$ with $\liminf\ell(t')\ge\ell(t)$. Then $F'=\bigcup F'_k$ works.

Let $J$ be the finite set of $j$ with $s_j(t)=U_j$ whose indicator is not constant near $t$. Near $t$ the other indicators are constant. If there are points of $G$ arbitrarily close to $t$ with $s_j<U_j$ for all $j\in J$, then there are such points in $F'_k$ as well. There the indicators for $J$ vanish, as they do at $t$, and $C$ is continuous.

Otherwise some closed ball $B$ from a countable family contains $t$, and $U_J\in S=s_J(G\cap B)$ while no $u\in S$ is smaller than $U_J$ in every coordinate. Let $A$ be the set of such points of $S$. It is Borel, as $S$ is $\sigma$-compact and $S\setminus A$ is open in $S$. No two points of $A$ are strictly ordered in all coordinates. So each line in the direction $(1,\dots,1)$ meets $A$ at most once, and $A$ has Lebesgue measure zero by Fubini's theorem. Hence $P(U_J\in A)=0$, and there are countably many $J$ and $B$. $\square$

The joint density is needed: if $U_2=-U_1$, the walls $t\le U_1$ and $-t\le U_2$ leave only the random point $U_1$.

For one wall this says that a function has only countably many local minimum values. The sets $H_k$ are for limits with an edge inside. For the [knee](lost-knee.md#the-limit-model) take $w>0$, where $\ell$ is continuous, and $w=0$, where there is one wall.

### Finding the level sets in the limit

**Proposition 6.** Let $T_n\subset\mathbb R^d$ be convex with $T_n\to T$. Suppose that $\varphi(p_{n,t})-\varphi(p_n)$ is continuous in $t$ and that, after multiplication by constants $a_n>0$, it converges to $g$ uniformly on compact sets, in the sense that $a_n\{\varphi(p_{n,t_n})-\varphi(p_n)\}\to g(t)$ when $T_n\ni t_n\to t$. Then $F\subset\{g=0\}\cap T$ for every limit $F$. There is equality if $g$ takes both signs on $T$ near each of its zeros. For linear $g$ it is enough that it takes both signs somewhere on $T$.

*Proof.* The inclusion is clear. Let $g(t)=0$ and let $t_\pm\in T$ be close to $t$ with $g(t_-)<0<g(t_+)$. Choose $t_{n\pm}\in T_n$ with limits $t_\pm$. For large $n$ the function has opposite signs there, so it vanishes on the segment between them, which lies in $T_n$. For linear $g$ move from $t$ a little towards each of two points of $T$ where the signs differ. $\square$

When the limit $g$ exists, three things can make a function awkward: $g=0$ identically because two effects balance at a finer scale, a gradient that vanishes, and a null that only touches the model, where $g$ has a local extremum relative to $T$ at a zero. In each case $\{o\}\subset F\subset\{g=0\}\cap T$, so $D(F)$ lies between the two statistics. Any increasing transformation of $\varphi$ may be used first. For a discontinuous or rapidly oscillating function there may be no $g$. Theorem 27 still holds, but $F$ has to be found in another way.

### The gamma

Let $\lambda=n\alpha_0$ have a limit in $[0,\infty]$, which every sequence has along a subsequence. Use $\delta=\sqrt n\log(\alpha/\alpha_0)$ and for the mean $\mu$ the coordinate $x$ below. With $Z$ standard normal, $E$ standard exponential and $\lambda r\sim\Gamma(\lambda)$, independent of $Z$, the limits up to the scale of $\delta$ are

| $\lambda\to$ | $x$ | $\ell(\delta,x)=Z\delta-\frac12\delta^2+\dots$ |
|---|---|---|
| $0$ | $\lambda\log(\mu/\mu_0)$ | $-x$ if $x\ge-E$, else $-\infty$ |
| $(0,\infty)$ | $\log(\mu/\mu_0)$ | $\lambda\{h(r)-h(re^{-x})\}$ |
| $\infty$ | $\sqrt\lambda\log(\mu/\mu_0)$ | $Z'x-\frac12x^2$, with $Z'$ standard normal, independent of $Z$ |

*Proof of (H1) to (H3).* By [Step 2](gamma.md#step-2-the-likelihood-splits) $\ell_n=\{P(\alpha)-P(\alpha_0)\}+\{\lambda h(r)-n\alpha h(\bar x/\mu)\}$ with independent $W$ and $r$. Step 4 gives the first part, uniformly on bounded sets. In the second $n\alpha=\lambda\{1+O(n^{-1/2})\}$ and $h\ge0$.
For $\lambda\to0$, $-\lambda\log r\Rightarrow E$ and $\lambda h(r)=-\lambda\log r+o_P(1)$. Moreover
$$\lambda h(re^{-x/\lambda})=\lambda re^{-x/\lambda}-\lambda-\lambda\log r+x .$$
The first term is nonnegative. It tends to $0$ for $x>-E$ and to $\infty$ for $x<-E$, uniformly away from $x=-E$. This gives (H1), and (H2) because $E$ has no atoms. The other two rows are convergence on compact sets to continuous limits.
For (H3), $P$ is concave, so its expansion on a large interval makes $P(\alpha)-P(\alpha_0)$ as negative as we like outside it, while the second part is at most $\lambda h(r)=O_P(1)$. For bounded $\delta$ the second part tends to $-\infty$ as $|x|\to\infty$, by concavity in $x$. $\square$

Lemma 2 applies with one wall, so for the gamma the probability is finished for **every** function. What is left is geometry, the limit of its level sets:

| Function | Limit null | Cutoff |
|---|---|---:|
| one-to-one function of the shape | $\delta=0$ | $3.84$ |
| a fixed quantile | $\delta=0$ if $\alpha_0\to0$, else a line with $\lambda=\infty$ | $3.84$ |
| mean, scale, variance | $x=0$ if $\lambda<\infty$, else a line | $5.99$ |
| $P(X>x_0)$ at a fixed $x_0$ | $x=-c\,\delta$ with any $c\in[0,\infty]$ if $\lambda<\infty$, else a line | $6.06$, by computation |
| any function, or several at once | contains $o$ | at most $7.81$ |

- *Mean, scale, variance.* A change of $\delta$ moves $\log\alpha$ by $\delta/\sqrt n$, which is negligible in $x$ when $\lambda<\infty$. So $x=0$ and $D(F)=D_\lambda$, which is at most $\chi^2_2$ with equality in the limit $\lambda\to0$. For $\lambda=\infty$ the limit is regular, and Proposition 6 gives a line and $\chi^2_1$. This replaces Steps 3 and 5 of [the gamma chapter](gamma.md) as far as the limit is concerned.
- *Quantiles.* For $\alpha\to0$, $\log q_p=\log\theta+\{\log p+\log\Gamma(1+\alpha)\}/\alpha$ up to an exponentially small error. So $\sqrt n\,\alpha_0\log\{q_p(\alpha,\theta)/q_p(\alpha_0,\theta_0)\}\to|\log p|\,\delta$, whether $\lambda$ is bounded or not. For $\alpha_0$ bounded below we have $\lambda\to\infty$ and a linear limit in which $x$ has coefficient one. Every $D(F)$ is $\chi^2_1$.
- *Tail probabilities.* For small $\alpha$ and $x_0<\theta$ far below the scale, $P(X\le x_0)\approx(x_0/\theta)^\alpha$. Let $\alpha_0\sqrt n\log(\theta_0/x_0)\to c$ with $\lambda\to0$. The level set of $\alpha\log(\theta/x_0)$ becomes $x=-c\,\delta$. Here $P(X>x_0)\approx c/\sqrt n$. The null statistic is
$$D=\begin{cases}(Z-E/c)^2,&E<c(Z+c),\\2E-2cZ-c^2,&\text{otherwise.}\end{cases}$$
It tends to $\chi^2_2$ as $c\to0$ and to $\chi^2_1$ as $c\to\infty$. In between it is slightly worse than $\chi^2_2$: its largest cutoff is $6.060$, at $c$ about $1.06$, by quadrature.
  For $\lambda\in(0,\infty)$ the null is $x=-c'\delta$ with $c'=\lim\log(\theta_0/x_0)/\sqrt n$. If $\theta_0/x_0$ stays bounded and $\alpha_0\to0$, then $P(X>x_0)\approx\alpha E_1(x_0/\theta)$, which gives $x=0$. If $\lambda=\infty$ the null is a line through the origin. So these are all the laws. On a grid of $(\lambda,c)$ none has a cutoff above $6.060$: with $c=\lambda c'=1$ it is $5.97$ at $\lambda=.01$, $5.57$ at $.1$ and $4.45$ at $1$. That $\lambda\to0$ is the worst case is not proved.
- *Everything.* $D(\{o\})=Z^2+D_\lambda$ is at most $\chi^2_3$ in the usual stochastic order, by [Lemma 1](gamma.md#step-1-the-known-shape-statistic-is-below-chi2_2) of the gamma chapter, with equality as $\lambda\to0$. So $7.81$ is valid for every function. It cannot be lowered: a Borel function that is one-to-one on the parameter space needs it.

A fixed quantile and a tail probability at a fixed $x_0$ have the same level set at one truth, but not the same cutoff, because with $x_0$ fixed the level $p$ drifts to one. Full fits at $n=400$, $n\alpha_0=.01$ give 95 percent points $3.90$ for the median, $5.96$ for $P(X>x_0)$ with $c=1$ and $7.78$ for both parameters ([check](check_interest.py)). At this $\lambda$ the limit for the second is $5.97$.

### The engine

[engine.py](engine.py) computes $c^*(\varphi)$ from a list of limit experiments and the function $\varphi$. A limit is a Gaussian part with flat faces, plus walls or the knee of [Theorem 28](vanishing-index.md#every-function-of-the-parameters). A null is a point or a linear space through the truth, cut off by the faces. At 95 percent, to two decimals:

| Family | $3.84$ | Larger |
|---|---|---|
| normal, Weibull | mean, scale, 99% quantile, $P(X>x_0)$ | both parameters $5.99$ |
| gamma | shape, median, 99% quantile | scale, mean, variance $5.99$; $P(X>x_0)$ $6.06$; both $7.81$ |
| Lomax | index, mean, median | 99% quantile $3.86$; scale $5.99$; $P(X>x_0)$ $6.06$; both $7.81$ |
| Gompertz | $b$, mean, median | $a$ $3.85$; 99% quantile $3.86$; $P(X>x_0)$ $4.23$; both $5.99$ |
| uniform, both ends unknown | | each end, mean, quantiles $5.99$; width and both ends $9.49$ |

- *Uniform.* With the ends at $a_0+x_1w_0/n$ and $b_0-x_2w_0/n$ the limit is $\ell=x_1+x_2$ for $x_i\le E_i$, with independent exponentials. On the line $a_1x_1+a_2x_2=0$ the law is $\chi^2_2$ if $a_1a_2\le0$. Otherwise $D=2(E_2+rE_1)$, where $r\le1$ is the ratio of the smaller to the larger $|a_i|$. The width has $r=1$ and $\chi^2_4$.
- *The slanted line.* For $x=-c\,\delta$ and $t\ge c^2$ the tail has a closed form, with $\bar\Phi=1-\Phi$:
$$P(D>t)=\bar\Phi(\sqrt t)-e^{c\sqrt t+c^2/2}\,\bar\Phi(\sqrt t+c)+\bar\Phi\Bigl(\frac{t+c^2}{2c}\Bigr)+e^{-t/2}\,\Phi\Bigl(\frac{t-c^2}{2c}\Bigr).$$
- *Free knee width.* `Limit(np.eye(1), lost=(family, mu))` is the limit of [Theorem 33](lost-knee.md#every-function-of-the-parameters), with points and linear nulls. The cutoffs there, also for the curved nulls of means and tail probabilities, are in [the table](knee-cutoffs.md#every-function-of-the-parameters): $9.90$ to $9.97$ for every function.
- *Proved and numerical.* Theorems 27 and 28 and the chapters give the limits, and most single laws are exact or one-dimensional integrals. The other laws are simulated and come with a standard error. The maximum over $\lambda$, $\tau$, the place on a face and the truths is a search over a grid with some refinement, not a proof. Truths outside the grid are not looked at.
- *Refusals.* The engine stops when a gradient vanishes, when a level set touches a face, when an index can vanish and the function declares no slope there, and when a declared slope disagrees with the function.
- *A new family* is one record: a map to its parameters, the information at a face, and for a vanishing index the name of its $r_0$. That these are all its limits must be proved first.

### What it needs

- (H1) to (H3) for each limit of the family. We checked them for the gamma. For a [regular limit](#uniform-coverage-for-a-smooth-function) they are its conditions 1 to 3, so there, along a subsequence with $F_n\to F$ and $T_n\to T$, any function has $D\Rightarrow\operatorname{dist}(Z,F)^2-\operatorname{dist}(Z,T)^2$ in the coordinates where the information is the identity. This assumes a likelihood that is upper semicontinuous in the parameters. [Theorem 28](vanishing-index.md#every-function-of-the-parameters) has them for seven families whose index tends to zero, and the [Lomax](lomax.md#every-function) is done over its whole parameter space. [The recipe](recipe.md) gives conditions that are easier to check, and the families that satisfy them.
- A limit with finitely many coordinates, or at least compact balls. If (H3) fails, as for the [Student t](student-t.md) without a bound, nothing is claimed.

Compared with [Theorem 26](limits.md#the-theorem), condition (S) for each null is replaced by conditions on the family alone. The tools are standard: convergence of closed sets, and hypo-convergence in law as in Knight's manuscript, see [prior work](limits.md#prior-work).

**Prior work.** One short search, 2027-01-02. For regular limits the statement is in substance van der Vaart (1998), Theorem 16.7, together with compactness of closed sets. Takanashi ([2017](https://arxiv.org/abs/1704.02840), Proposition 13) uses the same method for convex models and nulls in a Hilbert space with a Gaussian limit: set convergence, epi-convergence and an almost sure representation. What we did not find is a version with walls and other discontinuous limits, arbitrary nulls and the visibility condition. The closest we know is Bugni, Canay and Shi ([2017](https://doi.org/10.3982/QE490)). For moment inequality models they profile over the level set of a function of the parameters, let the localized null converge in Hausdorff distance along drifting truths (Assumption A.2), and get the infimum of a functional of a continuous Gaussian process over the limit set. Their limit theorem is in a supplement we have not read. It is another statistic and has no walls, but the idea of a limit null along subsequences is theirs. Not read: Vogel ([2006](https://doi.org/10.1007/s10479-006-6172-0)) on random optimization with approximated constraint sets.
