# Student t with location, scale and degrees of freedom free

Part of [Uniform Wilks sets](README.md). [Check](check_student_t.py). Written 2027-01-02. Reviewed once by an independent AI agent, whose corrections are included.

**Status.** Proved: the theorems for $\nu\ge\nu_*$ with a fixed $\nu_*>0$, the same when only the truth is bounded below, the infinite cutoff without a lower bound, and the whole model with known location (which uses [Theorem 9](vanishing-index.md)). The correlations at the edges are computed numerically, so the constants $3.852$, $3.868$ and $4.02$ are numerical.
Simulated, with a limit law that is derived but not proved: what happens when a lower bound $b/(n-1)$ is used and the truth is near it.

**Answer.** With the density $\frac{c_\nu}\sigma\bigl(1+\frac{(x-\mu)^2}{\nu\sigma^2}\bigr)^{-(\nu+1)/2}$ and the normal law added at $\nu=\infty$:

| Model | $\mu$ | $\sigma$ | $\nu$ | SD | 95% quantile | 99% quantile |
|---|---:|---:|---:|---:|---:|---:|
| $\nu\ge1$, as in the package | 3.84 | 3.85 | 3.84 | 3.84 | 3.87 | 4.02 |
| $\nu>0$, location known | | 5.99 | 3.84 | 3.84 | 3.84 | 3.84 |
| $\nu>0$, location free | $\infty$ | $\infty$ | $\infty$ | $\infty$ | undefined | undefined |
| $\nu\ge1/(n-1)$, truth near the bound | about 8.7 | about 6.6 | 3.84 | | | |

The last row is from simulation and heuristics, the others are theorems. The package restricts $\nu\ge1$ whenever $\mu$ and $\nu$ are both estimated, and drops the restriction when $\mu$ is held. So the first two rows are its two models. Note that the package's fit with $\mu$ held is therefore not the null fit of the first row, which must keep $\nu\ge1$.

## Degrees of freedom bounded below

Use $\tau=1/\nu$, and $\theta=(\mu,\log\sigma,\tau)$ with $0\le\tau\le\tau_{\max}=1/\nu_*$. Let $q_p(\tau)$ be the standard quantile. The SD is $\sigma(1-2\tau)^{-1/2}$ for $\tau<\frac12$ and $\infty$ otherwise.

**Theorem 18 (Student, bounded below).** Fix $\nu_*>0$ and let the model be $\nu\in[\nu_*,\infty]$. Uniformly over **all** truths, as $n\to\infty$:

1. $c^*=3.84$ for $\mu$ and for $\nu$.
2. For $\sigma$, $c^*=\max\{c(\rho_0),c(\rho_{\max})\}$. Here $c(\rho)$ is the [one-face cutoff](criterion.md#case-2-one-smooth-face), and $\rho_0,\rho_{\max}$ are the correlations of the estimates of $\log\sigma$ and $\tau$ at $\tau=0$ and $\tau=\tau_{\max}$. At the normal law $\rho_0=-2/\sqrt7=-.756$ and $c(\rho_0)=3.852$.
3. For a quantile with fixed $p\ne\frac12$ the same formula holds with its own correlations.
4. For $\nu_*\le2$ the SD has $c^*=3.84$.

Everything is at most $4.23$.

| One-face cutoff $c(\rho)$ | scale | 75% | 90% | 95% | 99% | 99.9% |
|---|---:|---:|---:|---:|---:|---:|
| $\rho$ at the normal law | $-.76$ | $-.30$ | $-.26$ | $-.06$ | $.51$ | $.86$ |
| cutoff there | 3.852 | 3.841 | 3.841 | 3.841 | 3.842 | 3.887 |
| $\rho$ at the Cauchy law | $-.53$ | $-.07$ | $.56$ | $.83$ | $.96$ | $.99$ |
| cutoff there | 3.842 | 3.841 | 3.842 | 3.868 | 4.020 | 4.115 |

With $3.84$ the worst asymptotic size is $5.03$ percent for the scale and $5.5$ percent for the 99% quantile.
The **lower** bound matters more than the normal edge for high quantiles. It is an edge of the fitted model only, but the closure in $D$ must stop there too.

### Proof

Coverage does not change under a common location and scale change of the data and the parameters, so let the truths be $(0,0,\tau_n)$. That leaves the compact interval $[0,\tau_{\max}]$, and by passing to a subsequence $\tau_n\to\tau^*$. Write $s=\sigma$, $m=\mu$ for a fit and $\ell$ for its log-likelihood minus that of the truth. Constants depend only on $\nu_*$.

The true densities are bounded by some $C$, are uniformly tight, and have $E\log^2f_0\le C$. So with probability tending to one: every interval of length $2r$ holds at most $n(2Cr+\eta_n)$ observations with $\eta_n=n^{-1/2}\log n$; at least $.9n$ of them are in some fixed $[-R,R]$; and $\sum\log f_0(x_i)\ge-Cn$. Work on this event.

**Step 1. Fits stay in a compact set.** Let $0<\nu_1\le1$. For all $\nu\ge\nu_1$
$$f(x)\le C_1\,\frac{s^{\nu_1}}{(s+|x-m|)^{1+\nu_1}},\tag{1}$$
because $(1+z^2/\nu)^{(\nu+1)/2}\ge1+z^2/2$ for $\nu\ge1$ by Bernoulli's inequality, and it is at least $(1+z^2)^{(1+\nu_1)/2}$ for $\nu_1\le\nu\le1$. Here $\nu_1=\min(\nu_*,1)$.

- *Small $s$.* This is where a fit could gain by collapsing. Put $\kappa=\nu_1/(2+2\nu_1)$. Observations farther than $s^\kappa$ from $m$ have $f\le C_1s^{\nu_1/2}$, all others $f\le C_1/s$. The latter are a fraction at most $\epsilon=2Cs^\kappa+\eta_n$, for every $m$ at once. So
$$\sum\log f(x_i)\le n\log C_1-n\log\tfrac1s\{(1-\epsilon)\tfrac{\nu_1}2-\epsilon\}.$$
For $s\le s_1$ and large $n$ this is below $-Cn$, uniformly in $m$ and $\nu$.
- *Large $s$.* $f\le C_1/s$.
- *Large $|m|$ with $s_1\le s\le s_2$.* The $.9n$ observations in $[-R,R]$ each contribute at most $\log C-(1+\nu_1)\log(|m|-R)$, the others at most $\log(C_1/s_1)$.

So every fit with $\ell\ge0$ lies in a fixed compact set $K$.

**Step 2. Consistency.** On $K$ the densities are bounded by $C(1+|x|)^{-1-\nu_1}$ and are continuous in $\theta$ at each $x$, including at $\tau=0$. Different $\theta$ give different laws: the centre, the tail index and then the scale can be read off. So the Hellinger distance between $f_\theta$ and $f_{\theta'}$ is continuous on $K\times K$ and bounded below where $|\theta-\theta'|\ge\varepsilon$.
Let $U_B=\sup_{\theta\in B}f_\theta$. By dominated convergence and compactness, finitely many sets $B$ cover $K$ with $\int U_B\le1+\epsilon$. If $B$ contains a point at squared distance $\int(\sqrt f-\sqrt{f_0})^2\ge h$ from the truth, then $\int\sqrt{U_Bf_0}\le1-h/2+\sqrt\epsilon<1$ for small $\epsilon$.
By Markov's inequality for $\prod\sqrt{U_B/f_0}$, all of $B$ has $\ell<0$ except with exponentially small probability. So fits with $\ell\ge0$ are within $\varepsilon$ of the truth, with probability tending to one, uniformly in $\tau_n$. Several peaks of the likelihood do no harm.

**Step 3. Quadratic expansion.** Put $v=(x-\mu)^2/\sigma^2$ and $g(\tau,v)=\tau^{-1}\log(1+\tau v)=\int_0^v\frac{dt}{1+\tau t}$. Then
$$\log f=\log c(\tau)-\log\sigma-\tfrac12(1+\tau)\,g(\tau,v),$$
which is smooth in $\theta$ up to $\tau=0$, and $c(\tau)^{-1}=\int e^{-(1+\tau)g(\tau,z^2)/2}dz$ can be differentiated under the integral.

- If $\tau^*>0$, all derivatives up to order three on a neighbourhood are at most $C\{1+\log(1+x^2)\}$, with bounded moments of every order.
- If $\tau^*=0$, $|\partial_\tau^kg|\le k!\,v^{k+1}$, so they are at most $C(1+x^8)$. The truth has bounded moments of any fixed order once $\tau_n$ is small.

So with $u=\theta-\theta_n$, on $|u|\le\varepsilon$,
$$\ell=u^\top S_n-\tfrac12u^\top\{nI(\tau_n)+R_n(u)\}u,\qquad\sup_{|u|\le\varepsilon}|R_n(u)|\le n\{C\varepsilon+o_P(1)\},\quad n^{-1/2}S_n\Rightarrow N(0,I(\tau^*)),$$
by the law of large numbers and Lyapunov's theorem. At $\tau=0$ derivatives are one-sided and the identities for mean and information hold by continuity.

$I(\tau)$ is continuous, and nonsingular. Indeed the location score is odd and the other two are even. For $\tau>0$ the $\tau$-score contains $\log(1+\tau z^2)$ with a nonzero factor and the scale score is rational and not zero. At $\tau=0$ the block for $(\log\sigma,\tau)$ is $\begin{pmatrix}2&2\\2&7/2\end{pmatrix}$.

Take $\varepsilon$ small. Then $\ell<0$ on $M n^{-1/2}\le|u|\le\varepsilon$ with probability near one for large $M$. With Step 2, all maximizers, full and null, are within $O_P(n^{-1/2})$. So conditions 1 to 3 of [Theorem 4](interest.md#uniform-coverage-for-a-smooth-function) hold. The edges $\tau=0$ and $\tau=\tau_{\max}$ are flat in these coordinates and a fixed distance apart, so at most one is at a finite local distance.

**Step 4. Interest parameters.**

- *$\mu$.* By symmetry its estimate is uncorrelated with that of $\tau$. [Theorem 1](criterion.md#case-1-no-correction) gives $3.84$.
- *$\nu$.* The null is parallel to the edges, and Theorem 1 applies again.
- *$\sigma$ and quantiles.* The null for $\log\sigma$ is linear. For $\mu+\sigma q_p(\tau)$ the gradient is $(1,q_p,q_p')$, with $q_p$ continuously differentiable up to $\tau=0$ and first entry $1$. Both gradients are linearly independent of $(0,0,1)$. Theorem 2 gives the limiting size $\max\{P(\varphi,0),P(\chi^2_1>c)\}$ at each edge, reached by truths on the edge.
- *SD finite.* Use $(1-2\tau)/\sigma^2$, which is smooth, with $(\log\sigma,\tau)$-gradient $(-2(1-2\tau),-2)$ at $\sigma=1$. It does not vanish, not even where the variance becomes infinite. Level sets of positive values stay in $\tau<\frac12$. At $\tau=0$ it is the gradient of the log variance, whose estimate is uncorrelated with that of $\tau$ by [Proposition 5](interest.md#means-need-no-correction): $\rho=0$. Near $\tau=\frac12$ there is no edge if $\nu_*<2$. If $\nu_*=2$, the SD takes the single value $\infty$ on the edge, and [Proposition 3](criterion.md#a-quick-test-one-value-on-the-face) applies.
- *SD infinite.* The null is $\{\tau\ge\frac12\}$, locally a half-space containing the truth. So $D$ is at most the squared distance to a half-space, which is below $\chi^2_1$.

At truths away from the edges $D\Rightarrow\chi^2_1$ (for an SD, where it is finite), so nothing below $3.84$ works. $\square$

## No lower bound: the cutoff is infinite

**Theorem 19 (Student, unrestricted).** Let $n\ge3$ and let all $\nu\in(0,\infty]$ be allowed. For **every** truth and every $n$, with probability one the likelihood is unbounded, and $D=\infty$

- for $\mu$ and for $\sigma$ at their true values,
- for $\nu$ if the true value is at least $1/(n-1)$, and for the SD if it is finite.

So these Wilks sets miss the truth whatever the cutoff. For $\nu$ below $1/(n-1)$ the null likelihood is unbounded too and $D$ is undefined. The same holds for a quantile with $p\ne\frac12$, except with probability $\min(p,1-p)^n$.

*Proof.* Put $w=\sigma\sqrt\nu$ and $k_\nu=1/B(\frac12,\frac\nu2)$. Then
$$f(x)=k_\nu\,w^\nu\{w^2+(x-\mu)^2\}^{-(1+\nu)/2}.\tag{2}$$
With $\mu=x_1$ and $w\to0$ the likelihood is a positive constant times $w^{n\nu-(1+\nu)}=w^{\nu(n-1)-1}$. It tends to infinity when $\nu<1/(n-1)$. A single observation is enough; nothing needs to be tied or close. It remains to see that the nulls have finite maxima. Almost surely the observations are distinct and differ from any fixed value.

- *$\mu$ held.* Then $\log|X-\mu|$ has a log-concave density in the family. By the inequality $f\le he^{1-h|y-y_0|}$ of [Theorem 9](vanishing-index.md#proof), the log-likelihood is at most $n\log h+n-h\sum|y_i-\operatorname{med}y|$, which is bounded in $h$.
- *$\sigma$ held.* $f\le c_\nu/\sigma$ and $c_\nu$ is bounded.
- *$\nu$ held, or the SD.* If $w<d_{(2)}$, the second smallest distance to $\mu$, then by (2) the bound with $w^2+d^2$ replaced by $\max(w,d)^2$ is nondecreasing in $w$ when $\nu(n-1)\ge1$. So we may take $w\ge d_{(2)}$, which is at least half the smallest gap in the sample, and then $f\le k_\nu/w$ is bounded. This covers bounded $\nu$. For all $\nu\ge1$ at once use (1) with $\nu_1=1$: all but one observation are at least half the smallest gap from $\mu$, so the likelihood is at most a constant times $s^{-1}s^{n-1}$ for small $s$. A finite SD forces $\nu>2$.

*Quantiles.* Let $p>\frac12$, and $x_1<x_p$, the held quantile. Take $\mu=x_1$ and $\sigma=(x_p-x_1)/q_p$. As $\nu\to0$, $q_p\ge e^{c/\nu}$ with $c>0$, and $(\sigma\sqrt\nu)^\nu$ stays away from zero. So by (2) the likelihood is at least $(c'\nu)^n$ times $q_p$ and tends to infinity. This needs one observation below $x_p$, which fails with probability $(1-p)^n$. The case $p<\frac12$ is symmetric. $\square$

This is the three-parameter lognormal again, not a new kind of failure: the infinite cutoff comes from an unbounded likelihood. The dossier already records that the likelihood is unbounded, and as far as we recall Fernández and Steel (1999, *Biometrika*) warned about it for t regression with free degrees of freedom.

## How low may the bound be?

The proof shows that $1/(n-1)$ is the exact threshold: for untied samples the supremum over $\nu\ge\nu_n$ is finite if $\nu_n\ge1/(n-1)$ and infinite if $\nu_n$ is smaller. A bound that low already repairs every truth with $\nu_0$ bounded below. Truths with $\nu_0\to0$ are the subject of the next section.

**Theorem 20 (Student, moving bound).** Fit over $\nu\ge\nu_n$, where $\nu_n\ge1/(n-1)$ and $\nu_n\to0$. Uniformly over truths with $\nu_0\ge\nu_*$, for any fixed $\nu_*>0$, the smallest valid cutoffs are $3.84$ for $\mu$, $\nu$ and the SD, $3.852$ for $\sigma$, and the normal-edge values for quantiles.

*Proof.* Only Step 1 needs an addition: fits with $\nu<\nu_1$ lose by order $n$ if the constant $\nu_1$ is small. Since $B(\frac12,y)\ge1/y$, $k_\nu\le\nu/2$. Let $d_i=|x_i-\mu|$. By (2)
$$\sum\log f(x_i)\le n\log\frac{\nu_1}2+G,\qquad G=n\nu\log w-(1+\nu)\sum\log\max(w,d_i).$$
As a function of $w$, $G$ has slope $n\nu$ in $\log w$ below $d_{(1)}$ and $\nu(n-1)-1\ge0$ between $d_{(1)}$ and $d_{(2)}$. So we may take $w\ge d_{(2)}$, and then
$$G=\nu\sum\log\frac w{\max(w,d_i)}-\sum\log\max(w,d_i)\le\sum_i\log^+\frac1{\max(d_{(2)},d_i)}.$$
The smallest gap in the sample exceeds $n^{-3}$ with probability tending to one, because the density is bounded. So $d_{(2)}\ge n^{-3}/2$ for every $\mu$, and the last sum is at most
$$\int_{n^{-3}/2}^1\#\{i:d_i\le t\}\frac{dt}t\le n\int_{n^{-3}/2}^1(2Ct+\eta_n)\frac{dt}t\le C'n.$$
Hence $\sum\log f(x_i)\le n(\log\nu_1+C')$, which is below the truth's $-Cn$ for small $\nu_1$. Steps 1 to 4 apply to the remaining fits, with no lower edge near the truth. $\square$

## Truths near the bound

This section is a derivation without proof, checked by simulation. Let $n\nu_0\to\lambda$ and $\nu_n=b/(n-1)$ with $b\ge1$, $\lambda\ge b$. A bound of $1/n$ would be too low. Measure in units of $\sigma\sqrt{\nu_0}$. By (2), $n$ times the density is about $\lambda/(2\sqrt{1+u^2})$. So near the centre the observations look like $u_i=\sinh v_i$, where the $v_i$ are a Poisson process on the line with **constant** rate $\lambda/2$. The index is learned from all $n$ observations at rate $\sqrt n$, as in Theorem 9, and the rest of the likelihood tends to
$$L_\lambda(m,w)=\lambda\log w-\frac12\sum_i\log\frac{w^2+(u_i-m)^2}{1+u_i^2}.$$
$D_\mu$ and $D_\sigma$ tend to twice the difference of the supremum of $L_\lambda$ and its supremum at $m=0$ or at $w=1$.

- At $m=u_i$ and $w\to0$, $L_\lambda$ behaves like $(\lambda-1)\log w$. So the supremum is infinite for $\lambda<1$, **even with $\nu$ known**, and finite for $\lambda\ge1$. Two points at a small distance $d$ give a gain $(2-\lambda)\log(1/d)$ when $\lambda<2$, which has an exponential tail.
- This suggests that the cutoff does not grow to infinity as the bound falls, but stays finite down to the threshold and then jumps.

Limit law, 10000 samples per row and 2000 for the last two; percent rejected and 95 percent quantile. The standard error is about $.2$ for a size of 5 percent and $.1$ for a quantile, and about twice that in the last two rows. `check_student_t.py --limit` prints the table. The referee's separate search, with 40000 samples in most rows, gives $8.68$ for $\mu$ and $6.5$ to $6.7$ for $\sigma$ at $\lambda=1.0001$.

| $\lambda$ | $\mu$: 3.84 | 5.99 | quantile | $\sigma$: 3.84 | 5.99 | quantile |
|---:|---:|---:|---:|---:|---:|---:|
| 1.0001 | 24.8 | 12.3 | 8.73 | 13.3 | 6.2 | 6.62 |
| 1.2 | 23.6 | 10.8 | 8.17 | 13.3 | 5.6 | 6.30 |
| 1.5 | 20.2 | 8.7 | 7.50 | 11.2 | 4.4 | 5.69 |
| 2 | 14.1 | 5.7 | 6.33 | 8.5 | 3.0 | 4.94 |
| 3 | 10.6 | 3.8 | 5.41 | 6.3 | 2.1 | 4.21 |
| 5 | 8.1 | 2.9 | 4.78 | 5.5 | 1.8 | 4.04 |
| 12 | 6.5 | 2.1 | 4.42 | 4.7 | 1.5 | 3.73 |
| 40 | 4.9 | 1.6 | 3.81 | 4.2 | 1.4 | 3.63 |

So with the bound $\nu\ge b/(n-1)$ the cutoff for $\mu$ should be the quantile at $\lambda=b$: about $8.7$ for $b=1$, $6.3$ for $b=2$, and close to $3.84$ when $b$ is large. The value $5.99$ is **not** enough at small $b$. Here the **location** is the hard parameter.

**Full fits** of all three parameters with $\nu\ge1/(n-1)$, $n=100$, 1200 samples per row (standard error about $.6$ at 5 percent, $.3$ for a quantile). Starts are at every observation and midpoint, with widths set by the distances to other observations.

| $n\nu_0$ | $\mu$: 3.84 | 5.99 | quantile | $\sigma$: 3.84 | 5.99 | quantile |
|---:|---:|---:|---:|---:|---:|---:|
| 1.05 | 24.7 | 11.7 | 8.52 | 13.8 | 6.0 | 6.31 |
| 1.5 | 20.5 | 8.3 | 7.14 | 10.9 | 4.4 | 5.69 |
| 3 | 10.1 | 4.2 | 5.32 | 8.8 | 2.8 | 5.15 |
| 8 | 5.2 | 1.7 | 3.91 | 6.6 | 2.1 | 4.22 |

## Location known

**Theorem 21 (Student, known location).** Let $\mu$ be known and $\nu\in(0,\infty]$ free. Over the whole model the smallest valid cutoffs are $5.99$ for $\sigma$ and $3.84$ for $\nu$ and the SD. For a quantile with fixed $p\ne\frac12$ it is the one-face cutoff at the normal law, with the location held.

*Proof.* Take $\mu=0$ and $Z=\log|X|$. By (2), with $s=\log(\sigma\sqrt\nu)$ and $a=\nu$, $Z-s$ has density
$$2k_a\,e^{-ay-r_a(y)},\qquad r_a(y)=\frac{a+1}2\log(1+e^{-2y}).$$
Every sequence of truths has a subsequence with $\nu_0\to0$ or with $\nu_0\to\nu^*\in(0,\infty]$.

*$\nu_0\to0$.* The conditions of [Theorem 9](vanishing-index.md) hold: $r_a$ is convex; $r_a$ and its derivatives decay like $e^{-2y}$ on the right and grow at most linearly on the left; $|\partial_a\partial_yr_a|\le1$; $e^{-ay-r_a}\le e^{y}$ for $y<0$; and for $a>\bar a$ the largest value of the density of $\log|T_a|$ is bounded below, with a positive limit as $a\to\infty$.
Since $\log\sigma=s-\frac12\log a$, part 3 gives $5.99$ for $\sigma$, and no less. Part 2 gives $3.84$ for $\nu$. For the SD, the fitted $\nu$ is below $2$ with probability tending to one, so $D=0$.

*Quantiles as $\nu_0\to0$.* Use the notation of the proof of Theorem 9: $\beta=a/a_0$, $\lambda=na_0$, $R=M(1+1/\lambda)$, and $K$ for the statistic for $s$ with known index. Let $p>\frac12$ and $\delta=2(1-p)$. The log quantile is $s+\kappa(a)$ with $\kappa'(a)=-a^{-2}\{\log(1/\delta)+o(1)\}$, since $P(Y>y)=e^{-ay}(1+o(1))$ at $y$ of order $1/a$, with a logarithmic derivative in $a$ of $-y+o(1/a)$.
So on the null $|\beta-1|\le Ca_0|s|$ for $\beta\in I$, and other $\beta$ lose by order $n$. Since the score of $N$ at $a_0$ is $O_P(\sqrt n)$,
$$N(a)-N(a_0)\le O_P(\sqrt n)\,a_0|s|=O_P(n^{-1/2})\,\lambda|s|.$$

- *Large $|s|$.* Step 3 there gives $\ell_a(\pm R)\le-c\lambda R$, so by concavity $\ell_a(s)\le-c\lambda|s|$ for $|s|\ge R$. Such null fits are worse than the truth.
- *$|s|\le R$, $\lambda$ bounded.* The gain in $N$ is $O_P(n^{-1/2})(1+\lambda)$. By (1) there, $|\ell_a-\ell_{a_0}|\le C\lambda a_0R^2=O(a_0+1/n)$. So the null maximum is at most $N(a_0)+\frac12K+o_P(1)$.
- *$|s|\le R$, $\lambda\to\infty$.* The curvature bound in Step 4 there makes competitive null fits $s=O_P(\lambda^{-1/2})$. Then both errors are $O_P(\sqrt{a_0})$.

The same bounds at the maximizer of $\ell_{a_0}$, with $a$ solved from the null equation, give the reverse inequality. As the full maximum is $\frac12K+o_P(1)$, $D=-2N(a_0)+o_P(1)\Rightarrow\chi^2_1$.

*$\nu_0\to\nu^*>0$.* Repeat the proof above without the location. In Step 1 fits with $\nu<\nu_1$ now need no lower bound: with $\mu=0$ fixed, $G$ increases in $w$ up to $d_{(1)}=\min|x_i|$, which exceeds $n^{-3}$ with probability tending to one, and the bound follows with $d_{(1)}$ in place of $d_{(2)}$. The only edge is $\tau=0$. The gradient of $\log\{\sigma q_p(\tau)\}$ is $(1,q_p'/q_p)$, independent of the edge normal.
For $\sigma$ the cutoff needed here is $3.852<5.99$. $\square$

At the normal law the 95% and 99% quantiles have $\rho=-.08$ and $.57$, hence $3.841$ and $3.842$; the 99.9% quantile has $.88$ and needs $3.90$.

## Simulation

Full fits over $\nu\ge1$ at $n=200$, 2000 samples per row, two starts that always agreed. Percent rejected by $3.84$; the standard error is about $.5$.

| True $\nu$ | $\mu$ | $\sigma$ | $\nu$ | SD | 95% quantile | 99% quantile |
|---:|---:|---:|---:|---:|---:|---:|
| $\infty$ | 5.2 | 6.2 | 2.1 | 4.5 | 4.8 | 3.2 |
| 20 | 5.5 | 4.9 | 2.3 | 4.2 | 4.9 | 3.5 |
| 5 | 5.1 | 5.9 | 6.0 | 6.3 | 5.9 | 6.2 |
| 1 | 5.0 | 5.2 | 1.9 | | 6.5 | 6.6 |

On an edge the limit for $\nu$ is $2.5$. The remaining differences from the limits, up to about $1.5$ points either way, are finite-sample effects that the theorem does not control.
With known location, $n=20$ and $n\nu_0=.5$, the scale is rejected $9.8$ percent of the time by $3.84$ and $3.7$ percent by $5.99$.

## Open

- A proof of the limit law $L_\lambda$, and of a finite uniform cutoff for $\nu\ge b/(n-1)$. The hard part is compactness: with a free location the likelihood has a peak at every cluster of points, and the counting in [Theorem 10](lost-knee.md#a-finite-cutoff) has to include them.
- Truths with $\nu_0\to0$ and $n\nu_0\to\infty$. The table suggests that they are regular.
- Finite-$n$ worst coverage for $\nu\ge1$.
- Skew t, where the normal edge is singular at zero slant.
