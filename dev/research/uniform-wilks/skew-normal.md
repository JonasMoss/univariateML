# Skew normal

Part of [Uniform Wilks sets](README.md). [Check](check_skew_normal.py). Written 2027-01-02. Reviewed once by an independent AI agent, whose corrections are included. [Every function of the parameters](#every-function-of-the-parameters) and [Two-piece families](#two-piece-families) are not yet reviewed.

**Status.** All limit laws of Theorems 15 and 16, and the cutoffs for the scale, the mean and the SD, are proved for the whole closed parameter space. The cutoffs for the location and the slant are proved to equal the worst quantile of an explicit Poisson limit.
Their numerical values are simulated. That the location needs more than $5.99$ is proved. That the slant needs more than $3.84$ is simulated.

The density is $\frac2\omega\phi(z)\Phi(\alpha z)$ with $z=(x-\xi)/\omega$. All three parameters are free, and the closure adds the two half-normals $\alpha=\pm\infty$.

| Parameter | Near the normal | Near the half-normal | $c^*$ | Plan's guess |
|---|---:|---:|---:|---|
| location $\xi$ | 3.84 | about 6.5 | about 6.5, proved $>5.99$ | 3.84: refuted |
| slant $\alpha$, or the skewness | 3.84 | about 7.0 | about 7.0 | 3.84: refuted |
| scale $\omega$ | **5.14** | 3.84 | **5.14** | 5.14: confirmed |
| mean | 3.84 | 3.84 | **3.84** | |
| SD | 3.84 | 3.84 | **3.84** | |

The guesses were made for zero slant and are right there. The singular point is harmless for $\xi$ and $\alpha$. What hurts them is the other end, where the support changes: there the model is locally the ex-Gaussian of [the lost knee](lost-knee.md).
For $\omega$ it is the reverse. Its worst case is a fixed truth, the normal distribution, where $3.84$ covers $90.2$ percent.

Notation: $b=\sqrt{2/\pi}$, $k=(4-\pi)/2$, $\psi=-\log\Phi$, $\lambda=\phi/\Phi=-\psi'$, $\delta=\alpha/\sqrt{1+\alpha^2}$. Every $D$ is a likelihood ratio over the closure.

## Results

**Theorem 15 (slant bounded).** Let the true slants tend to a finite $\alpha_*$, at any rate.

1. For $\xi$, $\alpha$, the mean, the SD and the skewness, $D\to\chi^2_1$.
2. For $\omega$, pass to a subsequence along which $\sqrt n\,b^2\alpha_n^2/2\to\tau\in[0,\infty]$. If $\tau<\infty$, then
$$D_\omega\to Z_1^2+(Z_2-\sqrt2\,\tau)_+^2,\qquad Z_1,Z_2\text{ independent standard normal}.$$
If $\tau=\infty$, the limit is $\chi^2_1$, or $\min\{Z^2,(Z+\ell)^2\}$ for some $\ell\ge0$ when $\sqrt n\,|\alpha_n|^3$ stays bounded.
3. So $\limsup P(D_\omega>c)\le\frac12P(\chi^2_1>c)+\frac12P(\chi^2_2>c)$, with equality at every normal truth. At 95 percent this gives $5.138$, and $3.84$ has size $9.83$ percent.

The critical rate is $\alpha_n\sim n^{-1/4}$. At $n^{-1/6}$, where the slant itself becomes detectable, all is $\chi^2_1$ or smaller.

**Theorem 16 (slant to infinity).** Let $|\alpha_n|\to\infty$, possibly $\alpha_n=\pm\infty$, and $\mu_n=nb/|\alpha_n|\to\mu\in[0,\infty]$.

1. For $\omega$, the mean and the SD, $D\to\chi^2_1$.
2. For finite $\mu$ let $V_i$ be a Poisson process with intensity $\Phi(v/\mu)$ on the line, or $1\{v>0\}$ if $\mu=0$, and
$$M(S,W)=S-\sum_i\psi\Bigl(\frac{V_i-S}W\Bigr),\quad W\ge0,\qquad\text{with }\psi(y/0)=0\text{ for }y\ge0,\ \infty\text{ for }y<0.$$
Then
$$D_\xi\to2\{\sup M-\sup_WM(0,W)\},\qquad D_\alpha\to2\{\sup M-\sup_SM(S,\mu)\}.$$
3. For $\mu=\infty$ both tend to $\chi^2_1$.

With $v=\mu u$ these are the laws $\Lambda^s_\mu$ and $\Lambda^w_\mu$ of the [lost knee](lost-knee.md#the-limit-model-is-right) with $r=-\log\Phi$, its ex-Gaussian row. The transition at the edge of a half-normal has width $\omega/\alpha$, and $\mu$ is about the number of observations in it.

**Corollary (cutoffs).** Let $q_\xi$ and $q_\alpha$ be the suprema over $\mu\in[0,\infty]$ of the 95 percent quantiles of the two laws. Both are finite. Over the whole closed model the smallest uniformly valid cutoffs are $5.138$ for $\omega$ and $3.84$ for the mean and the SD. For $\xi$ every cutoff above $q_\xi$ is valid and none below it, and the same holds for $\alpha$ with $q_\alpha$. Moreover $q_\xi>5.99$.

*Proof.* $D$ is invariant under affine maps, including reflection, so only $\alpha_n$ matters. Every sequence of slants has a subsequence covered by one of the two theorems. This gives $5.138$ and $3.84$, as the limit laws have no atom at positive values there.

For $\xi$ take $c>q_\xi$. Along every such subsequence $\limsup P(D_\xi>c)\le P(\Lambda\ge c)\le.05$. Since $q_\xi\ge3.84$, this covers bounded slants too. For $c<q_\xi$ some $\mu$ has $P(\Lambda_\mu>c)>.05$, and truths with $\mu_n\to\mu$ give a limiting size above 5 percent. The same holds for $\alpha$.

*Finite.* If the quantiles at some $\mu_m\to\mu$ were unbounded, choose $n_m$ so large that the law of $D$ at $\mu_m$ is within $1/m$ of its limit. Then $D$ would not be tight along this sequence, although it converges to a finite variable by the theorem.

*More than 5.99.* Take $\mu=0$, the half-normal itself. Then $M(0,W)\le0=M(0,0)$. With $S=V_{(1)}+d$ one finds $\sup M=V_{(1)}+G$, where $G\ge0$ is the maximal gain of a smooth edge over the sharp one. It depends only on the spacings after $V_{(1)}$, so it is independent of $V_{(1)}\sim\mathrm{Exp}(1)$. So
$$D_\xi\to2V_{(1)}+2G,\qquad P(2V_{(1)}+2G>c)=E\,e^{-(c/2-G)_+}>e^{-c/2},$$
because $P(G>0)\ge.0056$ by the [proof at the half-normal](../evaluations/2026-12-13-sn-half.md#5-the-exact-limiting-face-probability). $\square$

So at a half-normal truth $3.84$ has size at least $14.7$ percent for the location. There $D_\alpha\to2G$, which is zero with probability about $.967$.

## Proof: consistency

**Lemma.** Let $\xi_0=0$, $\omega_0=1$ and $\alpha_n\to\alpha_*\in[0,\infty]$. All parameters with likelihood at least that of the truth lie, with probability tending to one, in any given neighbourhood of $(0,1,\alpha_*)$.

*Proof.* Since $\Phi\le1$, the mean log-likelihood at $(\xi,\omega,\alpha)$ is at most $\log(2\phi(0)/\omega)-\{s_x^2+(\bar x-\xi)^2\}/(2\omega^2)$, with $s_x^2$ the sample variance. The sample moments converge. So does the mean log-likelihood of the truth, to $E\log f_*(X)$: the terms $\psi(\alpha_nX)$ have bounded second moments, and mean $O(1/\alpha_n)$ if $\alpha_*=\infty$. Hence the competitors have $\xi$ and $\log\omega$ bounded, and with $\alpha\in[-\infty,\infty]$ they lie in a compact set.

On it $\log f_\theta(x)$ is bounded above and upper semicontinuous in $(x,\theta)$, with the larger value at the edge of a half-normal. The empirical laws converge weakly. So along any convergent subsequence $\theta_n\to\theta$ of competitors, the limit superior of the mean log-likelihood is at most $E\log f_\theta(X)$. It must be at least $E\log f_*(X)$. So $f_\theta=f_*$. The skewness is strictly increasing in $\alpha$ on $[-\infty,\infty]$, so $\theta=(0,1,\alpha_*)$. $\square$

## Proof: bounded slant

**The chart.** Use the mean $m$, the SD $s$ and the skewness $\gamma=kt^3$, where
$$t=\frac{b\delta}{\sqrt{1-b^2\delta^2}},\qquad\xi=m-st,\qquad\omega=s\sqrt{1+t^2}.$$
This is the centred parametrization of Azzalini. Put $y=(x-m)/s$ and let $L(y,t)$ be the log density ratio to the normal with the same $m$ and $s$. It is smooth, and ([calculation](../evaluations/2026-12-01-sn-singular-report.md))
$$L(y,t)=\tfrac k6t^3(y^3-3y)+O(t^4).$$
So $L_t$ vanishes to second order at $t=0$, and $\partial_\gamma L=L_t/(3kt^2)$ extends to a smooth function of $(y,t)$. Let $\Psi(x;m,s,t)$ be the score for $\theta=(m,s,\gamma)$. It is smooth in $(x,m,s,t)$, and all its derivatives are bounded by polynomials in $x$, locally uniformly.

*The information $I(\theta)$ is nonsingular.* At $m=0$, $s=1$, $t=0$ the scores are $y$, $y^2-1$ and $(y^3-3y)/6$, so $I=\operatorname{diag}(1,2,\frac16)$. For $t\ne0$ the map to $(\xi,\omega,\alpha)$ is a local diffeomorphism. There the scores are, up to factors, $z-\alpha\lambda(\alpha z)$, $z^2-1-\alpha z\lambda(\alpha z)$ and $z\lambda(\alpha z)$. If a combination vanishes, let $\alpha z\to\infty$, where $\lambda\to0$ faster than any power: the first two coefficients are zero, and then the third.

**Uniform expansion.** By invariance let $m_n=0$, $s_n=1$, with $\theta_n\to\theta_*$ and $\theta=\theta_n+h$. Let $\nu_n=\sqrt n(P_n-P_{\theta_n})$. Then
$$\ell_n(\theta)-\ell_n(\theta_n)=\sqrt n\,h^\top\nu_n\Psi_{\theta_n}-\tfrac n2h^\top I(\theta_n)h+o_P(1)\,(\sqrt n|h|+n|h|^2),\tag{1}$$
uniformly over $|h|\le\varepsilon_n$, for every $\varepsilon_n\to0$.

- *Mean.* Since $E_\theta\Psi_\theta=0$, $E_{\theta_n}\Psi_\theta=-\int\Psi_\theta(f_\theta-f_{\theta_n})dx=-\int_0^1\!\int\Psi_\theta\,h^\top\Psi_{\theta_n+uh}f_{\theta_n+uh}\,dx\,du=-I(\theta_n)h+o(|h|)$, by continuity and a Gaussian envelope. Integrate along the segment.
- *Fluctuation.* The remainder is $\sqrt n\int_0^1h^\top\nu_n(\Psi_{\theta_n+uh}-\Psi_{\theta_n})du$. On a small box $B$ in the coordinates $\beta=(m,s,t)$, Sobolev's inequality in dimension 3 gives
$$E\sup_B|\nu_n\partial_\beta\Psi|^2\le C\sum_{|j|\le2}\int_BE|\nu_n\partial^j_\beta\partial_\beta\Psi|^2d\beta\le C.$$
So $|\nu_n(\Psi_\theta-\Psi_{\theta_n})|=O_P(1)|\beta-\beta_n|=O_P(|h|^{1/3})$, uniformly.

By the lemma, competitors have $h\to0$. Then (1) and $I>0$ give $\sqrt n\,h=O_P(1)$ for all of them. Every null set contains the truth, so its maximizers are competitors too. If the null sets $\sqrt n(\Theta_0-\theta_n)$ converge on compacts to a closed set $H$, then
$$D\Rightarrow\inf_{h\in H}(h-Z)^\top I(\theta_*)(h-Z),\qquad Z\sim N(0,I(\theta_*)^{-1}).\tag{2}$$
Write $h=(h_1,h_2,h_3)$ for the local mean, SD and skewness, now multiplied by $\sqrt n$.

**Regular cases.** If $\alpha_*\ne0$ every parameter in the theorem is a smooth function of $\theta$ near $\theta_*$ with nonzero gradient, so $H$ is a hyperplane and (2) is $\chi^2_1$. From here let $t_n\to0$. For the mean and the SD, $H$ is a hyperplane. The slant and the skewness are monotone functions of $\gamma$ alone, so $H=\{h_3=0\}$.

**The location.** On the null $m-st=-t_n$. For bounded $h_1,h_2$ this gives $t-t_n=O(n^{-1/2})$, hence
$$h_3=\sqrt n\,k(t^3-t_n^3)=\sqrt n\,k(t-t_n)(t^2+tt_n+t_n^2)=O(t_n^2+n^{-1})\to0.$$
The null is a graph over all bounded $(h_1,h_2)$. So again $H=\{h_3=0\}$. Although $\hat\xi$ has rate $n^{-1/6}$, the null is asymptotically that of the slant.

**The scale.** On the null $1+t^2=(1+t_n^2)(1+h_2/\sqrt n)^{-2}$, so for bounded $h_2$
$$t^2=t_n^2-\frac{2h_2(1+t_n^2)}{\sqrt n}+O(1/n).\tag{3}$$
The right side must be nonnegative. Let $\sqrt n\,t_n^2/2\to\tau$. This agrees with the theorem because $t_n/(b\alpha_n)\to1$.

- $\tau<\infty$: then $t=O(n^{-1/4})$ and $h_3=O(\sqrt n\,n^{-3/4})\to0$. By (3) every $h_2<\tau$ is attained and none above $\tau$ in the limit. So $H=\{h_3=0,\ h_2\le\tau\}$. With information $(2,\frac16)$ for $(h_2,h_3)$, (2) is $Z_1^2+(Z_2-\sqrt2\,\tau)_+^2$.
- $\tau=\infty$, say $t_n>0$: then $t^2-t_n^2=O(n^{-1/2})=o(t_n^2)$. On the branch $t>0$, $h_3=\sqrt n\,k(t^3-t_n^3)=O(t_n)\to0$. On the branch $t<0$, $h_3=-2k\sqrt n\,t_n^3+o(1)$. So $H$ is $\{h_3=0\}$, with the parallel plane $h_3=-2\lim k\sqrt n\,t_n^3$ added if that limit is finite. An added plane can only lower $D$.

The tail of the first limit is largest at $\tau=0$, where it is $\frac12\chi^2_1+\frac12\chi^2_2$. This proves the first theorem. $\square$

**In words.** Near the normal $\omega\approx s(1+t^2/2)$. Holding $\omega$ at the SD of a normal truth forces $s\le\omega$ and $t$ nearly $0$: the null loses one dimension and, half of the time, a second.

## Proof: slant to infinity

Let $\xi_0=0$, $\omega_0=1$, $\alpha_n>0$, and $w=\omega/\alpha\ge0$ with true value $w_0=1/\alpha_n$. By the lemma all competitors have $\xi\to0$, $w\to0$, $\omega\to1$. Relative to the truth the log-likelihood is $\mathcal G+\mathcal K$,
$$\mathcal G=-n\log\omega-\sum\frac{(X_i-\xi)^2}{2\omega^2}+\sum\frac{X_i^2}2,\qquad\mathcal K=-\sum\psi\Bigl(\frac{X_i-\xi}w\Bigr)+\sum\psi\Bigl(\frac{X_i}{w_0}\Bigr).$$
Put $R=n^{-1}\sum X_i^2$ and $\omega=1+q/\sqrt n$. Here $X_i^2$ has the $\chi^2_1$ law exactly, for every slant, and $EX=b\delta\to b$. Splitting off $\xi$,
$$\mathcal G=\Bigl\{-n\log\omega+\frac{nR}2(1-\omega^{-2})\Bigr\}+nb\,\xi\,(1+o_P(1)),\tag{4}$$
uniformly over competitors. The bracket has maximum $\frac12G_n^2+o_P(1)$ with $G_n=\sqrt{n/2}\,(R-1)\to N(0,1)$.

**Step 1. Competitors stay at the edge.** Let $v=\max\{w_0,1/(nb)\}$ and $\rho=nbv=\max\{\mu_n,1\}$. Then $|\xi|+w=O_P(v)$ for all competitors.

Write $|\xi|+w=vh$, $\xi=vhr$ and $w=vhp$, so $|r|+p=1$. Suppose $h\to\infty$ along competitors, with probability bounded below. By the lemma $vh\to0$.

- *Counts.* Let $F(x)=P(0<X\le x)=bx\{1+O(x^2)+O(w_0/x)\}$, with $F_n$ its empirical version. Then $F_n/F$ is a reverse martingale in $x$, so $P(\sup_{x\ge x_0}|F_n/F-1|>\eta)\le\{\eta^2nF(x_0)\}^{-1}$ by Doob. Hence for fixed $0\le x_1<x_2$ the number of $X_i/(vh)$ in $(x_1,x_2]$ is $\rho h(x_2-x_1)(1+o_P(1))$, whatever the random $h$.
- *Loss.* $\psi$ is decreasing. Lower Riemann sums of $\min(\psi,A)$ over a fine grid on $[0,A]$, with $A$ large, therefore bound the first sum in $\mathcal K$ from below by $\rho h\{J_A(r)-o_P(1)\}$, uniformly in $r$. Here $J_A$ is continuous and increases to $J(r)=\int_0^\infty\psi((x-r)/p)dx$ as $A\to\infty$. The second sum has mean $n\int2\phi(x)\,(\Phi\psi)(x/w_0)dx\le C\mu_n\le C\rho$.
- *Balance.* With (4) the log-likelihood ratio is at most $\rho h\{r-J_A(r)+o_P(1)\}+O_P(\rho)$.
- *$J(r)>r$ on $|r|\le1$.* This is clear for $r\le0$: $J>0$ if $r>-1$ and $J(-1)=0$. At $r=1$, $J=\infty$. For $0<r<1$ use $\psi=-\log\Phi>1-\Phi$: $J(r)>E(r+pZ)_+\ge r$.

By compactness and Dini's theorem $\max_r(r-J_A)<0$ for large $A$. So the ratio is negative, a contradiction.

**Step 2. Finite $\mu$.** Use units $1/(nb)$: $V_i=nbX_i$, $S=nb\,\xi$, $W=nb\,w$. The true width is $\mu_n$. By Step 1 and (4) it is enough to take $|S|+W\le K$ and $|q|\le K$.

- *Points.* The $V_i$ below a level $T$ form a binomial process with intensity $b^{-1}2\phi(v/(nb))\Phi(v/\mu_n)$, which tends to $\Phi(v/\mu)$ in $L^1(-\infty,T]$, since $2\phi(0)=b$. So they can be coupled to equal the Poisson points there with probability tending to one. The terms from $V_i>T$ have a uniform total mean that tends to $0$ as $T\to\infty$.
- *Criterion.* So the ratio is $\{\text{bracket in (4)}\}+M(S,W)-M(0,\mu)+o_P(1)$, uniformly where it is at least $-1$. The true knee term tends to $-M(0,\mu)$. For $\mu=0$ it has mean $O(\mu_n)$.
- *Full maximum.* $\frac12G_n^2+\sup M-M(0,\mu)$, up to $o_P(1)$. The supremum over all $(S,W)$ is finite and reached in a compact set, because the argument of Step 1 applies to the Poisson points as well.
- *Location held.* This is $S=0$ with $W$ and $\omega$ free, which gives $\sup_WM(0,W)$.
- *Slant held.* Then $W=\omega\mu_n\to\mu$ uniformly. For $\mu>0$, $M$ is continuous in $W$ there, uniformly in $S$. For $\mu=0$, $M$ is upper semicontinuous, so the limit superior is at most $\sup_SM(S,0)=V_{(1)}$. The choice $S=V_{(1)}-\varepsilon$ gives at least $V_{(1)}-\varepsilon$.
- *Scale held.* This removes $\frac12G_n^2$ only, so $D_\omega=G_n^2+o_P(1)$.
- *Mean held.* The mean is $\xi+b\omega\delta$ with $\delta=(1+w^2/\omega^2)^{-1/2}=1-O(n^{-2})$. So holding it forces $\omega-1=O(1/n)$, that is $q\to0$, for every $(S,W)$: the same as holding $\omega$. The SD $\omega\sqrt{1-b^2\delta^2}$ works in the same way.

**Step 3. $\mu=\infty$.** Now $v=w_0$. Put $U_i=X_i/w_0$, $\sigma=\xi/w_0$ and $\kappa=w/w_0$, with $|\sigma|+\kappa\le K$.

- *Consistency.* The points $U_i$, counted with weight $1/\mu_n$, converge to $\Phi(u)du$ on compacts, in probability. By monotonicity in $u$ and truncation as in Step 1, the ratio divided by $\mu_n$ is, uniformly off any neighbourhood of $(0,1)$, at most $o_P(1)$ plus
$$g=\sigma-\int\Bigl\{\psi\Bigl(\frac{u-\sigma}\kappa\Bigr)-\psi(u)\Bigr\}\Phi(u)du=-\int\Bigl\{\Phi_*-\Phi-\Phi\log\frac{\Phi_*}\Phi\Bigr\}du,\qquad\Phi_*(u)=\Phi\Bigl(\frac{u-\sigma}\kappa\Bigr).$$
Here $\int(\Phi_*-\Phi)du=-\sigma$. So $g<0$ except at $(0,1)$, it is upper semicontinuous, and it is $-\infty$ at $\kappa=0$. Hence competitors have $(\sigma,\kappa)\to(0,1)$.
- *Expansion.* Near $(0,1)$ everything is smooth. The second derivatives of the ratio divided by $\mu_n$ converge uniformly to those of $g$. At the truth $-g''=J_0=\int\lambda(u)^2\binom1u\binom1u^{\!\top}\Phi(u)du$, which is nonsingular.
  The score for $(\sigma,\kappa)$ at the truth is the sum of $w_0X_i-\lambda(U_i)$ and $-U_i\lambda(U_i)$, with mean exactly zero. Divided by $\sqrt{\mu_n}$ it tends to $N(0,J_0)$: the fourth moments give Lindeberg's condition, and the part $w_0X_i$ has variance $nw_0^2/\mu_n\to0$. Its correlation with $G_n$ is $O(\sqrt{w_0})\to0$. The cross term between $q$ and $\sigma$ is $O(\sqrt nw_0|q\sigma|)=O(\sqrt{w_0})\,|q|\sqrt{\mu_n}|\sigma|$.

So the ratio is a quadratic form in $(q,\sqrt{\mu_n}\,\sigma,\sqrt{\mu_n}(\kappa-1))$ plus a linear term, up to a relative $o_P(1)$, and these coordinates are $O_P(1)$ for competitors.
The nulls become hyperplanes. Location: $\sigma=0$. Scale: $q=0$. Slant: $\kappa=\omega$, that is $\sqrt{\mu_n}(\kappa-1)=\sqrt{\mu_n/n}\,q\to0$. Mean: $\sqrt n\,\xi=\sqrt n\,w_0\sigma=O(\sqrt{w_0})$ and $\sqrt n$ times the change of $\delta$ is $O(w_0^{3/2})$, so $q\to0$. The same holds for the SD. Each $D$ tends to $\chi^2_1$. $\square$

## Simulation

Each entry gives the size in percent of $3.84$ and of $5.99$, and the 95 percent quantile. The rows with $\mu$ simulate the Poisson limit, 2000 samples. The rows with $n$ maximize the full likelihood over the closure, 1000 samples. The standard error is about $.7$ for a size of 5 percent and about $.2$ for a quantile.

| Truth | $\xi$ | $\alpha$ | $\omega$ | mean | SD |
|---|---:|---:|---:|---:|---:|
| limit, $\mu=0$ | 15.2, 5.7, 6.28 | .2, .1, 0 | | | |
| limit, $\mu=2$ | 19.4, 6.5, 6.45 | 10.4, .3, 4.27 | | | |
| limit, $\mu=5$ | 17.6, 6.2, 6.45 | 22.9, 6.6, 6.18 | | | |
| limit, $\mu=8$ | 13.1, 4.7, 5.88 | 17.0, 7.6, 7.00 | | | |
| $n=100$, $\alpha=\infty$ ($\mu=0$) | 14.4, 5.1, 6.02 | .1, 0, 0 | 6.3, 1.6, 4.14 | 6.4, 1.5, 4.14 | 6.4, 1.6, 4.14 |
| $n=100$, $\alpha=16$ ($\mu=5$) | 17.9, 6.4, 6.40 | 25.1, 8.4, 6.71 | 4.5, 1.2, 3.73 | 4.9, 1.7, 3.76 | 5.1, 1.3, 3.85 |
| $n=100$, $\alpha=10$ ($\mu=8$) | 14.6, 5.5, 6.27 | 16.4, 7.1, 6.85 | 5.7, 1.3, 4.12 | 5.3, 1.3, 3.90 | 5.8, 1.4, 4.09 |
| $n=20$, normal | 24.1, 9.1, 6.89 | 23.8, 9.2, 6.88 | 23.0, 9.3, 7.09 | 6.4, 2.7, 4.22 | 4.3, 1.3, 3.58 |
| $n=100$, normal | 5.7, 1.1, 4.00 | 5.8, 1.1, 3.99 | 9.0, 2.5, 4.78 | 4.6, 1.5, 3.59 | 4.5, 1.0, 3.42 |
| $n=1000$, normal | 4.8, 1.2, 3.72 | | 8.6, 2.3, 4.75 | | |
| limit, normal | 5.0, 1.4, 3.84 | 5.0, 1.4, 3.84 | 9.8, 3.2, 5.14 | 5.0, 1.4, 3.84 | 5.0, 1.4, 3.84 |

A longer run of the same Poisson simulation (`check_skew_normal.py --long`, about 20 core minutes), with 15000 samples per value of $\mu$, gives the quantiles

| $\mu$ | 0 | 0.5 | 1 | 1.5 | 2 | 3 | 4 | 5 | 6 | 7 | 8 | 9 | 10 |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| location | 6.04 | 6.20 | 6.14 | 6.36 | 6.32 | 6.45 | 6.33 | 6.51 | 6.31 | 6.15 | 6.17 | 6.08 | 5.83 |
| slant | 0 | 1.72 | 2.82 | 3.63 | 4.29 | 5.29 | 5.98 | 6.54 | 6.83 | 6.88 | 6.92 | 6.87 | 6.78 |

with a 95 percent error of about $\pm.15$. At $\mu=0$ the proof gives a value above $5.99$. This is where the values $6.5$ and $7.0$ in the first table come from. They agree with [the ex-Gaussian rows](lost-knee.md#simulation), which were computed by different code.

- **The bad slants are ordinary ones.** At $n=100$, $\mu$ between 2 and 10 means a slant between 8 and 40.
- **Small samples are worse than the limit.** At $n=20$ and a normal truth $3.84$ has size about $23$ percent for $\xi$, $\alpha$ and $\omega$, and even the cutoffs of this chapter are too small there or nearly so: half-normal fits still compete. At $n=100$ this is gone.
- **The scale at a normal truth** comes close to its limit: the quantile is $4.8$ at $n=100$ and $n=1000$, within error of $5.14$ or slightly below. It is well above $3.84$.
- **The mean and the SD behave** already at $n=100$.

## Every function of the parameters

Written 2027-01-02, not yet reviewed. This section checks (H1) to (H3) of [Theorem 27](interest.md#any-function-one-limit-per-family) for the whole skew normal. So every function has limit laws that are read off from its level sets.

**Answer.** The skew normal has two kinds of limit: a Gaussian one in the chart (mean, SD, skewness), and the process of the [lost knee type](lost-knee.md#every-function-of-the-parameters) with $r=-\log\Phi$ and $\kappa=0$. The knee does not need an exponential bulk. Any bulk that jumps up at its edge will do, and the same theorem serves the two-piece families.

### A smooth edge on any bulk

Near the limit let the members be
$$f_\theta(x)=C_\theta\,g_\eta(x-s)\,e^{-r_\eta((x-s)/w)},\qquad\theta=(s,w,\eta),\ w\ge0,\ \eta\in\Theta_n\subset\mathbb R^d,$$
where $f_\theta=g_\eta(x-s)1\{x>s\}$ for $w=0$, and $\int_0^\infty g_\eta=1$. By a shift the truths are $(0,w_n,\eta_n)\to(0,0,\eta_*)$. The sets $\Theta_n$ are as in the [regular type](recipe.md#the-regular-type), with $\sqrt n(\Theta_n-\eta_n)\to T$. All conditions are for $\eta$ near $\eta_*$.

- **(K1) Edge.** $r_\eta\ge0$ is nonincreasing and tends to $0$ at $+\infty$. Let $\bar r=\sup_\eta r_\eta$ and $\bar H=\sup_\eta e^{-r_\eta}$. Then $\int_0^\infty\bar r<\infty$ and $\int_{-\infty}^0\bar H(1+\bar r^2)<\infty$.
- **(K2) Smooth edge.** $R_\eta=e^{-r_\eta/2}$ is locally absolutely continuous in $y$ and Lipschitz in $\eta$. Its derivatives are continuous in $(y,\eta)$ for almost every $y$. The suprema of $(1+|y|)|\partial_yR_\eta(ay+m)|$ and $|\partial_\eta R_\eta(ay+m)|$ over $\eta$ and over $(a,m)$ near $(1,0)$ are square integrable.
- **(K3) Bulk.** $g_\eta>0$ is defined on $\mathbb R$, jointly continuous near $x=0$, and bounded on $x<0$. The roots $\sqrt{g_\eta(x-s)}$ satisfy (A1) in $(s,\eta)$ for $x>0$, and for $x<0$ with a bounded envelope. The information $I$ for $\eta$ in the sharp law $g_\eta1\{x>0\}$ is nonsingular at $\eta_*$.
- **(K4) Far fits lose**, as in [(A3)](recipe.md#the-regular-type).

Put $r=r_{\eta_*}$, $\kappa=\int\{1_{y>0}-e^{-r(y)}\}dy$, $N=ng_{\eta_n}(0)$, $\mu_n=Nw_n$, $\delta=\sqrt n(\eta-\eta_n)$, $S=Ns$ and $W=Nw$.

**Theorem 40 (smooth edge type).** Let (K1) to (K4) hold and $\mu_n\to\mu\in[0,\infty]$. Then (H1) to (H3) hold and every closed set is visible. The limits are as follows, with $\Delta\sim N(0,I)$ independent of the rest.

1. *$\mu<\infty$.* $\ell=\Delta\cdot\delta-\frac12\delta^\top I\delta+\ell_*(S,W)-\ell_*(0,\mu)$ on $T\times\mathbb R\times[0,\infty)$, with $\ell_*(S,W)=S+\kappa W-\sum_ir\{(U_i-S)/W\}$ and Poisson points $U_i$ of intensity $e^{-r(u/\mu)}$. At $\mu=0$ and at $W=0$ the edge is a wall, as in [Theorem 33](lost-knee.md#every-function-of-the-parameters).
2. *$\mu=\infty$.* $\ell=\Delta\cdot\delta-\frac12\delta^\top I\delta+\Delta'\cdot v-\frac12v^\top J_0v$ on $T\times\mathbb R^2$, with $v=\sqrt{\mu_n}(s/w_n,w/w_n-1)$, $\Delta'\sim N(0,J_0)$ and $J_0=\int r'(u)^2\binom1u\binom1u^{\!\top}e^{-r}du$.

So the process of the edge is that of Theorem 33, and the bulk only adds a regular part.

*Proof.* Write $H_\eta=e^{-r_\eta}$, $q_\theta=C_\theta g_\eta(x-s)$, $q_0$ for its value at the truth, and $H_0(x)=H_{\eta_n}(x/w_n)$. By (K4) let $\theta$ be near the truth. Then $\ell_n=A+K$ with
$$A=\sum\log\frac{q_\theta}{q_0}(X_i),\qquad K=-\sum r_\eta\Bigl(\frac{X_i-s}w\Bigr)+\sum r_{\eta_n}\Bigl(\frac{X_i}{w_n}\Bigr).$$

*Step 1, the bulk.* As $f_\theta$ has mass one, (K1) and the continuity at $0$ give $C_\theta=1+\kappa_\eta g_\eta(0)w+o(w)$. Here $\kappa_\eta$ is $\kappa$ for $r_\eta$, and $\kappa_\eta\to\kappa$. In the same way $\int q_\theta H_0=1+g_{\eta_n}(0)\{s+\kappa(w-w_n)\}+o(|s|+w+w_n)$. Let $Y_i=2\{\sqrt{q_\theta/q_0}(X_i)-1\}$, so $A\le\sum Y_i$ and
$$EY_i=\int(q_\theta-q_0)H_0-\int(\sqrt{q_\theta}-\sqrt{q_0})^2H_0 .$$
The roots are Lipschitz in $\theta$ with an envelope that is square integrable against $H_0$. So the bound (2) in [Theorem 30](recipe.md#the-regular-type) holds, and a sum over shells bounds the centred sums by $\epsilon n(|\eta-\eta_n|^2+s^2+(w-w_n)^2)+O_P(1)$, for every $\epsilon>0$. By (K3) the last integral is at least $c|\eta-\eta_n|^2-C(s^2+w^2+w_n^2)$. Together, uniformly as $\theta\to\theta_*$,
$$A\le N\{s+\kappa(w-w_n)\}-cn|\eta-\eta_n|^2+o(n)(|s|+w+w_n)+O_P(1).\tag{5}$$

*Step 2, competitors stay at the edge.* Let $v_n=\max(w_n,1/N)$ and $\rho=Nv_n$. Suppose that competitors have $|s|+w=v_nh$ with $h\to\infty$, and write $s=v_nha$, $w=v_nhp$, so $|a|+p=1$. By the count with Doob's inequality in [Step 1 above](#proof-slant-to-infinity), $K\le-\rho h\{J(a,p)-o_P(1)\}+O_P(\rho)$ with $J(a,p)=\int_0^\infty r((x-a)/p)dx$, if $J$ is first truncated there. With (5) the ratio is at most $\rho h\{a+\kappa p-J(a,p)+o_P(1)\}+O_P(\rho)$. But the definition of $\kappa$ gives
$$a+\kappa p=\int\Bigl\{1_{x>0}-H\Bigl(\frac{x-a}p\Bigr)\Bigr\}dx\le\int_0^\infty(1-H)\,dx\le\int_0^\infty(-\log H)\,dx=J(a,p).$$
Equality needs $H((x-a)/p)=1_{x>0}$, hence $a=p=0$, which is excluded. $J$ is lower semicontinuous, so the gap is bounded below, also after truncation. This is a contradiction. So $|s|+w=O_P(v_n)$, and then (5) gives $\sqrt n(\eta-\eta_n)=O_P(1+\sqrt\rho)$.

*Step 3, $\mu<\infty$.* Now all coordinates are $O_P(1)$, which is (H3). On compact sets $A=\Delta_n\cdot\delta-\frac12\delta^\top I\delta+S+\kappa(W-\mu_n)+o_P(1)$, as in the proof of [Theorem 31](recipe.md#the-endpoint-type). The observations near the edge are $O_P(1)$ in number, so $\Delta_n$ is independent of them in the limit. By (K1) the points $NX_i$ can be coupled with the $U_i$ on $(-\infty,L]$, and beyond $L$ the sums of $r_\eta$ have mean at most $C\int_{cL}^\infty\bar r$. The monotone functions $H_\eta$ converge to $H$ uniformly on $[-\infty,\infty]$. So where $K$ is bounded below, $r_\eta$ may be replaced by $r$. This is (5) in the proof of Theorem 33, and the rest of that proof gives (H1), (H2) and visibility.

*Step 4, $\mu=\infty$.* Now $v_n=w_n$. Put $a=s/w_n$ and $p=w/w_n$, which are bounded. Divide by $\mu_n$. Sums of truncated monotone functions of $X_i/w_n$ obey a uniform law of large numbers, and $\int r^2e^{-r}<\infty$. So by (5) the ratio is, off any neighbourhood of $(0,1)$, at most $\mu_n\{o_P(1)-\int(H_\theta-H-H\log(H_\theta/H))du\}$ with $H_\theta(u)=H((u-a)/p)$. The integral is positive there. So $(a,p)\to(0,1)$, and $\eta-\eta_n=O_P(\sqrt{w_n})\to0$.

Near the truth use the roots of $f_\theta$ themselves. With $a_1=(s,w-w_n)/w_n$,
$$\sqrt{f_\theta}-\sqrt{f_0}=(\eta-\eta_n)\cdot\partial_\eta\sqrt{g_*}\,1_{x>0}-\sqrt{g_*(0)}\;a_1\cdot\tbinom1uR'(u)\Big|_{u=x/w_n}+\text{rest}.$$
The squared norm of the rest is $o(|\eta-\eta_n|^2+w_n|a_1|^2)$ by (K2) and (K3). The first part has little mass on $|x|\le Lw_n$ and the second little outside, so their cross term is $o(1)$ times the product of the norms. Hence $n\|\sqrt{f_\theta}-\sqrt{f_0}\|^2=\frac14(\delta^\top I\delta+v^\top J_0v)(1+o(1))$. $J_0$ is nonsingular, since $R$ is continuous and not constant. The envelopes are square integrable, which gives Lindeberg's condition and (2) of Theorem 30 in the coordinates $(\delta,v)$. The proof of Theorem 30 now applies word for word. $\square$

*The corner.* The proof of [Theorem 22](knee-cutoffs.md#the-corner) uses only $r$. So at $\mu=0$, if $r<\infty$, the statistic for $(S,W)$ is $2U_{(1)}+2\Gamma$ with $U_{(1)}$ exponential and an independent $\Gamma\ge0$, $P(\Gamma>0)>0$. Its 95 percent point exceeds $5.99$.

### The skew normal is complete

**Theorem 41.** Every sequence of truths has a subsequence that satisfies (H1) to (H3), after an affine map, in one of these ways.

1. *Slants tending to a finite $\alpha_*$, zero included.* In $h=\sqrt n\{(m,s,\gamma)-(m_n,s_n,\gamma_n)\}$, $\ell=\Delta\cdot h-\frac12h^\top I(\theta_*)h$ on $\mathbb R^3$.
2. *Slants tending to $\pm\infty$, infinite ones included.* Theorem 40 with $\eta=\log\omega$, $I=2$, $T=\mathbb R$, $r=-\log\Phi$, $\kappa=0$ and $\mu=\lim nb/|\alpha_n|$.

All closed sets are visible. So by [Theorem 29](recipe.md#gluing) the cutoff of any function is the largest 95 percent quantile of $D(F)$ over the limits $F$ of its level sets in these types.

*Proof.* Part 1 is (1) and the lines after it: the expansion is uniform with a relative error, $I(\theta_*)$ is nonsingular and all competitors have $h=O_P(1)$. The skewness has an open range around each $\gamma_*$, so $h$ fills $\mathbb R^3$. For part 2 take $g_\eta(x)=\frac2\omega\phi(x/\omega)$ and $C=1$. (K1) and (K2) hold as $\Phi(y)\le e^{-y^2/2}$ for $y<0$. (K4) is the [consistency lemma](#proof-consistency). By symmetry $\int\{1_{y>0}-\Phi\}=0$. $\square$

**The limit nulls.** Write $F$ in $h$, and near a half-normal in $(\delta,S,W)$ with $\delta=\sqrt n\log(\omega/\omega_0)$.

| Function | Slant bounded | Near a half-normal, $\mu<\infty$ | Cutoff |
|---|---|---|---:|
| $\xi$ | a plane, $h_3=0$ if $\alpha_*=0$ | $S=0$ | $q_\xi$, about $6.5$ |
| $\alpha$, skewness | a plane, $h_3=0$ if $\alpha_*=0$ | $W=\mu$ | $q_\alpha$, about $7.0$ |
| $\omega$ | as in Theorem 15 | $\delta=0$ | $5.14$ |
| mean, SD | a plane | $\delta=0$ | $3.84$ |
| fixed quantile | a plane | $\delta=0$ | $3.84$ |
| $P(X>x_0)$, fixed $x_0$ | a plane, also when $x_0$ drifts | index, slanted, tail, width and walls above, as [in lost-knee.md](lost-knee.md#the-limit-nulls) with $\kappa=0$ | at least $\max(q_\xi,q_\alpha)$ |
| any function | contains $0$ | contains the truth | about $9.9$ |

For $\mu=\infty$ all of them have a plane. The last cutoff is the largest quantile of $\Lambda^{sw}_\mu+\chi^2_1$, simulated with an error of about $.15$ and attained at $\mu$ between 5 and 7. It is valid for every function and needed for one-to-one ones. At bounded slant the full vector needs $\chi^2_3$, that is $7.81$.

*Proof of the table.* The first five rows at bounded slant, except quantiles, and the first four near a half-normal are in the proofs above.

- *Quantiles.* At mean $0$ and SD $1$ let $Q(t)$ be the quantile. Since $\partial_tL=O(t^2)$ with polynomial factors, $Q$ is a $C^1$ function of $\gamma$, and $m+sQ$ has the derivative $1$ in $m$. This gives a plane. Near a half-normal the quantile is $\xi+z\omega$ plus $o(1/n)$ with $z>0$ fixed, so $\delta=0$.
- *Tail probabilities near a half-normal.* Let $\alpha_n\to\infty$, $z=(x_0-\xi)/\omega$ and $\zeta_n=nbx_0$ with the true $\xi$ at $0$. The exact formula $P(X<x_0)=2\Phi(z)-1+2\int_z^\infty\phi(v)\Phi(-\alpha v)dv$ shows that for $\zeta_n\to\infty$ the null is $S=-c\,\delta$ with $c=\lim\sqrt n\,bx_0$, or $\delta=0$ if $c=\infty$. For bounded $\zeta_n$ and for $\zeta_n\to-\infty$ the arguments in lost-knee.md apply, with $\int_{-\infty}^y\phi(u/\alpha)\Phi(u)du$ in the place of $\Psi_k$. It is log-concave too. For $\alpha_n\to-\infty$ reflect. The nulls $S=0$ and $W=\mu$ both occur, which gives the lower bound.
- *Tail probabilities at bounded slant.* Let $y=(x_0-m_n)/s_n$. For bounded $y$ the normal is continuous and not zero. Let $y\to\infty$. If $\alpha_*\ne0$ the normal tends to that of $\omega$ or of $\omega^2/(1+\alpha^2)$, the scale of the tail, and turns slowly, so [Lemma 1](recipe.md#gluing) gives a plane. If $\alpha_*=0$ let $G$ be $\log P(X>x_0)$ and $u=ty$. Differentiating $L$,
$$\partial_tL(y,t)=y\,\psi_1(u)+O\bigl(|t||u|(1+|u|)\bigr),\qquad\psi_1(u)=u-1+\lambda(u/b)/b .$$
  Here $\psi_1(0)=0$ because $\lambda(0)=b$, and $\psi_1'(u)=1-b^{-2}\lambda(x)\{x+\lambda(x)\}$ at $x=u/b$ has the sign of $u$, because $-\lambda'$ decreases and equals $b^2$ at $0$. So $\psi_1(u)\ge cu^2/(1+|u|)$. The error is smaller by a factor of order $y^{-2}+t^2$. Averaging $\partial_tL$ over $X>x_0$ gives $\partial_tG\ge cyu^2/(1+|u|)$ for large $y$ and small $t$. As $\partial_\gamma=(3kt^2)^{-1}\partial_t$, while $|\partial_mG|+|\partial_sG|\le Cy^2$,
$$\frac{\partial_\gamma G}{|\partial_mG|+|\partial_sG|}\ge\frac{c\,y}{1+|t|y}\to\infty .$$
  So the normal tends to the $h_3$ axis and $F=\{h_3=0\}$. For $y\to-\infty$ reflect. $\square$

**A surprise.** Far out, $P(X>x_0)$ looks like a function of $\omega$, which needs $5.14$. Yet at a normal truth it needs only $3.84$. Its tail has the scale $\omega$ for $t>0$ but $\omega/\sqrt{1+\alpha^2}$ for $t<0$. So one sign of the slant allows every $h_2\le0$ and the other every $h_2\ge0$, and the null is the whole plane. Full fits at $n=1000$ with a normal truth and $x_0$ at 10 SDs give the 95 percent point $4.0\pm.25$ for $P(X>x_0)$ and $5.3\pm.4$ for $\omega$ (`check_skew_normal.py --fits`).

## Two-piece families

Written 2027-01-02, not yet reviewed. Let $p_\nu$ be a symmetric density with mode $0$. With mode $c$ and side scales $\sigma_L,\sigma_R\ge0$, not both zero, the density is
$$f(x)=\frac2{\sigma_L+\sigma_R}\,p_\nu\Bigl(\frac{x-c}{\sigma}\Bigr),\qquad\sigma=\sigma_L\text{ for }x<c,\ \sigma_R\text{ for }x>c .$$
Here $p_\nu$ is normal for `snorm`, Student $t_\nu$ for `sstd`, and proportional to $e^{-|y|^\nu}$ for `sged`. The package uses $\xi=\sqrt{\sigma_R/\sigma_L}$, the mean $c+M(\sigma_R-\sigma_L)$ and the variance $(V-M^2)(\sigma_R-\sigma_L)^2+V\sigma_L\sigma_R$, with $M=E|Y|$ and $V=EY^2$ under $p_\nu$. The half laws are $\xi=\infty$ and $\xi=0$.

**The local form.** Let $\sigma_L$ be small. On the right of $c$ the density is flat at this scale. On the left it falls as $p_\nu$ does, over a width $\sigma_L$. There is no jump unless $\sigma_L=0$. So this is an edge as in Theorem 40 with $w=\sigma_L$, $C=\sigma_R/(\sigma_L+\sigma_R)$, $g(x)=\frac2{\sigma_R}p_\nu(x^+/\sigma_R)$ and
$$r(y)=\log\frac{p_\nu(0)}{p_\nu(y)}\ \text{ for }y<0,\quad r=0\text{ for }y\ge0,\qquad\kappa=-\frac1{2p_\nu(0)} .$$
For `snorm`, $r=\frac12y^2$ on the left and $\kappa=-\sqrt{\pi/2}$. This $r$ also satisfies conditions 1 and 2 of Theorem 10. For `sstd`, $r=\frac{\nu+1}2\log(1+y^2/\nu)$ is not convex, and for `sged` $r=|y|^\nu$. Unlike in the skew normal, $r$ vanishes exactly on the right, and only points with $U_i<S$ count.

**Theorem 42.** The families `snorm`, `sstd` with $\nu\in[\nu_*,\infty]$ for a fixed $\nu_*>0$, and `sged` with $\nu\in[1,\nu^*]$ for a fixed $\nu^*<\infty$ are complete. Every sequence of truths has a subsequence under one of these types:

1. if $\xi$ stays in a compact part of $(0,\infty)$, normal truths included: the regular type, with $T=\mathbb R^3$ for `snorm`, and $\mathbb R^4$, or a half-space at either bound of $\nu$, for the others;
2. if $\xi\to0$ or $\infty$: Theorem 40, with $\eta=\log\sigma_R$ for `snorm` and $\eta=(\log\sigma_R,\nu)$ for the others ($1/\nu$ for `sstd`), or the reflected case.

*Proof.* The group leaves the share $\sigma_L/(\sigma_L+\sigma_R)\in[0,1]$ and $\nu$, which form a compact set.

- *(A1), (K2), (K3).* The scores are bounded by polynomials in $|z|$ and $\log(1+|z|)$ for the normal and `sged`, and by $C\{1+\log(1+|z|)\}$ for bounded $\nu$ in `sstd`. For $\nu\to\infty$ use the bounds of [Theorem 18](student-t.md#proof). $\sqrt f$ is Lipschitz in $c$, with a kink at one point for `sged` with $\nu=1$. In (K1) $e^{-r}\le C(1+|y|)^{-\nu_*-1}$.
- *Information, inside.* Take a vanishing combination of the scores on one side of $c$. For the normal it involves $z,z^2,1$. For $t$ it involves $z/(\nu+z^2)$, $z^2/(\nu+z^2)$, $\log(1+z^2/\nu)$ and $1$, and at $1/\nu=0$ it involves $z,z^2,z^4,1$. For `sged` with $\nu>1$ it involves $z^{\nu-1},z^\nu,z^\nu\log z,1$. These are linearly independent, so all coefficients vanish. For $\nu=1$ the first and last coincide. The terms in $z$ and $z\log z$ still remove $\sigma_L,\sigma_R,\nu$, and then the location score $\pm1$ is left. So, unlike for the skew normal, **the normal law is a regular point**.
- *Information, half laws.* The same without the location.
- *Far fits.* [Lemma 2(3)](recipe.md#the-regular-type) applies, also at the half laws: the shapes are compact, the densities have a common power bound, they are continuous in the shape off the mode, and the mode, the two scales and $\nu$ can be read off from the law. $\square$

**Nulls and cutoffs.** Near $\xi=\infty$ write $\xi^{-2}=\sigma_L/\sigma_R$. The scale $\sigma_R$ and $\nu$ are learned at rate $n^{-1/2}$, and $c$ and $\sigma_L$ at rate $1/n$.

| Function | Regular type | Near a half law, $\mu<\infty$ | `snorm` | `sstd`, `sged` with $\nu$ bounded |
|---|---|---|---:|---:|
| $\xi$ | plane | $W=\mu$ | $7.0$ | $7.0$ to $7.1$ |
| mode $c$ | plane | $S=0$ | $6.8$, proved $>5.99$ | $6.6$ to $6.9$ |
| mean, SD, fixed quantile | plane | a hyperplane in $\delta$ | $3.84$ | at most $4.23$ |
| $\nu$ | parallel to its bounds | parallel to its bounds | | $3.84$ |
| $P(X>x_0)$ | plane for `snorm` | includes $W=\mu$ | at least that of $\xi$ | at least that of $\xi$ |
| any function | point | point | $10.0$ | $11.5$ |

The mean and the SD need $\nu_*>2$ for `sstd`. They have a nonzero gradient that is not parallel to that of $\nu$: the mean and the quantiles move with $c$, and the SD is homogeneous in the scales. So at a bound of $\nu$ the one-face cutoff $4.23$ applies. For a tail probability, $x_0$ slowly moving out on the short side at the scale $1/n$ gives $W=\mu$. At the mode's corner $\ell_*(0,W)=\kappa W\le0$, so $D_c=2U_{(1)}+2\Gamma$ and $5.99$ is not valid.

The numbers above $4.23$ are 95 percent points of the simulated limit (`check_skew_normal.py --two-piece`). For `snorm` the width maximizes out: $\sup_W\ell_*(S,W)=S-\frac32(\pi/2)^{1/3}\bigl\{\sum(S-U_i)_+^2\bigr\}^{1/3}$.

| `snorm`, $\mu$ | 0 | 2 | 4 | 6 | 8 | 9 | 10 | 11 | 12 | 16 | 40 |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| mode | 6.07 | 3.80 | 5.10 | 6.00 | 6.53 | 6.61 | 6.77 | 6.80 | 6.67 | 6.27 | 4.26 |
| $\xi$ | 0 | 3.35 | 5.10 | 6.16 | 6.73 | 6.83 | 7.04 | 7.02 | 6.86 | 6.41 | 4.20 |
| any function | 7.87 | 8.73 | 9.25 | 9.59 | 9.87 | 9.89 | 10.03 | 10.00 | 9.92 | 9.69 | 8.17 |

The standard errors are $.01$ to $.08$. For the other shapes the largest values near the worst $\mu$ are as follows, with errors of $.06$ for `sged` and $.1$ to $.3$ for `sstd`.

| Shape | worst $\mu$ | mode | $\xi$ | any function |
|---|---:|---:|---:|---:|
| `sged`, $\nu=1$ | 6 | 6.70 | 7.06 | 11.5 |
| `sstd`, $\nu=2$ | 5 to 6 | 6.6 | 7.0 | 11.5 |
| `sstd`, $\nu=5$ | 7 to 9 | 6.8 | 7.1 | 11.4 |

The guess "about 7" in the survey was right, though the edge is another one. The worst case has a dozen observations on the short side, since $\mu\sqrt{\pi/2}$ are expected there. Full fits agree: for `snorm` with $n=200$ and $\mu=10$ they give $6.74\pm.16$ for the mode and $6.84\pm.14$ for $\xi$ (`--fits`).

**`sged` without an upper bound on $\nu$** is not covered. As $\nu\to\infty$ the law becomes uniform on $(c-\sigma_L,c+\sigma_R)$, with two sharp ends whose widths are also free. The bounds above are not uniform there, and the worst $\mu$ grows with $\nu$.

**Skew t (`st`).** Near a half-t or half-normal law, with $\nu\ge\nu_*$, the density is $\frac2\omega t_\nu(z)T_{\nu+1}\bigl(\alpha z\sqrt{(\nu+1)/(\nu+z^2)}\bigr)$. At the edge this is $r=-\log T_{\nu+1}$ and $\kappa=0$, with $w=\omega\sqrt{\nu/(\nu+1)}/\alpha$ and the bulk $\eta=(\log\omega,1/\nu)$. The extra factor $(1+z^2/\nu)^{-1/2}$ in the argument is not of the form in Theorem 40. It is $1+o(1)$ at the edge, and for $z$ away from $0$ the knee term is $O(|\alpha|^{-\nu-1})$. So we expect the same type with this $r$, but have not written the proof or computed its cutoffs. Away from the half laws the type should be regular, except at the normal law. There the singular skewness direction meets the face $1/\nu=0$, and we have no limit.

## Prior work

The singular information, the cubic chart and the rate $n^{-1/6}$ are known: Azzalini (1985), Chiogna (2005), Hallin and Ley ([2014](https://arxiv.org/abs/1209.4177)), and Rotnitzky, Cox, Bottai and Robins ([2000](https://doi.org/10.2307/3318576)) for the general theory. They are used in the repository's [pointwise limit](../evaluations/2026-12-01-sn-singular-report.md).
The limit at a fixed half-normal truth is from the [repository](../evaluations/2026-12-13-sn-half.md). From recall, and without a new search: I know of no uniform cutoff for these parameters, nor of the value $5.14$ for $\omega$.

## Open

Tracked in [#181](https://github.com/JonasMoss/univariateML/issues/181).

- Proved numerical bounds for $q_\xi$, $q_\alpha$ and the two-piece cutoffs. That $q_\alpha>3.84$ is not proved either, though the simulated size of $3.84$ is about 24 percent.
- The cutoff of $P(X>x_0)$: the largest quantile over the slanted and tail nulls. It is at least that of the slant or of $\xi$, and at most that of the full vector.
- Far tails $P(X>x_0)$ in the regular types of `sstd` and `sged`, where $\nu$ dominates and the null becomes parallel to a face.
- `sged` near the uniform laws, and so without an upper bound on $\nu$.
- `st`: the normal truth, and a proof near the half laws.
- Held parameters. With $\omega$ held and $\xi,\alpha$ free, the leading term in $t$ is even, and the analysis here does not apply.
- Worst coverage at finite $n$. The limit is a poor guide at $n=20$.
