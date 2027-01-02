# Skew normal

Part of [Uniform Wilks sets](README.md). [Check](check_skew_normal.py). Written 2027-01-02. Reviewed once by an independent AI agent, whose corrections are included.

**Status.** All limit laws below, and the cutoffs for the scale, the mean and the SD, are proved for the whole closed parameter space. The cutoffs for the location and the slant are proved to equal the worst quantile of an explicit Poisson limit.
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

## Prior work

The singular information, the cubic chart and the rate $n^{-1/6}$ are known: Azzalini (1985), Chiogna (2005), Hallin and Ley ([2014](https://arxiv.org/abs/1209.4177)), and Rotnitzky, Cox, Bottai and Robins ([2000](https://doi.org/10.2307/3318576)) for the general theory. They are used in the repository's [pointwise limit](../evaluations/2026-12-01-sn-singular-report.md).
The limit at a fixed half-normal truth is from the [repository](../evaluations/2026-12-13-sn-half.md). From recall, and without a new search: I know of no uniform cutoff for these parameters, nor of the value $5.14$ for $\omega$.

## Open

- Proved numerical bounds for $q_\xi$ and $q_\alpha$. That $q_\alpha>3.84$ is not proved either, though the simulated size of $3.84$ is about 24 percent.
- Held parameters. With $\omega$ held and $\xi,\alpha$ free, the leading term in $t$ is even, and the analysis here does not apply.
- Worst coverage at finite $n$. The limit is a poor guide at $n=20$.
- Quantiles and other functions of the three parameters.
