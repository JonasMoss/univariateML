# The cutoffs near the lost knee

Part of [Uniform Wilks sets](README.md). [Checks](check_knee_cutoffs.py). Written 2027-01-02. Not reviewed.

**Status.** Lemmas 1 to 3 and the three theorems are proved, given [Theorems 10 and 11](lost-knee.md#a-finite-cutoff). The constants in them are one- to three-dimensional integrals evaluated in floating point, not with interval arithmetic. The table of cutoffs is simulated. It holds estimates with standard errors, not bounds.

[Theorem 11](lost-knee.md#the-limit-model-is-right) reduces the smallest valid cutoff $\bar c$ near this edge to the largest 95 percent quantile of an explicit Poisson functional over $\mu\in[0,\infty]$. This chapter asks what can be said about that number.

**Answer.**

| Family | | $\bar c$, estimate (standard error) | at $\mu$ | size of 3.84 | size of 5.99 |
|---|---|---:|---:|---:|---:|
| transformed gamma | scale | 6.85 (.02) | 4.2 | 22.0 | 7.7 |
| | width | 6.80 (.02) | 7.6 | 22.2 | 7.5 |
| | both | 8.37 (.02) | 7.4 | 38.0 | 15.0 |
| Burr | scale | 6.44 (.02) | 2.0 | 19.8 | 6.4 |
| | width | 6.95 (.03) | 4.7 | 24.2 | 8.1 |
| | both | 8.49 (.03) | 4.4 | 39.7 | 15.5 |
| ex-Gaussian | scale | 6.47 (.02) | 3.6 | 19.8 | 6.4 |
| | width | 6.94 (.02) | 8.1 | 23.9 | 8.1 |
| | both | 8.50 (.02) | 7.8 | 39.7 | 15.6 |

Proved:

- $\bar c>5.99$ for the Burr scale and the ex-Gaussian location. So $5.99$ is not valid there ([corner](#the-corner)).
- An explicit tail $P(D>c)\le A_\lambda(\mu)e^{-\lambda c/2}$ for every finite $\mu$. It is crude: it puts the 95 percent quantile of $D$ below 21 to 28 for $\mu$ at $0,1,4,8$, and it does not stay bounded as $\mu\to\infty$ ([tail](#an-explicit-tail)).
- An explicit modulus of continuity in $\mu$, with explicit control at $\mu\to0$ ([modulus](#between-values-of-mu)).
- A way to bracket the global maximum for each sample, which the simulation uses ([maximization](#certified-maxima)).

Not proved: any upper bound near 7 or 8.5, and explicit control for large $\mu$.

## One experiment

Measure the points in units where their intensity far to the right is one: $U_i=\mu u_i$, $S=\mu s$, $W=\mu w$. Write $h=e^{-r}$ and
$$\ell(S,w)=S+\kappa w-\sum_ir\Bigl(\frac{U_i-S}w\Bigr),\qquad\ell(S,0)=S\ \text{if }S\le U_{(1)},\ \text{else }-\infty.$$

**Lemma 1.** Under $\mu$ the $U_i$ are a Poisson process with intensity $h(u/\mu)$, or $1\{u>0\}$ for $\mu=0$, and $L_\mu(s,w)=\ell(\mu s,\mu w)-\ell(0,\mu)$. So $\mu$ is the true width in one experiment with parameter $(S,w)$. In particular
$$D^s=2\{\sup\ell-\sup_w\ell(0,w)\}$$
is a function of the points alone that does not involve $\mu$.

This is a change of variables. From here $P_\mu$ is the law of the $U_i$, $p(w)=\sup_S\ell(S,w)$ and $M=\sup\ell=\sup_wp(w)$. For $\mu>0$,
$$D^w=2\{M-p(\mu)\},\qquad D^{sw}=2\{M-\ell(0,\mu)\}.$$
At $\mu=0$ replace $p(\mu)$ by $U_{(1)}$ and $\ell(0,\mu)$ by $0$.

Let $d=-r'>0$, which is decreasing, $R(y)=\int_y^\infty r$, and
$$q(w)=\sup_y\{\kappa w-wy-r(y)\},\qquad w_0=\max\{w:q(w)\le0\}.$$

| Family | $q(w)$ | $w_0$ |
|---|---|---:|
| transformed gamma | $\kappa w+w\log w-w$ | $e^{1-\kappa}=1.526$ |
| Burr | $w\log w+(1-w)\log(1-w)$ for $w\le1$, $\infty$ for $w>1$ | 1 |
| ex-Gaussian | no closed form | 1.796 |

**Lemma 2.**

1. $p(w)\le U_{(1)}+q(w)$. So no width in $(0,w_0)$ beats the wall: the fitted width is $0$ or at least $w_0$.
2. For the transformed gamma and the ex-Gaussian $p(w')-p(w)\le q(w')-q(w)$ for $0<w<w'$.

*Proof.* Keep only the first point in the sum and put $y=(U_{(1)}-S)/w$. This gives the inequality in 1. Here $q$ is convex with $q(0)=0$, so $q\le0$ on $[0,w_0]$.
For 2, let $y_i=(U_i-S)/w$ at the maximizing $S$. Stationarity in $S$ gives $\sum d(y_i)=w$, and by the envelope theorem
$$p'(w)=\kappa-\frac1w\sum_iy_id(y_i)\le\kappa-y_{(1)}.$$
Since $d(y_{(1)})\le w$ and $d$ decreases from $\infty$ to $0$, $y_{(1)}\ge y^*$ with $d(y^*)=w$. And $q'(w)=\kappa-y^*$. $\square$

In the original units the second part of 1 says that no fitted width lies strictly between $0$ and about $w_0/\mu$ true widths.

## The corner

**Theorem (corner).** Let $\mu=0$, so that the points are a unit Poisson process on $(0,\infty)$. Let $G=M-U_{(1)}\ge0$ be what a free width gains over the wall.

1. $D^{w}=2G$ and $D^{sw}=2U_{(1)}+2G$. The two terms are independent, and $2U_{(1)}$ is $\chi^2_2$. So
$$P(D^{sw}>c)=e^{-c/2}\,E\,e^{\min(G,c/2)}>e^{-c/2}.$$
2. If $\kappa=0$, as in the Burr and the ex-Gaussian, $D^s=D^{sw}$.
3. Hence the smallest valid cutoff exceeds $\chi^2_{2,.95}=5.99$ for the pair in all three families, and for the scale in the Burr and the location in the ex-Gaussian.

*Proof.* Shifting all points by $t$ shifts $\ell$ by $t$, since $\ell(S+t,w)$ at the shifted points is $\ell(S,w)+t$. So $G$ depends only on the differences $U_i-U_{(1)}$, which are independent of the exponential variable $U_{(1)}$. Given $G$, $P(U_{(1)}>c/2-G)=e^{-(c/2-G)^+}$.

It remains that $P(G>0)>0$. Take true width $w$ and put $U_i=wv_i$. Then
$$\frac{\ell(0,w)-U_{(1)}}w=\kappa-\frac1w\sum_ir(v_i)-v_{(1)}.$$
The $v_i$ have intensity $w\,h$, so the sum over $w$ tends to $\int re^{-r}$ and $v_{(1)}\to-\infty$ as $w\to\infty$. So $G>0$ has positive probability under some true width $w$. Given $U_{(1)}$, the later points are Poisson with intensity $h(u/w)$ there and $1$ at the corner. These laws are mutually absolutely continuous, because $h>0$ and $\int(1-\sqrt h)^2$ over a right half-line is finite. $G>0$ depends on the differences only, so it has positive probability at the corner too.

For 2, $\ell(0,w)=-\sum r(U_i/w)\le0$ with the value $0$ at $w=0$, as all $U_i>0$. So $\sup_w\ell(0,w)=0$. Part 3 uses the corollary of Theorem 11. $\square$

In simulation $P(G>0)$ is only $.03$ to $.04$, and the corner quantile of $D^{sw}$ is about $6.1$ in each family. For the transformed gamma $\kappa>0$ rewards a wide null fit, and the scale quantile drops to about $4.9$.

## An explicit tail

**Theorem (explicit tail).** For $0<\lambda<1$ and every $\mu\in[0,\infty)$, $P_\mu(D^{sw}>c)\le A_\lambda(\mu)\,e^{-\lambda c/2}$, and the same bound holds for $D^s$ and $D^w$. Let $H_{S,w}(u)=h((u-S)/w)$ and
$$\rho_\lambda(S,w)=\exp\Bigl[-\int\{\lambda H_{S,w}+(1-\lambda)H_{0,\mu}-H_{S,w}^\lambda H_{0,\mu}^{1-\lambda}\}du\Bigr].$$
For the transformed gamma and the ex-Gaussian
$$A_\lambda(\mu)=\lambda\int\rho_\lambda(S,0)\,dS+\lambda^2\int_{w_0}^\infty q'(w)\int\rho_\lambda(S,w)\,dS\,dw.\tag{1}$$
For the Burr and any $\tau\in(0,1)$ the second term is replaced by
$$\frac\lambda{\log(1/\tau)}\int_\tau^\infty\int E_\mu\exp\bigl[\lambda\{S-\tau\textstyle\sum_ir(\tfrac{U_i-S}w)-\ell(0,\mu)\}\bigr]dS\,\frac{dw}w .$$

*Proof.* The bounds on the likelihood hold for every configuration of points.

- *Location.* For $t>0$, $\ell(S-t,w)\ge\ell(S,w)-t$, because $r$ is nonincreasing. So $e^{\lambda p(w)}\le\lambda\int e^{\lambda\ell(S,w)}dS$. At $w=0$ this is an equality, with $p(0)=U_{(1)}$.
- *Width.* Let $\hat w>w_0$ maximize $p$. By Lemma 2, $p(w)\ge M-q(\hat w)+q(w)$ for $w<\hat w$. Here $q'\ge0$ on $[w_0,\infty)$ and $q(w_0)=0$, so
$$\lambda\int_{w_0}^{\hat w}e^{\lambda p(w)}q'(w)\,dw\ge e^{\lambda M}\{1-e^{-\lambda q(\hat w)}\}\ge e^{\lambda M}-e^{\lambda U_{(1)}},$$
by Lemma 2 again. If the maximum is at the wall, $M=U_{(1)}$. In both cases
$$e^{\lambda M}\le e^{\lambda U_{(1)}}+\lambda\int_{w_0}^\infty e^{\lambda p(w)}q'(w)\,dw.$$
- *Burr.* Here $q'=\infty$ beyond $w_0=1$. Instead use $r(ty)\le t\,r(y)$ for $t\ge1$, which holds since $(1+x)^t\ge1+x^t$. Put $\Sigma(S,w)=\sum r((U_i-S)/w)$ and let $(\hat S,\hat w)$ be the maximizer, $\hat w>1$. For $S\le\hat S$ and $\tau\hat w\le w\le\hat w$,
$$S-\tau\Sigma(S,w)\ge S-\tau\frac{\hat w}w\Sigma(\hat S,\hat w)\ge M-(\hat S-S).$$
Integrate $\lambda e^{\lambda\{\cdot\}}dS\,dw/w$ over this region.
- *Expectation.* Multiply by $e^{-\lambda\ell(0,\mu)}$ and use $E\exp\sum g(U_i)=\exp\int(e^g-1)H_{0,\mu}$. With $\int(H_{S,w}-H_{0,\mu})=-S-\kappa(w-\mu)$ this gives $E_\mu e^{\lambda\{\ell(S,w)-\ell(0,\mu)\}}=\rho_\lambda(S,w)$.

Finish with Markov's inequality. $D^s$ and $D^w$ are at most $D^{sw}$. $\square$

The smallest $c$ with $A_\lambda(\mu)e^{-\lambda c/2}\le.05$, over $\lambda\in\{.75,.8,.85,.9,.93\}$ and for the Burr $\tau\in\{.9,.95\}$:

| $\mu$ | 0 | 1 | 4 | 8 |
|---|---:|---:|---:|---:|
| transformed gamma | 20.6 | 21.2 | 22.7 | 23.8 |
| Burr | 20.5 | 22.0 | 24.0 | 25.2 |
| ex-Gaussian | 23.6 | 24.5 | 26.3 | 27.9 |

These are about three times the truth. Two things are lost: Markov's inequality, and unit steps in $S$ and $w$ where the likelihood varies on the scale $\sqrt\mu$. The second loss makes $A_\lambda(\mu)$ grow without bound, so (1) does not replace Theorem 10 as $\mu\to\infty$.

## Between values of $\mu$

Let
$$J=\int y^2d(y)^2h\,dy,\qquad J_2=\int\bigl\{y^2(d^2-r'')+2yd\bigr\}^2h\,dy,$$
$$K=\int_{-\infty}^0h+\int_0^\infty(1-h),\qquad K_1=\int rh,\qquad g(\mu)=\inf_{y\ge0}\{\mu y+r(y)+\mu R(y)\}.$$

| Family | $J$ | $J_2$ | $K$ | $K_1$ |
|---|---:|---:|---:|---:|
| transformed gamma | .824 | 12.56 | 1.016 | 1 |
| Burr | 1.645 | 7.58 | 1.386 | 1.645 |
| ex-Gaussian | 1.103 | 10.84 | .798 | .903 |

**Theorem (modulus).** Let $B$ be any event in the points and $f(\mu)=P_\mu(B)$.

1. For $\mu,\nu>0$,
$$\bigl|\arcsin\sqrt{f(\mu)}-\arcsin\sqrt{f(\nu)}\bigr|\le\sqrt J\,\bigl|\sqrt\mu-\sqrt\nu\bigr|.$$
2. $|f''|\le\{f(1-f)\,V\}^{1/2}$ with $V(\mu)=2J^2/\mu^2+J_2/\mu^3$.
3. $|f(\mu)-f(0)|\le1-e^{-K\mu}\le K\mu$.

So for the scale, $P_\mu(D^s>c)$ has this modulus for every $c$. For the others, with $\eta>0$:

4. *Both.* $P_\nu(D^{sw}_\nu>c+\eta)\le P_\nu(D^{sw}_\mu>c)+\dfrac{4v}{4v+\eta^2}$, where $v=\int\{r(u/\mu)-r(u/\nu)\}^2h(u/\nu)\,du$ and $D_\mu$ is the statistic for the true width $\mu$.
5. *Width*, transformed gamma and ex-Gaussian. For $\nu<\mu$, $D^w_\nu\le D^w_\mu+2\{q(\mu)-q(\nu)\}$ for all configurations.
6. *Small $\mu$.*
$$P_\mu(D^{sw}>c+\eta)\le P_0(D^{sw}>c)+K\mu+\frac{2K_1\mu}\eta,\qquad P_\mu(D^w>c+\eta)\le P_0(D^w>c)+K\mu+\frac{2g(\mu)}\eta.$$

In 4 and 5 the event on the right is fixed, so 1 and 2 carry its probability from $\nu$ to $\mu$.

*Proof.* The intensity $h(u/t)$ has score $(u/t^2)d(u/t)$ for $t$. The Fisher information is $\int(u/t^2)^2d(u/t)^2h(u/t)du=J/t$.
So $f'=E[1_B\,\text{score}]$ and $|f'|\le\{f(1-f)J/t\}^{1/2}$ by Cauchy-Schwarz, since the score has mean zero. This is $|d\arcsin\sqrt f|\le\sqrt J\,d\sqrt t$, which gives 1.

For 2, $f''=E[1_BY]$, where $Y$ is the second derivative of the density divided by the density. For a Poisson process with intensity $\lambda_t$, $Y=I_2(g\otimes g)+I_1(\ddot\lambda/\lambda)$ with $g=\dot\lambda/\lambda$ and $I_k$ the multiple integrals against the compensated process. These have mean zero and are uncorrelated, so $EY^2=2(\int g^2\lambda)^2+\int\ddot\lambda^2/\lambda=V(t)$.

For 3, draw both processes from one process under the larger of the two intensities. They coincide unless it has a point where the intensities differ, and the integrated difference is $K\mu$.

For 4, $D^{sw}_\nu-D^{sw}_\mu=2\{\ell(0,\mu)-\ell(0,\nu)\}$ is twice a log-likelihood ratio. Under $\nu$ its mean is at most $0$ and its variance is $4v$. Use Cantelli's inequality. Part 5 is Lemma 2.

For 6, $D^{sw}_\mu\le2M+2\sum r(U_i/\mu)$, and the sum has mean $K_1\mu$ under $\mu$. Use 3 for $M$ and Markov for the sum.
For the width, 3 moves the event $\{2(M-p(\mu))>c+\eta\}$ to $P_0$. Take $S=U_{(1)}-\mu y$ with $y\ge0$. Then $U_{(1)}-p(\mu)\le\mu y+r(y)+\sum_{i\ge2}r\{y+(U_i-U_{(1)})/\mu\}$, which is positive and has mean $\mu y+r(y)+\mu R(y)$ under $P_0$. Use Markov again. $\square$

**What this gives.** On $[0,\mu^*]$ the supremum over $\mu$ reduces to finitely many probabilities. In an interval of length $\Delta$ between grid points, 2 gives an error of at most $\frac{\Delta^2}8\sqrt{.0475\,V}$ when the probabilities stay below $.05$. At $\mu=6$ and $\Delta=.25$ that is $.0005$ for the transformed gamma, or about $.02$ in the quantile.

**Large $\mu$.** Part 1 holds there too, but the distance $\sqrt\mu$ to $\infty$ is infinite. We have the limit $\chi^2$ from Theorem 11 and the uniform tail from Theorem 10, both without rates. So no $\mu^*$ is known beyond which the quantile is provably below the maxima in the table.

## Certified maxima

Profiles in the width can have several peaks. The next lemma brackets $M$ from finitely many profile evaluations, for each sample.

**Lemma 3.** For a width $w$ with maximizer $S$, let $\bar U(w)=\sum U_id(y_i)/w$, the weighted mean of the points.

1. For $w_1<w<w_2$,
$$p(w)\le\frac{w_2-w}{w_2-w_1}p(w_1)+\frac{w-w_1}{w_2-w_1}p(w_2)+\frac{\sqrt{w_2}-\sqrt{w_1}}{\sqrt{w_2}+\sqrt{w_1}}\{\bar U(w_2)-\bar U(w_1)\}^+.$$
The same holds for $\ell(0,w)$, with $\bar U$ computed at $S=0$.
2. Let $N(t)$ be the number of points up to $t$, and suppose $N(t)\ge(1-\varepsilon)t-a$ for all $t\ge0$, with $a\ge0$. Then
$$p(w)\le\frac a{1-\varepsilon}-m_\varepsilon w,\qquad m_\varepsilon=\min_y\{y+(1-\varepsilon)R(y)\}-\kappa .$$

*Proof.* In $c=1/w$ and $\beta=S/w$, $\ell=(\beta+\kappa)/c+k(c,\beta)$, where $k=-\sum r(cU_i-\beta)$ is jointly concave. Let $(c_j,\beta_j)$ be the maximizers at $w_1,w_2$. There $\partial_\beta k=-1/c_j$ and $\partial_ck=w_j\bar U(w_j)$.
Bound $k(c,\beta)$ by the average of its two tangent planes, with weights $\pi_1,\pi_2$ equal to those in the lemma. Since $\pi_1/c_1+\pi_2/c_2=1/c$, all terms in $\beta$ cancel. What remains is
$$\pi_1p(w_1)+\pi_2p(w_2)+\sum_j\pi_jw_j\bar U(w_j)(c-c_j)=\pi_1p(w_1)+\pi_2p(w_2)+\frac{(w-w_1)(w_2-w)}{(w_2-w_1)w}\{\bar U(w_2)-\bar U(w_1)\}.$$
The factor is largest at $w=\sqrt{w_1w_2}$. At $S=0$ take $\beta=\beta_j=0$.

For 2, $\sum r((U_i-S)/w)=\int d(y)N(S+wy)dy$. Insert the bound on $N$, with $y_0$ the point where it crosses $0$. Then $S=a/(1-\varepsilon)-wy_0$ and $\ell\le a/(1-\varepsilon)+w\{\kappa-y_0-(1-\varepsilon)R(y_0)\}$. $\square$

With $\varepsilon=.2$, $m_\varepsilon$ is $.20$, $.44$ and $.25$, so widths beyond a bound that depends on the sample cannot win. Widths below $w_0$ cannot either, by Lemma 2. In between, intervals are halved until part 1 leaves a gap below $.002$. A null fit also needs $w\to0$, where $k(c,0)$ is concave in $c$.
The condition on $N$ is checked up to a point $T$ where it holds with a margin of 35 points. Beyond $T$ it fails with probability below $10^{-6}$. Terms with $r<10^{-9}$ are dropped.

## The estimates

Each quantile curve was computed on a grid of step $.5$ in $\mu$, with $10^5$ samples per point ($8\cdot10^4$ for the Burr) and $\mu$ up to 12 (6.5 for the Burr). Each $D$ lies in a bracket of width at most $.008$. A cubic fitted to the top of the curve gives the maximum and its place. The same is done for the two sizes.
Errors from the fit are $.01$ to $.02$; the table adds the bracket and rounds up. The errors of the places are $.1$ to $.15$, not counting the choice of a cubic. Two of the nine cubics, both for the ex-Gaussian, fit only moderately well ($\chi^2$ of 20 on 12 and 23 on 9 degrees of freedom).
The sizes, in percent, have standard errors between $.05$ and $.2$.

- The values refine those in [lost-knee.md](lost-knee.md), which took the largest of a few noisy cells. The Burr scale is a little lower than stated there, $6.44$ against $6.5$ to $6.6$, and so is its width.
- The maxima for the pair are between $8.37$ and $8.50$. They differ between families by more than the error for the transformed gamma against the other two.
- Separate code for the points and for dense grids of widths agrees with the brackets to $.0005$ on 30 samples per family. Full fits at $n=300$ are in [lost-knee.md](lost-knee.md#simulation) and agree with this limit.

`check_knee_cutoffs.py --estimate` repeats the table in about six core minutes. Without the flag it checks the constants, the lemmas on random samples, the modulus on events with explicit probabilities, and a few quantiles, in about half a minute.

**From recall**, not looked up: the arcsine form of the information inequality is standard, and bounding a supremum by an integrated likelihood ratio is an old device in sequential testing. We do not know of earlier work on this limit.

## Open

- **A confidence statement.** Theorem (modulus), Lemma 3 and exact binomial bounds together would give "with confidence 99.9 percent $\bar c$ restricted to $\mu\le\mu^*$ lies in $[L,U]$", up to rounding. Our rough estimate is 60 values of $\mu$ per family with $4\cdot10^5$ samples each, about two core hours for $\mu^*$ near 20, and an interval of width $.1$ to $.15$. The width and the pair also need fine cells in $\mu$ for the statistic itself, since parts 4 and 5 are lossy. The lower bound $L$ would hold for the unrestricted $\bar c$.
- **Large $\mu$.** A proved upper bound for $\bar c$ needs an explicit rate at which the quantiles approach those of $\chi^2$, for all $\mu\ge\mu^*$. We have none. The concavity of $k$ in the proof of Lemma 3 may give bounds over cells of side $1/\sqrt\mu$ with explicit constants.
- **Interval arithmetic.** It is realistic for $A_\lambda(\mu)$ and the constants, and for the brackets of Lemma 3. It cannot replace sampling for the quantiles, which are integrals over the positions of many points. So a fully proved bound would be of the size in the explicit tail unless a sharper analytic argument is found.
- Whether $\bar c>5.99$ can be proved for the transformed gamma scale, where the corner gives less, and for the widths.
