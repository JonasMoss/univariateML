# The cutoffs near the lost knee

Part of [Uniform Wilks sets](README.md). [Checks](check_knee_cutoffs.py). Written 2027-01-02. Reviewed once by an independent AI agent, whose corrections are included.

**Status.** Lemmas 1 to 3, Theorem 22 and the modulus are proved, given [Theorems 10 and 11](lost-knee.md#a-finite-cutoff). The table of cutoffs is simulated. It holds estimates with standard errors, not bounds. So does the [table for all functions](#every-function-of-the-parameters).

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
| ex-Gaussian | location | 6.47 (.02) | 3.6 | 19.8 | 6.4 |
| | width | 6.94 (.02) | 8.1 | 23.9 | 8.1 |
| | both | 8.50 (.02) | 7.8 | 39.7 | 15.6 |

Proved:

- $\bar c>5.99$ for the pair in all three families, for the Burr scale and for the ex-Gaussian location. So $5.99$ is not valid there ([corner](#the-corner)).
- A modulus of continuity in $\mu$ ([modulus](#between-values-of-mu)).
- A way to bracket the global maximum for each sample, which the simulation uses ([maximization](#certified-maxima)).

Not proved: any upper bound near 7 or 8.5. Integrating the likelihood ratio over $(S,w)$ gives an explicit tail for each fixed $\mu$, but it puts the 95 percent quantile at 21 to 28 and grows with $\mu$, so we left it out.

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

**Lemma 2.** $p(w)\le U_{(1)}+q(w)$. So no width in $(0,w_0)$ beats the wall: the fitted width is $0$ or at least $w_0$.

*Proof.* Keep only the first point in the sum and put $y=(U_{(1)}-S)/w$. This gives the inequality. Here $q$ is convex with $q(0)=0$, so $q\le0$ on $[0,w_0]$. $\square$

In the original units this says that no fitted width lies strictly between $0$ and about $w_0/\mu$ true widths.

## The corner

**Theorem 22 (corner).** Let $\mu=0$, so that the points are a unit Poisson process on $(0,\infty)$. Let $G=M-U_{(1)}\ge0$ be what a free width gains over the wall.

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

## Between values of $\mu$

Let $J=\int y^2d(y)^2h\,dy$ and $K=\int_{-\infty}^0h+\int_0^\infty(1-h)$. For the transformed gamma, the Burr and the ex-Gaussian $J=.824,\ 1.645,\ 1.103$ and $K=1.016,\ 1.386,\ .798$.

**Proposition (modulus).** Let $B$ be any event in the points and $f(\mu)=P_\mu(B)$. Then
$$\bigl|\arcsin\sqrt{f(\mu)}-\arcsin\sqrt{f(\nu)}\bigr|\le\sqrt J\,\bigl|\sqrt\mu-\sqrt\nu\bigr|,\qquad|f(\mu)-f(0)|\le1-e^{-K\mu}\le K\mu.$$

*Proof.* The intensity $h(u/t)$ has score $-(u/t^2)d(u/t)$ for $t$. The Fisher information is $\int(u/t^2)^2d(u/t)^2h(u/t)du=J/t$.
So $f'=E[1_B\,\text{score}]$ and $|f'|\le\{f(1-f)J/t\}^{1/2}$ by Cauchy-Schwarz, since the score has mean zero. This is $|d\arcsin\sqrt f|\le\sqrt J\,d\sqrt t$.
For the second bound, draw both processes from one process under the larger of the two intensities. They coincide unless it has a point where the intensities differ, and the integrated difference is $K\mu$. $\square$

$D^s$ does not involve $\mu$, so for the scale this applies to $P_\mu(D^s>c)$ directly. For the width and the pair the statistic itself changes with $\mu$.
At $\mu\to\infty$ the distance $\sqrt\mu$ is infinite. There we have the limit $\chi^2$ from Theorem 11 and the uniform tail from Theorem 10, both without rates.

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

`check_knee_cutoffs.py --estimate` repeats the table in about six core minutes. Without the flag it checks the constants, the lemmas on random samples and a few quantiles, in a few seconds.

**From recall**, not looked up: the arcsine form of the information inequality is standard. We do not know of earlier work on this limit.

## Every function of the parameters

Written 2027-01-02, not yet reviewed. [Theorem 33](lost-knee.md#every-function-of-the-parameters) adds the index $\delta$ to the experiment and lists the limit nulls. These are their 95 percent cutoffs at the worst $\mu$, simulated, with standard errors. The place is in brackets.

| Null | transformed gamma | Burr | ex-Gaussian |
|---|---:|---:|---:|
| all three parameters: valid for every function | 9.90 (.02) [7.2] | 9.97 (.02) [4.3] | 9.97 (.02) [7.5] |
| slanted, worst $c$ | 6.17 (.04) [below 1] | 6.47 (.02) [1.9] | 6.47 (.02) [3.3] |
| mean, worst $t$; for the inverse Burr in the second column | 6.85 (.02) [7.4] | 6.95 (.03) [4.5] | none |
| tail, worst $\zeta$ | 6.80 (.02) [7.6] | 6.95 (.03) [4.7] | 6.94 (.02) [8] |
| tail, $\zeta=0$ | 6.67 (.03) [5.3] | 6.82 (.03) [3.0] | 6.77 (.02) [5.1] |
| walls below, worst $d$, only $\mu=0$ | 6.12 (.01) | 6.10 (.01) | 6.11 (.01) |

- *All three.* The law is $\Lambda^{sw}_\mu+\chi^2_1$, and the $\chi^2_1$ is integrated out exactly. The value $7.81$ has size $11.6$ to $11.8$ percent there. Full Burr fits with $n=300$, $na_0w_0=4.25$ and 12000 samples give $9.93$ $(.10)$, and $9.97$ has size $4.9$ $(.2)$ percent.
- *Slanted.* For the Burr and the ex-Gaussian $c=0$ is the location null and is the worst. Small $c>0$ changes the quantile by less than the error. At $\mu=0$ a positive $c$ adds up to about $.05$, as for [one wall](interest.md#the-gamma).
- *Tail.* The worst case is the end $\zeta\to-\infty$, which is the width null. Curved nulls in the middle peak at a smaller $\mu$ and stay below it.
- *Mean.* For the inverse Burr the worst case is $t\to\mu$, again the width. For the transformed gamma it is a small $t$, about $.01\mu$. On the same samples its quantile is $.045$ $(.01)$ above that of the width.
- *Walls below.* The law $2\Gamma+2(U_{(1)}-d)^+$ decreases in $d$, so $d=0$ is the worst, and the law is that of the pair at $\mu=0$.
- *Generic lines.* A line in $(S,W)$ is not the null of a mean or a tail probability. Over 11 directions the worst is $6.86$, $6.96$ and $6.96$, about the width. Mixing $S$ or $W$ with $\delta$ gives nothing beyond the error.
- *Method.* Grids in $\mu$ with step $.5$, separate random numbers for each $\mu$, a cubic through the top, and fresh samples at the maximum. The grids in $c$, $t$ and $\zeta$ are coarse. `check_knee_cutoffs.py --functions` repeats this.

## Open

Tracked in [#181](https://github.com/JonasMoss/univariateML/issues/181).

- **Large $\mu$.** A proved upper bound for $\bar c$ needs an explicit rate at which the quantiles approach those of $\chi^2$. We have none.
- **A confidence statement.** Lemma 3, the modulus and exact binomial bounds could give a confidence interval for $\bar c$ restricted to bounded $\mu$. This is not done. The width and the pair also need control of the statistic itself between grid points.
- Whether $\bar c>5.99$ can be proved for the transformed gamma scale, where the corner gives less, and for the widths.
