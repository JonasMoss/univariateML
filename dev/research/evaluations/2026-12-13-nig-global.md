# Global NIG likelihood at fixed truth

2026-12-13 · [Coverage map](../asymptotics-coverage/README.md) ·
[Earlier partial formal results](2026-12-06-asymp-nig2-report.md) ·
[Finite-sample escape analysis](2026-11-30-nig-math-data/escape-proof.md)

## Theorem

Take iid observations at one fixed nondegenerate member of the NIG
closure. Allow all coefficients free, $\mu$ held, or $(\mu,\beta)$
held, with compatible truth. Use the continuous versions of the densities,
zero on the excluded half-line including its endpoint for a one-sided law.
Almost surely, eventually the supremum over finite open-model coefficients
is finite, equals the maximum over the closure below, and every such
maximizer is consistent in the indicated chart, identifying all copies
of the same normal. Consistency also holds with $o(n)$ slack in total
log likelihood. Interpret random slack and convergence in the same mode
(almost surely or in probability).

The four companion proofs give the sharper localization, joint limit
and selection result for exact maximizers at [normal](2026-12-13-nig-normal.md),
[inverse Gaussian and Lévy](2026-12-13-nig-ig.md),
[Cauchy](2026-12-13-nig-cauchy.md) and
[skew-Cauchy](2026-12-13-nig-sides.md) truths. The distinction between
a fitted point on a face and a sequence approaching it requires exact
maximization. All these results concern the mathematical likelihood.

## Two shape charts

Write $\gamma=\sqrt{\alpha^2-\beta^2}$ and $\eta=\delta\gamma$.
In both charts use a location $c$, scale $s>0$ and standardized argument
$x=(X-c)/s$. We prove continuity in the observation and chart coordinates
and a common standardized density bound
$$
                  F(x)\le C(1+|x|)^{-3/2}.                 \tag{1}
$$
Use the [Bessel identity](2026-11-30-nig-math-data/escape-proof.md#density-bounds)
with $q^2=\delta^2+(X-\mu)^2$, $h=\alpha\delta^2$,
$E=\alpha q-\beta(X-\mu)-\eta\ge0$. The physical density is
$$
 f(X)=\sqrt{\frac{h}{2\pi q^3}}\,e^{-E}L(1/(\alpha q)),\quad
 L(u)=\mathbb E\sqrt{1+uU/2},\quad U\sim\mathrm{Gamma}(3/2,1)
$$
(shape and rate). Its prefactor is bounded by $C(\delta/q^2+\sqrt h/q^{3/2})$.

### Bounded product

For $0\le\eta\le1$ take
$$
 c=\mu,\quad s=\delta+|\beta|\delta^2,\quad
 r=\beta\delta^2/s,\quad d=1-|r|,\quad
 a=\sqrt{r^2+\eta^2d^2}.
$$
Then $\delta=sd$, $h=sa$, $\beta=r/(sd^2)$ for $|r|<1$.
Put $Q=\sqrt{d^2+x^2}$. The standardized prefactor is bounded by
$C(d/Q^2+\sqrt a/Q^{3/2})$ and
$$
 E=(aQ-rx)/d^2-\eta\ \ge\ a/(2Q)-\eta .
$$
This proves (1), even as $Q\to0$ since then $a\to1$.
For $a=0$ use $zK_1(z)\to1$ to obtain the standard Cauchy.
At $\eta=0$ with $0<|r|<1$ we get the side $\alpha=|\beta|>0$.
At $r=\epsilon=\pm1$ the standardized limit is $g_{1,\eta^2/2}(\epsilon x)$,
where
$$
 g_{h,t}(y)=\sqrt{h/(2\pi)}\,y^{-3/2}
           \exp\{\sqrt{2ht}-h/(2y)-ty\},\qquad y>0,
$$
and zero for $y\le0$. Indeed, on the favored side split the numerator
of $E+\eta$ using $Q-|x|=d^2/(Q+|x|)$ and
$a-|r|=\eta^2d^2/(a+|r|)$. On the opposite side $E$ diverges.
The small-$Q$ bound handles approach to the threshold itself.
In physical units $h=s$, $t=\eta^2/(2s)$ and the threshold is $c$.
This includes Lévy at $t=0$.

### Large product

For $\eta\ge1$ use
$$
 k=\eta^{-1/2},\quad w=\beta/\alpha,\quad d=\sqrt{1-w^2},\quad
 c=\mu+\delta\beta/\gamma,\qquad s^2=\delta\alpha^2/\gamma^3.
$$
Then $\delta=sd/k$, $\alpha=1/(sd^2 k)$,
$\mu=c-sw/k$. Put $D=\sqrt{d^2+(w+kx)^2}$. For $k,d>0$,
$$
 F(x)=\frac{L(d^2 k^2/D)}{\sqrt{2\pi}\,D^{3/2}}
       \exp\left\{-\frac{x^2}{D+1+wkx}\right\}.             \tag{2}
$$
The denominator in the exponent is at most $2D$, with $D\le1+|x|$,
and the prefactor is bounded by $C(D^{-3/2}+D^{-2})$.
For $D<1/2$ we have $|x|\ge1/2$ so the exponential absorbs the
singularity, leaving a bound $C\exp(-x^2/(4D))$. This gives (1)
and continuity with zero density at $D=0$. At $k=0$ we get the standard
normal for every $w$. For $k>0$, $w=\epsilon=\pm1$, the limit vanishes
on $1+wkx\le0$ and is the oriented IG on the other side, with physical
threshold $c-\epsilon s/k$, $h=s/k^3$ and $t=1/(2sk)$ by (2).
These formulas give the same laws on the overlap $\eta=1$.
Both shapes range over compact rectangles. Every boundary density is
normalized by dominated convergence, and the same bounds give continuity
in $L^1$ for positive finite scales and finite locations.

## Identifying the law and imposing the holds

The half-line determines the orientation and threshold of a one-sided
law. Its $1/y$ and $y$ terms in the log density determine $h,t$.
For the full-support laws a quadratic tail identifies the normal class,
and two polynomial tails identify a Cauchy. Otherwise the decay rates
on the right and left are $\alpha-\beta,\alpha+\beta$. After removing
the exponential decay and $|X|^{-3/2}$ the respective tail constants are
$$
 \delta\sqrt{\alpha/(2\pi)}
 \exp\{\eta+(\pm\alpha-\beta)\mu\}.
$$
Their ratio gives $\mu$, and $\delta e^{\delta\gamma}$ increases strictly
in $\delta$. This proves identification including on a side.

For each held mask use the closure of its open parameters in each chart.
The following list is exhaustive for nondegenerate laws.

* At finite $\delta>0$ with $\alpha\ge|\beta|$ finite, substitute any
  held values literally. Approaching from above in $\alpha$ realizes
  the edges. A doubly held Cauchy requires $\beta=0$ and a doubly
  held skew-Cauchy requires the given nonzero tilt.
* A one-sided law requires unbounded $|\beta|$, so is excluded by
  a finite held tilt. Otherwise its threshold must match any held
  location. To reach it set $\delta^2=h/\alpha$,
  $\beta=\epsilon(\alpha-t_\alpha)$ with $\alpha\to\infty$ and
  $t_\alpha>0$ tending to $t$. Conversely, convergence to such a law
  in either chart forces $\mu$ to the threshold and
  $(\alpha\delta^2,\alpha-|\beta|,1/\alpha)\to(h,t,0)$ with the
  indicated sign, using
  $\alpha-|\beta|=\eta^2/(h+|\beta|\delta^2)$.
* At the normal, convergence means $k\to0$ and convergence of
  $(c,s)$ to the true mean and SD. If location is held,
  $w=k(c-\mu)/s$ and $\beta\to(c_0-\mu)/s_0^2$. Holding tilt too
  therefore requires $c_0=\mu+\beta s_0^2$. For sufficiency let
  $\delta=s_0/k$, $\gamma=1/(s_0 k)$,
  $\beta=(c_0-\mu)/s_0^2$ and take $\alpha=\sqrt{\gamma^2+\beta^2}$.
  This fixes the mean and gives the required limiting variance.
  With location free one may simply use $\mu=c_0$.

At a boundary between charts we may take limits from either side,
using their union. These assertions also describe the nondegenerate
weak closure. Indeed (1) excludes unbounded scale by loss of tightness,
and then unbounded center by the same argument. Vanishing scale with
convergent center gives only a point mass.

## Attainment and global consistency

Here is a direct argument including optimization over all faces.
Let $P_n$ be the empirical law, $P$ the truth and $f_0$ its density.
The true log density is absolutely integrable under $P$ by the displayed
tails and the exponential cutoff at a one-sided endpoint. Work on the
probability-one event of the strong law for this variable, empirical weak
convergence and uniform convergence of the empirical CDF. None of the
observations is outside the positive set of $f_0$.

Since $P$ is atomless, choose $b>0$ so small that eventually every
interval of radius $b$ contains at most a quarter of the empirical mass.
By (1),
$$
 P_n\log f\ \le\ \log(C/s)-\tfrac98\log(1+b/s).
$$
This tends to $-\infty$ at both ends of the scale range. On a compact
positive scale interval the upper bound also tends uniformly to $-\infty$
as $|c|\to\infty$, using just half the observations in a fixed compact
interval. Thus deterministic compact boxes in the two charts suffice
eventually for every competitor within one unit of the truth in average
log likelihood or better. This excludes concentration even along a path
chosen through data atoms.

On the closed slices of these boxes the likelihood product is continuous.
Each boundary product is a limit of feasible products at the same data,
so a maximum exists there and equals the open-model supremum. A measurable
selection can be made by the compact maximum theorem on an increasing
integer exhaustion, taking the first box attaining the countable supremum
when it exists. On exceptional samples define the statistic arbitrarily.

For any convergent subsequence of competitors with limiting density $f_*$,
the product of $P_n$ with the point mass at the chart coordinate converges
weakly to the corresponding product at the limit, pathwise. The log density
is jointly upper semicontinuous including $\log 0=-\infty$ and uniformly
bounded above on the boxes. Hence
$$
 \limsup P_n\log f_n\le P\log f_*\le P\log f_0 .
$$
The last inequality is strict unless the densities agree, by relative
entropy, even if the truth has smaller support. Compactness and identification
now give the claimed consistency for every competitive sequence with
vanishing average slack. For convergence in probability apply the argument
along almost surely converging further subsequences of the slack.
The compactness and consistency conclusions also hold on a closed
subfamily containing the truth, including when comparing the full
maximum to a restricted face maximum.
