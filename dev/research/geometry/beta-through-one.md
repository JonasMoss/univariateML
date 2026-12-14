# Both beta endpoints through shape one

[Four order statistics](endpoint-examples.md) ·
[Endpoint geometry](../evaluations/2026-12-14-twobeta-metric.md) ·
[Python implementation](endpoint_examples.py) · 14 December 2026

Let $X_i=\ell+wY_i$ with $Y_i$ iid $\mathrm{Beta}(a,b)$,
$w=r-\ell>0$ and both shapes unknown in a specified compact
positive rectangle $K$. The target is **both endpoints together**.
One shape can pass through one while the other moves independently.
If either shape is below one the likelihood can diverge as a
support end approaches a data extreme. The following procedure
requires no likelihood fit.

* At every $n\ge2$ the joint rectangle has coverage at least
  $1-\alpha$ uniformly in both endpoints and both shapes.
* For $K\subset(0,2)^2$ coverage tends uniformly to $1-\alpha$.
  Its side lengths are asymptotically those of a specific
  known-shape calibration, including in mean relative to the
  leading deterministic lengths. The two rates are $wn^{-1/a}$
  and $wn^{-1/b}$ with the actual row exponents.
* When both limiting shapes are at most one, the construction
  is locally sharp for the corresponding pair of asymptotic side
  caps. The lower bound allows arbitrary randomized regions.
  It also applies when a shape tends to one from above.
* Above one the rate still holds below two, but using the
  extremes alone can lose a constant. A [simulation](#numerical-check)
  shows the additional price of the finite-sample shape protection.

This addresses the crossing at **one**. The change of rate at
two is a separate issue. See the [joint fit study](../evaluations/2026-12-14-twobeta-fit.md)
for shape boxes strictly above one that cross two.

## Known-shape reference calculation

Write $Q_{a,b}(p)$ for the beta quantile and $F_{a,b}$ for its
CDF. Let $m,M$ be the sample minimum and maximum, $R=M-m$,
$u=(m-\ell)/w$, $v=(r-M)/w$. The two unobserved uniform gaps
$A=F_{a,b}(u)$ and $B=F_{b,a}(v)$ have
$$
 \Pr\{\max(A,B)>c\}=2(1-c)^n-(1-2c)_+^n.                        \tag{1}
$$
This follows by inclusion and exclusion on iid uniforms. At
known shapes take $c$ giving right side $\alpha$, $D_1=Q_{a,b}(c)$,
$D_2=Q_{b,a}(c)$. If $D_1+D_2<1$, on the good event both
physical gaps are bounded by $RD_j/(1-D_1-D_2)$ since
$R=w(1-u-v)$. We call these lengths the oracle in the numerical
comparison. The conversion to $R$ can itself add coverage.

## An implementable rectangle with unknown shapes

For $n\ge4$ let $\epsilon=\alpha/(2+\log n)$ and
$k=\min(\lfloor n/2\rfloor,\max(10,\lceil n/50\rceil))$.
The constants in this rank choice are tuning choices based on
exploratory grids. Finite-sample validity holds for every fixed
choice $2\le k\le\lfloor n/2\rfloor$, made before seeing the data.
Use the two interior order statistics through the fractions
$$
 z_1=(X_{(k)}-m)/R,\qquad z_2=(M-X_{(n-k+1)})/R.
$$
In uniform probability units let $A_k=F_{a,b}(Y_{(k)})$ and
$B_k=F_{b,a}(1-Y_{(n-k+1)})$. Define $l,h$ as the $\epsilon/4$
and $1-\epsilon/4$ quantiles of $\mathrm{Beta}(k,n+1-k)$.
Both $A_k,B_k$ are in $[l,h]$ with probability at least
$1-\epsilon$ by the union bound.

**The useful pivot is a ratio.** Conditional on $A_k,B_k$,
the two ratios $A/A_k$ and $B/B_k$ are independent
$\mathrm{Beta}(1,k-1)$ variables. The outermost $k-1$ uniforms
at each end, given the two inner boundaries, are independent
uniform samples on their respective segments before ordering.
Equivalently use independent groups of exponential spacings.
Consequently both ratios are at most
$$
 c=1-(1-\sqrt{1-\alpha+\epsilon})^{1/(k-1)}
$$
with probability $1-\alpha+\epsilon$. Here $c$ is a ratio cutoff
and differs from the absolute probability cutoff in (1).
By addition the four restrictions hold together with probability
at least $1-\alpha$.

Divide the shape rectangle into closed cells of side at most
$1/\sqrt n$ (any fixed positive multiple works). For a cell
$[a_-,a_+]\times[b_-,b_+]$ compute the following quantities for
the left side and repeat with the shapes interchanged for the
right side.
$$
 \begin{aligned}
 L_1&=Q_{a_-,b_+}(l),\qquad H_1=Q_{a_+,b_-}(h),\\
 y_1^*&=\begin{cases}H_1,&b_-<1,\\ L_1,&b_-\ge1,\end{cases}\\
 d_1&=Q_{a_+,b_-}\big(c F_{a_+,b_-}(y_1^*)\big)/y_1^* .
 \end{aligned}
$$
Keep cells satisfying on both sides
$$
 \frac{L_j(1-d_j)}{1-L_jd_j}\le z_j\le
        \frac{H_j}{1-H_{3-j}d_{3-j}}.                            \tag{2}
$$
Take the separate maxima over retained cells, using zero if none
survive, and return the rectangle
$$
 g_j=R z_j\max\frac{d_j}{1-d_j},\qquad
 [m-g_1,m]\ \times\ [M,M+g_2].                                   \tag{3}
$$
The grid bounds whole cells. There is no discretization error
allowance or multiplicity penalty per cell. The calibration table
has $O(n)$ entries for a fixed box and can be reused for any
number of datasets of that size.

### Proof of coverage

On the simultaneous good event, a cell containing the true shapes
has $L_1\le y=Y_{(k)}\le H_1$ because beta quantiles increase
in the first shape and decrease in the second by the monotone
likelihood ratio. For $0<t<1$ the CDF
$F_{a,b}(yt)/F_{a,b}(y)$ has density proportional to
$$
 t^{a-1}(1-yt)^{b-1}.
$$
Its $c$ quantile bounds $u/y$ from above since $A/A_k\le c$.
It is increasing in $a$ and decreasing in $b$. At $a_+,b_-$
it increases in $y$ when $b_-<1$ and decreases when $b_->1$,
as seen by taking the density ratio for two values of $y$.
At $b_-=1$ it is independent of $y$. This explains the switch
in the corner formula and proves $u\le d_1 y$ in every case.
The right side similarly gives $v\le d_2 H_2$.

Now $z_1=(y-u)/(1-u-v)$ is at least
$y(1-d_1)/(1-y d_1)$ by setting $v=0$ and maximizing $u$.
It is at most $y/(1-v)$ by setting $u=0$, since $y\le1-v$.
This proves (2). Finally $wu\le w(y-u)d_1/(1-d_1)$, giving
(3) for the true cell and hence for the separate maxima.
The proof covers a continuum of nuisance shapes with four sample
ranks and no simulation in the calibration.

### Small-sample fallback

For $n=2,3$ use a range bound. If the box is
$[a_0,a_1]\times[b_0,b_1]$, the beta density is
bounded above by $y^{a_0-1}(1-y)^{b_0-1}/\mathrm B(a_1,b_1)$.
Take $p=(1-\min(a_0,b_0,1/2)/2)^{-1}>1$ and let $C$ be
this envelope's $L^p$ norm, finite by the choice of $p$.
Choose $d=(\alpha/C)^{1/(1-1/p)}/2$. Conditional on the first
observation, the probability that the second lies within $d$
of it in unit coordinates is at most $C(2d)^{1-1/p}=\alpha$
by Hölder. Thus $R\ge wd$ with probability at least $1-\alpha$.
Take both physical gaps bounded by $R/d$. This can be extremely
wide. It is a coverage safeguard only. For the default box
$[1/2,3/2]^2$ it is inactive at all sample sizes in the table.
Constant samples are null under the model.

## Uniform size and limiting coverage

Let $a_1^*=a,a_2^*=b$ denote the actual row shapes here, and put
$$
 t_\alpha=-\log(1-\sqrt{1-\alpha}),\qquad
 s_j=w\left(\frac{a_j^*\mathrm B(a,b)}{n}\right)^{1/a_j^*}.
$$
For $K\subset(0,2)^2$ we claim, in probability and in $L^1$
uniformly on the box and over all locations and widths,
$$
 g_j/s_j=t_\alpha^{1/a_j^*}+o(1).                                \tag{4}
$$
Write $p_0=1/50$. Then $k/n\to p_0$ and $kc\to t_\alpha$.
Uniformly on the box,
$F_{a,b}(x)=x^a(1+O_K(x))/(a\mathrm B(a,b))$ near zero.
Varying either shape by $o(1/\log n)$ changes quantiles at
probabilities of order $1/n$ by a relative $o(1)$ by taking
logarithms. For all cells, $L_1,H_1$ tend uniformly to their
respective central quantiles at $p_0$, bounded away from zero
and one. The same holds for the reflected side. Thus every
$d_j$ is $o(n^{-1/2})$ since the largest shape is strictly
below two.

**Localization of surviving cells.** Both $l,h$ are $p_0+O(\sqrt{\log n/n})$ by binomial concentration,
and their distances below and above $p_0$ in standard-error
units tend to infinity by the uniform order-statistic CLT
(or the binomial CLT with the two indicated ranks). The
observed $z_j$ differ from the two corresponding population
quantiles at $p_0$ by
$O_P(n^{-1/2})$ uniformly. This follows from uniform order
statistics, the bounded central quantile derivatives and
$u+v=o_P(n^{-1/2})$. In particular the true cell passes (2)
with probability tending to one, even without requiring the
fixed-probability ratio event.

The map $(a,b)\mapsto(Q_{a,b}(p_0),Q_{a,b}(1-p_0))$ has a
Lipschitz inverse on its image on $K$. To see injectivity,
two distinct beta densities cross at most twice, since their
log ratio is a constant plus a linear combination of $\log y$
and $\log(1-y)$ with derivative having at most one zero.
Two common quantiles would force equal integrals on three
disjoint intervals and hence at least three crossings. The
same argument applied to a nonzero directional derivative of
the density proves nonsingularity of the quantile Jacobian.
The centered linear combination of log terms is nonconstant.
Compactness, smoothness and the uniform lower bound on the
smallest singular value now give the inverse bound, first for
nearby pairs by Taylor expansion, then for separated pairs.

Consequently (2) places every surviving shape within
$O_K(\sqrt{\log n/n})$ of truth with high probability. In fact
the exceptional probability can be made $O(n^{-D})$ for any
fixed $D$ by increasing the constant. Apply binomial tails
to the two central uniforms, and bound the two extreme gaps
by $C_D\log n/n$ in probability units, using (1). These bounds
also give $R/w\to1$. For every retained cell on these events, $y_1^*$ and $z_1$
both differ from the true $Q_{a,b}(p_0)$ by $o(1)$. Hence
$n c F_{a_+,b_-}(y_1^*)\to t_\alpha$ uniformly there. The
tail expansion gives
$$
 \frac{R z_1}{s_1}\frac{d_1}{1-d_1}
       =t_\alpha^{1/a}+o(1).
$$
Repeat on the right. Since some cell survives with probability
tending to one, this proves convergence in probability in (4).
On the high-probability localization events the two ratios are
bounded, including when the screen is empty. Everywhere else
the size ratios grow at most polynomially in $n$ by the box
bounds on the quantiles. Choose $D$ large enough to obtain
$L^1$ convergence. The known-shape reference has the same
first-order length since $n$ times its cutoff from (1) tends
to $t_\alpha$.

Finally $(nA,nB)$ tends to independent unit exponentials by
uniform spacings. By (4), transforming the random gap bounds
back into probability units gives $nF_{a,b}(g_1/w)\to t_\alpha$
and the reflected counterpart in probability. The limiting
joint coverage is $(1-e^{-t_\alpha})^2=1-\alpha$ even though
the bounds use the same data as the extremes.

## Sharp coverage when both limiting shapes are at most one

Suppose the row shapes tend to $a_*,b_*\in(0,1]$. In the units
$s_j$ just defined, with projected diameters at most $d_1,d_2>0$
in probability, the best local asymptotic worst-case coverage is
$$
 (1-e^{-d_1^{a_*}})(1-e^{-d_2^{b_*}}).                            \tag{5}
$$
Here the caps mean probability of exceeding $d_j+\eta$ tending
to zero for each $\eta>0$ uniformly on each fixed local box.
The local criterion uses increasing boxes of independent
endpoint displacements in baseline units, after taking sample
limits. A lower bound on failure with the shapes held at their
row values applies also with nuisance shapes free. The upper
procedure adapts to all moving shapes in the specified box.
For arbitrary $d_j$ one may take the rectangles anchored at the
extremes with sides $d_j$ times consistent estimates of $s_j$.
For example use the midpoint of the first surviving shape cell
and replace $w$ by $R$, with zero sizes on an empty screen.
Equation (4) attains (5) for $d_j=t_\alpha^{1/a_j^*}$ in the
limit and adds finite-sample honesty. Different allocations
between sides are possible. This is not an optimality assertion
for area or expected perimeter.

### Why a diverging likelihood still allows a sharp answer

In the two inward coordinates relative to the baseline endpoints
and divided by $s_1,s_2$, move the boundaries by $h_1,h_2$,
respectively. Reversing the right axis makes the two signs agree.
At each bounded box of shifts the limit consists of independent
Poisson processes on the line with intensities
$$
 a_*(y-h_1)_+^{a_*-1}\,dy,\qquad
 b_*(y-h_2)_+^{b_*-1}\,dy.                                       \tag{6}
$$
Powers here vanish to the left of the boundary even for negative
exponents. Use either version at the single contact point.

**Direct comparison.** This argument gives (6) for fixed row
shapes tending to any two values strictly between zero and two.
It avoids continuity of a likelihood field at contact. Normalize
the baseline support to $[0,1]$ and write $\delta_j=s_j/w$.
For $|h_j|\le M$ retain the two windows $[-M,T]$ in the respective
coordinates, $T>2M+1$. They are disjoint for large $n$. The
left mean intensity in its window is
$$
 a(y-h_1)_+^{a-1}(1-\delta_1 y-\delta_2 h_2)^{b-1}
 (1-\delta_1 h_1-\delta_2 h_2)^{1-a-b}.
$$
It converges in $L^1$ uniformly over the box by shifting to
$y-h_1$ and dominating the singularity by an integrable power.
The right expression is symmetric. The count retained is
binomial with success probability $O_T(1/n)$, and given the
count the marks are iid from the normalized restricted law.
Coupling each Bernoulli with a Poisson of the same mean costs
$O_T(1/n)$ in total over the row. Matching common intensity
then gives convergence in total variation to the two window
processes.

For reverse simulation draw the remaining observations from
the **baseline** law conditioned on the middle interval
$[T\delta_1,1-T\delta_2]$, and randomly permute. Handle impossible
counts arbitrarily. To see the cost, the log density ratio on
this middle interval is bounded in absolute value by
$C_M(\delta_1/x+\delta_2/(1-x))$ by expanding the three
positive factors of the density. This bound is uniformly
bounded for $T>2M+1$. The squared root discrepancy integrated
there, multiplied by $n$, is bounded by
$$
 C_M n\{\delta_1^2 (T\delta_1)^{a-2}
           +\delta_2^2(T\delta_2)^{b-2}\}
 \le C'_M(T^{a-2}+T^{b-2}).
$$
Indeed split at $1/2$ and integrate the two squared terms against
the baseline density. Normalizing on the middle interval changes
the bound by at most a constant since both masses tend to one
and normalization of vectors away from zero is Lipschitz.
Tensorization makes the total variation error vanish as
$T\to\infty$ after $n\to\infty$. Finally complete either limiting
window with independent baseline Poisson tails. The squared
difference of intensity roots on the tail integrates to
$O_M(T^{a_*-2}+T^{b_*-2})$ by differentiation. The
[Poisson affinity argument](symmetry.md#translated-fractional-poisson-process)
gives the same vanishing comparison error. This proves two-way
comparison on bounded boxes with the shapes held fixed at their
drifting values. It does not invoke the earlier likelihood
expansion restricted to shapes above one.

**Optimal action.** In either limiting process write $p$ for
its exponent parameter, $T_1$ for the first point and
$X=T_1-h$. Then $\Pr(X>x)=e^{-x^p}$ for $x\ge0$. Conditional
on the subsequent configuration relative to $T_1$ up to distance
$R_0$, its density is proportional to
$$
 x^{p-1}e^{-(x+R_0)^p}\prod_{0<z_i\le R_0}(x+z_i)^{p-1},
 \qquad x>0 .
$$
This is the same [first-arrival calculation](nested-location.md#the-translated-poisson-endpoint)
with intensity constant $p$. When $p\le1$ it is decreasing.
Thus the interval $[0,d]$ captures the largest conditional mass
among intervals of length $d$. This remains true given the full
relative configuration. Apply martingale convergence to all
rational intervals, then approximate arbitrary closed intervals
from outside and use right continuity of the anchored mass.

For both processes the conditional distributions factor. A region
of bounded projected widths lies inside a rectangle of those
widths. Reflecting about the first points gives maximal conditional
mass for $[0,d_1]\times[0,d_2]$ in gap coordinates. To bound even
nonequivariant rules, average over uniform shifts on $[-M,M]^2$.
Substitute the first points for the shifts at fixed gaps, as in
the [translation argument](symmetry.md#one-estimate-for-all-precisions).
On $[-M-\sqrt M,M+\sqrt M]^2$ drop the prior-box restriction
inside the gap integral, at a volume factor $(1+1/\sqrt M)^2$.
Outside charge the probability that either gap exceeds $\sqrt M$.
Send $M$ to infinity. This proves (5) in the limit. Simulate
sample rules in reverse at fixed $M$, charging one for exceeding
either enlarged cap, then send $M\to\infty$ and $\eta\downarrow0$.
For given bounded shifts the true width divided by baseline width
tends uniformly to one, so using the current $s_j$ yields the same
caps.

For $1<p<2$ the conditional density is instead log-concave.
One cannot infer optimality of anchoring at the extreme by the
preceding argument. At fixed $d>0$ a shift of the gap interval
slightly right already improves its **unconditional** Weibull
mass, since the density is zero at zero and positive at $d$.
The finite-sample procedure prioritizes protection across one.

## Numerical check

Use [the same seeded replay](check_endpoint_examples.py) as in
the [Tukey calculation](endpoint-examples.md#numerical-check).
Here $K=[0.5,1.5]^2$, $\alpha=0.05$, with 10,000 replicates per
cell. The final column takes the larger of the two ratios of mean
side length to mean known-shape reference length. The reference
uses (1) at $\alpha$ without a shape screen. The table includes
a moving pair $a=1-0.5/\log n$, $b=1+0.5/\log n$.

| $n$ | Shapes | Joint coverage | Larger length ratio |
|---:|---|---:|---:|
| 100 | $(0.5,0.5)$ | .9989 | 6.27 |
| 100 | $(1,1)$ | .9959 | 2.51 |
| 100 | $(1.5,0.5)$ | .9810 | 3.28 |
| 1,000 | $(0.5,0.5)$ | .9913 | 2.63 |
| 1,000 | $(0.8,1.2)$ | .9908 | 2.08 |
| 1,000 | Moving pair | .9926 | 2.21 |
| 1,000 | $(1,1)$ | .9924 | 2.22 |
| 1,000 | $(1.5,1.5)$ | .9556 | 1.25 |
| 10,000 | $(0.5,0.5)$ | .9879 | 2.01 |
| 10,000 | Moving pair | .9878 | 1.48 |
| 10,000 | $(1,1)$ | .9876 | 1.46 |
| 10,000 | $(1.5,1.5)$ | .9562 | 1.06 |

The replay checks all 18 cells, verifies every simulated success
promised by the proof events and checks affine equivariance.
These are exploratory grids also used to select the rank rule.
The binomial standard error near 95 percent is about 0.22 percentage
points. The conservative bound is easy to evaluate, but its
small-sample cost for subunit shapes is a serious limitation.
The ratios concern expected lengths, not the ratio on one dataset.
A useful next calculation would optimize the shape protection at
moderate $n$, holding the finite-sample coverage constraint fixed.
