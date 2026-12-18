# Which contact wins for Tukey lambda with known scale and shape?

Written proof, 13 December 2026. This completes the contact comparison
left open in the [rate report](2026-12-06-asymp-rate2-report.md#tukey-lambda-held-shape-and-scale).
Update, 18 December. The [Lean estimator proof](../asymptotics-coverage/two-endpoints.md#tukey-contact-competition)
now establishes existence and the location limit below. In the U-shaped
regime it compares the signs directly by reflection. The joint result
(1) including the normalized log likelihood difference and the conditional
limits below remain written proofs.

**Result.** For every fixed $\lambda>1$ other than two, with
$\sigma>0$ and $\lambda$ held at truth, the global location fit obeys
$$
 n(\hat\mu-\mu_0)/\sigma\ \Rightarrow\ {\rm Laplace}(0,1).
$$
The fit chooses between the two feasible contacts by an asymptotically
fair sign independent of both extreme gaps. At $\lambda=3/2$ the
log likelihood difference changes its scale and limit law. The
location limit stays the same. At the two uniform representations
$\lambda=1,2$ the whole feasible interval maximizes the likelihood.

## Coordinates and claims

Use the [Tukey lambda](../../../univariateML-cpp/include/cppunivariate/distributions/tlambda/README.md)
quantile and closed-support density convention. Only location is free.
Put
$$
 p=\lambda-1,\qquad W=2/\lambda,\qquad Y=(X-\mu_0)/\sigma+1/\lambda .
$$
For $p>0$ the quantile of $Y$ on $[0,W]$, its derivative, the density
and its logarithm are
$$
 Q(u)=\frac{1+u^\lambda-(1-u)^\lambda}{\lambda},\qquad
 D(u)=u^p+(1-u)^p,\qquad f(Q(u))=1/D(u),\qquad \ell=\log f.
$$
In particular $f$ is symmetric about $W/2$, bounded above and away
from zero, and $f(0)=f(W)=1$. Take iid observations and define
$$
 A_n=nY_{(1)},\quad B_n=n(W-Y_{(n)}),\quad T_n=A_n+B_n,\quad \delta=T_n/n.
$$
The exact feasible interval for $v=n(\mu-\mu_0)/\sigma$ is
$[-B_n,A_n]$. The positive end puts the **lower** support boundary
at the minimum. Let
$$
 L_n(v)=\sum_i\ell(Y_i-v/n),\qquad \Delta_n=L_n(A_n)-L_n(-B_n).
$$
An additive constant has been dropped. The criterion is continuous
on this compact interval. Take any measurable global maximizer
$\hat v_n$, for example the leftmost one. Measurability follows by
mapping the interval affinely to $[0,1]$ and testing equality of the
maxima on rational initial subintervals and on the whole interval
using dense grids.

For $p>0$, $p\ne1$, define $b_n$ by the following table. Then jointly
$$
 (A_n,B_n,b_n\Delta_n,\hat v_n)
 \Rightarrow (A,B,H_T,A1_{\{H_T>0\}}-B1_{\{H_T<0\}}),\qquad T=A+B, \tag{1}
$$
where $A,B$ are independent mean-one exponentials. Independently draw
a standard normal $G$ and two independent rate-one Poisson processes
$N_+,N_-$ on $(0,\infty)$.

| Shape | $b_n$ | $H_T$ |
|---|---:|---|
| $1<\lambda<3/2$ | $n^p$ | $\displaystyle\int_0^\infty ((x+T)^p-x^p)(N_+-N_-)(dx)$ |
| $\lambda=3/2$ | $\sqrt{n/\log n}$ | $TG/\sqrt2$ |
| $3/2<\lambda<2$ or $\lambda>2$ | $\sqrt n$ | $T\sqrt{I_p}\,G$ |

Use a common upper cutoff tending to infinity in conditional mean
square for the Poisson difference. In the last row
$$
 I_p=\int_0^W \ell'(z)^2 f(z)\,dz
     =\int_0^1\frac{D'(u)^2}{D(u)^4}\,du\in(0,\infty).
$$
This is the interior score variance. Moving a positive-density support
boundary precludes ordinary regular location inference.

With probability tending to one the global maximizer is unique and
equals $A_n$ when $\Delta_n>0$ and $-B_n$ when $\Delta_n<0$.
For $1<\lambda<2$ this holds almost surely for every $n\ge3$.
The contact indicators converge jointly with (1). Conditional on any
$A,B>0$, $H_T$ is symmetric and atomless, so its sign is fair and
independent of $(A,B,|H_T|)$. This gives the density
$e^{-|v|}/2$ for the limiting location. Marginal fairness of the
contact comparison by sample reflection alone would not suffice
to give this density.

## 1. Global reduction

For fixed $a,b\ge0$ the probability that $A_n>a,B_n>b$ is the $n$th
power of the mass between $a/n$ and $W-b/n$. It tends to $e^{-a-b}$
by the endpoint densities. This is the standardized interval limit of
[TukeyHeldScaleJumpBounds](../../lean/Asymptotics/Families/TukeyHeldScaleJumpBounds.lean).

In the interior
$$
 \ell'(Q(u))=-D'(u)/D(u)^2,\qquad
 \ell''(Q(u))=-D''(u)/D(u)^3+2D'(u)^2/D(u)^4 .
$$
For $0<p<1$ the second derivative is strictly positive, so continuity
and strict convexity exclude all interior maxima. This is the
[exact contact selection result](../../lean/Asymptotics/Families/TukeyHeldScaleSelection.lean).

For $p>1$ the first derivative extends continuously to the endpoints
with bounded variation. Indeed $D'$ is bounded and $D''$ is integrable
since its only possible singularities have exponent $p-2>-1$.
The location score $s=-\ell'$ is centered by symmetry and has finite
positive variance $I_p$ since $p\ne1$. Extend it constantly past
the endpoints. For fixed $K$, the expected sum of the oscillations of
$s$ on $[Y_i-K/n,Y_i+K/n]$ is at most
$2K\|f\|_\infty\operatorname{TV}_{[0,W]}(s)$, using total variation
and Fubini. Thus uniformly for $|v|\le K$ the shifted score sum
differs from its value at zero by $O_p(1)$. At zero, divided by
$\sqrt n$, that sum has a nondegenerate centered normal limit. Its
sign therefore persists over the feasible interval with probability
tending to one by tightness of $A_n,B_n$. Since $L_n'$ is the shifted
sum divided by $n$, strict monotonicity gives the global reduction.
This recovers the bounded variation argument and contact limit in
[TukeyJumpVariation](../../lean/Asymptotics/Families/TukeyJumpVariation.lean).

## 2. Conditioning removes the two extreme terms

Condition on $A_n=a,B_n=b$ and put $s_0=a/n$, $t_0=b/n$,
$\delta=s_0+t_0$. We work with $s_0,t_0>0$ and $\delta<W$.
For an observation at distance $z$ above the sample minimum its
contribution to $\Delta_n$ is
$$
 h_\delta(z)=\ell(z)-\ell(z+\delta),\qquad 0\le z\le W-\delta.
$$
This function changes sign under $z\mapsto W-\delta-z$. The two
sample extremes therefore cancel **exactly**. The remaining $n-2$
observations, unordered and measured from the minimum, have the iid
truncated density
$$
 g(z)=f(z+s_0)\bigg/\int_0^{W-\delta}f(y+s_0)\,dy .
$$
This follows by factoring the order-statistic density. For $0<p<1$
strict convexity makes $h_\delta$ strictly decreasing. The conditional
sum is atomless for $n\ge3$, proving the finite-sample uniqueness claim.
At $n=2$ the cancellation gives a tie in the U-shaped range.

The conditional law is close to a symmetric one even for $p<1/2$.
Replace $s_0$ in both places in $g$ by $\delta/2$ and call the result
$g_0$. For $0<p<1$, $Q(u)\sim u$ at zero and
$$
 \ell(z)=-z^p+o(z^p),\qquad \ell'(z)\sim-pz^{p-1}\qquad (z\downarrow0).
 \tag{2}
$$
These follow from $D(u)=1+u^p+O(u)$ and the derivative formula.
The corresponding quantile pole and squared envelope are proved in
[Rate2TukeyContactPole](../../lean/Asymptotics/Families/Rate2TukeyContactPole.lean)
and [Rate2TukeyScoreEnvelope](../../lean/Asymptotics/Families/Rate2TukeyScoreEnvelope.lean).
For $p>1$ the log derivative is bounded.

For small $\delta$, on $0\le z\le(W-\delta)/2$ the oscillation of
either $f$ or $\ell$ on $[z,z+\delta]$ is bounded by a constant times
$$
 e_\delta(z)=
 \begin{cases}
 \min\{\delta^p,\delta z^{p-1}\},&0<p<1,\\
 \delta,&p>1.
 \end{cases}
$$
Integrate the derivative bound from (2) and use boundedness away from
the edges. Use reflection on the other half. The integral of the square
over the first half is bounded up to a constant by
$$
 \begin{cases}
 \delta^{2p+1},&0<p<1/2,\\
 \delta^2\log(1/\delta),&p=1/2,\\
 \delta^2,&p>1/2 .
 \end{cases} \tag{3}
$$
This follows by splitting at $z=\delta$. The same bound holds for
$\int(\sqrt g-\sqrt{g_0})^2$. Indeed the densities are bounded below
uniformly, their normalizers tend to one, and the squared difference
of normalizers is bounded by a constant times the integrated squared
oscillation by Cauchy–Schwarz.

For bounded $a+b$ each bound in (3) times $n$ tends uniformly to zero.
The squared Hellinger distance of the product laws is at most $n$
times the one-observation distance squared, by multiplying affinities.
Thus the conditional product laws agree up to $o(1)$ in total variation.
In particular the fair sign under $g_0$ already proves the conditional
selection law for the U-shaped range. The following step computes the
entire height difference.

## 3. Three conditional height laws

Take any deterministic sequence of the two conditioning values with
$a\to a_*>0$, $b\to b_*>0$, and write $t=a_*+b_*$. Use $g_0$ by
section 2. The summands are independent and exactly symmetric.

**Finite variance, $p>1/2$ and $p\ne1$.** On the first half of the
interval, $h_\delta/\delta$ tends pointwise in the interior to
$-\ell'$. The envelope in section 2 after division by $\delta$ is
square integrable uniformly, using $z^{p-1}$ when $p<1$. The two
halves contribute equally by reflection, and $g_0$ tends to $f$
in the interior. Thus $E_0 h_\delta^2\sim \delta^2 I_p$.
Moreover $\sqrt n\sup|h_\delta|=O(\sqrt n\,\delta^{\min(p,1)})=o(1)$.
The independent triangular array CLT gives $H_t=t\sqrt{I_p}G$.

**Critical variance, $p=1/2$.** On $K\delta\le z\le\eta$ the ratio
$h_\delta(z)/(\delta p z^{-1/2})$ is uniformly as close to one as
desired by taking $K$ large and $\eta$ small, then $n$ large.
Integrate (2) from $z$ to $z+\delta$ and use
$1\le(z+\delta)/z\le1+1/K$. Also $g_0$ is uniformly close to one
there. The portions below $K\delta$ and above $\eta$ on the first
half contribute $O_{K,\eta}(\delta^2)$ to the second moment by the
envelope. Thus
$$
 E_0 h_\delta^2\sim 2p^2\delta^2\log(1/\delta).
$$
Since $b_n\sup |h_\delta|=O(1/\sqrt{\log n})$, the CLT now gives
variance $2p^2t^2=t^2/2$.

**Poisson difference, $0<p<1/2$.** For each $x\ge0$,
$$
 n^p h_\delta(x/n)\longrightarrow k_t(x)=(x+t)^p-x^p.
$$
By symmetry the single-summand characteristic function at frequency
$u$ after scaling is real. Subtract one and multiply by $n$ to get
$$
 2\int_0^{n(W-\delta)/2}
  \left[\cos\big(u n^p h_\delta(x/n)\big)-1\right]g_0(x/n)\,dx
 \ \longrightarrow\ 2\int_0^\infty[\cos(u k_t(x))-1]\,dx.
$$
Indeed the absolute integrand is bounded by a constant times
$\min(1,x^{2p-2})$ by section 2. Raising the original characteristic
function to the $(n-2)$nd power exponentiates the limiting expression.
This is the characteristic function of the stated Poisson difference.
The two positive integrals generally diverge separately. Their common
cutoff difference converges in mean square since $\int k_t^2<\infty$
and the two mean terms cancel. This law is non-Gaussian, as the fourth
cumulant $2\int k_t^4$ is strictly positive and finite.

The law is atomless. In $(0,R)$, condition on the number of positive
process points. Given at least one, leave one uniformly labeled point
unrevealed and condition on the others and everything outside that
window, as well as the negative process. Its contribution has no atom
because $k_t$ decreases strictly. Any possible atom is therefore bounded
by $e^{-R}$, which tends to zero.

These conditional calculations give (1). For example couple the two
extreme gaps to converge almost surely by their joint weak convergence.
On each path with positive finite limits the conditional laws above
converge, so bounded continuous tests converge after integration.
The height has no mass at zero. Therefore the sign, contact indicators
and global maximizer follow by the global reduction and the continuous
mapping theorem, with any exceptional samples of vanishing probability
discarded.

## 4. Comparisons with the score and the two uniform shapes

For the Gaussian rows one can also compare the measured contact gap
with the score on the **same** sample. Write $S_n=-\sum_i\ell'(Y_i)$.
Then
$$
 b_n(\Delta_n-\delta S_n)\ \longrightarrow_p\ 0. \tag{4}
$$
For $p>1$ integrate the bounded-variation estimate in section 1 over
the feasible interval. For $1/2\le p<1$ work on $T_n\le K$ and
write $h=K/n$. Within distance $2h$ of either true endpoint there
are $O_p(1)$ observations, each with contrast $O(h^p)$ by the
derivative bound. The absolute score terms on that layer multiplied
by $h$ have expectation in sum $O(nh^{p+1})$. Off the layer the
error per observation is bounded by $C h^2 z^{p-2}$, with $z$ its
distance to the nearer true endpoint. This follows by the second
derivative formula and $Q(u)\sim u$. The expected sum of these bounds
is $O(nh^{p+1})$ again. Thus the error on this event is $O_p(n^{-p})$
for fixed $K$, negligible even at $p=1/2$ after the logarithmic
normalization. Let $K$ increase to obtain (4).

For the Poisson row one may also truncate the two series at equal
**ranks**. At rank $m$ each arrival time equals $m+O_p(\sqrt m)$
and the count up to $m$ is $m+O_p(\sqrt m)$. The discrepancy from
cutting at distance $m$ is $O_p(\sqrt m\,m^{p-1})=o_p(1)$ on each
side, since the unmatched points have distance at least $m/2$ with
probability tending to one. This and (4) explain the comparisons in
the [numerical check](2026-12-13-tukey-check.py). Finite truncation
and numerical likelihood evaluation cannot certify exact contact
selection. In particular, the unscaled height differences vanish.

Finally $\lambda=1$ and $\lambda=2$ both give a uniform law of
halfwidth $\sigma/\lambda$. The two parameterizations agree when
the scale at two is twice the scale at one, as proved in
[TukeyPrincipalAlias](../../lean/Asymptotics/Families/TukeyPrincipalAlias.lean).
By [TukeyHeldUniformLimits](../../lean/Asymptotics/Families/TukeyHeldUniformLimits.lean)
or the constant density directly, the whole interval $[-B_n,A_n]$
maximizes, and $\Delta_n=0$. The interval endpoints converge jointly
to $(-B,A)$ with independent exponentials of rate $1/W=\lambda/2$
by the same tail calculation. A midpoint choice has limit
$(A-B)/2$, Laplace of scale $1/\lambda$ in $n/\sigma$ units, whereas
always choosing the positive contact gives $A$. There is no
selection-independent single estimator law at either alias. All
limits here are for fixed held shapes, without uniformity as the
shape approaches either alias.
