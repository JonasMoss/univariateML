# The all-free SGED fit at a uniform law

Written proof, 13 December 2026. This completes the all-free transfer
left open in the [rate report](2026-12-06-asymp-rate2-report.md#all-free).
The [Lean results of 17 December](../asymptotics-coverage/written.md#free-skew-sged-at-uniform-truth)
prove the joint iid law on any nondegenerate bounded interval, the
four positive selection probabilities, conditional limits and the
probability of ordinary attainment. The formal joint report uses
temperatures and exact zero indicators. The extended skew and shape
transformations below are given in the written argument.

**Result.** Two independent Poisson optimizations give the joint limit
of the closed fit. They also determine which of four components wins
in the limit. In particular a single zero temperature predicts an
actual translated half-GED winner. This last assertion requires an
extra finite-sample argument, since a positive width fraction could
otherwise tend to zero.

## Model and closure

Take iid uniform observations on $[a,b]$, $B=b-a>0$, and work with
$X_i$ normalized to $[0,1]$. Use the [SGED fitting domain](../../../univariateML-cpp/include/cppunivariate/distributions/sged/README.md)
$\nu\ge1$, with both moments and skew free. At finite shape write
$c$ for the join, $W>0$ for total kernel width and
$w=1/(1+\xi^2)$ for the left fraction. The two side widths are
$s_L=wW$, $s_R=(1-w)W$. Define
$$
 t=n/\nu,\quad p=wt,\quad q=(1-w)t,\quad
 d_L=n(s_L-c),\qquad d_R=n(c+s_R-1).
$$
Thus $W=1+(d_L+d_R)/n$. The displacements point outward. Write
$Y_{jk,n}$ for the ordered depths $nX_i$ on the left and $n(1-X_i)$
on the right, in increasing order on each side. The normalized log
likelihood is
$$
 L_n=-n\log W-n\log\Gamma(1+t/n)-\sum_{j,k} r_{jk}^{\nu},
 \qquad r_{jk}=\left(1-\frac{Y_{jk,n}+d_j}{n s_j}\right)_+ . \tag{1}
$$
This is the [exact endpoint identity](../../lean/Asymptotics/Families/Rate2EndpointCriterion.lean).
The positive parts allow observations to cross the join.

Use the upper semicontinuous closure. At $s_j=0$ require
$Y_{j1,n}+d_j\ge0$ and charge zero penalty on that side. This gives
the right translated half-GED at $w=0$ and the left at $w=1$.
At $\nu=\infty$ set $t=p=q=0$, require both inequalities and charge
zero penalties. The result is uniform on the kernel interval, with
all representations of that interval identified. Violations have
value $-\infty$. Contact gives the limiting supremum even when the
family uses strict support. These conventions describe a closed
optimization, without asserting finite attainment on a limiting face
or accuracy of the numerical search.

For any nonconstant sample the closed maximum exists. Indeed, for
sample range $R_n>0$ the total penalty at finite shape is at least
$(R_n/W)^\nu$ by the extreme observations, including on a half face.
This gives uniform escape to $-\infty$ as $W\downarrow0$. The bounded
gamma term and $-n\log W$ exclude $W\to\infty$, then the extreme
observations exclude $|c|\to\infty$. On the remaining compact chart
including $1/\nu=0$ the criterion is upper semicontinuous. A strict
violation at a vanishing width or infinite shape gives diverging
penalty, and at contact dropping nonnegative penalties gives the
upper bound. A finite-shape half face is approached by adding a
vanishing width at fixed join and fixed opposite width. A feasible
uniform interval can be represented at $w=1/2$ and enlarged slightly
before letting shape diverge. Hence this maximum equals the supremum
over finite positive widths and finite shape. One can take any
measurable optimizer, for instance by measurable selection on compact
boxes exhausting the chart (the graph at the supremum is Borel by
the countable dense interior comparison and has compact sections
on each box).

## Joint law

Let $E_{jk}$, $k\ge1$, be the ordered arrivals of independent rate-one
Poisson processes for $j=L,R$. Write $\gamma$ for Euler's constant.
For each side maximize over $u\ge0$ the function
$$
 H_j(0)=E_{j1},\qquad
 H_j(u)=u(\gamma-1+\log u-\log A_j(u)),\qquad
 A_j(u)=\sum_{k\ge1}e^{-E_{jk}/u}\quad(u>0).
$$
Call the maximizers $P,Q$ respectively and set $U_L=P,U_R=Q$.
Define
$$
 D_j=\begin{cases}
 -E_{j1}, & U_j=0,\\
 U_j\log(A_j(U_j)/U_j), & U_j>0.
 \end{cases}
$$
The [scalar Poisson maximum](../../lean/Asymptotics/Families/Twopiece4GedGlobalPoisson.lean)
exists and is unique almost surely, including the comparison with zero.
The scalar profile there uses the first arrival and the remaining
arrivals written as first arrival plus second spacing plus successive
offsets. This is precisely the above exponential race. The
[product theorem](../../lean/Asymptotics/Families/Rate2IndependentEdges.lean)
gives joint uniqueness.

**Theorem.** For every measurable closed maximum, jointly,
$$
 (\hat p,\hat q,\hat d_L,\hat d_R,\max L_n)
 \ \Rightarrow\ (P,Q,D_L,D_R,H_L(P)+H_R(Q)).
$$
One may append the indicators of $\hat p=0$ and $\hat q=0$ with
limits the indicators of $P=0$ and $Q=0$. Put $\pi_0=\Pr(P=0)$.
Then $0<\pi_0<1$, and the limiting probabilities are

| Closed component | Condition | Probability |
|---|---|---:|
| Uniform | $P=Q=0$ | $\pi_0^2$ |
| Right translated half-GED | $P=0<Q$ | $\pi_0(1-\pi_0)$ |
| Left translated half-GED | $Q=0<P$ | $\pi_0(1-\pi_0)$ |
| Finite shape and positive widths | $P,Q>0$ | $(1-\pi_0)^2$ |

The joint law in reported units is
$$
 \left(
 \frac nB\left(\hat\mu-\frac{a+b}{2}\right),
 \frac nB\left(\hat\sigma-\frac B{\sqrt{12}}\right),
 \frac n{\hat\nu}
 \right)
 \Rightarrow
 \left(
 \frac{D_R-D_L-\gamma(Q-P)}2,
 \frac{D_L+D_R-\gamma(P+Q)}{\sqrt{12}},
 P+Q
 \right).
$$
Conditionally on each nonuniform component append
$\hat\nu/n\Rightarrow1/(P+Q)$ and
$\hat\xi\Rightarrow\sqrt{Q/P}$ in the extended positive line,
including zero and infinity. Restrict all limits to the corresponding
event in the table. The uniform fit does not identify skew. With a
fixed reporting convention there, append that same constant on the
double-zero event. The uniform winner has the ordinary sample midpoint
and range divided by $\sqrt{12}$. Its limiting moment errors retain
their unselected uniform-candidate law because subtracting $E_{j1}$
from $H_j$ removes the first spacing at every temperature, independently
of the subsequent spacings.

## Proof

### Localization and coupling

The best uniform value $-n\log R_n$ is strictly positive almost surely.
The [competitive localization theorem](../../lean/Asymptotics/Families/Twopiece3SgedUniformTight.lean)
makes $(d_L,d_R,t)$ tight simultaneously for all interior fits of
nonnegative value. Any winning half face can be approached with
strictly positive value by the interior approximation above, hence
obeys the same bounds by closure. A winning uniform has exactly the
sample endpoints, whose scaled depths are tight.

There is also a deterministic gap. At a finite-shape maximum, varying
both widths proportionally at fixed join gives total penalty $t$,
including on a half face. Thus $R_n/W\le t^{1/\nu}$. Comparison with
the uniform and convexity of $\log\Gamma$ give
$$
 0\le L_n+n\log R_n\le t(\log t+\gamma-1).
$$
Consequently $t\ge e^{1-\gamma}$ whenever $t>0$ at a maximum.

For a joint coupling take two independent infinite sequences of
standard exponential spacings, with partial sums $E_{jk}$. Fill
the first $\lfloor(n+1)/2\rfloor$ spacings from the left sequence
and the remainder in reverse order from the right. Divide by their
total to obtain the $n+1$ uniform spacings, by the Dirichlet law.
Permute the observations independently if needed. The strong law
gives $Y_{jk,n}\to E_{jk}$ almost surely at every fixed index, and
eventually $Y_{jk,n}\ge k/4$ for all sufficiently large $k\le n$
on both sides. Indeed up to the split use convergence of the partial
sum averages to one and of the total divided by $n$ to one. Beyond
the split use monotonicity and the depth at the split, asymptotic
to $n/2$.

### Transfer through a vanishing side

Work on such a path. Consider any sequence along which $(d_L,d_R,p,q)$
converges to finite $(d_L^*,d_R^*,u_L,u_R)$. Then $W\to1$ and
$t s_j\to u_j$. The smooth part of (1) tends to
$-d_L^*-d_R^*+\gamma(u_L+u_R)$.

At $u_j>0$ the power at each fixed mark tends to
$\exp(-(E_{jk}+d_j^*)/u_j)$ by expansion of the logarithm. For
$Y_{jk,n}>D\ge |d_j|$ it is bounded by
$\exp(-(Y_{jk,n}-D)/M)$ whenever $t s_j\le M$ with $M>0$.
Thus the whole sum converges by the pathwise geometric tail bound.
At $u_j=0$, a violation $E_{j1}+d_j^*<0$ forces the criterion to
$-\infty$. Indeed a violation by $\epsilon>0$ gives at least
$1+\epsilon/(t s_j)$ by Bernoulli's inequality on a positive side,
and is infeasible on a hard side. Otherwise use the upper bound
obtained by dropping that penalty, including at equality.

The resulting upper limit is bounded by the sum of
$$
 \begin{cases}
 -d+\gamma u-A_j(u)e^{-d/u}, & u>0,\\
 -d, & u=0,\ d\ge-E_{j1},\\
 -\infty, & \text{otherwise}.
 \end{cases}
$$
For each fixed $u$ the maximizing $d$ is unique by strict concavity
or the hard constraint. Substitution gives exactly $H_j(u)$.

Conversely recover the two optimal coordinates together. If $P+Q>0$
take $t=P+Q$, $w=P/t$, using $d_j=D_j$ on positive sides and
$d_j=-Y_{j1,n}$ on a hard side. The latter is an allowed exact
contact at a ratio boundary. Define $W$ by the displacement identity
and $c=wW-d_L/n$. This is feasible eventually and achieves convergence
to the sum of profiled maxima. For $P=Q=0$ take the sample range.
The recovery uses the closed chart and therefore also bounds the
interior supremum from below.

Every bounded subsequence of optimizers now has only the stated
possible cluster point by the upper bound, recovery and uniqueness.
On any fixed compact box the indicators of discrepancy by more than
$\epsilon$ for the selected optimizer inside the box thus vanish
almost surely, including for the optimal value. Tightness lets the
box grow after taking probabilities. This proves convergence in
probability on the coupling, hence the asserted weak convergence.

### Exact face selection

The deterministic gap handles $P=Q=0$. Suppose along a bounded
convergent subsequence that $p\to0$ and $q\to Q>0$. If both widths
are positive infinitely often, restrict to those indices. Then
$\nu\to\infty$. For $\nu>2$ differentiate (1) in each side width
and the join independently, writing $J_j(z)=\sum_k r_{jk}^z$.
The derivatives exist even at data on the join and give
$$
 J_L(\nu)=p,\qquad J_R(\nu)=q,\qquad
 \frac{J_L(\nu-1)}p=\frac{J_R(\nu-1)}q .
$$
Monotonicity of vector norms on the left and Hölder interpolation
between exponents $\nu/2$ and $\nu$ on the right imply
$$
 p^{-1/\nu}\le\frac{J_L(\nu-1)}p
 =\frac{J_R(\nu-1)}q
 \le\left(\frac{J_R(\nu/2)}q\right)^{2/\nu}.
$$
But $J_R(\nu/2)$ stays bounded by the positive-side argument with
twice the temperature. Hence $p\ge(q/J_R(\nu/2))^2$, a contradiction.
Reflection handles the other case. Positive limiting components
remain positive eventually. The same compact-box argument therefore
gives joint convergence of the indicators, even with arbitrary
selection among ties.

To see that both scalar outcomes occur, suppress $j$ and put
$S(u)=e^{E_1/u}A(u)$. Then
$H(u)-E_1=u(\gamma-1+\log(u/S(u)))$.
Choose $1<\alpha<e^{1-\gamma}$. With positive probability
$E_{k+1}-E_1\le\alpha k$ for all $k\ge1$. Indeed the centered
increments obtained by subtracting $\alpha$ have negative drift,
so future partial sums have finite supremum almost surely. A finite
initial run of small spacings independently supplies enough slack.
On this event $S(u)\ge(1-e^{-\alpha/u})^{-1}\ge u/\alpha$, forcing
the hard winner. Conversely fix $u>e^{1-\gamma}$. The sum $S(u)-1$
is the exponential of minus the second spacing divided by $u$ times
an independent almost surely finite positive sum. It can be arbitrarily
small with positive probability, giving $H(u)>E_1$.

### Moment conversion

In normalized units the mean is
$c+W(1-2w)m(r)$ with $r=1/\nu$ and
$m(r)=\Gamma(1+2r)/(2\Gamma(1+r))$.
The [moment identities](../../lean/Asymptotics/Families/Twopiece3SgedUniformChart.lean)
give
$$
 m(r)=\tfrac12-\gamma r/2+O(r^2),\qquad
 \sigma^2/W^2=\tfrac1{12}-\gamma r/6+O(r^2).
$$
The remainder is uniform on $0\le w\le1$ since the variance factor
is polynomial in $w$ with smooth gamma ratios near zero. Substitute
$c=wW-d_L/n$, $nr=t$, $t(1-2w)=q-p$ and take the square root for
the standard deviation. Affine rescaling yields the reported law.
$\square$
