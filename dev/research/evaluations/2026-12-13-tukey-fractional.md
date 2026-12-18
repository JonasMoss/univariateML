# Tukey lambda location with scale and shape held, 1/2 < λ < 1

Written proof, 13 December 2026. This gives the global estimator law for
the fractional location row left at a rate in the
[earlier report](2026-12-06-asymp-rate2-report.md#tukey-lambda-held-shape-and-scale). The [Lean proof](../asymptotics-coverage/two-endpoints.md)
now covers the standardized estimator law and exact attainment. The
additional joint and moment conclusions below remain written. The cancellation comes from comparing
the two edges at the **same depth cutoff**. The two uncompensated
reciprocal sums would each diverge.

## Statement

Use the [Tukey lambda parameterization](../../../univariateML-cpp/include/cppunivariate/distributions/tlambda/README.md).
Let the iid observations have quantile
$$
 \mu_0+b\{u^\lambda-(1-u)^\lambda\},\qquad
 b=\sigma/\lambda,\qquad \sigma>0,\quad 1/2<\lambda<1.
$$
Hold $\sigma,\lambda$ at truth and maximize over **all** locations.
Write $N=n^\lambda$, $\alpha=1/\lambda\in(1,2)$,
$\beta=\alpha-1$, and normalize the observations to
$X_i=1+(X_i^{\rm orig}-\mu_0)/b$ on $(0,2)$.
Define $A_n=N\min_i X_i$ and $B_n=N\min_i(2-X_i)$.
For $v=N(\mu-\mu_0)/b$, let $L_n(v)$ be the log likelihood
minus its value at truth, using $-\infty$ when the likelihood is zero.

Take independent Poisson processes $\Pi_L,\Pi_R$ on $(0,\infty)$
with common intensity $\rho(dy)=\alpha y^{\alpha-1}dy$.
Their respective first arrivals $A,B$ have survival $e^{-y^\alpha}$
for $y\ge0$. Put
$$
 D=\lim_{M\to\infty}\left(
   \sum_{y\in\Pi_R,\ y\le M}\frac1y
   -\sum_{y\in\Pi_L,\ y\le M}\frac1y\right).
$$
On the random interval $I=(-B,A)$ define
$$
 S(v)=\beta\left\{D+
 \sum_{y\in\Pi_R}\left(\frac1{y+v}-\frac1y\right)
 -\sum_{y\in\Pi_L}\left(\frac1{y-v}-\frac1y\right)\right\}.     \tag{1}
$$
The sums of differences converge absolutely. There is almost surely a
unique zero $V\in I$, equivalently the unique maximizer of
$$
 L(v)=\beta\left\{vD
 +\sum_{y\in\Pi_R}\left(\log(1+v/y)-v/y\right)
 +\sum_{y\in\Pi_L}\left(\log(1-v/y)+v/y\right)\right\}
                                                               \tag{2}
$$
on $I$, extended by $-\infty$ outside it.

**Theorem.** For every $n\ge1$ there is almost surely a unique global
MLE $\widehat\mu$. With $V_n=N(\widehat\mu-\mu_0)/b$,
$$
 (A_n,B_n,V_n,L_n(V_n),-L_n''(V_n))
 \ \Longrightarrow\ (A,B,V,L(V),-S'(V)).                      \tag{3}
$$
The last coordinate uses differentiation in $v$, so in original units
the observed location information is multiplied by $b^2/N^2$.
The limit $V$ is symmetric and absolutely continuous, and
$E|V_n|^s\to E|V|^s<\infty$ for every fixed $s>0$.
For a fixed real $v$ the survival probability is
$$
 \Pr(V>v)=\Pr(v\le-B)+\Pr(-B<v<A,\ S(v)>0).
$$
All the limit variables use the same two processes. In particular
the shift adds to right distances and subtracts from left distances.
This differs from fitting the radius with the centre held.

## Proof

### 1. Global fit and the exact score

The normalized quantile and density satisfy
$$
 Q(u)=1+u^\lambda-(1-u)^\lambda,\qquad f(Q(u))=1/Q'(u).
$$
Let $s(x)=-(\log f)'(x)$, the location score.
Then $s(2-x)=-s(x)$, and
$$
 s(Q(u))=Q''/(Q')^2,\qquad
 s'(Q(u))=\frac{Q'''Q'-2(Q'')^2}{(Q')^4}>0.
$$
Indeed with $a=1-\lambda$ and $H_j=u^{-a-j}+(1-u)^{-a-j}$,
$Q'=\lambda H_0$, $Q'''=\lambda a(a+1)H_2$ and
$(Q'')^2\le\lambda^2a^2H_1^2\le\lambda^2a^2H_0H_2$ by
Cauchy–Schwarz. Here $a+1>2a$. As $u\downarrow0$, $Q(u)\sim u^\lambda$.
The same derivatives give, as $x\downarrow0$,
$$
 f(x)\sim\alpha x^{\alpha-1},\qquad xs(x)\to-\beta,\qquad
 x^2 s'(x)\to\beta.                                           \tag{4}
$$
For the last formula the numerator has leading coefficient
$\lambda^2 a(1-a)$ times $u^{-2a-2}$. Reflection gives the right
limits. Thus for $d(x)=\min(x,2-x)$ on the whole interior, $f(x)\le
C d(x)^{\alpha-1}$, $|s(x)|\le C/d(x)$ and $0<s'(x)\le C/d(x)^2$.
See also the Lean results on the
[edge density](../../lean/Asymptotics/Families/TukeySubuniformEdge.lean),
[score derivatives](../../lean/Asymptotics/Families/TukeyFractionalResidual.lean)
and [two signed poles](../../lean/Asymptotics/Families/Rate2TukeySignedResidual.lean).

The feasible interval of positive likelihood is exactly
$I_n=(-B_n,A_n)$, containing zero almost surely. On it
$$
 S_n(v)=L_n'(v)=\frac1N\sum_i s(X_i-v/N),\qquad
 S_n'(v)=-\frac1{N^2}\sum_i s'(X_i-v/N)<0.
$$
At the left and right endpoints the score tends respectively to
$+\infty$ and $-\infty$, and the likelihood vanishes at either contact.
Thus the sole root is the unique global maximizer. It is measurable,
for instance by the rational crossing tests in
[`fractionalLocation_root_crossing`](../../lean/Asymptotics/Families/TukeyFractionalLocation.lean).
The exact constraint $-B_n<V_n<A_n$ is already enough for localization.

### 2. Signed cancellation and the limit experiment

At zero the summands of $D$ on $(0,1]$ are integrable because $\alpha>1$.
Beyond one the signed partial sums are a mean-zero martingale with
finite total variance $2\int_1^\infty y^{-2}\rho(dy)$ since $\alpha<2$.
Thus the limit exists almost surely, with the tail converging in
mean square. Equivalently one may integrate $1/y$ against each
$\Pi_j-\rho$ separately and take their difference. No centering
constant survives. As a check the characteristic function of $D$ is
$$
 E e^{itD}=\exp\left\{2\alpha\int_0^\infty
 (\cos(tz)-1)z^{-1-\alpha}dz\right\},
$$
by the Poisson formula with $z=1/y$. This is a symmetric stable law.

On every compact subinterval of $I$ the tails in (1) and (2), and the
derivative of (1), are bounded in absolute value termwise by $C/y^2$,
summable almost surely. Hence $L'=S$ and
$$
 S'(v)=-\beta\left\{
 \sum_{y\in\Pi_R}(y+v)^{-2}+\sum_{y\in\Pi_L}(y-v)^{-2}\right\}<0.
$$
The first arrival on the corresponding side gives a pole at each
endpoint, with all remaining terms bounded there by local finiteness,
simplicity and the tail bound. The score runs from plus to minus
infinity, and $L$ tends to minus infinity at either end. This proves
the assertions on the limit optimizer.

### 3. Joint convergence inside the random feasible interval

For clarity construct a common probability space for all samples.
Use two independent sequences of rate-one exponential increments,
with arrival times $T_{ji}$, $j=L,R$. Set $\Pi_j=\{T_{ji}^\lambda\}$,
which has the required intensity by change of variable. To form
$n+1$ uniform spacings take the first $\lfloor(n+1)/2\rfloor$
increments from the left and the required remaining number from
the right in reverse order. Divide by their sum. These spacings
have constant density on the simplex, so their first $n$ cumulative
sums followed by $Q$ have the ordered sample law. The common
denominator divided by $n$ tends to one almost surely. By (4) and
the quantile asymptotic, each fixed ordered left depth $NX_{(i)}$
converges to $T_{Li}^\lambda$, and each right depth
$N(2-X_{(n+1-i)})$ to $T_{Ri}^\lambda$. In particular
$(A_n,B_n)\to(A,B)$ almost surely. At any fixed finite cutoff $M$
the two lists below it converge almost surely including their counts,
since almost surely neither process has a point at $M$.

For each integer $K\ge1$ use the possibly empty compact interval
$$
 J_K=[-K,K]\cap[-B+1/K,A-1/K].
$$
Whenever nonempty it is eventually contained in $I_n$.
For fixed $M>2K$ keep in the sample score only observations with
$Nd(X_i)\le M$. Eventually the two retained edge regions are disjoint.
Using (4), this truncated score converges almost surely uniformly
on $J_K$, together with its derivative, to
$$
 \beta\left(\sum_{y\in\Pi_R,\ y\le M}(y+v)^{-1}
           -\sum_{y\in\Pi_L,\ y\le M}(y-v)^{-1}\right)
$$
and its derivative. Uniformity follows from convergence of the finite
lists and the positive margin to the poles. The truncated limit
converges uniformly there with derivative to (1) by step 2.

For the discarded middle part $R_{n,M}(v)$, symmetry gives exactly
$E R_{n,M}(0)=0$. In the following estimates the ordered sample
sums have the same laws as the corresponding iid sums. Independence
of the original observations gives
$$
 \operatorname{Var} R_{n,M}(0)
 \le C\frac n{N^2}\int_{\min(M/N,1)}^1 x^{\alpha-3}dx
 \le C' M^{\alpha-2},
$$
using $N^\alpha=n$ and zero for an empty band. For $|v|\le K$ the
shift leaves the middle distances at least half their original values.
Consequently
$$
 E\sup_{|v|\le K}|R_{n,M}'(v)|
 \le C\frac n{N^2}E\left[
 d(X_1)^{-2}\mathbf1_{\{Nd(X_1)>M\}}\right]
 \le C' M^{\alpha-2},
$$
where $X_1$ here denotes one unordered observation. Therefore
$\sup|R_{n,M}|\le |R_{n,M}(0)|+K\sup|R_{n,M}'|$ is negligible
in probability as $M\to\infty$, uniformly in $n$. This controls the
full score directly, including the weaker singular remainder after
the two poles are removed.

Taking the finite-list limit and then increasing $M$ gives uniform
convergence in probability of $(S_n,S_n')$ to $(S,S')$ on every
$J_K$, with empty intervals ignored. One can take the error to be
infinite on a nonempty interval not yet contained in $I_n$.
Integrating from zero gives the corresponding log likelihood
convergence on intervals containing zero.

### 4. Transfer and absence of atoms

From any subsequence take a further one with almost sure uniform
convergence on all $J_K$ simultaneously by a countable diagonal
argument. Almost surely a sufficiently large such interval contains
zero and $V$ in its interior. Any sufficiently small bracket around
$V$ within it has strict opposite score signs. Eventually the sample
root lies inside that bracket by strict decrease. Hence $V_n\to V$
on this subsequence, and the joint value and curvature claims follow
by uniform convergence. This gives (3) along the original sequence.

Exchange of the two processes sends $V$ to $-V$. To see absolute
continuity, condition on every arrival except the second left one,
$y$. Its conditional density is proportional to $y^{\alpha-1}$ between
the first and third left arrivals, by the uniform conditional law in
the intensity coordinate. The interval $I$ is fixed under this
variation. The sole varying term of (1), including its contribution
to $D$, is $-\beta/(y-v)$. The implicit derivative of the root is
$-\beta/((y-V)^2 S'(V))>0$. The conditional law is therefore
absolutely continuous by change of variables, and so is the mixture.
This also excludes a positive probability of a zero score at a fixed
feasible test point.

Finally $\Pr(X_i\le x)\ge c x^\alpha$ for $0\le x\le2$ by (4)
and positivity. Therefore $\Pr(A_n>z)\le e^{-c z^\alpha}$ for
$z\ge0$, including $z>2N$ where the probability is zero, and likewise
for $B_n$. Feasibility gives the same bound times two for $|V_n|$,
proving the moment assertion by uniform integrability.

## Numerical check

For numerical evaluation, truncating the two sums at the same
**rank** $m$ also gives the same limit. At the common depth
$M=m^\lambda$ each count is Poisson of mean $m$, hence differs
from $m$ by $O_p(\sqrt m)$. The $m$th arrival divided by $M$
tends to one almost surely by the strong law in the intensity
coordinate. All discrepant terms thus have size $O_p(m^{-\lambda})$
uniformly on bounded shift intervals, so the change in the score
is $O_p(m^{1/2-\lambda})=o_p(1)$. The same bracket argument as
in step 4 gives convergence in probability of the resulting root.

The [seeded paired check](2026-12-13-tukey-check.py) at
$\lambda=0.75$ compares a numerical sample root to the corresponding
Poisson root using 32,768 arrivals per edge. In 512 pairs at each
size the median absolute difference in $v$ units was 0.06467 for
$n=1024$ and 0.03789 for $n=8192$. The signs differed in 19 and 9
pairs, respectively. Changing the Poisson cutoff from 8,192 to
32,768 gave median absolute change 0.00812. The sample calculation
uses spline interpolation of the score, and the Poisson sums are
truncated. These comparisons are diagnostics only.
