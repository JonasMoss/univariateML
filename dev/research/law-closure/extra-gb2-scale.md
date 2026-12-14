# Fixed-scale GB2 and Feller–Pareto at the additional continuous faces

Written pointwise proofs for the extra [slices](slices.csv) with scale
held. Set $Y=\log(X-\mu)$ with $\mu=0$ for GB2 and the held minimum
for Feller–Pareto. The log Jacobian is common to all candidates. Use
$$
 m=\log b,\qquad p=\text{shape3},\quad q=\text{shape1},\quad
 t=1/\text{shape2},\quad L=p/t,\quad R=q/t ,
$$
with $b$ the held scale. Then $Y=m+t\log(G_p/G'_q)$ for independent
unit-rate gammas. The laws below are on this log scale. Return to data
units by $X=\mu+\exp Y$.

By the [closure classification](gb2.md#finite-threshold-limits) the
only relevant extra free blocks are the following.

| Free | Additional truth |
|---|---|
| $q,t$ | $m+\operatorname{Exp}(R_0)$ |
| $p,t$ | $m-\operatorname{Exp}(L_0)$ |
| $p,q,t$ | $e+\operatorname{Exp}(R_0)$ for $e\ge m$, $e'-\operatorname{Exp}(L_0)$ for $e'\le m$, asymmetric Laplace with knot $m$, and every normal |

All rates are positive. Use iid samples, exact maximization over the
accessible closure and inclusive one-sided contact. We use
[compactness and confinement](extra-gb2.md#compactness-and-confinement)
for global measurable attainment, equality to the ordinary supremum
and localization of all global fits at the sampling law. The only
trials used to attain limiting values below respect the holds.
All limits apply to any measurable maximizing choice. Variables on
branches with vanishing probability can be defined arbitrarily.

## Pareto and power

Take $Y=e+\operatorname{Exp}(R_0)$. For power truth apply the entire
result to $-Y$, replacing $m$ by $-m$, $e$ by $-e'$, interchanging
$p,q$ and $L,R$, then reflecting log locations back. There is a
difference between a fixed opposite shape and a free shape even
when $e=m$.

Let $E_1<E_2<\cdots$ be the arrival times of a rate-one Poisson
process. Put $\gamma=-\psi(1)$, with $\psi$ the digamma function.
Use the coordinates
$$
 c=m+t\log(1+p),\quad d=nR_0(c-e),\quad
 u=nR_0t,\quad k=nR_0t/p,\quad \rho=R/R_0 .
$$
On the sharp Pareto face $c$ is the fitted log endpoint and $u=k=0$.
The following table gives the competing values for the limiting
optimization. The sharp value is denoted by $H$.

| Case | Sharp choice $(d,H)$ | Ordinary competitors and their value |
|---|---|---|
| Held $p$, $e=m$ | $(0,0)$ | $u>0$, $d=u\log(1+p)$, $k=u/p$, value $F_p(u)$ |
| Free $p$, $e=m$ | $(E_1,E_1)$ | $u,p>0$, $d=u\log(1+p)$, $k=u/p$, value $F_p(u)$ |
| Free $p$, $e>m$ | $(E_1,E_1)$ | $u>0$, $d\in\mathbb R$, $k=0$, value $F_\infty(d,u)$ |

Here
$$
 \begin{aligned}
 F_p(u)&=u(\psi(p)+\gamma)-p\sum_{i\ge1}\log(1+e^{-E_i/u}),\\
 F_\infty(d,u)&=d+\gamma u-\sum_{i\ge1}e^{(d-E_i)/u}.
 \end{aligned}
$$
An ordinary competitor in the last row comes from finite coefficients
with very large $p$. It does not require an inverse gamma face in
the held-scale closure. At fixed $u$ the optimal $d$ there is
$u\log(u/\sum_i e^{-E_i/u})$.

Write $(D,U,K)$ for the almost surely unique winner in $(d,u,k)$
and $M$ for its value minus $H$. With $Z$ standard normal independent
of the arrival process, the joint law is
$$
 \left(nR_0(Y_{(1)}-e),\hat d,\hat u,\hat k,\sqrt n(\hat\rho-1),
 \mathcal L_{\max}-\mathcal L_{\rm sharp},\mathbf1_{\rm sharp}\right)
 \Rightarrow (E_1,D,U,K,Z,M,\mathbf1_{U=0}),
$$
where $\mathcal L$ denotes total log likelihood, and the comparison
uses the best allowed sharp fit. The exponential rate estimate on
the sharp face is $1/(\bar Y-\hat c)$, with $\hat c=m$ for held $p$
and $\hat c=Y_{(1)}$ for free $p$. For held $p\le1$ this face wins
strictly on every sample strictly above $m$. For held $p>1$ it loses
on every such sample. For free $p$ both outcomes have strictly positive
limiting probability, and no other component wins asymptotically.

When $P(U>0)>0$, condition the joint limits on $U>0$ for ordinary selection.
Then $\widehat{\text{shape2}}/n\Rightarrow R_0/U$ and
$n\hat q\Rightarrow U$. For $e=m$ we have
$\hat p\Rightarrow U/K$. For $e>m$ one has instead
$$
 \frac{\log\hat p}{n}\Rightarrow\frac{R_0(e-m)}{U},\qquad
 \log\hat p-\frac{e-m}{\hat t}\Rightarrow D/U .
$$
Indeed $\log(1+\hat p)=(nR_0(e-m)+\hat d)/\hat u$ exactly.
No finite coefficient vector gives the sharp law.

### Proof of the comparison

Subtract the exponential likelihood at $e$ with the **same** rate.
Write $y_{i,n}=nR_0(Y_{(i)}-e)$ and
$\Delta=nR_0(e-m)$. The finite criterion is exactly
$$
 \rho d+nB(p,q)-(1+\rho k/n)\sum_i P_{u,k}(y_{i,n}-d),\qquad
 d=u\log(1+p)-\Delta,\quad q=\rho u/n ,
$$
where
$$
 \begin{aligned}
 B(p,q)&=\log\Gamma(p+q)-\log\Gamma(p)-\log\Gamma(1+q)-q\log(1+p),\\
 P_{u,k}(z)&=p\log(1+e^{-z/u}/(1+p)).
 \end{aligned}
$$
This is the [exact normalization](../evaluations/2026-12-13-gb2-edges.md#1-exact-normalization)
with the scale imposed. In particular
$$
 nB=\rho A(u,k)+O((u+k)^2/n),\qquad
 A(u,k)=u[\psi(p)+\gamma-\log(1+p)] ,
$$
uniformly for $u+k=o(n)$ and $\rho$ near one. At $u>0,k=0$ use
$A=\gamma u$, $P=e^{-z/u}$, and at $u=0,k>0$ use $A=-k$,
$P=(-z)_+/k$. The latter is the asymmetric Laplace fit with knot $m$
when $d=-\Delta$. At exponential truth confinement gives $\rho\to1$,
$c\to e$ and $t,t/p\to0$ on ordinary winners, including the appropriate
face coordinates on boundary sequences.

For **held $p$**, $\Delta=0$. Combining $\rho d$ with $nB$ gives
$n[\log\Gamma(p+q)-\log\Gamma(p)-\log\Gamma(1+q)]$.
Its sign at positive $q$ is that of $p-1$ by increasing digamma,
and all penalties are positive. For $p>1$ the pre-penalty term
has positive right derivative at zero in $u$ and the penalties
are exponentially small there on every fixed sample strictly above
$m$. Use the optimal sharp rate to prove the strict finite-sample
decision. The same argument applies to $F_p$ at zero, since the
arrivals grow linearly and $E_1>0$.

For clarity on localization, use the exponential order-statistic
coupling and [large-width bound](../evaluations/2026-12-13-gb2-edges.md#2-confinement-and-exclusion-of-vanishing-widths).
On that coupling $y_{i,n}\to E_i$ at fixed rank, $y_{i,n}\ge i/4$
eventually for large ranks, and $y_{\lfloor Hv\rfloor,n}/H\to v$
for $H\to\infty$, $H=o(n)$ and $v>0$. Pass to almost sure further
subsequences for the consistency statements. No winning trial can
have $H'=|d|+u+k\to\infty$. Indeed (13) of the cited proof makes
its limiting gain per $H'$ strictly negative, by integrating the
penalty in the limiting direction. That argument uses only the
sample spacing bounds, $H'=o(n)$ and the exact criterion above.
It excludes such trials even against the **fixed** baseline at $e$
with gain zero. The same bound holds in the limiting process.
Compact convergence away from $u+k=0$ follows by the same exponential
tail estimates. With $p$ fixed and $u\downarrow0$ the pre-penalty
term is $O(u)$, so a fixed positive-gain witness excludes collapse
when $p>1$.

For **free $p$** the best sharp endpoint $Y_{(1)}$ is accessible
because $Y_{(1)}\ge e\ge m$. Hence the full vanishing-width exclusion
of that proof applies as well. In brief a competing sequence with
$w=u+k\downarrow0$ must have $x=d-y_{1,n}\to0$ and first penalty
tending to zero. For $(u,k)/w\to(s,l)$, comparison to the sharp
choice at the same rate implies $\liminf x/w\ge-A(s,l)$.
If $s>0$ the first penalty stays positive, and if $s=0$ the lower
bound is one so the triangular penalty stays positive. This also
excludes collapsing nonsharp ties in the limit.

When $\Delta=0$, bounded $d$ and positive limiting $u$ force bounded
$p$, with positive limit since $k$ stays bounded. A limit
$u=0,k>0$ has $d=0$, value $-k$, and loses. Thus substitution yields
exactly $F_p(u)$, with every positive pair attainable by fixed trials.
When $\Delta\to\infty$, bounded $d$ instead forces $p\to\infty$,
$k\to0$, so $u$ stays away from zero. Every fixed $(d,u)$ in the
last row is attained in the limit by $p=\exp((\Delta+d)/u)-1$.
This proves precisely the two restricted comparison sets, including
the simultaneous large-shape escape.

The nonsharp winning region lies in a compact set away from collapsing
widths whenever it can tie or beat sharp for free $p$. For fixed $p>1$
use a positive-gain level instead. Hence maxima exist. To see uniqueness,
condition on all but one arrival $E_i$ with $i\ge2$. The conditional
law has a density between its neighbors. The optimal value is finite
and nondecreasing in this mark, and so differentiable almost everywhere.
All winners agree at differentiability on their derivatives with respect
to the mark. The reciprocal derivative for a positive-$u$ winner is
$k+(u+k)e^{(E_i-d)/u}$, by direct differentiation, whereas a sharp
winner has zero derivative. Agreement for all $i\ge2$ fixes $u$ by
the exponential growth rate, then the leading multiplier and the
constant $k$, hence $d$. This proves almost sure uniqueness and
excludes ties. Measurability follows by countable dense comparisons
and compact exhaustion.

For free $p$ the [unrestricted sharp-win event](../evaluations/2026-12-13-gb2-edges.md#3-uniqueness-and-hard-selection-probability)
has positive probability and suffices for both restricted problems
because the unrestricted sharp candidate is feasible. Conversely at
$e=m$ take a fixed $p>1$ and $u$ so large that
$u(\psi(p)+\gamma)>p\log 2+2$. Require $E_1<1$ and no further
marks up to a large cutoff. The conditional expected remaining penalty
can be made arbitrarily small. Thus $F_p(u)>E_1$ has positive
probability. At $e>m$ take $d=0$ and $\gamma u>3$, then use the
same event with first penalty at most one.

Finally the constraint on $(d,u,k)$ never involves $\rho$.
The [rate proof](../evaluations/2026-12-13-gb2-edges.md#5-rate-estimation-and-likelihood-gains)
therefore applies unchanged. In particular the correction has bounded
rate derivative in probability on winning windows. The baseline rate
curvature is $-n/\rho^2$, so all maximizing rates differ from the
baseline optimizer by $O_p(1/n)$ and its loss is $o_p(1)$. Its score
CLT is independent of the limiting arrivals. The [local comparison lemma](held.md#restricting-global-fits-and-exact-face-decisions)
with the attainable trials and uniqueness now gives the joint law,
including exact selection since nonsharp winners cannot collapse.

## Double Pareto

Here $p,q,t$ vary. The truth has the density
$$
 f_0(y)=\frac{L_0R_0}{L_0+R_0}
     \exp[-L_0(m-y)_+-R_0(y-m)_+].
$$
Write $\theta=(L,R)$ and let $I$ be the covariance of the two
log-density scores in those coordinates at truth. These are the
centered negatives of the two one-sided distances. Put
$C=L_0+R_0$, $f_*=f_0(m)$,
$k_u(x)=u\log(1+e^{-|x|/u})$ at $u>0$, $k_0=0$,
$J=C^2 f_*\int k_1^2$. Let $W$ be real white noise with Lebesgue
control, and take $Z\sim N(0,I)$ independent of $W$. Define
$$
 Q(u)=-C\sqrt{f_*}\int_{\mathbb R} k_u\,dW-Ju^3/2,
 \qquad U=\arg\max_{u\ge0} Q(u).
$$
Then
$$
 (\sqrt n(\hat\theta-\theta_0),\ n^{1/3}\hat t,
  \mathcal L_{\max}-\mathcal L_{\rm truth})
 \Rightarrow (I^{-1}Z,U,Z^TI^{-1}Z/2+Q(U)).
$$
The maximizing fit is ordinary with probability tending to one.
The joint limits for $(n^{1/3}\hat p,n^{1/3}\hat q,
\widehat{\text{shape2}}/n^{1/3})$ are $(L_0U,R_0U,1/U)$.

Indeed after global confinement all fits lie near this sharp law
in the two-rate chart with $t\to0$. Use the
[double Pareto proof](../evaluations/2026-12-13-gb2-edges.md#proof-of-theorem-1)
with the location increment identically zero. Its mean expansion
(4), centered kernel bound (5), shell exclusion and compact likelihood
process convergence hold on this subset since all are uniform over
the larger chart. The restricted stochastic linear term uses just
the two rate scores, the quadratic term their positive definite
principal information block $I$. The local trials in both rates and
$t\ge0$ are feasible. Thus maximizing the limiting quadratic over
these **two** rate coordinates gives the law above. The independent
kernel process is unchanged. Its maximizer is almost surely unique,
finite and strictly positive by that proof. This rules out exact
sharp selection asymptotically.

## Lognormal

Suppose $Y\sim N(M_0,S_0^2)$ with $S_0>0$, and fit $p,q,t$ at held
$m$. Put $\delta_0=(M_0-m)/S_0$. In the
[normal chart](../evaluations/2026-12-13-gb2-normal.md#a-chart-regular-at-both-log-gamma-faces)
let $M,S$ be the log-density mode and inverse square root of its
negative curvature on the $Y$ scale. Define
$$
 v=(1/p+1/q)/4,\qquad \delta=(M-m)/S,\qquad
 x=\sqrt v\tanh(\sqrt v\,\delta),\qquad h=v-x^2 .
$$
The constraint is exact. For $v>0$,
$$
 p=\frac{1+\tanh(\sqrt v\,\delta)}{2h},\quad
 q=\frac{1-\tanh(\sqrt v\,\delta)}{2h},\quad
 t=\frac S{2\sqrt v},\quad M=m+t\log(p/q).
$$
Thus every positive $v,S$ and real $M$ is feasible. The only nearby
face is $v=0$ with arbitrary normal location and SD. In particular
neither log gamma orientation survives this hold.

Let $G_1,G_2,G_3,G_4$ be independent standard normals and put
$$
 J=2\delta_0^2/3+1/6,\qquad
 Z=\delta_0\sqrt{2/3}\,G_3+G_4/\sqrt6,\qquad V=Z_+/J .
$$
Then jointly
$$
 \begin{aligned}
 \sqrt n\left((\hat M-M_0)/S_0,\log(\hat S/S_0),\hat v\right)
   &\Rightarrow (G_1-\delta_0V,G_2/\sqrt2-V/2,V),\\
 \mathbf1_{\rm ordinary}&\Rightarrow\mathbf1_{Z>0},\\
 2(\mathcal L_{\max}-\mathcal L_{\rm fitted\ normal})
   &\Rightarrow Z_+^2/J .
 \end{aligned}
$$
Thus the normal is selected with limiting probability one half.
On ordinary selection restrict to $Z>0$ and append
$$
 \left(n^{1/4}\widehat{\text{shape2}},\hat p/\sqrt n,
       \hat q/\sqrt n,(\hat p-\hat q)/n^{1/4}\right)
 \Rightarrow
 \left(2\sqrt V/S_0,1/(2V),1/(2V),\delta_0/\sqrt V\right).
$$
At the special alignment $M_0=m$, the last leading difference
vanishes. Then $n^{1/4}(\hat p-\hat q)\Rightarrow G_1/\sqrt V$
on the same branch, by the exact inverse formulas.

**Proof.** The compactness result forces $p,q\to\infty$ on ordinary
competitive sequences, $M\to M_0$ and $S\to S_0$. The maps into
the larger normal chart are smooth up to $v=0$, since the power
series gives $x=v\delta+O(v^2)$ and $h=v+O(v^2)$ locally. Use the
[derivative bounds and information identity](../evaluations/2026-12-13-gb2-normal.md#proof-of-the-local-expansion-and-selection)
there with the chain rule. In coordinates
$((M-M_0)/S_0,\log(S/S_0),v)$ the linear combination of scores in
direction $(a,b,c)$ becomes
$$
 (a+\delta_0 c)H_1+(b+c/2)H_2+c(\delta_0 H_3/3+H_4/12)
$$
where $H_i$ are probabilists' Hermite polynomials at the standardized
observation. The three orthogonal score components have variances
$1,2,J$. The empirical Hessian is uniformly negative definite after
normalization by $n$ on a sufficiently small fixed half-box with
probability tending to one by the same integrable envelope and
continuity. Consistency and comparison to truth give root-$n$
tightness by the linear score bound and negative quadratic curvature.
Taylor expansion therefore gives the three-coordinate quadratic limit
with independent Gaussian score components $G_1,\sqrt2G_2,Z$ and
a nonnegative final coordinate. Maximization yields the displayed
law. At the restricted normal fit the scaled inward derivative equals
the normalized sum of the last orthogonal score plus $o_p(1)$,
by the same local gradient expansion. By strict concavity its sign
determines the exact branch and its limiting zero event has probability
zero. Substitution in the inverse formulas gives the coefficient
limits, including the aligned case.
