# GB2 with one beta shape held at a boundary truth

[Law closure](gb2.md#finite-threshold-limits) · [Interior fits](../asymptotics-coverage/gb2.md) · [Boundary inventory](review.csv)

For any fixed surviving beta shape the exact fit at transformed gamma
truth selects that face with limiting probability **one half**. At Pareto
truth both the sharp and the finite fits have strictly positive limiting
probability. One Poisson optimization determines the decision, endpoint
error and smoothing width. Reflection gives the inverse transformed gamma
and power results. The proofs below concern ideal likelihoods and are
written only.

## One model for the four masks

Take $\mu=0$ for GB2 or the held `min` for Feller–Pareto. The free scale
is $b$ and the free power $a$ is `shape2`. Use $Y=\sigma\log(X-\mu)$
and $m=\sigma\log b$.

| GB2 held | Feller–Pareto held | $\sigma$ | Held $p$ | Free $q$ | Truths in original excesses |
|---|---|---:|---|---|---|
| `shape3` | `min+shape3` | $+1$ | `shape3` | `shape1` | transformed gamma, Pareto |
| `shape1` | `min+shape1` | $-1$ | `shape1` | `shape3` | inverse transformed gamma, power |

Thus $p>0$ is fixed and $q>0$ varies in either orientation. With
$t=1/a$, $Y=m+t(\log G_p-\log G'_q)$ for independent unit-rate gamma
variables. The log density, up to a common change of data measure, is
$$
 -\log(t B(p,q))+p(y-m)/t-(p+q)\log(1+e^{(y-m)/t}).                 \tag{1}
$$
Alongside (1) use the two faces
$$
 Y=\eta+t\log G_p,\qquad Y=e+\operatorname{Exp}(R)
$$
with real $\eta,e$ and positive $t,R$ (rate convention). Include the full
right density at the exponential endpoint. Invert the data transform by
$X=\mu+\exp(\sigma Y)$ throughout, so the sharp exponential fit uses the
sample maximum on the power side.

## Global fit and consistency

For every nonconstant sample of finite $Y$ values the maximum over these three pieces exists,
equals the ordinary supremum, and admits a measurable selection. For iid
data at either face all exact maximizers converge to the true coordinates
in the corresponding chart. The other face is excluded with probability
tending to one.

To prove this use the [log GB2 compactification](../evaluations/2026-12-13-gb2-consistency.md)
with $p$ held throughout. The coordinates are mean $l$, standard deviation
$s$ of $Y$ and $q\in[0,\infty]$. For $0<q<\infty$,
$$
 s=t\sqrt{\psi_1(p)+\psi_1(q)},\qquad l=m+t(\psi(p)-\psi(q)),
$$
where $\psi,\psi_1$ denote digamma and trigamma. For every $q$ we can
choose $l,s$ freely. As $q\to\infty$, fixed $l,s$ give
$t\to s/\sqrt{\psi_1(p)}$ and $\eta=m-t\log q\to l-s\psi(p)/\sqrt{\psi_1(p)}$.
As $q\to0$ they give $t\to0$, $R=q/t\to1/s$ and $m\to l-s=e$.
These implications also hold for converging $l,s$ with positive limiting $s$.

The standardized log-concave density bound and joint upper semicontinuity
from the compactification apply on this closed shape interval. In
particular the mean log likelihood is at most
$\log(C/s)-c\sum_i |Y_i-l|/(ns)$ for absolute $c,C>0$. A nonconstant
sample confines competitive $l,s$ to a compact set, locally uniformly in
the data, by comparison with one fixed ordinary fit. This proves attainment.
All observations interior to a face support admit simultaneous density
approximation by (1) at fixed $p$, by taking the indicated $q$ limit.
At a contact first decrease $e$ slightly and then approximate. Thus the
ordinary supremum agrees, and is measurable by countable dense trials.
The maximizing graph is Borel with compact sections, so compact-section
selection applies.

For iid data two separated intervals with positive mass give a uniform
positive lower bound on the mean absolute deviation about any $l$ eventually
almost surely. Both truths have finite first absolute moment and integrable
log density at truth (use the gamma moments of $G_p$ and $\log G_p$).
The same bounds confine all maximizers almost surely, including
maximizers restricted to the true face. For any converging
subsequence of parameters, apply upper semicontinuous Portmanteau to the
empirical law times the point mass at the parameters. Log density is
bounded above on this compact set. The population log likelihood at the
limit must reach that of truth. Relative entropy forces equality of laws.
The support, and the exponential versus superexponential right tails on
full support, distinguish the pieces. On either face $l,s$ identify the
two remaining coordinates. This proves the assertion.

**Uniqueness.** For $n\ge4$ the closed fit is almost surely unique under
sampling with a density. Locally around data with distinct entries,
restrict to the common compact set of $l,s,q$ just obtained. Each
ordinary log density has observation derivative
$$
 \frac{ap-aq C e^{ay}}{1+C e^{ay}},\qquad C=e^{-am}.
$$
Near $q=0$ this is bounded below by $-q/t$, uniformly bounded below on
the compact set. Near infinity $a,\eta$ stay bounded with $a$ bounded
away from zero and $C=e^{-a\eta}/q$, again giving a uniform lower bound
on bounded data intervals. At the gamma face the derivative is
$ap-a\exp(a(y-\eta))$. On the sharp face the derivative on support is
$-R$ and the jump into support is upward. Thus adding a fixed linear
function of the data locally makes the optimal value nondecreasing in
each observation. By one-dimensional differentiability of monotone
functions and Fubini its partial derivatives exist almost everywhere.
At each winning smooth fit the observation derivatives must agree with
those of the optimal value by touching from below. Equality of two smooth
derivatives at four observations implies identity. After clearing
denominators the difference is a linear combination of at most four
exponentials with distinct exponents, with at most three distinct zeros
unless identically zero (divide by the first exponential and apply Rolle
inductively). Identity gives equal normalized densities. In (1) the left
and right slopes identify $a,q$ and the transition identifies $m$.
The sharp optimum is unique at the minimum with rate reciprocal to mean
distance from it. It cannot tie a smooth optimum since the latter's
strictly decreasing derivative cannot equal $-R$ at all the nonminimum
marks.

## Transformed gamma truth

Let $Y=\eta_0+a_0^{-1}\log G_p$. Use coordinates $\theta=(\eta,a,r)$,
with $r=1/q\ge0$, $\eta=m-a^{-1}\log q$ in the ordinary family.
Truth is $\theta_0=(\eta_0,a_0,0)$. At $T=\exp(a_0(Y-\eta_0))$ set
$$
 S=\left(a_0(T-p),\quad
 \{1+(p-T)\log T\}/a_0,\quad
 p(p-1)/2-pT+T^2/2\right)^\top,\qquad I=E SS^\top .
$$
Write $Z\sim N(0,I)$, $v=(\eta,a)$ for the first block and
$$
 J=I_{rr}-I_{rv}I_{vv}^{-1}I_{vr},\qquad
 W=Z_r-I_{rv}I_{vv}^{-1}Z_v,\qquad
 H_r=W_+/J,\quad H_v=I_{vv}^{-1}(Z_v-I_{vr}H_r).
$$
For a closed global maximizer and best gamma-face log likelihood $L_G$,
jointly
$$
 \left(\sqrt n(\hat\theta-\theta_0),\,
 \mathbf1_{\{\text{gamma face wins}\}},\,2(L_{\max}-L_G)\right)
 \ \Rightarrow\ ((H_v,H_r),\mathbf1_{\{W<0\}},W_+^2/J).
$$
In particular both the finite and gamma outcomes have limiting probability
$1/2$. Conditional on finite selection,
$$
 (\hat q/\sqrt n,\;\hat b\,n^{-\sigma/(2a_0)})
 \ \Rightarrow\ (1/H_r,\; e^{\sigma\eta_0}H_r^{-\sigma/a_0})
 \quad\text{given }W>0 .
$$
This uses $m=\eta+a^{-1}\log q$ and
$(\hat a^{-1}-a_0^{-1})\log n=o_P(1)$.

**Proof.** With $z=\exp(a(y-\eta))$ equation (1) becomes
$$
 \log a+p\log z-\log K(r)-V_r(z),\quad
 V_r(z)=(1+pr)\int_0^z\frac{dx}{1+rx},\quad
 K(r)=\int_0^\infty z^{p-1}e^{-V_r(z)}\,dz .
$$
For $0\le r\le r_*$ the kernel is bounded above by
$(1+r_*z)^{-1/r_*}$. The first two $r$ derivatives of $V$ are bounded
by $C(1+z^3)$ by differentiating the integral, and the same polynomial
bound holds for the needed derivatives in $\log z$ and mixed derivatives.
Choose $1/r_*>p+10$. This permits twice differentiating $K$ including
from the right at zero. It also permits differentiating normalization
of the density in $y$ twice locally. For bounded $\eta$ and $a$ in a
compact positive interval, the differentiated densities are bounded by
a constant times
$(1+|y|^2)z^p(1+z^6)(1+r_*z)^{-1/r_*}$,
which decays exponentially at both ends uniformly. The log Hessian has
an integrable envelope under truth by gamma moments.

At zero $\partial_r V_r=pz-z^2/2$, giving the displayed centered scores
and expected log Hessian $-I$. Linear independence of the score functions
follows from the log singularity at zero and the linear and quadratic
terms in $T$. Thus $I$ is positive definite. The uniform LLN for the
continuous dominated Hessian gives strict concavity in a sufficiently
small closed half-ball with probability tending to one. Consistency
places both the global fit and the restricted face fit inside the
spherical boundary. Comparison with truth using the negative Hessian
bound and $O_P(\sqrt n)$ total score gives root-$n$ localization.
Taylor expansion and the score CLT give the quadratic
$h^\top Z-h^\top I h/2$ on $h_r\ge0$, uniformly on bounded sets
in distribution. Its unique optimizer gives the coordinate and gain
limits. For exact selection evaluate the inward score at the restricted
fit and divide by $\sqrt n$. The face score equation gives restricted
shift $I_{vv}^{-1}n^{-1/2}\sum_i S_{v,i}+o_P(1)$, so the inward score
converges jointly to $W$. By strict concavity the restricted fit wins
exactly for a nonpositive inward score on these events. Since $W$ has
variance $J>0$, its sign gives the claimed indicator.

## Pareto truth and reflected power truth

Suppose $Y=e+\operatorname{Exp}(R_0)$ and write
$y_*=Y_{(1)}$, $B=R_0\sum_i(Y_i-y_*)$. The best sharp fit has endpoint
$y_*$ and relative rate $\rho_H=n/B$. Let $L_H$ be its log likelihood.
For the ordinary fit use
$$
 R=q/t,\qquad \rho=R/R_0,\qquad d=nR_0(m-y_*),\qquad u=nR_0 t.
$$
At the sharp fit take $m=y_*$, $d=u=0$ and $\rho=\rho_H$.

Write $U_0=0$ and $U_j$, $j\ge1$, for the successive arrivals of a
unit-rate Poisson process. For $\ell(x)=\log(1+e^x)$ and
$A=\psi(p)-\psi(1)$ put
$$
 F(d,u)=d+Au-p\sum_{j\ge0}\ell((d-U_j)/u),
 \qquad d\in\mathbb R,\quad u>0 .
$$
Include the isolated sharp trial $F(0,0)=0$. Denote the almost surely
unique winner by $(D,V)$ and its value by $M$. This is the restriction
of the [two-width problem](../evaluations/2026-12-13-gb2-edges.md#pareto-truth-and-its-reflection)
to $k=u/p$, after centering at the first mark and undoing the shift
$u\log(1+p)$. Selection must be proved anew on this restriction.

**Theorem.** With independent $E\sim\operatorname{Exp}(1)$ and
$Z\sim N(0,1)$, both independent of the arrivals,
$$
 \begin{aligned}
 &\big(nR_0(y_*-e),\hat d,\hat u,\sqrt n(\hat\rho-1),
       n(\hat\rho-\rho_H),L_{\max}-L_H,
       \mathbf1_{\{\text{sharp wins}\}}\big)\\
 &\hspace{10mm}\Rightarrow
 (E,D,V,Z,D+AV,M,\mathbf1_{\{V=0\}}).
 \end{aligned}
$$
The probability of sharp selection tends to $\Pr(V=0)\in(0,1)$.
In particular $nR_0(\hat b/e^{\sigma e}-1)$ tends to $\sigma(E+D)$.
Conditional on finite selection, $(\hat a/n,n\hat q)$ tends in law
to $(R_0/V,V)$ given $V>0$. Twice the gain over the specified truth
converges to $2E+Z^2+2M$. For both theorems use arbitrary fallback
coordinates on the excluded third piece.

### Exact likelihood and localization

Put $U_{n,j}=nR_0(Y_{(j+1)}-y_*)$ for $0\le j<n$, and let $S_n(d,u)$
be the sum of softplus terms in $F$ using these marks. Comparing (1) to
the sharp trial at $y_*$ and the **same** rate gives exactly
$$
 F_n(d,u;\rho)=\rho d+nC(\rho u/n)-(p+\rho u/n)S_n(d,u),\qquad
 C(x)=\log\Gamma(p+x)-\log\Gamma(p)-\log\Gamma(1+x).
$$
Indeed $q=\rho u/n$ and $C(x)=Ax+O(x^2)$ at zero.
A global ordinary winner must have $F_n\ge0$.

Couple by independent standard exponentials $E_i$. Then
$$
 nR_0(y_*-e)=E_1,\qquad
 U_{n,j}=\sum_{i=1}^j nE_{i+1}/(n-i),\qquad
 U_j=\sum_{i=1}^j E_{i+1},\qquad B=\sum_{i=1}^{n-1}E_{i+1}.
$$
This is the exact ordered exponential spacing law. Almost surely
$U_j/j\to1$ and $U_j\le U_{n,j}\le U_j/(1-j/n)$, giving uniform
convergence $F_n\to F$ on compact sets with $u>0$ as $\rho\to1$
by summable exponential tails. Global consistency allows work on
further subsequences with $\hat\rho\to1$ and $|\hat d|+\hat u=o(n)$
almost surely on this coupling.

An integral identity supplies the needed strict drift. For every real $x$,
$$
 I(x)=p\int_0^\infty\ell(x-v)\,dv > x+A .
$$
Indeed $g(v)=(1+e^{-v})^{-p}$ satisfies
$\int_{\mathbb R}(\mathbf1_{v>0}-g(v))\,dv=A$.
At $p=1$ this is symmetry. Subtract that case and use
$z=(1+e^{-v})^{-1}$ to obtain
$\int_0^1(1-z^{p-1})/(1-z)\,dz=\psi(p)-\psi(1)$ by the digamma
series. Translating $g$ by $x$ adds $x$ to the integral. Drop the
negative contribution on $v<0$ and use $1-g<-\log g$.

If $h=|d|+u\to\infty$ with $h=o(n)$, pass to a direction
$(d,u)/h\to(b,s)$, $|b|+s=1$. For $s>0$, Fatou on the nonnegative
step functions indexed by $\lfloor hv\rfloor$ (zero past the sample)
gives
$$
 \liminf p S_n/h\ \ge\ s I(b/s)> b+As ,
$$
since $U_{n,\lfloor hv\rfloor}/h\to v$ for $v>0$. This beats the
limiting pre-penalty value divided by $h$. For $s=0$ a negative $b$
loses immediately and a positive $b$ gives diverging normalized cost
using $0<v<b$. The same proof with $U_j$ confines all limiting
nonnegative trials.

If $u\downarrow0$ on bounded ordinary competitors, $F_n\ge0$ forces
$\liminf d/u\ge-A$. A positive subsequential limit of $d$ would make
the first penalty diverge, so $d\to0$. But now the pre-penalty term
vanishes and the first penalty stays bounded away from zero. This
contradiction also applies to $F$. Thus nonnegative smooth trials in the
limit are compactly confined away from zero width, and ordinary sample
winners cannot collapse to the sharp trial in these coordinates.

### Unique decision with both probabilities positive

The maximum exists by confinement and continuity, and is measurable
using rational trials and the sharp choice. Conditional on all other
marks, $U_j$ for $j\ge1$ is uniform between its neighbors. The optimum
value is nondecreasing and finite as this mark varies, so it is almost
surely differentiable there, simultaneously for all such $j$. Every
winning trial must have the same derivatives by touching from below.
For a smooth trial the derivative is
$p/[u(1+\exp((U_j-d)/u))]$. It is positive, excluding a sharp tie,
and its reciprocal growth along remote marks determines $u$, then $d$.
This proves uniqueness. Measurable coordinates follow by compact
selection on a countable exhaustion, taking the sharp trial at zero gain.

The smooth family wins with positive probability. Take $x>-A$ and $u$
large enough that $u(x+A)>p\ell(x)$, with $d=ux$. Conditional on
no positive marks before $K$, the expected remaining cost is
$p\int_K^\infty \ell(x-v/u)\,dv\to0$. A sufficiently large fixed $K$
and Markov's inequality give the assertion.

Conversely some $\kappa>1$ has $I(x)>\kappa(x+A)$ for all $x>-A$
by continuity, the strict gap, and quadratic growth at infinity.
With positive probability $U_j\le\kappa j$ for every $j\ge1$.
Indeed the partial sums of spacings minus $\kappa$ have a finite
supremum almost surely by negative drift. Require a sufficiently long
initial run of spacings smaller than $\kappa/2$ and then bound the
independent future supremum by the accumulated slack. On this event
a left Riemann sum yields
$p\sum_{j\ge0}\ell((d-U_j)/u)\ge u I(d/u)/\kappa$,
so every smooth trial loses.

### Releasing the rate

At its own rate each winner beats the sharp and every fixed smooth
trial with that rate. Compact convergence and confinement thus force
convergence to the unique limiting winner. Indeed any ordinary winning
subsequence has a further positive-width limit maximizing $F$ against
all rational trials and sharp. A sharp winner cannot persist against
a positive limiting gain. This proves convergence of the exact indicator
as well, along every further subsequence with the stated consistency.

The sharp baseline has derivative $n/\rho-B$, while
$\partial_\rho F_n=d+uC'(\rho u/n)-(u/n)S_n\to D+AV$ at ordinary
winners on this coupling. The correction is zero on sharp selection.
The rate score equation therefore gives
$n(\hat\rho-\rho_H)\to D+AV$ since $\hat\rho\rho_H\to1$.
The baseline loss from this change of rate is $o_P(1)$ by Taylor
expansion, giving the gain limit. For the comparison to truth the
sharp baseline adds $E_1$ at rate one and profiling rate adds
$n(\rho_H-1)^2/2+o_P(1)$.

Finally $\sqrt n(\rho_H-1)=-(B-n)/\sqrt n+o_P(1)$ tends to a
standard Gaussian independently of the limiting marks. Removing any
fixed prefix of spacings does not affect this CLT and makes the
remaining sum independent of that prefix. Approximate bounded tests
of the limiting winner by conditional expectations given finite
prefixes in $L^1$ to obtain joint convergence. The first spacing
is independent of the other spacings throughout. This proves the theorem.
