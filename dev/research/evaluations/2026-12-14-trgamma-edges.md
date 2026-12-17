# Transformed gamma at a power or Pareto truth

Written proof, 14 December 2026. Fit **all three** coefficients
$k,p,a$ in [transformed gamma](../../../univariateML-cpp/include/cppunivariate/distributions/trgamma/README.md)
or [inverse transformed gamma](../../../univariateML-cpp/include/cppunivariate/distributions/invtrgamma/README.md).
This treats atlas limit 4 of both families. The corresponding sharp
face wins with limiting probability estimated at **0.9630**. The
remaining limiting probability goes to a finite fit. Poisson arrival
times determine the decision and the fitted scale error. The leading
fluctuation of the fitted exponent is independent Gaussian noise.

## Reflection and theorem

Use the following orientation for the observations and scale.

| Family | $\epsilon$ | $Y=\epsilon\log X$ | $c=\epsilon\log a$ | Sharp truth |
|---|---:|---|---|---|
| trgamma | $-1$ | $-\log X$ | $-\log a$ | power below $a_0$ |
| invtrgamma | $+1$ | $\log X$ | $\log a$ | Pareto above $a_0$ |

At truth the $Y_i$ are iid $c_0+\operatorname{Exp}(\lambda_0)$,
where $a_0,\lambda_0>0$ and $c_0=\epsilon\log a_0$. Finite fits
have $k,p,a>0$. Write $\lambda=kp$. Equivalently
$Y=c-p^{-1}\log G_k$ for a unit-rate gamma variable of shape $k$,
so the finite log density in either model is
$$
 \log\lambda-\lambda(y-c)-\log\Gamma(1+k)-e^{p(c-y)}.            \tag{1}
$$
The Jacobian for $X$ is common to all fits. In the closure include
normals in $Y$ and the sharp exponential starting at $c$, with
its full right-hand density at contact. Write $L_{\max}$ for the
closed maximum log likelihood and $L_H$ for the best sharp value.
The sharp fit uses
$$
 m=Y_{(1)},\qquad c_H=m,\qquad\lambda_H=1/(\bar Y-m).
$$
In $X$ units this places the power endpoint at the sample maximum
or the Pareto endpoint at the sample minimum.

For a finite fit use
$$
 \kappa=\lambda/\lambda_0,\quad \kappa_H=\lambda_H/\lambda_0,
 \qquad\tau=n\lambda_0/p,\quad u=e^{p(c-m)}.
$$
For the sharp fit use $\tau=u=0$ and $\kappa=\kappa_H$. Hats will
denote estimates at the exact global maximum. Take arbitrary fallback
coordinates if the normal wins, an event of vanishing probability.

Let $U_0=0$ and take $U_1,U_2,\ldots$ to be the successive points
of a unit-rate Poisson process on $(0,\infty)$. Put $\gamma$ equal
to Euler's constant. Define
$$
 K=e^{1-\gamma},\quad S(\tau)=\sum_{j\ge0}e^{-U_j/\tau},\qquad
 B_*(\tau)=\tau\log\frac{\tau}{K S(\tau)}\quad(\tau>0),
 \qquad B_*(0)=0.                                                \tag{2}
$$
Let $\tau_*$ be its almost surely unique global maximizer,
$M=B_*(\tau_*)$ and $D=M+(1-\gamma)\tau_*$. At a positive
maximizer put $u_*=\tau_*/S(\tau_*)$, so $D=\tau_*\log u_*$.
Otherwise put $u_*=0$.

**Theorem.** For every nonconstant sample the ordinary supremum
is the closed maximum. It has an almost surely unique closed fit
for $n\ge3$. For $E\sim\operatorname{Exp}(1)$ and $G\sim N(0,1)$
independent of each other and of the marks, we have jointly
$$
 \begin{aligned}
 n\lambda_0(m-c_0)&\Rightarrow E,&
 (\hat\tau,\hat u,L_{\max}-L_H)&\Rightarrow(\tau_*,u_*,M),\\
 n\lambda_0(\hat c-c_0)&\Rightarrow E+D,&
 \sqrt n(\hat\kappa-1)&\Rightarrow G,\\
 n(\hat\kappa-\kappa_H)&\Rightarrow \tau_*+M,&
 (\mathbf1_{\rm sharp},\mathbf1_{\rm finite})&
   \Rightarrow(\mathbf1_{\{\tau_*=0\}},\mathbf1_{\{\tau_*>0\}}).
 \end{aligned}                                                   \tag{3}
$$
Here the finite event means actual attainment in the ordinary
family. In original units $n\lambda_0(\hat a/a_0-1)$ has limit
$\epsilon(E+D)$. Given finite attainment,
$(n\hat k,\hat p/n)$ converges to $(\tau_*,\lambda_0/\tau_*)$
conditioned on $\tau_*>0$. On this event $M>0$, $\tau_*>K$
and $u_*>K$. Twice the log likelihood gain over specified truth
has limit $2M+2E+G^2$, with $2E+G^2\sim\chi^2_3$ independent of $M$.

## Global comparison and consistency

Take the reflected log gamma subfamily of the
[log GB2 compactification](2026-12-13-gb2-consistency.md).
Its full chart uses $k\in[0,\infty]$, mean $l\in\mathbb R$ and
standard deviation $s>0$. At finite positive $k$,
$$
 l=c-\psi(k)/p,\qquad s=\sqrt{\psi_1(k)}/p,\qquad Y=l-s Z_k ,
$$
where $\psi,\psi_1$ are digamma and trigamma and $Z_k$ is the
standardized log gamma. Every such triple is realized uniquely.
The cited standardized limits are $Z_0=1-\operatorname{Exp}(1)$
and $Z_\infty$ standard normal. Thus the sharp coordinates at
$k=0$ are $c=l-s,\lambda=1/s$. At $k=\infty$ we obtain the
normal, corresponding to the lognormal face of the original fit.

The [density bounds and upper semicontinuity](2026-12-13-gb2-consistency.md#density-control-including-moving-contact)
apply including the sharp contact. In particular the average log
likelihood is at most
$$
 \log(C/s)-C'\,\overline{|Y-l|}/s
$$
for absolute $C,C'>0$. For nonconstant data the deviation has
a strictly positive infimum over $l$, so every finite upper level
set is confined to a compact box. Hence a maximum exists.
Normal values are approached by taking $k\to\infty$ at fixed
$l,s$ using local density convergence. At a sharp fit with $c\le m$
take $p\to\infty$, $k=\lambda/p$ and replace $c$ in (1) by
$c-p^{-1/2}$. This removes even the loss at a contact. Keeping
$c=m$ exactly in (1) would lose one unit for each tied observation.
These paths show equality with the ordinary supremum. The
held-scale trace in atlas limit 1 has a different optimization
problem. For measurable selection use continuous maximization on
a countable compact exhaustion of the finite parameters, and the
explicit optimal normal and sharp fits. Take the first piece
attaining the overall supremum, with a measurable maximizing
choice there by the measurable maximum theorem.

For iid sampling the same compact bounds hold eventually almost
surely for all fits within $o(n)$ total log likelihood of truth
or better. Two separated intervals receive positive limiting
fractions, $\overline{|Y|}$ converges, and the average true log
likelihood converges to a finite constant. As in the
[global estimator argument](2026-12-13-gb2-consistency.md#global-estimator),
use upper semicontinuous Portmanteau on the empirical measure
times the point mass at chart coordinates along any convergent
subsequence. The log density is uniformly bounded above there,
and relative entropy forces the limit law to equal truth. Only
$k=0$ has one-sided support, with identified mean and variance.
Thus the normal is eventually excluded and
$$
 k\to0,\qquad l\to c_0+1/\lambda_0,\qquad s\to1/\lambda_0.
$$
For finite fits this gives $p\to\infty$, $\lambda\to\lambda_0$
and $c\to c_0$ by $\psi(k)=-1/k+O(1)$ and
$\psi_1(k)\sim1/k^2$ at zero.

**Uniqueness under continuous sampling.** On each strict ordering
of the data the optimized sharp likelihood is smooth. The maxima
over compact parameter boxes for finite and normal fits are locally
Lipschitz in the data by bounded data derivatives on compact sets.
Take a countable exhaustion and include the sharp optimum. Every
pairwise maximum, allowing identical boxes, is differentiable off
a Lebesgue null set by Rademacher's theorem. At a global tie the
fixed-parameter smooth winners or optimized sharp value touch
such an envelope from below. Their data gradients must agree.

At nonminimum observations the optimized sharp derivative is
$-\lambda_H$. The finite derivative $-\lambda+p e^{p(c-y)}$ and
the normal derivative $-(y-l)/s^2$ are both strictly decreasing,
ruling out a sharp tie at two distinct nonminimum observations.
A finite derivative is strictly convex so meets a normal line at
most twice. Two distinct finite derivatives differ by a constant
plus at most two exponentials. Their difference has at most two
zeros by Rolle's theorem, since its derivative has at most one
zero unless identically zero. Identical curves recover $\lambda$
at $+\infty$, then $p,c$ from the exponential. Normal lines also
identify their parameters. This proves almost sure uniqueness
for $n\ge3$, compatible with [ties on specially chosen data](2026-11-25-trgamma-math-report.md#exact-finitepower-equality-over-the-reals).

## Exact profile and confinement

Write
$$
 U_{nj}=n\lambda_0(Y_{(j+1)}-m),\qquad
 S_n(\tau)=\sum_{j=0}^{n-1}e^{-U_{nj}/\tau},\qquad
 t=nk=\kappa\tau,\qquad B=\lambda_0\sum_i(Y_i-m)=n/\kappa_H.
$$
Comparing (1) with the sharp fit at $m$ and the **same** rate gives
$t\log u-n\log\Gamma(1+t/n)-uS_n(\tau)$. Maximizing over $c$
equivalently gives the unique $u=t/S_n(\tau)$. Thus the exact
profiled gain over $L_H$ is
$$
 \begin{aligned}
 L-L_H&=n(\log(\kappa/\kappa_H)-\kappa/\kappa_H+1)+C_n(\kappa,\tau),\\
 C_n(\kappa,\tau)&=t\{\log(t/S_n(\tau))-1\}-n\log\Gamma(1+t/n).
 \end{aligned}                                                   \tag{4}
$$
One can also optimize $\kappa$ for each $\tau>0$. The score is
$$
 n/\kappa-B+\tau\{\log(t/S_n)-\psi(1+t/n)\}
 =\tau\{\log k-\psi(k)-B/\tau+\log(n/S_n)\}.
$$
The term $\log k-\psi(k)$ decreases strictly from infinity to
zero by the trigamma series $\psi_1(k)>1/k$ and the endpoint
asymptotics. Strict Jensen gives $B/\tau>\log(n/S_n)$ on
nonconstant data. Thus the root is unique.

By strict convexity of $\log\Gamma$ and $\psi(1)=-\gamma$,
$$
 C_n(\kappa,\tau)<t\log\frac{t}{K S_n(\tau)}.                     \tag{5}
$$
Every finite winner requires $C_n\ge0$ by (4). Consequently
$u=t/S_n>K$ and $t>K$ **even at finite sample size**. In particular
$c>m$ at such a winner. Its fitted scale lies strictly below the
sample maximum in trgamma and above the sample minimum in invtrgamma.
The finite law still has full support on $(0,\infty)$.

Use the [exponential spacing coupling](2026-12-13-genbeta-power.md#2-coupling-and-confinement-at-the-sample-scale)
with iid unit exponentials $E_i$,
$$
 n\lambda_0(m-c_0)=E_1,\quad
 U_{nj}=\sum_{i=1}^j\frac{n E_{i+1}}{n-i},\quad
 U_j=\sum_{i=1}^j E_{i+1},\quad B=\sum_{i=2}^n E_i .
$$
This gives the correct ordered law in each row. The global
comparison applies almost surely also on this coupling. Indeed
empirical probabilities at rational cuts, empirical absolute
first moments and average true log likelihoods have centered
fourth moments $O(n^{-2})$ by their iid row laws, giving the
required convergences by Borel–Cantelli.

Almost surely $U_j/j\to1$, $U_{nj}\ge U_j$ and each fixed mark
converges. Thus $S_n\to S$ locally uniformly on $\tau>0$ by
summable geometric domination. As $\tau\to\infty$,
$S(\tau)/\tau\to1$ by comparison with geometric sums using
$U_j=(1+o(1))j$. Also $S_n(\tau)/\tau\to1$ whenever
$\tau\to\infty$ with $\tau=o(n)$. The upper bound follows from
$S_n\le S$. For the lower bound retain $j\le A\tau$ and use
$U_{nj}\le U_j/(1-A\tau/n)$, obtaining a lower limit at least
$\int_0^A e^{-v}\,dv$ for every fixed $A>0$.

At any finite global winners consistency gives $\kappa\to1$
and $\tau=o(n)$. Hence $\tau\to\infty$ on a subsequence would
give $\limsup C_n/t\le-\log K<0$ by (5). Together with $t>K$
this confines all such winners eventually to a compact positive
width interval on each coupling path of probability one.

## Choice and estimator laws

On compact positive boxes in $\kappa,\tau$, (4) and Taylor expansion
at one give uniformly
$$
 C_n(\kappa,\tau)\ \longrightarrow\
 \kappa\tau\log\frac{\kappa\tau}{K S(\tau)} .
$$
At $\kappa=1$ this is precisely the
[generalized beta power criterion](2026-12-13-genbeta-power.md#experiment-and-limit-law).
Only the limiting function and its Poisson law are needed from that
comparison. There is no restriction on the sign of $c_0$ here.

For clarity, $B_*$ is continuous at zero since $S(\tau)\to1$
there, strictly negative on $(0,K]$, and tends to $-\infty$ at
infinity by $S(\tau)/\tau\to1$. Its maximum exists. For uniqueness
use the [mark argument](2026-12-13-genbeta-power.md#3-smooth-convergence-and-uniqueness-of-the-limit).
Condition on all marks except $U_j$ for $j\ge1$. Its position
is uniform between its neighbors. As a function of that position
the maximum of (2) is 1-Lipschitz because every positive trial
has derivative $e^{-U_j/\tau}/S(\tau)\in(0,1]$ and zero width
has derivative zero. Almost surely the maximum is differentiable
there, so all winners have the same derivative by contact from
below. This holds simultaneously for every positive mark. A sharp
and a positive winner cannot tie, and ratios of two positive
mark derivatives determine $\tau$. This gives uniqueness. The
maximizer is measurable by comparing compact interval suprema on
a countable exhaustion, using continuity. A positive winner has
$M>0$ and $\tau_*/S(\tau_*)>K$.

Along a coupled subsequence of finite winners, pass to a convergent
further subsequence of widths with limit $\tau'>0$. The first
term in (4) is nonpositive and $\hat\kappa\to1$, so the upper
limit of the gain is at most $B_*(\tau')$. For a lower bound
compare against the sharp fit and each fixed width with rate
$\kappa_H\to1$, giving lower limit at least $M$. Thus $\tau'$
must equal $\tau_*$. In particular if $\tau_*=0$ the sharp
fit wins eventually, despite arbitrarily close finite approximants.
If $\tau_*>0$ a fixed positive trial strictly beats the sharp
value eventually. This proves exact selection, width and gain
convergence on the coupling. Also $\hat u\to u_*$ and on positive
paths $n\lambda_0(\hat c-m)=\hat\tau\log\hat u\to D$.

The finite score in (4) yields
$$
 n(\hat\kappa-\kappa_H)
 =\hat\kappa\kappa_H\hat\tau
   \{\log\hat u-\psi(1+\hat k)\}
 \ \longrightarrow\ \tau_*(\log u_*+\gamma)=\tau_*+M .
$$
The correction vanishes identically on sharp paths. Since
$B=\sum_{i=2}^n E_i$, the fluctuation $\sqrt n(\kappa_H-1)$ is
asymptotically standard normal and independent in the limit of
the spacing functionals above. Indeed remove any fixed prefix
before the CLT and use the delta method for $n/B$. Extend
factorization to all bounded tests of the spacings by $L^1$
approximation with conditional expectations on increasing prefixes.
This proves (3). The remaining limits use $\hat k=\hat\kappa\hat\tau/n$
at positive widths, $a=e^{\epsilon c}$, and the identity
$L_H-L_{\rm truth}=E_1+B-n-n\log(B/n)$.

## Boundary probability and numerical checks

With $V_j=U_{j+1}-U_1$ for $j\ge0$, define
$$
 D_0=\max\left(0,\inf_{\tau>K}
   \tau\log\frac{\sum_{j\ge0}e^{-V_j/\tau}}{\tau/K-1}\right).
$$
Some trial beats zero in (2) exactly when $U_1>D_0$, up to null
equality, by separating the zero mark in $S$. Since the $V_j$
are independent of $U_1$, the limiting sharp probability is
$$
 p_H=1-\mathbb E[e^{-D_0}].
$$
The [probability calculation for the same process](2026-12-13-genbeta-power.md#5-how-often-is-the-fit-a-boundary-law)
gives $p_H\ge1-\zeta=0.59941\ldots$ with $\zeta$ the smaller root
of $\zeta=e^{K(\zeta-1)}$, and $1-p_H\ge0.02656\ldots$ from the
single trial $\tau=3$. The
[conditional Monte Carlo calculation](2026-12-13-genbeta-guide.md#probability-of-choosing-the-smaller-support-law)
estimates $p_H$ as 0.962985 with Monte Carlo standard error
0.000109. This estimate applies directly because the entire process
in (2) agrees in law.

The [paired numerical check](2026-12-14-trgamma-check.py) uses seed
20261214, 4,096 paths, $\lambda_0=1.7$, $a_0=2.5$, 1,024 centered
marks including zero, and 65 geometric widths from 1.25 to 20.
Run from the repository root with

    OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 nice -n 10 python3 dev/research/evaluations/2026-12-14-trgamma-check.py

The limiting grid gave 144 positive wins. The profile error is
the median of the maximum absolute discrepancy across widths
between (4) optimized in rate and (2). The rate correction error
compares $n(\hat\kappa-\kappa_H)$ with $\tau_*+M$ at the respective
grid winners, taking median absolute errors on joint positive wins.

| $n$ | Finite wins | Decisions differing from limit | Profile error | Joint positive wins | Rate correction error |
|---:|---:|---:|---:|---:|---:|
| 1,024 | 148 | 22 | 0.243089 | 135 | 0.495367 |
| 16,384 | 145 | 11 | 0.053828 | 139 | 0.098216 |
| 65,536 | 144 | 4 | 0.026397 | 142 | 0.035321 |

Keeping alternate widths gave the same win counts. The normal
fit was always below the sharp fit in these runs. Direct checks
with both original densities on one path per batch of 64, at
the best finite grid trial and largest width, differed from the
profile gains by less than $1.4\times10^{-10}$. These checks use
floating point and a truncated grid. They do not certify global
optimization or the software's finite-tolerance decision.

## Relation to Lean

The earlier [physical_rates_and_bulk](../../lean/Asymptotics/Families/GenGammaFreePowerBulk.lean)
assumes [MaximizesInProbability](../../lean/Asymptotics/Basic/Model.lean)
in the ordinary finite domain. That requires finite maximizers
with probability tending to one, which fails under either truth
here. The [held-scale result](../../lean/Asymptotics/Families/Disc2WidthRounding.lean)
uses a different width comparison.

The [signed closed-fit theorem](../../lean/Asymptotics/Families/LeftGammaJointFit.lean)
for generalized gamma already contains the common profile's
width, endpoint, bulk limit and sharp-branch probability limit.
Explicitly, in [LeftGammaRace.profiled](../../lean/Asymptotics/Families/LeftGammaRace.lean)
use rate argument $\lambda_0$, data $d_i=Y_i-c_0$ and pair
$(\lambda,\tau)$. The first mark contributes
$n\lambda(m-c_0)$, so this profile equals $L_H$ plus (4), including
the sharp interpretation at width zero. In
[LeftGammaClosure.scaledEndpoint](../../lean/Asymptotics/Families/LeftGammaClosure.lean)
the endpoint is $-n\lambda_0(c-c_0)$ because that chart uses
$-d_i$. The signed theorem uses location $\log a_0$ and sign
$-\epsilon$ on the original log observations. See also the
[formalization report](2026-12-05-asymp-left-report.md).

[TrGammaEdgeLaw.closed](../../lean/Asymptotics/Families/TrGammaEdgeLaw.lean)
now proves the joint law in both orientations for a measurable estimator
attaining the closed optimum with probability tending to one. The log
likelihood omits the data-only Jacobian. The two ordinary shape coordinates
are set to zero on the sharp branch.
[TrGammaEdgeSelection](../../lean/Asymptotics/Families/TrGammaEdgeSelection.lean)
gives the limiting attainment probabilities and excludes lognormal
competitors with probability tending to one. The stronger finite-sample
uniqueness result, gains and second-order rate correction remain written.
