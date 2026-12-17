# Smoothing a positive-density endpoint

Written theorem and applications, 13 December 2026. This gives one
argument for the transition from an exact support constraint to a
smooth penalty. It yields three new global estimator laws, including
the **same** selection probability for the exponentially modified
Gaussian at exponential truth and the skew-normal at half-normal truth.

| Model | Truth | Free parameters covered here |
|---|---|---|
| [EMG](../../../univariateML-cpp/include/cppunivariate/distributions/emg/README.md) | translated exponential | all |
| [Bhattacharjee](../../../univariateML-cpp/include/cppunivariate/distributions/bhatt/README.md) | uniform | all, or the centre held at truth |

We work with exact global maxima in the closure. Contact values are
the limiting suprema along allowed paths. In both applications the
edge can move away from the data before the smoothing width goes to
zero. A held endpoint or held uniform half-width can change the value
at contact and is outside these three results. The conclusions are
about estimation under iid sampling. The [EMG estimator theorem](../../lean/Asymptotics/Families/LeftEMGEdgeDecision.lean)
now gives (8), the gains and exact selection over the full closure.
The [global comparison](../../lean/Asymptotics/Families/LeftEMGEdgeGlobal.lean)
allows arbitrary measurable reports of exact maximizers with probability
tending to one. It uses the displacement relative to the sample minimum,
so its limiting location adds the first depth to the winning displacement
in (7). Both [skew-normal orientations](../../lean/Asymptotics/Families/SkewNormalGlobal.lean)
now use the same Lean definitions of the winning displacement, width and
gain. The [Bhattacharjee theorem](../../lean/Asymptotics/Families/BhattUniformLaw.lean)
gives (9), both gains and the decision for each mask. The
[ordinary attainment theorem](../../lean/Asymptotics/Families/BhattUniformFinite.lean)
also controls ties.

## A common criterion

Measure an edge displacement $d_j$ **inward** from truth in units
of the typical first spacing. Write $Y_{ji,n}$ for the ordered sample
depths in those same units. For $J\ge1$ edges constrain $d\in D$ at all widths. Take $D$ to be either
$\mathbb R^J$ or its diagonal (equal displacements). Take a common
smoothing parameter $t\ge0$ with edge widths $r_jt$, for fixed
$r_j>0$. At $t=0$ the only constraints locally are
$d\in D$ and $d_j\le Y_{j1,n}$. Let $d_n^0$ be the coordinatewise
greatest such vector. It is the vector of first depths, or the
constant vector of their minimum on the diagonal.

Suppose, after profiling other coordinates and subtracting a common
random constant, the following conditions hold on a coupling of the
samples. Pathwise limits below are almost sure.

1. For each edge, $Y_{ji,n}\to E_{ji}$ for fixed $i$, with independent
   rate-one Poisson arrival sequences on different edges. For **every**
   sequence $h\to\infty$, $h=o(n)$, and $v>0$,
   $Y_{j,\lfloor hv\rfloor,n}/h\to v$. The corresponding count of
   ordered depths is $n$ per edge. These statements follow for the
   usual quantile spacing coupling when one-sided edge density limits are
   finite and strictly positive, with depths scaled by $n$ times the edge density.
2. Global maximizers exist and all have $\|d\|+t=o(n)$ on this
   coupling. Equivalently one needs ordinary consistency in physical
   units here when these are the coordinates multiplied by $n$.
   Every bounded trial in $D$ at positive $t$ is available locally,
   and so are the feasible hard trials. The best hard fit must be at
   $d_n^0$ eventually. Write the hard objective as
   $H_n(d)$ extended smoothly past contact, with $H_n(0)=0$ and
   $\partial_j H_n(d)\to1$ whenever $\|d\|=o(n)$.
3. At positive width write the objective as
   $$
    H_n(d)+R_n(d,t)-\sum_{j,i} P_{ji,n}(d,t),\qquad P_{ji,n}\ge0.
    \tag{1}
   $$
   Along all sequences with $\|d\|+t=o(n)$ require $R_n=o(t)$.
   Let $\psi_j$ be strictly positive, continuously differentiable
   with $\psi'_j<0$, integrable on $[0,\infty)$ and diverging at
   $-\infty$. For any sequence of indices and such coordinates, if
   $(Y_{ji,n}-d_j)/(r_jt)\to z$ finite or $-\infty$, require
   $\liminf P_{ji,n}\ge\psi_j(z)$. On compact sets of $(d,t)$ with
   $t>0$ the total penalty must converge uniformly to
   $\sum_{j,i\ge1}\psi_j((E_{ji}-d_j)/(r_jt))$.
4. For every $s>0$ assume
   $$
      \int_{-s}^\infty \psi_j(x)\,dx>s .                     \tag{2}
   $$
   To identify both location and width assume that for two distinct
   pairs $(b,a)$, $a>0$, the functions
   $u\mapsto-\psi'_j((u-b)/a)/a$ differ for all sufficiently large $u$.
   The latter condition is sufficient, and stronger than necessary.

Conditions on sequences apply to subsequences too. Instead of the
almost sure coupling one may verify them along a further coupling
from every subsequence, since the resulting weak law is unique.

**Theorem.** Let $d^0$ be given by the rule for $d_n^0$ with $E$
in place of $Y$. Compare the hard value $\sum_j d^0_j$ at $(d^0,0)$
with the positive-width values
$$
 L(d,t)=\sum_j\left(d_j-\sum_{i\ge1}
     \psi_j((E_{ji}-d_j)/(r_jt))\right),\qquad d\in D,\quad t>0.
 \tag{3}
$$
There is almost surely a unique winner $(D_*,T_*)$. Denote its gain
over hard by $M$. Then for any measurable maximizing choice, jointly
with the first depths,
$$
 (\hat d,\hat t,L_n^{\max}-L_n^{\rm hard},1_{\{\hat t=0\}})
 \ \Rightarrow\ (D_*,T_*,M,1_{\{T_*=0\}}).                    \tag{4}
$$
Here $L_n^{\rm hard}$ denotes the best hard fit. The indicator
assertion includes vanishing probability of ties between the two
components. In the unrestricted displacement case $D_*-d^0,T_*,M$
are independent of the first arrivals by translation of each process.

### Proof

By the strong law $E_{ji}/i\to1$, so monotone integrability bounds
the series tails uniformly on compacts with positive width. Consider
an escaping subsequence of competitive sample maximizers, or of
competitive limit trials. Put $h=\max_j|d_j|+t\to\infty$ and pass
to a subsequence with $d_j/h\to b_j$, $t/h\to a$. Hard fits cannot
escape by feasibility and the loss for large negative displacements.
For smooth fits the unpenalized objective, $H_n+R_n$ or $\sum_j d_j$, divided by $h$
tends to $\sum_j b_j$. For $a>0$, Fatou's lemma on the nonnegative
penalty step functions with index $\lfloor hv\rfloor$ gives a lower
bound for the scaled total cost,
$$
 \sum_j\int_0^\infty\psi_j((v-b_j)/(r_j a))\,dv>\sum_j b_j .
$$
Extend the functions by zero for unavailable indices. Use (2) for
positive $b_j$ and positivity otherwise. If $a=0$ and some $b_j>0$,
the cost diverges on $0<v<b_j$. Otherwise at least one $b_j<0$
and the scaled gain is already negative. This proves confinement.

Suppose next $t\downarrow0$ along bounded competitive smooth trials.
A strict limiting violation costs infinity by the first mark. A feasible
limit has value at most the hard value, with equality only at $d^0$.
Thus the displacements converge to $d^0$ and **every** first penalty
must vanish. Each binding edge then has
$(Y_{j1,n}-d_j)/t\to+\infty$ by condition 3, using the corresponding
$E$ in the limit experiment. For unrestricted displacements every
edge binds. On the diagonal use the edge of minimum first depth,
unique almost surely. In both cases all coordinates are below those
of the best hard fit by distances much larger than $t$. The gradient
bound gives a loss larger than the possible $o(t)$ remainder.
This contradicts competition. Consequently the smooth part of the
limiting superlevel set at the hard value is compact away from zero,
possibly empty. Existence follows by continuity and the hard option.

To prove uniqueness vary one $E_{ji}$ with $i\ge2$ conditionally on
all other arrivals. Its law is uniform between its neighbors. The
optimal value is measurable by comparison with a countable dense
set of smooth trials and the hard point. It is finite and nondecreasing
in the varied mark, hence differentiable almost everywhere. At such
a mark every maximizing trial has the value's derivative, by touching
from below. This holds simultaneously for all those marks by
conditional integration. Hard gives zero, smooth gives a strictly
positive derivative. Equality of the smooth derivatives along the
unbounded arrivals identifies $(d_j,r_jt)$ by condition 4 on every
side. The unique choice is measurable, for example by dense trials
approaching a positive gain, using the hard choice otherwise.

On the coupling, any smooth maximizing subsequence has a convergent
further subsequence away from zero width. Its limit wins by compact
convergence and comparison with each fixed smooth trial and the
hard point. A strict smooth gain in the limit is witnessed eventually
by a fixed trial on that path. Thus all choices converge and the face
indicators eventually agree, proving (4). $\square$

## Two penalties and a probability bound

For Gaussian smoothing use $\psi=-\log\Phi$. For the generalized
error model in the midpoint coordinates of the
[uniform proof](2026-12-13-ged-uniform.md) use
$\psi(z)=e^{-\gamma-z}$ with Euler's constant $\gamma$.
Both satisfy a stronger form of (2) with integral $\ge K s$, $K>1$.
For Gaussian smoothing $K=\log 2+\sqrt{2/\pi}$ works. On $[-s,0]$
integrate the convex tangent at zero and on $[0,\infty)$ integrate
$1-\Phi$, obtaining $s\log 2+(s^2+1)/\sqrt{2\pi}\ge Ks$.
For the second penalty $K=e^{1-\gamma}$ works by minimizing
$e^{s-\gamma}/s$. The log of the identifying derivative in condition
4 has leading quadratic and linear terms $-(u-b)^2/(2a^2)$
for Gaussian smoothing and is $-(u-b)/a-\gamma-\log a$ for the
second penalty. These determine both coordinates.

For either penalty the two outcomes have strictly positive probability.
For a smooth win take all $d_j=B$, $t=B$ for large fixed $B$,
and require every first arrival below one. The first penalties
are bounded independently of $B$. A sufficiently long empty interval
after each first arrival then makes the further penalties small with
positive probability by integrability and the Poisson mean formula.

For a hard win choose $1<K'<K$. With positive probability
$E_{ji}-E_{j1}\le K'(i-1)$ on every side for all $i$. This is
independent of the first arrivals. The random walk of successive
spacings minus $K'$ has negative drift and finite supremum almost
surely. A sufficiently long initial stretch of small increments
supplies enough slack for the independent future with positive
probability. On this event a left Riemann sum bounds the penalty
at each positive displacement $x=d_j-E_{j1}$ relative to contact by
at least $Kx/K'$. For $x\le0$ the gain is already strictly negative.
This proves a hard win for free displacements. For equal displacements
put $x=d_1-\min_j E_{j1}$. When $x>0$ the first penalty of the binding
edge alone is at least $\psi(0)$, so $Jx<\psi(0)$ cannot win.
For larger $x$ the summed gains over the individually fitted edges
are at most $-(K/K'-1)x$ by the binding edge. Require in addition
$\sum_j(E_{j1}-\min_l E_{l1})<(K/K'-1)\psi(0)/J$ to beat this
possible difference in hard values. This event also has positive
probability.

For [skew-normal](2026-12-13-sn-half.md) use the Gaussian penalty
with one edge and $r_1=1$. In the notation there, subtract $nc m_n$
from our $d$ to center at the sample extreme. The Gaussian profile
difference has derivative tending to one on $o(n)$ shifts, and the
penalty is exact. Restrict to positive slant including its infinite
limit by consistency. For [GED and fixed-ratio SGED](2026-12-13-ged-uniform.md)
use the second penalty, $d_j=-z_j$, $r_j=w_j$ and $t=n/\nu$.
The hard extension is $-n\log(1-\sum_j d_j/n)$ and the remainder
is $n\log G(t/n)=O(t^2/n)$. At bounded standardized depth the
finite power tends to the stated exponential even for $t=o(n)$,
since $(1-tv/n)^{n/t}\to e^{-v}$ for bounded converging $v$
with its limit in the exponent. At a diverging negative depth
Bernoulli's inequality forces divergence. Compact convergence is
proved there by a geometric bound. The competitive tightness theorem
there gives condition 2 on a further subsequence from any subsequence.
The fixed positive width fractions are important. The
[free-skew exception](2026-12-13-ged-uniform.md#refinement-for-held-mean-and-free-skew)
allows a vanishing fraction on a binding side.

## Compactness and consistency for two convolutions

We give a shared argument including the normal truths used in the
[normal limits](2026-12-13-normal-convolutions.md).
Write the observation as
$$
 X=\mu+\sigma Z+bV
$$
for independent standard normal $Z$ and either $V$ standard exponential
(EMG, $b=1/\lambda$) or $V$ uniform on $[-1,1]$ (Bhattacharjee,
$b=a$). Allow $\sigma,b\ge0$, with $s=\max(\sigma,b)>0$.
Include the closed support at $\sigma=0$. We consider all parameters
free or, for Bhattacharjee only, $\mu$ held. At a normal truth take
$b=0$ and at a hard truth take $\sigma=0$.

The density is upper semicontinuous jointly in parameters and data
on this chart. If $\sigma>0$ use the Gaussian integral representation.
For $\sigma\to0$ with $b$ positive use the conditional density given
$Z$, bounded by $C/b$, and reverse Fatou with the inclusive density
of $V$. The hard likelihood can be approximated at every occupied
contact. For EMG decrease $\mu$ by $\sqrt{\sigma}$, and for the
uniform increase $b$ by $\sqrt{\sigma}$, as $\sigma\downarrow0$.
Dominated convergence conditional on $Z$ gives the full values.
Normal fits are also limits of positive $b$.

For some fixed $C,c>0$ the common bound is
$$
 f(x)\le (C/s)\exp(-c|x-\mu|/s).                              \tag{5}
$$
Condition on the summand of smaller scale and use the bounded
exponentially decaying density of the larger. The remaining exponential
moment is uniformly bounded for $c$ small. In particular for nonconstant
data the average log likelihood tends uniformly to $-\infty$ on scale
collapse, scale explosion or escape of location with bounded scales.
Indeed the empirical mean absolute deviation about any $\mu$ is bounded
below by a strictly positive constant, and by $|\mu|$ minus the empirical
mean of $|X|$. This gives existence. Measurable choices follow by
maximizing on countably many compact boxes on each stratum. Equivalently
use a countable dense family of positive-scale trials attaining the
supremum in the limit, then select a measurable cluster point by nested
closed cubes as in the [skew-normal proof](2026-12-13-sn-half.md#1-existence-profiling-and-global-consistency).

On any coupling of samples from truth with empirical weak convergence and convergence
of the empirical first absolute and second moments, these bounds confine
all optimizers eventually to a common compact set. Two separated
intervals of positive limiting mass give the uniform lower bound on
absolute deviation. The truth log likelihood per observation converges
by these moment limits at the normal and hard truths. Along any convergent
subsequence of maximizers apply upper semicontinuous Portmanteau to
the product of the empirical law and the point mass at the parameters.
On the compact set log density is bounded above, and the population
expected log likelihood is uniquely maximized at truth by relative
entropy. Indeed the third cumulant for EMG is $2b^3$, and the fourth
cumulant for Bhattacharjee is $-2b^4/15$. Thus $b$ is identified,
then $\sigma$ by variance and $\mu$ by mean. This proves global
consistency including the competing faces.

For iid data the ordinary strong law suffices. At hard truths the
order-statistic couplings below satisfy the same moment requirements.
Uniform order statistics are cumulative sums of normalized exponential
spacings, giving weak convergence by the strong law, and are bounded.
For the exponential use the same spacings and the inverse CDF.
Weak convergence again holds. For empirical first and second moments
the fourth centered moments of the empirical averages are $O(n^{-2})$
by finite eighth moment and independence within each sample. Apply
Borel–Cantelli. Neither coupling requires independence across sample sizes.

## EMG at a translated exponential

Let $e$ be the true lower endpoint and $c>0$ the true exponential
rate. In the positive-scale model put $l=\mu+\lambda\sigma^2$.
Completing the square in the convolution gives the log density
$$
 \log\lambda+\lambda(l-x)-\lambda^2\sigma^2/2
       +\log\Phi((x-l)/\sigma).
$$
Use $d=nc(l-e)$, $t=nc\sigma$, $Y_{i,n}=nc(X_{(i)}-e)$.
For $d,t=o(n)$ the sample average $\bar X-l$ tends to $1/c$.
With $l,\sigma$ fixed, maximizing the part before the Gaussian
penalty gives the unique positive solution of
$$
 1/\lambda=\bar X-l+\lambda\sigma^2.                          \tag{6}
$$
Subtract the profiled hard extension at $d=0$. Then
$H_n(d)=n\log((\bar X-e)/(\bar X-l))$ with derivative tending to one.
Profiling before and after subtracting the quadratic cost shows
$-n\sigma^2/(2(\bar X-l)^2)\le R_n\le0$ by testing the unpenalized
rate. Thus $R_n=O(t^2/n)=o(t)$. The hard fit is at the minimum
with rate $1/(\bar X-X_{(1)})$. Global consistency excludes the
normal and any distant fits eventually.

For the depth coupling use partial sums $S_i$ of iid standard
exponentials, so $Y_{i,n}=-n\log(1-S_i/S_{n+1})$. The strong law
gives condition 1 with $E_i=S_i$ as well as a uniform lower bound
$Y_{i,n}\ge i/4$ eventually for large $i$. Gaussian tails then
give compact convergence in condition 3. Thus (4) applies with one
Gaussian edge and $r_1=1$.

In particular write $U_i=E_{i+1}-E_1$ for $i\ge0$. Compare zero
at $(0,0)$ with
$$
 B(x,t)=x+\sum_{i\ge0}\log\Phi((U_i-x)/t),\qquad x\in\mathbb R,\ t>0 .
 \tag{7}
$$
Write $(D,A)$ for the winner and $M$ for the winning value.
A positive gain requires $x>\log 2$ by the first mark. This is
exactly the [skew-normal experiment](2026-12-13-sn-half.md),
including its exact selection probability. With $Z$ standard normal,
jointly with the gain and indicator in (4),
$$
 \left(nc(\hat\mu-e),nc\hat\sigma,\sqrt n(\hat\lambda/c-1),
        nc(X_{(1)}-e)\right)
 \Rightarrow (E_1+D,A,Z,E_1).                                \tag{8}
$$
Here $E_1$, $Z$ and $(D,A,M)$ are mutually independent.
Indeed $nc(\hat l-\hat\mu)=o_p(1)$ and (6) reduces the standardized
rate fluctuation to $-n^{-1/2}\sum_i(c(X_i-e)-1)+o_p(1)$.
To see independence, count the scaled depths in any finite collection
of bounded disjoint intervals. Their one-observation probabilities
are the interval lengths divided by $n$ plus $o(1/n)$. On those
intervals the single-observation characteristic factor of the scaled
score is $1+O(n^{-1/2})$. The resulting cross term is $o(1/n)$,
so the joint transform factors in the limit. Counts determine the
joint law of every finite arrival prefix. On the coupling the scaled
depths converge to that prefix, and bounded measurable functions of
the entire arrival sequence admit $L^1$ approximation by bounded
continuous functions of prefixes. This proves the joint assertion.
Twice the gain over the fully specified truth tends to
$2M+2E_1+Z^2$ by Taylor expansion of the hard profile. The last
two terms give an independent $\chi^2_3$.

## Bhattacharjee at a uniform law

Write $[l_0,u_0]$ for the true interval and $B=u_0-l_0$. The
fitted uniform component has endpoints $l=\mu-a$, $u=\mu+a$.
Put
$$
 d_L=n(l-l_0)/B,\quad d_R=n(u_0-u)/B,\quad t=n\sigma/B.
$$
Use the full displacement plane with free centre, its diagonal
when $\mu$ is held at truth. Depths are $n(X-l_0)/B$ on the left
and $n(u_0-X)/B$ on the right, sorted separately. Uniform spacings
give condition 1 using independent exponential sequences from either
end and reversing the second half before normalization, as in
[the GED coupling](2026-12-13-ged-uniform.md#2-coupling-and-objective-comparison).
In particular depths eventually exceed $i/4$ for large ranks $i$
on each side. The hard fit is the shortest feasible interval, so
$$
 H_n(d)=-n\log(1-(d_L+d_R)/n).
$$
For a datum with standardized **fitted** inward distances
$z_L=(X-l)/\sigma$, $z_R=(u-X)/\sigma$ the remaining log factor is
$\log(\Phi(z_L)+\Phi(z_R)-1)$. This is at most
$\log\Phi(z_L)+\log\Phi(z_R)$. Use the latter for the two
penalties in (1). The residual log ratio per observation is
$$
 \log\left(1-\frac{\bar\Phi(z_L)\bar\Phi(z_R)}
                       {\Phi(z_L)\Phi(z_R)}\right),\qquad
 \bar\Phi=1-\Phi .
$$
For $\|d\|+t=o(n)$ one of $z_L,z_R$ is at least $n/(3t)$,
and both are at least $-o(n/t)$ on reference data. The Gaussian
tail bounds therefore make the absolute residual at most
$C\exp(-c_0(n/t)^2)$ for a fixed $c_0>0$ eventually. For example,
integrate the normal density over a unit interval to lower bound
the smaller CDF. Summing gives $o(t)$ even for slowly shrinking
physical width. The linear depth bound ensures compact convergence
of the two Gaussian sums. Together with consistency this verifies
(4) with $r_L=r_R=1$.

The Lean proof uses an equivalent [marked spacing construction](../../lean/Asymptotics/Families/BhattRace.lean).
It ranks observations by distance from the nearer endpoint. Each rank
carries an independent fair sign. [Pairing the two sides](../../lean/Asymptotics/Families/BhattWindow.lean)
bounds both shifts and the common width using just the nearer-end
penalties. The [far-end error](../../lean/Asymptotics/Families/BhattMass.lean)
therefore only needs to vanish on compact windows of positive widths.
The formal law uses the marked arrivals directly. The independent
Poisson and chi-square descriptions below are written identifications.

For either mask the reported law, jointly with (4), is
$$
 \frac nB(\hat\mu-\mu_0,\hat a-B/2,\hat\sigma)
 \Rightarrow
 \left((D_{*L}-D_{*R})/2,-(D_{*L}+D_{*R})/2,T_*\right).         \tag{9}
$$
For free centre, profile each displacement in (7) on its own centered
process for the **same** positive width, allowing negative $x$ and
retaining negative gains. Select smooth if some common positive width
gives a strictly positive sum. Otherwise select hard.
The two first arrivals are independent of this comparison. With held
centre write $d_L=d_R=d$. Pool the two processes and multiply the
depths by two, obtaining a unit-rate process by independent Poisson
counts. The coordinates $2d,2t$ now give exactly the one-edge
criterion (3), so
$$
 (2D_{*L},2T_*,M)\ \stackrel{\rm law}{=}\ (E_1+D,A,M)
$$
using (7) on the right. Thus EMG, skew-normal and the held-centre
uniform convolution share the **entire** limiting gain law and
selection probability. Twice the gain over fully specified uniform
truth adds an independent $\chi^2_4$ to $2M$ for free centre and
$\chi^2_2$ for held centre by the respective hard values.

In both new applications a strict smooth win is attained by an
ordinary finite fit with probability tending to one conditional on
that branch, since consistency excludes the other face. On the hard
branch the supremum over positive smoothing widths is approached
without attainment, apart from a tie event of vanishing probability.
This last conclusion uses the indicator part of the theorem.
