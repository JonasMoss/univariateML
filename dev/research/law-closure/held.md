# What fixing one coefficient changes

[Law inventory](README.md) · [Shape laws](shapes.md) · [Convolutions](mixtures.md)

These are pointwise results for any exact global choice in the
density-bearing closure, at the stated iid truth and with holds at truth.
As usual define choices arbitrarily on exceptional events of vanishing
probability. The endpoint, location and mean have distinct roles here.

## One-sided selection with the endpoint held

Take a symmetric positive density $k_\theta$ about zero and modify
$2k_\theta(y)$ by a factor $F_\theta(\alpha g_\theta(y))$, where
$F_\theta$ is a strictly increasing symmetric CDF and $g_\theta$ odd
and strictly positive for $y>0$. At a right-half truth all observations
are positive almost surely. With the join **held**, the likelihood for
every fixed $\theta$ is strictly increasing in slant, with supremum
the right-half likelihood. This works on any included radial boundary
as well. Consequently every closed maximizer has infinite positive
slant and the radial fit is exactly the half-model fit. Reflection
handles a left-half truth. This comparison does not require uniformity
as $\theta$ varies since each finite trial has a strictly better
competitor with the very same $\theta$.

Apply this to SN and ST with $\xi$ held, free slant and the
[displayed shape limits](shapes.md#ordinary-scales-and-slant).
Subtract $\xi$ and reflect as necessary. For SN the fitted width when
free is the root mean square, with root-$n$ relative error tending to
$N(0,1/2)$ by the CLT. With width held there is no remaining fit.
For ST use the [half-Student scores](../evaluations/2026-12-13-ht-fit.md#statistics-and-information)
for the free radial coordinates in log width and df, with reciprocal
df at infinity. In particular the limit is the maximizer of
$G^\top v-v^\top I v/2$, $G\sim N(0,I)$ in root-$n$ coordinates.
Use the displayed covariance in that proof on the free block.
At fitted df one **or** reciprocal df zero impose a nonnegative
increment in the shape coordinate. At either active bound the shape
stays there with limiting probability one half. Omit a held df,
including when held below one.

Indeed the half-Student proof with endpoint held gives confinement,
the score CLT, local strict concavity and the information identity.
For ST the extra restriction $\nu\ge1$ on estimated df preserves
confinement since the truth is still feasible. At one use the same
finite-df expansion restricted to the half space. At the restricted
width fit the normalized inward score is the efficient Gaussian score
plus $o_P(1)$ by Taylor expansion, so strict concavity gives exact
selection on its negative sign up to an event of probability tending
to zero. The same argument applies with no width nuisance. This covers
the half-normal corner as well as finite compatible df.

## Exponentially modified Gaussian at normal truth

Write $X=\mu+\sigma Z+hE$ with $h=1/\lambda$, $Z$ standard normal
and $E$ an independent unit exponential. Let truth be $N(m_0,s_0^2)$
and fit $h\ge0$. Define $Y=(X-m_0)/s_0$ and
$$
 (G_{1n},G_{2n})=n^{-1/2}\sum_i(Y_i,Y_i^2-1)
 \ \Rightarrow\ (G_1,G_2)\sim N(0,\operatorname{diag}(1,2)).
$$
There are three orders of the first identifiable change. The
[all-free result](../evaluations/2026-12-13-normal-convolutions.md)
uses order three. On the other slices the joint laws are as follows.

* **Location held**, scale free or held. Then
  $\sqrt n\hat h/s_0\Rightarrow(G_1)_+$, and, if free,
  $\sqrt n(\hat\sigma/s_0-1)\Rightarrow G_2/2$.
  Normal selection agrees with $G_{1n}<0$ with probability tending to one.
* **Scale held**, location free. Put $m=\mu+h$. Then
  $\sqrt n(\hat m-m_0)/s_0\Rightarrow G_1$ and
  $n^{1/4}\hat h/s_0\Rightarrow\sqrt{(G_2)_+/2}$.
  Normal selection agrees with $G_{2n}<0$ with probability tending to one.
  In particular the reported location absorbs the negative width change
  at the fourth-root rate.

In both cases twice the gain against the fitted normal tends jointly
to the square of the indicated positive Gaussian part divided by its
variance before clipping. Each normal selection probability tends to
one half.

**Proof.** The [compactness and consistency proof](../evaluations/2026-12-13-smoothing.md#compactness-and-consistency-for-two-convolutions)
applies on these closed slices. Its upper bounds hold on the larger
model and truth remains feasible. The pure exponential can be approached
by smoothing even with location fixed since almost surely no observation
equals the fixed endpoint. With free location displace it just below
contact as in that proof. Thus global competitors concentrate at the
normal truth. The same reasoning works at exponential truth below.

For held location use $t=h/s_0$ and relative scale change. The scores
at zero are $Y,Y^2-1$. The [uniform derivative bounds](../evaluations/2026-12-13-normal-convolutions.md#1-uniform-derivative-bounds)
apply by a smooth change to total mean, total SD and relative width.
Consequently the normalized Hessian tends to minus the indicated
information on shrinking neighborhoods by the LLN and a polynomial
third derivative envelope. The information identity follows by
differentiating the Gaussian convolution under the integral, using
finiteness of all polynomial moments of the exponential delay. Local strict
concavity, the score CLT and maximization on the half space give the
claim, including the score sign at the restricted optimum as above.

For held scale take $l=(m-m_0)/s_0$, $t=h/s_0$, $u=t^2$. In units
$s_0$, at $y=Y-l$ the log density is
$$
 \log\phi(y)+u B(y)+u^{3/2}C(y)+u^2 D(y)+O(u^{5/2}P(|y|)),
 \qquad B(y)=(y^2-1)/2.
$$
Here $P$ is a polynomial envelope. Indeed expand
$E\phi(y-t(E-1))$ and its log using the same derivative bounds.
$C$ is the third Hermite polynomial divided by three,
and $D$ a multiple of the fourth minus $B^2/2$, so
$EC(Y)=0$ and $ED(Y)=-1/4$. Taylor expansion of the derivatives
gives the same remainder orders after a location derivative, and
order $u^{3/2}$ after a derivative in $u$, using
$\partial_t/(2t)$ for $t>0$. The first derivative extends to zero.

Summing, the gain over truth is
$$
 \sqrt n(l G_{1n}+u G_{2n}/2)-n(l^2/2+u^2/4)
       +o_P(1+n(l^2+u^2)).
$$
This holds uniformly on shrinking neighborhoods. In fact centering
$B$ at $Y-l$ costs $O_P(u(\sqrt n|l|+nl^2))$ and the cubic term
is $O_P(u^{3/2}(\sqrt n+n|l|))$. The bounds give
$(\hat l,\hat u)=O_P(1/\sqrt n)$ and uniform quadratic approximation
on this scale. Its unique maximum gives the limits. On bounded
root-$n$ windows the $u$ derivative divided by $\sqrt n$ is
$G_{2n}/2-\sqrt n u/2+o_P(1)$ uniformly by the same bounds.
Thus away from a vanishing sign margin a negative score rules out
every positive optimum and a positive one rules out zero. This proves
the exact decision.

## Exponentially modified Gaussian at translated exponential truth

Write truth as $e+E/c$, $c>0$. With **rate held and endpoint free**
the [one-edge theorem and equation (8)](../evaluations/2026-12-13-smoothing.md#emg-at-a-translated-exponential)
apply unchanged after dropping the rate coordinate. Indeed in those
coordinates the linear term is exactly $d$ and the remainder is
$-t^2/(2n)$. The compactness proof above and all depth conditions
are unchanged. The sharp fit at the minimum still competes with the
same Poisson process.

With **endpoint held**, rate held or free, the answer changes.
Write $L_*$ for optimal log likelihood and $L_0^*$ for the optimum
at zero Gaussian width. Put $A_n=nc(X_{(1)}-e)$. Jointly,
$$
 (A_n,\ nc\sqrt{2\log n}\,\hat\sigma,\,
    n\log n\,(L_*-L_0^*),\ \sqrt n(\hat\lambda/c-1))
 \Rightarrow (A,A,A^2/4,G)
$$
where $A$ is unit exponential and $G$ an independent standard normal.
Omit the last coordinate at held rate. The probability of a positive
finite Gaussian width tends to one, despite the vanishing gain.

**Proof.** Put $v=nc\sigma$, $r=\lambda/c$,
$Y_{i,n}=nc(X_{(i)}-e)$. At the same rate the exact gain against
zero width is
$$
 B_n(r,v)=r^2 v^2/(2n)+\sum_i\log\Phi(Y_{i,n}/v-rv/n).
$$
For each finite sample with positive minimum depth, small enough
positive width beats zero by the Gaussian tail bound. By confinement
any winner has $r\to1$, $v=o(n)$. Work on the
[exponential spacing coupling](../evaluations/2026-12-13-smoothing.md#emg-at-a-translated-exponential)
where $Y_{i,n}\to S_i$ for fixed $i$, $S_i$ the rate-one arrivals,
and $Y_{i,n}\ge i/4$ eventually for large $i$. Moreover
$Y_{i,n}\sim i$ for $i\to\infty$, $i=o(n)$ by that representation.
Confinement holds on this coupling by the cited proof.

A winner must have $B_n\ge0$. If $v\to\infty$ along a subsequence,
order $v$ observations have depths below $2v$, so the negative sum
dominates $v^2/n$. On compact positive $v$ intervals the first
penalty alone dominates. Thus $v\to0$. Write
$w_n=A_n/\sqrt{2\log n}$. For any fixed $0<\epsilon<1$,
$v\ge(1+\epsilon)w_n$ is impossible eventually. Indeed the first
penalty has magnitude at least a constant times
$n^{-1/(1+\epsilon)^2}/\sqrt{\log n}$ by Mills' inequality,
whereas the positive term is $o(1/n)$.

Conversely at $v=(1-\epsilon)w_n$ and the best zero-width rate
$r_0\to1$, the sum of penalties is $o(1/(n\log n))$. For a fixed
initial segment use the first depth and the Gaussian upper tail
bound, with exponent strictly greater than one. Beyond a sufficiently
large fixed index use $Y_{i,n}\ge i/4$ and boundedness of $A_n$
on the coupling to sum a tail bounded by $\sum_i n^{-C i^2}$ for
some path-dependent $C>0$. Thus the trial gives at least
$(1-\epsilon)^2 A_n^2/(4n\log n)$ up to $o(1/(n\log n))$.
The positive term alone bounds the winning gain, less the loss in
the zero-width rate likelihood. Letting $\epsilon\downarrow0$ proves
$\hat v/w_n\to1$ and the stated gain. That rate loss is
$O_P(1/(n\log n))$ so strict curvature of the exponential log likelihood
gives $\sqrt n(\hat r-r_0)=o_P(1)$ if fitted. Finally the sample
minimum and exponential excesses are independent, and the former
contributes only $O_P(1/n)$ to the sample mean. The exponential CLT
gives the independent rate limit.

## Student at normal truth

Here is one argument for ordinary LST and standardized STD with **any**
combination of location and scale holds, including the extra LST
shape-only problem. With true $N(m_0,s_0^2)$ write
$$
 l=(m-m_0)/s_0,\qquad s=\log(S/s_0),\qquad a=1/\nu .
$$
Here $S$ is reported scale or SD respectively. The ordinary width
is $b=S(1-2a)^{j/2}$, $j=0$ in LST (use $b=S$ throughout),
$j=1$ in STD. Fit df, allowing $a=0$. Form the covariance $I$
of the scores at a standard normal $Y$, dropping held coordinates,
$$
 S_l=Y,\qquad S_s=Y^2-1,\qquad
 S_a=(Y^4-2Y^2-1)/4-j(Y^2-1).
$$
The joint root-$n$ limit in these coordinates is the maximizer of
$G^\top v-v^\top I v/2$ on $v_a\ge0$ with $G\sim N(0,I)$.
In particular after projecting out free nuisance scores the
information $J$ for $a$ is $3/2$ except in LST with scale held,
where it is $7/2$. For the corresponding efficient Gaussian score
$R$ the limiting shape coordinate is $R_+/J$, twice the gain
over the fitted normal tends to $R_+^2/J$, and the exact normal
decision converges jointly to $\mathbf1_{\{R<0\}}$.

**Global proof.** For $\nu\ge1$ the densities satisfy
$f(x)\le C b^{-1}(1+((x-m)/b)^2)^{-1}$, by boundedness of the
Student normalizer and Bernoulli's inequality with exponent
$(\nu+1)/2$. In a normal sample choose a fixed interval length
small enough that eventually almost surely no interval of this length
contains half the observations, with a uniform strict gap by empirical
CDF convergence. On scale collapse a fraction strictly larger than
half have density at most $C' b$ and the rest at most $C/b$,
so the mean log likelihood tends uniformly to minus infinity.
Large width and diverging location at bounded positive widths
are excluded by the same bound, using a fixed central interval.
The extra LST range $\nu<1$ is possible only with location held.
In that case the likelihood differs by a constant factor from the
half-Student likelihood on absolute residuals with endpoint zero.
Use its [global confinement](../evaluations/2026-12-13-ht-global.md)
including when scale is held.

On the resulting compact region in location, ordinary width and
reciprocal df include $a=0$, also $a=1/2$ for STD when $S$ is
free. The latter corresponds to the ordinary df-two limit. With
$S$ held the lower width bound excludes that limit. All included
limits are approximable within the holds. Compact continuity gives
attainment there, and the log likelihood has a uniform integrable
envelope $C(1+X^2)$ by $\log(1+x)\le x$ and compactness.
The uniform LLN and distinct polynomial versus Gaussian tails force
every winner to truth. The [derivative bounds](../evaluations/2026-12-13-ht-fit.md#1-derivatives-at-the-fixed-endpoint)
apply on the entire line here with no moving support. The chain rule
gives the displayed shape score since $\partial_a\log b=-j$ at zero.
Therefore the local Hessian LLN, strict concavity and score sign
argument of the first section apply, with positive definiteness by
the distinct polynomial degrees. This proves the joint law and
selection probability one half.

## Restricting global fits and exact face decisions

Here is a common argument for holds that change the feasible set at
the scale of the limit experiment. Let $L_n$ be total log likelihood.
Fix a set of ordinary candidates $A$ satisfying the holds. Use a closed
extension $D$ in which every candidate's likelihood is approachable
under those **same holds**, on the sample event under consideration.
If $D$ contains the true law $P$ and has a maximizer, then
$$
 \sup_A L_n=\max_D L_n\ge L_n(P).
$$
Consequently any bound confining **all** ambient candidates with
$L_n\ge L_n(P)$ also confines every restricted winner. This implication
uses no smoothness. It works with a smaller benchmark if the restricted
supremum dominates it. A bound only on the ambient winner does not give
the implication.

**Local comparison lemma.** Center the criterion by a common random
constant, write it as $F_n$ on the resulting feasible set $D_n$ in
local coordinates, and let $w_n$ be any maximizing choice. The following
is a pathwise statement, applicable on a coupling.

1. The sequence of winners is relatively compact in a metric space.
   Along every convergent subsequence $w_{n_j}\to w$, the point $w$
   belongs to the proposed limit set $D_*$ and
   $\limsup_j F_{n_j}(w_{n_j})\le F(w)$.
2. For each trial $v$ in a collection with $\sup_v F(v)=\max_{D_*}F$,
   there exist feasible trials $v_n$ with $\liminf_n F_n(v_n)\ge F(v)$.
3. The finite maximum of $F$ on $D_*$ has a unique winner $w_*$.

Then $(w_n,F_n(w_n))\to(w_*,F(w_*))$. Indeed comparison with every
trial gives the lower bound on the value. At any cluster point the
upper bound forces equality and hence the same winner. Relative
compactness finishes the proof. If every subsequence admits a further
subsequence coupled with these properties almost surely and with the
same limit law, the result holds in distribution, jointly with any
other statistics converging on these couplings.

Suppose a continuous nonnegative width $u$ denotes the ordinary branch
when positive and the exact face when zero. The joint convergence
includes the exact face indicator if, on $u(w_*)=0$, no subsequence
of positive-width winners can approach zero. Indeed an interior limit
already excludes zero widths eventually. At a face limit, the stated
exclusion forces eventual equality. A sufficient check is that any
such collapsing sequence would lose strictly to a feasible face trial
on some further subsequence. The loss can tend to zero. For example
$F_n(u)=-(u-1/n)^2$ on $[0,1]$ converges uniformly to $-u^2$ yet
every finite winner has positive width.

In the [held-scale GB2 proof](extra-gb2-scale.md#proof-of-the-comparison)
the large-width bound applies against truth. After profiling the rate,
bounded winning subsequences and attainable trials yield different
sets $D_*$ according as the endpoint equals or exceeds the held log
scale. The first Poisson arrival excludes collapsing positive widths
for a free opposite shape. In the [smooth NIG case](extra-nig-normal.md#a-restriction-theorem-at-the-normal)
the sign of the inward derivative at the best face trial supplies
the exclusion by concavity whenever the limiting sign is negative.
With physical scale held the signed coordinate instead has an interior
Gaussian limit with no atom at zero.

## Restricting a separated likelihood process

A useful rule for holds is the following. Suppose in local coordinates
$(v,t)$ the likelihood contrast converges on compact sets in the
uniform topology to
$$
 v^\top Z-v^\top I v/2+Q(t)
$$
with $I$ positive definite. Suppose the hold is exactly $v\in V$
for a fixed linear subspace, all compact local trials in this slice
are available eventually, and the restricted global maximizers are
tight in these coordinates. If $Q$ has an almost surely unique
finite maximizer, then the limiting shape is unchanged. The nuisance
limit is the $I$-metric projection of $I^{-1}Z$ on $V$. Indeed the
restriction preserves compact convergence. On any convergent joint
subsequence the limit must dominate every fixed trial in a countable
dense set, hence by continuity every trial. Separate maximization
gives the result, including convergence of values. Tightness must
be checked for the **restricted** maximizers. Tightness of the
unrestricted argmax alone would be insufficient.

Apply this to Huber with tuning free. The
[common-scale proof](../evaluations/2026-12-14-huber-global.md)
confines every fit competing with truth, which is feasible on the
indicated slices. Intersect the compact sets there with the holds
(in the common scale $s$, a physical scale hold is
$s\min(e,1)=\sigma_0$). Every retained face can be approached on
the slice. The same uniform population comparison gives consistency
and the compact argument gives attainment including feasible faces.

* **Normal truth**, hold either or both of location and physical
  scale. In [equation (2)](../evaluations/2026-12-14-huber-normal.md#result)
  drop held nuisance coordinates and use the best normal under
  the same holds for the gain. The independent cutoff and gain
  $(T,M)$ are unchanged, with $M>0$ almost surely. For tightness
  [bound (13)](../evaluations/2026-12-14-huber-normal.md#5-localization-and-selection)
  compares to truth uniformly and still excludes the left tail and
  large nuisance errors. In the right-tail comparison replace the
  normal maximum throughout by the restricted one. Its nuisance
  errors are root-$n$ tight by the sample mean and second moment
  formulas with held coordinates omitted. On those errors the same
  compact process convergence provides a strictly positive gain with
  arbitrarily high probability on a sufficiently large compact interval.
  This excludes the right tail and the exact normal just as in that
  comparison. The rule now applies with diagonal nuisance information.
* **Laplace truth**, hold location. In the
  [joint law](../evaluations/2026-12-14-huber-laplace.md#coordinates-and-law)
  drop the location error and compare to the Laplace fit with
  location held. Again the shape and gain $(U,M)$ are unchanged.
  The [shell bound](../evaluations/2026-12-14-huber-laplace.md#2-localization)
  applies to every competitor to truth on the smaller set. The best
  Laplace scale is now the mean absolute deviation about truth, hence
  root-$n$ tight. The process limit restricts to zero location error
  with the same independent $Q$. Its strictly positive maximum
  excludes exact Laplace selection with probability tending to one.

Both conclusions concern every maximizing choice. They use uniqueness
of the limiting maximizers and require no assertion of finite-sample
uniqueness on a held slice.
