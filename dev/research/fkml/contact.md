# FKML with a contact edge

[Issue #114](https://github.com/JonasMoss/univariateML/issues/114).
Written arguments under the iid assumptions, fitted square and inclusive
endpoint convention of [theory.md](theory.md). All holds are at truth in
the original FKML coordinates. The true left or right shape, or both,
equals one. A **contact side** here means a side with true shape one,
whether or not its fitted endpoint actually touches an observation.
Use total log likelihood. These are limits for every measurable global
choice. Existence almost surely eventually and consistency follow as
in [asymptotics.md](asymptotics.md).

## Uniform truth with both location and scale free

Write $t'_j$ for a fitted shape and $c_j=1/t'_j-1$ locally. The $c_j$
are nonnegative and a held one is zero. Use the fixed true scale as
distance unit. On each side write $y_{ij}$ for the inward distance of
observation $i$ to the true endpoint and $h_j$ for the outward displacement
of the fitted endpoint. Put $m_j=\min_i y_{ij}$. The clearances are
$m_j+h_j$. For $U=(X-L_0)/(2\sigma_0)$ define

$$
 S(U)=\tfrac12(1+\log U,1+\log(1-U))^T,\qquad
 I=\tfrac14\begin{pmatrix}1&\rho\\\rho&1\end{pmatrix},
 \qquad \rho=1-\pi^2/6.
$$

Take $Z\sim N(0,I)$ independent of $E_L,E_R$, independent exponentials
of rate $1/2$. Let $V$ maximize $Z^Tv-v^TIv/2$ over the nonnegative
quadrant with held coordinates fixed at zero. If $L_H$ is the log
likelihood of the uniform on the sample span, jointly

$$
 (n m_j,n\hat h_j,\sqrt n\hat c_j,n^{3/2}(m_j+\hat h_j))_j
 \Rightarrow (E_j,-E_j,V_j,V_j)_j,\qquad
 2(L_{\max}-L_H)\Rightarrow V^T I V.
$$

The indicators of exact shape one converge jointly to $1_{\{V_j=0\}}$.
With probability tending to one each fitted endpoint touches the
sample exactly when its shape equals one. Thus the exact uniform
selection probability with two free shapes tends to

$$
 P(Z_L\le0,Z_R\le0)=\frac14+\frac{\arcsin(1-\pi^2/6)}{2\pi}.
$$

This is about 0.138. With only one free shape the limit is $1/2$.
With both held it is one.

To calculate $S$, hold the endpoints fixed so
$\sigma=(R-L)/(2+c_L+c_R)$. At truth the spatial derivative of the
uniform log density vanishes. Differentiating $-\log(\sigma D)$
at fixed interior data therefore gives the displayed score, including
the scale term. Integrating against the uniform law gives $I$, using
$\int_0^1\log u\log(1-u)du=2-\pi^2/6$. The quadrant probability
follows from the Gaussian angular measure. The rest follows below.

### Free location and scale in Lean

[FKMLUniformCone](../../lean/Asymptotics/Families/FKMLUniformCone.lean)
proves existence of a measurable global fit almost surely for every
$n\ge3$ and strong consistency for each shape restriction. Eventually
the selected fit has positive shapes. For physical endpoints $l<u$ and
nonnegative deficits $c_j$, recover $\sigma=(u-l)/(2+c_L+c_R)$ and
$\mu=l+\sigma(1+c_L)$. Lean verifies the inverse and the positive
density condition, including equality at an endpoint exactly when the
corresponding deficit is zero.

Write $r=-\rho$. With both shapes free the unique solution is

$$
 V_j=4\max\left(0,Z_j,\frac{Z_j+r Z_k}{1-r^2}\right),\qquad k\ne j.
$$

If $k$ is held and $j$ free then $V_j=4\max(0,Z_j)$ and $V_k=0$.
For the quadratic objective $Q$ above, Lean proves continuity of this
solution and the bound $Q(V)-Q(v)\ge(1-r)\|v-V\|_2^2/8$ for every
feasible $v$. Thus a trial attaining the limit and a matching upper
bound with a penalty for endpoint slack imply convergence of the
shapes, endpoints and gain along convergent score and spacing paths.
For a free side $j$, the switching signal is $Z_j+r\max(0,Z_k)$ if
$k$ is free and $Z_j$ otherwise. Off its zero set a one-sided derivative
bound suffices to recover the exact face.

[FKMLUniformScore](../../lean/Asymptotics/Families/FKMLUniformScore.lean)
proves the joint input law for the actual iid sample. In physical units
the two inward sample spacings multiplied by $n$ tend to independent
exponentials of rate $1/(2\sigma_0)$, independent of the Gaussian
limit of $n^{-1/2}\sum_i S(U_i)$. Dividing the spacings by $\sigma_0$
gives the rate $1/2$ used above.

Each score component has variance $1/4$. Twice their difference is
the standard logistic variable $\log U-\log(1-U)$ of variance $\pi^2/3$.
This gives covariance $(1-\pi^2/6)/4$ and common-score information
$J=1-\pi^2/12$. The positive definite Gaussian law gives zero mass to
every switching line. Lean also proves the joint limit of the sample
spacings, quadratic optimizer and twice its quadratic gain.

[FKMLUniformFull](../../lean/Asymptotics/Families/FKMLUniformFull.lean)
proves the joint law for the actual global MLE. The theorem
`Cone.full_limit` applies to any measurable sequence that maximizes
globally almost surely eventually. The companion `Cone.exists_full_limit`
constructs a strongly consistent selection that maximizes almost surely
for every $n\ge3$. Both results cover each shape mask. They require no
additional likelihood or derivative assumptions.

Let $S=\sigma_0$, $L=SE_L$, $R=SE_R$ and $V$ be as above. The following
quantities converge jointly with the scores and spacings. Write $D_j$
for inward movement of the fitted endpoint and $A_j$ for its clearance
from the sample extreme, both in physical units.

| Statistic | Limit |
|---|---|
| $n(D_L,D_R)$ | $(L,R)$ |
| $\sqrt n(\hat\mu-\mu_0,S-\hat\sigma)$ | $S(V_L-V_R,V_L+V_R)/2$ |
| $\sqrt n(1-\hat t_j)$ and $\sqrt n\hat c_j$ | $V_j$ |
| $n^{3/2}A_j$ | $SV_j$ |
| $1_{\{\hat t_j=1\}}$ | $1_{\{V_j=0\}}$ |
| Twice the gain over the sample-span uniform | $V^T I V$ |
| Twice the gain over truth | $(L+R)/S+V^T I V$ |

The formal proof has four steps.

1. [Fixed endpoints](../../lean/Asymptotics/Families/FKMLUniformExpansion.lean).
   Use $t=c_L+c_R$ and a direction in the closed unit simplex.
   The absolute log likelihood remainder after the linear term for a
   single observation is bounded by $2t^2(1-\log u-\log(1-u))^2$.
   Divided differences extend its quadratic coefficient continuously
   to $t=0$. Density normalization identifies the mean there, and a
   uniform strong law controls all directions at once.
2. [Global comparison](../../lean/Asymptotics/Families/FKMLUniformFit.lean).
   A trial with clearance $n^{-2}$ at each end attains the lower limit.
   For the upper bound the width penalty and quadratic gap absorb the
   error from moving both endpoints. Consistency suffices to start the
   comparison.
3. [Exact faces](../../lean/Asymptotics/Families/FKMLUniformGradientSample.lean).
   Compare a fit with the fit obtained by setting one deficit to zero
   at unchanged endpoints. This finite comparison gives the required
   one-sided bound even at an extreme. Lean proves the probability of
   each face as a Gaussian region mass and evaluates the single-free-shape
   uniform probability as $1/2$. The two-free-shape arcsine evaluation
   above uses the standard Gaussian quadrant formula outside Lean.
4. [Fine clearance](../../lean/Asymptotics/Families/FKMLUniformPoleFit.lean).
   Exact contact is equivalent to shape one at any positive-likelihood
   maximum with positive shapes. For a slack endpoint, the spatial score
   balance and a reciprocal spacing bound isolate the extreme observation.
   Its contribution determines the clearance at rate $n^{3/2}$.

## Uniform truth with holds

[Lean](../../lean/Asymptotics/Families/FKMLUniform.lean) covers nine of
the 15 nonempty free subsets at uniform truth. The exact statements hold
almost surely for every $n\ge2$. Write $l=X_{(1)}$ and $u=X_{(n)}$.

**Held scale.** For all seven nonempty subsets of location and the two
shapes, the maximizing shapes equal $(1,1)$. The maximizing locations
fill $[u-\sigma_0,l+\sigma_0]$ when free and equal $\mu_0$ when held.
Indeed each density is at most $1/(2\sigma_0)$, attained at every
observation by truth. A nonuniform candidate has strictly smaller density
in the interior and at most one contact point. Two distinct observations
therefore suffice. The theorem `held_scale` allows any further restriction
containing truth by intersecting it with this maximizing set.

**Both shapes held at one.** For free location and scale, `argmax` gives
the unique midpoint $M=(l+u)/2$ and half-range $R=(u-l)/2$. For held
location the unique scale is $T=\max(\mu_0-l,u-\mu_0)$. Put
$A=u-\sigma_0$ and $B=l+\sigma_0$. In original distance units,
`joint_limit` gives the following law with $L,H$ independent exponentials
of rate $1/(2\sigma_0)$.

$$
 n(M-\mu_0,\sigma_0-R,\sigma_0-T,A-\mu_0,B-\mu_0)
 \Rightarrow ((L-H)/2,(L+H)/2,\min(L,H),-H,L).
$$

The final two coordinates also describe the held-scale interval with
free shapes. A single-valued law requires a selection rule. Choosing
the midpoint gives the first coordinate, while choosing the left end
gives $-H$. Together with the held-location results below and the
[free-location and free-scale results](#free-location-and-scale-in-lean),
this covers all 15 nonempty free subsets at uniform truth.

**Held location and free scale.** Put $s=\sigma/\sigma_0$,
so $1+h_j=s(1+c_j)$.

* If both shapes are free, the scaled displacement limits are again
  $(-E_L,-E_R)$, while both $\sqrt n\hat c_j$ tend jointly to
  $T=(Z_L+Z_R)_+/J$, where $J=\mathbf1^TI\mathbf1$.
  Also $\sqrt n(\hat s-1)\Rightarrow-T$ and
  $n(\hat c_L-\hat c_R)\Rightarrow E_R-E_L$.
  In particular the probability of exact uniform tends to **zero**.
  Equal shapes would force equal endpoint displacements, and independent
  exponential limits differ almost surely. Both shapes are strictly
  below one with limiting probability $1/2$. Each of the two ways
  to have just one shape equal to one has limiting probability $1/4$,
  by the derivative argument below.
* If only shape $j$ is free, let $k$ be the held side. The limits of
  $(n\hat h_j,n\hat h_k)$ are $(-E_j,-\min(E_j,E_k))$.
  Thus $n\hat c_j\Rightarrow(E_k-E_j)_+$ and $n(\hat s-1)$
  has the held side's displacement limit.
* If both shapes are held the tight centered uniform wins, with common
  displacement $-\min(m_L,m_R)$.

In all three cases the limit of twice the gain over truth is minus
the sum of the two limiting displacements plus $JT^2$ in the first
case only. All limits in each case are joint.

### One free shape with held location and free scale

[Lean](../../lean/Asymptotics/Families/FKMLUniformSingle.lean) proves
the following joint law for either choice of free shape. Write
$S=\sigma_0$, let $a$ be the free shape, and let $G_n$ be the total
log likelihood gain over truth. The opposite shape stays at one.
Let $F,H$ be the independent limiting inward spacings on the free and
held sides, in **physical units**, each exponential with rate $1/(2S)$.
Put $A=\min(F,H)$. Then

$$
 \left(n(S-\hat\sigma),\ n(S-\hat\sigma/\hat a),\ n(1-\hat a),\ 2G_n\right)
 \Rightarrow \left(H,\ A,\ (H-A)/S,\ (A+H)/S\right).
$$

Theorem `single_law` applies to every measurable sequence that almost
surely maximizes globally eventually. Theorem `exists_single_mle`
constructs such a sequence from sample size three. The free radius
$\hat\sigma/\hat a$ is used once consistency makes $\hat a$ positive.
The separate selection proof below establishes the exact atom at one.

**Proof outline.** Call the required held-side sample radius $r$ and
the larger of the two sample radii $M$. Any positive fit near truth
has scale $s\ge r$ and free radius $L\ge M$. For the upper bound, the
[log density bounds](../../lean/Asymptotics/Families/FKMLUniformCosts.lean)
use $\log((1+e^z)/2)\ge z/2$. For a free-side uniform coordinate $u$,
the error in the log moment is controlled by $\log(1+\delta/u)$.
Its empirical mean vanishes even for sample-dependent $\delta\to0$
by comparison with a countable family of fixed positive tolerances.
The [lower bound](../../lean/Asymptotics/Families/FKMLUniformSandwich.lean)
uses $s=r$ and $L=M+\varepsilon/n$ for each fixed $\varepsilon>0$.
Along any subsequence with convergent scaled spacings, letting
$\varepsilon$ decrease to zero [forces](../../lean/Asymptotics/Families/FKMLUniformRates.lean)
both $n(s-r)$ and $n(L-M)$ to vanish at every global maximum on
the good paths. This determines the gain as well.

**Distributional corollary (written).** For the likelihood ratio
against the fully specified truth, $(A+H)/S$ has the equal mixture
of $\chi^2_2$ and $\chi^2_4$ laws. The minimum $A$ is exponential
of rate $1/S$ and independent of which side wins. When $H<F$ the
statistic is $2A/S$, hence $\chi^2_2$. When $F<H$ it adds
$(H-F)/S$, an independent $\chi^2_2$ by memorylessness. Each ordering
has probability one half. This gives survival function
$e^{-t/2}(1+t/4)$ for $t\ge0$.

### Comparing the two boundary fits at held location

Fit both one-shape models to the **same sample**. Write $L_n,R_n$ for
twice the log likelihood gains when freeing the left or right shape,
respectively. For $U_i=(X_i-m+S)/(2S)$ put
$Z_n=n^{-1/2}\sum_i [1+\tfrac12\log(U_i(1-U_i))]$. This is the score
for decreasing both shapes together with endpoints fixed.
[Lean](../../lean/Asymptotics/Families/FKMLUniformFaces.lean) constructs
measurable fits and proves the joint law for every such pair of eventual
global maximizers on the two faces (`exists_pair`, `paired_law`).

Let $X,Y$ be the left and right limiting inward spacings in physical
units. They are independent exponentials of rate $1/(2S)$, independent
of the centered Gaussian score limit $Z$. Subtracting and maximizing
the two gains in the preceding formula gives `profile_law`,

$$
 (Z_n,L_n-R_n,\max(L_n,R_n))
 \Rightarrow (Z,(Y-X)/S,(X+Y)/S).
$$

Each side wins strictly with limiting probability $1/2$. Intersecting
either win with $Z_n<0$ gives $1/4$ (`win_probability`). Almost surely,
eventually, a strict left win forces the left shape below one in **every**
global centered fit with both shapes free, and conversely for a right win
(`exclude_loser`). Indeed, a maximizer with left shape one would be
feasible for the losing right fit. Both shapes could still be below one.

### Common shape at fixed endpoints

[Lean](../../lean/Asymptotics/Families/FKMLUniformSlice.lean) also gives a
sufficient condition for both shapes to move below one. Consider
$(m,Ss,s,s)$, which keeps both endpoints fixed at $m\pm S$. Substituting
the symmetric Tukey quantile into the FKML density gives exactly the
ordinary fixed-support Tukey log gain at $U_i$ (`diagonal_density`).
Write $J$ for the variance of the common score, $v=\sqrt n(1-s)$ and
$G_n(s)$ for log gain over the true uniform on this path.

For each $\varepsilon>0$ there is a deterministic $\delta>0$ such that,
almost surely for all sufficiently large $n$, simultaneously for
$1-\delta\le s\le1$, `diagonal_expansion` gives

$$
 |G_n(s)-(vZ_n-Jv^2/2)|\le\varepsilon v^2.
$$

Taking $\varepsilon=J/4$, any such fit competitive with truth satisfies
$Jv\le4(Z_n)_+$ (`diagonal_localization`). For every fixed bounded range
of $v\ge0$, these trials give a simultaneous lower bound for the global
gain (`interior_test`).

Along any subsequence with $Z_n\to z>0$ and $\max(L_n,R_n)\to g<z^2/J$,
almost surely every global maximizer eventually has both shapes below
one (`interior_of_score_gap`). Use $v=z/J$ and choose the expansion
tolerance small enough to preserve the strict gap. This test spends
the whole score gain competing with the boundary.

### Moving both endpoints at held location

[Lean](../../lean/Asymptotics/Families/FKMLUniformMotion.lean) constructs a
trial that recovers the two endpoint contributions up to an explicit
remainder. Write $r_L=m-X_{(1)}$, $r_R=X_{(n)}-m$ and fix $v>0$. Set

$$
 s=1-v/\sqrt n,\qquad R_j=r_j+n^{-2},\qquad
 a_j=Ss/R_j,\qquad q_n=(m,Ss,a_L,a_R).
$$

On any increasing subsequence with $n(S-r_j)\to e_j$ finite, the trial
eventually has strictly positive likelihood and both shapes in $(0,1)$.
Each endpoint clears its extreme by $n^{-2}$. In particular
$n(a_j-s)\to e_j/S$, $\sqrt n(1-a_j)\to v$ and
$n(a_L-a_R)\to(e_L-e_R)/S$ (`moving_trial`, `moving_shift`).
The separate lemma `shape_rates` transfers radius and scale limits to
shape limits for arbitrary fits with positive scale.

Write $d_n=(m,Ss,s,s)$ and define

$$
 D_n(v)=\sum_i\left[
 \log f_{q_n}(X_i)-\log f_{d_n}(X_i)
 -\tfrac12(a_L-s+a_R-s)\right].
$$

Almost surely, along every such subsequence with $Z_n\to z$, the trial's
log likelihood gain over truth satisfies (`moving_expansion`)

$$
 G_n(q_n)-D_n(v)\to vz-Jv^2/2+(e_L+e_R)/(2S).
$$

The endpoint term cancels against the better one-shape fit on the same
sample (`excess_limit`). At $z>0$ take $v=z/J$. If $D_n(v)$ eventually
stays above a constant strictly greater than $-z^2/(2J)$, every global
centered maximizer eventually has both shapes below one
(`interior_of_motion`). The next argument verifies the bound for
positive limiting spacings.

Let $p,u$ be the ranks of one observation under
$q_n,d_n$ respectively. The log density difference is bounded below by
the weighted mean of

$$
 (a_j-s)(-\log p_j)+(1-s)(\log p_j-\log u_j),
$$

with $(p_L,p_R)=(p,1-p)$, similarly for $u$, and weights proportional to
$p_j^{a_j-1}$. This follows from the tangent inequality for log-sum-exp
(`rank_lower`). Lean verifies the summed bound with existence of all
interior ranks (`motion_lower`).

### Positive score and the probability of leaving both upper faces

For every measurable sequence of centered fits that almost surely
maximizes globally eventually, [Lean](../../lean/Asymptotics/Families/FKMLUniformPositive.lean)
proves (`interior_liminf`)

$$
 \liminf_n P(\hat a_L<1,\ \hat a_R<1)\ge \tfrac12.
$$

The key [rank bound](../../lean/Asymptotics/Families/FKMLUniformRank.lean)
uses the fact that, when $e_L,e_R>0$, eventually $s\le a_j\le1$ on
each side. For $t=2\min(U_i,1-U_i)$ and any fixed
$K>\max(e_L,e_R)/S$, the two quantile equations and the trial clearance give

$$
 u_j^s-p_j^s\le 1-s/a_j\le K/n,\qquad
 2Sn^2p_j^s\ge1,\qquad t\le2u_j^s.
$$

When $t\ge4K/n$ the log loss is bounded using the relative power change.
For smaller $t$ use the clearance bound. Together these give
$\log u_j-\log p_j\le
2(1+\log(2Sn^2))(4K/n)^{3/4}t^{-3/4}$.
The empirical average of $t^{-3/4}$ converges almost surely to a finite
mean. Multiplying the sum by $1-s=v/\sqrt n$ therefore costs at most
$O(n^{-1/4}\log n)$.

The unnormalized weights lie between one and
$\exp(2(1-s)\log(2Sn^2))\to1$. Also $sp_j\le U_{ij}$, where
$U_{iL}=U_i$ and $U_{iR}=1-U_i$. The empirical mean of each
$-\log U_{ij}$ tends to one. These estimates and the finite limits
of $n(a_j-s)$ yield $\liminf D_n(v)\ge0$ (`motion_nonnegative`).
Consequently every global maximizer eventually leaves both upper faces
along every subsequence with strictly positive limiting spacings and
positive limiting score (`positive_interior`).

For the probability statement, take the positive part of the minimum
of the two spacings and score, setting it to zero if either fitted shape
equals one or exceeds it. The pathwise result preserves the weak limit
of this statistic. Its limit is positive with probability one half,
since both exponential spacings are positive almost surely and the
Gaussian score is centered and nondegenerate. The open-set inequality
gives the lower bound. The negative-score argument below supplies the
matching upper bound.

### Negative score and localization at held location

[Lean](../../lean/Asymptotics/Families/FKMLUniformNegative.lean)
also handles negative limiting scores. Fix any sequence that almost
surely maximizes globally eventually. Write $s=\hat\sigma/S$, let
$a,b$ denote the two fitted shapes and put $R_L=Ss/a$, $R_R=Ss/b$.
Almost surely along every strictly increasing subsequence with finite
physical spacing limits $(e_L,e_R)$ and $Z_n\to z<0$,
`negative_endpoints` and `negative_shapes` give

$$
 \sqrt n(1-s)\to0,\qquad n(S-R_j)\to e_j,\qquad
 \sqrt n(1-a),\sqrt n(1-b)\to0,\qquad
 n(a-b)\to(e_L-e_R)/S.
$$

In particular, each fitted endpoint clears its sample extreme by
$o(1/n)$. No assumption about staying on a single face is needed.

For an interior competitor, the
[upper comparison](../../lean/Asymptotics/Families/FKMLUniformUpper.lean)
uses the tangent of log-sum-exp at the equal-shape ranks. This time
both signs of endpoint displacement are allowed. For $d=|a-s|+|b-s|$
and $s,a,b\in[1/2,1]$ with $a,b<1$, `sample_upper` bounds the
gain over $(m,Ss,s,s)$ by

$$
 n\left[\frac{(a-s)D_L+(b-s)D_R}{2}
       +10d(1-s)W+8(1-s+d)(4d)^{3/4}M\right],
$$

where $D_j$ averages $-\log U_{ij}$, $W$ averages
$(1-\log U_i-\log(1-U_i))^2$, and $M$ averages $t^{-3/4}$.
All averages have finite limits. The last two terms in brackets are
$o(d+(1-s)^2)$ by consistency and `allowance_bound`.

Support gives $n(a-s)\le n(S-r_L)/S$ and the analogous right bound.
The diagonal quadratic expansion with tolerance $J/4$ penalizes
$\sqrt n(1-s)$ at least linearly when $z<0$. Comparing against the
better boundary gain forces both support inequalities to be tight
in the limit and the scaled common displacement to vanish. The two
one-shape laws handle subsequences on the faces.

### Exact shape selection with both shapes free

At uniform truth with location held and scale and both shapes free,
[Lean](../../lean/Asymptotics/Families/FKMLUniformChoice.lean) proves
the following limits for every measurable sequence of fits that almost
surely maximizes globally eventually (`shape_selection_probability`).

| Fitted shapes | Limiting probability | Limiting event |
|---|---:|---|
| Both below one | $1/2$ | $Z>0$ |
| Left alone equals one | $1/4$ | $Z<0$, $e_L>e_R$ |
| Right alone equals one | $1/4$ | $Z<0$, $e_R>e_L$ |

The [fixed-endpoint comparison](../../lean/Asymptotics/Families/FKMLUniformLift.lean)
is finite-sample. Suppose all observations are strictly inside the true
support, $s=\hat\sigma/S\ge1/2$ and $s\le a,b<1$. A global maximizer
must have positive likelihood. Multiply its scale and both shapes by
$k=1/\max(a,b)$ to reach a face with the same endpoints. If $p$ and $u$
are the old and new ranks, equality of the two quantiles gives

$$
 \frac{p^a-u^{ka}}{a}
 =\frac{(1-p)^b-(1-u)^{kb}}{b}.
$$

For $p>u$ the right numerator is at most $(k-1)u$. Consequently
$\log p-\log u\le4(k-1)$, with the same bound for complementary ranks.
This bound survives arbitrarily small endpoint clearance. Applying the
log-sum-exp tangent at the new ranks and using
$(-\log u)(-\log(1-u))\le1$ gives a lower bound on the log gain
per observation of $(k-1)[-s\,\mathrm{common}(x)-13(1-s)]$, where
$\mathrm{common}(x)$ is the summand in $Z_n$. Global optimality gives
(`interior_score`)

$$
 -s Z_n\le 13\sqrt n(1-s).
$$

Along the negative-score paths above with $e_L,e_R>0$, both endpoints
eventually lie inside the true support, so $s\le a,b$. The right side
vanishes and the left side tends to $-z>0$. Thus at least one shape must
equal one eventually. The limiting shape contrast identifies which one
when the spacings differ (`negative_choice`).

The score and spacing limits assign zero probability to the exceptional
events of a zero score, a zero spacing or equal spacings. The probability
proof uses a continuous signed function vanishing on those events and
the joint weak limit.

### Joint law with both shapes free at held location

[Lean](../../lean/Asymptotics/Families/FKMLUniformLaw.lean) proves
`joint_law` for every measurable sequence that almost surely maximizes
globally eventually. The theorem `exists_joint_mle` supplies a strongly
consistent choice that maximizes almost surely for every $n\ge3$.

Write $S=\sigma_0$, let $a,b$ be the fitted shapes and $s=\hat\sigma/S$.
In physical units let $L,R$ be independent exponentials of rate $1/(2S)$.
Independently let $Z\sim N(0,J)$ be the common score limit and $V=Z_+/J$.
For total log likelihood gain $G_n$ over truth, the joint limit is

$$
\begin{aligned}
(\sqrt n(1-s),n(S-\hat\sigma/a),n(S-\hat\sigma/b))
 &\Rightarrow (V,L,R),\\
(\sqrt n(1-a),\sqrt n(1-b),n(a-b))
 &\Rightarrow (V,V,(L-R)/S),\\
2G_n &\Rightarrow (L+R)/S+JV^2.
\end{aligned}
$$

The [pathwise proof](../../lean/Asymptotics/Families/FKMLUniformJoint.lean)
matches the moving trial to a quadratic upper bound when $Z>0$.
When $Z<0$ the fit attains the better boundary likelihood. The gain
formula implies an equal mixture of $\chi^2_4$ and $\chi^2_5$ by
independence. Lean states the limit in terms of $L,R,Z$.

### Direct test of uniform selection at held location

[Lean](../../lean/Asymptotics/Families/FKMLUniformSelection.lean)
proves the exact-uniform selection probabilities for free scale, held
location and either or both shapes free. For every measurable sequence
maximizing the ideal likelihood with probability tending to one,
`selection_probability` gives the limit of the probability that **both**
fitted shapes equal one. It is $1/2$ with either shape free alone and
zero with both free. `exists_centered_mle` constructs a measurable
maximizer almost surely for all $n\ge3$. The individual face
result above uses almost sure eventual maximization.

The [formal comparison](../../lean/Asymptotics/Families/FKMLUniformTrial.lean)
uses physical distance units. Let $R>r>0$ be the farther and nearer
sample radii about the held center, $S$ the true scale and $t=(R-r)/r$.
When the farther shape is held, feasibility forces scale at least $R$.
At that scale the uniform attains the density ceiling at every observation.
When the farther shape is free, take scale $r$, farther shape
$r/(R+(R-r)/10)$ and nearer shape one. Thus the farther extreme has
clearance $(R-r)/10$. Orient the farther side to the left and write
$u=(S+x-\mu)/(2S)$ in these coordinates. For a fixed $K$ with
$(S-r)/S\le Kt/40$ and sufficiently small gaps, the per-observation
log density loss relative to $1/(2r)$ is bounded by
$0.66t(1.1(-\log u)+0.1)$. The average of $-\log u$ tends to one
in both orientations. With average at most $1.1$ the loss is below
$0.9t$, whereas $\log(R/r)\ge0.9t$ for small positive $t$.
Such a $K$ exists along every sequence of scaled spacings converging
to distinct finite limits. The independent exponential limits tie with
probability zero and each side is farther with probability one half.

The following alternative competitor also gives the limiting gain.
It bypasses all localization, score-process and argmax arguments.
It also gives the missing exact-uniform selection probability of
**one half** when just one shape is free and the scale is free.

Standardize to true location zero and scale one. With probability
tending to one both sample extremes straddle zero. Orient the sample
by reflection so that its longer required radius is on the left.
Write $m$ for that side's gap to truth and $k$ for the other gap,
so $0<m<k<1$. The best centered uniform has scale $1-m$.
When the left shape is free, take the competitor

$$
 s=1-k,\qquad a=\frac{s}{1-m+n^{-2}},\qquad b=1.
$$

The shorter side touches its extreme at positive density while the
longer side has clearance $n^{-2}$. Write $y_i$ for inward distance
from the true left endpoint and $p_i$ for the competitor's fitted CDF.
Then $(y_i-m+n^{-2})/s=p_i^a/a+p_i$, valid also at $p_i=1$.
With $\delta=1-a=O_p(1/n)$ the log gain over the best centered uniform is

$$
 n\log((1-m)/s)-
 \sum_i\log\big[(1+p_i^{-\delta})/2\big]
 = n(k-m)/2+o_p(1).
$$

Indeed $m,k=O_p(1/n)$ by [the joint extreme law](theory.md).
The inverse identity implies $\max_i|\log p_i|=O_p(\log n)$
since $p_i^a/a+p_i\le (1+1/a)p_i^a$.
Consequently the log of the ratio $(p_i^a/a+p_i)/(2p_i)$ is
uniformly $O_p((\log n)/n)$. The average of $\log(y_i/2)$
tends to $-1$ by the law of large numbers simultaneously for both
orientations. Replacing $y_i$ by $y_i-m+n^{-2}$ changes this average
by $o_p(1)$. On $m\le M/n$ the $O_p(1)$ observations below $2M/n$
cost at most $O_p(\log n)$ each with high probability, since the
true minimum exceeds $n^{-2}$ with high probability. Above $2M/n$
the total change is bounded by $C_M n^{-1}\sum_i1/y_i=O_p(\log n)$
by the truncated reciprocal bound in the proof below. Take $M$ large.
Thus the average of $\log p_i$ tends to $-1$. Expanding
$\log[(1+e^z)/2]=z/2+O(z^2)$ gives the displayed gain, since
$n\delta=n(k-m)+o_p(1)$.

The gain converges to $|E_L-E_R|/2$, strictly positive almost surely.
With two free shapes the longer side is always available, proving
asymptotic exclusion of the exact uniform. With one free shape it is
available half the time by reflection. When the longer side is held,
its required radius forces scale at least $1-m$ and the centered
uniform achieves the density bound at every observation. Any other
shape loses strictly on interior observations. This proves the
one-half claim. With both shapes held the fit is always uniform.

## One contact side

See [exact selection and endpoint clearance](selection.md#a-single-contact)
for the additional face comparisons and their Lean coverage.

**Lean coverage for [#142](https://github.com/JonasMoss/univariateML/issues/142).**
The [physical transfer](physical_limits.md) covers all 15 nonempty free
subsets in each regime at arbitrary location and positive scale, with
either side at contact. It permits a measurable global maximizer from
a random sample size onward. The canonical statements below use
$\mu_0=\sigma_0=1$ and maximize almost surely for every $n\ge3$.
Finite-sample equalities refer to those canonical choices. For an eventual
maximizer they apply once the choices agree. The opposite
shape $r$ is regular on $[-1,1/2)$, critical at $1/2$ and fractional on
$(1/2,1)$. In the formulas below the contact shape comes first.

* With [location alone](../../lean/Asymptotics/Families/FKMLContactLocation.lean)
  free, the fitted endpoint equals the extreme observation. With
  [scale alone](../../lean/Asymptotics/Families/FKMLContactScale.lean)
  free, the same equality holds with probability tending to one.
  In both cases the inward movement times $n$ has an exponential
  limit of rate $1/2$.
* With [the contact shape alone](../../lean/Asymptotics/Families/FKMLContactShape.lean)
  or [both shapes](../../lean/Asymptotics/Families/FKMLContactShapePair.lean)
  free, the contact shape stays at one almost surely for $n\ge3$.
  Thus the other shape has the same law as when fitted alone.
  See the [regular](../../lean/Asymptotics/Families/FKMLContactRegular.lean)
  and [paired regular](../../lean/Asymptotics/Families/FKMLContactShapeRegular.lean)
  proofs for $r<1/2$, the [critical proof](../../lean/Asymptotics/Families/FKMLContactRegularCritical.lean)
  for $r=1/2$ and the [fractional proof](../../lean/Asymptotics/Families/FKMLContactShapeFractional.lean)
  for $r>1/2$.
* For $r<1/2$, [location and scale together](../../lean/Asymptotics/Families/FKMLContactRegularLocScale.lean)
  give a sixth law. At a left contact, both errors times $\sqrt n$
  converge to the same centered Gaussian with variance equal to the
  reciprocal of the profiled scale information. At a right contact
  the location error changes sign. The inward endpoint displacement
  times $n$ has an independent exponential limit of rate $1/2$.
* At $r=1/2$, [location and scale together](../../lean/Asymptotics/Families/FKMLContactLocScaleCritical.lean)
  have the same sign pattern and independent endpoint law. The coefficient
  rate is $\sqrt{n\log n}$ and the Gaussian standard deviation is $2/3$.
* For $1/2<r<1$, [the location-scale pair](../../lean/Asymptotics/Families/FKMLContactFractionalFit.lean)
  has rate $n^r$. The scaled scale error converges to the fractional
  Poisson score root divided by $1+r$. Location has the same limit at
  a left contact and its negative at a right contact. The scaled contact
  displacement retains its independent exponential law.
* With [location and the opposite shape](../../lean/Asymptotics/Families/FKMLContactOppositeFast.lean)
  free, the critical and fractional proofs give an exponential location
  limit independent of the shape error. The [regular proof](../../lean/Asymptotics/Families/FKMLContactShiftLimit.lean)
  gives the same independence, including at the lower shape bound. The shape law agrees with the fit at known location.
* With scale and the opposite shape free, [scale pinning](../../lean/Asymptotics/Families/FKMLContactScaleOppositePin.lean)
  gives the same independent exponential law for $n(1-\hat\sigma)$.
  The [regular proof](../../lean/Asymptotics/Families/FKMLContactScaleShiftLimit.lean)
  and [critical and fractional proofs](../../lean/Asymptotics/Families/FKMLContactScaleOppositeFast.lean)
  give the same shape limit as when fitted alone.
* For $r<1/2$, [location, scale and the opposite shape](../../lean/Asymptotics/Families/FKMLContactTripleLimit.lean)
  give a ninth law. Scale and the opposite shape have a joint root-$n$
  Gaussian limit in the interior. At $r=-1$ the information projection
  restricts the shape error to be nonnegative. The location error has
  the same root-$n$ limit as scale at a left contact and its negative
  at a right contact. The inward endpoint displacement times $n$
  has an independent exponential limit of rate $1/2$.
* For $1/2\le r<1$, the [same three free coefficients](../../lean/Asymptotics/Families/FKMLContactFastLimit.lean)
  give three independent limiting variables. The inward contact displacement
  times $n$ is exponential of rate $1/2$. The opposite endpoint displacement
  in units of $1/r$ has a standard normal limit at rate $\sqrt{n\log n}$
  for $r=1/2$ and a Poisson score root limit at rate $n^r$ otherwise.
  The opposite shape has a root-$n$ Gaussian limit. Dividing that limit
  by $r(1+r)$ gives the root-$n$ scale limit and the location limit at
  a left contact. The location sign reverses at a right contact.
* For $1/2\le r<1$, [the contact shape with location or scale](../../lean/Asymptotics/Families/FKMLContactPairLimit.lean)
  gives two more joint laws. Let $Z$ be standard normal at $r=1/2$ and
  the Poisson score root at $r>1/2$. The rates are $\sqrt{n\log n}$ and
  $n^r$, respectively. At a left contact, the scaled errors in location
  and contact shape tend to $(\max(0,Z)/r,-\max(0,Z)/r)$ when scale is
  held. With location held, the scaled scale and contact shape errors
  both tend to $\min(0,Z)$. At a right contact the location sign reverses.
  In both cases the inward contact displacement times $n$ has an independent
  exponential limit of rate $1/2$.
* For $1/2\le r<1$, [location, scale and the contact shape](../../lean/Asymptotics/Families/FKMLContactSpanLimit.lean)
  have root-$n$ errors with joint limit $(-A/(1+r),rA/(1+r),A)$ at a
  left contact. At a right contact the location sign reverses. Here
  $A=\min(0,G/I)$, with $I$ the information for the contact shape at
  fixed endpoints and $G\sim N(0,I)$. Independently, the inward contact
  displacement times $n$ is asymptotically exponential of rate $1/2$,
  and the opposite shift in units of $1/r$ has the unclipped limit $Z$
  at the fast rate above. The two endpoint limits are independent.

* For $1/2\le r<1$, [both shapes with location, scale or both](../../lean/Asymptotics/Families/FKMLContactBothLimit.lean)
  give the final three laws. The two endpoint limits above are independent
  of the bivariate Gaussian shape score $G$ with fixed-endpoint information
  matrix $I$. The root-$n$ shape errors $(A,B)$, contact first, are the
  projection of $I^{-1}G$ in the $I$ metric onto $A\le 0$, with the
  additional restriction $B=-r^2A$ when scale is held or $B=rA$ when
  location is held. Writing $S=(A+B/r^2)/(1+1/r)$, the root-$n$ scale
  error tends to $S$ and the location error to $S-A$ at a left contact
  or $A-S$ at a right contact.

* For $r<1/2$, [the remaining six fits](../../lean/Asymptotics/Families/FKMLContactVectorLimit.lean)
  free the contact shape together with location, scale or both. The
  opposite shape may be held or free. Let $(S,A,B)$ be the root-$n$
  limits of scale, contact shape and opposite shape. These are the
  information projection of $I^{-1}G$ for the [three fixed-contact scores](../../lean/Asymptotics/Families/FKMLContactRegularVector.lean),
  with $G\sim N(0,I)$. The [constraints](../../lean/Asymptotics/Families/FKMLContactGapVector.lean)
  are $A\le 0$, $B\ge 0$ at $r=-1$, and $S=0$, $S=A$ or $B=0$ for
  held scale, location or opposite shape respectively. The root-$n$
  location limit is $S-A$ on the left and $A-S$ on the right.
  The inward contact displacement times $n$ has an independent
  exponential limit of rate $1/2$.

When the contact shape and at least one of location and scale are free,
the [endpoint proof](../../lean/Asymptotics/Families/FKMLContactClearance.lean)
bounds the clearance between the fitted endpoint and the extreme
observation by [$n^{-9/8}$](../../lean/Asymptotics/Families/FKMLContactFreeRate.lean)
with probability tending to one. [Fixing the clearance](../../lean/Asymptotics/Families/FKMLContactSliceMax.lean)
at that value changes the maximized log likelihood by $o_p(1)$ and
preserves the opposite endpoint. This allows the other parameters to be
compared on a common support. The [sharper bound](selection.md#what-lean-verifies)
gives tight clearance after multiplying by $n$ times the contact shape
rate. The count covers joint estimator laws. Likelihood gains and exact
selection probabilities are separate questions.

### Rechecking the one-contact laws

At [445d59ebd](https://github.com/JonasMoss/univariateML/commit/445d59ebd),
the last six regular cases use `regular_vector_limit` and
`regular_vector_right_limit`. The corresponding results for two free
shapes and at least one of location and scale free in the other regimes
use `critical_both_limit`, `critical_both_right_limit`,
`fractional_both_limit` and `fractional_both_right_limit`.

The [coverage check](contact_limits.py) applies 56 declarations to all
90 combinations of regime, orientation and nonempty free subset. It
prints their axiom dependencies. After building the contact modules,
run this from `dev/lean`.

```sh
python3 ../research/fkml/contact_limits.py | lake env lean --stdin
```

All 90 applications gave convergence in distribution. The transitive
FKML audit checked 8,958 theorems across 736 modules and found only
`propext`, `Classical.choice` and `Quot.sound`.

### Limiting constraints

The following rule includes every nonempty subset of free coordinates.
In this section only one true shape is one.
Use the chart in [the previous result](asymptotics.md#extension-to-arbitrary-fkml-holds),
including the contact side among fast sides with $t=1$ and rate $n$.
To avoid ambiguity, put $P=\sigma_0/\sigma$, $B=(\mu-\mu_0)/\sigma$.
For a fast side use $u_j=1/t'_j$ and

$$
 k_L=P h_L=t_L(u_L-B)-P,\qquad k_R=P h_R=t_R(u_R+B)-P.
$$

Distances on each fast side use its own fixed unit $\sigma_0/t_j$.
The first row in the decreasing-rate construction is the contact
row if nonzero. Denote its scaled variable $n k_j$ by $z_C$.
A zero row has $z_C=0$. The other side, when fast, has the usual
critical or fractional process $F$ at the limiting scaled row
$b(z)$ from that construction. If dependent on the contact row,
$b(z)=0$ and the faster displacement is recovered by the exact
linear identity. If slow there is no $F$ term.

Take $E$ exponential of rate $1/2$, independent of the other edge
process and the Gaussian score of the regular coordinates. The
joint limits of the scaled coordinates maximize

$$
 -z_C/2+F(b(z))+Z^Tv-v^TIv/2,\qquad z_C\ge-E.
$$

Here $v$ denotes the root-$n$ coordinates complementary to the selected
rows. Compute $I$ and $Z$ as in the previous result, holding all fast
endpoints fixed. Retain all slow lower bounds at $-1$. For a free
contact shape impose $c=u_j-1\ge0$ as follows.

1. Express $c$ linearly in the new increments. Retain only the terms
   at its slowest nonzero rate, and impose nonnegativity on that
   linear combination of scaled variables. In particular if $c$ has
   a regular component this is a half-space on $v$.
2. If only the contact row occurs in $c$, it equals $c$ itself (vary
   $u_j$ alone to see the coefficient). Thus $z_C\ge0$ and the
   optimum is zero. Otherwise any nonzero contact row optimizes at
   $-E$. For a held contact shape there is no additional inequality.

Here a zero row gives no contribution. The limit of twice the gain
relative to truth is twice the displayed
optimum. This is joint with the limiting scaled sample gaps on contact
and fractional sides. To see feasibility of the limiting restrictions,
observe that only faster terms in $c$ disappear. Boundary points
are approximated by strict points by adding a small increment in the
leading linear form. Free slow shapes can always be retained as separate
coordinates, so their bounds do not obstruct this. If the form involves
the second fast row alone, zero is interior to its support domain and
one can perturb to the allowed side. The limiting criterion has a unique
maximizer by strict concavity of each nontrivial Gaussian and Poisson
block and the strictly negative contact slope. For both location and
scale free, one can simply use physical endpoint coordinates and leave
any free contact shape in the regular block.

## Proof

### Bounds near a contact

Use the unrestricted physical chart $(h,w)$ of the preceding note,
retaining each fast endpoint separately, with $c$ as contact shape
coordinate. Restrictions will be imposed after localization. At a contact
let $x=y+h$ be the distance from the trial endpoint, $p$ the tail
probability, $t'=1/(1+c)$ and $\delta=1-t'$. Uniformly near this edge

$$
 x=(\sigma/\sigma_0)[p^{t'}/t'+pJ(p)],\qquad
 l=-\log\sigma-\log[p^{-\delta}+K(p)],
$$

where $l$ is a single log density, $J(0)=K(0)=1$ and $J,K$ depend
smoothly on the opposite shape and $p$ with bounded derivatives. These
identities follow by integrating the quantile derivative. For small
$c\ge0$, $p\asymp x^{1+c}$. At fixed $x$ the first two parameter
derivatives of $l$ cost at most a polynomial in $1+|\log x|$.
Indeed put $s=\log p$ and take logs in the first formula. The derivative
of $\log x$ with respect to $s$ is bounded above and away from zero.
All partial derivatives through order two in $s$ and the parameters
are bounded by log polynomials after factoring out $p^{t'}$ and
$p^{-\delta}$, respectively. Implicit differentiation proves the claim.

More specifically, with $A=\partial\log x/\partial s$,

$$
 x l_x=\frac{\delta p^{-\delta}-pK'(p)}
                  {A(p^{-\delta}+K(p))}.
$$

Thus $l_x$ is bounded below by a constant and above by $C(1+c/x)$.
The first parameter derivatives at fixed $x$ other than the own $c$ derivative
are bounded, since their implicit derivatives of $s$ are bounded.
They extend at $x=0,c=0$ along that face. The own shape derivative
has absolute value $O(1+|\log x|)$ and is bounded **above** for all
small $x$. Indeed its explicit term at fixed $s$ is
$\delta'(c)s p^{-\delta}/(p^{-\delta}+K)$, at most $-c_0|s|$ for
some $c_0>0$, and the implicit term is $O((\delta+p)(1+|s|))$.
In the joint limit $c,x\to0$ with $c|\log x|\to0$,
$A\to1$, so $l_x=(1/2+o(1))c/x+O(1)$.

### Preliminary localization

The fixed-contact slice $h_C=0$ (all contact displacements zero)
satisfies the previous note's information and rank arguments. Near
these fixed ends the new log-polynomial bounds are integrable to
every fixed power against a bounded density. Differentiation of the
unit integral uses only one-sided derivatives at $c=0$ and no surface
term there. The score identity still gives full rank for fixed contacts:
$V$ vanishes at a fixed contact, hence $V/Q'\to0$. In the equation
obtained by differentiating $V=0$, an exponent equal to one gives
a diverging logarithm forcing its shape velocity to vanish, then
a finite positive coefficient for the scale velocity. This works
also with two contacts.

In the full chart the interior score alone need not detect translation.
For inward movement by $|h|$ the lost mass is bounded below by
$C|h|$. For outward movement the new mass is bounded below by
$C h^{1+c}$ by the tail formula. These are squared Hellinger lower
bounds. Together with the interior Taylor bound on the fixed-contact
slice they give a squared Hellinger lower bound proportional to
the squared full parameter distance. Indeed if the contact displacement
norm is a small enough fraction of the other displacements, the
interior lower bound survives by smoothness. Otherwise the support
bound suffices since $c<1$ locally.

The polynomial net argument of the previous note still works.
For a ball of radius $r$, on a strip of width $C\sqrt r$ around
each center contact endpoint use the common density bound. Off the
strip near that endpoint the derivative bounds above give a density
variation $O(\sqrt r)$ on a bounded interval. Elsewhere use the
previous Hölder envelope. The upper envelope therefore adds mass
$O(r^\gamma)$ for some $\gamma>0$, which is all the net proof
requires. This confines all points matching truth to
$O_p(\sqrt{\log n/n})$. On this smaller ball $c=O(\sqrt{\log n/n})$,
so $h^{1+c}\ge h/2$ for $h\ge1/n$ eventually. Repeating the net
bound with the linear support loss confines every contact displacement
to $O_p(\log n/n)$ (choose mesh also $o(n^{-2})$).

For one contact Lean proves the [common parameter bound](../../lean/Asymptotics/Families/FKMLContactWindow.lean)
and the [outward endpoint bound](../../lean/Asymptotics/Families/FKMLContactEndpointWindow.lean)
for every measurable global fit, for any choice of held coordinates.

### Separating the moving contacts

Write $L(0,\xi)$ for the total log likelihood on the fixed-contact
slice, with $\xi$ all remaining physical chart coordinates (including
noncontact endpoint movements). Return contacts to truth **without**
imposing holds for this comparison. Uniformly on the preliminary
neighborhood at feasible trials,

$$
 L(h_C,\xi)\le L(0,\xi)-
 \tfrac n2\sum_{j\text{ contact}}h_j+
 o_p(1)\left(1+n\sum_{j\text{ contact}}|h_j|\right).                     \tag{1}
$$

For bounded $nh_j$ on contact sides equality holds up to $o_p(1)$ if every fitted
contact clearance is at least $n^{-2}$. Here is a proof.

The true interior derivative in an outward $h_j$ direction has expectation
$-1/2$: differentiating the unit integral adds the surface term
$\sigma_0 f_0(\text{edge})=1/2$. This follows by the ordinary
Leibniz rule on the contact neighborhood at $c=0$, and the integrable
derivative bounds elsewhere. To compare likelihoods integrate one
contact direction at a time. At its own edge write the spatial
derivative as a nonnegative term bounded by $Cc/x$ and a bounded
remainder by the formula for $l_x$. Other parameter terms are bounded
there. Away from its own edge all terms have a uniformly integrable
empirical envelope as in the previous note: a different fast endpoint
is fixed along this path, and its exponent is unchanged, so there is
no singular pole or log coefficient. The bounded and dominated terms
average uniformly to $-1/2+o_p(1)$ by truncation to the true interior.
For inward movement the nonnegative term can only reduce the gain.
For outward movement integrate it from truth using $x\ge y$ and
$\sum_i1/y_i=O_p(n\log n)$ (truncate at $1/(n\log n)$).
This is $o_p(n)$ in the derivative. For the matching lower bound
with inward movement, integrated absolute loss is bounded by
$Cc\sum_i |\log((y_i+h)/y_i)|$ on the edge. When $|nh|\le M$,
the terms with $y_i>2M/n$ sum to $O_p(\log n)$ and the remaining
$O_p(1)$ terms cost $O_p(\log n)$ each under the clearance condition.
This proves (1). At a feasible exact contact $c=0$ take the continuous
limit along the face.

### The fixed-contact experiment and optimization

On the slice $h_C=0$, the proof of the previous theorem gives the
local quadratic and possible noncontact edge process with exactly the
same normalizations. The changes are limited to fixed contact tails:
use the integrable log-polynomial bounds above in the Hessian LLN and
the information argument, and the one-sided cone $c\ge0$. Strict
concavity on the preliminary neighborhood follows by the same omitted
tail argument, omitting only a fractional or critical tail. The scaled
contact gaps converge to independent rate-$1/2$ exponentials, independent
of those processes. This follows by adjoining the contact counts to the
multinomial argument there, since the fixed-contact scores are square
integrable and any other extreme lies on the opposite side.

The maximum gain on this slice in the preliminary neighborhood is
$O_p(1)$ and even trials within $O_p(1)$ of it have tight scaled
coordinates separated from fractional infeasibility in probability.
For clarity, under the previous coupling the limiting criterion tends
to minus infinity at infinity and at the fractional boundary. For a
fixed allowed loss, surround zero by a large box clipped at a small
positive fractional clearance so that the criterion on its outer
faces lies below minus that loss. Intersect with the cone, treating
the cone faces as allowed, not outer faces. The box size and clearance
may be chosen per limiting realization using countable choices.
Local uniform convergence transfers this gap. Concavity along rays
from zero excludes all points beyond these faces. The argument also
gives the upper bound on the maximum by uniform convergence inside.
Since $h_j\ge-m_j$ and $nm_j$ is tight, (1) first forces
$n h_C=O_p(1)$ for all competitive fits and then gives the stated
tightness and clearance for their slice coordinates.

It remains to optimize on the limiting constraints. For one contact
the inverse chart gives $n h_C=n k_C/P$ with $P\to1$. All other
scaled coordinates transform by the same limiting linear maps as
in [the held-coordinate proof](asymptotics.md#extension-to-arbitrary-fkml-holds),
because resetting a contact changes a physical chart coordinate by
only $O_p(1/n)$. The linear score covariance on the reduced regular
block is the pullback of the slice information. For upper bounds,
take limits of feasible scaled sequences in the tight sets above.
Their limits satisfy the stated inequalities, and (1) gives the
limiting criterion as an upper bound. For lower bounds, approximate
any maximizing point by points with strict support clearance and
strict shape inequalities for free boundary shapes, as described in
the recipe. The exact rescaled parameters then satisfy the restrictions
eventually under the coupling, with clearances at least $n^{-2}$.
A fixed contact row that vanishes identically already has positive
limiting scaled clearance. Thus (1) gives the matching lower bound.
Compact separation from the unique maximizing point gives joint
convergence. Equivalently, from any subsequence one may take a
further joint weak limit with the tight fitted coordinates and use
the coupling there.

For two contacts and free location and scale the physical chart
already separates $h$ from $c$. Each endpoint minimizes its
displacement independently at $-E_j$ on the scaled limit. Again
approximate the optimum from positive clearance. The uniform on the
sample span gains $-n\log(1-(m_L+m_R)/2)$ over truth, giving
the stated subtraction. When location is held and both shapes are
free the equality $1+h_j=s(1+c_j)$ forces a common root-$n$ shape
limit. Conversely any strictly positive common scaled shape $v$ and
any two displacements $z_j>-E_j$ are realized asymptotically by
$s=1-v/\sqrt n$, $c_j=(1+z_j/n)/s-1$. Approximate zero by positive
$v$. If only $c_j$ is free then $h_j\ge h_k$ exactly, and every
such pair near zero is feasible subject to coverage. The componentwise
smallest limiting displacements are precisely those in the statement.
The same upper and lower argument proves the claims for held location.

### Exact selection and clearance at uniform truth

We detail the finer uniform-truth assertions. With high probability
the minimum, the gap from first to second on each side, and all
true distances to the endpoints exceed $n^{-2}$. Also
$\sum_{i:y_i>m}1/(y_i-m)=O_p(n\log n)$ on each side. Conditional
on the minimum, the remaining unordered observations are uniform on
$(m,2)$ in that side's units, so truncation at $n^{-2}$ and Markov
give both spacing assertions.

At a maximizing choice the scaled shape derivative for a free
coordinate, if $\hat c_j>0$, satisfies the upper bound
$$
 n^{-1/2}\partial_{c_j}L(\hat h,\hat c)
 \le Z_{n,j}-(I\sqrt n\hat c)_j+o_p(1),\qquad
 Z_n=n^{-1/2}\sum_iS(U_i).
$$
Indeed at $h=0$ this is equality by the slice Hessian LLN.
For the observations other than the two extremes, a mixed shape
and spatial derivative near either edge is bounded by
$C(1+|\log x|)^K/x$, by differentiating the log-coordinate formulas.
Along the endpoint segments $x\ge y_i-m$ and $|h|=O_p(1/n)$,
so their total change costs only a log polynomial in probability.
The own minimum derivative is bounded above even at arbitrarily
small clearance, and the opposite one is bounded (including when
the opposite face is touched). Their original slice derivatives
cost at most a log polynomial. This proves the upper bound.

This derivative bound also applies in the ambient physical chart when
location is held, because the proof only used the stochastic rates,
spacing bounds and positive likelihood. With both shapes free, suppose
both fitted deficits are strictly positive. Holding both endpoints
fixed and replacing $1+c_j$ by $(1+c_j)e^q$ and $s$ by $se^{-q}$
preserves location for both signs of small $q$. The derivative along
this path at zero must vanish. Dividing by $\sqrt n$, its upper
bound converges under the coupling to $Z_L+Z_R-JT$, strictly negative
on $Z_L+Z_R<0$. Thus at least one shape then equals one eventually.
Both cannot do so since $n(\hat c_L-\hat c_R)$ has a nonzero
limit almost surely, and its sign selects the side with smaller
deficit. The two signs have equal probability independently of the
Gaussian score. On $Z_L+Z_R>0$ both deficits have strictly positive
root-$n$ limits. This proves the stated held-location probabilities.

Return to free location and scale.
The projected Gaussian optimum has strictly negative residual on
every inactive shape almost surely, by nonsingularity and the finite
number of possible active sets. A positive fitted shape deficit there
would require zero derivative, contradicting the upper bound under
the joint coupling. Positive limiting deficits force positivity
eventually. This proves the indicator law. When $c_j=0$, the
outward derivative divided by $n$ tends to $-1/2$ uniformly in the
localized region on that face: the nonnegative pole term vanishes
and all remaining terms obey the bounded averages in (1). Hence the
endpoint must be tight. Conversely $c_j>0$ forbids exact contact.

On a positive limiting deficit branch put $x_*=m_j+\hat h_j>0$.
At the fitted endpoint the outward derivative vanishes. Nonminimum
pole terms divided by $n$ are $O_p(\hat c_j\log n)=o_p(1)$ by
the spacing bound. The minimum must therefore supply $n(1/2+o_p(1))$
through its spatial pole. The formula for $xl_x$ bounds its
nonnegative term above and below by fixed positive multiples of
$c_j/x$ for small $x,c_j$. Hence $x_*$ is comparable to
$\hat c_j/n$ with high probability on this branch, giving
$\hat c_j|\log x_*|=o_p(1)$. The refined coefficient $1/2$ then
yields $n^{3/2}x_*=\sqrt n\hat c_j+o_p(1)$, as claimed.

## Limits of the argument

The [prefix theorem](selection.md#uniqueness-for-every-mask) gives eventual
uniqueness except for the uniform location interval at held scale. The
finer clearance proof above uses uniform truth with both location and
scale free. At a [single moving contact](selection.md#exact-selection-with-a-moving-endpoint)
the [leading clearance constant](selection.md#leading-clearance-on-a-slack-branch)
follows from the spatial score. Exact shape selection requires a separate
directional derivative comparison. Shapes outside the fitted
square and holds in median–IQR coordinates are separate problems.
The [uniform-truth results](#free-location-and-scale-in-lean) are formalized
in Lean. The [one-contact estimator laws](#one-contact-side) are also formalized
for both orientations at the stated normalization.
