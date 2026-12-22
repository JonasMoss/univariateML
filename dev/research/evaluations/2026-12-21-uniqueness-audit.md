# Uniqueness audit against the stopping rule

Every one of the 523 base regimes is compared with the
[stopping rule of 2026-12-21](../../roadmap/decisions.md#2026-12-21): behaviour on an open set of samples needs an
exact criterion, behaviour on a null set only a proof that it is null. Counts need a proof of uniqueness, or an explicit
tie together with a finite procedure that finds every maximizer. Data are real numbers here. Nothing below concerns binary64.

**Result.** Under that rule the mathematics is finished for 518 of the 523 regimes. The other five are
[count families with everything free](#open-count-regimes), where nobody has found a tie or ruled one out. A first
version of the rule accepted a finite procedure alone and closed all 523. The atlas claims settle 485, and ten count
regimes are closed by [a tie](#ties-between-count-fits). Six more follow from earlier written proofs, and seventeen from
the proofs below, which were not in Lean at the time. What Lean covers is sorted [below](#what-lean-already-covers), and
the [list of later proofs](#proved-since-the-audit) is kept there. A separate automated review rederived those seventeen
and found no false step. It asked for the chart with skew held and for some of the caveats at the end, which are now
included. The reading of the rule used here is stated [at the end](#what-this-audit-takes-as-enough).

| How the rule is met | Regimes |
|---|---:|
| Exact claim in the atlas | 395 |
| Unique for almost every sample above a stated number of levels, with any flat pieces named | 90 |
| Counts: explicit tie between different fits, and a finite procedure | 10 |
| Earlier written proof, not reflected in the atlas claim | 6 |
| Proved in this note | 17 |
| Open. Counts: finite procedure, but no proof of uniqueness and no known tie | 5 |
| **Total** | **523** |

[Verdict for each regime](2026-12-21-uniqueness-audit/regimes.csv), written by
[audit.py](2026-12-21-uniqueness-audit/audit.py) from the [atlas](../existence-atlas/overview.md). The verdicts rest on
the atlas claims as graded there. The proofs behind them were not rechecked, apart from the ones cited or given below.
Attainment and failure modes are exact and graded Lean in all 523 regimes.

## What the atlas wording left out

Twenty-three regimes needed more than their atlas claim. For most, the claim lists the winning candidates and does not
say whether ties between them are exceptional. "Compare the heights of all candidates" does not settle that, since a tie
could in principle persist on an open set.

Six were already settled by earlier written proofs:
[fatigue with alpha held](2026-11-27-uniq-shape-math-report.md#fatigue-held-alpha) (five levels) and
[with alpha and mu held](2026-11-27-uniq-shape-math-report.md#fatigue-held-alphamu) (three levels; two levels are
covered by the [fixed-threshold theorem](2026-12-16-fatigue-shape.md#fixed-threshold)),
[GED with shape held](2026-11-27-uniq-generic-math-report.md#kinks-and-support-contacts), sd free or held, and
[SGED with shape and skew held](2026-11-27-uniq-skew2-math-report.md#sged-held-nuxi), sd free or held. The last four
have a unique fit above shape one, the weighted median set at one, and a null tie set at three or more levels below one.

The other seventeen are proved below.

## Method

Fix the count of each distinct level and use Lebesgue measure on the levels $x_1<\dots<x_m$. By the
[comparison theorem](2026-11-27-uniq-generic-math-report.md#the-theorem), outside a null set all global winners at a
sample have the same sample gradient. A candidate whose join or endpoint sits on an observation is differentiated along
a chart that keeps it there. So it suffices to show that two distinct winners have different gradients off a null set.
Holding a parameter only removes candidates. So a separation proof with everything free covers the held cases when no
candidate chart moves with a contact and the proof uses only gradients and equal heights, not stationarity in a
parameter that is later held.

A *noncontact* level is one that is not at the join or endpoint of either candidate. Its gradient is its count times the
derivative of the log density in $x$, the *score* below. Statements are conditional on attainment.

## Two-piece normal

**Covers** `snorm` all free and held `mean`, `mean+sd`, `sd`. **Ties are null at three or more levels.**

With join $c$ and side scales $a,b>0$ the score is $-(x-c)/a^2$ for $x\le c$ and $-(x-c)/b^2$ for $x\ge c$. It is
continuous, so there are no contacts to treat separately. Take distinct $(c,a,b)$ and $(c',a',b')$.

* If $c<c'$, the scores have opposite signs on $[c,c']$, not both zero. Below $c$ both are affine and vanish at
  different points, so they agree at most once. The same holds above $c'$. That is at most two levels.
* If $c=c'$ and both side scales differ, they agree only at $c$. If only one differs, equal gradients leave no level
  strictly on that side. The two log likelihoods then differ only through $-n\log(a+b)$, so their heights differ.

This also rules out the stationary intervals named in the atlas claims, off a null set, since an interval contains two
distinct winners.

## Half Student

**Covers** `ht` all free. **Ties are null at three or more levels.**

The density decreases in $x$, so $\mu=x_1$ at every winner. In $r=x-x_1>0$ the score is $-Ar/(B+r^2)$ with $A=\nu+1$ and
$B=\nu\sigma^2$. If $(A,B)$ and $(A',B')$ agree at two distinct $r$, then $A(B'+r^2)=A'(B+r^2)$ holds for two values of
$r^2$. Hence $A=A'$ and $B=B'$. Fix $x_1$ and apply the comparison to the other levels, then use Fubini.

## Power generalized Weibull

**Covers** `pgw` all free. **Ties are null at seven or more levels.**

The log density is analytic in $x>0$ and in the three parameters. If two scores agree on $(0,\infty)$ the densities are
proportional, hence equal, and so are the cumulative hazards $(1+(x/a)^b)^c-1$. The hazard behaves like $c(x/a)^b$ at
zero and like $(x/a)^{bc}$ at infinity, which gives $b$, then $c$, then $a$. So distinct parameters have distinct
scores. A pair has six coordinates, and the
[analytic incidence bound](2026-11-27-uniq-locscale-math-report.md#analytic-incidence-bound) makes agreement at seven
levels null. The number seven is only what this argument needs.

## Double Pareto

**Covers** `dblpareto` all free and held `left_rate`, `right_rate`. **Ties are null at every number of levels.**

Let $y=\log x$. The log likelihood is
$$n\log\frac{pq}{p+q}-pL(c)-qR(c)-\sum_i y_i,\qquad L(c)=\sum_i(c-y_i)_+,\quad R(c)=\sum_i(y_i-c)_+,$$
where $p$ and $q$ are the left and right rates. Every winner has its kink at an observation (atlas claim). The term
$\sum y_i$ is common to all candidates.

*All free.* A finite optimum needs $L,R>0$, so the kink is an interior level. Take winners at levels $i<j$. The lowest
level is strictly left of both kinks and the highest strictly right, so equal gradients give $p=p'$ and $q=q'$. At
fixed kink the rates satisfy $nq/(p(p+q))=L(c)$. But $L(y_i)<L(y_j)$, a contradiction.

*Left rate held.* A finite right rate needs $R>0$, so neither kink is the highest level. That level gives $q=q'$. The
optimal $q$ satisfies $np/(q(p+q))=R(c)$, and $R(y_i)>R(y_j)$, a contradiction. Right rate held is the reflection.

## Triangular

**Covers** `triang` held `a`, `b` and `a+b`. **Ties are null at every number of levels.**

Winners have their mode at an observation, with a unique free endpoint. A level strictly between two modes has scores of
opposite sign, so tied modes $i<j$ are adjacent levels, up to a null set. Let $L,I,J,R$ be the counts below $x_i$, at
$x_i$, at $x_j$ and above $x_j$. Put $P=L+I$. Discard the null set where a level equals a held endpoint.

*Common upper endpoint $b$.* This is the case when both endpoints are held. It also holds with only $a$ held and $R>0$,
since the score above both modes is $-1/(b-x)$. At a mode $c$ the derivative with respect to its own level is
$-L_c/(c-a)+R_c/(b-c)$, with $L_c$ and $R_c$ the counts strictly below and above. Equal gradients at $x_i$ and $x_j$ give
$$\frac{J+R}{b-x_i}=\frac{P}{x_i-a},\qquad \frac{J+R}{b-x_j}=\frac{P}{x_j-a}.$$
The left side increases with the level and the right side decreases, so both cannot hold.

*Lower endpoint held, $R=0$.* With the mode at the top level the optimal upper endpoint is $x_j$ itself. The height
depends on $x_j$ through $-(2P+J)\log(x_j-a)$. With $b$ the endpoint of the other winner, equal gradients give
$$\frac{J}{b-x_i}=\frac{P}{x_i-a},\qquad \frac{J}{b-x_j}=\frac{2P+J}{x_j-a}.$$
Eliminating $b$ gives $x_j-a=(1+J/(2P))(x_i-a)$, which is a null set because $a$ is fixed. Held $b$ is the reflection.

## Skewed GED with the mean held

**Covers** `sged` held `mean`, `mean+sd`, `mean+nu`, `mean+nu+sd`, `mean+nu+xi`. Shape is $\nu$.

Away from shape one the [score counts of the earlier report](2026-11-27-uniq-skew2-math-report.md#sged-and-ged-separation)
apply. They separate winners at three levels for held shape above one and at five for held shape below one. That report
gives the contact charts for free skew. With skew also held, write the join as $\mu-kzS$ with $k,z$ fixed and $S$
the total width. If $z\ne0$, a contact at $x_j$ is followed by $S=(\mu-x_j)/(kz)>0$. If $z=0$ the join stays at $\mu$, and a
contact there is a null event. With shape free, where $\nu\ge1$, a pair including a shape above one separates at four
levels. That report left open two winners which both have shape one. This is the missing case.

### Two Laplace winners

**Ties are null at three or more levels**, with sd free or held.

At shape one use the side widths $a,b>0$ and join $c$. The mean is $c+b-a$ and the variance $a^2+b^2$. Take the held mean
to be zero, so $c=a-b$. With $k_i$ the count of level $i$ and $n=\sum k_i$, the log likelihood is
$$-n\log(a+b)-\sum_{x_i<c}k_i\frac{c-x_i}{a}-\sum_{x_i>c}k_i\frac{x_i-c}{b}.$$
A noncontact level has gradient $k_i/a$ on the left and $-k_i/b$ on the right. Suppose $(a,b)\ne(a',b')$ both win with
equal gradients, and $c\le c'$.

*Sd held.* On $a^2+b^2=\sigma^2$ the join $a-b$ increases strictly with $a$. So $c<c'$, $a<a'$ and $b>b'$. A noncontact
level then has different gradients on either side and opposite signs in between. Three levels include a noncontact one, so
this is impossible.

*Sd free, equal joins.* Then $a-b=a'-b'$. Any noncontact level gives $a=a'$ or $b=b'$, hence both.

*Sd free, $c<c'$.* No level lies strictly between. Levels both strictly below $c$ and strictly above $c'$ would give
$a=a'$ and $b=b'$, so only one side is occupied. With three levels one side is occupied. By reflection let it be the
upper one, so $b=b'$.

1. *The first winner has its join at $x_1$.* All levels are at least $c$. If none equals $c$, the derivative of the
   height in $a$ at fixed $b$ is $n/b-n/(a+b)>0$, so it is not a maximum. Hence $c=x_1$ and $a=b+x_1$. Along this chart
   the height is $-n\log(2b+x_1)-T/b$, where $T=\sum_i k_i(x_i-x_1)$. Its maximum in $b$ gives
   $$T=\frac{2nb^2}{2b+x_1},\tag{1}$$
   and its derivative in $x_1$ is $(n-k_1)/b-n/(2b+x_1)$.
2. *The second join is at $x_2$.* Then $a'=b+x_2$, and equal gradients at $x_1$ give
   $(n-k_1)/b-n/(2b+x_1)=k_1/(b+x_2)$. This and (1) determine $x_2$ and $T$ from $(x_1,b)$. So $(x_1,x_2,T)$ lies in a
   smooth image of a two-dimensional set. With three or more levels $T$ involves $x_3$, the map from levels to
   $(x_1,x_2,T)$ is a submersion, and the set of samples is null.
3. *The second join is strictly between $x_1$ and $x_2$.* Put $w=k_1/n$, $t=x_1/b$ and $u=b/a'$. Equal gradients at $x_1$
   and the stationarity of the second fit in $a'$ give
   $$wu=1-w-\frac1{2+t},\qquad 1-w-\frac{u}{1+u}-w(1+t)u^2=0.$$
   Substituting the first in the second gives a rational equation in $t$. It is not an identity, since its left side
   tends to $-\infty$ as $t\to\infty$. So $t$ takes finitely many values, and by (1) so does
   $T/b=2n/(2+t)$. The pair $(x_1,T)$ then lies on finitely many lines, which is null.

### Consequences

| Held | Almost every attained fit is unique at |
|---|---|
| `mean`, `mean+sd` | four or more levels |
| `mean+nu`, `mean+nu+sd` | three or more levels for $\nu\ge1$, five or more for $\nu<1$ |
| `mean+nu+xi` | every sample for $\nu\ge1$, five or more levels for $\nu<1$ |

For the first row, two shape-one winners of the free-shape problem also win the problem with shape one held, so their
ties are null. In the last row, held skew leaves one free coordinate and the earlier score count applies unchanged.
The known reflected ties lie in the null sets.

## Ties between count fits

Constants and zero-one samples have maximizing sets that are listed exactly, so they are not used as examples. Label
swaps with the same law count as one fit. In the last column, **exact** means equality of rational likelihoods with every
other fit excluded, and **crossing** means that the tie occurs at some real held value found by continuity.

| Regime | Sample | Different global fits | Evidence |
|---|---|---|---|
| `hyper` all free, $(N,m,k)$ | $(2,2,4)$ | $(13,5,7)$ and $(15,5,8)$, with swaps. No others | exact, [ties.py](2026-12-21-uniqueness-audit/ties.py) |
| `hyper` held $m=5$, or $k=5$ by the swap | $(2,2,4)$ | the same two | follows |
| `hyper` held $N=7$ | $(0,3)$ | $(7,3,3)$ and $(7,3,4)$, with the swap | exact, ties.py |
| `nhyper` all free, $(N,m,r)$ | $(2,4,5)$ | $(5,2,2)$ and $(6,3,2)$. No others | exact, ties.py |
| `nhyper` held $r=2$ | $(2,4,5)$ | the same two | follows |
| `nhyper` held $m=5$ | $(2,5)$ | $(9,5,2)$ and $(10,5,2)$ | exact, ties.py |
| `nhyper` held $N=5$ | $(1,4)$ | $(5,1,1)$ and $(5,2,1)$ | exact, ties.py |
| `cmb` held `nu` | $(7,8,13)$ | size 13 and a larger size | crossing, [report](2026-11-27-uniq-discrete-math-report.md) |
| `cmb` held `prob` | $(0,1,2)$ | two sizes | crossing, below |
| `bbinom` held `alpha` | $(0,0,0,2)$ | sizes $N$ and $N+1$, for every large $N$ | crossing, [tails](2026-12-13-bbinom-tails.md) |
| `bbinom` held `beta` | $(7,8,13)$ | sizes 13 and 14 | crossing, [report](2026-12-14-bbinom-beta.md) |
| `bnbinom` held `alpha`, `beta` or `size` | large histograms in the atlas | two laws | crossing, [report](2026-11-27-uniq-discrete-math-report.md) |

The partly held `nhyper` fits, `cmb` held `prob` and `bbinom` held `beta` were already closed by exact claims. They are
listed to have the ties in one place.

**Cutoff for the urns.** At fixed $m$ the hypergeometric probability is at most the binomial probability at $k/N$ times
$N^m/(N)_m$, which decreases to one in $N$. The same holds for `nhyper` against the negative binomial with factor
$N^x/(N)_x$. A finite fit that strictly beats the optimized limit model therefore gives a last population to check. For
`hyper` with everything free also take $m\le k$ by the swap and put $\lambda=mk/N$. If $m\ge Q$ then
$$
\Pr(x)\le\frac{N^x}{(N)_x}\,\frac{\lambda^x}{x!}\,e^{-(k-x)(m-x)/(N-x)},\qquad
\frac{(k-x)(m-x)}{N-x}\ge\lambda-\frac{2x\lambda}{Q-M},
$$
with $M$ the sample maximum, since $m/N$ and $k/N$ are at most $\lambda/Q$ and $N\ge Q$. At $Q=100$ the maximum of the
product over $\lambda$ has log $-4.1796$ on $(2,2,4)$, below the attained $-4.0526$. The remaining $m<100$ are finite.
Floating point discards fits only at a margin of $10^{-8}$ or more in log likelihood. The survivors are compared exactly.

**`cmb` with `prob` held.** Take $(0,1,2)$ and put $\rho=p/(1-p)$. Every size from 2 to the cap attains,
since the sample has three distinct counts and large $|\nu|$ keeps at most two, and each profiled height is continuous in
$p$. At $p=1/2$ size 2 fits probabilities $1/3$ each, so it reaches the saturated bound and wins alone, as larger sizes
put mass on 3. As $p\downarrow0$ the height at size 2 is at most $4\rho^2/27$. At size 3 the choice $3^\nu\rho=2$ gives
height asymptotic to $4\rho/27$, which is larger. So the winning size changes. If the winner were always a single size,
the finitely many closed sets of $p$ where each size wins would be disjoint and cover an interval, so only one could be
nonempty. Hence some $p$ has two winning sizes.

## Open count regimes

| All free | Known | Open |
|---|---|---|
| `binom` | At most four winning sizes, in at most two runs. Unimodal up to 20 observations. [Unique](2026-12-21-size-ties/README.md) when the mean is an integer, and no two sizes up to 120 tie on any sample | Whether two sizes can tie on nonconstant data, [issue 77](https://github.com/JonasMoss/univariateML/issues/77) |
| `bbinom` | One shape pair per size, and [finitely many winning sizes](../../lean/UnivariateML/Family/AE17BBinomFree.lean), in Lean without Schanuel | Whether two sizes can tie outside constant and zero-one data. A [search over rational shapes](2026-12-21-beta-mixture-ties/README.md) found none |
| `bnbinom` | Finitely many stationary triples | Whether two laws, beyond the label swap, can tie on an integer sample. They can for real weights |
| `cmb` | One fit per size, and unique when a saturation test passes. [No tie](2026-12-21-size-ties/README.md) in a grid of 12,584 rational laws | Whether two sizes can tie outside constant and zero-one data |
| `skellam` | Finitely many candidates. [Unique](2026-12-21-skellam-ties/README.md) without zeros when $\bar x^2\le\min x_i^2-1/4$, and at mean zero when all counts are at most 15 in size | Whether an integer sample can tie. Real weights can. No known independence theorem for Bessel values at transcendental points decides it |

There is no real parameter to tune here: the samples are integers and nothing is held. So the crossing argument does
not apply, and a tie would be an arithmetic coincidence.

## What this audit takes as enough

* **Level cutoffs.** Ties below the stated number of levels are left open.
* **Flat pieces at shape one.** For `ged` all free and held `sd`, and `sged` held `xi` and `sd+xi`, intervals of
  maximizers occur on open sets. Off a null set, at four or more levels, there is more than one maximizer exactly when
  shape one attains the maximum and its weighted median gap has positive length. The second condition is a count
  balance, $K_j/(n-K_j)=a/b$ for some $j$, with $K_j$
  the number of observations up to level $j$. The first compares the best height at shape one with the best at other
  shapes. It is an exact criterion, but not a closed formula in the data.
* **Counts.** For `bnbinom`, for `skellam` all free, and for `cmb` all free and held `nu`, the procedure is a finite list of candidates whose
  exact real heights are compared. It is finite as mathematics, and is not claimed to be decidable by a computer in every
  case. The written decision procedure for free-size `bbinom` uses real Schanuel, now proved.
  The later Lean proof that its list is finite does not.
* **Terse claims.** The claims for `cmb` held `prob`, `nu+prob` and `size`, `nhyper` held `r`, and `hyper` held `N+k` and
  `N+m` do not repeat that their searches are finite or give the full criterion. Their criterion and failure claims or
  the cited Lean theorems do.
* **Written proofs.** The rule does not ask for Lean. How much of it is in Lean anyway is sorted
  [below](#what-lean-already-covers).
* **Scope.** Truncation and the zero modifiers are outside the 523 regimes.

## What Lean already covers

An atlas claim is graded on everything it says, so a written grade can mean that only extra detail is missing from Lean.
Here only the part needed by the stopping rule counts.

| Is that part in Lean? | Regimes |
|---|---:|
| Yes, the whole atlas claim is graded Lean | 419 |
| Yes, although the atlas claim says more than Lean proves | 61 |
| For some samples or held values | 23 |
| No | 20 |
| **Total** | **523** |

The 61 were sorted by reading the Lean statements: domain, holds, level cutoff and conclusion.
They were not recompiled and their axioms were not audited for this note.
[lean.csv](2026-12-21-uniqueness-audit/lean.csv) names a theorem for each of the 104 regimes in the last three groups where
there is one, and says what is missing.

The 43 that remain fall into five jobs.

| Job | Regimes | What is missing |
|---|---:|---|
| Smooth scores | 8 | `snorm` (4), `ht` and `pgw` all free, `nig` held `mu` and `beta+mu`. Show that distinct parameters give distinct scores, then apply the existing comparison theorems. |
| Knots and endpoints | 10 | `dblpareto` (3), `triang` (3), and held shape below one with skew fixed: `ged` (2), `sged` (2). The candidate lists are in Lean. The null statement for ties between them is not. |
| Skewed GED | 13 | Free shape (8): ties that involve a shape-one winner. Held shape (5): shape one and below, or only below one when skew is also held. |
| Tukey lambda | 5 | All free and held `lambda`, `lambda+sigma`, `mu`, `sigma`. Contacts with the support need their own charts. |
| Counts | 7 | `dgamma` all free and `bbinom` held `size`: uniqueness. `bbinom` (2) and `bnbinom` (3): the finite list of candidates for all samples. |

The comparison theorems are [AE3WeightedChart](../../lean/UnivariateML/Generic/AE3WeightedChart.lean), for scores that
are only continuous, and [AE5Weighted](../../lean/UnivariateML/Generic/AE5Weighted.lean).
[MC2Triangular](../../lean/UnivariateML/Family/MC2Triangular.lean) already proves that knot ties are null for the all-free
triangular fit, which is the closest model for the second job.

### Proved since the audit

The table and jobs above describe the audit as it was first made, with the weaker rule for counts.
[lean.csv](2026-12-21-uniqueness-audit/lean.csv) and the Lean column of
[regimes.csv](2026-12-21-uniqueness-audit/regimes.csv) are kept current. Five regimes are open as mathematics. Of the
other 518, 517 have the part that the rule needs in Lean and 1 are left. For counts with a known tie that part is
the finite procedure, not the tie. The new theorems below were compiled, and
each uses only the axioms `propext`, `Classical.choice` and `Quot.sound`. The number is the distinct levels at which
almost every attained fit is unique. For `nig`, observations equal to the held location do not count towards it.

| Regimes | Levels | Module |
|---|---:|---|
| `snorm` all free and held `mean`, `mean+sd`, `sd` | 3 | [AE17TwoPieceNormal](../../lean/UnivariateML/Family/AE17TwoPieceNormal.lean) |
| `ht` all free | 3 | [AE17HalfT](../../lean/UnivariateML/Family/AE17HalfT.lean) |
| `pgw` all free | 7 | [AE17PGW](../../lean/UnivariateML/Family/AE17PGW.lean) |
| `nig` held `mu` | 7 | [AE17NIG](../../lean/UnivariateML/Family/AE17NIG.lean) |
| `nig` held `beta+mu` | 5 | [AE17NIG](../../lean/UnivariateML/Family/AE17NIG.lean) |
| `dblpareto` all free and held `left_rate`, `right_rate` | any | [AE17DoublePareto](../../lean/UnivariateML/Family/AE17DoublePareto.lean) |
| `triang` held `a`, `b`, `a+b` | any | [AE17Triangular](../../lean/UnivariateML/Family/AE17Triangular.lean) |
| `ged` held `nu`, `nu+sd` and `sged` held `nu+xi`, `nu+sd+xi`, for shape below one | 3 | [AE17GEDKnots](../../lean/UnivariateML/Family/AE17GEDKnots.lean) |
| `sged` held `mean+xi`, `mean+sd+xi` | 4 | [AE17SGEDMixed](../../lean/UnivariateML/Family/AE17SGEDMixed.lean) |
| `sged` held `xi`, `sd+xi`: one fit, or at shape one exactly the weighted medians with one pair of widths | 4 | [AE17SGEDMixed](../../lean/UnivariateML/Family/AE17SGEDMixed.lean) |
| `sged` held `mean+nu+xi`, for shape below one | 5 | [AE17SGEDSubunit](../../lean/UnivariateML/Family/AE17SGEDSubunit.lean) |
| `sged` all free and held `sd`, `mean`, `mean+sd` | 4 | [AE17SGED](../../lean/UnivariateML/Family/AE17SGED.lean) |
| `sged` held `nu`, `nu+sd`, `mean+nu`, `mean+nu+sd` | 5 | [AE17SGED](../../lean/UnivariateML/Family/AE17SGED.lean) |
| `tlambda` all free | 7 | [AE17TukeyShape](../../lean/UnivariateML/Family/AE17TukeyShape.lean) |
| `tlambda` held `mu` | 5 | [AE17TukeyShape](../../lean/UnivariateML/Family/AE17TukeyShape.lean) |
| `tlambda` held `sigma`: exactly the feasible uniforms, or one fit when none is feasible | 5 | [AE17TukeyShape](../../lean/UnivariateML/Family/AE17TukeyShape.lean) |
| `tlambda` held `lambda` | 5 | [AE17TukeyHeldShape](../../lean/UnivariateML/Family/AE17TukeyHeldShape.lean) |
| `tlambda` held `lambda+sigma`, for shapes other than 1 and 2, where the location interval is already exact | 3 | [AE17TukeyHeldShape](../../lean/UnivariateML/Family/AE17TukeyHeldShape.lean) |
| `dgamma` all free: a finite candidate list with every maximizer. Uniqueness follows from one [inequality](../../lean/UnivariateML/Family/AE17DGammaUnique.lean), which still rests on the computer-assisted written proof | none | [AE17DGamma](../../lean/UnivariateML/Family/AE17DGamma.lean) |
| `bbinom` all free: finitely many winning sizes for every sample. Whether two can tie is open | none | [AE17BBinomFree](../../lean/UnivariateML/Family/AE17BBinomFree.lean) |
| `bnbinom` held `alpha`, `beta`, `size`: the stationary list is finite and contains every maximizer. Ties exist | none | [AE17BNBinom](../../lean/UnivariateML/Family/AE17BNBinom.lean), [AE17BNBinomAlpha](../../lean/UnivariateML/Family/AE17BNBinomAlpha.lean) |
| `bbinom` held `alpha`: finitely many winning sizes with one `beta` each. Ties exist | none | [AE17BBinomAlpha](../../lean/UnivariateML/Family/AE17BBinomAlpha.lean) |
| `bbinom` held `size`, at two or more: exactly one shape pair when attained | none | [AE17BBinomSizeUnique](../../lean/UnivariateML/Family/AE17BBinomSizeUnique.lean) |

Work on the rest is tracked in [issue 111](https://github.com/JonasMoss/univariateML/issues/111).

## Checks

[ties.py](2026-12-21-uniqueness-audit/ties.py) proves the urn ties, in about 15 seconds.
[pivot_check.py](2026-12-21-uniqueness-audit/pivot_check.py) tests the hypothesis of the conditional discretized gamma
theorem as it is written in Lean. It is a numerical check at 520 digits, not a proof.


[check.py](2026-12-21-uniqueness-audit/check.py) checks the gradient formulas by finite differences, the two
eliminations symbolically, and the triangular heights against direct optimization. It also confirms on the known
eight-observation SGED tie that the two winners have different gradients. These test the algebra and are not proofs.

```sh
python3 dev/research/evaluations/2026-12-21-uniqueness-audit/check.py
python3 dev/research/evaluations/2026-12-21-uniqueness-audit/audit.py --check
python3 dev/research/evaluations/2026-12-21-uniqueness-audit/ties.py
```
