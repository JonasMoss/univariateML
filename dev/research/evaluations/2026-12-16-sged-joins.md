# Finite winners and frequency switches in fixed-shape SGED fits

For [#80](https://github.com/JonasMoss/univariateML/issues/80), using the [SGED model](../../../univariateML-cpp/include/cppunivariate/distributions/sged/README.md#density-limits). Hold $p=\nu>0$ and fit skew. Consider three choices for the two public moments.

* With **both moments free**, every nonconstant sample has finitely many stationary joins and every two-level sample has only half-limit winners, at every shape. At most one finite fit wins per join.
* With **mean held**, every sample off the unbounded stratum has finitely many stationary fits, even at irrational shapes and even allowing stationary contacts. A one-level sample never has a finite winner.
* With **both moments held**, the finite stationary count includes the constrained endpoint penalties, and any total width supports at most two skew signs.

For all three we give an ordered rule for the exact number of winners. Vary the frequency of **any** group of observations relative to the rest. There are finitely many switches and the order of the winning branches within each cell is prescribed by the two groups' losses. At rational shape the subdivision uses only polynomial conditions with fixed real constants before the monotone height equations. At shape $1/j$ for positive integers $j$ and algebraic inputs there is an unconditional arithmetic count. These are written results. General exact real comparisons have no assumed numerical implementation.

## Coordinates and excluded limits

Use the [total-width notation](2026-12-16-sged.md#common-notation). Write $s=1/S$, $q=(\xi^2-1)/(\xi^2+1)$, $c$ for the mode, $m=\Gamma(2/p)/\Gamma(1/p)$, $v=\Gamma(3/p)/\Gamma(1/p)$ and
$$
 D(q)=\tfrac12\sqrt{v+(3v-4m^2)q^2},\qquad
 \mu=c+m q/s,\qquad \sigma=D(q)/s.
$$
The mean log likelihood up to a constant at fixed shape is
$$
 L=\log s-\sum_i w_i f_i^p,\qquad
 f_i=\frac{2s|x_i-c|}{1+e_iq},\quad e_i=\operatorname{sign}(x_i-c).
$$
Here $w_i>0$ sum to one and $x_i$ are distinct levels. In the finite model $s>0$ and $-1<q<1$. Use zero at exact contact.

Include $q=1$ as an excluded limit when all $x_i\ge c$, using $f_i=s(x_i-c)$ except that an observation at $c$ costs $f_i=2mv/(4v-4m^2)$ when **both** moments are held. Reflect for $q=-1$. These are the [joint half envelopes](2026-11-27-sged-atlas-math-report.md#finite-shape-half-ends). Incompatible limits have height $-\infty$. The unbounded cases are constants when both moments are free, or all observations equal to the held mean with free sd. Otherwise the same [localization bounds](2026-11-27-sged-atlas-math-report.md#localization-and-comparison-rule) exclude unbounded joins and either end in $s$, uniformly on compact positive weight ranges. The extended maximum exists and each maximizing label with $|q|<1$ gives a finite MLE. Values at excluded labels record escape, including coexistence with finite fits.

Use the smooth strata obtained by fixing side assignments and exact contacts, splitting off the half ends. Require stationarity along each stratum, including every zero-dimensional stratum. With fixed shape these are sets definable by real powers and field operations. The equations involve no logarithms. We use [o-minimality of the real exponential field](https://doi.org/10.1090/S0894-0347-96-00216-0) for finite cell decomposition, also with real parameters.

## Why stationary widths cannot fill an interval

The following argument works for arbitrary fixed real powers. It applies also to a stationary fit along a contact stratum. Suppose on one smooth stratum the height is
$$
 \log s-Y,\qquad Y=\sum_i w_i y_i,\qquad y_i=f_i^p,
$$
where the $f_i$ are positive rational expressions in the coordinates, dropping zero terms and allowing constant terms. Suppose stratum constraints are algebraic with independent gradients, after eliminating redundant equations. Here we may eliminate $c$ using the held mean, express a contact as $s(x_i-\mu)+mq=0$ or $c=x_i$, and use $\sigma^2 s^2=D(q)^2$ for held sd. In the last case any simultaneous contact fixes $q$ by strict monotonicity of $q/D(q)$. On a half end set $q=\pm1$ first.

**Claim.** On the stationary set the coordinate $s$ takes only finitely many values. Otherwise definable selection gives a path over an open interval with $s$ itself the parameter. Restrict to germs from the right at an interior point. The field of definable real germs has ordinary differentiation, since each germ is eventually differentiable by cell decomposition. Its constants are exactly $\mathbb R$. Let $K$ be the subfield generated over $\mathbb R$ by the path coordinates and $y_i$. Ordinary differentiation gives a derivation $\partial$ from $K$ into the larger germ field. Write $d$ for **formal field differentials** over $\mathbb R$, so the $y_i$ are subject to their algebraic relations in $K$. In the space $\Omega^1_{K/\mathbb R}$ put
$$
 \omega_i=d\log y_i-p\,d\log f_i,\qquad d\log f:=df/f.
$$
Each form is closed, and its evaluation on $\partial$ vanishes by the ordinary chain rule. Stationarity gives the formal identity
$$
 d\log s-\sum_i w_i p y_i\,d\log f_i=0.
$$
Indeed the left side is the usual score covector applied to formal coordinate differentials. It vanishes because the score is a combination of constraint gradients, and the formal differentials of those constraints vanish. The coefficients of this combination can be obtained in $K$ by an invertible gradient minor.

Consequently $d\log s-dY$ is in the $K$-span of the $\omega_i$. Take a basis from this list and write $d\log s-dY=\sum_j a_j\omega_j$. Exterior differentiation gives $\sum_j da_j\wedge\omega_j=0$. Contract with $\partial$ after extending scalars to the germ field. Since $\omega_j(\partial)=0$ we get $\sum_j (\partial a_j)\omega_j=0$. Independence persists over the extension, so **all $a_j$ are real constants**.

It follows that $dY$ is a constant linear combination of logarithmic differentials in a finitely generated field. Here is an algebraic verification that this forces $Y$ constant. If $Y$ were transcendental over $\mathbb R$, extend it to a transcendence basis, and let $F$ be the rational function field on that basis. Apply the derivation $d/dY$ fixing the other basis variables, extended to the finite extension $K/F$ by separability. Taking traces gives
$$
 [K:F]=\sum_j b_j\frac{(N_{K/F} u_j)'}{N_{K/F} u_j}
$$
for constants $b_j$ and nonzero arguments $u_j$ of the logarithmic differentials. The trace identity follows by differentiating the product of conjugates. Each rational logarithmic derivative on the right tends to zero at $Y=\infty$ by degree, impossible. Thus $Y$ is algebraic over $\mathbb R$ and its ordinary derivative vanishes. Evaluating the basis identity on $\partial$ now gives $1/s=0$, a contradiction. This proves the claim.

## Counting labels at a width

### Both moments free

Write $A=E(c-x)_+^p$, $B=E(x-c)_+^p$. A finite stationary point has $\min x<c<\max x$, since otherwise the skew derivative is nonzero. At a fixed interior join the penalty as a function of $q$ is strictly convex. Its unique minimum divides the widths in ratio
$$
 (1-q):(1+q)=A^{1/(p+1)}:B^{1/(p+1)}.
$$
At that skew the penalty is $s^p J(c)^{p+1}$ where $J=A^{1/(p+1)}+B^{1/(p+1)}$. The scale score requires $p s^p J^{p+1}=1$. Thus each interior join gives at most one stationary fit and the optimal joins minimize $J$, including the two extreme joins for the half ends. Other supported half joins lose by strict monotonicity in the join.

There are finitely many joins at a stationary width. For $p\le1$, strict concavity of $J$ on each gap follows by composition, so there is at most one smooth stationary point there and only knots can win. At two levels $J$ is a positive linear combination of distances to powers $p/(p+1)$, giving only the half winners for **all** $p$. The smaller frequency at the opposite end gives the better half, and equal counts tie.

For $p>1$ an analytic gap cannot have constant $J$. At its left endpoint the left sum either consists of the endpoint alone, giving a noninteger power $p/(p+1)$ in $J$, or has earlier observations and a positive analytic part. In the latter case noninteger $p$ gives a nonzero term of order $p$ in addition to an analytic function. The right sum contributes only analytic terms there. For integer $p$, continue the two power sums as degree-$p$ polynomials. If their $(p+1)$st roots summed to a constant $C$ on a gap, then $a=A^{1/(p+1)}$ would satisfy $a^{p+1}=A$ and $(C-a)^{p+1}=B$. Every conjugate sends $a$ to $\zeta a$ and $C-a$ to $\eta(C-a)$ for roots of unity over $\mathbb C(c)$. The constant sum and nonconstancy of $a$ force $\zeta=\eta=1$. Hence $a$ is rational, contradicting the degree of $A$ at infinity. This proves nonconstancy. Definability now makes all level sets on gaps finite. Together with the stationary width claim this proves finiteness.

### Mean held

Set $h_i=s(x_i-\mu)$. At fixed $s$ there are finitely many contacts $h_i+mq=0$. On each open skew interval off contacts, the ratios are
$$
 f_i=2\left(m+\frac{e_i h_i-m}{1+e_iq}\right),\qquad e_i=\operatorname{sign}(h_i+mq).
$$
An interval of stationary skews at fixed $s$ would give constant $Y$ there. For noninteger $p$, continuation to any adjacent interior contact yields a nonzero term of noninteger order $p$ and otherwise analytic contributions, impossible. Without interior contacts $|h_i|\ge m$ and a strict inequality would force divergence at one end. Thus $e_i h_i=m$ for all $i$.

For integer $p$, the two sign groups give rational functions with poles possible only at opposite ends. Each principal part must vanish. In each group the coefficient of $(1+e_i q)^{-1}$ forces the weighted sum of $e_i h_i-m$ to vanish, and for $p\ge2$ the second coefficient likewise forces the weighted sum of squares to vanish.

In every remaining case, including $p=1$, the score in $\log s$ throughout the purported stationary interval requires
$$
 1=p(2m)^p\left(\frac{w_+}{1+q}+\frac{w_-}{1-q}\right)
$$
with $w_\pm$ the group frequencies. This is impossible even if a group is empty. Definability gives finite stationary fibers. The half ends have at most one label per width and orientation.

For a single level $x>\mu$ write $h=s(x-\mu)$. Below $h=m$ the contact $q=-h/m$ minimizes loss at zero, with height increasing in $h$. At equality the excluded contact $q=-1$ has zero envelope loss whereas all interior ratios equal $2m$. Above $m$ the ratio $2(h+mq)/(1+q)$ decreases strictly in $q$, so again no finite point wins. Reflection and the collapse rule cover all other single levels.

### Both moments held

The strictly positive coefficient $3v-4m^2$ in $D^2$ [follows from a uniform mixture](2026-12-16-sged.md#common-notation). Hence $s=D(q)/\sigma$ fixes at most two signs. This and the width lemma prove finiteness, independently of the [earlier analytic argument](2026-11-27-uniq-skew2-math-report.md#sged-held-meannusd).

## Exactly where the winners switch

Take any two groups of occupied levels and partition the whole sample between them, preserving within-group relative frequencies. Let $t\in(0,1)$ be the total weight of the second group. Every nonconstant sample is recovered at its original fraction. For rational frequencies the path at every rational $t$ represents ordinary observations. At a parameter label write $Y_1,Y_2$ for the respective conditional averages of $f_i^p$ including the specified face convention. The height is
$$
 H(t)=\log s-Y_1+t(Y_1-Y_2).
$$
Consequently **every** optimal value of the contrast $G=Y_1-Y_2$ at an earlier fraction is at most every optimal contrast at a later fraction, by adding the two optimality inequalities. A repeated contrast at different fractions forces the corresponding two affine height lines to coincide and win throughout the intervening interval. This includes contrasts of half winners.

The following finite prescription gives all counts on the whole path.

1. Use the stationary strata above, keeping the half labels too. Partition the $t$ axis into points and open intervals so all stationary labels on each interval are disjoint differentiable graphs in fixed strata, and their contrasts are in fixed weak order. This uses only definable cell decomposition and the finite fibers proved above. The defining conditions involve powers and field operations. For rational $p$ one may use ordinary semialgebraic decomposition with the moment constants as parameters.
2. Each branch's optimized height derivative is precisely $G$ by stratum stationarity. Equal contrasts on an interval give constant gaps. Keep the highest of each group, retaining all members of identical height. Order the surviving groups by increasing $G$. Compare their pairwise height differences at the left endpoint by one-sided limits, breaking zero limits in favor of the larger contrast. The limits exist by monotonicity, allowing infinite values.
3. Start on the group thus selected. Against each larger contrast solve the equation of equal height after the current start on the interval. The challenger's advantage is strictly increasing. There is exactly one crossing if the endpoint limits strictly bracket zero, and none otherwise. Until the first crossing the current group alone wins. At that fraction include the current group and **every** challenger crossing there. Continue on the tied group of greatest contrast. With no further crossing finish the interval. Thus at most one monotone equation per pair suffices. Sum the numbers of finite labels in all winning groups and record the excluded half winners separately.
4. At each interior subdivision point take all limits from the preceding interval whose height gaps to the outgoing winner tend to zero. Include branches discarded in step 2 for this test. Count distinct limiting labels only once.

For step 4 the extended height is jointly upper semicontinuous at interior fractions, including at half contacts by the stated envelope formulas. There is local uniform compactness for competitive fits. Every winner at the cut is approached by stationary labels from each side. Indeed it is a strict local maximum in the extended space by finiteness. Maximize on a small closed neighborhood containing no other winner. The value at the original label is continuous in frequency, so nearby maximizers cannot stay on the neighborhood boundary, by compactness and upper semicontinuity. They converge to that winner and are stationary in their own strata. The global value likewise converges to its value at the cut. Conversely every branch whose gap tends to zero has a winning limit by compactness, definability and upper semicontinuity. This proves the count also when the contact penalty jumps or stationary points merge.

The same scalar rule handles even the one-level case with both moments held, where there is no nontrivial frequency split. Use $H=\lambda\log s-Y$ with $\lambda>0$ and read at $\lambda=1$. The width lemma holds unchanged with $\lambda d\log s$ in place of $d\log s$. Order by $s$ since the height derivative is $\log s$. The same endpoint and continuation arguments apply. More generally this gives a second scalar diagram for all three masks, with ordered winning inverse widths. The scale score's left side in the fixed-mean fiber proof becomes $\lambda$ and the free-moment scale equation becomes $p s^p J^{p+1}=\lambda$.

## Arithmetic consequences

For rational $p$ with algebraic inputs and algebraic moment constants wherever needed, the stationary sets are finite semialgebraic sets over the real algebraic numbers. Every candidate has algebraic $s$ and loss $Y$. Equal heights at distinct widths are impossible by Hermite–Lindemann, since $s_1/s_2=\exp(Y_1-Y_2)$. Thus compare equal-width labels algebraically and refine real enclosures for unequal widths until separated. With both moments free the constants drop out and this applies at **every rational shape**. With mean held, shape $1/j$ for any positive integer $j$ makes the necessary moment ratios rational by the factorial formula. This covers the Laplace shape and includes half comparisons. For arbitrary real shape the structural rules require exact real comparisons.
