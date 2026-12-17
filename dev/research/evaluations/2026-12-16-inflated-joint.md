# Zero inflation with both parent parameters free

[Issue 80](https://github.com/JonasMoss/univariateML/issues/80). These are written results for the [binomial](../../../univariateML-cpp/include/cppunivariate/distributions/binom/README.md) and [negative binomial](../../../univariateML-cpp/include/cppunivariate/distributions/nbinom/README.md). Both size and parent probability are free. A fit means a global maximizer on the original parameter set. A face winner is reported separately even if it shares first place. We give exact real comparison rules. An implementation with error bounds for floating-point evaluations is a separate question.

* **Held inflation, binomial.** An explicit finite search covers all winners, even at equality with the best zero-inflated Poisson (ZIP) limit. Algebraic inflation admits an unconditional decision procedure. As inflation increases, winning sizes can only decrease, counting the ZIP limit as infinite size. One [33-observation sample](#infinitely-many-binomial-switches) has infinitely many exact switches, one between every sufficiently large pair of consecutive sizes.
* **Held inflation, negative binomial.** A finite set of exceptional inflation probabilities contains every tie on data with positives, including ties with ZIP. The [switch construction](#negative-binomial-with-held-inflation) gives the number and locations of all winners at and between exceptions.
* **Free inflation, negative binomial.** At fixed zero fraction and positive mean we give a [finite switch construction in the positive histogram](#negative-binomial-with-free-inflation). Along a strict mean-preserving spread, winning inverse sizes increase weakly and ties occur at finitely many settings. The construction counts all fits on the given sample, including at the switches. It does **not** establish the stronger conjecture that every positive-data fit is unique.

## Common coordinates

Take a nonempty sample of nonnegative integers with $z$ zeros, $k$ positives, $n=z+k$, sum $S$ and maximum $M$. At all zeros, intersect the holds with the union of $\pi=1$, size zero and the zero-atom probability ($p=0$ for binomial, $p=1$ for negative binomial). This is exactly the winning set by the mass at zero. Henceforth $k>0$, requiring $\pi<1$.

Use signed inverse size $d=-1/N$ in the binomial and $d=1/r$ in the negative binomial. Write $e^{-u}$ for the **parent** mass at zero. Thus $p=1-e^{du}$ for binomial and $p=e^{-du}$ for negative binomial. At $d=0$ use a Poisson of rate $u$. Put $c=\pi/(1-\pi)$ and
$$
 A(d)=\frac1S\sum_i\sum_{0\le j<x_i}\frac1{1+jd},
 \quad B(d)=1-A(d),\quad
 g(v)=\log\frac{1-e^{-v}}{v},\quad J(v)=1-\frac v{e^v-1}.
$$
Use the analytic values at zero. For $u>0$, $-1/M\le d<\infty$, the joint log likelihood up to the constant $-\sum_i\log(x_i!)$ is
$$
 F(d,u;c)=\sum_i\sum_{j<x_i}\log(1+jd)+S[\log u+g(du)]
 -ku+z\log(c+e^{-u})-n\log(1+c).
$$
This follows by expanding the falling or rising factorials. Negative non-grid $d$ only interpolate the observed likelihood. At $p=1$ in the binomial, $u=\infty$ can win only at $N=M$ with every positive equal to $M$. Include this endpoint when compatible. Positive mass at infinite size forces the usual Poisson scaling along a subsequence, as in the [binomial](2026-11-27-trunc-expfam-math-report.md#binom-free-zeroinflated) and [negative-binomial](2026-11-27-trunc-expfam-math-report.md#nbinom-free-zeroinflated) face proofs. For the negative binomial the size-zero end loses uniformly, since each fixed positive mass is $O(r)$ there.

The two derivatives are
$$
 F_d=S[B(d)-J(du)]/d,\qquad
 F_u=S\,\frac{d}{e^{du}-1}-k-\frac{z}{1+ce^u}.
$$
In particular $F_d(0,u)=S(L-u)/2$ for $L=\sum_i x_i(x_i-1)/S$. Also $F_{du}=-S J'(du)<0$, including $J'(0)=1/2$.

### Optimizing size at fixed zero mass

For $M=1$, $F_d<0$ everywhere. Otherwise the unique zero in $u$ of $F_d(d,u)$ is
$$
 U(d)=v(d)/d,\qquad J(v(d))=B(d),\qquad U(0)=L .
$$
Indeed $J$ increases from $-\infty$ to 1, $B$ is strictly increasing and $B(0)=0$. These curves are analytic including at zero. **$U$ decreases strictly.** With $b_j=jd/(1+jd)$ and expectation uniform over the $S$ factor positions,
$$
 dB'=E[b_j(1-b_j)]\le B(1-B),\qquad
 vJ'(v)=(1-J(v))(v-J(v))>B(1-B)
$$
at $v=v(d)\ne0$, since $v-2J(v)=v\coth(v/2)-2>0$. Hence $d^2U'=dB'/J'(v)-v<0$. Continuity joins the two intervals. As $d\to\infty$, $v$ tends to the finite positive solution $1-J(v)=k/S$, so $U\to0$.

It follows that at each $u$ the continuous profile increases up to the crossing $U(d)=u$ and decreases afterwards, using the appropriate endpoint if there is no crossing. On the negative-binomial closure $d\ge0$ the unique choice is $d=0$ for $u\ge L$ and $U^{-1}(u)$ below $L$. This choice is independent of inflation.

### The joint stationary curve

For $M>1$ define
$$
 V(d)=S A(d)/U(d),\qquad
 C(d)=e^{-U(d)}\frac{n-V(d)}{V(d)-k}.
$$
At a joint stationary point $u=U(d)$, since $S d/(e^{du}-1)=V(d)$ there. For mixed samples with $c>0$ we must have $k<V<n$ and $C(d)=c$. If $c=0$ or $z=0$, just solve $V=n$. These equations have a **finite** list of solutions. The functions are definable in the real exponential field, which is [o-minimal](https://doi.org/10.1090/S0894-0347-96-00216-0). After clearing the denominator the equations are analytic across $d=0$. No equation is an identity, since $V\to\infty$ as $d\to\infty$ and $U\to0$. This proves finiteness, and the following construction specifies the cuts without appealing to an oracle for definable sets.

For $d\ne0$ use $v$ as coordinate. Then $d$ is the unique admissible algebraic branch over $v,e^v$ given by $A(d)=v/(e^v-1)$. In this coordinate $U,V$ and their derivatives are rational in $d,v,e^v$, by implicit differentiation with $A'<0$. Cut at $V=k,n$ and at zeros of
$$
 -U'(n-V)(V-k)-z V'
$$
where primes use the same coordinate. On $k<V<n$ the last expression has the sign of $C'$. Thus each piece uses a monotone scalar inverse, with all cut points tested too. For the algebraic cuts use the [root procedure below](#making-the-cuts). Treat $d=0$ separately using $U=L$. Endpoint limits of $C$ at finite cuts follow by substitution or one-sided division, and $V>n$ eventually excludes the unbounded end.

## Binomial with held inflation

For $M>1$ use the negative roots of the joint stationary curve for the given hold. Choose any integer $N_0>M$ with $-1/N_0$ strictly above every such root. If there are none take $M+1$. For $M=1$ there is no joint root and the same choice works.

**Only sizes $M,\ldots,N_0$ and the ZIP face need be examined.** On the strip $[-1/N_0,0]$ the likelihood tends uniformly to zero at both $u$ ends. At zero this follows from $S>0$. At infinity use
$$
 u e^{g(du)}=\int_0^u e^{-dt}\,dt\le u e^{u/N_0},
 \qquad S/N_0<k .
$$
The product of factorial corrections is bounded. A positive maximum thus exists on the strip and can only be on one of its two vertical boundaries, since an interior maximum would be joint stationary. Even when both boundaries have the same optimal height, no interior point can tie that height.

At each retained size use the [fixed-size classification](2026-12-16-inflated-counts.md#classification), including the compatible endpoint. At the face use the same report's Poisson rule. The count is the sum of the one- or two-winner counts over retained sizes reaching the largest height including the face. A strict face victory gives zero fits. This bounds the count by $2(N_0-M+1)$ even at a finite-to-face tie.

### Algebraic inflation

At algebraic $\pi$ one can obtain a cutoff without making any general real equality decisions. If $M>1$, $V(0)=S/L$ is rational. For a mixed sample and $c>0$ the equation $V(0)=k+z/(1+ce^L)$ is impossible by transcendence of $e^L$ for nonzero rational $L$. Certified interval refinement near zero therefore eventually excludes a joint root, using the removable analytic quotient for $U$. For example bracket $U$ uniformly by testing $F_d$ at two rational rates enclosing $L$, then enclose $V$. When $c=0$ or $z=0$, the Taylor coefficients of $V-n$ are rational by series inversion at $J'(0)=1/2$. Find its first nonzero coefficient, guaranteed by nonidentity. Equivalently compare $J(d S A(d)/n)$ with $B(d)$, whose difference vanishes exactly at $V=n$ away from zero. Clear the removable denominator in this latter comparison to obtain a polynomial plus a polynomial times the exponential of a rational function. Taylor bounds or interval evaluation of the first nonzero derivative on a shrinking interval give a certified punctured neighborhood of constant sign by Taylor's theorem.

Every retained finite likelihood is a polynomial in $p$ with algebraic coefficients, nonconstant since it vanishes at zero and is positive somewhere. Isolate and compare derivative roots and endpoints algebraically. Every optimal ZIP height is transcendental. For $c=0$ or $z=0$ this follows from the positive rational rate $S/n$ and Hermite–Lindemann. Otherwise its rate satisfies
$$
 e^{-u}=c\,\frac{S-ku}{nu-S},\qquad S/n<u<S/k.
$$
Thus $u$ is transcendental. Substituting in $u^S e^{-ku}(c+e^{-u})^z$ gives a nonconstant rational function of $u$ over the algebraic numbers (it tends to zero at $S/k$), hence a transcendental number. Algebraic factors restore the omitted constants. Consequently no finite optimum ties the face. To compare heights, enclose the face maximum directly by uniform subdivision on $[S/n,S/k]$ to arbitrary precision, without deciding which ZIP branch wins. This terminates the finite winning-set decision even for algebraic inputs with cross-size ties.

### Direction of switches

For $z>0$ and two candidate rates $u_2>u_1$, the log height difference in favor of $u_2$ increases strictly with $c$, because its derivative is $z[(c+e^{-u_2})^{-1}-(c+e^{-u_1})^{-1}]$. This includes a compatible infinite rate for $c>0$. Thus winning rates are ordered upwards as inflation increases. Equal finite rates at different sizes cannot both win since $F_u$ decreases strictly with $d$. Since $F_{du}<0$, increasing $u$ can only move the optimal $d$ downwards, even on the integer grid. Thus winning sizes decrease, with infinity counted as largest.

There is also a single-crossing rule for **each pair of sizes**, counting the face as the largest. At any common hold the smaller size has strictly larger fitted $u$, even choosing arbitrarily among within-size ties. Indeed its advantage at a common $u$ increases strictly with $u$ by $F_{du}<0$, so the two optimality inequalities exclude the opposite order, and the rate scores exclude equality. An infinite optimal rate can only belong to the smallest size. On every interval of unique regular fits the smaller size's optimized log height therefore gains strictly with $c$, by differentiation at the optima. This extends across the finitely many within-size transitions and tangencies by continuity, including at $c=0$ by compactness in probability (for the face use $[S/n,S/k]$). Hence each retained size wins on an interval, possibly empty or a singleton, obtained by intersecting the winning sides of its pairwise comparisons. The interval description is relative to the retained list. The cutoff argument establishes completeness at the requested hold.

A tie therefore consumes a nonempty open interval of rates skipped by every other inflation. There are at most countably many ties. In fact on any bounded size list augmented by the face, switches are finite by definability and this countability argument. If infinitely many switches accumulate at a finite $c$, the strip argument forces joint roots approaching $d=0$ as the holds vary (otherwise the same finite list works locally). Hence the accumulation hold must satisfy $V(0)=k+z/(1+ce^L)$ for $M>1$. There is at most one such hold. With $M=1$ the list is already uniformly bounded.

### Infinitely many binomial switches

Take **26 zeros, six ones and one two**. Then $n=33$, $k=7$, $S=8$, $L=1/4$, $V(0)=32$. Put
$$
 c_*=\frac{e^{-1/4}}{25},\qquad \pi_*=\frac{1}{1+25e^{1/4}}.
$$
For $c$ just above $c_*$, the best finite size grows without bound as $c$ decreases to $c_*$. Every sufficiently large $N$ wins alone on an open interval, and $N,N+1$ tie alone at a unique intervening inflation. At $c_*$ only the ZIP face wins.

Here are uniform bounds proving the claim. For $0\le c\le1/25$ and $-1/2\le d\le0$ every maximizing $u$ lies below $1/2$. Indeed for $1/2\le u\le2$,
$$
 S d/(e^{du}-1)\le 4/(1-e^{-1/4})<19,
 \qquad k+z/(1+ce^u)\ge7+26/(1+8/25)>26 .
$$
For $u\ge2$ the first term is at most $4/(1-e^{-1})<7$. The zero-rate end loses. On $0<u\le1/2$ and the entire size interval, $F$ is strictly jointly concave. Use $-1/2\ge g'(v)\ge-1/2-|v|/12$ for $v\le0$ in this range and $0<g''(v)\le1/12$ from
$$
 g''(v)=1/v^2-1/(4\sinh^2(v/2)).
$$
The upper bound follows by expanding $2(1-v^2/12)(\cosh v-1)\le v^2$ coefficientwise. At zero use continuity. The bounds give
$$
 F_{dd}\le-1+8/(4\cdot12)=-5/6,\qquad
 F_{uu}\le-32+8/12+26/4,\qquad
 |F_{du}|\le8(1/2+2/(4\cdot12))=13/3 .
$$
The determinant is strictly positive.

At $c_*$ both scores vanish at $(0,1/4)$, giving the unique continuous optimum. Its analytic continuation for slightly larger $c$ has strictly decreasing $d$, by the inverse Hessian formula $d'(c)=F_{du} F_{uc}/\det F''<0$. Thus it visits every grid point near zero. The profiled height is strictly concave in $d$, so between grid visits only the bracketing neighbors can win. Their heights exchange order exactly once by continuity and the direction of switches. This proves the assertions. Each of these switching inflations above the accumulation point is algebraic, since equality of the two optimal polynomial likelihoods is semialgebraic over the rationals and the crossing is isolated. The accumulation point itself is transcendental.

## Negative binomial with held inflation

Positive samples without zeros use the ordinary [negative binomial](../../../univariateML-cpp/include/cppunivariate/distributions/nbinom/README.md). For $M=1$ the closure optimum is on the Poisson face and is unique by the [ZIP rule](2026-12-16-inflated-counts.md#classification). Now suppose $z>0$ and $M>1$. Work on the closure including the Poisson face. The following procedure constructs the winning branches for **all** $0<c<\infty$.

1. Make the cuts in the joint stationary curve on $d>0$. Invert $C$ on each monotone interval with $k<V<n$. Retain its endpoint settings separately.
2. For $d=0$ use the stationary ZIP branches with $u\ge L$. They invert
   $$
   c=e^{-u}(nu-S)/(S-ku),\qquad S/n<u<S/k .
   $$
   The log derivative is $-1+1/(u-S/n)+1/(S/k-u)$, so quadratic cuts suffice. Split at $L$ too. All finite-size and face candidates are now covered. At $c=0$ use the ordinary model or the $V=n$ rule with its face test.
3. Sort the finitely many branch endpoint settings. On each intervening interval every pair of branches is strictly ordered in $u$, since at each $u$ there is just one optimal $d$ and the inverse pieces have disjoint rate interiors. Along each branch the derivative of the height in $c$ equals its partial derivative, also on the fixed face. The higher-rate branch therefore gains strictly on the lower-rate one. Mark its single crossing if their difference changes sign, found by monotone inversion. Decide which side each branch wins on by these pairwise inequalities. At a cut include all continuing branches and endpoints, deduplicating coincident parameter vectors.

Equivalently each branch on each interval wins on the intersection of its pairwise winning half-intervals. Count the active branches with positive $d$ and recover $r=1/d$, $p=e^{-du}$. This constructs a finite set of switching holds. Away from it the closure winner is unique. Every switch goes to a higher rate and hence a weakly larger size, and once the face wins no finite fit can return at higher inflation. If $b$ monotone branches survive on an interval there are at most $b-1$ switches there, since a defeated lower-rate branch cannot return. At a cut with no open interval on which a branch exists, the direct endpoint test still counts any isolated winner.

### Two finite global fits on three observations

For **$(0,6,14)$ there is exactly one held inflation giving two distinct finite global fits**. It lies in $(0.04748,0.04749)$. Every other compatible hold gives one finite fit. The upper and lower sizes at the crossing are numerically about $13.44$ and $0.884$.

Here $S=20$, $k=2$, $n=3$, $L=10.6$. A face optimum must have $u\le S/k=10$, where $F_d(0,u)>0$, so it loses. The equations $V=2$ and $V=3$ each have exactly one root. Indeed they are precisely the ordinary NB joint scores on $(6,14)$ and $(0,6,14)$ respectively, both overdispersed. See the [ordinary profile proof](../../../univariateML-cpp/include/cppunivariate/distributions/nbinom/README.md). Since $V(0)<2$ and $V$ tends to infinity, $2<V<3$ is a single interval. It lies in $[.06,1.75]$ by the following checks.

The [interval certificate](2026-12-16-inflated-joint.py) verifies $V(.06)<2$, $V(1.75)>3$ and $V'>0$ throughout the box. With derivatives in $d$ put
$
 G=-U'(3-V)(V-2)-V'.
$
The sign of $G$ is the sign of $C'$. The check covers the box by 656 subintervals, proving the indicated strict signs on the following successive ranges. The cut coordinates denote the binary floating-point numbers used in the script.

| Range | Sign |
| --- | --- |
| $.06$ to $.105$ | $G<0$ |
| $.105$ to $.125$ | $G'>0$ |
| $.125$ to $.68$ | $G>0$ |
| $.68$ to $.73$ | $G'<0$ |
| $.73$ to $1.75$ | $G<0$ |

For each subinterval enclose the increasing $v(d)$ by bracketing the two endpoint roots of $H(v)=A(d)$, where $H(v)=v/(e^v-1)$. Prove the signs with interval arithmetic before using the brackets. The derivatives follow from $vH'=H(1-H-v)$, $vH''=(-2H-v)H'-H$ and two implicit differentiations. Decimal inflation checks below use interval conversion from strings.

On $2<V<3$, $C$ falls from infinity, rises, then falls to zero. Both turns are interior, as also witnessed by the following two outer roots and the opposite signs on the middle segment. After optimizing $d$ at each $u$, the rate score has the sign of $c-C(d)$ on this interval, with $d$ decreasing in $u$. Thus the outer branches are the only possible maxima in the three-root range. A turning-level tangency is not a maximum. At each of the two test inflations the certificate locates the larger size in $.073<d<.076$ and the smaller in $1.12<d<1.15$ by strict opposite signs. This also places the whole middle sign range inside $2<V<3$. After 27 bisections it encloses the larger-size minus smaller-size log height difference in $(-.000061,-.000059)$ at $.04748$ and $(.000100,.000102)$ at $.04749$. Strict increase of this difference in $c$ proves the claim.

Run `python3 2026-12-16-inflated-joint.py` in this directory with mpmath and assertions enabled. The final three lines separately cross-check the binomial switches for $N=100,1000,10000$ in the public probability coordinate. These are numerical checks. The infinite sequence follows from the concavity proof above.

### A mixed sample that switches from finite size to the face

Take $99$ zeros and one $10$. At zero inflation a finite ordinary negative binomial strictly beats the Poisson limit by overdispersion. For sufficiently large $c$ only the face can win. Indeed $L=9$. As $c\to\infty$, after removing the common term $z\log c-n\log(1+c)$, the objective tends uniformly to the single positive log mass. The unique best mass at 10 on the closure is Poisson at 10, since each finite negative binomial is a nondegenerate Poisson mixture. Compactness of positive superlevels follows from the same tail bounds as before. Thus all winners eventually have $u>9$ and must lie on the face.

The set of holds where the face wins is closed locally in $c$ by compactness of positive superlevels. Thus the face first becomes competitive at some finite positive $c$. To see that a finite fit ties it there, a continuous merger would require $V(0)=10/9$ and $c=e^{-9}(100-10/9)/(10/9-1)=890e^{-9}$. At that hold $u=9$ cannot be a face maximum if it lies on the rising-score branch or is beaten by another rate. In fact the face likelihood there, after dropping common factors, is $9^{10}e^{-9}(891e^{-9})^{99}$, strictly below its value at $u=1/10$ (use $e^9>8000$, $e^{-1/10}>.9$). Thus no merger can occur. Continuity and compactness at the transition give simultaneous finite and face winners. This example concerns a tie in the closure.

## Negative binomial with free inflation

Here the input can be situated on a one-dimensional line of histograms at the same zero fraction and positive mean. We construct **all tie settings along that line**, including any multiple tie, by one-variable monotone equations. The rule also applies to the zero-truncated and zero-modified negative binomial. It does not assume a solution of the [Sampford stationary curvature conjecture](2026-11-07-ztnb-conjecture-report.md).

### Profile and endpoints

Put $m=S/k$, $a=S/n$, $\zeta=z/n$. At each finite $d>0$ the ordinary mean fit has
$$
 v_N=\log(1+ad),\qquad u_N=v_N/d .
$$
If $e^{-u_N}\ge\zeta$, use that fit with $\pi=0$. Otherwise use the conditional positive mean fit with $v=du$, determined by
$$
 m=\frac{e^v-1}{d(1-e^{-v/d})},
 \qquad \pi=\frac{\zeta-e^{-u}}{1-e^{-u}} .
$$
Indeed Bernoulli profiling clips the total zero mass at the parent zero mass. The ordinary and conditional probability log likelihoods are strictly concave in $\log(1-p)$ and their first derivatives agree at the join, as in the [original derivation](2026-11-07-zinb-theory-report.md). The ordinary zero mass increases strictly from $e^{-a}$ to one, giving at most one join. At $d=0$ take the corresponding ordinary or saturated ZIP fit. With $m=1$ the join is never needed since $\zeta=1-a<e^{-a}$, and the ordinary data are underdispersed, so the unique closure winner is Poisson. With $m>1$ the fitted $u$ at each $d$ is independent of the histogram beyond these means.

For a purely positive-truncated fit use the conditional formula for every $d$ and omit the Bernoulli term. Here $d=\infty$ is an **attained** size-zero logarithmic member. For the hurdle model add the fitted or held Bernoulli weight. The separate all-ones and all-zero cases remain as in the [factorization rule](2026-11-27-trunc-expfam-math-report.md#exact-factorization-and-inflation-boundary).

### A histogram coordinate

Fix $m>1$, $k,n$ and use real frequencies for the interpolation. Choose two positive-count laws $P_0,P_1$ with mean $m$ so that the observed law lies on $P_s=(1-s)P_0+sP_1$, $0\le s\le1$, and $P_1$ is a strict mean-preserving spread of $P_0$. For instance, choose the law on the two integers bracketing $m$ (the point mass if integral) for $P_0$ and the observed law for $P_1$. If these coincide choose for $P_1$ the distribution on 1 and any integer above $m$ with the required mean. The bracketing law minimizes all convex expectations by the secant inequality. More generally the argument works on any such ordered segment of finite histograms.

Up to data-only constants the profiled total log likelihood is
$$
 Q_s(d)=Q_0(d)+sW(d),\qquad
 W(d)=k(E_1-E_0)\sum_{j<X}\log(1+jd).
$$
In fact the probability and inflation optimizers above are identical along the segment. We have $W(0)=0$ and
$$
 W'(d)=k(E_1-E_0)\sum_{j<X}j/(1+jd)>0 .
$$
The successive increments of the summed function of $X$ are strictly increasing. Strictness for distinct ordered laws follows by expanding a strictly convex sequence in the positive parts $(X-j)_+$ on the finite support. At infinity $W$ has a finite limit because the coefficients of $\log d$ cancel at equal mean.

### Switching rule

On each smooth part form
$$
 R(d)=-Q_0'(d)/W'(d),\qquad
 Q_0'(d)=S[B_0(d)-J(v)]/d ,
$$
where $B_0$ uses the baseline histogram. This derivative follows by stationarity in the other fitted coordinates, including the fixed ordinary branch. The probability join is fixed in $d$. The two profile derivatives agree there.

1. Split $R$ at its turns and the join. On each decreasing interval take the inverse $d_i(s)$ on its range, including eligible ends. Increasing intervals give minima. Test the cut points at their $s=R(d)$, including a horizontal tangent with no sign change in $R'$. Include the constant candidate $d=0$ for the face, and, only in the positive-conditioned problem, $d=\infty$ for size zero. The inflated problem loses as $d\to\infty$.
2. Split $[0,1]$ at these range ends. On each open subinterval order the branches by $d$. For every pair $d_i<d_j$, the height advantage of $j$ has derivative $W(d_j)-W(d_i)>0$, including constant endpoints. Therefore $j$ wins their comparison above a threshold and $i$ below. The threshold is outside the interval if the endpoint signs agree strictly, otherwise take the unique monotone crossing, allowing endpoint equality.
3. For each branch intersect the half-intervals where it beats or ties every other branch. This yields a single winning interval per branch on this piece, possibly a singleton or empty. At every cut evaluate the endpoint comparisons, counting a parameter once when branches coincide. The number of distinct winning inverse sizes at the requested $s$, omitting the Poisson face, is the number of attained fits. The displayed profile formulas give the coefficients of each.

In particular nonuniqueness on each such segment is confined to a finite set, and all switches move toward larger inverse size. If there are $b$ competing branches on a piece there are at most $b-1$ switches in its interior. This is a rule in the observed frequency coordinate, beyond finiteness of the stationary set. It leaves open whether the set of switches between distinct finite sizes is always empty. The statement of finite exceptions also implies almost-everywhere uniqueness in the relative interior of a fixed finite histogram simplex at fixed means, whenever its dimension is positive. Slice along lines transferring weight from one interior count to two surrounding counts while preserving the mean, and apply Fubini.

### Why the switching rule is finite

Neither smooth formula for $R$ can be constant on an interval. Otherwise some formal affine histogram at that constant would have
$$
 D(d)=1-J(v)=v/(e^v-1)
$$
for a rational function $D$ (the corresponding $A$). On the ordinary branch this would make $\log(1+ad)$ rational. On the saturated branch put $w=v/d$. Then
$$
 e^v=1+v/D,\qquad e^{-w}=1-w/(mD).
$$
Differentiation gives
$$
 (D+v-1)v'/v=-D'/D,\qquad (mD-w-1)w'/w=-D'/D.
$$
Since $w'/w=v'/v-1/d$, elimination forces a polynomial in $v$ over the rational functions of $d$, with nonzero quadratic coefficient (the product $(mD-v/d-1)(D+v-1)$ has coefficient $-1/d$). So both nonconstant $v$ and $e^v$ would be algebraic functions, impossible. For the latter fact, on a common compact complex algebraic curve the meromorphic function $v$ has a pole, where its exponential has an essential singularity. The local identity continues away from the finitely many poles. The same argument excludes the ordinary logarithm.

On the ordinary piece $R'$ reduces to a polynomial in $d,\log(1+ad)$ after clearing denominators. Substitute $v=\log(1+ad)$ to obtain an exponential polynomial. On the saturated piece use $v$ as parameter. Indeed
$$
 m=\frac{e^v-1}{v}\frac{w}{1-e^{-w}},\qquad w=v/d .
$$
Both factors increase strictly from one in their respective arguments. As $v$ runs from zero to the unique $v_0>0$ solving $(e^{v_0}-1)/v_0=m$, $w$ decreases from the fitted truncated Poisson rate to zero. Thus $d$ increases strictly from zero to infinity. Clearing the differentiated equation (using $e^{-w}=1-wv/[m(e^v-1)]$) makes the test $dR/dv=0$ polynomial in $v,e^v,w$. The derivative of $w/(1-e^{-w})$ is strictly positive, so no interior singularity is introduced. Use the next procedure to find all cuts. At the size ends, one-sided limits use analytic series in $d$ at zero and in $1/d$ at infinity by the mean equation and nonzero derivatives of its increasing factors. Quotients such as $R$ may have poles, but no oscillation. At the inflated small-size end the ordinary formula applies and the profile tends to $-\infty$.

## Making the cuts

For clarity these constructions use **exact real sign comparisons**, arithmetic, elementary functions, polynomial roots and inverses of strictly monotone scalar functions. They do not assert a Turing decision algorithm for general equality of transcendental heights. The algebraic binomial result above has a stronger, effective conclusion.

* A polynomial in $v,e^v$ is an exponential polynomial. To locate its zeros divide out the lowest exponential, then differentiate one more time than the degree of the resulting exponent-zero coefficient. Recurse on the smaller number of exponents. Recover the zeros of each preceding derivative by monotone inversion between consecutive cuts, testing the cuts themselves. Leading terms determine signs at unbounded ends. Identically zero expressions are detected by coefficients.
* For algebraic branches over $v,e^v$ use univariate polynomial sign decomposition in the additional coordinate. Equivalently apply real closed field elimination with $v,E$ as independent parameters for the number and order of real roots and the signs of other polynomials at these ordered roots. Restrict the resulting finitely many sign tests to $E=e^v$ by the preceding step. Clear denominators and take square-free factors over the rational function field first, cutting also at exceptional leading coefficients and discriminants. On regular intervals ordered roots are analytic, with derivatives rational in $v,e^v$ and the root. Test exceptional parameter values directly. This covers the held-inflation cuts.
* For the saturated test, decompose the polynomial in $w$ in this same way. At each resulting root branch $w=b(v)$ restrict to $0<b<m$ and $1-bv/[m(e^v-1)]\ge e^{-m}$, necessary since the true $w<m$. Test
  $$
  b+\log\left(1-\frac{bv}{m(e^v-1)}\right)=0 .
  $$
  Its derivative is rational on the algebraic branch, so the preceding step gives all derivative sign cuts. Constant pieces can be tested at one point. A zero interval would give $R'$ identically zero there, already excluded. At regular ends use the one-sided limits of the bounded algebraic branches. These are selected by the ordered roots after dividing polynomial coefficients by their lowest common order of vanishing at a finite exceptional endpoint, isolating the distinct limiting roots and cutting at intermediate separators. The log argument stays positive. Thus this step too reduces to finitely many monotone equations and endpoint tests.

This procedure treats tangencies by testing the cuts, without assuming all score roots or all height crossings are simple.
