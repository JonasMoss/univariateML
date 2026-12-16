# How many Pareto fits can win on k levels?

For [#80](https://github.com/JonasMoss/univariateML/issues/80). Take $k$ distinct positive observations or excesses, with positive integer frequencies. The conclusions also hold with arbitrary positive real weights. We count finite coefficient vectors, including any attained endpoint. The upper bounds are sharp even for integer frequencies.

| Model | Fitted parameters | Largest number of global fits |
|---|---|---:|
| Lomax | Shape and rate | $k-1$ |
| Generalized Pareto with threshold fixed | Scale and shape $\xi\ge-1$ | $k$ |

**Every intermediate count occurs**, including zero for Lomax. More precisely, the optimized exponential limit can tie all $k-1$ finite Lomax winners. For the generalized Pareto (GPD) the uniform can tie $k-1$ positive-shape winners. The levels in these constructions are real. No rational tie is claimed. At fixed positive frequencies the locus of at least $j$ simultaneous winners has codimension at least $j-1$, counting a tied endpoint.

For Lomax, Lean verifies the [upper bound](../../lean/UnivariateML/Family/LomaxPeaks.lean), [finite comparison rule](../../lean/UnivariateML/Family/LomaxEnumeration.lean) and [sharpness for every level count](../../lean/UnivariateML/Family/LomaxSharp.lean) on ordinary positive samples. The [smooth induction](2026-12-16-lomax-induction.md) explains the construction used in Lean.

For **every sample** the ordered rule below counts and recovers all global fits. Raising every observation to the same increasing positive power can only move the winning GPD shape upward and the winning Lomax shape downward. Except at finitely many powers there is a single winner if the limit is included. The transitions include jumps at which a fit wins only at the jump itself. These are unconditional real-variable results. The rule assumes exact real comparisons, including at implicit roots.

The [six transformations](2026-12-13-lomax-transfers.md#proof-and-arithmetic-scope) carry the Lomax conclusions to all-free inverse Pareto, Pareto II at held minimum, Burr and inverse Burr at held shape2, and Pareto IV with minimum and shape2 held. Use positive $x$ or positive excesses $x-\mathrm{min}$ raised to the indicated signed power, and invert the rate map in the table there. A common power of the positive inputs (excesses in the shifted models) commutes with the signed power transformation. All bounds count the same number of occupied levels. The matched exponential limit becomes the indicated limit with the same held power. Keep the separate support rules. A zero excess gives unbounded likelihood for Lomax, Pareto II and GPD. For Pareto IV at threshold the density is infinite, finite or zero according as the held power is below, equal to or above one, with the unit case reducing to Pareto II. We study positive likelihood on the admissible sample domain.

## One coordinate for both models

Write $E$ for empirical averaging, $m=Ex$, $M=\max x$. In GPD take $x$ to be excess, $r=\xi/\sigma$ and $q=\xi/(1+\xi)$. For Lomax take $r$ the rate and $q=1/(1+\kappa)$ with $\kappa$ the shape. Both give the same mean log likelihood
$$
 \log |r|+\log |(1-q)/q|-A(r)/q,\qquad
 A(r)=E\log(1+rx).
$$
The open $q$ intervals are $(-\infty,1)$ and $(0,1)$ respectively, using the exponential member at zero in GPD. Given $q$ the unique best $r$ is specified by
$$
 b_i=\frac{rx_i}{1+rx_i},\quad B(r)=Eb=q,\qquad -1/M<r<\infty .
$$
Indeed $B$ increases strictly from $-\infty$ to 1 and the derivative in $r$ is $(q-B)/(qr)$ with $qr>0$. For $q=0$ use $r=0$ and exponential scale $m$. Denote the optimized height by $L(q)$. It extends analytically through zero with $L(0)=-1-\log m$, since $r/q\to1/m$ and $A/q\to1$. At $q\to-\infty$ its limit is $-\log M$, the optimized uniform at $\xi=-1,\sigma=M$. In fact $1+rM$ is asymptotic to the mass at $M$ divided by $|q|$, so $A/q\to0$. At $q\uparrow1$, $r(1-q)\to E(1/x)$ and $L\to-\infty$. These limits hold locally uniformly under changes of a common power of the inputs, with the uniform endpoint also continuous at constant samples by $p_M\log(1+|q|)\le|A|\le\log(1+|q|/p_M)$ for $q<0$, where $p_M$ is the weight of a largest observation.

The envelope derivative is
$$
 L'(q)=H(r)/q^2,\qquad H=A+1-1/U,\quad U=1-B.
$$
At zero $L'(0)=E(x^2)/(2m^2)-1$. For constants the derivative is strictly negative throughout by $A=-\log(1-q)$, giving just the indicated endpoint in each extended model.

## A sharp root bound by counting on the other side of the support

The derivative
$$
 H'(r)=\sum_i\frac{p_i}{r+a_i}+\frac{U'(r)}{U(r)^2},\qquad
 U(r)=\sum_i\frac{p_i a_i}{r+a_i},\qquad a_i=1/x_i,
$$
is rational, where $p_i$ are normalized frequencies on the $k$ levels. Writing $U=N/D$ with $D=\prod(r+a_i)$ gives denominator $DN^2$ and numerator of degree at most $3k-2$.

**At least $k-1$ roots are spent outside the admissible interval.** Between each two consecutive negative poles, $U$ decreases from positive to negative infinity. Immediately to the right of the first pole, $H'$ tends to positive infinity because $U'/U^2$ stays finite. At the intervening zero of $U$, $H'$ tends to negative infinity. Hence each such gap contains a numerator root before that zero.

There are at most $2k-1$ roots of $H'$ on $(-1/M,\infty)$, counted with multiplicity. The analytic identity $H=B^2 L'(B)$ gives two obligatory zeros at zero counting multiplicity, in addition to the zeros of $L'$. Rolle's theorem with multiplicities gives **at most $2k-2$ stationary points** of $L$, including any stationary exponential. Between distinct local maxima there must be another stationary point, so at most $k-1$ interior peaks are possible. A winning left endpoint adds at most one winner. If it ties $k-1$ interior peaks, there must be a stationary minimum before the first peak too, by strictness and continuity. Thus all $2k-2$ stationary points are then simple.

## Ordered changes with the data

For a nonconstant sample write $x_i=\exp(t z_i)$ with fixed nonconstant $z$ and $t\ge0$. The given data can always be studied at $t=1$. At fixed $q\ne0$, differentiation of $B=q$ gives
$$
 \partial_t A=q\left(E_b z-E_{b(1-b)}z\right)>0\qquad(t>0).
$$
The subscripts mean normalizing the indicated weights including empirical frequencies. Both are probability averages even for negative $q$, since the common sign cancels. For positive $q$, $1-b$ strictly decreases in $z$, giving the sign by covariance. For negative $q$ the ordering and the sign of $q$ both reverse. At zero, $E(x^2)/m^2$ is strictly increasing for $t>0$ by the ordering of the exponentially tilted means of $z$. Therefore **$L_q(t,q)$ strictly increases with $t$ at every finite $q$**. Every larger coordinate gains strictly against every smaller one by integration. This includes the uniform by taking the limit and retaining the strict gain on any finite subinterval.

At $t=0$ the score is negative. Wherever possible solve $L_q(t,q)=0$ uniquely for $t=C(q)$. Where no solution exists the score stays negative. The curve is analytic wherever defined by strict positivity of $L_{qt}$. At a finite interior boundary of its domain it diverges by continuity and strict increase of the score in $t$. Only finitely many pieces and turns occur by [o-minimality of the real exponential field](https://doi.org/10.1090/S0894-0347-96-00216-0), since the curve, the conditional rate and all tests are definable. A constant segment would violate the stationary point bound. Horizontal inflections stay inside the monotone arcs.

Here are explicit domain tests. Let $p$ be the total weight at the largest level. As $t\to\infty$, for $q<p$, $q\ne0$, one has $rM\to q/(p-q)$ by the equation for $B$ after dividing the observations by $M$. For $q\ge p$ one must have $rM\to\infty$. Thus the curve exists at $q\ne0$ exactly when $q\ge p$ or
$$
 -p\log(1-q/p)-q/(1-q)>0 \quad(q<p).
$$
At zero it exists exactly for $p<1/2$ by the limiting second moment ratio $1/p$. Near $q=1$ or $q=-\infty$ the score is negative on any bounded spread range, by the endpoint estimates for $A$ and the expression for $H$. Consequently no finite change of spread can introduce a stationary branch from either of those ends.

### Counting the switches

Keep the strictly increasing arcs of $C$ in increasing $q$ order, excluding strict turns. On their open ranges $I_i$ let $q_i(t)$ be their inverses. These give exactly the interior local maxima by the sign of $t-C(q)$ and the exclusion of turns. The original sample's interior local maxima are obtained by monotone inversion on these arcs. For Lomax retain only positive $q$ here.

* Start with the left endpoint alone (uniform for GPD, exponential limit for Lomax). It wins alone at all sufficiently small spreads by the uniform endpoint estimates and the strictly negative score at $t=0$ on compact sets.
* For each arc find the zero, if present, of its height minus the left endpoint height on $I_i$. The first transition is the earliest of these zeros. For Lomax include one extra possible time, $C(0)$ if it exists, in this minimum. At the transition the endpoint still wins and all arcs tying it there win. If there are finite tied arcs restart on the largest of them. Otherwise the transition is continuous from the Lomax endpoint, on the increasing arc approaching $q=0$. In counting **finite** fits omit the Lomax endpoint even at a tie.
* From a winning arc $i$ starting at time $s$, solve
$$
 L(t,q_j(t))-L(t,q_i(t))=0
$$
for each later arc $j$ on $I_i\cap I_j\cap(s,\infty)$. Each difference increases strictly, so a solution exists exactly for strict bracketing by the endpoint limits. The same holds for the initial comparisons. Take the earliest crossing, count the current winner and all arcs crossing it there, then continue from the largest tied coordinate. If there is no crossing the current winner remains alone.

To justify the rule, differences have positive derivative on smooth overlaps by the envelope theorem and the ordering of $L_t$, extending through the finitely many horizontal inflections by continuity. At the uniform endpoint one can either take the limit of $L_t$ or use $L_t=-E_b z$ for a profiled coordinate, which is strictly greater than $-\max z$ at finite $q$, including the exponential at zero by continuity. The endpoint must eventually lose. For Lomax, profiling shape at trial rate $r=1/\min x$ gives gain $\log(rm)-A-\log A$ over the exponential, tending to infinity since $\log(rm)=t(\max z-\min z)+O(1)$ and $A=t(Ez-\min z)+O(1)$. The uniform exceeds the exponential by at most one.

At the first transition, winners immediately above have a convergent subsequence by the tail estimates. In GPD they stay away from the uniform end by the uniform score sign there. In Lomax, convergence to zero requires $L_q(t,0)=0$, and after that score becomes positive the endpoint cannot win. This proves the initial minimum rule. At a later first loss of sole optimality, the limiting coordinate is still inside its arc. It cannot be a strict turn since that would give no maximum, and it cannot return to the left endpoint by ordering. A second winner must then tie it by compactness and local uniqueness on an arc. Conversely any earlier crossing with the current winner would already contradict sole optimality. Just to the right, all winners converge to the largest tied coordinate by compactness and ordering, giving a unique continuation. The same argument at a continuous start uses finiteness of the arcs adjacent to zero. This proves exhaustiveness, including isolated intermediate winners on a multiple tie.

## The dimension of a tie

At fixed counts, take the $k$ ordered levels as variables. At any $j$ distinct winning coordinates (including the left endpoint if desired), the $j$ gradients of the mean log heights with respect to the levels at fixed coordinate are linearly independent. For a finite $q$ the entries are
$$
 -p_i\frac{r/q}{1+r x_i},
$$
using $r/q=1/m$ at zero. The uniform gives just $-1/M$ on the largest level and zero elsewhere. Without the uniform, remove nonzero row and column factors. A dependence among $h$ rows would give a rational function $\sum_j c_j/(1+r_j x)$ vanishing at $h$ distinct positive levels. The numerator has degree at most $h-1$, also if a rate is zero. Distinct poles and the possible constant term then force every coefficient zero. With the uniform, first restrict to the other $k-1$ levels and apply the same argument. Thus the $j-1$ differences have independent gradients.

This proves the codimension assertion even for degenerate peaks. Stratify the incidence of levels and selected winners by the multiplicities of their stationary roots. For a root of order $d$ of the score, use its derivative of order $d-1$ to solve locally for the coordinate as a smooth function of the levels. In taking height gradients at the given sample the derivatives of these functions drop out by stationarity. The implicit function theorem therefore confines that incidence locally to a graph over a submanifold of codimension $j-1$. A countable subcover on each stratum suffices. At simple ties with no other winners and a strictly negative score just inside the domain at a winning left endpoint, the differences may be varied freely nearby. Indeed the strict local peaks persist, the endpoint remains a local winner, and the strict gap elsewhere persists by compactness and the uniform tail estimates. For GPD the score has negative sign close to the uniform, uniformly near fixed distinct levels. For Lomax we shall ensure $L_q(0)<0$.

## Sharpness by adding a new smallest observation

We construct, separately in each model, $k$ equal global heights **including** the left endpoint. Every interior winner will have positive rate. For one level this holds with just the endpoint. Start at a positive level with weight one. At each induction step the old levels $x$ with rational frequencies $p_i$ are allowed to move in a small neighborhood, without changing their order or their relative frequencies. Use $k-1$ independent level coordinates for the old $k-1$ peak differences, available by the gradient calculation.

For a small positive rational $\epsilon$ give the old sample total weight $1-\epsilon$ and add a new level $e^{-T}$ with weight $\epsilon$. Vary $h$ on a bounded interval and solve
$$
 \epsilon T-\log T=h,\qquad T>1/\epsilon.
$$
This branch exists for sufficiently small $\epsilon$ and $K=\epsilon T\to\infty$. In particular $T_h=T/(K-1)$. Compact positive-rate neighborhoods of the old peaks see a perturbation tending to zero with all needed first and second derivatives in the rate and old levels, and also after one $h$ derivative since $T_h e^{-T}\to0$. The endpoint height $J$ is $-1-\log m$ for Lomax and $-\log M$ for GPD. It too converges with first derivatives to the old endpoint height $J_0(x)$. The strict Lomax endpoint sign persists by the moment formula. Old interior peaks persist by simplicity.

### A new peak with adjustable height

For positive rate use the complementary profile, optimizing shape first. Put $z=\log r$. Then the shape is $1/A$ in Lomax and $\xi=A$ in GPD, and the mean log height is
$$
 F(z)=z-1-A-\log A,\qquad F_z=U-(1-U)/A.
$$
This follows by maximizing in the Lomax shape at fixed rate. The shape curvature is strictly negative. At an interior stationary point strict negative profile curvature in either profiling order is equivalent to a negative definite joint Hessian by the Schur complement and the strict conditional curvature in both orders.

Set $z=T+\log K+d$ for bounded $d$. With $g=\sum p_i\log x_i$ on the old sample,
$$
 A=z-\epsilon T+(1-\epsilon)g+\epsilon\log(1+e^{-d}/K)+O(e^{-z}),\qquad
 U=\frac{\epsilon}{1+Ke^d}+O(e^{-z}).
$$
It follows uniformly, with first derivatives in $x,h,d$, that
$$
 F\longrightarrow h-1-g,\qquad TF_z\longrightarrow e^{-d}-1.
$$
Indeed $A/T\to1$, $\epsilon T-\log T=h$ and $K_h/K=1/(K-1)$. The remainders are sums of analytic terms in $e^{-z}/x_i$, so differentiation in $h$ costs at most a factor of order $T$ there. The second limit gives a unique simple maximum near $d=0$, varying smoothly with the old levels and $h$, with height converging in $C^1$ to $h-1-g$. Its rate tends to infinity, separating it from all old peaks.

### Equalizing all the heights

Set $h_0=1+g+J_0$ at the original levels. Compare each continued peak and the new one with the current endpoint. The vector of $k$ differences converges in $C^1$ near $(x,h_0)$ to the old $k-1$ differences and $h-1-g-J_0(x)$. Its limiting Jacobian in the selected coordinates and $h$ is block triangular with invertible diagonal blocks. Hence the differences vanish simultaneously at nearby parameters for every sufficiently small rational $\epsilon$. Explicitly, subtract the differences multiplied by the inverse limiting Jacobian at the center from the parameter vector. On a small closed ball this map has derivative norm below $1/2$ for small $\epsilon$, and the displacement at the center tends to zero. This gives a fixed point.

There are now $k$ distinct simple interior local maxima on $k+1$ levels, equal to the endpoint. The root bound excludes any further local maximum, and the right tail loses. Thus they are all global. This completes the induction. Clear the rational frequency denominators to obtain ordinary samples. Perturbing the final level coordinates using the independent height differences allows any nonempty subset of these $k+1$ extended winners to remain tied at the top, with all others strictly lower. This proves the full range and sharpness of the codimension bounds.

The construction does not conflict with the [conditional arithmetic exclusion](2026-12-13-lomax-transcendence.md) or the [GPD arithmetic result](2026-12-13-gpd-uniqueness.md). In particular the integer multiplicities do not force the tuned observations to be algebraic. Strictly ordered, arbitrarily close peaks can also be obtained on rational levels by approximation. Multiplying those levels by a common denominator preserves all height differences with the corresponding change of rate.

## Integer samples with arbitrarily many successive switches

For each $k\ge2$ start with the preceding $k$-way tie, including the endpoint, and order the coordinates $q_0<\dots<q_{k-1}$. Take $t=1$ in the power experiment. All interior peaks are simple. Denote the $t$ derivatives of these optimized heights by $a_i$, including $a_0$ for the endpoint. Then $a_0<\dots<a_{k-1}$. By the independent level gradients, perturb the levels smoothly so that the new heights relative to the endpoint at $t=1$ are exactly
$$
 -\delta(a_i^2-a_0^2),\qquad \delta>0\text{ small}.
$$
For $t=1+\delta u$ the relative heights divided by $\delta$ tend uniformly for bounded $u$ to
$$
 ua_i-a_i^2-(ua_0-a_0^2).
$$
At $u=2a_i$ the $i$th branch wins strictly since the margin against $j$ tends to $(a_i-a_j)^2$. All global contenders are on these branches throughout the test interval by compactness and persistence of the strict peaks and endpoint. Ordering thus gives exactly one two-way switch between each pair of consecutive tests. Rational approximation preserves all strict test signs and localization. Scaling to positive integers changes every powered sample by a common factor, leaving all comparisons intact.

In particular with the **same integer data**, varying the held Burr power gives first an exchange between the matching Weibull limit and a finite fit, then $k-2$ exchanges between distinct finite optima. The Jacobian is common to all competing fits at each power. The GPD experiment changes the observations by taking powers and has $k-1$ switches between attained members. The powered observations need not themselves be rational.

## Numerical check

Run the [mpmath illustration](2026-12-16-pareto-peaks/check.py) from the repository root with Python 3. It adds three levels of successive weights $1/10$, $1/1000$ and $1/100000$ and solves the joint stationary and matching-height equations at 80 decimal digits. With four levels the log rates are about $37.11,4951.11,457780.14$ for the exponential comparison and $49.00,4630.60,465949.16$ for the uniform comparison. These are numerical checks of the equations. The proof of existence uses sufficiently small weights at each step and does not certify those specific weights.
