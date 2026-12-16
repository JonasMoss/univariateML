# Birnbaum–Saunders fits as the held shape varies

For [#80](https://github.com/JonasMoss/univariateML/issues/80), with the [fatigue parameterization](../../../univariateML-cpp/include/cppunivariate/distributions/fatigue/README.md). These are unconditional written results for nonempty finite samples. The following rules count parameter vectors, including ties, for every positive held shape $a=\alpha$.

* With scale $b=\beta$ held, **every sample has one stationary threshold, always a strict global maximum**.
* With threshold held, reciprocal samples have an explicit transition from one to two winners. On every other admissible sample there are at most $g-2$ exceptional shapes with two winners, where $g$ counts the distinct distances from the center on the log scale defined below. We give a polynomial subdivision and monotone equations for all these shapes.
* With both threshold and scale free, constants are unbounded. On every nonconstant sample the stationary set is finite at each shape and starts with just one point at small shape. A finite ordered sequence of switches and polynomial subdivisions gives all winners at every shape.
* For **each** positive integer $m$ there is one rational sample with exactly $m$ switches on a shape interval in **both** free-scale problems (held threshold zero or free). Each switch is at a transcendental shape with exactly two winners.

The classifications use exact real comparisons and unique roots of monotone functions. The exceptional shapes need not be rational. No arithmetic oracle for general real inputs or change to the fitter is implied.

## One threshold at every scale

Write $\delta=\min x-\mu$, $d_i=x_i-\min x$, $t_i=\delta+d_i$, $u=1/a^2$, and let $E$ denote the sample mean. Require $\delta,b>0$. A held threshold outside this domain gives no positive fit. Up to terms depending only on the holds, twice the mean log likelihood is

$$
 L=\tfrac1n\log R-uQ,\qquad
 R=b^{-n}\prod_i (t_i+b)^2/t_i^3,\qquad
 Q=A/b+b/H-2,\qquad A=Et,\quad H=1/E(1/t).
$$

Put $V=E(t^{-2})$, $f(t)=3/t-2/(t+b)$, $h(t)=t^2 f(t)=t+2bt/(t+b)$. Then

$$
 L_\delta/V=ub-u/(bV)-E_w h(t),\qquad w_i\propto t_i^{-2}.
$$

As $\delta$ increases, $V$ decreases strictly and
$$
 (E_w h)'=E_w h'+\operatorname{Cov}_w(h,-2/t)>0
$$
since both functions in the covariance are increasing and $h'>0$. At zero the weights concentrate on the minima and the rescaled score tends to $ub$. At infinity it tends to $-\infty$. The sole root is simple with negative curvature, and it has $\delta<b$ since the score at $b$ is negative. This removes the [earlier restriction on shape](2026-11-27-lsheld-atlas-math-report.md#fatigue-held-alphabeta). In particular the optimizing gap is analytic and semialgebraic in $(b,u)$ by the implicit function theorem and the rational score.

## Fixed threshold

Write $c=\sqrt{AH}$, $y=t/c$, $g=\#\{y_i+1/y_i\}$. In the reciprocal case, when the multiset of $y_i$ equals that of $1/y_i$, the [symmetry rule](2026-11-25-fatigue-math-report.md#global-count-and-reciprocal-samples) gives one winner $b=c$ up to and including
$$
 a_c^2=4 E\cosh(\log y)/E\operatorname{sech}^2((\log y)/2)
$$
and the two outer roots of the scale score above that shape. This covers constants.

For the general case put $U(b)=E[(b-t)/(b+t)]$, $B(b)=bU(b)$, $z=b^2$, $T(z)=B(\sqrt z)$, $w=u/H$. The score has the sign of
$$
 b^2 L_b=B(b)+u(A-b^2/H)=T(z)-w(z-c^2).
$$
By the [three-root bound](2026-11-25-fatigue-math-report.md#number-of-local-maxima), there is a unique winner at the sole downward crossing unless there are three simple roots. Indeed $B'''=-12E[t^2/(b+t)^4]<0$, the endpoint signs are opposite and both likelihood tails vanish. At a double root there is no extremum. A triple root wins alone.

**At most two open intervals of competition.** The derivative $T'=B'(b)/(2b)$ rises from $-\infty$ to a unique maximum $m>0$ at $z_0$ and falls to $0$ from above. In fact $T''$ has the sign of $bB''-B'$, strictly decreasing from $1$ to $-1$. For $w\ge m$ the winner is unique. For $0<w<m$ solve $T'(z)=w$ on either side of $z_0$, obtaining $z_-<z_+$. Three simple roots occur precisely for
$$
 G_-<0<G_+,\qquad G_\pm=T(z_\pm)-w(z_\pm-c^2).
$$
Here $G_\pm'=c^2-z_\pm$, so $G_-$ is concave and $G_+$ convex. If $c^2\le z_0$, $G_+$ decreases and excluding $G_-\ge0$ removes at most one interval from $G_+>0$. If $c^2\ge z_0$, $G_-$ increases and excluding $G_+\le0$ removes at most one interval from $G_-<0$. These cuts use algebraic conditions alone.

**Every exceptional shape.** On each competition interval take the outer roots $l<r$ in $b$. The right peak wins when $D=L(r)-L(l)>0$, the left when $D<0$, and both when $D=0$. The envelope identity
$$
 D'(u)=Q(l)-Q(r)=(r-l)(A/(lr)-1/H)
$$
forces $lr=c^2$ at a turning point. The score equations then imply $U(l)+U(r)=0$, or
$$
 E\frac{1/y-y}{s+y+1/y}=0,\qquad s=l/c+c/l>2.
$$
Group by the $g$ denominators. Since $E(1/y-y)=0$, the cleared polynomial has degree at most $g-2$. It vanishes identically only for reciprocal data, by the residue at each pole. Each real root $s>2$ gives only one $l<c$ and then at most one $u$ by the score. Keep just those yielding the required outer pair. Cut at all such points and check them for equality. Within each remaining interval $D$ is strictly monotone, giving one tie exactly when its endpoint limits strictly bracket zero. Rolle's theorem bounds the total number of ties by $(g-2)+2=g$.

At finite positive ends use the limiting roots, which stay positive and bounded by the scale score. At $u\downarrow0$ the two outer roots satisfy $l\sim uA$, $r\sim H/u$ by the score and the signs of $B$ near zero and infinity. Thus $D\to 2\log c-2E\log t$. This specifies the entire diagram. For algebraic inputs and holds the [Hermite–Lindemann comparison](2026-11-25-fatigue-math-report.md#global-count-and-reciprocal-samples) also applies.

### Sharp number of exceptional shapes

In fact there are at most **$g-2$** ties for nonreciprocal samples. Write $Z=\log y$ and compare reflected scales via
$$
 F(r)=L(ce^r)-L(ce^{-r}),\qquad
 F'(r)=-2 E\frac{\sinh Z}{\cosh r+\cosh Z}.
$$
The penalty cancels. The numerator of $F'$ in $x=\cosh r$ is precisely the previous polynomial up to a constant and rescaling.

Order the winning absolute log radii $|\log(b/c)|$ by decreasing $u$. They are nondecreasing since two optimality inequalities imply that $Q$ cannot decrease, and $Q$ increases strictly with radius. A common positive radius at different $u$ is impossible. The sign of $F$ fixes which reflection wins, with both winning at equality, and a common noncentral stationary scale fixes $u$ by the score.

* A tie strictly across the center gives a zero of $F$ in the closed interval between the winning radii. At different radii the two reflections must lose strictly, since there are at most two winners. At equal radii the zero is immediate. Distinct such ties give disjoint intervals. Since $F(0)=0$, Rolle bounds their count by the number of roots of the numerator of $F'$ in $x>1$.
* A tie involving the center requires $U(c)=0$, consuming a root at $x=1$. There can be at most one since each such tie spans zero and a positive radius.
* A tie strictly to the right requires $U(c)>0$ and $z_->c^2$, so $T''(c^2)>0$. Indeed the center then lies before the first root. On the interval $z_->c^2$ both $G_\pm$ decrease, so the region of three roots there is connected, and both outer roots are to the right by the sign at the center. There $D'<0$, giving at most one tie. A tie strictly to the left requires $U(c)<0$, $z_+<c^2$ and $T''(c^2)<0$. Both $G_\pm$ increase there, both outer roots are to the left and $D'>0$. Thus only one same-side tie is possible in total.

In the last case put $X=(1-y)/(1+y)$. Direct differentiation gives $U(c)=EX$, $4c^3T''(c^2)=E(X^3-3X)/2$, $F'(0)=2EX$ and $F'''(0)=E(X^3-X)$. Consequently $F'''(0)/F'(0)>0$. This is the logarithmic derivative of the rational function representing $F'$ in $x$ at $x=1$. If its numerator had $g-2$ distinct roots in $x>1$, that logarithmic derivative would be strictly negative by factorization, since every denominator root is negative. Thus a same-side tie also costs at least one available root. This proves the bound. The construction below attains it for every $g\ge3$. At $g=2$ the bound gives no ties.

## Two switches on seven integers

Hold $\mu=0$ and take $(1,1,5,5,33,33,85)$. This sample has **exactly two shapes with multiple global scales**. The same two smooth branches compete throughout $4.4\le a\le8$. The [rational certificate](2026-12-16-fatigue-shape/seven.py) uses the ordinary total log likelihood $\ell=nL/2$ up to an additive constant. It gives the following rounded values.

| Held shape | Smaller peak scale $l$ | Larger peak scale $r$ | $\ell(r)-\ell(l)$ | Winner |
|---:|---:|---:|---:|---|
| 4.4 | 5.5657 | 11.9065 | +0.00033446 | Larger |
| 5.5 | 1.5011 | 43.9310 | −0.00127330 | Smaller |
| 8 | 0.4804 | 137.4770 | +0.00191020 | Larger |

The log-scale score has signs $+,-,+,-$ at $b=0.1,7,9,200$ respectively. Checking at the two endpoint shapes suffices since the score is affine in $1/a^2$. Thus there are exactly three simple roots throughout, by the three-root bound. The outer peaks are the only possible winners. The certificate encloses each by rational bisection, then bounds the two heights by interval arithmetic. It reduces each logarithm to arguments in $[1,2]$ by reciprocation and powers of two, then bounds the positive series for $2\operatorname{atanh}((x-1)/(x+1))$ by a partial sum and a geometric remainder.

There is a sign reversal in each of
$$
 (4.60751229,4.60751230),\qquad (6.65195565,6.65195566).
$$
Here $g=4$ and the sample is nonreciprocal, so the sharp bound excludes any further tie on the whole shape line. Each switch is transverse. Indeed $7<c<9$, and the score equation at the two decreasing crossings shows that $l$ decreases and $r$ increases with $a$. Bounding their product by the endpoint scales shows $lr<c^2$ on the first bracket and $lr>c^2$ on the second. Thus the derivative of the height difference is nonzero at both ties. Both switching shapes are transcendental by Hermite–Lindemann.

The fitted scale is also the model median at threshold zero. At the second switch, two distributions with medians near $0.801$ and $82.52$ fit these seven observations equally well. Repeating the sample multiplies the log likelihood difference by the repetition count while leaving both switching shapes unchanged.

## Free threshold and scale

Constants are unbounded along $\delta=b\downarrow0$. For nonconstants all escapes give zero likelihood by the [joint tail bounds](2026-11-27-lsheld-atlas-math-report.md#fatigue-held-alpha). Thus the profile in $b$ after the unique threshold fit is analytic, nonconstant and tends to $-\infty$ in log units at either end. Its stationary scales form a semialgebraic set by the rational scores. An infinite such set would contain an interval and force constancy by analyticity. Hence **every stationary pair is isolated and there are finitely many**.

### Starting the diagram

As $u\to\infty$ there is just one stationary pair for all sufficiently large $u$, with $\delta\sim b\sim\sqrt{u\operatorname{Var}(d)}$. To see this, write $v=1/u=a^2$. The two scores give
$$
 b^2 V-1=v b E f,\qquad A/b-b/H+vU(b)=0.
$$
For bounded $v$ the ratio $p=b/\delta$ is bounded, since $1<p$ and $p^2/n\le1+3vp$. Thus $\delta\to0$ is impossible by the second equation, using $Ed>0$. When $v\to0$, bounded positive limits would require $b^2=AH$ and $b^2V=1$, impossible by $AHV\ge A/H>1$. Hence $\delta\to\infty$, $p\to1$.

Set $h=1/\delta$, $T_i=1+hd_i$. The second equation becomes
$$
 ET/p-p E(1/T)+v E[(p-T)/(p+T)]=0.
$$
It solves analytically for $p(h,v)$ near $(0,0)$ with $p(0,v)=1$. In the first equation substitute this solution and write
$$
 F=p^2 E(T^{-2})-1-vp E[3/T-2/(T+p)].
$$
Then $F(0,v)=-2v$, and
$$
 F(h,0)=\frac{ET\,E(T^{-2})}{E(1/T)}-1
       =2\operatorname{Var}(d)h^2+O(h^3).
$$
Thus $F=0$ gives an analytic $v(h)=\operatorname{Var}(d)h^2+O(h^3)$ strictly increasing just right of zero. All solutions must eventually lie on this graph, proving the assertion.

### Following all the winners

Use $v=a^2$ increasing. Split the positive line by semialgebraic cell decomposition of the stationary pairs into finitely many open intervals and points. On each interval there are finitely many disjoint differentiable branches ordered by scale. Refine so that all orders and equalities of $Q$ and $R$ are fixed. This uses polynomial tests since both are rational in the coefficients. Group branches having both $Q$ and $R$ identical, retaining their multiplicities. Within any group of equal $Q$ only the highest $R$ can win. For the surviving groups the height derivatives are
$$
 \frac{dL_i}{dv}=Q_i/v^2.
$$

1. Start at small $v$ with the unique branch proved above. Within an interval the winning group can change only to **larger** $Q$. Against each such group $j$ solve the strictly increasing equation $L_j-L_i=0$ after the current start and before the right endpoint. There is a solution precisely for strict bracketing by the one-sided limits. The first solution is the next switch. If none exists, finish the interval on $i$.
2. At the switch return all members of the current group and of every group crossing it there. Continue on the tied group of largest $Q$. No group can return on that interval, so there are at most as many switches as groups minus one.
3. At a finite subdivision point take all limiting pairs from the left (even from discarded groups) whose height difference to the last winner tends to zero, counting coincident pairs once. On the next interval start with the groups limiting to those pairs, choosing the largest $Q$ in the order **inside** the interval, after the equal-$Q$ rule.

Here are the endpoint details. For $v$ in a compact positive range the ratio bound above excludes zero gaps, and gaps cannot diverge. Otherwise along a subsequence $t_i/b\to1/p$ for every observation, and the two equations would give a stationary pair for constant excesses after rescaling by $\delta$. This is impossible since simultaneous dilation of common excess and scale by a factor $s$ changes $L$ by $-2\log s$. The semialgebraic branches thus have finite positive limits at interior cuts. All winners at the cut are approached by stationary branches from **each** side. Indeed each is a strict local maximum by finiteness, and maximizing on a small closed ball about it gives interior stationary points under small parameter changes. Shrink the ball and use finiteness of the branches. The limiting optimal height is the optimum by compactness and continuity. This proves step 3, including isolated ties. At infinity use extended limits of the monotone differences. A divergent semialgebraic penalty difference $(Q_j-Q_i)/v$ grows at least as a positive power in absolute value and dominates the log of the semialgebraic ratio $R_j/R_i$, which is $O(\log v)$ by semialgebraic growth. Otherwise take the two limits separately. These arguments give the cardinality on the whole positive line, including any intervals of identical heights, without assuming generic simplicity.

For algebraic observations and algebraic shape every stationary pair is algebraic by finiteness. Equality then requires both $Q$ and $R$ equal by Hermite–Lindemann. In particular switches with unequal $Q$ on such samples occur at transcendental shapes.

## Arbitrarily many switches

Fix $m\ge1$. We produce rational observations with at least $m$ exchanges between two separated winning branches as $a$ varies, first at held threshold zero and then with threshold free. The shapes where exchanges occur are real. We use weights of total one in the proof and clear rational denominators at the end.

### Perturbing reciprocal pairs

Start with equal weights at the pairs $t=e^{\pm z_j}$ for $m+2$ distinct positive $z_j$ as close to zero as needed. Write $Z=\log t$. At $b=e^r$ with $r>0$ the scale score vanishes for
$$
 u(r)=\frac{E\tanh((r-Z)/2)}{2 E\cosh Z\sinh r}>0.
$$
There are also roots at $1$ and $e^{-r}$ by symmetry. These are three distinct roots and therefore simple, with the outer pair winning. The continuous function $u(r)$ is injective by the same root bound, hence strictly decreasing since it tends to zero. Work on $1\le r\le 2$, and fix $m+1$ ordered distinct radii $r_i$ in this interval.

Move weight $\eta c_j$ from $-z_j$ to $z_j$ on the log scale, subject to $\sum c_j\sinh z_j=0$. At each fixed $u(r_i)$ the derivative at $\eta=0$ of the right minus left optimized height is
$$
 4\sum_j c_j K_i(z_j),\qquad
 K_i(z)=\log\frac{\cosh((r_i-z)/2)}{\cosh((r_i+z)/2)}.
$$
Indeed the penalty difference vanishes by the moment condition, and the motion of each peak drops out by stationarity. The $K_i$ and $\sinh z$ are linearly independent on every open positive interval. After differentiation and substitution $x=e^z$, each $K_i'$ has its own simple poles at $-e^{\pm r_i}$ and $\cosh z$ has neither. Thus one can select the $m+2$ points to give an invertible evaluation matrix, since their evaluation vectors span. Choose $c_j$ to satisfy the moment condition and give alternating nonzero derivatives.

For small enough positive $\eta$ all weights remain positive and the optimized gaps have alternating signs. Throughout the compact $u$ interval the two simple peaks persist by uniform implicit continuation. No other peak can intervene by the three-root bound. In fact there are exactly $m$ switches from the first to the last test point, all transverse. Put $F(r)=\sum c_j K(r,z_j)$ using the same kernel with variable $r$. Then $F(0)=0$ and
$$
 F'(r)=-\sum_j\frac{c_j\sinh z_j}{\cosh r+\cosh z_j}.
$$
The cleared numerator in $\cosh r$ is nonzero by the distinct poles and has degree at most $m$ by the moment condition. The $m$ sign changes plus the zero at zero already require $m$ distinct positive derivative zeros by Rolle's theorem. No further positive zero of $F$ or multiple positive zero is possible. By smooth continuation the optimized gap divided by $4\eta$ converges to $F$ in $C^1$ on the test interval. Also $u'(r)\ne0$ by simplicity of the scale score and its nonzero partial derivative in $u$ at $e^r$. Thus exactly $m$ simple zeros persist, and this remains true under sufficiently close rational approximation of both the weights and the observations.

For sharpness, choose $e^{z_j}$ rational from the outset by openness of invertibility. Choose rational $c_j$ in the moment hyperplane, preserving the strict signs by density since its coefficients are rational, and take $\eta$ rational. This keeps $c=1$, the same $g=m+2$ distinct log radii and unequal weights on at least one pair. Thus the bound $g-2$ is attained on rational observations after clearing denominators.

### Releasing the threshold

Use these observations as the bulk, add a new minimum at zero of weight $\epsilon>0$ and multiply bulk weights by $1-\epsilon$. We justify convergence to the two fixed-threshold peaks as $\epsilon\downarrow0$. In this paragraph the bulk observations enter as $d_i$ and their excesses are $d_i+\delta$. At $\epsilon=0$ allow $\delta=0$.

First consider the reference bulk identically one. At each $\delta\ge0$ optimizing in scale gives the value at zero minus $2\log(1+\delta)$ by dilation. The reference interval of $u$ corresponding to $1\le r\le2$ lies strictly inside $(0,1/4)$, since $u(r)=1/(4\cosh^2(r/2))$ there. Enlarge it slightly to a closed subinterval of $(0,1/4)$. At every such $u$ there are exactly two reference winners at $\delta=0$ with strictly negative scale curvature. The gap derivative at each is $-2$ by dilation and scale stationarity. On small disjoint neighborhoods of the two graphs the bulk gap derivative stays strictly negative for all bulk observations sufficiently close to one. The perturbed test interval lies in this enlarged interval for sufficiently small $z_j$. All choices of closeness here can be made before selecting the evaluation matrix.

For clarity, compactness is uniform in these perturbations. The one-observation contribution satisfies
$$
 L(t,b)=-2\log t+\log(4+q)-u q\le C-2\log t-c_0(t/b+b/t),\qquad q=t/b+b/t-2
$$
with $c_0>0$ uniform. This excludes large $\delta$ for both the bulk and the augmented sample. On bounded gaps the bulk contributes at most $C'-c_1(b+1/b)$ for some $c_1>0$. The minimum contributes at most $C''-2\log b$, by maximizing $-2\log(\delta/b)-c_0 b/\delta$. Thus competitive scales stay in a compact positive interval for $\epsilon\le1/2$, using a fixed interior trial point. For the bulk alone continuity now confines all winners to the stated neighborhoods as the observations approach one. They must have zero gap and be among the two continued peaks. For each such fixed bulk, augmented winners as $\epsilon\downarrow0$ likewise stay in those neighborhoods uniformly in $u$. Indeed at a limiting pair the limsup is bounded by the limiting bulk value by the bound on the minimum, and trying $\delta=\sqrt\epsilon$ at either bulk peak recovers its value in the limit.

Finally put $\delta=\rho D$, $\rho=\sqrt\epsilon$. The gap score of the augmented sample extends smoothly near $\rho=0$, $D>0$, with limit
$$
 L_{\mathrm{bulk},\delta}(0,b)+ub/D^2.
$$
Its positive root is simple. Thus on small scale neighborhoods of the two peaks the unique fitted gap is $\rho D(b,u,\rho)$ with $D$ smooth up to zero. The fitted scale score and its first scale derivative converge to the bulk boundary ones by substitution in the rational scale score. The two simple peaks continue uniquely and their heights converge, since $\rho^2\log\rho\to0$. Compactness gives these conclusions throughout the test interval. The optimized gaps also converge in $C^1$ in $u$ by the envelope derivative $-Q$, since the minimum contributes $O(\rho)$ to $Q$. Hence exactly $m$ simple switches persist on the test interval.

Take $\rho=1/N$ for a sufficiently large integer $N$. For the **same** augmented sample, now hold $\mu=-1/N$. At this fixed gap the minimum's weighted contribution and first two scale derivatives are $O(1/N+N^{-2}\log N)$ on compact positive scale intervals, also after a derivative in $u$. Thus the same two peaks and $m$ simple switches persist by the same compactness and continuation argument. Clear denominators and translate the observations up by $1/N$ to make the held threshold zero. Both diagrams now use rational data. Each switch has unequal $Q$ by transversality and hence transcendental shape by the algebraic comparison above.


## Numerical illustration

The [mpmath check](2026-12-16-fatigue-shape/check.py) uses four pairs of rational levels, a small rational minimum weight and integer multiplicities represented by fractions. It solves the score equations near both peaks and checks negative profile curvature. For the held and the fitted threshold the two peak heights differ successively by about $+2.86$, $-2.86$ and $+2.86$ times $10^{-16}$ in the units of $L$. This is a numerical illustration of two reversals, without a globality certificate for that particular sample.
