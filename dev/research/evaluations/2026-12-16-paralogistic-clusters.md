# Counting paralogistic peaks when the log data spread out

For [#80](https://github.com/JonasMoss/univariateML/issues/80). Both parameters are free. Use any positive weights summing to one on $k\ge2$ positive levels, ordered increasingly. For inverse paralogistic order the levels after reciprocation. Put
$$
 y_i=\log x_i,\qquad M=E|y-Ey|.
$$
Thus $M$ is invariant under a change of scale and under reciprocation. A common positive power multiplies it by that power.

**Theorem.** For each fixed $k$ there is a finite $B_k$ such that $M>B_k$ implies at most $k$ local maxima, hence at most $k$ global fits. The threshold is uniform over **all** spacings and weights, even weights tending to zero at different rates. The bound is sharp. The [construction with $k$ global fits](2026-12-16-paralogistic.md#constructing-exactly-k-joint-winners) has $M\to\infty$ since its first mass has order $\epsilon$ at log distance of order $\epsilon^{-2}$ from the last level, whose mass tends to one.

There are complementary bounds. The [sharp range cutoff](2026-12-16-paralogistic-counts.md) and [finite-sample shape ratio theorem](2026-12-16-paralogistic-width.md) strengthen two of them.

* If $M\le11$ or $\max x_i/\min x_i\le e^{60}$ the fit is unique, independently of $k$.
* For every finite $B$ the number of local maxima on $M\le B$ is uniformly bounded even as $k$ varies.
* For fixed $k$, if $M\to\infty$ and there are $k$ global fits, then $w_k\to1$ and $\limsup (1-w_k)/w_1\le\sqrt e$. The ratio of the largest to the smallest winning shape has limsup at most $\sqrt e$ even without assuming $k$ winners. The construction above attains the latter limit.

The proof gives no numerical $B_k$. The two uniformity statements have different quantifiers. They leave open the unrestricted $k$ bound. We also give a [counterexample to counting one minimum per gap](#two-minima-in-one-gap). The theorem counts a group of nearby minima using the number of levels near that group.

## Scores and the spread

Use the [profile identities](2026-12-16-paralogistic-bounds.md#the-intercept-and-the-shape-profile). In brief, $a$ is shape, $\theta$ is log scale, and at its unique optimum
$$
 z=a(y-\theta),\quad h(z)=\log(1+e^z),\quad p=h',\quad q=p(1-p),
 \qquad Ep=\mu=1/(1+a),\quad u=1-\mu .
$$
Write $C=Eq$, $s=E[pz]/\mu$, $r=E[(1-p)z]/u$, $J=s-r$. With $I=E[h-pz]$ the average binary entropy, the log likelihood profile and scaled score are
$$
 F=2\log a+E[z-(1+a)h],\qquad
 H=aF'=2-aEh-uJ=2-2uJ-ur-aI .
$$
A candidate means $F'=0,F''\ge0$. Every intervening minimum is a candidate. By the [candidate bounds](2026-12-16-paralogistic-bounds.md#all-candidates-have-small-shape), $u<.138$, $C\le\mu u^2/2$, $s\ge\log(2\mu/u^2)>0$, $r\le\log(\mu/2)<0$. The explicit cutoffs of 11 and 60 use the [analytic sharpening](2026-12-16-paralogistic-shape.md) of $u<.28$. The qualitative bounds only need the elementary $.28$ bound.

At a candidate
$$
 J=E[(p-\mu)(y-Ey)]/\mu^2\le M/(2\mu^2).
$$
Indeed the centered positive and negative parts each have expectation $M/2$ and $0\le p\le1$. Also $I\le2\sqrt C$. Pointwise, $-\log p\le 2(1/\sqrt p-1)$, and $\sqrt p+\sqrt{1-p}\le1+\sqrt q$. Thus $r+I/\mu\le-\log2+u\sqrt{2/\mu}<-.47$. The score forces
$$
 M>\mu^2(2/u+.47)>11 .
$$
This proves uniqueness below the stated cutoff since the analytic profile attains its maximum and has no intervening minimum there.

### A range test

In fact any candidate requires $\max y-\min y>60$. Fix its $a$ and the maximizing $t$ in the [directional curvature formula](2026-12-16-paralogistic-bounds.md#the-intercept-and-the-shape-profile). Redistribute mass on the same logits to maximize
$$
 E[2u(t-z)p-q(t-z)^2]
$$
subject to $Ep=\mu$ and total mass one. The intercept stays optimal and the profiled curvature stays nonnegative, since we can maximize over $t$ again. A vertex of this finite linear program uses at most two levels by the two equality constraints. One level is impossible since then $C=\mu u$ violates $C\le\mu u^2/2$. This reduction only preserves the curvature condition. We keep $u<.138$ from the original stationary fit.

Use the [two-level notation and curvature identity](2026-12-16-paralogistic-bounds.md#two-levels-with-arbitrary-counts) for these two levels. Thus $Z$ is the positive logit spacing, $z=uZ$, $x$ is the lower success probability and $y$ here denotes the upper failure probability. With $w,v$ the two masses and $S=\mu u^2$, put $L=wx/S$, $R=vy/S$, $Q=L(1-x)$, $N=R(1-y)$. We have
$$
 x\le C/u\le\mu u/2<.06,\quad y\le C/\mu\le u^2/2<.01,\quad Q+N\le1/2.
$$
Consequently $\mu uR<.061$, $u^2L<.011$, and $(1-u^2 L)(1-x-y)/(1-x)>.97$. Nonnegative curvature gives, with $d=1+.97z$,
$$
 1\ge 2(dQ+N)+z^2 QN\ge4\sqrt{dQN}+z^2 QN .
$$
Solving the quadratic in $1/\sqrt{QN}$ and using the odds ratio gives
$$
 e^Z=\frac{(1-\mu uR)(1-u^2L)(1-x)(1-y)}{\mu u^3 QN}
 > \frac{.86}{\mu u^3}\left(2\sqrt d+\sqrt{4d+z^2}\right)^2.
$$
Here $w(1-x)=u-vy$, $v(1-y)=\mu-wx$ and $.939\cdot.989\cdot.94\cdot.99>.86$.

If the original log range were at most 60 then $Z\le60u/\mu<9.61$. For fixed $Z$ the right side decreases in $u$ up to $.138$. Indeed after division by $u^2$ the squared factor is decreasing term by term inside the square, and $\mu u$ is increasing. At $u=.138$ the right side divided by $e^Z$ decreases for $0\le Z\le9.61$, since both $d e^{-Z}$ and $(4d+z^2)e^{-Z}$ decrease by differentiation. Yet at $Z=9.61$ the right side exceeds $15100$ and $e^Z<15000$ (for instance use the exponential series through degree 40 with the tail bounded geometrically). This is impossible.

### Large spread forces small shapes

Conversely $M\to\infty$ forces **every** candidate to have $u\to0$. Indeed
$$
 aM\le2 E|z|,\qquad
 E|z|\le\mu s-u r+2 E[|z|\min(p,1-p)]\le J+2/e,\qquad J\le2/u .
$$
We now count candidates as $u$ tends to zero.

## Separating groups of candidates

Take a sequence of samples with fixed $k$ and $M\to\infty$. Select a fixed number $N$ of distinct candidates on each, ordered by increasing shape. We will show $N\le k-1$. Pass to subsequences freely for the finitely many extended limits below. Log scales are strictly increasing through the selected range. In fact $a^2\theta'$ equals the $q$-weighted average of $z+\mu/p$, bounded below by $1+\mu+\log\mu>0$ for these small shapes.

For two selected points use subscripts 1 and 2 in increasing order. Put $R=a_2/a_1$ and $d=a_1(\theta_2-\theta_1)$. Thus $z_2=R(z_1-d)$ level by level. Group consecutive points when $d$ stays bounded, separating them when $d\to\infty$.

If $d$ is bounded then $u_2-u_1=O(u_1^2)$. Indeed $|p(z_2)-p(z_1)|=O(q(z_1))$ uniformly for $R\ge1$. For $z_1\le0$ use $z_2\le z_1$, for $z_1\ge d$ use $z_2\ge z_1-d$, and on $[0,d]$ use compactness. Consequently $R=1+O(u_1)$. The relation for a bounded shift is transitive by adding the log scale differences. Within a group exactly the same levels have bounded logits at each selected point. Call their number $m$ for this group. Each has mass $O(u_1^2)$.

**Every separation uses a further level.** Between the last point of a group and the first of the next there must be a level with $z_1\to+\infty$ and $z_2\to-\infty$. Suppose otherwise. Give all levels with $z_1$ bounded above to the left set and the others to the right. At both points the left logits are bounded above and the right logits bounded below. With $c$ the left mass, $c=u_j+O(u_j^2)$ at either point, since $p$ on the left and $1-p$ on the right are bounded by a constant times $q$. Thus $R=1+O(u_1)$ again.

Write $E_L,E_R$ for unnormalized sums on these fixed sets. Replacing $p$ by the right indicator and $h$ by $z$ on the right and zero elsewhere gives at both points
$$
 2=2a_j E_R z_j-E_L z_j+o(u_j).
$$
Indeed the errors in $p,h$ are $O(q)$, and $E[q|z|]\le C\log(2/C)=o(u_j)$ by $E[q e^{|z|}]\le1$ and Jensen. The two displayed contributions are individually bounded since the wrong-sign logits on each side are bounded. Substitute $z_2=R z_1-Rd$ and subtract. The changes from the factors $R^2,R$ are $O(u_1)$, leaving
$$
 Rd[2a_2(1-c)-c]=O(u_1).
$$
The bracket is asymptotic to $u_1$, contradicting $d\to\infty$.

The separating levels are all distinct and outside the bounded sets of all groups, by the affine relation between logits and monotonicity of log scale. There is also a level escaping to the left at the first point and one escaping to the right at the last. Indeed $\min p\le C/u$ and $\min(1-p)\le C/\mu$. These two outer levels are distinct from each other and all those counted so far. For $g$ groups we obtain
$$
 k\ \ge\ 2+(g-1)+\sum_{j=1}^g m_j .
$$

## Inside one group

We prove that a group with $m$ bounded levels contains at most $m+1$ candidates. Center at its first point and write $\epsilon=u_0$, $a_0=\epsilon/(1-\epsilon)$, $Z_i=a_0(y_i-\theta_0)$. Use local coordinates
$$
 u=\epsilon+\epsilon^2 v,\qquad
 x=a(\theta-\theta_0),\qquad
 z_i=R Z_i-x,\qquad R=a/a_0=1+\frac{\epsilon v}{1-\epsilon-\epsilon^2 v}.
$$
All selected points in this group have bounded $v,x$. We use convergence on every fixed compact rectangle with derivatives of any fixed finite order.

### The intercept equation

After extraction,
$$
 \epsilon^{-2}E q(RZ-x)\ \longrightarrow\
 G(x)=b_-e^{-x}+b_+e^x+\sum_{i=1}^m c_i q(d_i-x)
$$
with nonnegative coefficients. For bounded $Z_i\to d_i$ take $c_i=\lim w_i/\epsilon^2$. For $Z_i\to\pm\infty$ sum the limits of $w_i q(Z_i)/\epsilon^2$ at each end to get $b_\pm$. All limits are bounded by the candidate curvature estimate.

For clarity, when $|Z_i|\le 8\log(1/\epsilon)$ the perturbation $(R-1)Z_i$ and its positive-order $v$ derivatives are $O(\epsilon\log(1/\epsilon))$. The ratios $q(Z_i-x)/q(Z_i)$ tend to $e^{\pm x}$ at the respective infinite ends with all $x$ derivatives. Beyond the cutoff $q(R Z_i-x)$ and its derivatives are bounded by a fixed polynomial in $|Z_i|$ times $O(e^{-3|Z_i|/4})$. This part vanishes even after division by $\epsilon^2$. The same estimates allow extra factors of $|Z_i|$ at a cost of powers of $\log(1/\epsilon)$ in the bounds.

The intercept residual satisfies
$$
 \epsilon^{-2}\{E p(RZ-x)-(1-u)\}
 \longrightarrow v-\int_0^x G(t)\,dt .
$$
Its $x$ derivative has just been computed, its $v$ derivative tends to one by $R_v=O(\epsilon)$ and the same moment estimates, and it vanishes at the origin. On any compact $x$ interval bracket the limiting graph in a large enough fixed $v$ interval. Strict increase in $v$ and implicit differentiation give a unique nearby graph $v_\epsilon(x)$ converging smoothly to the integral. It contains all selected points for sufficiently large rectangles. Along this graph $v_\epsilon'(x)>0$ since the exact residual decreases strictly in $x$.

### The limiting score derivative

Use the fixed split $Z_i<0$ versus $Z_i\ge0$ and again take unnormalized sums. Write
$$
 P_\epsilon=2a_0 E_R Z,\qquad L_\epsilon=-E_L Z.
$$
These are nonnegative and sum to $2+o(\epsilon)$ by the same indicator approximation as above. Extract $A=\lim(2P_\epsilon+L_\epsilon)\in[2,4]$. For the score expression $H=2-aEh+E[(1-(1+a)p)z]$ on the graph, the replacement gives
$$
 H=2-R^2 P_\epsilon-R L_\epsilon
       + x[2a(1-c)-c]+o(\epsilon),\qquad c=\epsilon+O(\epsilon^2).
$$
The error is smooth to every fixed order in the same sense as before. On a compact rectangle the wrong-sign logits are bounded. Errors in $h,p$ are $O(q)$, and positive-order derivatives of the errors in the logit are also $O(q)$. The preceding cutoff estimates bound the resulting weighted errors, including any fixed polynomial factors, by $O(\epsilon^2\log^j(1/\epsilon))$ for some fixed $j$. Thus on the graph
$$
 H/\epsilon\longrightarrow x-A\int_0^xG(t)\,dt,\qquad
 (H/\epsilon)'\longrightarrow 1-A G(x).
$$

### Counting the roots, including collisions

Write $\delta_\pm=1$ when $b_\pm>0$ and zero otherwise. With $t=e^x$, each bounded-level term is $c_i e^{d_i}t/(e^{d_i}+t)^2$. Clear the denominators of $1-AG$ by multiplying by $t^{\delta_-}\prod_i(e^{d_i}+t)^2$. The result is a nonzero polynomial of degree at most $2m+\delta_-+\delta_+$. Nonvanishing follows from the limits at infinity. In particular this is a bound on the real $x$ zeros with multiplicity.

Choose a compact interval containing all the group's points in its interior, with endpoints off the limiting zeros and derivative limit negative at either end whose $\delta$ is one. On this interval the exact derivative $(H/\epsilon)'$ eventually has no more zeros with multiplicity than the limit. Outside small neighborhoods of the limiting zeros this follows from uniform convergence. At a zero of order $j$ the $j$th derivative is nonzero in a neighborhood, so use derivative convergence and Rolle's theorem there.

If there are $n$ selected candidates the exact derivative is nonnegative at each, since $H=0$, $F''\ge0$ and $a$ increases along the graph. Between consecutive candidates it is strictly negative somewhere, since the scores at both points are zero and the analytic profile is nonconstant. Include the negative endpoint tests where available. These signs require at least $2(n-1)+\delta_-+\delta_+$ derivative zeros with multiplicity. A zero between two strictly negative tests that only touches zero spends at least two orders. Hence $n\le m+1$. Summing gives $N\le k-1$. If no uniform threshold existed we could have selected $N=k$ along a sequence with $M\to\infty$, a contradiction.

## What equality requires

At any stationary fit the exact height simplifies to
$$
 F=2\log a-2+u s-I.
$$
Indeed $H=2-2us+ur-aI=0$. When $u\to0$, Jensen gives $s\ge\log(\mu/u)$ and $r\le\log(\mu/u)$ since $C\le\mu u$. Also $0\le I\le -u\log u-\mu\log\mu$. Thus $-o(1)\le us-I\le1+o(1)$.

All global shapes tend to zero as $M\to\infty$, uniformly even if $k$ varies. The loss $h(-z)+a h(z)$ is at least $\min(1,a)|z|$, giving $F\le 2\log a-\min(1,a)aM/2$. For $a$ bounded away from zero this loses to the trial $a=1/M$, $\theta=Ey$ with objective at least $-2\log M-(1+1/M)(1+\log2)$. Equality of the extreme winning heights now gives $\limsup a_{\max}/a_{\min}\le\sqrt e$.

For fixed $k$ with $k$ global peaks choose the $k-1$ intervening minima. The two counts in the proof must both be equalities. Exactly one level escapes left at the first candidate and exactly one escapes right at the last. All other levels at the respective endpoint have bounded logits or escape the opposite way. Consequently
$$
 w_1=u_{\rm first}+O(u_{\rm first}^2),\qquad
 1-w_k=u_{\rm last}+O(u_{\rm last}^2)
$$
by the leakage estimate $C=O(u^2)$. The minima lie between the extreme global shapes, so the ratio assertion follows. The argument holds on every extracted subsequence.

## A uniform count when the spread is bounded

Suppose to the contrary that samples with $M\le B$ have arbitrarily many candidates. Translate their log data to mean zero. The candidate bounds put all their shapes in a fixed compact subinterval of $(0,\infty)$. Even with just $u<.28$ the entropy estimate gives $r+I/\mu<0$, so $M>2\mu^2/u$. Take a weakly convergent subsequence of empirical laws by the absolute first moment bound. Let $\nu$ be the limit and take limits of the expectations of $y_+$ and $y_-$, where $y_-=\max(-y,0)$. Write $d_\pm\ge0$ for the respective excesses over the moments of $\nu$.

In intercept coordinates $z=ay+b$, the unprofiled objectives converge locally with all derivatives to
$$
 2\log a+E_\nu[z-(1+a)h(z)]-a d_--a^2 d_+ .
$$
To verify this, add $a y_-+a^2 y_+$ to the integrand. The resulting function is bounded in $y$ locally uniformly in the parameters, as are all parameter derivatives. For $y>0$ it equals $-ab-(1+a)h(-z)$, and for $y<0$ it equals $b-(1+a)h(z)$. The pieces agree at zero. Apply weak convergence and equicontinuity on compact sets, then subtract the known moment terms. The limit is real analytic. Locally one can complexify $a,b$ with $\Re a$ bounded away from zero. On both tails the residual logarithms have uniformly convergent power series in the decaying exponentials, and on bounded $y$ the neighborhood can be chosen to avoid their singularities.

The limiting intercept score still has a unique zero for each $a$ and strictly negative derivative there. Bracketing and implicit differentiation therefore give smooth convergence of the profiles on compact shape intervals. The limiting analytic profile is nonconstant since it is at most $2\log a$ near zero and finite at positive shapes. The same multiplicity argument as before bounds all score zeros in the candidate interval along this subsequence. This contradicts the assumed unbounded count.

## Two minima in one gap

One might try to assign each minimum to the gap containing its fitted log scale. Even with only three levels this assignment can repeat. Here is an example with integer counts after clearing denominators.

Take small rational $\epsilon>0$, and set
$$
 b=51/440,\quad c=1521/440,\qquad
 f(t)=\log t+b/t+c/(1+t)-1.8427 .
$$
The signs at $3/10,1/2,17/22,1$ are respectively $-,+,-,+$. For example the four values lie within $.000001$ of $-.001218,.000516,-.000529,.001618$, by the log series with remainder in the [eight-observation proof](2026-12-16-paralogistic-bounds.md#a-tie-at-eight-observations). In fact
$$
 t f'(t)=\frac{(t-3/10)(t-1/2)(t-17/22)}{t(1+t)^2}.
$$
Put $a_0=\epsilon/(1-\epsilon)$ and use the following weights and log data.
$$
\begin{aligned}
 w_2&=\epsilon^2 c/4,\qquad w_1=(\epsilon-w_2/2)(1+\epsilon b/4),\qquad w_3=1-w_1-w_2,\\
 Z_1&=\log(\epsilon b/4),\qquad Z_2=0,\qquad
 Z_3=(2+w_1 Z_1-\epsilon f(1))/(2a_0 w_3),\qquad y_i=Z_i/a_0 .
\end{aligned}
$$
Use the local coordinates from the group argument with reference log scale zero. The reference need not be a candidate. Its intercept residual is exponentially small since $w_1(1-p(Z_1))+w_2/2=\epsilon$. The same intercept calculation gives $v(x)\to\int_0^x G(t)\,dt$ with
$$
 G(x)=(b e^{-x}+c q(-x))/4 .
$$
Indeed the first two weighted $q$ values divided by $\epsilon^2$ converge at zero to $b/4$ and $c/16$, and the last decays exponentially. The score calculation has $A=4$ and reference score $\epsilon f(1)+o(\epsilon)$ by the definition of $Z_3$. Therefore on compact intervals
$$
 H/\epsilon\longrightarrow f(1)+x-4\int_0^x G(t)\,dt=f(e^x)
$$
with derivatives. The three simple zeros persist, in increasing shape order, as a minimum, a maximum and a minimum. At all three $x<0$, so the middle logit $-x$ is positive and the lowest is negative. Both minima lie in the first gap. The profile tails give an additional maximum on either side. Since $M\to\infty$ there are exactly three local maxima for sufficiently small $\epsilon$ by the theorem. This example concerns local extrema and does not impose equal heights.

Run [clusters.py](2026-12-16-paralogistic/clusters.py) with mpmath to check the original score and intercept numerically at finite settings. The existence proof uses the limiting signs and smooth convergence.
