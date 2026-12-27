# Spending all the leakage in ordinary likelihood

A paper extension of [upper square roots](upper-roots.md) at a fixed
truth. The motivating example is Burr with scale held, where the
[smallest possible coefficient](ur-continuous.md) is exactly one.
There is a second way to penalize an off-tangent fit. Even when the upper
density has mass one, its likelihood can overestimate the actual
likelihood on observations close to the edge.

## Theorem

Keep the [setup, complexity, full-chord reach and fit assumptions](upper-roots.md#application-theorem),
including simultaneous versions, except allow $\rho=1$. In particular
on $B_r=\{Q:H(P,Q)\le r\}$, the upper roots dominate $\sqrt q$ on
$S=\{p>0\}$, have one $o(r)$ root envelope about the tangent approximations,
and $m=\int_S u^2\le1+o(r^2)$ uniformly. Write
$$
 d_Q=2(\sqrt q-\sqrt p),\quad v_Q=\Pi_Td_Q,\quad
 A_Q=\|d_Q-v_Q\|^2/4,\quad
 D_{Q,r}(x)=(1-m)_++\log(u(x)^2/q(x)).
$$
Take the log penalty to be zero at $0/0$ and infinity at a positive
numerator over zero. A zero upper likelihood already rules out the trial.

**Extra test.** For each $\epsilon>0$, use a fixed finite number $J$
of measurable nonnegative functions $g_{j,r}$ on $S$, allowed to depend
on $\epsilon$. Each $Q\in B_r$ with $A_Q\ge\epsilon r^2$ must satisfy
$D_{Q,r}\ge g_{j,r}$ for some $j$, simultaneously off one null set. Require
$$
 \boxed{\lim_{\lambda\to\infty}\liminf_{r\downarrow0}
 \min_{j\le J}\frac{P(1-e^{-\lambda g_{j,r}})}{r^2}=\infty.} \tag{1}
$$
Vacuous cases can use a constant one. Two easy sufficient checks are

* $g_{j,r}\ge c_\epsilon r^2$ everywhere, or
* for every finite $K>0$, $g_{j,r}\ge c_{\epsilon,K}>0$ on a set
  of probability at least $Kr^2$ for all sufficiently small $r$.

In the second check first fix $K$, then take $\lambda$ large.
The original strict theorem is included by the first check since
$m\le1-\delta A_Q+o(r^2)$ there. Different $j$ can use different checks.

**Conclusion.** The same Gaussian chord and likelihood conclusions hold.
With $Z_n$ the standard tangent score sum of the original theorem,
$$
 \sqrt n\,d_{\widehat Q}=Z_n+o_P(1),\qquad
 2\ell_n(\widehat Q)=4nH^2(P,\widehat Q)+o_P(1)=\|Z_n\|^2+o_P(1).
$$
In particular $nA_{\widehat Q}=o_P(1)$ and $n\widehat Q(S^c)=o_P(1)$.
The statement concerns measurable fits within $o_P(1)$ total log loss.
It gives no exact selection rule.

### Proof

Write $B=2(u/\sqrt p-1)$ on $S$. The projection argument (1) in
[the strict proof](upper-roots.md#two-geometric-facts) uses only
$\int_S(u^2-q)=O(r^2)$. Thus $B=v_Q/\sqrt p+E$ with a common
$o(r)$ envelope in $L^2(P)$ for $E$, and the centered process bound
(4) there still applies. Since $PB=m-1-PB^2/4$, subtracting the actual
log loss from the upper log bound gives uniformly
$$
 \ell_n(Q)\le n(P_n-P)B-n\|v_Q\|^2/4
              -\sum_i D_{Q,r}(X_i)+n\,o(r^2).
$$
The centered term has expected supremum in absolute value $O(\sqrt n r)$.
On $r/2<H\le r$, either $\|v_Q\|^2/4\ge r^2/8$ or $A_Q\ge r^2/8$.
For the latter choose $\lambda$ with $P(1-e^{-\lambda g_{j,r}})\ge r^2$
for all small $r$. Independence and exponential Markov give
$$
 \Pr\{\min_j\sum_i g_{j,r}(X_i)\le nr^2/(2\lambda)\}
 \le J e^{-nr^2/2}.
$$
Thus outside this exception there is a fixed negative quadratic drift.
For dyadic outer radii $2^{k+1}M/\sqrt n$, the centered-term failure
probabilities sum to $O(1/M)$ by Markov, and the displayed exceptions
sum to $o_M(1)$. Consistency covers the exterior. Comparison with truth
gives $\sqrt n H=O_P(1)$.

On $r=M/\sqrt n$ the upper log Taylor expansion in the same proof now gives
$$
 \ell_n(Q)\le\langle Z_n,\sqrt n v_Q\rangle-n\|v_Q\|^2/2
 -\sum_i D_{Q,r}(X_i)+o_P(1).
$$
Indeed $\max_i |B(X_i)|=o_P(1)$ and $\sum_i B(X_i)^2=n\|v_Q\|^2+o_P(1)$
uniformly by the common envelope and the finite score LLN. Deterministic
dense trials give the matching lower bound $\|Z_n\|^2/2-o_P(1)$ at
the fit by finite nets on bounded score events. Completing the square
forces both the tangent error and the penalty sum to vanish in probability
on the window. For $nA_Q\ge\eta$ apply (1) with $\epsilon=\eta/M^2$.
For any $K$ choose finite $\lambda$ making the inner ratios at least
$K$ eventually. The probability of any such trial with penalty sum
$\le 1/\lambda$ is at most $J\exp(1-KM^2)$. Send $K$ to infinity at
fixed $M$, then remove the window. This proves the claim. The second
use of (1) explains why a single fixed multiple of $r^2$ in the
probability of a hit can be insufficient.

## One edge calculation

Suppose the upper density on $y>0$ is $c f_a$, where $f_a$ is a
regular sharp face through $f_{a_0}=p$ with positive continuous edge
height. Suppose the sharp face supplies reach, and uniformly on $B_r$
$$
 |a-a_0|=O(r),\quad 0\le t=O(r^2),\quad
 c=1+O(t),\quad c\le1+o(r^2),\quad L=Q(S^c)=O(t).
$$
Use the ordinary second-order $L^2$ Taylor envelope for the sharp roots
and their upper-class complexity. Then
$A_Q\le C t+O(r^4)$ by approximating the chord by the sharp tangent,
since $\int_S(\sqrt{c f_a}-\sqrt q)^2\le c-1+L$.
Hence $A_Q\ge\epsilon r^2$ forces $t\ge c_\epsilon r^2$.
It suffices that for each finite $B>0$
$$
 \inf_{0<y\le Bt}\log(c f_a(y)/q(y))\ge d_B>0
$$
uniformly for nearby $a$ and small positive $t$. Indeed on
$0<y\le Bc_\epsilon r^2$ all these trials incur the loss. Use the
common minorant with value $\min(1,d_{y/(c_\epsilon r^2)})$ when
the bounds hold for all $B$ simultaneously and decrease with $B$.
More generally take the supremum of the bounds for positive integer
$B$ whose smallness conditions hold at radius $r$, with the corresponding
interval indicators. This is one measurable minorant and passes the
second check in (1).

### Three main-table records

Use the coordinates of [the continuous screen](ur-continuous.md).
For 500 and 703 (Burr and inverse Burr), the sharp law is exponential,
$t$ is inverse power and the log loss is
$(1+at)\log(1+e^{-y/t})$. For 548 (exponentiated Weibull) the loss
is at least $\log((e^s-1)/s)$ with $s=e^{-y/t}$. Both costs are
bounded below by a positive constant on every strip above. Here $c=1$.
Leakage is $1-2^{-at}$ and $1-(1-e^{-1})^{at}$ respectively. Thus on
$B_r$, $at=O(r^2)$ and $H(Q,f_a)^2\le2L$ by domination. Exponential
survival at one gives the claimed rate and width bounds. The sharp
exponential likelihood dominates and its supremum is approached as
$t\downarrow0$. Its strictly concave objective localizes the rate.
For any $t$ bounded away from zero a positive sample fraction near
the edge incurs a fixed loss, giving consistency of near fits. This
proves the critical result even for ordinary near fits approaching the
closure supremum. The strict (UR) exclusions in the screen still hold.

### A fourth slice outside the main table

For [power generalized Weibull with scale held](../../law-closure/beta.md#held-scale-at-conditional-weibull-truth)
use $y=\log(X/A)$, $a=BC$, $t=1/B$ in that note's coordinates. On $y>0$
the sharp law has density $a e^{ay+1-e^{ay}}$, the log loss is at least
$\log(1+e^{-y/t})$, and $L=1-\exp(1-2^{at})$. The same distance
argument uses survival $\exp(1-e^a)$ at one. The sharp log objective
is strictly concave with unique population optimum, giving near-fit
consistency by comparing its values at two fixed neighbors of truth.
The root derivatives up to order two have a common square-integrable
bound by double exponential decay on compact positive rate intervals.
The class is VC-subgraph by definability in the real exponential field.
The all-free record 825 remains outside the application because its
endpoint can move inward.

## A sharp split for additive measurement noise

Let $X=Y+\tau Z$ with $Y$ exponential of rate $a$ independent of
nondegenerate **centered** $Z$. Assume $E e^{s_*|Z|}<\infty$ for some
$s_*>0$. Fit ordinary likelihood over a compact positive rate interval
with $a_0$ interior and $0\le\tau\le T$, $0<T\max a<s_*$. Truth has
$\tau=0$. Write $s=a\tau$, $M(s)=E e^{sZ}$. Use the inclusive density
$$
 q(x)=a e^{-ax}E[e^{sZ}\mathbf1_{\tau Z\le x}].
$$
The Gaussian chord and gain conclusion for **every** near fit holds
exactly when $Z$ is unbounded above.

**Common facts.** On $S=(0,\infty)$ take $u^2=M(s)f_a$ with $f_a$
exponential. Then $M(s)=1+O(s^2)$ and
$L=E[(1-e^{sZ})\mathbf1_{Z<0}]=s E Z_-+O(s^2)$, $Z_-=\max(-Z,0)$.
As before $H^2(Q,f_a)=O(s)$, giving the ball bounds and affine log
upper functions. The coefficient one is necessary. Fix $a=a_0$, so
$H^2\asymp\tau$. The [shrinking-set test](ur-continuous.md#a-necessary-inequality-on-shrinking-sets)
on $(0,B\tau)$ gives $\rho E Z_-\ge\int_0^B\Pr(Z>z)\,dz$ by dominated
convergence after division by $a_0\tau$. Let $B\to\infty$.

On the compact box the likelihood attains a maximum by upper semicontinuity
(reverse Fatou in the formula, or the bounded conditional exponential
density). Measurable choices exist by Borel compact-section selection.
On positive observations the log is bounded above by a constant and
below by $-C(1+x)$ by keeping a bounded negative interval of noise with
positive probability. The expected criterion separates truth by KL,
leakage and rate identification. The compact Wald argument, taking
decreasing local suprema then a finite subcover and the strong law,
gives consistency for all near fits.

**Unbounded above.** For $0<x\le B\tau$ the log loss is bounded below
by $-\log(1-\Pr(Z>B)/M(s))>0$ for $B>0$, uniformly near zero for fixed
$B$. Apply the edge calculation. In particular $n\hat\tau=o_P(1)$ and
$\sqrt n(\hat a-a_0)\Rightarrow N(0,a_0^2)$ by the exponential tangent
and $H^2(Q,f_a)=O(\tau)$. Standard Gaussian noise gives the held-endpoint
EMG example. The [existing finer EMG analysis](../../law-closure/held.md#exponentially-modified-gaussian-at-translated-exponential-truth)
also derives the exact width and gain scales. The critical theorem
applies locally to any consistent near fit in the larger model.

**Bounded above.** Put $b=\operatorname{ess\,sup} Z>0$. For
$\tau\le X_{(1)}/b$ the likelihood at fixed rate is exactly the sharp
likelihood times $M(a\tau)^n$, strictly increasing by strict convexity
and centering. Thus every exact maximizer has
$\hat\tau\ge\min(T,X_{(1)}/b)$. Since $na_0 X_{(1)}$ is unit exponential,
$nL_{\widehat Q}$ cannot vanish. This rules out the Gaussian full chord
even for continuous uniform noise on $[-1,1]$. It does not by itself
rule out a Gaussian rate or Wilks gain separately.
