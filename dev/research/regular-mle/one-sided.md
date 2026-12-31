# One-sided bounds and mass outside the support

Ordinary likelihood needs only upper control of random trials and exact control of a few fixed
trials. A density may drop deeply at a data-dependent place, and it may put mass where truth
puts none, provided this mass is paid for. All results here are written proofs. None is
formalized in Lean. The notation is that of [the two-sided theorem](theorems.md#2-two-sided-theorem-on-hellinger-balls).

## Setup

Let $X_1,\ldots,X_n$ be IID from $P=p\,d\mu$. The model contains truth
and consists of specified finite nonnegative density versions of integral
one. On $S=\{p>0\}$ define $\ell_n(Q)=\sum_i\log(q(X_i)/p(X_i))$
with $\log0=-\infty$. Use outer bounds for suprema and a measurable
fit and fitted chord. For the empirical arguments assume the indicated
suprema on single and paired samples are measurable after completion,
for example by joint Borel versions with a standard Borel index and data,
or countable pointwise approximation of each indexed class. No parameter chart or continuity of the index is needed. Simultaneous bounds use one common full set at
each radius. Separate almost-sure identities do not suffice for a
data-dependent trial.

Use $L^2(\mu)$ for root geometry, with norm $\|\cdot\|$. Fix a
finite-dimensional linear space $T$ supported on $S$ and perpendicular
to $\sqrt p$. Write
$$
 d_Q=2(\sqrt q-\sqrt p),\quad H(P,Q)=\|d_Q\|/2,\quad
 B_r=\{Q:H(P,Q)\le r\},\quad v_Q=\Pi_T d_Q,\quad R_Q=d_Q-v_Q.
$$
On $S$ put $s_u=u/\sqrt p$ for $u\in T$, $D_Q=R_Q/\sqrt p$ and
$a_Q=d_Q/\sqrt p=s_{v_Q}+D_Q$. Set quotients to zero elsewhere.
Fix common representatives by choosing one orthonormal basis of $T$.
Define the normal energy
$$
 A_Q=\tfrac14\|R_Q\|^2=\tfrac14 P D_Q^2+Q(S^c)
     =H^2(P,Q)-\tfrac14\|v_Q\|^2.
$$
Here $Pg=\int g\,dP$. In particular $Pa_Q=-H^2(P,Q)$.

## The theorem

### Upper square roots

For every sufficiently small $r$, find nonnegative functions $u_{Q,r}$
on $S$ for $Q\in B_r$, tangent vectors $w_{Q,r}\in T$, and one measurable
$F_r\ge0$ on $S$. With one fixed $0\le\rho<1$, check
$$
 \boxed{\begin{aligned}
 \sqrt q &\le u_{Q,r} &&\text{on } S,\\
 |2(u_{Q,r}-\sqrt p)-w_{Q,r}|&\le F_r,
       &&\|F_r\|_2=o(r),\\
 \int_S(u_{Q,r}^2-q)\,d\mu &\le \rho L_Q+o(r^2).
 \end{aligned}} \tag{UR}
$$
The little-oh is uniform over the ball. The functions may depend on
radius. No bound on $w_{Q,r}$ or calculation of orthogonal projection
is needed to check (UR). The last line is equivalently
$$
 m_{Q,r}:=\int_S u_{Q,r}^2\,d\mu
 \le 1-(1-\rho)L_Q+o(r^2).
$$
For common support just check $m_{Q,r}\le1+o(r^2)$. In general
$u_{Q,r}^2$ is **unnormalized**. The zero extension off $S$ is for
bookkeeping only. No domination is required on $S^c$.

**Complexity.** Assume the upper functions at each radius are VC-subgraph
with dimension bounded independently of the radius. Alternatively use
the process bound (4) below. No VC hypothesis on the fitted densities.

**Reach and fit.** For each $v$ in a
countable dense subset of $T$ there are actual model trials $Q_{n,v}$
with $\sqrt n d_{Q_{n,v}}\to v$ in $L^2(\mu)$ along the full sequence.
Include truth for zero. Assume a measurable Hellinger-consistent fit with
measurable chord, feasible with probability tending to one and within
$o_P(1)$ of the ordinary supremum of **total** log likelihood. Capture
in one sufficiently small fixed ball and separate comparisons with the
listed trials suffice. Existence and measurable selection are separate.

**Conclusion.** Put $\ell_n(Q)=\sum_i\log(q(X_i)/p(X_i))$, allowing
$\log0=-\infty$. For $v\in T$ define
$\langle Z_n,v\rangle=n^{-1/2}\sum_i v(X_i)/\sqrt{p(X_i)}$.
Then $Z_n$ converges to standard Gaussian on $T$ and
$$
 \sqrt n d_{\widehat Q_n}=Z_n+o_P(1),\qquad
 2\ell_n(\widehat Q_n)=4nH^2(P,\widehat Q_n)+o_P(1)
 =\|Z_n\|^2+o_P(1).
$$
The upper functions never become trials.

Moreover, for each fixed $M$ and uniformly on $B_{M/\sqrt n}$,
$$
 \ell_n(Q)\le\langle Z_n,\sqrt n\,v_Q\rangle-\tfrac12n\|v_Q\|^2-\delta nA_Q+o_P(1),\qquad
 \delta=\frac{1-\rho}{1+\rho}.
$$
In particular $n\widehat Q_n(S^c)=o_P(1)$, although no uniform leakage bound was assumed.

**Cone version.** Replace $T$ in the reach requirement by a closed convex cone $C\subseteq T$
containing zero and assume $\sup_{0<H(P,Q)\le r}\operatorname{dist}(v_Q,C)/H(P,Q)\to0$. Then
$\Pi_CZ_n$ replaces $Z_n$ in the chord and gain. The score process stays standard Gaussian on $T$.

### The critical case

Allow $\rho=1$. Then $m\le1+o(r^2)$ is all that the mass condition says, and a further test on the
likelihood that the upper root gives away is needed. Keep the other assumptions and write
$$
 G_{Q,r}(x)=(1-m)_++\log(u(x)^2/q(x)).
$$

Take the log penalty to be zero at $0/0$ and infinity at a positive
numerator over zero. A zero upper likelihood already rules out the trial.

**Extra test.** For each $\epsilon>0$, use a fixed finite number $J$
of measurable nonnegative functions $g_{j,r}$ on $S$, allowed to depend
on $\epsilon$. Each $Q\in B_r$ with $A_Q\ge\epsilon r^2$ must satisfy
$G_{Q,r}\ge g_{j,r}$ for some $j$, simultaneously off one null set. Require
$$
 \boxed{\lim_{\lambda\to\infty}\liminf_{r\downarrow0}
 \min_{j\le J}\frac{P(1-e^{-\lambda g_{j,r}})}{r^2}=\infty.} \tag{K}
$$
Vacuous cases can use a constant one. Two easy sufficient checks are

* $g_{j,r}\ge c_\epsilon r^2$ everywhere, or
* for every finite $K>0$, $g_{j,r}\ge c_{\epsilon,K}>0$ on a set
  of probability at least $Kr^2$ for all sufficiently small $r$.

In the second check first fix $K$, then take $\lambda$ large.

For $\rho<1$ the first check holds automatically, since $m\le1-\delta A_Q+o(r^2)$. Thus the
strict theorem is the case in which the extra test is free. Different $j$ can use different checks.

**Conclusion.** The same Gaussian chord and likelihood conclusions hold.
With $Z_n$ the standard tangent score sum of the original theorem,
$$
 \sqrt n\,d_{\widehat Q}=Z_n+o_P(1),\qquad
 2\ell_n(\widehat Q)=4nH^2(P,\widehat Q)+o_P(1)=\|Z_n\|^2+o_P(1).
$$
In particular $nA_{\widehat Q}=o_P(1)$ and $n\widehat Q(S^c)=o_P(1)$.
The statement concerns measurable fits within $o_P(1)$ total log loss.
It gives no exact selection rule.

## Proof

### Two geometric facts

Suppress $r$ on individual objects. Extend $u$ by zero and put
$v_Q=\Pi_T d_Q$, $A_Q=\|d_Q-v_Q\|^2/4$ and
$\Delta=\mathbf1_S(u-\sqrt q)$. Let $b_Q=\int_S(u^2-q)\,d\mu$.

**The unspecified tangent is automatically correct.** Positivity gives
$\|\Delta\|^2\le b_Q=O(r^2)$ since $L_Q\le H^2(P,Q)$.
Also $\langle\sqrt p,\Delta\rangle\le
\langle\sqrt q,\Delta\rangle+r\|\Delta\|=O(r^2)$.
For each fixed $e\in T$, split $S$ at $|e|\le K\sqrt p$. Thus
$$
 |\langle e,\Delta\rangle|\le K O(r^2)+
 \|e\mathbf1_{\{|e|>K\sqrt p\}}\|_2 O(r)=o(r)
$$
by taking $r\downarrow0$ before $K\to\infty$. Finite dimension gives
$\|\Pi_T\Delta\|=o(r)$ uniformly. Project the second line of (UR) to get
$$
 \|w_{Q,r}-v_Q\|=o(r). \tag{1}
$$
In particular $\|w_{Q,r}\|=O(r)$. The envelope remains $o(r)$ if we
replace $w$ by $v_Q$, by adding $o(r)(\sum_j e_j^2)^{1/2}$ for the fixed
orthonormal basis. This step uses the order $u\ge\sqrt q$.

**Mass controls normal energy.** Since the tangent distance is minimal,
$$
 A_Q\le\|\sqrt q-\sqrt p-w/2\|^2
 \le L_Q+\|\Delta\|^2+o(r^2)
 \le(1+\rho)L_Q+o(r^2).
$$
Consequently
$$
 m_{Q,r}\le1-\delta A_Q+o(r^2),\qquad
 \delta=\frac{1-\rho}{1+\rho}>0. \tag{2}
$$
If a better coefficient is available directly, use it. In particular
$\rho=0$ gives $\delta=1$.

### Process bound, rate and upper expansion

Use $s_v=v/\sqrt p$ on $S$. For the new upper family put
$E_Q=B_Q-s_{v_Q}$, $|E_Q|\le F'_r/\sqrt p=:W_r$.
The process bound is
$$
 \sup_n E^*\sup_{Q\in B_r}|\sqrt n(P_n-P)E_Q|=o(r). \tag{4}
$$
To see this from VC, let $J_r=2r(\sum_j s_{e_j}^2)^{1/2}+W_r$.
It envelopes $B_Q$ and $s_{v_Q}$ and $\|J_r\|_{P,2}=O(r)$.
The positive rescaling and translation defining $B_Q$ preserve VC-subgraph.
Combine its empirical covering bound with the finite-dimensional score net.
The [entropy integral](theorems.md#1-setup)
up to empirical radius $\|W_r\|_{P_n,2}$ gives an upper bound
$C\sqrt{\|J_r\|_{P,2}\|W_r\|_{P,2}}=o(r)$. One can always add the
zero function for chaining.

The likelihood argument now uses just
$$
 \ell_n(Q)\le\sum_i 2\log(1+B_Q(X_i)/2),\qquad
 PB_Q=m_{Q,r}-1-PB_Q^2/4
 \le-\delta A_Q-\|v_Q\|^2/4+o(r^2).
$$
On $r/2<H\le r$ use $2\log(1+B_Q/2)\le B_Q$. The drift is at most
$-\delta nr^2/4+n\,o(r^2)$ since $H^2=A_Q+\|v_Q\|^2/4$.
The stochastic upper term has expected magnitude $O(\sqrt n r)$
by (4) and $E\|Z_n\|^2=\dim T$. By Markov the chance that it offsets half the drift is $O(1/(\sqrt n r))$. Summing over
dyadic shells from $M/\sqrt n$ to the capture radius costs $O(1/M)$. Comparison with truth gives
$\sqrt n H=O_P(1)$ at the fit.
On $r=M/\sqrt n$, $\sum_i W_r(X_i)^2=o_P(1)$, so the score LLN and
square-integrable score tail bound give uniformly
$\sum_i B_Q(X_i)^2=n\|v_Q\|^2+o_P(1)$ and
$\max_i|B_Q(X_i)|=o_P(1)$. Taylor expansion of the upper log yields
$$
 \ell_n(Q)\le
 \langle Z_n,\sqrt n v_Q\rangle-\tfrac12 n\|v_Q\|^2
 -\delta n A_Q+o_P(1). \tag{5}
$$
The [lower trials and projection argument](#lower-trials-and-selection)
use only actual full-chord reach and this bound. They force
$nA_{\widehat Q_n}=o_P(1)$ and the stated limit. There is no need to
estimate the empirical process of the difference between true and upper
densities.

### Lower trials and selection

For each reaching sequence, $\sqrt n a_{Q_{n,u}}\to s_u$ in $L^2(P)$
and $nH^2(P,Q_{n,u})\to\|u\|^2/4$. Thus the centered sum of the
difference from $s_u/\sqrt n$ is $o_P(1)$, as is the sum of squared
differences by Markov. The maximum individual increment tends to zero
in probability by the score tail bound. The exact mean identity, score
LLN and log expansion give
$$
 \ell_n(Q_{n,u})=\langle Z_n,u\rangle-\|u\|^2/2+o_P(1).
$$
This argument uses full-chord reach. Projected reach alone does not
control the mean.

Put $z_n=\Pi_C Z_n$, taking $C=T$ in the linear case, and
$F_n(w)=\langle Z_n,w\rangle-\|w\|^2/2$. A finite dense mesh on a
sufficiently large bounded part of $C$ approximates $F_n(z_n)$ uniformly
when $\|Z_n\|$ is bounded, by local Lipschitz continuity. Comparison to
the mesh gives $\ell_n(\widehat Q_n)\ge F_n(z_n)-o_P(1)$.
By the rate and cone condition $w_n=\sqrt n v_{\widehat Q_n}$ is tight
and $w_n-\Pi_C w_n=o_P(1)$. For $w\in C$ the projection inequality gives
$F_n(w)\le F_n(z_n)-\|w-z_n\|^2/2$. Applying (5) yields
$$
 \tfrac12\|\Pi_C w_n-z_n\|^2+\delta nA_{\widehat Q_n}=o_P(1).
$$
Thus the full normal component vanishes at root-$n$ scale. Use
$F_n(z_n)=\|z_n\|^2/2$ and $4H^2=\|v_Q\|^2+4A_Q$ for the gain.

**Reach is necessary for this chord limit.** For any $u\in C$ every open
ball about $u$ has positive probability under $\Pi_C Z$ by continuity
of projection and full Gaussian support. Weak convergence and the open-set
bound force the scaled model to meet this ball for every sufficiently
large $n$. Diagonalize over shrinking balls. This gives full-sequence
reach, without requiring measurable selection of the deterministic trials.

### Proof of the critical case

Write $B=2(u/\sqrt p-1)$ on $S$. The proof of (1) uses only
$\int_S(u^2-q)=O(r^2)$. Thus $B=v_Q/\sqrt p+E$ with a common
$o(r)$ envelope in $L^2(P)$ for $E$, and the centered process bound
(4) still applies. Since $PB=m-1-PB^2/4$, subtracting the actual
log loss from the upper log bound gives uniformly
$$
 \ell_n(Q)\le n(P_n-P)B-n\|v_Q\|^2/4
              -\sum_i G_{Q,r}(X_i)+n\,o(r^2).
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
 -\sum_i G_{Q,r}(X_i)+o_P(1).
$$
Indeed $\max_i |B(X_i)|=o_P(1)$ and $\sum_i B(X_i)^2=n\|v_Q\|^2+o_P(1)$
uniformly by the common envelope and the finite score LLN. Deterministic
dense trials give the matching lower bound $\|Z_n\|^2/2-o_P(1)$ at
the fit by finite nets on bounded score events. Completing the square
forces both the tangent error and the penalty sum to vanish in probability
on the window. For $nA_Q\ge\eta$ apply (K) with $\epsilon=\eta/M^2$.
For any $K$ choose finite $\lambda$ making the inner ratios at least
$K$ eventually. The probability of any such trial with penalty sum
$\le 1/\lambda$ is at most $J\exp(1-KM^2)$. Send $K$ to infinity at
fixed $M$, then remove the window. This proves the claim. The second
use of (K) explains why a single fixed multiple of $r^2$ in the
probability of a hit can be insufficient.

## Clipping gives an equivalent test

An older form of the condition fills dips instead of naming an upper root. Put
$a_Q=d_Q/\sqrt p=s_{v_Q}+D_Q$ on $S$.

For some fixed $0\le\alpha<1$ and all sufficiently small $r$, require
a measurable $W_r\ge0$ satisfying
$$
 \boxed{\begin{aligned}
 PW_r^2&=o(r^2),\\
 D_Q&\le W_r\quad(Q\in B_r),\\
 P(-W_r-D_Q)_+&\le \alpha A_Q+o(r^2)\quad(Q\in B_r).
 \end{aligned}} \tag{U+H}
$$

The last error is uniform over the ball.

For a chosen $u$ satisfying the tangent bound with $v_Q$, define on $S$
$$
 a_Q=2(\sqrt{q/p}-1),\qquad B_Q=2(u/\sqrt p-1),\qquad
 e_Q=P(B_Q-a_Q).
$$
Here $Pg=\int g\,dP$. We have $Pa_Q=-H^2(P,Q)$ and
$PB_Q^2=\|v_Q\|^2+o(r^2)$ uniformly. Expanding the mass gives the key
identity
$$
 \boxed{m_{Q,r}=1+PB_Q+PB_Q^2/4=1-A_Q+e_Q+o(r^2).} \tag{3}
$$
Thus the version of (UR) using (2) directly with $0<\delta\le1$ is
equivalent at the **same coefficient** to the analytic part of (U+H)
with $\alpha=1-\delta$.

* From (U+H) use $D_Q=a_Q-v_Q/\sqrt p$ and
  $B_Q=v_Q/\sqrt p+\max(D_Q,-W_r)$.
  Then $u=\sqrt p(1+B_Q/2)\ge\sqrt q$ on $S$,
  the tangent error is bounded by $\sqrt p W_r$ and
  $e_Q=P(-W_r-D_Q)_+$. Apply (3). Since $A_Q\ge L_Q$, (UR) follows
  with $\rho=\alpha$.
* Conversely use (1) and its enlarged envelope $F'_r$, put
  $W_r=F'_r/\sqrt p$ on $S$, and note
  $(-W_r-D_Q)_+\le B_Q-a_Q$. Use (3) and (2).
  Starting with the leakage check alone gives
  $\alpha=2\rho/(1+\rho)$, strictly less than one.

These are statements about existence of envelopes. The empirical check
is separate. An upper family obtained by clipping need not itself be VC.
The older VC argument for the originals still supplies the needed
process bound for that construction.

**VC of the original roots suffices for a clipped upper root.** Suppose the actual square roots
restricted to $S$ are VC-subgraph on one fixed ball. Then (U+H) with $0\le\alpha<1$ gives all
conclusions of the theorem with $\delta=1-\alpha$. For the clipped root, $B_Q-s_{v_Q}$ is
$T_{Q,r}=\max(D_Q,-W_r)$, so the process bound (4) is the following statement.

It is
$$
 \sup_n E^*\sup_{B_r}|\mathbb G_nT_{Q,r}|=o(r). \tag{4$'$}
$$
To deduce it from VC take $F=(\sum_j s_{e_j}^2)^{1/2}$ for the chosen
orthonormal basis. Then $PF^2=\dim T$, $|s_{v_Q}|\le2rF$, and
$J_r=2rF+W_r$ has norm $O(r)$ in $L^2(P)$. Floor $a_Q$ at $-J_r$.
The floored class is VC-subgraph with uniform dimension by a fixed
pointwise monotone transformation at each radius. Its envelope is $J_r$.
Subtract $s_{v_Q}$, then floor at $-W_r$. This gives exactly $T_{Q,r}$,
since $-J_r-s_{v_Q}\le-W_r$. The last floor is a contraction. Combining
the VC covering inequality with a finite-dimensional net for the score
gives covering numbers bounded by $(K/t)^V$ at scale
$t\|J_r\|_{L^2(M)}$, $0<t<1$, for every empirical law $M$ on the common
full set. A zero norm gives the zero class. Symmetrization and the
[conditional entropy integral](theorems.md#1-setup)
from zero up to empirical radius $\|W_r\|_{L^2(P_n)}$ bound the left
side of (4$'$) by a constant times
$\sqrt{\|J_r\|_{L^2(P)}\|W_r\|_{L^2(P)}}=o(r)$.

**Common support gains nothing from the allowance.** The two-sided condition (U-S) gives (U+H) with
$\alpha=0$ by taking the common absolute envelope.

For common support the weighted allowance does not enlarge the
unweighted class. Indeed put $e_{Q,r}=P(T_{Q,r}-D_Q)$. The filling variable $D^-_{Q,r}=(-W_r-D_Q)_+$
is at most $2+2rF$. On $2rF\le\delta$ one has
$(D^-_{Q,r})^2\le(2+\delta)D^-_{Q,r}$. On the complement its squared
expectation is $o(r^2)$ by the $F^2$ tail. Since $D_Q=T_{Q,r}-D^-_{Q,r}$,
Cauchy–Schwarz and $P D_Q^2\le4r^2$ give
$P D_Q^2\le(2+\delta)e_{Q,r}+o(r^2)$ uniformly. If
$\sup_{B_r}Q(S^c)=o(r^2)$, substitute $e_{Q,r}\le\alpha P D_Q^2/4+o(r^2)$
and absorb for small fixed $\delta$. Thus $e_{Q,r}=o(r^2)$.
The weighted extension earns its extra scope on changing supports.

## Charts

### A one-sided test in coordinates

Let $q_h$ be specified normalized density versions in an open neighborhood of zero in $\mathbb R^k$ with $q_0=p$.

On $S=\{p>0\}$ write
$$
 a_h=2(\sqrt{q_h/p}-1),\qquad R_h=a_h-h^\top s,\qquad
 I=Pss^\top\succ0,\quad s\in L^2(P)^k .
$$
Use standard Borel data, jointly Borel versions and outer probability
bounds as needed. Write $P g=\int g\,dP$. The score candidate $s$ need
not initially be defined by pointwise differentiation.

**One-sided test.** For every small $r>0$ find a measurable $W_r\ge0$ such that
$$
 \boxed{\quad PW_r^2=o(r^2),\qquad
 R_h\le W_r\ \ (\|h\|\le r),\qquad
 \sup_{\|h\|\le r}P(-W_r-R_h)_+=o(r^2).\quad} \tag{U+}
$$
The upper inequality holds simultaneously on one full $P$-measure set
for each radius. The last supremum is **outside** the integral.
One can put $W_r$ over both signs of a regular error and leave an
arbitrarily deep downward excursion below it. The cost of filling that
excursion is paid separately for each candidate.

Keep finite VC-subgraph dimension of the local roots on $S$ and
$Q_{tv}(S^c)=o(t^2)$ along a countable dense set of fixed directions $v$ as $t\downarrow0$.
Assume a measurable feasible fit up to events of vanishing probability with $o_P(1)$ total loss
against every competitor. Assume it is consistent, or that for one sufficiently small $b>0$ and some
$\eta>0$, with probability tending to one, $\sup_{\|h\|>b}L_n(h)\le-\eta$. Then
$$
 Z_n=n^{-1/2}\sum_i s(X_i)\Rightarrow N(0,I),\qquad
 \sqrt n\hat h_n=I^{-1}Z_n+o_P(1),\qquad
 2L_n(\hat h_n)=Z_n^\top I^{-1}Z_n+o_P(1).
$$
Capture in the fixed ball and separate comparisons to truth and each fixed dense trial $v/\sqrt n$
suffice.

#### Three ways to verify it

1. **The old radial test implies (U+).** Under pointwise differentiability
   and $|a_h|\le\|h\|F$ simultaneously, $PF^2<\infty$, take
   $W_r=\sup_{\|h\|\le r}|R_h|$. Dominated convergence applies to $W_r/r$.
   The supremum is universally measurable by projection, so take a
   measurable version on a common full set. The filling cost is zero.
2. **A moving exceptional set.** If $R_h=B_h-D_h$ with $D_h\ge0$,
   $P\sup_{\|h\|\le r}|B_h|^2=o(r^2)$ and $PD_h=o(\|h\|^2)$,
   use the common bound for $B_h$. In particular a bounded drop on a
   moving set of probability $o(\|h\|^2)$ costs little regardless of
   the probability of the union. All bounds are as $h\to0$ over the
   whole patch. For this decomposition one can check complexity just
   for $B_h$ if it satisfies the process estimate below, directly using
   $B_h$ as the upper approximation in the proof.
3. **A scalar clipping test.** Given pointwise differentiability and
   $\|\sup_{\|h\|\le r}(R_h)_+\|_2=o(r)$, it suffices to find $F\ge0$
   in $L^2(P)$ with $\sup_{\|h\|\le r}P(R_h^--rF)_+=o(r^2)$.
   Add $\sup_{\|h\|\le r}\min(R_h^-,rF)$ to the positive envelope.
   Its norm is $o(r)$ by dominated convergence. Here $R^- =(-R)_+$.

#### Deterministic trials and mean curvature

Put $T_{h,r}=\max(R_h,-W_r)$, $D_{h,r}=T_{h,r}-R_h$ and
$e_r=\sup_{\|h\|\le r}PD_{h,r}=o(r^2)$. Then $|T_{h,r}|\le W_r$.
In fact
$$
 \sup_{\|h\|\le r}P R_h^2=o(r^2). \tag{6}
$$
Indeed $0\le D_{h,r}\le2+r\|s\|$ since $a_h\ge-2$.
On $r\|s\|\le1$ use $D^2\le3D$ and on its complement use
$D^2\le9r^2\|s\|^2$. Integrability proves (6). In the alternative
decomposition of check 2, $PD_h=o(r^2)$ uniformly, and
$D_h\le2+r\|s\|+|B_h|$. Use $D_h^2\le 2D_h(2+r\|s\|)+B_h^2$
and Cauchy–Schwarz to obtain the same conclusion.

For $H^2=\int(\sqrt{q_h}-\sqrt p)^2d\mu$ the exact identities are
$$
 Pa_h=-H^2,\qquad H^2=Pa_h^2/4+Q_h(S^c).
$$
By (6), $Pa_h^2=h^\top I h+o(\|h\|^2)$, hence
$H^2\ge c\|h\|^2$ locally for some $c>0$. Along the good rays
$H^2=t^2v^\top I v/4+o(t^2)$. Divide $Pa_{tv}=-H^2$ by $t$ and
use (6) and density to obtain $Ps=0$.

For $h=v/\sqrt n$ on a good ray, $\sum_i R_h(X_i)^2=o_P(1)$ by
(6). Thus $\max_i |a_h(X_i)|=o_P(1)$ by the square-integrable score
tail bound, and $\sum_i a_h(X_i)^2=v^\top I v+o_P(1)$ by the LLN.
The centered residual sum has variance $o(1)$. Taylor expansion of
$2\log(1+a_h/2)$ gives
$L_n(v/\sqrt n)=v^\top Z_n-v^\top I v/2+o_P(1)$.

**Reduction to the intrinsic theorem.** Take $T=\{\sqrt p\,h^\top s:h\in\mathbb R^k\}$. By (6) and full rank $H(P,Q_h)\ge c\|h\|$ near zero, so $B_r$ uses $\|h\|\le r/c$ on the captured patch. Projecting the chart error changes the observed remainder by a tangent score with coefficients uniformly $o(r)$. Enlarge the envelope at $r/c$ by $o(r)F$, with $F$ the length of the basis score vector. This also bounds the new filling cost by the old one, so (U+H) holds with $\alpha=0$. In check 2 use the upper root $\sqrt p(1+(h^\top s+B_h)/2)$, with $a=a_h$ and $b=h^\top s+B_h$. Its excess mass over $q_h$ on $S$ is $P[D_h(1+(a+b)/4)]=o(r^2)$, by $PD_h=o(r^2)$, $PD_h^2=o(r^2)$ and Cauchy–Schwarz. Good rays give full-chord reach. The theorem gives the chord. Since $\|v_{Q_h}-\sqrt p\,h^\top s\|=o(\|h\|)$ and $I\succ0$, inverting gives the coordinates and the gain. If distant labels produce other nearby laws, verify them too or localize the fit to the patch first. $\square$

### A shortcut for normalized likelihoods

Suppose a regular comparison family $p_h$ with the same truth and support
$S$ satisfies (U+), the complexity check and the good-ray check above. Suppose simultaneously on $S$
$$
 q_h\le (1+\epsilon_h)p_h,\qquad 0\le\epsilon_h=o(\|h\|^2).
$$
Keep the exterior or consistency check for the actual fit and the
good-ray leakage condition for $q_h$. No complexity bound on $q_h$ is
required. Indeed the actual log gain is bounded by the comparison gain
plus $n\epsilon_h$. Shrink the rate neighborhood to absorb this into
the negative shell drift, and on root-$n$ balls it is $o(1)$. On each
good ray the $L^1$ distance of the densities is at most
$2(\epsilon_h+Q_h(S^c))=o(\|h\|^2)$ by integrating the positive part.
Thus the corresponding doubled roots differ by $o(\|h\|)$ in $L^2(\mu)$
and the fixed-trial expansions agree by the good-ray expansion above. This argument uses only
the comparison family's upper shell bounds, upper local expansion and
good-ray DQM.

In particular one can delete a fraction $0\le d_h(x)\le1$ from $p_h$ and
renormalize. If $m_h=\int d_h p_h\,d\mu=o(\|h\|^2)$, the multiplier is
$1/(1-m_h)$. The deleted sets can have arbitrarily complicated geometry.
For a radial comparison family the same conclusion follows from check 2.
Use the root of $p_h/(1-m_h)$ as the upper approximation. Its change
from the comparison root is a deterministic $o(\|h\|^2)$ multiplier,
so its residual still has a common $o(r)$ envelope in $L^2(P)$ and
satisfies the process bound (4) by the comparison estimate and the linear score bound.
The root filling cost is at most
$2(1-m_h)^{-1/2}\int d_h\sqrt{p p_h}\,d\mu$. By Cauchy–Schwarz the
integral is at most $m_h+\sqrt{m_h}H(P,P_h)=o(\|h\|^2)$.

The assumption allows leakage of order $\|h\|^2$ off the good rays, for which (UR) may hold only at $\rho=1$. The conclusion is therefore about the **parameter and the gain**. The argument does not control a chord component off $S$. The [tied interval family](counterexamples.md#a-sharp-threshold-for-spending-normal-energy) shows that such a component can survive at an exact maximizer.

## Random trials above, fixed trials exactly

Use the chart notation above, with $s$ the pointwise derivative of $a_h$ at zero on $S$.

Keep pointwise differentiability on $S$, $Ps=0$, $s\in L^2(P)$ and
$I\succ0$. Instead of (U+) and complexity assume the following two statements.

* For $R_h=a_h-h^\top s$ and some $r_0,C>0$,
  $E^*\sup_{\|h\|\le r}\mathbb G_nR_h\le Cr$ for $0<r\le r_0$
  and all sufficiently large $n$. For each fixed $M$,
  $\sqrt n\sup_{\|h\|\le M/\sqrt n}\mathbb G_nR_h=o_P(1)$.
  Both suprema include zero and need only upper fluctuations.
* For each $v$ in the dense set,
  $L_n(v/\sqrt n)=v^\top Z_n-v^\top I v/2+o_P(1)$.

Assume $\Pr(\|\hat h_n\|\le b,\ \hat h_n\in D)\to1$ for the feasible set $D$, which contains a ball about zero, and comparison with each of these fixed competitors, including truth, up to $o_P(1)$ separately. Exterior separation in total log likelihood gives this capture. Then $\sqrt n\,\hat h_n=I^{-1}Z_n+o_P(1)$ and $2L_n(\hat h_n)=Z_n^\top I^{-1}Z_n+o_P(1)$.

### Upper curvature without uniform DQM

Write $H^2=\int(\sqrt{q_h}-\sqrt p)^2d\mu$ and
$k(u)=u-2\log(1+u/2)$ on $u\ge-2$, with $k(-2)=+\infty$.
Normalization gives $Pa_h=-H^2$ and
$$
 L_n(h)=\sqrt n\,h^\top Z_n+\sqrt n\,\mathbb G_nR_h
           -nH^2-nP_n k(a_h).
$$
Both penalties are nonnegative. Each supplies a quarter of the information.
For every $\epsilon>0$ there is a fixed $b_\epsilon>0$ such that, with
probability tending to one, simultaneously for $\|h\|\le b_\epsilon$,
$$
 H^2+P_n k(a_h)\ge \tfrac12 h^\top I h-\epsilon\|h\|^2. \tag{7}
$$
Indeed $H^2\ge Pa_h^2/4$ and $k(u)/u^2\to1/4$. Choose $T$ so that
$P[\|s\|^2;\|s\|>T]$ is small. For fixed $\gamma>0$ take the set where
$\|s\|\le T$ and $|R_h|\le\gamma\|h\|$ for every $0<\|h\|\le b_\epsilon$.
By pointwise differentiability its omitted score second moment can be
made arbitrarily small by first taking $T$ large and then the radius small.
These uniform sets are universally measurable by projection. On this set
$a_h^2\ge(h^\top s)^2-2T\gamma\|h\|^2$ and
$k(a_h)\ge(1/4-\gamma)a_h^2$ after shrinking the radius. Discard the
complement in both nonnegative integrals. Apply the LLN to the finitely
many truncated score products. Taking $\gamma$ sufficiently small after
$T$ proves (7).

### Rate and maximization

Take $\epsilon=\lambda_{\min}(I)/4$ in (7) and fix
$b\le\min(b_\epsilon,r_0/2)$ inside the feasible ball. On the shell
$r/2<\|h\|\le r$ intersected with this ball, the penalty is at least
$c n r^2$ for some $c>0$. The expected supremum of the two stochastic
terms is at most $C'\sqrt n r$ by Cauchy–Schwarz and the first process
bound. Since the bound over the entire radius-$r$ ball includes zero,
Markov bounds the chance of offsetting half the penalty by
$O(1/(\sqrt n r))$. Sum for $r=2^{j+1}M/\sqrt n$, $j\ge0$, through the
first shell covering $b$. The sum is $O(1/M)$. Comparison to truth and
capture give $\sqrt n\hat h_n=O_P(1)$.

On every fixed bounded set of $u$, reapply (7) with arbitrarily small
$\epsilon$ and use the second process bound. Uniformly there,
$$
 L_n(u/\sqrt n)\le Q_n(u)+o_P(1),\qquad
 Q_n(u)=u^\top Z_n-u^\top Iu/2 .
$$
The maximum of $Q_n$ is at $u_n^*=I^{-1}Z_n=O_P(1)$. A finite mesh
from the dense set in a sufficiently large fixed ball approximates this
maximum within $\|I\|$ times half the squared mesh size. The finitely many
fixed comparisons and expansions give the corresponding lower bound at
the fit. Send the mesh size to zero and ball radius to infinity.
Since $Q_n(u_n^*)-Q_n(u)=\|I^{1/2}(u-u_n^*)\|^2/2$, the parameter
and gain conclusions follow.

## Practical rule

On common support, try an ordinary smooth comparison density $p^*_Q$
and a scalar $c_Q$ such that $q\le c_Q p^*_Q$ simultaneously, with
$c_Q\le1+o(r^2)$ on $B_r$. Use $u=\sqrt{c_Qp^*_Q}$. On changing
support, if the comparison density integrates to one on $S$, replace
the scalar bound by $c_Q\le1-\delta L_Q+o(r^2)$ for a fixed
$0<\delta\le1$. In both cases still check the tangent envelope and
complexity for the chosen upper class, and reach and localization for
the actual model. Normalizing the upper functions without retaining
their mass factor can destroy the comparison.
