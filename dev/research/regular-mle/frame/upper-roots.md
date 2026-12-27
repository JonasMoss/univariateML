# Upper square roots for ordinary maximum likelihood

Paper result at a fixed truth. The analytic test is equivalent to
[(U+H)](intrinsic-plus.md) when the constants may vary. The statistical
theorem lets us verify complexity on the upper functions alone. This
extension has not been formalized in Lean.

## Application theorem

Observe IID data from $P=p\,d\mu$. Fit a family containing truth, with
specified nonnegative finite density versions of integral one. Put
$S=\{p>0\}$, $H(P,Q)=\|\sqrt q-\sqrt p\|_2$, $B_r=\{Q:H(P,Q)\le r\}$
and $L_Q=Q(S^c)$. Norms without a measure refer to $L^2(\mu)$.
Use a finite-dimensional linear space $T$ supported on $S$, perpendicular
to $\sqrt p$, with representatives fixed by an orthonormal basis.
Use the [same measurability conventions](intrinsic-plus.md#setup) for
the upper functions and their empirical classes as for the original
experiment. All comparisons of versions are simultaneous on a common
full set for each radius.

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

**Reach and fit.** Write $d_Q=2(\sqrt q-\sqrt p)$. For each $v$ in a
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
The same cone specialization as in [the intrinsic theorem](intrinsic-plus.md#conclusion)
uses full-chord reach in a closed convex cone and asymptotic containment
of projected directions in it. The upper functions never become trials.

## Two geometric facts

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

## Exact relation to clipping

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

## Proof of the statistical assertion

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
The [entropy integral](submodel.md#3-why-the-application-checks-suffice)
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
by (4) and $E\|Z_n\|^2=\dim T$. Dyadic peeling as in the
[rate proof](intrinsic-plus.md#rate) gives $\sqrt n H=O_P(1)$ at the fit.
On $r=M/\sqrt n$, $\sum_i W_r(X_i)^2=o_P(1)$, so the score LLN and
square-integrable score tail bound give uniformly
$\sum_i B_Q(X_i)^2=n\|v_Q\|^2+o_P(1)$ and
$\max_i|B_Q(X_i)|=o_P(1)$. Taylor expansion of the upper log yields
$$
 \ell_n(Q)\le
 \langle Z_n,\sqrt n v_Q\rangle-\tfrac12 n\|v_Q\|^2
 -\delta n A_Q+o_P(1).
$$
The [lower trials and projection argument](intrinsic-plus.md#matching-lower-trials-and-selection)
use only actual full-chord reach and this bound. They force
$nA_{\widehat Q_n}=o_P(1)$ and the stated limit. There is no need to
estimate the empirical process of the difference between true and upper
densities.

## Stress tests

### An infinite-VC family with two-valued upper functions

Take a fair sign $Y$ independent of uniform $U$ on $[0,1]$, using their
joint law as the reference and truth. For $|t|\le .01$ let $B$ run
over finite unions of open intervals inside $(0,1)$ with disjoint closures
and total length $|t|^3$. Use $B=\varnothing$ at zero. Fit
$$
 q_{t,B}(Y,U)=\frac{(1+tY)\mathbf1_{U\notin B}}{1-|t|^3}.
$$
The index is a countable union of Borel sets of endpoints. At every
fixed nonzero $t$, any finite list of distinct interior points at sign
$+1$ can be labeled by tiny intervals covering the chosen subset and
padding to the required length away from all points. This shatters
arbitrarily large sets using thresholds halfway to the nonzero root.
In particular every Hellinger ball has infinite VC dimension.

Just forget the holes and use
$$
 u_{t,B}=\sqrt{(1+tY)/(1-|t|^3)},\qquad w=tY,\qquad T=\mathrm{span}(Y).
$$
Indeed $H^2=2-2\sqrt{1-|t|^3}\,P\sqrt{1+tY}=t^2/4+O(|t|^3)$,
and $t$ is identified by the sign marginal. Thus $|t|=O(r)$ on $B_r$.
The upper root error is uniformly $O(r^2)$, and the excess mass is
$|t|^3/(1-|t|^3)=O(r^3)$. The upper functions depend on just a sign.
The $L^2$ error from removing the holes in the root is $O(|t|^{3/2})$,
so $t=v/\sqrt n$ gives full reach in direction $vY$.

For each sample the holes can avoid all data. The actual profile gain
is exactly $\sum_i\log(1+tY_i)-n\log(1-|t|^3)$, continuous on a
compact interval. An avoiding choice can be made measurably, for example
by taking centered open intervals of fraction $|t|^3$ in every positive
gap of the sorted sample including endpoints. Since
$\log(1+tY)\le tY-0.49t^2$ and $-\log(1-|t|^3)\le0.011t^2$
on this domain, comparison to zero gives the required localization.
These fits have the ordinary Gaussian chord and Wilks limits.

**Why the choice of upper functions matters.** Even the earlier
uniform absolute process test for the canonical clipping fails here.
Fix any admissible (U+H) envelope at small radius $r$. Put
$v_{t,B}=\beta_t Y$. Off the holes $D_{t,B}=-t^2/4+O(|t|^3)$
uniformly by expanding the root and using
$\beta_t=2\sqrt{1-|t|^3}\,P[Y\sqrt{1+tY}]=t+O(t^3)$.
On the holes $D_{t,B}=-2-\beta_tY$. Hence $A_{t,B}=O(|t|^3)$.
At $t=r$ the filling budget forces $W_r\ge r^2/8$ on a set of
probability $1-o(1)$, since each failure there costs at least a
constant times $r^2$. Now fix $t=r/4$. A set of holes covering every
sample point and one avoiding them all are both feasible. The two
clipped residuals $\max(D,-W_r)$ differ in the same direction on the
sample, by at least a constant times $r^2$ wherever $W_r\ge r^2/8$.
Their population means differ by only $O(r^3)$ since the difference is
bounded and supported on the union of the two hole sets. For fixed small
$r$ the LLN for the envelope threshold event shows that the supremum
of the absolute centered process grows at least as $c\sqrt n r^2$
with probability tending to one. Thus the new complexity option strictly
extends that particular process test. The [earlier deletion shortcut](one-sided.md#a-shortcut-for-normalized-likelihoods)
also handles this example.

### Can the whole leaked mass be used?

The [critical theorem](critical.md) allows this with an extra check on the observed loss. Without it the answer is no. In the [free interval construction](intrinsic-plus.md#a-sharp-threshold-for-spending-normal-energy),
the square of the obvious upper root on $S$ is
$(1+tY)(1-\lambda ct^2)/(1-ct^2)$ on the added branch. Thus
$$
 L_Q=\lambda ct^2,\qquad
 b_Q=ct^2\frac{1-\lambda ct^2}{1-ct^2},\qquad b_Q/L_Q\to1/\lambda .
$$
At $\lambda=1$ this upper density is already normalized. The irregular
trial may tie the clean MLE exactly while retaining an off-support
component of order $n^{-1/2}$ in the root. Hence $m\le1+o(r^2)$ alone
fails with changing support. This is why $\rho<1$ matters.

### Can the coefficient conversion be improved?

For $0<\rho<1$, fix $L=ct^2$ with small fixed $c>0$. Keep the clean
sign family and add a branch with an atom of mass $L$ off the true
support. On $S$ use
$$
 q=(1+tY)\frac{1-L}{1-\rho L}\mathbf1_{U\notin J},
$$
where $J$ is any open interval of length $\rho L$ in $[0,1]$.
The upper root that ignores the deletion has excess mass
$\rho L(1-L)/(1-\rho L)\le\rho L$, and uniform tangent error
$O(t^2)$. Here $H\asymp |t|$,
$D_Q=-2+O(|t|)$ on $J$ and $O(t^2)$ elsewhere, so
$A_Q=(1+\rho)L+o(t^2)$. For $t$ a fixed small multiple of $r$, averaging
over interval starts gives some $J$ with
$P(W_r\mathbf1_J)\le \rho L PW_r/(1-\rho L)=o(t^2)$.
Thus every common envelope incurs filling cost at least
$2\rho L-o(t^2)$ for some trial. The conversion
$\alpha=2\rho/(1+\rho)$ is sharp. This is a statement about the
analytic criteria, independent of the choice of estimator.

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
