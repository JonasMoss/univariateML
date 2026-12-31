# Regular likelihood from first derivatives at quantiles

A written theorem for ordinary maximum likelihood, its fitted square root and its gain at one truth.
Scores are controlled in the quantile coordinate, so the support may move. The
[FKML proof](../fkml/asymptotics.md) has stronger pathwise and second-derivative statements for that family.

## Quantile theorem

Let $h$ vary locally in a closed convex cone $C\subseteq\mathbb R^k$
spanning the free coordinates, intersected with a small ball about truth
$0$. Use Euclidean coordinates after dropping held values. Let $Q_h(u)$
be strictly increasing quantiles for $0<u<1$ with $Q'_h>0$. Assume
continuous $Q,Q',Q'',\nabla_h Q,\nabla_h Q'$ there with commuting mixed
derivatives, using local smooth extensions at parameter faces for each
interior probability. Use $p_h(Q_h(u))=1/Q'_h(u)$, zero off the closed
support, with specified finite nonnegative versions at endpoints. Write
$P=P_0$, $d(u)=\min(u,1-u)$ and
$$
 W_h(u)=\frac{\nabla_h Q_h(u)}{Q'_h(u)},\qquad S_h(u)=-W'_h(u).
$$
Here primes are probability derivatives. Check these three conditions.

1. **Edge and score.** $W_h$ vanishes at both ends for every nearby $h$,
   and for some $0<c<1/2$ and finite $B$,
   $\|S_h(u)\|\le B d(u)^{-c}$ uniformly.
2. **Upward log bound.** For one common full set of $u$ and every local
   competitor, including contacts,
   $\log^+(p_h(Q_0(u))/p_0(Q_0(u)))\le K(u)$, with $\log^+0=0$ and
   $\int_0^1 (1+K)d^{-2c}<\infty$. A uniform upper density bound and
   $Q'_0\le B d^{-b}$ for finite $b$ suffice.
3. **Rank.** The coordinate velocities $\partial_j Q_0$ are linearly
   independent as functions on $(0,1)$.

Use IID $X_i=Q_0(U_i)$ with uniform $U_i$. Assume jointly Borel versions,
a measurable consistent fit feasible with high probability and within
$o_P(1)$ total log likelihood of the ordinary supremum. It suffices to
compare with all local trials. Write $L_n$ for total log gain over truth,
$I=\int_0^1 S_0 S_0^\top$, $Z_n=n^{-1/2}\sum_i S_0(U_i)$,
$V(z)=\arg\max_{v\in C}(v^\top z-v^\top I v/2)$. Then $I\succ0$,
$Z_n\Rightarrow N(0,I)$ and
$$
 \boxed{\sqrt n\,\hat h=V(Z_n)+o_P(1),\qquad
 2L_n(\hat h)=4nH^2(P,P_{\hat h})+o_P(1)
 =V(Z_n)^\top I V(Z_n)+o_P(1).}
$$
The fitted chord is asymptotically $\sqrt p\,S_0(F_0(x))^\top V(Z_n)$
in $L^2(dx)$ after scaling $2(\sqrt{p_{\hat h}}-\sqrt p)$ by $\sqrt n$,
with zero extension. In the unconstrained case this gives the usual
inverse-information normal and Wilks limits. No statistical VC assumption,
likelihood Hessian or explicit inverse quantile is needed.

## Why the score bound also protects the support

Integration gives $\|W_h(u)\|\le B d(u)^{1-c}/(1-c)$, using the nearer
end. Thus $\int S_0=0$, and a null score direction would give a constant
component of $W_0$, zero by its boundary value. Rank proves positivity.
At fixed observation $x$ in the interior, implicit differentiation gives
$$
 \nabla_h F_h(x)=-W_h(F_h(x)),\qquad
 \nabla_h\log p_h(x)=S_h(F_h(x)).
$$
Consequently along any line segment from truth, $d(F_h(x))^c$ has
speed bounded by $c B/(1-c)$ per unit parameter distance as long as
$x$ is interior. This follows also at a crossing of the median by
local Lipschitz continuity. $F_h(x)$ is continuous along the segment
by pointwise continuity of quantiles and strict increase, including
when $x$ exits the support by squeezing with interior quantiles.

Choose a small constant $\kappa>0$. For $x=Q_0(u)$ define
$R(x)=\kappa d(u)^c$ on the open true support and zero elsewhere.
All $\|h\|\le R(x)$ stay interior since the transformed distance can
fall by at most half its initial value. The score there has norm at
most $1/R(x)$ by reducing $\kappa$. The safe set $G_r=\{R\ge r\}$
is the central closed interval between probabilities
$\delta=(r/\kappa)^{1/c}$ and $1-\delta$. Along the segment their
transformed distances also increase by at most half. Neither boundary
can cross the median for small $r$. Hence
$$
 \sup_{\|h\|\le r} P_h(G_r^c)=O(\delta)=o(r^2).
$$
This includes leakage. The log bound gives $P[(1+K)/R^2]<\infty$,
writing $K$ in observation coordinates. These are exactly the inputs
to the following argument.

## A log-radius lemma

The [two-point version](theorems.md) needs differentiability only at truth
and checks omitted mass along comparison paths. The argument here gives
the additional uniform expansion on the whole local window.

For any dominated model on the same local cone, suppose $R>0$ almost
surely at truth, set to zero outside the true support. For $P$-almost
every $x$, the log ratio $l_h(x)$ is finite and continuously
differentiable on $\|h\|\le R(x)$ in the local patch, with
$\|\nabla l_h(x)\|\le1/R(x)$. Use measurable versions on a common
full set. Assume $l_h^+\le K$ on the whole patch,
$P[(1+K)/R^2]<\infty$, and $\sup_{\|h\|\le r}P_h(G_r^c)=o(r^2)$.
Suppose $s=\nabla l_0$ has positive definite second moment $I$.
Then the preceding conclusions hold with $s(X_i)$ in place of
$S_0(U_i)$ under the same fit assumptions.

**Normalization.** Put $f_{h,r}=l_h$ on $G_r$ and zero elsewhere,
$\|h\|\le r$. Then $|f_{h,r}|\le1$, $P(G_r^c)=o(r^2)$ and
$$
 P e^{f_{h,r}}=1+P(G_r^c)-P_h(G_r^c)=1+o(r^2).
$$
The residual $f_{h,r}-h^\top s$ vanishes at zero and is Lipschitz
in $h$ with random constant
$$
 D_r=\mathbf1_{G_r}\sup_{\|h\|\le r}\|\nabla l_h-s\|
      +\mathbf1_{G_r^c}\|s\|,
 \qquad \|D_r\|_{P,2}=o(1)
$$
by domination by $2/R$. Take suprema inside the cone. Therefore
$Pf_{h,r}^2=h^\top I h+o(r^2)$ uniformly. The exponential Taylor
error has expectation $o(r^2)$ since $|f_{h,r}|^3/r^2\le
R^{-2}\min(1,r/R)$. This proves
$Pf_{h,r}=-h^\top I h/2+o(r^2)$ and by first-order comparison along
rays $Ps=0$. Expanding $e^{f_{h,r}/2}$ similarly in $L^2(P)$ gives
the root derivative $\sqrt p\,s$, since on the omitted set both
probability masses are $o(r^2)$ and $P(\|s\|^2;G_r^c)=o(1)$.

**Centered sums.** Write $E_{h,r}=f_{h,r}-h^\top s$. Uniformly in $n$,
$$
 E\sup_{\|h\|\le r}|n(P_n-P)E_{h,r}|
 \le C_k\sqrt n\,r\|D_r\|_{P,2}.
$$
Indeed symmetrize and take Euclidean nets of mesh $r2^{-j}$ on the
cone ball, starting at zero. Conditional on the sample, signed-sum
increments have sub-Gaussian scale at most
$\|h-h'\|(\sum_i D_r(X_i)^2)^{1/2}$ by the cosh bound. Consecutive
nets give at most $(C2^j)^{2k}$ pairs. Sum the expected maxima using
$\sum_j 2^{-j}\sqrt{1+j}<\infty$, then Jensen. Path continuity justifies
countable nets. This argument has no dimension cutoff.

**Localization and comparison.** On $r/2<\|h\|\le r$, omitting the
unsafe observations can understate the gain by at most
$$
 nP_n(K;R<r)\le nr^2 P_n(K/R^2;R<r).
$$
For every $r\le b$ the last average is bounded by the same average
with $R<b$, arbitrarily small with high probability by the LLN and
a small fixed $b$. Thus on those shells the negative quadratic drift
dominates except for a centered term of expected supremum
$O(\sqrt n r)$ including the score. Markov on dyadic shells above
$M/\sqrt n$ costs $O(1/M)$ in total. Consistency handles the exterior.
Comparison with truth gives $\sqrt n\|\hat h\|=O_P(1)$.
For fixed $M$ all observations lie in $G_{M/\sqrt n}$ with probability
tending to one by the union bound. Thus uniformly over $\|v\|\le M$
in the cone,
$$
 L_n(v/\sqrt n)=v^\top Z_n-v^\top I v/2+o_P(1).
$$
The CLT gives tightness of $Z_n$ and its continuous projected optimizer.
Strong concavity bounds the distance from that optimizer by the square
root of twice the objective gap divided by $\lambda_{\min}(I)$.
Comparison and $V^\top Z_n=V^\top I V$ by scaling along the optimizer
ray prove the assertions, including the chord conclusion by the root
derivative. All probability statements here are pointwise at truth.

**Why the upper log bound includes contacts.** Take a unit-rate
Gamma(3) shifted by $h\in[-1,1]$, truth zero. At every nonzero $h$
assign the single endpoint $x=h$ density $\exp(|h|^{-4})$. This leaves
the laws, interior scores and flux unchanged. The score at a quantile
is $1-2/Q_0(u)$, of order $u^{-1/3}$ near zero, and rank holds.
Almost surely eventually the exact maximizer is the positive sample
minimum. Indeed that minimum is eventually below $n^{-3/10}$ by
the cubic lower tail, and the minimum pairwise spacing exceeds $n^{-4}$
eventually by a union bound using the bounded density and Borel–Cantelli.
The contact contributes at least $n^{6/5}$ in log density. All remaining
terms sum to at least $-O(n\log n)$ by the spacing bound and the LLN
for the observations. Noncontact log densities are bounded above by zero,
and a higher contact excludes the minimum. The fit is consistent but
has order $n^{-1/3}$, since $\Pr(n^{1/3}X_{(1)}>z)\to e^{-z^3/6}$
for $z>0$. The log cap on true observations would have to grow at least
as $x^{-4}$ near zero. This example changes density versions deliberately.

## FKML

Use the [fitted square and endpoint convention](../fkml/theory.md).
Put $T_a(u)=\int_1^u v^{a-1}dv$ and
$$
 Q=\mu+\sigma[T_a(u)-T_b(1-u)],\qquad
 Q'=\sigma[u^{a-1}+(1-u)^{b-1}].
$$
A side is fast when its true shape is at least $1/2$. Require that
each fast endpoint stay **exactly fixed throughout the local chart**.
Allow any smooth immersion with the cone domain above subject to this
condition. In particular all 15 ordinary masks qualify if neither
side is fast. At the lower bound use nonnegative increments for free
shapes equal to $-1$. At a fixed contact edge use the appropriate
nonpositive increments if shape one can vary.

**Checks.** Locally $\sigma$ stays positive and bounded, $Q'$ is bounded
below, and $Q'_0\le C d^{-2}$. Endpoint versions also obey the uniform
density bound. On the left half $Q'\asymp u^{a-1}$,
$|Q''/Q'|\le C/u$ and $\|\nabla\log Q'\|\le C(1+|\log u|)$.
For a slow left side, integrating $v^{a-1}$ and its shape derivative
gives
$$
 \|\nabla Q\|\le C(1+|\log u|^2)\max(1,u^a),\qquad
 \|W\|\le C(1+|\log u|^2)u^{1-\max(a,0)}.
$$
Choose $c<1/2$ strictly above zero and both local slow shape suprema.
Differentiating $W$ uses only $\nabla\log Q'$ and $W Q''/Q'$, giving
the score bound. For a fast left side write instead
$Q=L+\sigma[u^a/a-T_b(1-u)]$ with constant $L$. Now
$\|\nabla Q\|\le C u^a(1+|\log u|)$ since $0<a\le1$ locally, so
$\|W\|\le C u(1+|\log u|)$. Reflect for the right side.
These estimates allow either slow shape to pass through zero.

For rank, a vanishing velocity in physical coordinates gives upon
differentiating in $u$
$$
 u^{a-1}(d\sigma+\sigma\,da\log u)
 +(1-u)^{b-1}(d\sigma+\sigma\,db\log(1-u))=0.
$$
Divide by $u^{a-1}$ at zero to force $da=0$ even for $a=1$.
Reflect to get $db=0$, then $d\sigma=d\mu=0$. Immersions preserve
rank. Use the [global consistency theorem](../fkml/theory.md#strong-consistency-of-global-fits)
for physical coordinates, and require local parameter recovery for
any other chart. In particular fixed endpoints can be enforced by
solving for location at one edge or for location and scale at both,
where $\sigma=ab(R-L)/(a+b)$ and $\mu=L+\sigma/a$.
These are **restricted fits**. Projecting out a moving fast endpoint
in an unrestricted fit requires its own joint argument.

**Where it stops.** If a direction moves the left endpoint at first
order for $1/2\le a<1$, its quantile velocity tends to a nonzero
constant and the corresponding score is asymptotic to a nonzero
multiple of $u^{-a}$ by the displayed derivative bounds. This fails
square integrability already at equality. At $a=1$ the endpoint
flux itself fails to vanish. A free endpoint in uniform location
provides the simplest warning about dropping that condition. Each
ordinary mask with a moving fast side has such a coordinate direction.

| Fast sides | Ordinary coordinate masks covered | Which ones |
|---|---:|---|
| Neither | 15 of 15 | Every nonempty subset |
| Left only | 1 of 15 | Right shape alone |
| Right only | 1 of 15 | Left shape alone |
| Both | 0 of 15 | Each ordinary free coordinate moves an endpoint |

This includes two additional types of physical restrictions beyond
the regular square and gives the regular experiment on fixed-edge
slices even at the uniform corner. The moving-edge experiments and
exact active-set decisions in [the FKML notes](../fkml/asymptotics.md)
are separate results.

The [direct square-root bounds](#a-direct-square-root-bound) cover the same
regular slices and masks, including the fixed fast endpoints.

## Tukey lambda, GEV and GPD

* **Tukey lambda (6 rows).** Set $a=b=\lambda<1/2$. The slow estimates
  hold also for a fixed shape below $-1$ by enlarging the polynomial
  exponent bounding $Q'_0$. The diagonal shape tangent is injective.
* **GEV (4 rows) and fixed-threshold GPD (3 rows).** Use
  $Q=m+s(e^{-\xi z}-1)/\xi$ with $z=\log(-\log u)$ for GEV and
  $z=\log(1-u)$ for GPD. Use the continuous limit at zero shape.
  Here $\xi>-1/2$. At fixed observation
  $\|\nabla z\|\le C(1+z^2)\max(1,e^{\xi z})$ by the integral
  representation of the quotient. The log density is
  $-\log s+(1+\xi)z$ minus $e^z$ for GEV only. Near $u=1$ choose
  $c>\max(0,-\inf\xi)$ locally below $1/2$. The score is bounded by
  $C d^{-c}$, and the CDF derivative tends to zero by the extra factor
  $e^z$ in $|du/dz|$. At $u=0$ the GEV score grows at most polynomially
  in $|\log u|$ and the CDF derivative has the extra factor
  $u|\log u|$. GPD has $\nabla z\to0$ there because the threshold is
  fixed. Densities are locally uniformly bounded, $Q'_0$ grows at most
  polynomially in $1/d$, and [rank](identification.md) follows from independence
  of $1,e^{-\xi z},z e^{-\xi z}$ or $1,z,z^2$ at zero shape.

These 13 rows of the [ledger](coverage.csv) keep their global hypotheses and fitted bounds.

## A direct square-root bound

The [square modulus](theorems.md#4-an-observation-dependent-radius) also covers these families and every FKML slice above.

The estimates of [route Q](applications.md#q-moving-supports-through-quantiles) also work between two arbitrary trials.
Near a finite moving power endpoint put $b=\lambda$ for Tukey,
$b=-\xi$ for GEV or GPD, or use the corresponding FKML side shape.
For $0<b<1/2$ the distance is comparable to $e^{-bt}$, where
$t$ is minus log of the small latent probability or exponential
variable. The root is $O(e^{-(1-b)t/2})$ and the score
$O((1+t^2)e^{bt})$. This gives the moving-power estimates above with
$1/2<a<\min(1,\inf (1-b)/(2b))$. Use the continuous zero version.

At $b_0\le0$ choose a sufficiently small interval $[l,L]$ about it.
On this tail,
$$
 1+|x|\le C(1+t)e^{\max(0,-l)t},\qquad
 |\nabla\sqrt{q_h}|^2\le
 C(1+t^4)e^{-(1-L-2\max(0,L))t}.
$$
For FKML these follow by integrating the side power and using
the score estimates with the opposite side smooth
at this end. The decay exponent strictly exceeds $\max(0,-l)$ after
shrinking the interval, yielding a squared bound
$C(1+|x|)^{-1-\epsilon}$ at fixed observation. Any finite edges
appearing here have exponent above one, so the zero extension
preserves the segment bound. Reflect for the other FKML or Tukey
side. For the other GEV tail use the exponential in the latent
variable against polynomial growth. The GPD threshold is fixed.

**Fixed fast FKML sides.** For a fixed left endpoint $L_0$, put
$d=x-L_0$. Uniformly for the nearby left shape $a\in[l,1]$, $l>0$,
the expression $d=\sigma[u^a/a-T_b(1-u)]$ gives $d\asymp u^a$.
The fixed-endpoint estimate $\|W_h(u)\|\le Cu(1+|\log u|)$ in
the quantile proof, together with
$|Q''/Q'|\le C/u$ and $\|\nabla\log Q'\|\le C(1+|\log u|)$, bounds
the score by $C(1+|\log d|)$. The root is bounded, so this gives
a square-integrable common slope in physical coordinates. The
fixed contact itself can be omitted for all trials. Reflect at a
fixed right endpoint.

Thus (SM) works directly for the 13 Q rows and for **every FKML
slice in the quantile theorem**, including its fixed-endpoint
immersions. With neither, only left, only right or both sides fast,
the counts of qualifying ordinary masks are respectively 15, 1, 1
and 0 out of 15 per stratum. These are separate from the 422 rows.
The rank, domain and fit restrictions still apply.
If the free coordinates meet a bound, use the cone argument on paper.
