# When does a Gaussian limit have fixed scores?

[Programme](README.md) · [Gaussian directions](gaussian.md) ·
[Representation](structure.md) · [Sources](sources.md) · 14 December 2026

A Gaussian shift describes what one can infer from a growing sample.
Differentiability in quadratic mean (DQM) also says where to find
the signal in **one observation**, using the same score at all scales.
These are different assertions.

* [Without coordinates](#a-test-without-coordinates), ask whether
  fixed functions of one observation can retain the whole local signal.
* [With coordinates](#an-exact-distance-test-for-dqm), compare
  directions at arbitrarily different radii. This gives an exact
  Hellinger test for ordinary DQM at an interior point.
* [On one sampling scale](#a-quadratic-mean-expansion-with-scores-that-can-move),
  Euclidean Hellinger geometry on the full space gives a quadratic
  mean expansion with moving scores and local asymptotic normality.
* [For estimation](#efficiency-and-a-fixed-influence-function),
  in a full Euclidean Gaussian limit DQM characterizes when the
  information bound can be attained locally by a regular estimator
  with a fixed influence function.
* [An example](#a-gaussian-shift-whose-information-moves) has a
  standard Gaussian shift limit and an efficient local estimator,
  yet every fixed finite partition loses all the signal.

Everything here concerns a **fixed base law** $P$ on a standard
Borel space. No compactness of the model or uniform local doubling
is required. The result for a chart concerns the indicated local
alternatives. Additional branches of the model may also approach $P$.

## A test without coordinates

Write $H^2=1-\rho$ with $\rho$ the affinity. Take a nonisolated
$P$ in a collection of laws $X$. For $Q\ne P$ define
$$
 u_Q=\frac{\sqrt Q-\sqrt P}{\sqrt2 H(P,Q)},\qquad
 b_Q=\frac{\sqrt{dQ_{\rm ac}/dP}-1}{\sqrt2 H(P,Q)}\in L^2(P).
$$
The first expression uses square roots of densities in a common
reference. All inner products can be computed on a finite list by
dominating that list by its mixture. They are independent of the
reference. Equivalently use the Hilbert completion of formal root
vectors with inner product $\rho$, also including signed vectors
$f\sqrt P$ for $f\in L^2(P)$ by the same construction. The projection
of $u_Q$ onto this copy of $L^2(P)$ is $b_Q\sqrt P$. In particular
$$
 \|u_Q\|=1,\qquad E_P b_Q=-H(P,Q)/\sqrt2,\qquad
 1-\|b_Q\|^2=Q_{\rm sing}(\Omega)/(2H^2(P,Q)).
$$
Here the decomposition of $Q$ is relative to $P$. Keeping the last
term matters when the support changes.

Let $\pi$ range over finite measurable partitions with **every**
cell of positive $P$ probability. Denote the induced categorical
law by $Q_\pi$. Define the fraction of local squared distance that
can be lost even with arbitrarily fine fixed partitions by
$$
 D(P)=\inf_\pi\limsup_{Q\to P,\ Q\ne P}
       \left(1-\frac{H^2(P_\pi,Q_\pi)}{H^2(P,Q)}\right).
$$
The partition can depend on the requested accuracy and on $P$.
It must work at every sufficiently small radius. A zero-probability
cell would permit a separate count of new support, outside the
ordinary score space.

**Theorem.** For weak limits in $L^2(P)$ one has
$$
 D(P)=\sup\{1-\|b\|^2:b_{Q_j}\rightharpoonup b,\quad Q_j\to P,\ Q_j\ne P\}.
                                                                    \tag{1}
$$
The following statements are equivalent.

1. $D(P)=0$.
2. Every sequence $Q_j\to P$ with $Q_j\ne P$
   admits a subsequence on which $u_{Q_j}\to b\sqrt P$ in norm
   for a centered unit vector $b\in L^2(P)$.
3. For every $R<\infty$ and $\epsilon>0$ some fixed positive-cell
   partition permits reconstruction of the full iid sample from
   its cell labels with total variation error at most $\epsilon$,
   uniformly over $\sqrt n H(P,Q)\le R$ for all large $n$.
   Reconstruction uses a common randomized kernel for all $Q$.

This is a coordinate-free approximation property. It does not
select a direction for each coordinate, impose a linear tangent
space or require a unique limit. For example, it holds automatically
on a finite alphabet at a full-support law, even for a model made
of intersecting curves.

### Proof

Let $r=H(P,Q)$ and let $\Pi_\pi$ be conditional expectation under
$P$ given the cell. For every measurable $A$, expanding the square
of the root gives
$$
 Q(A)-P(A)=2\sqrt2 r\int_A b_Q\,dP+e_Q(A),\qquad
 0\le e_Q(A)\le2r^2.                                               \tag{2}
$$
For a fixed positive-cell partition, Taylor expansion of the
finitely many square roots gives, uniformly as $r\to0$,
$$
 \frac{\sqrt{Q(A)/P(A)}-1}{\sqrt2 r}
    =(\Pi_\pi b_Q)|_A+O_\pi(r),\qquad
 \frac{H^2(P_\pi,Q_\pi)}{r^2}=\|\Pi_\pi b_Q\|^2+O_\pi(r).           \tag{3}
$$
For a weakly converging sequence the projection converges in norm,
so every partition has limiting loss at least $1-\|b\|^2$ along
that sequence. Conversely, choose increasing finite subspaces of
cell functions dense in $L^2(P)$ in union, using a countable
generator and merging null cells modulo $P$. For partition $k$
choose $Q_k$ with $0<r_k<1/k$, loss at least $D(P)-1/k$ and
error in (3) at most $1/k$. On a weakly convergent subsequence
of the bounded $b_{Q_k}$, every fixed earlier projection of the
limit has squared norm at most $1-D(P)$. Density proves (1).
If the weak limit has norm one, then
$\|u_{Q_j}-b\sqrt P\|^2=2-2\langle b_{Q_j},b\rangle\to0$.
The reverse implication follows by applying statement 2 to each
weakly convergent sequence. Centering follows from the mean formula.

To reconstruct, draw independently from $P(\cdot\mid A)$ for
each observed cell $A$. The reconstructed one-observation law
$\widetilde Q$ has density $Q(A)/P(A)$ on that cell relative to
$P$. By orthogonal projection and the first expansion in (3),
$$
 H^2(Q,\widetilde Q)/r^2=1-\|\Pi_\pi b_Q\|^2+O_\pi(r^2).
$$
Use $\mathrm{TV}(Q^n,\widetilde Q^n)\le\sqrt{2n}H(Q,\widetilde Q)$.
At $P$ the reconstruction is exact. This proves 1 implies 3.

Conversely take $R=1$ and $n=\lfloor r^{-2}\rfloor$. The triangle
inequality, $H^2\le\mathrm{TV}$ and contraction under the common
kernel imply
$$
 H(P^n,Q^n)\le H(P_\pi^n,Q_\pi^n)+2\sqrt\epsilon.
$$
Along any sequence with $H^2(P_\pi,Q_\pi)/r^2\to c$, the two
product distances tend respectively to $\sqrt{1-e^{-1}}$ and
$\sqrt{1-e^{-c}}$. Thus the smallest possible subsequential
$c$ approaches one as $\epsilon\downarrow0$. This proves 3 implies 1.

## What part of a tangent is visible to fixed scores?

Take any [statistical tangent](tangents.md#comparing-neighborhoods-with-different-points)
with centers **equal** to $P$, minimal Hilbert embedding $v_x\in V$
and $v_o=0$. After further extraction there are linear maps
$B:V\to L^2_0(P)$, $C:V\to V$ and the Poisson map $J$ from the
[representation theorem](structure.md#representation-theorem) with
$$
 \|h\|^2=\|Bh\|^2+\|Ch\|^2+\|Jh\|^2.                              \tag{4}
$$
The experiment admits three independent components with means or
intensities as follows.

| Observation | Signal at $x$ |
|---|---|
| Gaussian shift seen by fixed bounded statistics | $\sqrt8\,Bv_x$ |
| Remaining Gaussian shift | $\sqrt8\,Cv_x$ |
| Poisson measure | $2(f+Jv_x)^2\,d\nu$ |

As before use coordinates in orthonormal bases for Gaussian noise.
The split of the Gaussian part refers to the realization and
subsequence. An abstract Gaussian experiment alone cannot identify
which scores were fixed.

**Proof.** On a countable dense list including the origin, with
matched laws $Q_{n,x}$, take weak limits in $L^2(P)$ of
$$
 b_{n,x}=\sqrt{n/2}\,(\sqrt{dQ_{n,x,\rm ac}/dP}-1)
       \rightharpoonup Bv_x.
$$
These vectors are projections of $w_{n,x}=\sqrt{n/2}(\sqrt{Q_{n,x}}-
\sqrt P)$ whose Gram matrices converge to those of the $v_x$.
Weak lower semicontinuity on finite linear combinations gives
a well-defined contraction $B$. The means vanish in the limit.
By the distance bound this prescription extends to every matched
label by dense approximation. For any bounded centered statistic
$g$, (2) gives
$$
 \sqrt n E_{Q_{n,x}}g\to\sqrt8\langle g,Bv_x\rangle_P.             \tag{5}
$$
Its sample sum divided by $\sqrt n$ has this limiting mean and
Gaussian noise of variance $E_Pg^2$ by the bounded triangular
array CLT, jointly for finite lists of statistics. In particular
(3) gives the squared limiting cell distance in $nH^2$ units
as $\|\Pi_\pi Bv_x\|^2$. Bounded centered functions are dense.

To avoid counting Poisson information twice, take the same
subsequence and the [mixture and marks](structure.md#a-common-mark-space)
$M_n,u,\nu_n\to\nu$ there. For a continuous cutoff $0\le\chi\le1$
of compact support away from $\mathbf1$, the event where
$\chi(u)>0$ has $M_n$ probability $O(1/n)$ and hence also $P$
probability $O(1/n)$ since the origin has positive mixture weight.
For $h=\sum c_xv_x$ and $w_n=\sum c_xw_{n,x}$,
$$
 \|\sqrt{\chi(u)}\,w_n\|^2\to
 \int\chi\left|\sum c_x(\sqrt{u_x}-\sqrt{u_o})/\sqrt2\right|^2d\nu .
$$
Multiplying $w_n$ by $\sqrt{1-\chi(u)}$ preserves the weak limit
of its projection onto $L^2(P)$ because a fixed square-integrable
test function has vanishing norm on these events. The two squared
norms add to $\|w_n\|^2\to\|h\|^2$. Apply weak lower semicontinuity
and increase the cutoffs to one to obtain
$\|Bh\|^2+\|Jh\|^2\le\|h\|^2$. Extend by continuity and take
$C=(I-B^*B-J^*J)^{1/2}$. Replacing the Gaussian map of the earlier
representation by $(B,C)$ preserves its Gram matrix, hence its
experiment by isometry of closed spans and adding or dropping
independent pure noise. This proves (4).

When $D(P)=0$, (1) forces $\|Bv_x\|=\|v_x\|$ for every label
(normalize by the distance for $x\ne o$). Thus $C$ and $J$ vanish
on a spanning set. Every such tangent is Gaussian with its means
represented on the original observation space. The converse from
Gaussianity alone fails [below](#a-gaussian-shift-whose-information-moves).

## An exact distance test for DQM

To speak of a derivative, specify a chart $P_h$ for $h$ near
zero in $\mathbb R^k$, with $P_0=P$. Ordinary DQM means that
there is a centered vector $s\in L^2(P)^k$ with
$$
 \sqrt{P_h}-\sqrt P=\tfrac12(h^\top s)\sqrt P+o(\|h\|)
 \quad\text{in root norm}.                                        \tag{6}
$$
This includes the requirement $P_{h,\rm sing}(\Omega)=o(\|h\|^2)$.
The information matrix is $I=E_P ss^\top$.

**Theorem.** At an interior point (6) holds with information $I$
if and only if the following **mixed** expansion holds as nonzero
$h,k'\to0$ independently, with no restriction on their relative sizes:
$$
 H^2(P_h,P)+H^2(P_{k'},P)-H^2(P_h,P_{k'})
 =\tfrac14 h^\top I k'+o(\|h\|\,\|k'\|).                         \tag{7}
$$
Here $I$ may be singular. In particular DQM for a specified
two-sided chart can be checked using just pairwise distances.

**Proof.** The left side is exactly the inner product of the
root increments $r_h=\sqrt{P_h}-\sqrt P$ and $r_{k'}$. Thus (6)
implies (7) by Cauchy–Schwarz. Conversely the difference quotients
$r_{te_i}/t$ are Cauchy as $t\to0$ through either sign by (7).
Let their limits be $a_i$. Then
$\langle a_i,a_j\rangle=I_{ij}/4$. Taking $k'=te_i$ in (7),
dividing by $t$ and sending $t\to0$ gives
$\langle r_h,a_i\rangle=(Ih)_i/4+o(\|h\|)$ by the uniform
two-variable remainder. Expand the squared norm to get
$\|r_h-\sum h_i a_i\|=o(\|h\|)$.

Each $a_i$ lies in the copy of $L^2(P)$. Indeed the parts of
$r_{te_i}/t$ singular to $P$ for positive and negative $t$ have
nonpositive mutual inner product, since off the support of $P$
their signs are opposite in any common dominating measure.
Their common norm limit must therefore be zero. The unit norm of
the roots gives $\langle a_i,\sqrt P\rangle=0$. Writing
$a_i=s_i\sqrt P/2$ proves (6).

At a one-sided boundary the support step can fail. For
$P_t=\operatorname{Bernoulli}(t^2)$, $t\ge0$, the root derivative
at zero points entirely into the new atom. Equation (7) holds
one-sided with $I=4$, while an ordinary score in $L^2(P_0)$ is
impossible. The local count at $t=h/\sqrt n$ tends to
$\operatorname{Pois}(h^2)$. For a one-sided ray, adding the
singular mass condition in (6) to (7) restores the equivalence.

**Relation to (1).** On the local branch, nonsingular DQM gives
$H(P_h,P)\asymp\|h\|$ and the normalized increments approach
the unit sphere of a finite dimensional score space. Thus $D(P)=0$
if all approaching laws in the model come from $h\to0$ on this
branch. The reciprocal implication fails. Even at a full-support
binary law one can use a chart $p_h=1/2+h$ for $h\ge0$ and
$p_h=1/2+2h$ for $h<0$. The alphabet retains everything while
the two derivatives disagree.

## A quadratic mean expansion with scores that can move

Assume a single-scale condition with $I$ positive definite. For every
finite $R$ require
$$
 \sup_{\|h\|,\|k'\|\le R}
 \left|n H^2(P_{h/\sqrt n},P_{k'/\sqrt n})
       -\tfrac18(h-k')^\top I(h-k')\right|\to0.                   \tag{8}
$$
DQM implies this by (6). The approximation error in (8) can be
large compared with the product of the lengths of two very
unequal perturbations. That is the difference from (7).

**Theorem.** Condition (8) is equivalent to the existence of
centered scores $s_n\in L^2(P)^k$, $I_n=E_Ps_ns_n^\top\to I$,
with $\|s_n\|_\infty=o(\sqrt n)$ and
$$
 \sup_{\|h\|\le R}
 \left\|2\sqrt n(\sqrt{P_{h/\sqrt n}}-\sqrt P)
              -(h^\top s_n)\sqrt P\right\|\to0
 \qquad(R<\infty).                                                \tag{9}
$$
These scores are unique up to $o_{L^2(P)}(1)$. They converge
strongly in $L^2(P)$ if and only if the chart is DQM, in which
case the limit is its score. The rowwise bound does not require
the limiting score to be bounded.

**Proof.** Denote the first term in (9) by $W_n(h)$. By polarization
of (8) its inner products approach $h^\top I k'$ uniformly on
bounded sets. Expanding a squared norm therefore gives
$$
 W_n(h)=\sum_i h_i W_n(e_i)+o(1)
$$
in root norm uniformly there. The singular part of $W_n(e_i)$
vanishes in norm since $W_n(e_i)+W_n(-e_i)\to0$ and both singular
parts are nonnegative. Write $T_{ni}\sqrt P$ for the projection
of $W_n(e_i)$ onto the copy of $L^2(P)$. Its mean coefficient is
$E_P T_{ni}=-2\sqrt n H^2(P_{e_i/\sqrt n},P)=O(n^{-1/2})$.

**Where the full space enters.** For each fixed $M>0$ the
projected increments at $\pm M e_i$ have coefficients bounded below
by $-2\sqrt n$, and are $\pm M T_{ni}+o_{L^2(P)}(1)$. Hence
$$
 \|(|T_{ni}|-2\sqrt n/M)_+\|_2\to0 .
$$
For any $\epsilon>0$, choose $M>4/\epsilon$. On
$|T_{ni}|>\epsilon\sqrt n$ the excess above is at least
$|T_{ni}|/2$. Thus truncating at $\epsilon\sqrt n$ costs $o(1)$
in $L^2(P)$. Now send $\epsilon=\epsilon_n$ to zero sufficiently
slowly for all coordinates, then center. This gives (9) and the
claimed covariance and bound. The argument uses arbitrarily long
positive and negative directions. At a boundary these can fail.

Conversely, subtract two expansions in (9) and square to get (8).
Testing (9) at $e_i$ proves uniqueness and (6) implies $s_n\to s$.
For the converse, if $s_n\to s$, take any perturbation $t\to0$,
put $n=\lfloor\|t\|^{-2}\rfloor$, $h=\sqrt n\,t$ and use (9)
on the unit ball. Since $\sqrt n\|t\|\to1$, this gives (6).

### Reading the result without a chart

The proof from (8) to (9) used only a row of laws for each $n$.
Suppose a fixed-center metric tangent is a full $k$-dimensional
Euclidean space. Along its realizing subsequence choose row matches
$Q_{n,h}$ for the tangent points $h/\sqrt8$ on expanding balls,
taking $Q_{n,0}=P$. Condition (8) holds with $I=\mathrm{Id}$ by
the distance distortion bound. Replace $P_{h/\sqrt n}$ by $Q_{n,h}$
in (9) and (10) below. The construction and proofs are unchanged.
No parametrization of $X$ is required. Every other row law in a
bounded magnified ball has a matched direction and is within
$o(n^{-1/2})$ in Hellinger distance of the chosen representative
for that direction. This follows by comparing the two matches of
the same point. Thus (9) covers these laws too, and product total
variation transfers the likelihood approximation as below.

One may rotate the tangent coordinates from row to row. For a
claim about fixed derivatives or a regular estimator of a specified
target one must say how the directions or target values correspond
across rows. The equivalence with chart DQM uses all sufficiently
large sample sizes and a common chart. The moving-score construction
itself also works along a subsequence.

### Local asymptotic normality

Set $\Delta_n=n^{-1/2}\sum_{i=1}^n s_n(X_i)$. Under $P^n$,
$\Delta_n\Rightarrow N(0,I)$ by the triangular array CLT. For
every bounded sequence $h_n$ the absolutely continuous likelihood
ratio $L_n$ of $P_{h_n/\sqrt n}^{\otimes n}$ relative to $P^n$
satisfies
$$
 \log L_n=h_n^\top\Delta_n-\tfrac12 h_n^\top I h_n+o_{P^n}(1).
                                                                    \tag{10}
$$
The singular mass tends to zero. This statement allows any bounded
deterministic sequence. It does not assert convergence of a random
supremum over parameters.

**Proof.** Replace the alternative for one observation by the law
of density relative to $P$
$$
 \frac{(1+h_n^\top s_n/(2\sqrt n))^2}
      {1+h_n^\top I_n h_n/(4n)}.
$$
The term being squared is positive eventually. The denominator's
effect on the root is $O(1/n)$ in norm. By (9) the replacement
costs $o(n^{-1/2})$ in Hellinger distance, hence $o(1)$ in
product total variation. Write $Y_i=h_n^\top s_n(X_i)$.
Then $n^{-1}\sum Y_i^2=h_n^\top I_n h_n+o_{P^n}(1)$ by the
variance bound $E Y_i^4/n\le\|Y_i\|_\infty^2 E Y_i^2/n=o(1)$.
Expand twice the log of the numerator's positive root. Its summed
quadratic term is $-\sum Y_i^2/(4n)$ and its remaining error is
bounded by a constant times $\max|Y_i|/\sqrt n$ times the empirical
second moment. Subtracting the log normalizers supplies the other
$-h_n^\top I_n h_n/4+o(1)$. This proves (10) for the replacement.
The original likelihood ratio differs in $L^1(P^n)$ by $o(1)$
and the replacement log is tight, proving (10), including that
the chance of a zero likelihood under $P^n$ vanishes.

For $h_n\to h$ the limiting likelihood ratio has expectation one,
so the ratios are uniformly integrable by convergence of their
means. Tilting joint weak limits with $\exp(h^\top Z-h^\top I h/2)$,
$Z\sim N(0,I)$, is justified by truncation. This also proves
contiguity of these alternatives to $P^n$. Thus
$I^{-1}\Delta_n$ has limiting distribution $N(h,I^{-1})$ under
the alternatives. This identifies a statistic on the original
space behind the [Gaussian experiment](gaussian.md#precise-statement).

## Efficiency and a fixed influence function

Work at the specified base point under (8). A locally regular
estimator of the original coordinate, whose base value is zero,
satisfies
$$
 Y_n-h_n\Rightarrow L\quad\text{under }P_{h_n/\sqrt n}^{\otimes n},
 \qquad Y_n=\sqrt n\,\widehat t_n,
$$
with the same law $L$ for every $h_n\to h$. Allow randomization.
The centered efficient law is $N(0,I^{-1})$. We compare limiting
laws, with no assertion of convergence of second moments.

**Convolution.** Every such $L$ is the convolution of $N(0,I^{-1})$
and a probability law. Moreover the centered efficient law holds
exactly when $Y_n-I^{-1}\Delta_n\to0$ in $P^n$ probability.
This is the classical Gaussian convolution argument applied to
(10), included to identify the efficient statistic even when the
scores change with $n$.

**Proof.** Under the null, take any subsequential joint weak limit
$(Y,Z)$ of $(Y_n,\Delta_n)$, using tightness. For each real
vector $t$ and shift $h$, regularity and tilting give
$$
 E e^{it^\top Y+h^\top Z}
   =\widehat L(t)\exp(it^\top h+h^\top I h/2)
$$
where $\widehat L$ is the characteristic function. Both sides are
entire in $h$ by Gaussian exponential moments. Continue one
coordinate at a time to $h=i(u-I^{-1}t)$. The joint characteristic
function of $(Y-I^{-1}Z,Z)$ factors as
$$
 \widehat L(t)\exp(t^\top I^{-1}t/2)\exp(-u^\top Iu/2).
$$
The first factor including its positive exponential is the
characteristic function of $Y-I^{-1}Z$, by setting $u=0$.
This gives independence and the convolution. For the efficient law
the remainder is zero in every joint limit. The converse follows
from contiguity and tilting.

**Fixed influence theorem.** Under (8), DQM is equivalent to
attainment of the centered efficient law by a locally regular
estimator of the whole coordinate with
$$
 Y_n=n^{-1/2}\sum_{i=1}^n\psi(X_i)+o_{P^n}(1)
$$
for **one fixed** centered $\psi\in L^2(P)^k$. This is a local
existence statement at a specified base law. It does not supply
an estimator efficient simultaneously at unknown base laws.

Indeed, by the convolution argument the normalized sum of the
differences $\psi-I^{-1}s_n$ must tend to zero in probability.
The differences satisfy the triangular Lindeberg condition since
$\psi$ is fixed in $L^2$ and $\|s_n\|_\infty=o(\sqrt n)$.
Explicitly, on the event that the difference norm exceeds
$\epsilon\sqrt n$, eventually $\|\psi\|>\epsilon\sqrt n/2$
and the difference norm is at most twice $\|\psi\|$.
Along any converging subsequence of their bounded covariance
matrices, the triangular CLT forces the limiting covariance to
be zero. Thus $s_n\to I\psi$ in $L^2$, equivalent to DQM by (9).
Conversely under DQM take the sample average of $I^{-1}s$.
The normalized difference from $I^{-1}\Delta_n$ vanishes by the
second moment bound, so the rule is locally regular and efficient.

**One functional.** For a scalar target differentiable at the base
point with derivative $a^\top h$, center the estimator at the base
target value and replace the required shift $h$ by $a^\top h$.
The same characteristic function calculation with $t$ scalar and
$h=i(u-I^{-1}at)$ gives the efficient statistic
$a^\top I^{-1}\Delta_n$ and Gaussian variance $a^\top I^{-1}a$.
The fixed influence criterion now requires only that
$a^\top I^{-1}s_n$ converge strongly. By (9) this is exactly a
fixed root derivative along $I^{-1}a$ (use
$n=\lfloor r^{-2}\rfloor$ for increments $rI^{-1}a$).
Other directions can still move. At $a=0$ the first-order
criterion is vacuous. Higher-order resolution is a
[separate question](modulus.md#the-squared-normal-mean).

## A Gaussian shift whose information moves

Here one can vary continuously the fraction of information available
to fixed scores while keeping the entire local Gaussian limit the
same. A single observation is a sequence of independent normals of
unit variance. Its mean vector belongs to $\ell^2$ and is
$$
 m(t)=t\,u(|t|),\qquad
 u(r)=\gamma e_0+\sqrt{1-\gamma^2}\,v(\log\log(1/r)),
 \qquad 0\le\gamma\le1 .
$$
Use $0<|t|\le e^{-1}$ and $m(0)=0$. Here $e_j$ are coordinate
vectors. For $s=k+a$, $k\ge0$ integer, $0\le a<1$, put
$$
 v(s)=\cos(\pi a/2)e_{k+1}+\sin(\pi a/2)e_{k+2}.
$$
Thus $v$ is a Lipschitz path of unit vectors tending weakly to
zero. Each mean has finite support. The observation space is the
countable product of real lines. There is no assumption that the
noise sequence itself belongs to $\ell^2$.

The model is compact and doubling. The chord of $m$ has length
at least $|t-t'|$ for equal signs by the difference of norms, and
at least $|t-t'|/\sqrt2$ for opposite signs by nonnegative inner
products of the $u$ vectors. The derivative on each smooth piece
has norm at most $1+\pi/2$, since multiplication by $t$ cancels
the $1/|t|$ factor from differentiating $\log\log(1/|t|)$.
Sum across pieces and use continuity at zero. The resulting
two-sided comparison persists for $H$, by the Gaussian affinity
$\exp(-\|m(t)-m(t')\|^2/8)$ on this bounded range.

**At one sampling scale.** Write $u_n=u(1/\sqrt n)$ for large $n$.
Uniformly for bounded $h$,
$$
 \sqrt n\,m(h/\sqrt n)=h\,u_n+o_{\ell^2}(1).
$$
For $\delta\le |h|\le R$ the two arguments of $v$ differ by
$\log(1-\log|h|/\log\sqrt n)\to0$ uniformly. On $|h|<\delta$ the
error is at most $2\delta$. Thus (8) holds with $I=1$. In fact
the Gaussian product affinity shows directly that replacing these
means by $h u_n/\sqrt n$ costs vanishing product total variation
on bounded sets. In the latter experiment the projection
$n^{-1/2}\sum_i\langle u_n,X_i\rangle\sim N(h,1)$ is sufficient.
The sample average of these projections estimates $t$ efficiently
at zero with centered limiting variance one.

**Across scales.** Take positive $t_k=\exp(-\exp(k))$ and $t_{k+1}$.
The corresponding $u$ vectors have inner product $\gamma^2$.
Dividing the left side of (7) by $t_k t_{k+1}$ gives a limit
$\gamma^2/4$, instead of $1/4$ if $\gamma<1$. To justify the
expansion even at these very different scales, the exact root
inner product for positive $s,t$ is
$$
 (1-e^{-s^2/8})(1-e^{-t^2/8})+
 e^{-(s^2+t^2)/8}\left(e^{st\langle u(s),u(t)\rangle/4}-1\right).
$$
Expanding the three original affinities separately to second
order would not justify this conclusion.

**How much does any fixed influence function see?** Under $P_0$
write $Z_j$ for the coordinate functions. They are orthonormal.
The density root relative to $P_0$ is
$\exp(\langle m(t),Z\rangle/2-t^2/4)$, so
$$
 2(\sqrt{dP_t/dP_0}-1)/t
   =\langle u(|t|),Z\rangle+O_{L^2(P_0)}(|t|)
   \rightharpoonup \gamma Z_0 .
$$
The remainder follows by Taylor expansion with standard normal
exponential moments, uniformly in the unit direction. Thus
$D(P_0)=1-\gamma^2$ by (1), allowing both signs of $t$.
For a fixed centered influence function $\psi$, the shift under
$t=h/\sqrt n$ is $h\gamma E_0[\psi Z_0]$. Indeed (9) at
$h=1$ gives $s_n\rightharpoonup\gamma Z_0$, so the joint CLT
for the influence sum and $\Delta_n$ gives this shift by (10).
Regularity for estimating $t$ forces $\gamma E_0[\psi Z_0]=1$.

| Fixed fraction $\gamma^2$ | Best limiting variance with a fixed influence function | Variance using the moving projection |
|---|---:|---:|
| $1$ | $1$ | $1$ |
| $1/4$ | $4$ | $1$ |
| $0$ | No regular estimator of this form | $1$ |

For $\gamma>0$ the lower bound $1/\gamma^2$ is Cauchy–Schwarz and
is attained by $\psi=Z_0/\gamma$. For $\gamma=0$ every fixed
finite partition loses all first-order Hellinger information at
zero, by (3). The fitted projection can follow the signal because
it uses the sample size. The conclusion concerns a fixed additive
influence function. It does not exclude other fixed statistics,
in particular a lossless encoding of the whole observation.

## All three signals in one irregular model

Take the existing [two-endpoint experiment](../evaluations/2026-12-14-twobeta-poisson.md#coordinates-and-limit-experiment)
at a beta law on $[0,1]$ with shapes $(3/2,2)$, allowing both
endpoints and both shapes to vary. The earlier results give three
types of information in the same sample.

| Direction | Local displacement | Observation in the limit |
|---|---|---|
| Both shapes | $n^{-1/2}$ | Gaussian with fixed centered log scores |
| Right endpoint | $(n\log n)^{-1/2}$ | Gaussian, invisible to every fixed positive-cell partition |
| Left endpoint | $n^{-2/3}$ | Translated Poisson point process |

The [shape scores](../evaluations/2026-12-14-twobeta-gaussian.md#scores-and-normalization)
are square integrable. For either endpoint alone the one-observation
total variation change under displacement $d$ is $O(|d|)$. Indeed
the zero-extended density $f$ is absolutely continuous with integrable
derivative since both shapes exceed one. The displaced density is
a translate and rescaling $w^{-1}f((x-a)/w)$, where $|a|+|w-1|$
is $O(|d|)$. Along the straight segment of affine changes, the
translation and scale derivatives have $L^1$ norms bounded by
$\|f'\|_1/w$ and $(\|f\|_1+\|x f'\|_1)/w$ respectively.
Consequently each cell probability changes by $O(|d|)$. On a
fixed finite partition $\pi$ with positive base cell probabilities,
$$
 nH^2(P_\pi,Q_\pi)=O_\pi(nd^2)\longrightarrow0
$$
at both endpoint scales. Yet for nonzero fixed local displacements
the [full metric](../evaluations/2026-12-14-twobeta-metric.md)
has $nH^2(P,Q)\asymp1$. Thus (3) and density of cell functions
give zero fixed-score projection for both endpoint directions.
One still has a Gaussian limit at the right endpoint and a Poisson
limit at the left. The partition test alone cannot tell these apart.
This comparison is at a fixed base law. Uniform statements through
drifting shapes require the separate transition arguments.

## Scope and checks

The partition property belongs to the collection of laws. Ordinary
DQM also depends on a chart. The criterion (7) uses the full
distances across arbitrarily different scales of that chart.
Condition (8) and its Gaussian conclusion alone do not imply it.
The [Gaussian and Poisson split](#what-part-of-a-tangent-is-visible-to-fixed-scores)
keeps track separately of Gaussian information outside fixed scores
and information in rare events. The next question is when an
efficient procedure can follow those directions without knowing
the base law.

Run `python3 dev/research/geometry/check_scores.py` from the repository
root to check the example and the singular support term. These
are written proofs with numerical illustrations, pending independent
review, literature comparison and formal verification.
