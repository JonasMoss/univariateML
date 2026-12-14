# Magnifying a space of laws

[Programme](README.md) · [Which shapes force Gaussian limits?](gaussian.md) ·
[Sources and proof status](sources.md) · 14 December 2026

Take a collection of probability laws. Which shapes can appear under
magnification? When can we pass to a limit of the statistical problems
on those same neighborhoods? Here the centers, the neighborhoods and
the hypotheses inside them can all vary.

## Start with the laws

Let $\mathcal P$ be a nonempty set of probabilities on a standard Borel
space. Use the chord distance
$$
 H^2(P,Q)=1-\rho(P,Q),\qquad
 \rho(P,Q)=\int\sqrt{pq}.
$$
Densities are against any common dominating measure for the laws in
the calculation. No common reference for the whole model is required.
Use closed balls. Write $X$ for the Hellinger completion and keep
$\mathcal P\subseteq X$ marked in any application where membership
matters.

**The completion consists of laws.** A Cauchy sequence has the
probability mixture with weights $2^{-j}$, $j\ge1$, as a reference.
Its roots are Cauchy in $L^2$ and converge to a nonnegative unit
vector. Squaring gives the limiting probability on the original
space. This proves completeness of the ambient space and identifies
$X$ with the Hellinger closure. A rule for assigning a functional or
an attained likelihood maximum to a new point requires separate
justification.

**Every finite distance matrix comes from a Hilbert space.** Use the
vectors $\sqrt{p}/\sqrt2$ against a finite mixture. To embed all of
$X$ at once, choose a base law $P$ and form the kernel
$$
 G_P(Q,S)=\tfrac12[H(P,Q)^2+H(P,S)^2-H(Q,S)^2].
$$
Every finite submatrix is positive semidefinite by the vector
calculation. Take the completion of the formal span modulo zero
norm with this Gram kernel. It realizes $X$ isometrically, sends $P$
to zero and is minimal when the images span densely. The construction
is unique up to a linear isometry after fixing the origin.

For a sequence $P_n\in X$ consider
$$
 X_n=(X,d_n,P_n),\quad d_n=\sqrt n\,H,\qquad
 E_n(Q)=Q^{\otimes n}.
$$
On bounded $d_n$ distances the product affinity satisfies
$$
 \rho(E_n(Q),E_n(S))=(1-d_n(Q,S)^2/n)^n
                 =e^{-d_n(Q,S)^2}+o(1) .                         \tag{1}
$$
Also $\mathrm{TV}(E_n(Q),E_n(S))\le\sqrt2\, d_n(Q,S)$, where
total variation is the supremum over events. This follows from
Cauchy–Schwarz and $1-(1-H^2)^n\le nH^2$. These two estimates
explain both the scale and the compactness argument below.

## Comparing neighborhoods with different points

A metric tangent here means a **subsequential** pointed limit.
At a fixed law use $P_n=P$. With freely moving centers we also
allow limits called weak tangents in metric geometry. We work with
proper limits, meaning that closed bounded balls are compact. We
need only local control on each fixed magnified radius in the rows.

Here is an explicit version of pointed Gromov–Hausdorff convergence.
For every $R>0$, find relations $C_n$ between $X_n$ and a pointed
proper space $(T,d,o)$, with errors $\epsilon_n\to0$ that may depend
on $R$. Require

1. $(P_n,o)\in C_n$ and both projections cover their respective
   closed balls of radius $R$,
2. the projections lie in the balls of radius $R+\epsilon_n$,
3. for any $(Q,x),(S,y)\in C_n$,
   $|d_n(Q,S)-d(x,y)|\le\epsilon_n$.

The small slack at the outer radius matters. For instance a point
at distance $1+1/n$ converges to a point at distance one, yet the
exact closed unit balls can miss it in every row. This convention
also permits replacing the completed model by the original dense
model, taking centers in the original model or approximating the
centers to $o(1/\sqrt n)$. At each fixed $n$ use approximations
arbitrarily close in $H$ and (1)'s total variation bound. No assertion
about the equality of fixed-radius balls before and after completion
is needed.

For a **statistical tangent** attach a law $F_x$ to each $x\in T$
on a common standard Borel space. Require the same relations to
admit Markov kernels $A_n,B_n$, one in each direction, such that
$$
 \sup_{(Q,x)\in C_n}\max\{
   \mathrm{TV}(A_nE_n(Q),F_x),\
   \mathrm{TV}(B_nF_x,E_n(Q))\}\longrightarrow0 .                 \tag{2}
$$
Thus ordinary Le Cam comparison is performed on a common index set
given by the relation itself. Each kernel works for **all** its pairs.
It can depend on the center and radius. The unknown law cannot be an
input to the kernel. No measure or prior on the index set is needed.

Only identifications up to a pointed isometry and zero Le Cam
distance on bounded restrictions will matter. In fact two limits
of the same sequence match in this sense. Compose their relations
through the rows on increasing radii with errors tending to zero,
allowing one unit of slack to make the matches. Take a diagonal
subsequence of the matches of a countable dense set in the first
limit, using properness in the second. This gives a pointed isometry
into the second. It is onto since every bounded point there has
bounded preimages along the relations, with a convergent subsequence
in the first limit. The distortions force the prescribed image.
Composed kernels give distance zero on every finite subset of the
dense set. The continuity bound below and finite nets then give
distance zero on each bounded restriction.

## Compactness theorem

The following conditions are equivalent.

* **Uniform local doubling.** Some $N<\infty$ and $r_0>0$ work for
  all centers of $X$. Every ball of radius $0<r\le r_0$ can be
  covered by $N$ balls of radius $r/2$ with centers in $X$.
* **Metric compactness under magnification.** Along every sequence
  of sample sizes tending to infinity and every choice of centers,
  some subsequence admits a proper metric tangent.
* **Joint compactness under magnification.** The preceding assertion
  holds with statistical tangents.

More precisely **every** sequence having a proper metric limit has
a further statistical limit over that very space, even without a
global doubling assumption. Every metric limit embeds isometrically
as a closed subset of a separable Hilbert space. Its statistical
limit satisfies
$$
 \rho(F_x,F_y)=e^{-d(x,y)^2},\qquad
 \mathrm{TV}(F_x,F_y)\le\sqrt2\,d(x,y).                           \tag{3}
$$
In particular the experiment recovers the tangent metric by taking
the square root of minus log affinity.

### The metric argument

Iterate doubling. For each integer $k\ge1$, once $k/\sqrt n\le r_0$,
the radius $k$ ball in $X_n$ admits a $2^{-k}$ net of bounded
cardinality depending only on $k,N$. Choose net points in that
ball by covering at half the desired radius and retaining one
point of each nonempty intersection. Pad with the base point and
include it as the first label. Ignore finitely many rows per level.

By diagonal extraction all distances among the countably many net
labels have limits. Identify labels at zero limiting distance and
complete to obtain $T$. It is proper. For $k>R+1$ the level $k$ net
covers all limiting labels in the radius $R+1/2$ ball within
$2^{-k}$ by passage to the minimum of finitely many distances.
Completion gives the same bound on the radius $R$ ball. This gives
total boundedness at all precisions.

For fixed $k>R+1$ match each point of the two radius $R$ balls to
the opposite copy of a nearby level $k$ label. Include the base
pair. Distortion and radius excess are bounded by $2^{1-k}$ plus
the maximum distance error on that finite net. Take $k$ to infinity
slowly along the extracted sequence. This gives the required
relations. Every finite Gram matrix at the limiting origin is a
limit of positive semidefinite matrices. The earlier Hilbert
construction therefore applies, with separability from the nets
and closed image from completeness.

Conversely if doubling fails at arbitrarily small scales there are
$r_j\downarrow0$ and centers with more than $j$ points separated
by more than $r_j/2$ in the radius $r_j$ ball. Choose greedily
where $j$ half-balls cannot cover. Take $n_j$ nearest to $r_j^{-2}$.
Then $\sqrt{n_j}r_j\to1$, giving unbounded packing at separation
$1/3$ inside a bounded magnified ball. Its images contradict total
boundedness of any proposed proper limit. Rounding also shows that
integer sample sizes detect all metric magnifications $r^{-1}$
as $r\downarrow0$, up to a factor tending to one.

### The statistical argument

Suppose metric convergence is given. By increasing radii sufficiently
slowly we can use relations on radii tending to infinity with
distortion tending to zero. Fix countably many dense points $t_j$
in the limit, including the origin. Choose a matching $Q_{nj}$ for
each eventually covered point, using the center for any missing
points. Write $L_{nj}=E_n(Q_{nj})$.

Mix the **product laws** with fixed strictly positive weights $w_j$
summing to one. Under this mixture the vector of relative densities
takes values in the compact metrizable box $\prod_j[0,1/w_j]$.
Its distributions have a weakly converging subsequence. Against
the resulting probability on the box, coordinate $j$ is a
nonnegative density of integral one by bounded continuity. Use
these densities to define $F_{t_j}$.

Couple the two box distributions with coordinates converging almost
surely by the Skorokhod representation theorem. The experiment on
each box is equivalent to the original list by observing the density
vector and using the conditional mixture law given it in reverse.
Condition the coupling in each direction. For label $j$ the total
variation error is at most half the expected absolute coordinate
difference, tending to zero simultaneously on each finite list.
Standard Borel spaces ensure the required conditional laws exist.

The coordinate root products are bounded continuous. Equation (1)
gives (3) on the list. Extend to $T$ by total variation completeness
and continuity of affinity. Conversely any kernels satisfying (2)
force (3) by data processing in both directions and continuity.
Thus the claimed distance formula also applies to other realizations.

Finally fix $R$ and a finite $\eta$ net from the dense list for
the radius $R+1$ ball. For every pair $(Q,x)$ matched within
the radius $R$ comparison choose a net point with $d(x,t_j)\le\eta$.
Distortion in the expanding relations gives
$d_n(Q,Q_{nj})\le\eta+o(1)$. Use the finite-list kernels.
The worst error on these pairs is bounded by their finite-list
error plus $2\sqrt2\,\eta+o(1)$ by contraction. Let $\eta\downarrow0$.
One may restrict the expanding relations to pairs with at least one
coordinate of radius at most $R$, preserving both covers. This proves
(2) and finishes the theorem.

## Which limits can occur?

Every finite restriction of a statistical tangent is **infinitely
divisible as an experiment**. For every positive integer $b$ it is
equivalent to $b$ independent copies of some experiment on those
same labels. To see this, match the finite set and split the sample
into $b$ equal blocks of size $\lfloor n/b\rfloor$. Drop fewer than
$b$ observations and simulate them from the center for the reverse
kernel. The cost is $O(\sqrt{b/n})$ on a bounded radius by (1).
Extract a convergent subsequence of the single block experiments
by the finite-mixture argument. Products of their kernels cost at
most $b$ times the single-block error. The resulting power is
equivalent to the specified restriction. The argument also works
on the countable dense list and then on bounded sets.

Thus the earlier [Gaussian and Poisson theory](../evaluations/2026-12-14-hellinger-energy.md)
applies to each finite restriction. The [representation theorem](structure.md)
puts all the restrictions on a common mark space. The
[converse construction](gaussian.md#realizing-the-prescribed-limit)
shows that properness, the affinity identity and finite-restriction
infinite divisibility already suffice for realization along a sequence
of magnifications in some iid model.

## Fixed and moving centers

* If the metric limit at $P$ exists along the full sequence, its
  pointed isometry type is unchanged by every constant rescaling.
  Compare $n$ with $\lfloor c^2 n\rfloor$ for $c>0$ and use uniqueness.
  This does not select a coherent group of dilation maps.
* If $P_n$ is moved to $Q_n$ at bounded magnified distance with matched
  points tending to $x$, the same tangent is obtained with origin $x$.
  Restrict the original relations at a larger radius, insert $(Q_n,x)$
  and use (3). This is why moving toward a face on the sampling scale
  can change a pointed answer.
* Uniform local doubling guarantees subsequences, without implying
  uniqueness or a common inference rule. In (2) the same kernel must
  serve the whole local ball, but centers for different balls can
  still require different kernels.

## Which experiments occur along the full sequence?

There is an exact answer **across models at fixed centers**.
Let $(T,d,o)$ be proper and let $F_x$ on a standard Borel space
have affinity $e^{-d(x,y)^2}$. The following conditions are equivalent.

1. Some iid model has this joint limit at a fixed center along all
   integer sample sizes.
2. For every integer $k\ge1$ there is a bijection $D_k:T\to T$
   fixing $o$ such that
   $$
    d(D_kx,D_ky)=\sqrt k\,d(x,y),\qquad
    (F_{D_kx})_x\simeq(F_x^{\otimes k})_x .
   $$
   Here $\simeq$ means zero Le Cam distance on each bounded set.

In words, taking independent copies of the experiment must amount
to magnifying its index space. There is no requirement to choose
the similarities coherently.

**Necessity.** Group $kn$ observations into $k$ blocks of size $n$.
Use the $n$-row matches, multiplying all distances on both sides by
$\sqrt k$ and taking products of the kernels. The distortion grows
by $\sqrt k$ and the total variation cost by at most $k$. This
gives $(T,\sqrt k\,d,o,F^{\otimes k})$ as another limit of the
$kn$ rows. Since the center is the same, uniqueness gives exactly
the indicated pointed isometry and equivalence.

**Sufficiency.** Use the laws $F_x$ themselves on the closed unit
ball of $T$ as a compact one-observation model. Their Hellinger
distance is $\sqrt{1-e^{-d(x,y)^2}}$. At sample size $n$ match
$F_x$ to $D_nx$. The resulting labels cover the radius $\sqrt n$
ball. Magnified distances are related to their matched distances
$t$ by $t\mapsto\sqrt{n(1-e^{-t^2/n})}$, tending uniformly to
the identity on bounded sets. Bounded images imply bounded $t$,
by inverting this formula. Restrict to pairs where at least one
radius is at most $R$ to obtain both covers with vanishing slack.
Condition 2 gives arbitrarily accurate kernels on these pairs.
The fixed center is $F_o$.

In particular a proper pointed Hilbert subset occurs as a metric
limit at a fixed center along all sample sizes exactly when it admits
the indicated pointed similarities for every integer $k$. Necessity
uses just the metric part of the proof. For sufficiency take its
Gaussian shift. Each similarity divided by $\sqrt k$ extends to an
orthogonal map of the minimal span by polarization. Thus the Gaussian
sum has the required shifted means after a change of basis. Equivalently
the Gaussian weighted affinities agree on every finite set, which
suffices by finite nets. The [rotating arc](gaussian.md#one-metric-tangent-and-a-continuum-of-statistical-tangents)
shows why existence of a realization says little about convergence
in a given model.
