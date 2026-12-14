# Which metric tangents force a Gaussian experiment?

[Programme](README.md) · [Magnification and convergence conventions](tangents.md) ·
[Sources and proof status](sources.md) · 14 December 2026

**Answer.** Embed the pointed metric tangent isometrically in its
smallest closed affine Hilbert space. Take its closed convex hull.
If that hull fills the space, the metric forces a Gaussian shift.
If the hull is smaller, the same shape admits both a Gaussian and a
non-Gaussian realization. The distinction concerns what can be deduced
from the metric alone.

The full line forces Gaussianity. The half-line permits a Poisson
component. More generally, the decisive property is whether a
nonconstant continuous affine functional on the ambient span can
be nonnegative on the entire tangent.

## Precise statement

Let $(T,d,o)$ be proper, nonempty and isometrically embeddable in
Hilbert space. Write $v_x\in V$ for the minimal real Hilbert embedding,
$v_o=0$ and $\overline{\operatorname{span}}\{v_x:x\in T\}=V$.
All this is determined by the distances via the [Gram construction](tangents.md#start-with-the-laws).
Use iid sampling, $H^2=1-\rho$ and the [pointed convergence convention](tangents.md#comparing-neighborhoods-with-different-points).
The following are equivalent.

1. $\overline{\operatorname{conv}}\{v_x:x\in T\}=V$.
2. In every model and along every sequence of centers and sample sizes
   with this metric limit, the local experiments converge under any
   expanding metric matches restricted to bounded sets to the
   unit Gaussian shift with means
   $\sqrt8\,v_x$.
3. Every statistical tangent over this metric space is Gaussian up
   to equivalence on bounded restrictions.

For a separable infinite dimensional $V$ observe independent unit
normals in an orthonormal basis with the indicated mean coordinates.
This avoids positing a $V$-valued normal with identity covariance.
Separability follows from properness. The singleton case is included.

A Gaussian conclusion here concerns the experiment on its actual
index set. It does not imply that the set of means is linear,
that coordinate scores exist or that maximum likelihood is efficient.

## The directions that must be Gaussian

There is a stronger statement even when the hull is smaller. Write
$C=\overline{\operatorname{conv}}\,v(T)$ and take its lineality space
$$
 L=\{h\in V:C+th=C\text{ for every }t\in\mathbb R\}.
$$
This is a closed linear subspace, directly by composition and
continuity of translations. Every statistical tangent splits into

* an independent unit Gaussian shift with means $\sqrt8\,\Pi_Lv_x$,
* an experiment depending only on $\Pi_{L^\perp}v_x$.

Thus any pair whose difference lies in $L$ has a Gaussian binary
experiment. For **each** pair whose difference is outside $L$, some
realization has a non-Gaussian binary experiment on that pair.
Different pairs may use different realizations.

**Proof.** In the [common representation](structure.md) the set
$\{v:f+Jv\ge0\text{ almost everywhere}\}$ is closed and convex.
Closedness follows by almost everywhere subsequence convergence
for $L^2$ increments. It contains $C$. Since $0\in C$, for any
$h\in L$ we have $f\pm mJh\ge0$ for every positive integer $m$.
Outside one null set these inequalities and finiteness of $f$
force $Jh=0$. The Poisson observation therefore depends only on
$\Pi_{L^\perp}v_x$. Polarization of the norm identity gives
$\langle Ah,Ak\rangle=\langle h,k\rangle$ for $h\in L$, $k\in V$.
Splitting the Gaussian observation orthogonally along $A(L)$
gives the claimed independent factor. Equivalently use
$A=(I-J^*J)^{1/2}$ in a basis adapted to $L$.

If $C=V$ then $L=V$. All subsequential statistical limits are the
same Gaussian shift up to equivalence. Given any expanding matches
with vanishing distortion, the
[statistical compactness proof](tangents.md#the-statistical-argument)
applies along every subsequence with those matches. If the Le Cam
errors on a bounded restriction stayed bounded away from zero on
some subsequence, further extraction and composition with the
equivalence kernels on a slightly larger ball would contradict
that bound. This proves condition 2 from condition 1. Condition 2
implies condition 3 by uniqueness. The hull test uses the entire
tangent, including points arbitrarily far from the origin.

## What happens if the hull is smaller?

For $h=v_x-v_y$ outside $L$ there is $c\in C$ and $t\in\mathbb R$
with $c+th$ outside $C$. If $C\ne V$, at least one such pair
exists by density of the span. Separate $c+th$ strictly from $C$
by the Hilbert projection theorem. With the appropriate sign there are
a unit vector $u$ and a real $b$ such that
$$
 f(x)=b+\langle u,v_x\rangle\ge0
$$
on $T$ with $b+\langle u,c+th\rangle<0$. Hence
$\langle u,h\rangle\ne0$ and $f(x)\ne f(y)$.
Consider two experiments indexed by $x$.

* $G$ observes the full Gaussian shift with mean $\sqrt8\,v_x$.
* $J$ observes a Gaussian shift with mean $\sqrt8\,\Pi_{u^\perp}v_x$
  and independently a Poisson count of mean $2f(x)^2$.

Both have pairwise affinity $e^{-d(x,y)^2}$. Indeed the Poisson
affinity with means $\lambda,\mu$ is
$\exp(-(\sqrt\lambda-\sqrt\mu)^2/2)$, by summing the square roots
of the mass functions. Nonnegativity makes $\sqrt{f(x)^2}=f(x)$.
Both experiments have roots of every integer order. Divide
Gaussian means by $\sqrt k$ and Poisson rates by $k$. From $k$
observations the scaled sum of the normals and the total count
suffice. Independent Gaussian residuals and conditional multinomial
splitting give the reverse kernels.

The experiments are inequivalent whenever $f$ changes. For such a
pair, if one mean is zero the Poisson laws have a support difference.
Otherwise their negative log affinity with weights $1-t,t$ is
$$
 (1-t)\lambda+t\mu-\lambda^{1-t}\mu^t .
$$
Its fourth derivative is strictly negative on $(0,1)$ for distinct
positive means. A Gaussian pair contributes a quadratic polynomial
in $t$, so the joint transform for $J$ cannot agree with that of
any Gaussian shift. Weighted affinities are invariant under two-way
approximation by kernels by the [transform argument](../evaluations/2026-12-14-tangent.md#weighted-affinities-and-compact-parameter-sets).

It remains to show that these really occur as magnifications of
iid models. The next construction does this simultaneously for a
larger class.

## Realizing the prescribed limit

**Converse theorem.** Let $(T,d,o)$ be a proper pointed space carrying
laws $F_x$ on a standard Borel space with $\rho(F_x,F_y)=e^{-d(x,y)^2}$.
Assume for each finite restriction and each positive integer $k$
there is a standard Borel experiment whose $k$-fold product is
equivalent to that restriction. Equivalence here may mean zero
Le Cam distance. Then there is a compact countable model of laws,
a **fixed** law in it and a sequence of integer sample sizes giving
$(T,d,o,F)$ as their joint tangent. The metric of the model can be
chosen to depend only on $(T,d,o)$ and the selected nets and scales.

**Construction.** For $j\ge1$ choose a finite $1/j$ net $S_j$
of the closed radius $j$ ball in $T$, including $o$. Let $a_j$
be the minimum positive distance to $o$ in that list, using one
if there are no noncentral points. Choose increasing integers $n_j$
so fast that $j/\sqrt{n_j}\to0$ and
$$
 \frac{j+1}{\sqrt{n_{j+1}}}
 \le \frac{\min(a_j,1)}{(j+1)^2\sqrt{n_j}}.                       \tag{1}
$$
Take an $n_j$th root experiment $R_{j,x}$ on $S_j$. Invariance of
affinity under equivalence and tensorization give
$\rho(R_{j,x},R_{j,y})=\exp(-d(x,y)^2/n_j)$.

One observation lives in the countable product of these spaces.
Take the base law $P=\bigotimes_j R_{j,o}$. Add one law $Q_{j,x}$
for each $x\in S_j\setminus\{o\}$ by replacing **only** coordinate
$j$ by $R_{j,x}$. These are probabilities on a standard Borel space.
A common Borel coding into the real line is possible if desired.
Within level $j$ the squared Hellinger distance is
$1-\exp(-d(x,y)^2/n_j)$, including distances to the base. Between
different levels $j,k$ it is
$$
 1-\exp\{-d(x,o)^2/n_j-d(y,o)^2/n_k\}.
$$
Thus all geometry in the construction is independent of the choice
of the prescribed experiment. Level radii tend to zero, proving
compactness.

**Verification.** At sample size $n_j$ all later levels have
magnified radii at most $1/(j+1)^2$ by (1). All earlier nonempty
levels escape every fixed ball. In fact their untransformed radii
$d(x,o)/\sqrt{n_k}$ for $k<j$ are at least $j^3/\sqrt{n_j}$ by
(1) and nested separation. The ratio
$\sqrt{1-e^{-t^2}}/t$ is bounded below for the bounded range of
these radii. On level $j$,
$\sqrt{n_j(1-e^{-d^2/n_j})}\to d$ uniformly for bounded $d$,
and bounded magnified radii imply bounded $d(x,o)$ by the same
lower bound. Match the visible level to its own labels and match
all later levels to $o$. Also match points of the target radius
$R$ ball to nearest net representatives within $1/j$. Keep only
pairs where at least one radius is at most $R$. This gives the
relations of the metric theorem with vanishing slack.

Projecting the $n_j$ observations to coordinate $j$ and simulating
the other independent coordinates gives exact equivalence on this
level and the base. By choice of the root the resulting experiment
has distance zero from $F$ on $S_j$. Use kernels within $1/j$
of the infima. The total variation errors incurred by adjoining
the later levels and filling out the net tend uniformly to zero
by the bounds in (1)–(3) of the [compactness proof](tangents.md).
This proves the converse.

Applying the construction to $G$ and $J$ with identical nets and
scales gives **isometric entire models** with inequivalent statistical
tangents. This proves that condition 3 implies condition 1 in the
opening theorem.
It also gives a purely geometric classification. The possible
proper metric tangents of arbitrary iid models along subsequences
are exactly the proper pointed subsets of Hilbert space up to
isometry, since the Gaussian prescription works for every such
space. The converse permits very sparse models. It asserts neither
uniqueness of the tangent nor realization by a smooth family.

## A full sequence for cones

Suppose $v(T)$ is closed under all positive dilations. For instance
take a half-plane. Then $C$ is a cone and a separating functional
as above can use $b=0$, since a negative linear value anywhere would
become arbitrarily negative under dilation. In this case both $G$
and $J$ occur along **all** sample sizes at one fixed center in
their respective models.

Indeed take their laws directly as the one-observation models,
restricted to the closed unit ball of $T$ with center $o$. They
are compact and isometric for $H^2=1-e^{-d^2}$. Match $v_x/\sqrt n$
to $v_x$. The bound $d(x,o)\le\sqrt n$ eventually covers every
bounded set. Also $\sqrt{n(1-e^{-d(x,o)^2/n})}$ approaches $d(x,o)$
uniformly on bounded sets and bounded magnified radii imply bounded
$d(x,o)$. The same formula for pairs proves metric convergence.
The sufficient sums described above give exactly $G$ or $J$ on
the matched labels. On the half-plane the parallel direction always
gives a Gaussian observation. The inward direction can give a count.


## A coin with two geometrically identical ends

Take all probability measures on a two-point space giving heads at
most as much mass as tails. Both ends of this arc have the same
pointed metric geometry, even before magnification. Indeed their
root vectors $(\sqrt{P(H)},\sqrt{P(T)})$ trace a circular arc of
angle $\pi/4$. Reflection in the bisector is a chord isometry
exchanging the all-tails law with the fair coin. Both metric
tangents are the half-line.

Here is a calculation using intrinsic radius $s=\sqrt n H(P,Q)$
from either end. Angular displacement is
$\delta=\arccos(1-s^2/n)=\sqrt2\,s/\sqrt n+O_R(n^{-3/2})$
for $0\le s\le R$. The magnified distance between two such trials
tends uniformly to $|s-t|$ by the chord formula.

* At all tails, the head probability is
  $\sin^2\delta=2s^2/n-s^4/n^2$. The count converges to
  $\mathrm{Pois}(2s^2)$ uniformly in total variation by the
  binomial–Poisson bound and continuity in the intensity. The count
  is sufficient, as its positions are conditionally uniform.
* At the fair coin the head probability is
  $\sin^2(\pi/4-\delta)=1/2-\sqrt2\,s/\sqrt n+O_R(n^{-3/2})$.
  The probabilities stay away from zero and one, so bounded
  derivatives make the [fourth-root remainder](../evaluations/2026-12-14-tangent.md#recognizing-a-gaussian-limit)
  $O_R(1/n)$. The compact Gaussian criterion gives the experiment
  $N(\sqrt8\,s,1)$, taking the sign toward tails.

Each experiment has affinity $e^{-(s-t)^2}$. The Poisson limit can
emit a positive count under $s>0$ that is impossible at $0$.
Gaussian shifts have mutually absolutely continuous laws.

## One metric tangent and a continuum of statistical tangents

Even a **fixed center in one compact connected model** can have this
ambiguity. For $0<r\le e^{-1}$ define
$$
 \theta(r)=\tfrac\pi4(1+\sin(\log\log(1/r))),\qquad
 z(r)=r(\cos\theta(r),\sin\theta(r)),\qquad z(0)=(0,0).
$$
One observation consists of independent variables with laws
$N(\sqrt8\,z_1(r),1)$ and $\mathrm{Pois}(2z_2(r)^2)$.
Use as center the law at zero. The affinity formula is exact,
$$
 H^2(P_r,P_t)=1-e^{-\|z(r)-z(t)\|^2}.
$$
The model is a compact arc, even bi-Lipschitz to an interval.
Indeed $\|z(r)-z(t)\|\ge|r-t|$ by radii, $|r\theta'(r)|\le\pi/4$,
and chord distance and Hellinger distance are comparable here.

Put $r=s/\sqrt n$. On $0\le s\le R$,
$$
 \sup_{s\le R}\|\sqrt n\,z(s/\sqrt n)
     -s(\cos\theta(1/\sqrt n),\sin\theta(1/\sqrt n))\|\to0.          \tag{2}
$$
On $[\eta,R]$ the change inside the sine is
$\log(1-\log s/\log\sqrt n)\to0$ uniformly. Below $\eta$ the error
is at most $2\eta$. Also the magnified radius
$\sqrt{n(1-e^{-s^2/n})}$ approaches $s$ uniformly on bounded sets
and its boundedness implies bounded $s$. Hence (2) gives convergence
to the same metric ray along the **whole** sequence.

Experimentally the scaled normal sum and total count are exactly
sufficient. On any subsequence with $\theta(1/\sqrt n)\to\theta$
they yield on bounded sets the independent observations
$$
 N(\sqrt8\,s\cos\theta,1),\qquad
 \mathrm{Pois}(2s^2\sin^2\theta).                                  \tag{3}
$$
Indeed (2) and the affinity formula for the two sufficient variables
give uniform total variation convergence. All angles in $[0,\pi/2]$
occur since $\log\log\sqrt n$ increases without bound with increments
tending to zero. The conclusions include pure Gaussian and pure
Poisson limits after dropping common noise. These experiments are
pairwise inequivalent. For $s>0$, the largest probability at $s$
of an event impossible at zero is $1-e^{-2s^2\sin^2\theta}$, the
mass off the zero-count support. This quantity is determined by
the limit of the binary weighted affinities as the weight of the
origin decreases to zero, by dominated convergence. A pointed
isometry of the ray must fix every radius.

Thus uniqueness and self-similarity of the metric tangent, even
with a one-dimensional doubling model, leave room for a continuum
of statistical limits. The convex hull test says exactly when
such non-Gaussian behavior is impossible from the shape alone.

## Numerical checks

Run `python3 dev/research/geometry/check_tangents.py` from the
repository root. At $s=1$ the two coin calculations check
$n\int(\sqrt p-\sqrt q)^2=2$ at both ends. At $n=262144$ their
fourth-root remainders are approximately $1.999996$ and
$9.54\times10^{-7}$. For the rotating arc the script works at
real scales specified by $\log\log\sqrt n$ and checks a finite
grid of distances. At weight $1/2$ on $s=1$ versus zero, the
negative log affinity is always one. At weight $1/4$ it ranges
from $1/2$ to $3/4$. These calculations illustrate the constants.
The uniform limits and the integer subsequence argument are analytic.
