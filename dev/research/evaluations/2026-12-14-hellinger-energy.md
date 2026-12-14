# Hellinger energy and the Gaussian and Poisson parts of an experiment

14 December 2026 · [Tangent theorem](2026-12-14-tangent.md) ·
[Source comparison and theorem numbers](2026-12-14-tangent-sources.md#infinite-divisibility-and-poisson-components)

**Result.** On any finite set of hypotheses one can keep ordinary
finite measures on a compact simplex throughout the limit calculation.
The energy at equality gives the Gaussian distances. The energy away
from equality recovers the entire informative Poisson intensity.
For a binary experiment one scalar coordinate suffices. For three or
more hypotheses the location of the energy must retain the joint mark.

This is a change of coordinates in the classical theory of Janssen,
Milbrodt and Strasser (1985), abbreviated JMS. We give the argument
in the normalization $H^2=1-\int\sqrt{pq}$. References use printed pages.

## A joint convergence criterion

Use independent infinitesimal rows as in the [setting](2026-12-14-tangent.md#setting).
First take a fixed finite parameter set $F$ of size $m\ge2$. Assume
$\max_i H^2(P_{ni,j},P_{ni,k})\to0$ and bounded row sums of these
squared distances for every pair. Convergence of the sums is **not**
assumed here. These assumptions give JMS boundedness since the
product affinities stay bounded away from zero. Conversely under
infinitesimality boundedness implies bounded sums by taking logs.
Rows can be padded with trivial observations.

For each observation use the sum $\rho_{ni}=\sum_{j\in F}P_{ni,j}$
and the vector $x_{ni,j}=dP_{ni,j}/d\rho_{ni}$. This places marks
in the unit simplex $S$, with equality at $e=(1/m,\ldots,1/m)$.
Define on $S$
$$
 M_n=\sum_i(x_{ni})_\#\rho_{ni},\qquad
 w_{jk}(x)=(\sqrt{x_j}-\sqrt{x_k})^2,\qquad
 E_n^{jk}=w_{jk}M_n.                                               \tag{1}
$$
Here $\#$ denotes pushforward. The mass of $M_n$ at $e$ can always
be discarded. The mass of $E_n^{jk}$ is twice the row sum of squared
Hellinger distances. In the [mixed theorem](2026-12-14-tangent.md#the-mixed-limit)
the reference is the average, $u=mx$, so off equality
$M_n=m(u\mapsto u/m)_\#\nu_{n,F}$.

**Theorem.** The row experiments converge on $F$ in Le Cam distance
if and only if each $E_n^{jk}$ converges weakly as a finite measure
on the **full** simplex. With limits $E^{jk}$, set $W=\sum_{j<k}w_{jk}$.
The mixed limit consists of independent Gaussian and Poisson observations,
with
$$
 M=\frac{\sum_{j<k} E^{jk}}{W}\ \text{off }e,\qquad
 \lambda_j(dx)=x_j\,M(dx),\qquad
 \|m_j-m_k\|^2=4 E^{jk}(\{e\}).                                    \tag{2}
$$
Here $m_j$ denotes the Gaussian mean in unit noise, and $\lambda_j$
is the Poisson intensity. No mass at equality is included in $M$.
For compact parameter sets use (1) on all finite restrictions and
add the uniform equicontinuity required by the
[finite net argument](2026-12-14-tangent.md#weighted-affinities-and-compact-parameter-sets).

**Proof.** If the energy measures converge, their masses give the
limits $D_{jk}$ of the row sums. Since $W>0$ off $e$, division works
on every compact subset away from $e$ and gives vague convergence
of $M_n$ there. Thus $E^{jk}=w_{jk}M$ off $e$. The mixed theorem
applies, with
$$
 2D^G_{jk}=2D_{jk}-\int w_{jk}\,dM=E^{jk}(\{e\}).
$$
This proves (2). Conversely if the experiment converges, its pair
affinities converge by data processing and total variation continuity.
Taking logs gives convergence of the row sums by infinitesimality and
boundedness. The mixed theorem then gives vague convergence off $e$.
For each continuous test $f$, split $f=f(e)+(f-f(e))$. The constant
term uses convergence of masses. The second term can be cut off near
$e$ with arbitrarily small error by the uniform mass bound. This gives
weak convergence including the possible atom at $e$.

**Relation to JMS 4.4–4.9.** In their coordinates the signed measures
are $m(x_j-1/m)(x_k-1/m)M_n$. Write $K_{jk}$ for the atom at $e$
of their limits. Near $e$,
$w_{jk}=(m/4)(x_j-x_k)^2+o(\|x-e\|^2)$, and $\|x-e\|^2$ is bounded
by a constant times $W$ on $S$. Thus
$4E^{jk}(\{e\})=K_{jj}+K_{kk}-2K_{jk}$, agreeing with (2).
Conversely double centering the squared distances recovers $K$
since $K\mathbf1=0$. More explicitly, subtract the leading term
from each $w_{jk}$, integrate with a cutoff and use the same uniform
mass bound. This gives convergence of the squared coordinate contrasts
from convergence of (1). Double centering recovers all signed measures
since $\sum_j(x_j-1/m)=0$. This proves equivalence of the two tests.

## Binary recovery and projection from a larger experiment

Orient a pair as $(P,Q)$ with densities $p,q$ and set
$$
 r=\frac{p^{1/4}-q^{1/4}}{p^{1/4}+q^{1/4}},\qquad
 w(r)=\frac{8r^2}{1+6r^2+r^4}.
$$
Take $r=0$ where both vanish. Write $\mathcal E_n$ for the row sum
of the pushforwards of $(\sqrt p-\sqrt q)^2$ times the dominating
measure by $r$. For $m=2$, this is exactly (1) in a different
coordinate. The inverse on $[-1,1]$ is
$$
 x_P(r)=\frac{(1+r)^4}{(1+r)^4+(1-r)^4},\qquad x_Q=1-x_P .
$$
Substitution gives $w_{PQ}=w(r)$, including $w(\pm1)=1$.
Consequently if $\mathcal E_n\Rightarrow\mathcal E$, the sum of
the informative binary intensities is
$$
 M_{PQ}(dr)=\frac{1+6r^2+r^4}{8r^2}\,\mathcal E(dr)
 \quad(r\ne0).                                                       \tag{3}
$$
Their separate densities against this sum are $x_P,x_Q$.
The Gaussian squared distance is $4\mathcal E(\{0\})$. A common
Poisson observation with identical intensity under both hypotheses
is invisible and can be dropped. In particular (3) concerns the
minimal informative intensity, which can be smaller than the
intensity of a given physical point process.

**Projection rule.** For any subset $B\subset F$ with at least two
members, let $s_B=\sum_{j\in B}x_j$ and $y=x_B/s_B$ where $s_B>0$.
The restricted Lévy measure is the pushforward of $s_B M$ by $y$,
discarding $s_B=0$ and marks giving equality on $B$. Indeed the
restricted intensities are $y_j s_B\,dM$ and the Poisson transform
integrand is homogeneous of degree one. Equivalently this formula
holds in every row. A continuous test supported off equality on
the smaller simplex pulls back after multiplying by $s_B$ to a
continuous test, zero at $s_B=0$ and vanishing near $e$.
This proves passage to the limit. The Gaussian distances simply
restrict. For $B=\{j,k\}$ one obtains (3) since
$s_B w(r)=w_{jk}(x)$. Keeping only the separate projections loses
the coupling of marks, as the [parity example](2026-12-14-tangent.md#why-even-all-binary-experiments-can-miss-the-answer)
demonstrates.

## What binary checks determine

The next table assumes convergence. Apply the tests to **every**
pair for statements about a whole finite experiment.

| Feature | Test in the oriented binary measure $\mathcal E$ |
|---|---|
| Gaussian experiment | Supported on $\{0\}$ |
| Poisson experiment, with no informative Gaussian part | $\mathcal E(\{0\})=0$ |
| Finite activity of the Poisson part | $\int_{r\ne0}w(r)^{-1}\,d\mathcal E<\infty$ |
| Only support changes, with no Gaussian part | Supported on $\{-1,1\}$ |
| $Q_n^*$ contiguous to $P_n^*$ for the product laws | $\mathcal E(\{-1\})=0$ |
| Mutual contiguity | Both endpoint atoms vanish |

The zero measure permits the trivial experiment in several rows.
These are tests of properties. Even the full collection of binary
limits need not yield convergence of the joint experiment.

**Gaussian and Poisson tests.** No finite row has energy at zero.
In the limit the atom there is exactly
$$
 \lim_{\delta\downarrow0}\limsup_n\mathcal E_n\{|r|<\delta\}
 =\lim_{\delta\downarrow0}\liminf_n\mathcal E_n\{|r|<\delta\}
 =2D^G_{PQ}.                                                       \tag{4}
$$
Sandwich between open and closed intervals by weak convergence.
In particular finite rows must be examined *near* zero before
shrinking the neighborhood. With $z=dQ/dP$ on the $P$ support,
$r=(1-z^{1/4})/(1+z^{1/4})$. Near $z=1$ this is a smooth change of
variable with nonzero derivative, and the energy is
$(z-1)^2dP/(1+\sqrt z)^2$. Hence the iterated small-change integral
in JMS 6.9 equals $4\mathcal E(\{0\})$ for a converging pair, by
the same sandwich. Either orientation works near equality.

Conversely $\int r^2d\mathcal E_n$ is precisely the
[fourth-root remainder](2026-12-14-tangent.md#recognizing-a-gaussian-limit).
Its vanishing is equivalent to energy disappearing outside every
fixed neighborhood of zero. There $(\sqrt p-\sqrt q)^2$ is comparable
to $p+q$, so the two ordered probability tails in JMS 6.3 give the
same criterion. Using both orders detects mass off either support.
JMS 6.3 and 6.9 also classify arrays without convergence. Apply the
tests on each converging subsequence, using compactness on finite
sets. Their conclusion concerns **all weak accumulation points**.

**Activity.** Pairwise finiteness in (3) implies joint finiteness on
$F$. Indeed for every $x\ne e$ at least one unequal pair, chosen at
the largest and smallest coordinates, has $x_j+x_k\ge1/m$.
Consequently
$$
 M(S\setminus\{e\})/m \le
 \sum_{j<k}\int_{\{x_j\ne x_k\}}(x_j+x_k)\,dM
 =\sum_{j<k} M_{jk}([-1,1]\setminus\{0\}).
$$
The reverse finiteness implication follows from $x_j+x_k\le1$.
For infinite parameter sets this statement is per finite restriction.
See JMS 3.9 for the compound Poisson experiment terminology. The
Gaussian factor can be present even when every intensity is finite.

**Support changes.** The condition is also
$\int r^2 d\mathcal E_n\to 2D_{PQ}$ since $1-r^2\ge0$.
On $F$ it forces zero Gaussian distances and any two positive
coordinates of a mark to be equal, almost everywhere. Indeed unequal
positive coordinates give a strictly interior nonzero $r$ and
positive weight. Thus every informative mark is uniform on a
nonempty proper subset $A\subset F$. There are finitely many such
marks and each lies away from $e$. Equivalently observe independent
counts indexed by $A$, with means $c_A\mathbf1_{\{j\in A\}}$ under
$j$, where $c_A=M(\{x_A\})/|A|$ and $x_A$ is that uniform mark.
The reverse implication follows by projection. This characterizes
a whole class of non-Gaussian experiments by a scalar pairwise test.

**Contiguity.** The point $-1$ corresponds to positive $Q$ intensity
and zero $P$ intensity. If present, the event of at least one such
point separates the two limit laws in that direction. If absent,
the $Q$ intensity is absolutely continuous with respect to the
$P$ intensity. The square-root integral is finite by (2), so the
Poisson law under $Q$ is absolutely continuous with respect to the
one under $P$. To see this directly, partition into finite-intensity
pieces under both laws. The square roots of the successive finite
likelihood products are Cauchy in $L^2(P)$ since the tail affinities
are exponentials of minus half the corresponding tail root integrals.
The squares converge in $L^1$ to a density giving all the required
finite restrictions. Gaussian shifts here are equivalent. Apply
Strasser 18.11, p. 89, for the directed assertion and 61.1–61.3,
p. 305, for all fixed pairs. Endpoint atoms may arise by concentration
of energy near the endpoint even with equivalent laws in each row.

## Two cautions about quantifiers in the printed statements

These are checks of the statements as printed in the 1985 volume.
They do not assume any conclusion about subsequent corrections.

**JMS 6.11, p. 54.** For a converging array the activity test above
agrees with the iterated tail bound. For example sum the two ordered
tail counts and let the threshold tend to zero after the row limit.
On a compact set away from equality the mark measures converge
vaguely. For small positive thresholds the sum is sandwiched between
the combined masses with $|r|>C\epsilon$ and $|r|\ge c\epsilon$
for fixed positive constants, by the smooth ratio transform near
one. The bounds converge to the same off-zero mass in the iterated
limit. For multiple accumulation points the full-sequence limsup
in (2) and (3) of that theorem requires a **uniform** bound on
activity over the limits for each finite restriction. Finiteness
at each limit separately, as in (1), is weaker.

Here is a counterexample to the latter implication. Set
$k=1+v_2(n)$, where $v_2$ counts factors of two in the integer $n$.
In row $n$ take $n$ iid Poisson observations with means
$k/n$ or $(\sqrt k+1)^2/n$. The product experiment is equivalent
to its total count since conditional splitting is multinomial
under either law. Its affinity is always $e^{-1/2}$ and the
single-observation affinity $e^{-1/(2n)}$. The array is bounded
and infinitesimal, even with converging Hellinger energy.

Every subsequence admits a further subsequence with $k$ fixed or
$k\to\infty$. Fixed $k$ gives a compound Poisson experiment with
finite intensities $k,(\sqrt k+1)^2$. For $k\to\infty$ the limit
is Gaussian. Indeed with weight $a$ on the second hypothesis and
$d=2\sqrt k+1$, the negative log affinity of the totals is
$$
 k+ad-k(1+d/k)^a\longrightarrow 2a(1-a).
$$
This proves convergence by the finite transform criterion. All
limit Poisson factors thus have finite activity, including zero
for the Gaussian limit. But along each fixed $k$ subsequence the
likelihood ratio on one count in one observation tends to $1+d/k$,
and the sum of its probabilities under the first hypothesis tends
to $k$. For each $\epsilon<d/k$ the full-sequence limsup of the
tail sum is at least $k$. Taking $\epsilon\downarrow0$ makes it
infinite. This pinpoints the difference between following one
converging subsequence and taking a limsup over the whole array.

**JMS 17.6, pp. 142–143.** For ordered parameters, condition (2) on
p. 140 controls simultaneous changes of separated increments in
the Poisson part. Binary convergence from a single reference still
leaves the angles between Gaussian shifts undetermined. For example,
take $T=\{0,1,2,3\}$ and $n$ iid unit normals with means
$a_{n,t}/\sqrt n$, where $a_n=(0,1,2,3(-1)^n)$. This is a bounded
infinitesimal Gaussian array. The joint tail condition (2) holds
since the mark mass away from equality vanishes by JMS 6.2.
Each binary experiment relative to zero is constant up to equivalence
by sufficiency of the scaled sum and reflection. Yet the affinity for
the pair $(2,3)$ alternates between $e^{-1/8}$ and $e^{-25/8}$.
There is no joint convergence. Thus the implication using just one
reference and (2) as printed needs further hypotheses. JMS 17.4
separately imposes additivity of squared distances for independent
Gaussian increments. For the general problem retain all pairwise
Gaussian distances and the joint marks in (1).
