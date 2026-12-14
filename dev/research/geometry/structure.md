# One Gaussian and Poisson representation for the whole tangent

[Programme](README.md) · [Compactness](tangents.md) ·
[What the shape forces](gaussian.md) · [Sources](sources.md) · 14 December 2026

The [finite experiment theorem](../evaluations/2026-12-14-tangent.md#the-mixed-limit)
gives a different simplex of Poisson marks for each finite list of
laws. Here we put all the points of a proper metric tangent in **one**
experiment. This lets us ask which directions can affect the counts.

## Representation theorem

Use the [iid conventions](tangents.md#start-with-the-laws). Let
$(T,d,o)$ be a proper pointed Hilbert subset with minimal embedding
$v:T\to V$ sending $o$ to zero. Then the possible statistical
tangents over $T$, up to equivalence on bounded sets, are exactly
the following independent observations.

* A Gaussian shift with mean $\sqrt8\,A v_x$ and unit noise.
* A Poisson random measure with intensity $2(f+Jv_x)^2\,d\nu$.

Here $(S,\nu)$ is a standard Borel mark space with a sigma-finite
measure. The measurable function $f$ is nonnegative and finite
almost everywhere, possibly **outside** $L^2(\nu)$. The bounded
linear maps $A$ into a separable real Hilbert space and
$J:V\to L^2(\nu)$ satisfy
$$
 \|Ah\|^2+\|Jh\|^2=\|h\|^2\quad(h\in V),\qquad
 f+Jv_x\ge0\quad \nu\text{-almost everywhere for each }x\in T.       \tag{1}
$$
Interpret Gaussian noise by independent standard normals in a
countable orthonormal basis. Intensities only require a choice of
representative for each label. There is no assertion that evaluating
$Jh$ at one mark defines a continuous functional of $h$.

In particular one can choose any contraction $J$ satisfying the
positivity condition and take $A=(I-J^*J)^{1/2}$. Different
descriptions can represent equivalent experiments. The theorem
classifies what is possible across models and subsequences.

## A common mark space

Start from a statistical tangent with laws $F_x$. Choose a countable
dense list $x_j$ containing $o$, allowing repetitions. As in the
[compactness argument](tangents.md#the-statistical-argument), match
it on increasing balls. Write $P_{nj}$ for the matched **one-observation**
laws, using the center for missing labels. For fixed $j,k$,
$nH^2(P_{nj},P_{nk})\to d(x_j,x_k)^2$ and product experiments on
each finite list converge to the corresponding $F$ restriction.

Use a probability mixture $M_n=\sum w_jP_{nj}$ with fixed positive
weights and the vector $u_j=dP_{nj}/dM_n$. Work in the compact
metrizable box $K=\prod_j[0,1/w_j]$ and put
$$
 S=K\setminus\{\mathbf1\},\qquad
 \nu_n=n\,\mathcal L_{M_n}(u)|_S,\qquad
 D_{jk}(u)=\tfrac12(\sqrt{u_j}-\sqrt{u_k})^2.
$$
Then $\int D_{jk}\,d\nu_n\to d(x_j,x_k)^2$. Some mass can escape
toward $\mathbf1$. There is another subtlety. Even though
$\sum w_ju_j=1$ in every row, the infinite sum can drop in a
coordinatewise limit. A whole constant vector below one could
escape detection by all the differences $D_{jk}$.

Choose weights to bound the mass directly by deviations from one.
Put $C_j=\sup_n\sqrt n H(P_{nj},P_{n1})<\infty$ and take
$w_j$ proportional to $2^{-j}/(1+C_j^2)$. By concavity of the
square root,
$$
 \int(\sqrt{u_j}-1)^2\,d\nu_n
 =2nH^2(P_{nj},M_n)
 \le 2\sum_k w_k(C_j+C_k)^2<\infty
$$
uniformly in $n$ for each $j$. Every compact set away from
$\mathbf1$ is covered by finitely many coordinate deviations bounded
away from zero. Thus masses there are uniformly bounded. By vague
subsequence compactness on the locally compact second countable
space $S$ obtain a Radon limit $\nu$. This argument only needs local
mass bounds. Constant marks, if present, give common noise and can
be discarded. No barycenter identity for the limiting marks is needed.

## Recovering the experiment

Write $v_j=v_{x_j}$. Monotone approximation from below by compactly
supported cutoffs gives, for any finitely supported real coefficients,
$$
 \int\left|\sum_j c_j(\sqrt{u_j}-\sqrt{u_o})/\sqrt2\right|^2 d\nu
 \le \left\|\sum_j c_j v_j\right\|^2.                               \tag{2}
$$
Here $u_o$ denotes the coordinate for the chosen origin. Indeed
the integrals against $\nu_n$ converge to the right side by
polarization of their squared distances. Consequently
$Jv_j=(\sqrt{u_j}-\sqrt{u_o})/\sqrt2$ defines a linear contraction
on the dense span and extends to $V$. Take $f=\sqrt{u_o/2}$.
Positivity extends to each $x$ by taking a sequence of list points
tending to $x$ and an almost everywhere convergent subsequence of
the $L^2$ increments. This proves (1) with $A=(I-J^*J)^{1/2}$.

For a finite list and weights $\alpha_j\ge0$ summing to one, set
$$
 b_\alpha(u)=\sum_j\alpha_j u_j-\prod_j u_j^{\alpha_j},\qquad
 g_\alpha=b_\alpha-4\sum_{j<k}\alpha_j\alpha_kD_{jk}
$$
with $0^0=1$. The [Taylor estimate](../evaluations/2026-12-14-tangent.md#recognizing-a-gaussian-limit)
holds on these coordinates even without normalization. In detail,
when all participating coordinates are within $\epsilon<1/2$ of
one, expand about their common arithmetic mean $a$. The quadratic
terms of both expressions being subtracted are
$\sum_{j<k}\alpha_j\alpha_k(u_j-u_k)^2/(2a)$.
The cubic error is at most $C\epsilon\sum_{j<k}D_{jk}$, since
deviations about $a$ are bounded by the largest pair difference.
Thus $\int g_\alpha\,d\nu_n\to\int g_\alpha\,d\nu$ by cutting off
a neighborhood of $\mathbf1$, using vague convergence elsewhere
and then letting $\epsilon$ decrease to zero. Integrability for
$\nu$ follows from (2) and local finiteness.

One-observation weighted affinity is $1-\int b_\alpha\,d\nu_n/n$.
Taking the $n$th power gives limiting negative log affinity
$$
 4\sum_{j<k}\alpha_j\alpha_k\|A(v_j-v_k)\|^2+
 \int b_\alpha\,d\nu.                                               \tag{3}
$$
These are exactly the Gaussian and Poisson contributions with
intensities $u_j\,d\nu$, including when some labels give zero
intensity. For the Poisson formula first exhaust $S$ by sets of
finite measure on which the finitely many intensities are bounded.
The finite formula follows from the Poisson generating functional.
The restricted densities relative to the mixture of the full laws
are bounded conditional expectations, converging to the full
densities by martingale convergence. This gives the formula on
$S$ by bounded convergence of root products and monotone convergence
of the nonnegative exponents. Point patterns can be encoded on
a countable product of spaces of finite counting measures by
partitioning into the successive differences of the exhaustion.

The [weighted affinity argument](../evaluations/2026-12-14-tangent.md#weighted-affinities-and-compact-parameter-sets)
identifies each finite experiment, including all faces of the
weight simplex. For all $x,y$ the proposed experiment has affinity
$e^{-d(x,y)^2}$ by (1) and the half-weight formula. Both it and
$F$ therefore obey the same total variation modulus. Finite nets
from the dense list give equivalence on every bounded set, as in
the [statistical argument](tangents.md#the-statistical-argument).
This proves necessity.

## Converse

For any data satisfying (1) use a common countable partition of
$S$ into finite-measure sets on which $f$ is bounded. Every
intensity is finite on each piece since every increment is in
$L^2$. The independent experiment is thus defined on a standard
Borel space. The preceding affinity computation applies. For an
integer $k$ divide the means by $\sqrt k$ and the intensities by
$k$. From $k$ independent copies take the scaled Gaussian sum and
superpose the point patterns. Conditional Gaussian residuals and
independent uniform marking of individual points, with multiplicity,
supply the reverse kernel. These operations work on each countable
coordinate or piece. This gives roots of all integer orders. The
[realization construction](gaussian.md#realizing-the-prescribed-limit)
now gives an iid model realizing this experiment at a fixed center
along a subsequence. That construction uses only the affinity and
root properties, independently of the representation theorem.
