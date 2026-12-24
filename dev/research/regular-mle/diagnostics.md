# Finite CDF coordinates at a fixed truth

[Recovery audit](recovery.md) · [Projected graphs](strict.md#2-intrinsic-geometry) · [An empirical CDF restriction for likelihood fits](cdf-fit.md)

Written mathematics. This tests the quantitative claim in the recovery audit. All constants, neighborhoods and selected cuts may depend on the truth and model. No new Lean verification or priority claim.

Let $P$ belong to a dominated set $\mathcal Q$ of laws on the line. Put $s=\sqrt p$, $h_Q=\sqrt q-s$, $H_Q=\|h_Q\|_2$, and $S=\{p>0\}$. Thus $h_Q$ is half the doubled chord. For bounded $f$ write $\Delta_f(Q)=Qf-Pf$. The identity behind all the tests is
$$
 \Delta_f(Q)=2\langle fs,h_Q\rangle+\int f h_Q^2\,d\mu.
 \tag{1}
$$
The last term is bounded by $\|f\|_\infty H_Q^2$. We use cuts $f_t=1_{(-\infty,t]}$ at continuity points of $P$, from any fixed countable dense subset of those points.

## 1. An exact intrinsic criterion

**Theorem.** There is a finite list of cuts and a finite constant $C$ with
$$
 H_Q\le C\max_j|\Delta_{f_{t_j}}(Q)|\qquad(Q\in\mathcal Q)
 \tag{2}
$$
if and only if both conditions hold.

* Whenever $Q_n\Rightarrow P$ within the model, $H_{Q_n}\to0$.
* There is no sequence with $0<H_{Q_n}\to0$ for which
  $1_S h_{Q_n}/H_{Q_n}\rightharpoonup0$ weakly in $L^2(\mu)$.

The second condition alone is equivalent to (2) on some Hellinger neighborhood. It concerns the part visible under $P$. No labels, chart, dimension or compactness of normalized chords are assumed.

**Proof.** The span of $f_t s$ is dense in $L^2(S,\mu)$. Indeed a vector orthogonal to it gives a finite signed measure with density $gs$ whose CDF vanishes on a dense set, hence everywhere by right continuity. Thus $gs=0$ almost everywhere. The visible normalized chords have norm at most one. Consequently convergence of their inner products with all the cut vectors to zero is equivalent to weak convergence to zero by approximation. By (1) this is exactly vanishing of each normalized cut discrepancy on a shrinking sequence.

If no finite local bound holds, use the first $n$ cuts and choose $0<H_{Q_n}\le1/n$ with each discrepancy smaller than $H_{Q_n}/n$. This gives the forbidden sequence. Conversely such a sequence defeats every fixed finite local bound, even using arbitrary bounded functions. For the global assertion (2) forces the first condition by weak convergence at the selected continuity points. If both conditions hold, any failure of (2) gives a sequence matching the first $n$ cuts to within $H_{Q_n}/n\le\sqrt2/n$. It converges weakly to $P$ by monotonicity and the CDF criterion, then in Hellinger distance, contradicting the second condition. Finally each cut discrepancy is bounded by total variation and hence by $H_Q$. ∎

**Bounded observables.** The same proof works for a countable sequence of bounded functions whose products with $s$ span a dense subspace on $S$, provided convergence of the test integrals is equivalent to weak convergence at $P$ for the global result. One may instead take that convergence as the definition of the observation topology. For local results only density matters. Arbitrary discontinuous observables need not respect weak convergence.

**Application to this catalogue.** The [existing topology theorem](../law-closure/topology.md#a-criterion-for-the-whole-catalogue) supplies the first condition for every ordinary continuous truth in the respective continuous family and for the fixed count lattice. For the second it suffices that for some finite-dimensional $T\subset L^2(S,\mu)$
$$
 \|(I-\Pi_T)h_Q\|=o(H_Q).
 \tag{3}
$$
Indeed the projected unit chords approach norm one, while weak convergence to zero would force all their finitely many coordinates to vanish. Both (U-H) and (U-S) imply (3). Thus **once intrinsic tangency on the entire local model is established, the global cut inequality needs no separate parameter recovery proof**. Checking tangency only on a selected patch leaves a genuine gap.

## 2. Exactly d local cuts and statistical reachability

Let $d=\dim T>0$ in (3). Choose $d$ cuts such that
$A:T\to\mathbb R^d$, $Au=(\langle f_{t_j}s,u\rangle)_j$ is invertible, by the span argument. Write $D(Q)$ for their discrepancies, $d_Q=2h_Q$, $v_Q=\Pi_T d_Q$. Then
$$
 D(Q)=A v_Q+o(H_Q),\qquad
 d_Q=A^{-1}D(Q)+o(H_Q).
 \tag{4}
$$
The inverse has values in $T$. This gives the local anchored bound with $d$ cuts by absorption. It also recovers the first-order chord from observable probabilities. If every direction in $T$ is statistically reachable then fewer than $d$ scalar bounded tests cannot give a linear lower bound locally. Otherwise a nonzero kernel direction of their first-order map could be reached at scale $1/\sqrt n$, contradicting (1) and the bound.

**Reachability test.** Restrict $Q$ to a fixed sufficiently small Hellinger ball on which the local lower bound holds. For any $u\in T$ there exist $Q_n$ with $\sqrt n\,d_{Q_n}\to u$ if and only if
$$
 \operatorname{dist}\big(Au,\sqrt n\,D(\mathcal Q\cap B_\rho)\big)\to0 .
$$
One direction follows from (4). In the other choose approximations within $1/n$ of the infimum. The local lower bound forces $H_{Q_n}=O(n^{-1/2})$, so the scaled error in (4) vanishes. Thus a whole neighborhood in the cut image suffices. For a cone use only its targets and retain the outer approximation requirement in (G). An unrestricted cut image could include spurious matches from distant laws.

**Pairwise version.** Under flat secants relative to $T$, (4) improves to
$$
 d_Q-d_R=A^{-1}(D(Q)-D(R))+o(H(Q,R))
$$
uniformly as both endpoints approach $P$. The quadratic difference in (1) is bounded for cuts by $(H_Q+H_R)H(Q,R)$ by factoring. Apply the same linear map and bound the normal part by flat secants. Conversely this displayed reconstruction forces flat secants by projecting off $T$. It implies local injectivity on laws and a pairwise Lipschitz inverse. The anchored version alone gives neither.

## 3. When the cuts prove chart coverage

Suppose an open $d$-parameter patch $P_h$ through $P$ is Hellinger continuous near zero, with injective doubled-root derivative $J$ at zero. Set $T=\operatorname{range}J$. Two-sided differentiability forces $T$ to vanish off $S$. Choose cuts as above using this candidate $T$, without assuming (3) for other trials.

**Sufficient test.** If the $d$ cuts jointly distinguish laws on some Hellinger neighborhood of $P$ in the whole model, every sufficiently small patch around zero covers a Hellinger neighborhood.

**Proof.** Write $g(h)=(AJ)^{-1}D(P_h)=h+o(|h|)$. On any sufficiently small closed ball of radius $r$ its error is at most $r/2$, and all patch laws there are in the injectivity neighborhood. For $|z|\le r/2$ the continuous self-map $h\mapsto z+h-g(h)$ has a fixed point by Brouwer. Thus the patch cut image contains a neighborhood. Every sufficiently Hellinger-close trial has such a cut vector, so joint injectivity identifies it with a patch law. The derivative lower bound on the patch gives $|h|\le C H_Q$ for the representative. ∎

**Equivalence for strict charts.** With strict differentiability of the patch, coverage implies flat secants by the [graph argument](strict.md#2-intrinsic-geometry), hence joint injectivity of these same cuts by the pairwise version. Thus local injectivity of a rank-matched cut vector is an exact coverage test in this setting. For a constrained patch the image may have holes. In that case add local inclusion in the feasible cut image. Adding arbitrarily many extra coordinates to obtain injectivity also loses the open-image argument.

A simple sufficient certificate for injectivity uses crossings. On a common interval of positive continuous densities, $d$ interior cuts with equal CDFs give zero integral of the difference on each of $d+1$ bins. If a distinct pair has at most $d$ zeros in the interval, every bin must contain an interior zero, impossible. Check common support and nonempty bins. For beta, the log ratio is $a+b\log x+c\log(1-x)$, whose derivative has at most one zero unless constant. Gamma gives $a+b\log x+cx$ and normal gives a quadratic. Any two interior cuts distinguish each of these full two-parameter families globally. The same zero counts for nonzero score combinations times the density give rank of these cuts. A fixed strictly increasing location-scale CDF also gives immediate inversion from two distinct interior cuts by applying the base quantile. Holds can use the larger identifiable family and its continuous inverse.

## 4. Attempts to break it

1. **Full-rank patch and Hellinger recovery alone do not globalize the bound.** On $[0,1]$ take uniform $P$, a small linear density patch $1+t(2x-1)$, and remote trials $1+a\sin(2\pi n x)$ for fixed $0<a<1$. The latter converge weakly to $P$ with positive constant Hellinger distance by periodicity. They miss every small Hellinger ball. No finite list of continuity cuts controls them. In fact their differences integrate to zero asymptotically against every fixed bounded observable by the Riemann–Lebesgue lemma.
2. **A one-sided nonzero root derivative can be invisible.** On two cells take $P=(1,0)$ and $Q_t=(1-t^2,t^2)$ for $t\downarrow0$. The root derivative is $(0,1)$, $H\sim t$ and all bounded discrepancies are $O(t^2)$. This explains the support restriction. Even with full support take densities $1+n^{-1}\sin(2\pi n x)$ at the uniform truth. Here $H\asymp1/n$, yet every fixed cut discrepancy is $O(n^{-2})$. Weak convergence upgrades to Hellinger convergence within this model, while the second condition fails.
3. **Anchored control misses a competing sheet.** On three cells take $p=(1,1,1)/3$, $u=(1,-1,0)$ and $v=(0,1,-1)$. Include both $p+tu$ and $p+tu+t^2v$ for small signed $t$. The first cut after cell one reads $t$ on both, and $H\asymp|t|$. Both have the same tangent, (3) holds, and all tangent directions are reachable. Nevertheless the straight patch misses the curved one. Secants at equal $t$ tend in direction to a multiple of $v$ in root coordinates, outside the tangent line. Two cuts distinguish every law but cannot force coverage by this one-dimensional patch.
4. **Even a pairwise Lipschitz inverse need not give flat secants.** Keep only $p+tu+t^2\sin(1/t)v$, extended at zero. Its first cut is still $t$. The curve is Lipschitz since the oscillatory coefficient has bounded derivative. Roots stay away from zero, so the same holds in Hellinger distance. Derivatives along $t=1/(2\pi n)$ have a nonvanishing transverse component. Arbitrarily short secants approximate them. First-order pairwise reconstruction in Section 2 is stronger than a bound by a constant.
5. **Filling is independent.** A coin restricted to success probabilities $1/2$ and $1/2\pm 2^{-j}$, $j\ge2$, has one perfectly identifying cut with a Lipschitz inverse. Scaled displacements cannot converge to a fixed nonzero target along all $n$ (compare $4^k$ and $2\cdot4^k$). See the [scale obstruction](intrinsic.md#independent-stress-tests).
6. **No global cut count from tangent dimension.** Start with the same one-dimensional uniform patch as in example 1. Add $N$ fixed remote densities each equal to one except on its own disjoint interval, where it is $1+a$ on the left half and $1-a$ on the right. Each discrepancy is zero unless a cut lies in that interval's interior. All finite remote trials are separated from truth, yet at least $N$ cuts are needed. This lower bound is for half-lines, not arbitrary bounded tests.

None of these tests determines the actual density versions used in a likelihood. Common-version and empirical assumptions remain necessary in the statistical argument.
