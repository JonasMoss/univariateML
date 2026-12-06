# TASK-657: right-triangle face

## Written analysis

Put $d=b_0-a_0>0$, $\lambda=2/d$, and $Y_i=n(b_0-X_i)$.
The dossier includes both endpoint modes in the fit domain, with the peak
density at the coincident endpoint. The coverage rows at both faces are open.
For the truth, $P(Y_i\le t)=2t/(nd)-t^2/(nd)^2$ for $0\le t\le nd$.
Consequently disjoint bounded windows have independent Poisson limiting
counts with means $\lambda$ times their lengths (multinomial rare-event
limit, or EdgeLaw with exponent 1). Write their ordered arrivals as
$0<y_1<y_2<\cdots$.

For $b=b_0+u/n, c=b_0-v/n$, a necessary support constraint is
$u\ge-y_1$; ordering requires $u+v\ge0$. A maximizing mode cannot be
strictly above the largest observation: reducing it toward that observation
increases all left-branch densities (and if the endpoint also coincides with
the mode, move both). Thus it suffices to take $v\ge y_1$.
With $a=a_0$ the common left-branch likelihood ratio is
$d^2/[(d+u/n)(d-v/n)]$ per observation. For a point with $Y_i<v$ the
correction relative to the extrapolated left branch is

$$
\frac{u+Y_i}{u+v}\frac{d-v/n}{d-Y_i/n}.
$$

On bounded local windows the second fraction tends to one uniformly, with
only a tight number of corrections. Hence the limiting criterion is
$$
 Q(u,v)=(v-u)/d+\sum_{y_j<v}\log((u+y_j)/(u+v)).
$$
An excluded observation, or a zero numerator with $u+v>0$, means
minus infinity. At $u=-y_1,v=y_1$ there are no corrections: the peak
convention is essential. This is not the ordinary jump-endpoint experiment:
if $v>y_1$, the optimum must have $u>-y_1$.

### Argmax and face probability

For fixed $u$, between successive arrivals the criterion is strictly convex
in $v$ whenever there is a right-branch point (second derivative
$k/(u+v)^2>0$); before the first arrival it increases linearly.
Thus candidates have $v=y_k$. The first candidate has unique optimizer
$u_1=-y_1$, value $H_1=2y_1/d$. For $k\ge2$ define
$$
 H_k=Q(u_k,y_k),\qquad
 \sum_{j<k}\left(\frac1{u_k+y_j}-\frac1{u_k+y_k}\right)=1/d.
$$
The left side is continuous strictly decreasing from infinity to zero on
$u>-y_1$, so the root exists and is unique. These candidates exhaust
global maximizers. To see the supremum is attained over finitely many
candidates, use the Poisson strong law $y_k/k\to1/\lambda$. For
$u_k/y_k\to r>0$ the root equation tends to
$\lambda[\log((r+1)/r)-1/(r+1)]=1/d$. The root is strictly positive
and finite, and comparison with fixed trial ratios on either side proves
convergence to it by monotonicity. At that root the limiting normalized
value is
$$
 H_k/y_k\to (1-r)/d+\lambda\int_0^1\log((r+s)/(r+1))\,ds
 = (1-r)/d+\lambda(r\log((r+1)/r)-1).
$$
This is strictly negative: $\log((r+1)/r)<1/r$ alone is insufficient;
substitute the root equation to get
$d H_k/y_k\to -1+2r/(r+1)=(r-1)/(r+1)<0$,
since the equation's left side at r=1 is
$\lambda(\log 2-1/2)<1/d$.
Thus $H_k\to-\infty$.

For $l<k$, condition on the first $k-1$ arrivals. The candidate
value $H_k(z)=\sup_{u>-y_1}Q(u,z)$ for $z>y_{k-1}$ is strictly
convex, not merely nonconstant. Indeed, at fixed feasible $u$ the
dependence on $z$ is linear minus $(k-1)\log(u+z)$, hence strictly
convex. At a convex combination of two different proposed arrivals,
evaluate at its unique maximizing $u$; strict convexity at that $u$,
then domination by the two endpoint profiles, proves strict convexity
of the optimized value. Thus the level set $H_k(z)=H_l$ has at most two
points. The next exponential spacing has a conditional density, so
the conditional probability of a tie is zero. This argument also
avoids any analyticity or implicit-function assumptions.
Countably many pairs give a.s. uniqueness. If $K=\arg\max_k H_k$,
the argmax law for the reported upper endpoint and mode is
$L=\mathcal L(u_K,-y_K)$, and the limiting face probability is
characterized by
$$
 p=P(H_1>\sup_{k\ge2}H_k).
$$
The event depends only on translated gaps $y_j-y_1$: translating arrivals
by $h$ translates $v$ by $h$, $u$ by $-h$, and adds $2h/d$
to all values. Rescaling arrivals by d removes d from this probability.

### Lower endpoint and globalization (written argument)

The left distance has CDF $t^2/d^2$; its critical coefficient is
$1/d^2$, not $2/d^2$. The centered inverse score at zero,
divided by $r_n=\sqrt{n\log n}$, has limit variance $1/d^2$
by Edge.critical_truth_clt. The derivative in the physical
left endpoint has the opposite sign of this score; critical curvature
divided by $r_n^2$ tends to $1/d^2$. Inverting yields variance $d^2$.
On right windows of length $M/n$ the inverse left score is bounded,
so the characteristic-function discrepancy on that rare set is
$O(1/r_n)$; the centered score mark has expectation tending to 1.
RareWindowMixed's bound therefore tends to zero. Applied to linear
combinations of finitely many window counts (and approximating locations
by grids), this gives independence of the Gaussian score and the
right Poisson process.

For global localization, first use the triangular compact confinement
(width bound and observations in two separated bands) and compact Wald
separation. The upper density envelope in TriangLimit already handles
candidate collision faces; the truth-specific positivity and identification
arguments need extension to this truth. Identifiability follows from
support endpoints and the strictly increasing affine density.
The log ratio is strictly separated by the square-root affinity for any
different candidate. Hence every competitor above the truth is consistent.

For a positive interior maximizer with distinct observations the mode
count bracket gives $n(b-c)/(b-a)=k+O(1)$, where k counts observations
strictly above c. On events where $v=n(b_0-c)$ grows without bound, the uniform relative tail empirical law on intermediate
windows gives $k/v\to\lambda$, hence $u/v\to1$.
(The relative law follows by geometric grids in tail probability and
binomial Chebyshev bounds, summed from expected count M upwards.)
The upper-endpoint score equation
$$
 \sum_{X_i>c}(b-X_i)^{-1}=n/(b-a)+k/(b-c)
$$
may assign points at the mode to either branch, since their contributions
cancel. Dividing by n, its left side tends to
$\lambda\int_0^1(1+s)^{-1}ds=\lambda\log 2$ by the same relative
empirical law and integration by parts, but the right side tends to
$2/d=\lambda$, a contradiction. This proves tightness of v, then of u
by the count bracket. On the face, both equal the sample maximum in
physical coordinates, so tightness is immediate.

For the left endpoint score, with u,v tight and a consistent, all but
O_p(1) observations use the left branch. The score equation differs
from $2n/(b_0-a)-(\sum_i(X_i-a)^{-1})=0$ by $O_p(1)$:
the denominator shifts are $O_p(1/n)$, and the right-branch
observations have bounded inverse left distances. Fixed local shifts
of the left endpoint have inverse score change asymptotic to
$r_n h/d^2$, by the generic critical-score and clearance estimates.
The root is trapped between fixed shifted endpoints with arbitrarily
high probability by monotonicity after subtracting the bounded smooth
term (its derivative O(n), negligible relative to critical curvature).
Equivalently use the fixed-curvature cutoff and inverse-change bounds
in TriangFit to absorb the smooth term. Taylor expansion uniformly on
bounded critical shifts then gives
$r_n(\hat a-a_0)=-d^2 S_n+o_p(1)$, where S_n is the centered inverse
score. In the right criterion one can hold a at this fitted value:
the edge ratio above holds with d replaced by $b_0-\hat a$, so the
same local edge criterion occurs.

Tightness restricts the maximizing candidates to a bounded window with
arbitrarily high probability. Conditional on a finite simple arrival
configuration there, each $k\ge2$ profile converges uniformly on compact
u intervals separated from the infeasible wall; near that wall its first
log factor diverges negatively, so no competitive maximizer approaches it.
The first candidate is exactly the face (at c=sample maximum, likelihood
strictly decreases in b above c). The finite-window profile gaps at the
unique limiting optimum are strictly positive. Joint convergence of
ordered arrivals and the Gaussian score therefore gives convergence of
the candidate index as well as the coordinates, proving the stated
product limit and $P(\hat c=\hat b)\to p$. Weak convergence of the
coordinates alone would not prove the latter atom statement.

Reflection $X\mapsto-X, (a,b,c)\mapsto(-b,-a,-c)$ preserves
the density even at collision endpoints and bijects the domain.
It bijects all maximizing sets; measurable reflected sequences remain
measurable. Thus the left collision result follows by swapping and
negating coordinates, with the same variance and face probability.


### Held-parameter consequences (written, not Lean)

- a held: the same profile and face probability, without the Gaussian
  coordinate. Confinement and the count contradiction are unchanged.
- b held at truth: set \(u=0\) in Q. A free mode is strictly below b
  almost surely (all observations below b; decrease c to their maximum
  to improve likelihood). Thus the face probability is zero, both for
  a held and for a free. The candidate criterion is
  \(H_k^{(0)}=y_k/d+\sum_{j<k}\log(y_j/y_k)\).
  By the Poisson strong law and the strong law for the log of uniform
  order statistics (or the exponential-spacing representation),
  \(H_k^{(0)}/y_k\to-1/d\). Conditional on earlier arrivals the candidate
  value is analytic and nonconstant, hence the same no-tie argument applies.
  Localization follows from the count bracket alone: if v diverges,
  the bracket would require \(v/d\sim 2v/d\). With a free the critical
  left-endpoint argument is unchanged.
- c held at b0: every observation is on the left branch almost surely.
  If b free, it equals c exactly by monotonicity of the density in b.
  With a free the remaining maximization is that of the rising triangular
  density and has the same critical Gaussian limit. With a held as well
  this gives an exact degenerate endpoint estimate.
- b and c held: again only the critical left endpoint remains.


## Formal progress (rechecked following reboot)

- `TriangFace.lean` (1,010 lines): exact face mass and inverse moment,
  critical edge and jump edge, Poisson box counts, critical score and
  square LLN, exact likelihood ratio, reflection of the full maximizing
  set, profile-score strict monotonicity, compact confinement and
  consistency for all global fits, face maximum and lower score.
  Fresh standalone check: **14.81 s, 2,065,420 KB**, exit 0.
- `TriangFaceRates.lean`: geometric-grid binomial concentration at
  the n scale, two-bin score contradiction (avoids integration of the
  empirical tail process), global upper endpoint/mode tightness, and
  critical lower endpoint tightness, without an interior-truth hypothesis.
  Fresh standalone check of these results (870 lines): **29.73 s,
  2,192,460 KB**, exit 0.
- The first run before suspension built the root with TriangFace imported
  successfully (13.11 s, 1,890,516 KB); the temporary root import was
  removed. The original dependency bootstrap took 452.04 s and peaked at
  2,184,832 KB, failing only on initial, subsequently repaired TriangFace
  proofs. The /tmp logs of this first run were lost in the reboot.

The upper localization uses grid ratio 101/100 and relative error
1/(100d). On windows shorter than d/100, the strict count lies between
1.95 nt/d and 2.05 nt/d. If nt/d >= 100 and the fitted width is within
1% of d, the mode count bracket forces the upper overshoot to be
at least .92t. Splitting the right score at t/2 bounds it by 1.9 n/d,
whereas the upper score equation and count bracket require more than
1.9 n/d. On the face, a large gap would imply a zero count in a window
whose grid lower bound is positive. This proves both right coordinates
are stochastically bounded at rate n. The left localization then uses
the existing two-scale inverse-change lemma, with fixed-cutoff
curvature absorbing the smooth score perturbations. No probabilistic
localization hypothesis is left in these two tightness theorems.


## Final mathematical and formal status

**Written target 1:** complete, including identification of the argmax,
the strict tie-level argument, characterization of the collision probability,
and the independence and reflection arguments. The calculation uses physical
coordinates \(n(b-b_0),n(c-b_0)\); the Poisson box machinery uses canonical
coordinates \((2/d)n(b_0-X)\). The conversion is multiplication by \(d/2\).
In particular the coefficient at the vanishing endpoint is \(1/d^2\),
the inverse-score variance and curvature constant are each \(1/d^2\),
and the physical lower-endpoint variance is \(d^2\).

**Lean target 2: complete.** The full all-free mixed-rate product
limit is `face_global_joint_limit`; the exact face-probability
limit is `face_global_atom_limit`. Both are consequences of the
stronger `face_global_augmented_limit`, which includes the indicator
of the exact parameter collision as a coordinate. The canonical
Poisson law, strong-law coercivity, almost-sure strict maximizer,
measurability, finite-grid approximation, and removal of the
fixed-window cutoff are proved. The two corresponding reflected
results are `left_face_global_joint_limit` and
`left_face_global_atom_limit`.

### Nonvacuous global-maximizer hypothesis

The master `GlobalFits` definition asks for a global maximum even
when the sample has a single observation. For this all-free family
the singleton likelihood is unbounded, so using that hypothesis
literally would make the theorem vacuous. The new `FaceGlobalFits`
asks only for almost-sure global maximization at all sufficiently
large sample sizes. All global consistency, rate, marginal and mixed
count-limit theorems below use this weaker hypothesis. Existence of
a measurable selector is not assumed in the proof of the limit for
each given measurable estimator sequence.

### New Lean modules

- `TriangFace.lean`: law calculations, both EdgeLaw instances,
  critical score, exact finite likelihood ratio, global compact
  confinement and Wald consistency with the collision truth.
- `TriangFaceRates.lean`: binomial tail-grid control, two-bin upper
  score contradiction, global n-rate for b and c, critical
  localization and linearization of a, and its Gaussian marginal.
- `TriangFaceArgmax.lean`: profile score root existence/uniqueness,
  strict optimized profile convexity and conditional zero tie mass;
  observed-mode theorem for every positive interior maximizing fit,
  exact first-candidate collision equivalence, finite-array local
  convergence and wall divergence, deterministic competitive
  profile limit and finite-index stability. The exact held-mode
  reduction is also proved.
- `TriangFaceMixed.lean`: finite-window characteristic error using
  `RareWindowMixed` at the critical rather than root-n rate; exact
  simultaneous box counts encoded by base-\((n+1)\) integer marks,
  joint Fourier/count convergence; transfer to the fitted lower
  endpoint using bounded Fourier marks and the global linearization.
  Reflection preserves both the sample law and the full eventual
  maximizing property; the opposite-face marginal and exact
  transition of coordinates and collision indicator are proved.

### Closure of the three previously open items

1. **Canonical Poisson argmax:** proved the count strong law,
   atomlessness of every pairwise profile tie, a uniform linear
   coercivity bound, measurable unique winner and physical argmax
   law, and eventual exact agreement of prefix and full winners
   in `TriangFacePoisson.lean`.
2. **Finite-grid configuration transfer:** proved count-vector/Gaussian
   joint convergence, canonical grid product masses, matched embeddings
   covering every point of the window with displacement at most the
   mesh, and eventual grid simplicity. These replace random-length
   ordered arrival lists. No separate arbitrary point-process topology
   lemma is needed for the final theorem. The actual finite likelihood
   comparisons and compactness argument prove convergence to the
   reference winner for every matched sequence of good samples.
3. **Global argmax and atom:** proved a high-probability good-sample
   event by the checked consistency and tightness results, then
   sandwich joint rectangle probabilities using the count events
   accepting *some* good sample with fit in the chosen output set.
   On every simple reference path with a strict winner in the window,
   any sequence of increasingly fine matching meshes and good samples
   has the same limiting coordinates and eventually the same exact
   face indicator. This forces rejection of the count event when the
   reference output lies outside the closure of the desired set.
   The cutoff tail and the complement-event argument give convergence
   for every pair of continuity sets. The product Pi-system theorem
   yields the augmented joint law, and projection gives the requested
   three-coordinate product law. The atom follows by taking the
   indicator in `Ioi (1/2)`, whose boundary has zero limiting mass.
   
There are **no open required Lean assertions** from the original
three targets. The optional held-coordinate stochastic limits
remain as written mathematics (apart from the exact held-mode
reduction stated below).

**Optional held rows:** written consequences above; in Lean
`held_right_mode_upper_exact` gives the exact collapse of a free
upper endpoint when the mode is held at the true right endpoint
and observations are strictly above the lower endpoint. The
more general held-coordinate stochastic limits were not formalized.


## Initial validation (four-module pass)

All four standalone checks passed with the requested CPU wrapper,
`nice -n 10`, `LEAN_NUM_THREADS=1`, `timeout 1200` and
`/usr/bin/time -f '%e s %M KB'`. Only one requested Lean invocation
was run at a time. The final results are:

| Module | Lines | Exit | Wall s | Peak RSS KB |
|---|---:|---:|---:|---:|
| TriangFace | 1021 | 0 | 4.12 | 2101444 |
| TriangFaceRates | 1064 | 0 | 13.26 | 2223516 |
| TriangFaceArgmax | 689 | 0 | 3.56 | 1806772 |
| TriangFaceMixed | 765 | 0 | 3.80 | 2068368 |

The slowest final module was TriangFaceRates, also the peak-memory
standalone module. The slowest surviving post-reboot exploratory
check was the initial unchanged rates recheck (29.73 s); the
largest recorded post-reboot iterative peak was 2,232,668 KB.
Early pre-reboot dependency and module checks are recorded above
from the surviving transcript, as the local logs were lost on
reboot.

**Final `lake build Asymptotics`: exit 0, 8742 jobs, 12.24 s,
1,853,824 KB peak RSS.** The temporary four root imports were
removed, and `git diff --exit-code dev/lean/Asymptotics.lean` passed.
No new Lean file contains a proof placeholder, an added axiom or
native evaluation. No C++/R/JS checks, no git writes, no board
edits, and no Mathlib rebuild were performed.

## Appendix: checked public theorem statements

The following are copied from the four checked modules (proof bodies
omitted; section variables and namespaces as in the source). The
100 declarations include deterministic support lemmas, not only the
statistical entry theorems. They do not include any of the unproved
final statements listed above.

### TriangFace.lean

```lean
theorem collision_right_density {a b x : ℝ} (hab : a < b)
    (hx : a ≤ x) (hy : x ≤ b) :
    density (a,b,b) x = 2/(b-a)^2*(x-a)

theorem collision_right_mass {a b z : ℝ} (hab : a < b)
    (hz : a ≤ z) (hzb : z ≤ b) :
    law (a,b,b) (Ioc a z) = ENNReal.ofReal ((z-a)^2/(b-a)^2)

theorem collision_right_support {a b : ℝ} (hab : a < b) :
    ∀ᵐ x ∂law (a,b,b), x ∈ Ioo a b

theorem collision_right_inverse_mean {a b : ℝ} (hab : a < b) :
    (∫ x, (x-a)⁻¹ ∂law (a,b,b))=2/(b-a)

theorem collision_right_cdf {w z : ℝ} (hw : 0 < w)
    (hz : 0 ≤ z) (hzw : z ≤ w) :
    (law (0,w,w)).real (Iic z) = z^2/w^2

theorem collision_right_edge {w : ℝ} (hw : 0 < w) :
    Edge.EdgeLaw (law (0,w,w)) (1/w^2) 2

theorem collision_right_edgeDensity {w : ℝ} (hw : 0 < w) :
    Edge.EdgeDensity (law (0,w,w)) (1/w^2) 2 (density (0,w,w))

theorem collision_left_mass {w z : ℝ} (hw : 0 < w)
    (hz : 0 ≤ z) (hzw : z ≤ w) :
    law (0,w,0) (Ioc 0 z) = ENNReal.ofReal (2*z/w-z^2/w^2)

theorem collision_left_distance_positive {w : ℝ} (hw : 0 < w) :
    ∀ᵐ x ∂law (0,w,0), 0 < x

theorem collision_left_cdf {w z : ℝ} (hw : 0 < w)
    (hz : 0 ≤ z) (hzw : z ≤ w) :
    (law (0,w,0)).real (Iic z) = 2*z/w-z^2/w^2

theorem collision_left_jump_edge {w : ℝ} (hw : 0 < w) :
    Edge.EdgeLaw (law (0,w,0)) (2/w) 1

theorem collision_right_box_counts {a b : ℝ} (hab : a < b)
    (s : IIDSample P (law (a,b,b))) {J : Type*} [Fintype J]
    (l r : J → ℝ) (hl : ∀ j, 0 ≤ l j) (hlr : ∀ j, l j ≤ r j)
    (hd : ∀ n : ℕ, Pairwise (fun j k ↦ Disjoint
      (Ioc (l j/Edge.scale (2/(b-a)) 1 n) (r j/Edge.scale (2/(b-a)) 1 n))
      (Ioc (l k/Edge.scale (2/(b-a)) 1 n) (r k/Edge.scale (2/(b-a)) 1 n))))
    (k : J → ℕ) :
    Tendsto (fun n ↦ P.real {ω | ∀ j, ((Finset.range n).filter
      (fun i ↦ b-s.obs i ω ∈ Ioc (l j/Edge.scale (2/(b-a)) 1 n)
       (r j/Edge.scale (2/(b-a)) 1 n))).card = k j})
      atTop (𝓝 (∏ j, (poissonMeasure (r j-l j).toNNReal).real {k j}))

theorem collision_right_critical_score {a b : ℝ} (hab : a < b)
    (s : IIDSample P (law (a,b,b))) (v : ℝ) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ Edge.score (law (0,b-a,b-a)) 2
      (Real.sqrt ((n:ℝ)*Real.log n)) n (fun i ↦ s.obs i ω-a) v)
      atTop id (fun _ ↦ P)
      (gaussianReal (-(1/(b-a)^2)*v) (1/(b-a)^2).toNNReal)

theorem collision_right_square_lln {a b : ℝ} (hab : a < b)
    (s : IIDSample P (law (a,b,b))) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦
      (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(Real.sqrt ((n:ℝ)*Real.log n))^2)
      atTop (fun _ ↦ 1/(b-a)^2)

theorem rising_density {a b c x : ℝ} (ha : a < c) (hb : c ≤ b)
    (hx : a ≤ x) (hc : x ≤ c) :
    density (a,b,c) x = 2/((b-a)*(c-a))*(x-a)

theorem falling_correction {a b c x : ℝ} (ha : a < c) (hb : c < b)
    (hc : c < x) (hx : x ≤ b) :
    density (a,b,c) x =
      (2/((b-a)*(c-a))*(x-a))*((b-x)/(b-c))*((c-a)/(x-a))

theorem upper_shrink_density {a b c x : ℝ} (ha : a < c) (hb : c < b)
    (hx : a < x) (hc : x ≤ c) :
    density (a,b,c) x < density (a,c,c) x

theorem rising_ratio {a b c B x : ℝ} (ha : a < c) (hb : c ≤ b)
    (hB : a < B) (hx : a < x) (hc : x ≤ c) (hxB : x ≤ B) :
    density (a,b,c) x / density (a,B,B) x =
      (B-a)^2/((b-a)*(c-a))

theorem edge_likelihood_ratio {n : ℕ} (x : Fin n → ℝ)
    {a b c B : ℝ} (ha : a < c) (hb : c ≤ b) (hB : a < B)
    (hx : ∀ i, a < x i ∧ x i ≤ b ∧ x i ≤ B) :
    likelihood x (a,b,c) / likelihood x (a,B,B) =
      ((B-a)^2/((b-a)*(c-a)))^n *
      ∏ i, if c < x i then ((b-x i)/(b-c))*((c-a)/(x i-a)) else 1

theorem upper_shrink_likelihood {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {a b c : ℝ} (ha : a < c) (hb : c < b)
    (hx : ∀ i, a < x i ∧ x i ≤ c) :
    likelihood x (a,b,c) < likelihood x (a,c,c)

theorem profile_derivative_strict {y z u v : ℝ} (hy : y < z)
    (hu : -y < u) (huv : u < v) :
    (v+y)⁻¹-(v+z)⁻¹ < (u+y)⁻¹-(u+z)⁻¹

theorem profile_score_strict {ι : Type*} (S : Finset ι) (hS : S.Nonempty)
    (y : ι → ℝ) {z u v : ℝ} (hy : ∀ j ∈ S, y j < z)
    (hu : ∀ j ∈ S, -y j < u) (huv : u < v) :
    (∑ j ∈ S, ((v+y j)⁻¹-(v+z)⁻¹)) <
      ∑ j ∈ S, ((u+y j)⁻¹-(u+z)⁻¹)

theorem profile_root_unique {ι : Type*} (S : Finset ι) (hS : S.Nonempty)
    (y : ι → ℝ) {z u v t : ℝ} (hy : ∀ j ∈ S, y j < z)
    (hu : ∀ j ∈ S, -y j < u) (hv : ∀ j ∈ S, -y j < v)
    (hu' : ∑ j ∈ S, ((u+y j)⁻¹-(u+z)⁻¹) = t)
    (hv' : ∑ j ∈ S, ((v+y j)⁻¹-(v+z)⁻¹) = t) :
    u = v

theorem collision_right_variance {a b : ℝ} (hab : a < b) :
    2 / leftSlope (a,b,b) = (b-a)^2

theorem reflect_maximizer {n : ℕ} {x : Fin n → ℝ} {a b c : ℝ}
    (hm : IsMaxOn (likelihood x) domain (a,b,c)) :
    IsMaxOn (likelihood (fun i ↦ -x i)) domain (-b,-a,-c)

theorem reflect_maximizer_iff {n : ℕ} {x : Fin n → ℝ} {a b c : ℝ} :
    IsMaxOn (likelihood x) domain (a,b,c) ↔
      IsMaxOn (likelihood (fun i ↦ -x i)) domain (-b,-a,-c)

theorem face_reciprocal_integrable {a b : ℝ} (hab : a<b) :
    Integrable (fun x ↦ (density (a,b,b) x)⁻¹) (law (a,b,b))

theorem domain_width_bound {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} {p q : Param}
    (hp : p ∈ domain)
    (hx : ∀ i, x i ∈ Ioo p.1 p.2.1) (hq : q ∈ domain)
    (hmax : likelihood x p ≤ likelihood x q) :
    q.2.1-q.1 ≤ 2*((n:ℝ)⁻¹*∑ i, (density p (x i))⁻¹)

theorem face_compact_containment {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (hm : FaceGlobalFits s m) :
    ∃ K : Set Param, IsCompact K ∧ K ⊆ domain ∧
      ∀ᵐ ω ∂P, ∀ᶠ n in atTop, m.estimate n ω ∈ K

theorem face_ratio_integrable_mean_le {a b : ℝ} {q : Param} (hab : a<b)
    (hq : q ∈ domain) :
    Integrable (fun x ↦ density q x / density (a,b,b) x) (law (a,b,b)) ∧
      (∫ x, density q x / density (a,b,b) x ∂law (a,b,b)) ≤ 1

theorem face_density_agreement_of_nonseparation {a b : ℝ} {q : Param}
    (hab : a<b) (hq : q ∈ domain)
    (hbad : 1 ≤ ∫ x, Real.sqrt (density q x/density (a,b,b) x) ∂law (a,b,b)) :
    density q =ᵐ[law (a,b,b)] density (a,b,b)

theorem face_density_agreement_volume {a b : ℝ} {q : Param} (hab : a<b)
    (hq : q ∈ domain) (he : density q =ᵐ[law (a,b,b)] density (a,b,b)) :
    density q =ᵐ[volume] density (a,b,b)

theorem face_density_identifiable {a b : ℝ} {q : Param} (hab : a<b)
    (hq : q ∈ domain) (he : density q =ᵐ[law (a,b,b)] density (a,b,b)) : q=(a,b,b)

theorem face_sqrt_ratio_strict {a b : ℝ} {q : Param} (hab : a<b)
    (hq : q ∈ domain) (hne : q ≠ (a,b,b)) :
    (∫ x, Real.sqrt (density q x/density (a,b,b) x) ∂law (a,b,b)) < 1

theorem face_compact_sqrt_separation {a b : ℝ} (hab : a<b)
    (K : Set Param) (_hK : IsCompact K) (hdom : K ⊆ domain)
    {z : Param} (hz : z ∈ K) (hne : z ≠ (a,b,b)) :
    ∃ (U : Set Param) (g : ℝ → ℝ), IsOpen U ∧ z ∈ U ∧
      Measurable g ∧ Integrable g (law (a,b,b)) ∧
      (∀ᵐ x ∂law (a,b,b), ∀ q ∈ K ∩ U, Real.sqrt (density q x / density (a,b,b) x) ≤ g x) ∧
      (∫ x, g x ∂law (a,b,b)) < 1

theorem domain_sqrt_ratio_competitive {n : ℕ} {x : Fin n → ℝ} {p q : Param}
    (hp : p ∈ domain)
    (hx : ∀ i, x i ∈ Ioo p.1 p.2.1) (hq : q ∈ domain)
    (hmax : likelihood x p ≤ likelihood x q) :
    (n:ℝ) ≤ ∑ i, Real.sqrt (density q (x i)/density p (x i))

theorem face_global_consistency {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (hm : FaceGlobalFits s m) : Consistent P m.estimate (a,b,b)

theorem face_at_sample_max {n : ℕ} (hn : 0<n) {a b : ℝ} (hab : a<b)
    (x : Fin n → ℝ) (hx : ∀ i, a<x i ∧ x i≤b)
    (hm : IsMaxOn (likelihood x) domain (a,b,b)) :
    ∃ i, x i=b

theorem feasible_left_strict {n : ℕ} {x : Fin n → ℝ} {a b c : ℝ}
    (ha : a<c) (hb : c≤b) (hpos : 0<likelihood x (a,b,c)) :
    ∀ i, a<x i ∧ x i≤b

theorem face_left_score_zero {n : ℕ} {a b : ℝ} (hab : a<b)
    (x : Fin n → ℝ) (hx : ∀ i, a<x i ∧ x i≤b)
    (hm : IsMaxOn (likelihood x) domain (a,b,b)) :
    (∑ i,leftRem (a,b,b) (x i))=∑ i,(x i-a)⁻¹

theorem lower_score_zero {n : ℕ} {a b c : ℝ} (ha : a<c) (hb : c≤b)
    (x : Fin n → ℝ) (hpos : 0<likelihood x (a,b,c))
    (hm : IsMaxOn (likelihood x) domain (a,b,c)) :
    (∑ i,leftRem (a,b,c) (x i))=∑ i,(x i-a)⁻¹
```

### TriangFaceArgmax.lean

```lean
theorem faceProfile_deriv {ι : Type*} (S : Finset ι) (hS : S.Nonempty)
    (y : ι → ℝ) {d z u : ℝ} (hy : ∀ j∈S,y j<z) (hu : ∀ j∈S,-y j<u) :
    HasDerivAt (faceProfile S y d z) (faceProfileScore S y z u-1/d) u

theorem faceProfile_root {ι : Type*} (S : Finset ι) (hS : S.Nonempty)
    (y : ι → ℝ) {d z : ℝ} (hd : 0<d) (hy : ∀ j∈S,y j<z) :
    ∃! u, (∀ j∈S,-y j<u) ∧ faceProfileScore S y z u=1/d

theorem faceProfile_strict_max {ι : Type*} (S : Finset ι) (hS : S.Nonempty)
    (y : ι → ℝ) {d z u v : ℝ} (hy : ∀ j∈S,y j<z)
    (hu : ∀ j∈S,-y j<u) (hv : ∀ j∈S,-y j<v)
    (hroot : faceProfileScore S y z u=1/d) (hne : v≠u) :
    faceProfile S y d z v<faceProfile S y d z u

theorem faceProfile_first_strict {ι : Type*} (y : ι → ℝ) {d z u : ℝ}
    (hd : 0<d) (hu : -z<u) :
    faceProfile (∅ : Finset ι) y d z u < faceProfile ∅ y d z (-z)

theorem faceProfile_expanded {ι : Type*} (S : Finset ι) (hS : S.Nonempty)
    (y : ι → ℝ) {d z u : ℝ} (hy : ∀ j∈S,y j<z) (hu : ∀ j∈S,-y j<u) :
    faceProfile S y d z u=(z-u)/d+(∑ j∈S,Real.log (u+y j))-
      (S.card:ℝ)*Real.log (u+z)

theorem faceProfile_z_strict {ι : Type*} (S : Finset ι) (hS : S.Nonempty)
    (y : ι → ℝ) {d u z₁ z₂ p q : ℝ}
    (hy : ∀ j∈S,y j<z₁) (hu : ∀ j∈S,-y j<u)
    (hz : z₁<z₂) (hp : 0<p) (hq : 0<q) (hpq : p+q=1) :
    faceProfile S y d (p*z₁+q*z₂) u <
      p*faceProfile S y d z₁ u+q*faceProfile S y d z₂ u

theorem faceProfile_optimized_strict {ι : Type*} (S : Finset ι) (hS : S.Nonempty)
    (y : ι → ℝ) {d z₁ z₂ u₁ u₂ um p q : ℝ}
    (hy : ∀ j∈S,y j<z₁) (hz : z₁<z₂) (hp : 0<p) (hq : 0<q) (hpq : p+q=1)
    (hu₁ : ∀ j∈S,-y j<u₁) (hu₂ : ∀ j∈S,-y j<u₂)
    (hum : ∀ j∈S,-y j<um)
    (hroot₁ : faceProfileScore S y z₁ u₁=1/d)
    (hroot₂ : faceProfileScore S y z₂ u₂=1/d) :
    faceProfile S y d (p*z₁+q*z₂) um <
      p*faceProfile S y d z₁ u₁+q*faceProfile S y d z₂ u₂

theorem faceProfile_no_three_ties {ι : Type*} (S : Finset ι) (hS : S.Nonempty)
    (y : ι → ℝ) {d z₁ z₂ z₃ u₁ u₂ u₃ H : ℝ}
    (hy : ∀ j∈S,y j<z₁) (h12 : z₁<z₂) (h23 : z₂<z₃)
    (hu₁ : ∀ j∈S,-y j<u₁) (hu₂ : ∀ j∈S,-y j<u₂)
    (hu₃ : ∀ j∈S,-y j<u₃)
    (hr₁ : faceProfileScore S y z₁ u₁=1/d)
    (hr₃ : faceProfileScore S y z₃ u₃=1/d)
    (h₁ : faceProfile S y d z₁ u₁=H)
    (h₂ : faceProfile S y d z₂ u₂=H)
    (h₃ : faceProfile S y d z₃ u₃=H) : False

theorem mode_midpoint_density {a b c x e : ℝ} (he : 0<e)
    (ha : a<c-e) (hb : c+e<b) (hx : a<x ∧ x<b)
    (hside : x<c-e ∨ c+e<x) :
    density (a,b,c) x*density (a,b,c) x <
      density (a,b,c-e) x*density (a,b,c+e) x

theorem interior_mode_observed {n : ℕ} (hn : 0<n) {a b c : ℝ}
    (ha : a<c) (hb : c<b) (x : Fin n → ℝ)
    (hx : ∀ i,a<x i ∧ x i<b)
    (hm : IsMaxOn (likelihood x) domain (a,b,c)) :
    ∃ i, x i=c

theorem face_atom_iff_max_mode {n : ℕ} (hn : 0<n) {a b c : ℝ}
    (ha : a<c) (hb : c≤b) (x : Fin n → ℝ)
    (hpos : 0<likelihood x (a,b,c)) (hm : IsMaxOn (likelihood x) domain (a,b,c)) :
    c=b ↔ ((∃ i,x i=c) ∧ ∀ i,x i≤c)

theorem face_log_remainder {t : ℝ} (ht : |t|≤1/2) :
    |Real.log (1+t)-t|≤2*|t|^2

theorem face_scaled_log_limit {x : ℕ → ℝ} {z : ℝ} (hx : Tendsto x atTop (𝓝 z)) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*Real.log (1+x n/(n:ℝ))) atTop (𝓝 z)

theorem faceLocal_tendsto {ι : Type*} (S : Finset ι)
    {y : ℕ → ι → ℝ} {Y : ι → ℝ}
    {d u v : ℕ → ℝ} {D U V : ℝ} (hD : 0<D)
    (hd : Tendsto d atTop (𝓝 D)) (hu : Tendsto u atTop (𝓝 U))
    (hv : Tendsto v atTop (𝓝 V)) (hy : ∀ j∈S,Tendsto (fun n ↦ y n j) atTop (𝓝 (Y j)))
    (hfeas : ∀ j∈S,0<U+Y j ∧ 0<U+V) :
    Tendsto (fun n ↦ faceLocal S (y n) (d n) (u n) (v n) n)
      atTop (𝓝 (faceProfile S Y D V U))

theorem faceLocal_wall {ι : Type*} [DecidableEq ι] (S : Finset ι)
    {j₀ : ι} (hj₀ : j₀∈S) {y : ℕ → ι → ℝ} {Y : ι → ℝ}
    {d u v : ℕ → ℝ} {D U V : ℝ} (hD : 0<D)
    (hd : Tendsto d atTop (𝓝 D)) (hu : Tendsto u atTop (𝓝 U))
    (hv : Tendsto v atTop (𝓝 V)) (hy : ∀ j∈S,Tendsto (fun n ↦ y n j) atTop (𝓝 (Y j)))
    (hwall : U+Y j₀=0) (hgap : 0<U+V)
    (hfeas : ∀ᶠ n in atTop, ∀ j∈S,0<u n+y n j ∧ y n j≤v n) :
    Tendsto (fun n ↦ faceLocal S (y n) (d n) (u n) (v n) n) atTop atBot

theorem finite_profile_winner_stable {ι : Type*} [Fintype ι]
    (H : ℕ → ι → ℝ) (L : ι → ℝ) (k : ℕ → ι) (k₀ : ι)
    (hlim : ∀ j,Tendsto (fun n ↦ H n j) atTop (𝓝 (L j)))
    (huniq : ∀ j, j≠k₀ → L j<L k₀)
    (hmax : ∀ᶠ n in atTop, ∀ j,H n j≤H n (k n)) :
    ∀ᶠ n in atTop,k n=k₀

theorem faceLocal_profile_limit {ι : Type*} [DecidableEq ι] (S : Finset ι)
    (hS : S.Nonempty) {y : ℕ → ι → ℝ} {Y : ι → ℝ}
    {d u v : ℕ → ℝ} {D U V : ℝ} (hD : 0<D)
    (hd : Tendsto d atTop (𝓝 D)) (hu : Tendsto u atTop (𝓝 U))
    (hv : Tendsto v atTop (𝓝 V)) (hy : ∀ j∈S,Tendsto (fun n ↦ y n j) atTop (𝓝 (Y j)))
    (hY : ∀ j∈S,Y j<V)
    (hfeas : ∀ᶠ n in atTop, ∀ j∈S,0<u n+y n j ∧ y n j≤v n)
    (hcomp : ∀ w : ℝ, (∀ j∈S,-Y j<w) → ∀ᶠ n in atTop,
      faceLocal S (y n) (d n) w (v n) n≤faceLocal S (y n) (d n) (u n) (v n) n) :
    (∀ j∈S,-Y j<U) ∧ faceProfileScore S Y V U=1/D ∧
      Tendsto (fun n ↦ faceLocal S (y n) (d n) (u n) (v n) n)
        atTop (𝓝 (faceProfile S Y D V U))

theorem held_right_mode_upper_exact {n : ℕ} (hn : 0<n) (x : Fin n → ℝ)
    {a b c : ℝ} {D : Set Param} (ha : a<c) (hb : c≤b)
    (hx : ∀ i,a<x i ∧ x i≤c)
    (hD : (a,c,c)∈D) (hm : IsMaxOn (likelihood x) D (a,b,c)) :
    b=c

theorem faceProfile_tie_null {ι : Type*} (S : Finset ι) (hS : S.Nonempty)
    (y : ι → ℝ) (d H : ℝ) (ν : Measure ℝ) [NullSingletonClass ν] :
    ν {z | (∀ j∈S,y j<z) ∧ ∃ u, (∀ j∈S,-y j<u) ∧
      faceProfileScore S y z u=1/d ∧ faceProfile S y d z u=H}=0
```

### TriangFaceMixed.lean

```lean
theorem faceChar_measurable (a b u : ℝ) (n : ℕ) : Measurable (faceChar a b u n)

theorem faceChar_norm (a b u : ℝ) (n : ℕ) (x : ℝ) : ‖faceChar a b u n x‖=1

theorem faceChar_prod {a b : ℝ} (hab : a<b) (s : IIDSample P (law (a,b,b))) (u : ℝ) (n : ℕ) (ω : Ω) :
    (∏ i ∈ Finset.range n,faceChar a b u n (s.obs i ω)) =
      phase (u*Edge.score (law (0,b-a,b-a)) 2 (rate n) n (fun i ↦ s.obs i ω-a) 0)

theorem faceChar_mean {a b : ℝ} (hab : a<b) (u : ℝ) :
    Tendsto (fun n ↦ ∫ x,faceChar a b u n x ∂law (a,b,b)) atTop (𝓝 1)

theorem face_rare_char {a b : ℝ} (hab : a<b) (M : ℝ) (hM : 0<M) (u : ℝ) :
    Tendsto (fun n : ℕ ↦ (n:ℝ) * (∫ x in Ioi (b-M/(n:ℝ)),
      ‖faceChar a b u n x-∫ y,faceChar a b u n y ∂law (a,b,b)‖ ∂law (a,b,b)))
      atTop (𝓝 0)

theorem face_window_mixed_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (M : ℝ) (hM : 0<M)
    (w : ℕ → ℝ → ℝ) (hw : ∀ n, Measurable (w n))
    (hz : ∀ (n : ℕ) x, x∉Ioi (b-M/(n:ℝ)) → w n x=0)
    (t : ℕ → ℝ) (q : ℝ)
    (hq : Tendsto (fun n ↦ P.real {ω | t n<∑ i ∈ Finset.range n,w n (s.obs i ω)})
        atTop (𝓝 q)) (u : ℝ) :
    Tendsto (fun n ↦ ∫ ω in {ω | t n<∑ i ∈ Finset.range n,w n (s.obs i ω)},
      phase (u*Edge.score (law (0,b-a,b-a)) 2 (rate n) n (fun i ↦ s.obs i ω-a) 0) ∂P)
      atTop (𝓝 ((q:ℂ)*charFun (gaussianReal 0 (1/(b-a)^2).toNNReal) u))

theorem law_neg (a b c : ℝ) :
    (law (a,b,c)).map (fun x ↦ -x) = law (-b,-a,-c)

theorem neg_globalFits {a b c : ℝ} (s : IIDSample P (law (a,b,c)))
    (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m) :
    FaceGlobalFits (negSample s) (negEstimator m)

theorem left_face_right_global_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,a))) (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m) :
    TendstoInDistribution (fun n ω ↦ rate n*((m.estimate n ω).2.1-b)) atTop id (fun _ ↦ P)
      (gaussianReal 0 ((b-a)^2).toNNReal)

theorem face_window_mixed_error {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (M : ℝ) (hM : 0<M)
    (w : ℕ → ℝ → ℝ) (hw : ∀ n, Measurable (w n))
    (hz : ∀ (n : ℕ) x, x∉Ioi (b-M/(n:ℝ)) → w n x=0)
    (t : ℕ → ℝ) (u : ℝ) :
    Tendsto (fun n ↦ ‖(∫ ω in {ω | t n<∑ i ∈ Finset.range n,w n (s.obs i ω)},
      phase (u*Edge.score (law (0,b-a,b-a)) 2 (rate n) n (fun i ↦ s.obs i ω-a) 0) ∂P)-
      (P.real {ω | t n<∑ i ∈ Finset.range n,w n (s.obs i ω)}:ℂ)*
        (∫ x,faceChar a b u n x ∂law (a,b,b))^n‖) atTop (𝓝 0)

theorem face_count_code_injective {m b : ℕ} (hb : 1<b) {x y : Fin m → ℕ}
    (hx : ∀ j,x j<b) (hy : ∀ j,y j<b)
    (he : (∑ j : Fin m,x j*b^j.val) = ∑ j : Fin m,y j*b^j.val) : x=y

theorem face_finite_count_mixed_error {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (M : ℝ) (hM : 0<M) {m : ℕ}
    (B : ℕ → Fin m → Set ℝ) (hB : ∀ n j,MeasurableSet (B n j))
    (hsub : ∀ (n : ℕ) j,B n j⊆Ioi (b-M/(n:ℝ))) (k : Fin m → ℕ) (u : ℝ) :
    let E n := {ω | ∀ j, ((Finset.range n).filter (fun i ↦ s.obs i ω∈B n j)).card=k j}
    Tendsto (fun n ↦ ‖(∫ ω in E n,
      phase (u*Edge.score (law (0,b-a,b-a)) 2 (rate n) n (fun i ↦ s.obs i ω-a) 0) ∂P)-
      (P.real (E n):ℂ)*(∫ x,faceChar a b u n x ∂law (a,b,b))^n‖)
      atTop (𝓝 0)

theorem faceChar_power_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (u : ℝ) :
    Tendsto (fun n ↦ (∫ x,faceChar a b u n x ∂law (a,b,b))^n)
      atTop (𝓝 (charFun (gaussianReal 0 (1/(b-a)^2).toNNReal) u))

theorem face_finite_count_mixed_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (M : ℝ) (hM : 0<M) {m : ℕ}
    (B : ℕ → Fin m → Set ℝ) (hB : ∀ n j,MeasurableSet (B n j))
    (hsub : ∀ (n : ℕ) j,B n j⊆Ioi (b-M/(n:ℝ))) (k : Fin m → ℕ) (u q : ℝ)
    (hq : Tendsto (fun n ↦ P.real {ω | ∀ j,
      ((Finset.range n).filter (fun i ↦ s.obs i ω∈B n j)).card=k j}) atTop (𝓝 q)) :
    Tendsto (fun n ↦ ∫ ω in {ω | ∀ j,((Finset.range n).filter (fun i ↦ s.obs i ω∈B n j)).card=k j},
      phase (u*Edge.score (law (0,b-a,b-a)) 2 (rate n) n (fun i ↦ s.obs i ω-a) 0) ∂P)
      atTop (𝓝 ((q:ℂ)*charFun (gaussianReal 0 (1/(b-a)^2).toNNReal) u))

theorem face_box_counts_mixed {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) {m : ℕ}
    (l r : Fin m → ℝ) (hl : ∀ j,0≤l j) (hlr : ∀ j,l j≤r j)
    (hd : ∀ n : ℕ, Pairwise (fun j k ↦ Disjoint
      (Ioc (l j/Edge.scale (2/(b-a)) 1 n) (r j/Edge.scale (2/(b-a)) 1 n))
      (Ioc (l k/Edge.scale (2/(b-a)) 1 n) (r k/Edge.scale (2/(b-a)) 1 n))))
    (k : Fin m → ℕ) (u : ℝ) :
    let E n := {ω | ∀ j, ((Finset.range n).filter
      (fun i ↦ b-s.obs i ω∈Ioc (l j/Edge.scale (2/(b-a)) 1 n)
        (r j/Edge.scale (2/(b-a)) 1 n))).card=k j}
    Tendsto (fun n ↦ ∫ ω in E n,
      phase (u*Edge.score (law (0,b-a,b-a)) 2 (rate n) n (fun i ↦ s.obs i ω-a) 0) ∂P)
      atTop (𝓝 ((∏ j, ((poissonMeasure (r j-l j).toNNReal).real {k j}:ℂ))*
        charFun (gaussianReal 0 (1/(b-a)^2).toNNReal) u))

theorem phase_setIntegral_negligible {X Y : ℕ → Ω → ℝ}
    (hX : ∀ n,AEMeasurable (X n) P) (hY : ∀ n,AEMeasurable (Y n) P)
    (h : TendstoInMeasure P (fun n ω ↦ X n ω-Y n ω) atTop (fun _ ↦ 0))
    (E : ℕ → Set Ω) (hE : ∀ n,NullMeasurableSet (E n) P) (t : ℝ) :
    Tendsto (fun n ↦ ‖(∫ ω in E n,phase (t*X n ω) ∂P)-
      (∫ ω in E n,phase (t*Y n ω) ∂P)‖) atTop (𝓝 0)

theorem face_box_counts_estimate_mixed {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m)
    {J : ℕ} (l r : Fin J → ℝ) (hl : ∀ j,0≤l j) (hlr : ∀ j,l j≤r j)
    (hd : ∀ n : ℕ, Pairwise (fun j k ↦ Disjoint
      (Ioc (l j/Edge.scale (2/(b-a)) 1 n) (r j/Edge.scale (2/(b-a)) 1 n))
      (Ioc (l k/Edge.scale (2/(b-a)) 1 n) (r k/Edge.scale (2/(b-a)) 1 n))))
    (k : Fin J → ℕ) (u : ℝ) :
    let E n := {ω | ∀ j, ((Finset.range n).filter
      (fun i ↦ b-s.obs i ω∈Ioc (l j/Edge.scale (2/(b-a)) 1 n)
        (r j/Edge.scale (2/(b-a)) 1 n))).card=k j}
    Tendsto (fun n ↦ ∫ ω in E n,
      phase (u*(rate n*((m.estimate n ω).1-a))) ∂P)
      atTop (𝓝 ((∏ j, ((poissonMeasure (r j-l j).toNNReal).real {k j}:ℂ))*
        charFun (gaussianReal 0 ((b-a)^2).toNNReal) u))

theorem neg_face_atom {m : EstimatorSequence Ω Param} (n : ℕ) (ω : Ω) :
    ((negEstimator m).estimate n ω).2.2 =
      ((negEstimator m).estimate n ω).2.1 ↔
    (m.estimate n ω).2.2=(m.estimate n ω).1

theorem neg_face_coordinates (m : EstimatorSequence Ω Param) (a b : ℝ) (n : ℕ) (ω : Ω) :
    (rate n*(((negEstimator m).estimate n ω).1-(-b)),
     (n:ℝ)*(((negEstimator m).estimate n ω).2.1-(-a)),
     (n:ℝ)*(((negEstimator m).estimate n ω).2.2-(-a))) =
    (- (rate n*((m.estimate n ω).2.1-b)),
     - ((n:ℝ)*((m.estimate n ω).1-a)),
     - ((n:ℝ)*((m.estimate n ω).2.2-a)))
```

### TriangFaceRates.lean

```lean
theorem face_tail_mass {a b t : ℝ} (hab : a<b) (ht : 0≤t) (htw : t≤b-a) :
    (law (a,b,b)).real (Ioi (b-t)) = 2*t/(b-a)-t^2/(b-a)^2

theorem face_tail_mass_upper {a b t : ℝ} (hab : a<b) (ht : 0≤t) :
    (law (a,b,b)).real (Ioi (b-t)) ≤ 2*t/(b-a)

theorem tail_count_mono {ν : Measure ℝ} (s : IIDSample P ν)
    (n : ℕ) (ω : Ω) (b : ℝ) :
    Monotone (fun t : ℝ ↦ countSet s (Ioi (b-t)) n ω)

theorem face_tail_grid {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) {n : ℕ} (hn : 0<n)
    {M ε q : ℝ} (hM : 0<M) (hε : 0<ε) (hq : 1<q) :
    P {ω | ¬ ∀ j : ℕ,
      |countSet s (Ioi (b-M*q^j/(n:ℝ))) n ω -
        (n:ℝ)*(law (a,b,b)).real (Ioi (b-M*q^j/(n:ℝ)))| ≤ ε*M*q^j} ≤
      ENNReal.ofReal ((2/(b-a)/(ε^2*M))*(1-q⁻¹)⁻¹)

theorem face_tail_grid_interpolate {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) {n : ℕ} (hn : 0<n) (ω : Ω)
    {M : ℝ} (hM : 0<M)
    (hgrid : ∀ j : ℕ,
      |countSet s (Ioi (b-M*(101/100:ℝ)^j/(n:ℝ))) n ω -
        (n:ℝ)*(law (a,b,b)).real (Ioi (b-M*(101/100:ℝ)^j/(n:ℝ)))|
        ≤ (1/(100*(b-a)))*M*(101/100:ℝ)^j)
    {t : ℝ} (ht : M/(n:ℝ) ≤ t) (htw : t≤(b-a)/100) :
    (195/100:ℝ)*(n:ℝ)*t/(b-a) ≤ countSet s (Ioi (b-t)) n ω ∧
    countSet s (Ioi (b-t)) n ω ≤ (205/100:ℝ)*(n:ℝ)*t/(b-a)

theorem falling_score_zero {n : ℕ} {a b c : ℝ} (ha : a<c) (hb : c<b)
    (x : Fin n → ℝ) (hx : ∀ i, a<x i ∧ x i<b)
    (hm : IsMaxOn (likelihood x) domain (a,b,c)) :
    (∑ i, if c<x i then (b-x i)⁻¹ else 0) =
      (n:ℝ)/(b-a)+(∑ i, if c<x i then (1:ℝ) else 0)/(b-c)

theorem falling_count_bracket {n : ℕ} (hn : 0<n) {a b c : ℝ} (ha : a<c) (hb : c<b)
    (x : Fin n → ℝ) (hx : ∀ i, a<x i ∧ x i<b)
    (hinj : Function.Injective x) (hm : IsMaxOn (likelihood x) domain (a,b,c)) :
    |(∑ i, if c<x i then (1:ℝ) else 0)-(n:ℝ)*(b-c)/(b-a)|≤1

theorem face_large_gap_contradiction {N d W t U K J R : ℝ}
    (hN : 0<N) (hd : 0<d) (ht : 0<t) (hW : 0<W) (hT : 0<U+t)
    (hw1 : (99/100:ℝ)*d≤W) (hw2 : W≤(101/100:ℝ)*d)
    (hlarge : 100≤N*t/d)
    (hk1 : (195/100:ℝ)*N*t/d≤K) (hk2 : K≤(205/100:ℝ)*N*t/d)
    (hj1 : (975/1000:ℝ)*N*t/d≤J) (hj2 : J≤(1025/1000:ℝ)*N*t/d)
    (hbr : |K-N*(U+t)/W|≤1)
    (hs : R=N/W+K/(U+t))
    (hR : ∀ hU : 0<U, R≤J/U+(K-J)/(U+t/2)) :
    False

theorem face_mode_le_truth {n : ℕ} (hn : 0<n) {A B C b : ℝ}
    (ha : A<C) (hb : C≤B) (x : Fin n → ℝ)
    (hx : ∀ i, A<x i ∧ x i<b)
    (hm : IsMaxOn (likelihood x) domain (A,B,C)) : C≤b

theorem right_two_bin_bound {n : ℕ} (x : Fin n → ℝ)
    {b B C : ℝ} (ht : C<b) (hU : b<B) (hx : ∀ i, x i<b) :
    (∑ i, if C<x i then (B-x i)⁻¹ else 0) ≤
      (∑ i, if b-(b-C)/2<x i then (1:ℝ) else 0)/(B-b) +
      ((∑ i, if C<x i then (1:ℝ) else 0)-
       (∑ i, if b-(b-C)/2<x i then (1:ℝ) else 0))/(B-b+(b-C)/2)

theorem face_interior_mode_bound {n : ℕ} (hn : 0<n) {a b A B C : ℝ}
    (hab : a<b) (ha : A<C) (hb : C<B) (x : Fin n → ℝ)
    (hx : ∀ i, A<x i ∧ x i<B ∧ x i<b) (hinj : Function.Injective x)
    (hm : IsMaxOn (likelihood x) domain (A,B,C))
    (hw1 : (99/100:ℝ)*(b-a)≤B-A) (hw2 : B-A≤(101/100:ℝ)*(b-a))
    (hk1 : (195/100:ℝ)*(n:ℝ)*(b-C)/(b-a)≤∑ i, if C<x i then (1:ℝ) else 0)
    (hk2 : (∑ i, if C<x i then (1:ℝ) else 0)≤(205/100:ℝ)*(n:ℝ)*(b-C)/(b-a))
    (hj1 : (975/1000:ℝ)*(n:ℝ)*(b-C)/(b-a)≤
      ∑ i, if b-(b-C)/2<x i then (1:ℝ) else 0)
    (hj2 : (∑ i, if b-(b-C)/2<x i then (1:ℝ) else 0)≤
      (1025/1000:ℝ)*(n:ℝ)*(b-C)/(b-a)) :
    (n:ℝ)*(b-C)/(b-a)<100

theorem face_sample_no_ties {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) : ∀ᵐ ω ∂P, Function.Injective (fun i ↦ s.obs i ω)

theorem face_right_tight {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (hm : FaceGlobalFits s m) :
    BoundedInProbability P (fun n ω ↦
      ((n:ℝ)*((m.estimate n ω).2.1-b),(n:ℝ)*((m.estimate n ω).2.2-b)))

theorem face_leftRem_lipschitz {p q : Param} {δ : ℝ} (hδ : 0<δ)
    (hp : δ≤p.2.2-p.1 ∧ p.2.2≤p.2.1)
    (hq : δ≤q.2.2-q.1 ∧ q.2.2≤q.2.1) (x : ℝ) :
    |leftRem q x-leftRem p x| ≤ 2*totalError q p/δ^2

theorem face_rem_sum_bound {p q : Param} {δ : ℝ} (hδ : 0<δ)
    (hp : δ≤p.2.2-p.1 ∧ p.2.2≤p.2.1)
    (hq : δ≤q.2.2-q.1 ∧ q.2.2≤q.2.1) (n : ℕ) (x : ℕ → ℝ) :
    |(∑ i ∈ Finset.range n,leftRem q (x i))-(∑ i ∈ Finset.range n,leftRem p (x i))|
      ≤ (n:ℝ)*(2*totalError q p/δ^2)

theorem face_left_fit_equation {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    {n : ℕ} (hm : ∀ᵐ ω ∂P, m.estimate n ω∈domain ∧
      IsMaxOn (likelihood (fun i : Fin n ↦ s.obs i ω)) domain (m.estimate n ω)) :
    ∀ᵐ ω ∂P, let q := m.estimate n ω
      q.1<q.2.2 → q.2.2≤q.2.1 ∧
      (∀ i∈Finset.range n,a<s.obs i ω ∧ s.obs i ω<b ∧ q.1<s.obs i ω) ∧
      (∑ i ∈ Finset.range n,leftRem q (s.obs i ω)) =
        ∑ i ∈ Finset.range n,(s.obs i ω-q.1)⁻¹

theorem face_truth_rem_sum {a b : ℝ} (x : ℕ → ℝ) (n : ℕ)
    (hx : ∀ i∈Finset.range n,x i≤b) :
    (∑ i ∈ Finset.range n,leftRem (a,b,b) (x i))=(n:ℝ)*2/(b-a)

theorem face_score_exact {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (n : ℕ) (ω : Ω) :
    Edge.score (law (0,b-a,b-a)) 2 (rate n) n (fun i ↦ s.obs i ω-a) 0 =
      ((∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹)-(n:ℝ)*2/(b-a))/rate n

theorem face_left_tight {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m) :
    BoundedInProbability P (fun n ω ↦ rate n*((m.estimate n ω).1-a))

theorem face_left_linearization {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m) :
    TendstoInMeasure P (fun n ω ↦ rate n*((m.estimate n ω).1-a) +
      (b-a)^2 * Edge.score (law (0,b-a,b-a)) 2 (rate n) n
        (fun i ↦ s.obs i ω-a) 0) atTop (fun _ ↦ 0)

theorem face_left_global_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m) :
    TendstoInDistribution (fun n ω ↦ rate n*((m.estimate n ω).1-a)) atTop id (fun _ ↦ P)
      (gaussianReal 0 ((b-a)^2).toNNReal)
```

## Continuation (2026-12-04): canonical law and finite-grid transfer

The previous list of open statements is superseded in part by the new
modules `TriangFacePoisson`, `TriangFaceGrid`, and `TriangFaceTransfer`.
The stochastic construction in item 1 is now proved on the actual
canonical marked Poisson space, not assumed. The upper limit law is
`facePoissonArgmaxLaw (b-a)`; its face probability is
`facePoissonAtomProbability`. The canonical coordinates have unit
intensity, profile width 2, and are multiplied by ((b-a)/2) to give
physical coordinates.

The proof of coercivity uses a direct uniform bound on every feasible
candidate, rather than computing the asymptotic root ratio: the count
strong law and summation by parts give the two lower moment bounds
in `facePoisson_first_moment_lower` and
`facePoisson_second_moment_lower`. The inequality
(log(1-t)le -t-t^2/2) and the scalar bound imply eventually
(Hle -z/200). Atomless resampling of a single mark, with the
other marks fixed and a countable decomposition by the finite
predecessor sets, proves all candidate heights are distinct a.s.
The winner index and both coordinates are measurable. The winning
index of a finite integer prefix eventually equals the unrestricted
winner a.s.; the probability of disagreement tends to zero.

The finite box-count Fourier statement is now strengthened to
joint weak convergence of the full count vector and the fitted
Gaussian lower endpoint (`face_box_counts_estimate_distribution`),
using rectangle convergence including the zero-mass case. The
canonical interval-refinement count law agrees with the product
Poisson masses (`face_poisson_grid_mass`).
No sorted variable-length lists are needed for deterministic
matching: exact cell counts on a simple partition imply a bijection
between finite point labels, with pointwise displacement bounded by
the mesh; a fixed simple configuration is eventually simple on
every vanishing-mesh partition.

The finite-window root and optimized height are continuous under
matched perturbations. Strict gaps give eventual equality of the
winner index. For actual finite likelihoods, the compact-cluster
argument excludes the wall, applies the strict profile root
comparison, and yields convergence of the competitive fit and
eventual exact equality of its candidate index. The criterion is
proved exactly equal to the finite-sample log likelihood ratio with
the lower endpoint held fixed. The matched trial roots are
feasible, and `faceSample_compare` discharges the actual local
comparison directly from global maximality.

Checks to date (seconds, peak KB): Poisson 3.63 / 1818928;
Grid 3.21 / 2002660; Transfer 3.40 / 1763308.
This was the intermediate checkpoint. The remaining bridge is now
proved in `TriangFaceMesh.lean` and `TriangFaceGlobal.lean`.

### Final transfer: no random-length sorting

A mesh of each integer box has (K+1) equal half-open subintervals.
The additional complement label gives a genuine measurable partition
of the whole real line; its intersection with any prefix box is
empty. `faceMesh_poisson_mass` identifies its canonical count law.
`faceMesh_rectangle` transfers *every* fixed count-vector event
jointly with the fitted Gaussian coordinate. For a fixed Poisson
prefix, distinct sites ensure that sufficiently fine meshes are
simple. `faceMesh_matching` gives an exact bijection with sample
observations in that window, whose displacements are bounded by the
mesh. Half-open intervals allocate even a site exactly on a grid
boundary; no boundary-discard hypothesis is needed.

The deterministic theorem `faceMatched_output_limit` combines the
matching, scale conversion, stability of the observed-mode index,
the exact finite likelihood comparisons, and the exact finite
atom equivalence. The comparison against all good sample fits
is uniform in the following sequential sense. If increasingly
fine meshes admitted a sequence of good samples with output in
a set whose closure excludes the reference output, their matched
output sequence would converge to that very reference output,
a contradiction. This is `faceMeshAccept_robust`.

For an arbitrary tolerance, choose the compact fit bound by
`face_right_tight` and then the integer prefix cutoff large enough
both to contain the sample fitted mode on the good event and to
contain the canonical winner with high probability. Then choose
a mesh fine enough for the reference rejection error to be small.
For this fixed mesh, the joint count/Gaussian rectangle probability
converges. The upper probability bound is
`faceOutput_rectangle_upper`; applying it also to the
complement right-output event and using the Gaussian marginal
gives `faceOutput_rectangle`. The augmented output space is
\((\mathbb R^2)\times\mathbb R\), with last coordinate exactly 0 or 1.
The full weak limit follows on product continuity rectangles.
This proves actual global-estimator convergence without assuming
that the MLE equals a separately defined oracle, and without
using a continuity claim for an arbitrary maximizer selector.

The new final modules are `TriangFaceMesh.lean` (explicit equal
meshes and count laws, probability rectangles, exact matching) and
`TriangFaceGlobal.lean` (matched global fits, compact probability
bounds, arbitrary continuity rectangles, product weak convergence,
exact collision atom, reflection). The final right-face variance
is exactly \((b-a)^2\), and the independent Poisson law is
`facePoissonArgmaxLaw (b-a)`. The atom, independent of the width,
is `facePoissonAtomProbability`, characterized by the event that
the winning candidate has an empty predecessor set, equivalently
the first arrival. Reflection negates the two Poisson coordinates
and the Gaussian coordinate, whose law is symmetric; the reflected
joint limit uses `facePoissonReflectLaw (b-a)`.


## New checked theorem statements (continuation)

### `TriangFacePoisson.lean` (42 theorems)

```lean
theorem face_boxMass_one (j : ℕ) : boxMass 1 j = 1

theorem face_poisson_count_slln :
    ∀ᵐ ω ∂poissonLaw 1, Tendsto (fun n : ℕ ↦
      (∑ j ∈ Finset.range n, ((ω j).1:ℝ))/(n:ℝ)) atTop (𝓝 1)

theorem face_poisson_location_distinct :
    ∀ᵐ ω ∂poissonLaw 1, ∀ p q : ℕ × ℕ, p≠q →
      location 1 ω p.1 p.2 ≠ location 1 ω q.1 q.2

theorem faceRoot_spec {ι : Type*} (S : Finset ι) (hS : S.Nonempty)
    (y : ι → ℝ) {d z : ℝ} (hd : 0<d) (hy : ∀ j∈S,y j<z) :
    (∀ j∈S,-y j<faceRoot S y d z) ∧
      faceProfileScore S y z (faceRoot S y d z)=1/d

theorem faceRoot_gt_iff {ι : Type*} (S : Finset ι) (hS : S.Nonempty)
    (y : ι → ℝ) {d z t : ℝ} (hd : 0<d) (hy : ∀ j∈S,y j<z) :
    t<faceRoot S y d z ↔
      (∃ j∈S,t≤ -y j) ∨ 1/d<faceProfileScore S y z t

theorem faceRoot_measurable {Ω ι : Type*} [MeasurableSpace Ω]
    (S : Finset ι) (y : Ω → ι → ℝ) (z : Ω → ℝ) (d : ℝ)
    (hy : ∀ j,Measurable (fun ω ↦ y ω j)) (hz : Measurable z) :
    Measurable (fun ω ↦ faceRoot S (y ω) d (z ω))

theorem faceLocation_measurable (p : FaceIndex) : Measurable (fun ω ↦ faceLocation ω p)

theorem faceBefore_mem (ω : PoissonSpace) (p q : FaceIndex) :
    q∈faceBefore ω p ↔ q.1≤p.1 ∧ faceUsed ω q ∧ faceLocation ω q<faceLocation ω p

theorem faceBefore_set_measurable (p q : FaceIndex) :
    MeasurableSet {ω | q∈faceBefore ω p}

theorem faceBefore_eq_measurable (p : FaceIndex) (S : Finset FaceIndex) :
    MeasurableSet {ω | faceBefore ω p=S}

theorem facePoissonRoot_measurable (p : FaceIndex) :
    Measurable (fun ω ↦ facePoissonRoot ω p)

theorem facePoissonValue_measurable (p : FaceIndex) :
    Measurable (fun ω ↦ facePoissonValue ω p)

theorem faceRoot_congr {ι : Type*} (S : Finset ι) {y y' : ι → ℝ} (d z : ℝ)
    (he : ∀ j∈S,y j=y' j) :
    faceRoot S y d z=faceRoot S y' d z

theorem faceProfile_congr {ι : Type*} (S : Finset ι) {y y' : ι → ℝ} (d z u : ℝ)
    (he : ∀ j∈S,y j=y' j) :
    faceProfile S y d z u=faceProfile S y' d z u

theorem faceLocation_replace_other (ω : PoissonSpace) (p q : FaceIndex)
    (n : ℕ) (marks : ℕ → ℝ) (t : ℝ) (hp : p≠q) :
    faceLocation (Function.update ω p.1 (n,Function.update marks p.2 t)) q =
      faceLocation (Function.update ω p.1 (n,marks)) q

theorem facePoisson_pair_tie_null (p q : FaceIndex) (hpq : p≠q)
    (S T : Finset FaceIndex) (hS : S.Nonempty) (hpS : p∉S) (hpT : p∉T) :
    poissonLaw 1 {ω | faceBefore ω p=S ∧ faceBefore ω q=T ∧
      facePoissonValue ω p=facePoissonValue ω q}=0

theorem facePoisson_values_distinct :
    ∀ᵐ ω ∂poissonLaw 1, ∀ p q : FaceIndex, p≠q → faceUsed ω p → faceUsed ω q →
      facePoissonValue ω p≠facePoissonValue ω q

theorem face_log_one_sub_bound {t : ℝ} (ht : 0≤t) (ht' : t<1) :
    Real.log (1-t)≤ -t-t^2/2

theorem face_coercive_scalar {r : ℝ} (hr : -(1/100:ℝ)≤r) :
    (1-r)/2-(47/100:ℝ)/(1+r)-(6/100:ℝ)/(1+r)^2≤ -(1/200:ℝ)

theorem faceProfile_coercive {ι : Type*} (S : Finset ι) (y : ι → ℝ)
    {z u : ℝ} (hz : 0<z) (hu : -(z/100)≤u)
    (hy : ∀ j∈S,y j<z) (hf : ∀ j∈S,0<u+y j)
    (hA : (47/100:ℝ)*z^2≤(∑ j ∈ S, (z-y j)))
    (hB : (12/100:ℝ)*z^3≤(∑ j ∈ S, (z-y j)^2)) :
    faceProfile S y 2 z u≤ -z/200

theorem facePrefix_mem (ω : PoissonSpace) (M : ℕ) (q : FaceIndex) :
    q∈facePrefix ω M ↔ q.1<M ∧ faceUsed ω q

theorem facePrefix_sum (ω : PoissonSpace) (M : ℕ) (f : FaceIndex → ℝ) :
    (∑ q∈facePrefix ω M,f q)=∑ j∈Finset.range M,∑ i∈Finset.range (ω j).1,f (j,i)

theorem facePrefix_subset_before (ω : PoissonSpace) (p : FaceIndex) (M : ℕ)
    (hs : ∀ j i : ℕ,(j:ℝ)<location 1 ω j i ∧ location 1 ω j i<(j:ℝ)+1)
    (hM : (M:ℝ)≤faceLocation ω p) :
    facePrefix ω M⊆faceBefore ω p

theorem face_weighted_count_sum (N : ℕ → ℝ) (M : ℕ) :
    (∑ j∈Finset.range M,((M:ℝ)-(j:ℝ)-1)*N j)=
      ∑ k∈Finset.range M,∑ j∈Finset.range k,N j

theorem face_sum_nat_real (M : ℕ) :
    (∑ j∈Finset.range M,(j:ℝ))=(M:ℝ)*((M:ℝ)-1)/2

theorem facePoisson_first_moment_lower (ω : PoissonSpace) (p : FaceIndex)
    (hs : ∀ j i : ℕ,(j:ℝ)<location 1 ω j i ∧ location 1 ω j i<(j:ℝ)+1)
    (N : ℕ) (hcount : ∀ k≥N, (99/100:ℝ)*(k:ℝ)≤∑ j∈Finset.range k,((ω j).1:ℝ))
    (hz : 1000*((N:ℝ)+1)≤faceLocation ω p) :
    (47/100:ℝ)*(faceLocation ω p)^2≤(∑ j∈faceBefore ω p, (faceLocation ω p-faceLocation ω j))

theorem facePoisson_second_moment_lower (ω : PoissonSpace) (p : FaceIndex)
    (hs : ∀ j i : ℕ,(j:ℝ)<location 1 ω j i ∧ location 1 ω j i<(j:ℝ)+1)
    (N : ℕ) (hcount : ∀ k≥N, (99/100:ℝ)*(k:ℝ)≤∑ j∈Finset.range k,((ω j).1:ℝ))
    (hz : 1000*((N:ℝ)+1)≤faceLocation ω p) :
    (12/100:ℝ)*(faceLocation ω p)^3≤∑ j∈faceBefore ω p,(faceLocation ω p-faceLocation ω j)^2

theorem facePoisson_used_nonempty :
    ∀ᵐ ω ∂poissonLaw 1, ∃ p : FaceIndex,faceUsed ω p

theorem facePoisson_coercivity :
    ∀ᵐ ω ∂poissonLaw 1, ∃ C : ℝ, ∀ p : FaceIndex,
      C≤faceLocation ω p → facePoissonValue ω p≤ -faceLocation ω p/200

theorem facePoisson_heights_atBot :
    ∀ᵐ ω ∂poissonLaw 1, ∀ R : ℝ, ∃ M : ℕ, ∀ p : FaceIndex,
      M≤p.1 → facePoissonValue ω p<R

theorem facePoisson_winner_exists :
    ∀ᵐ ω ∂poissonLaw 1, ∃! p : FaceIndex,facePoissonWins ω p

theorem facePoissonWins_measurable (p : FaceIndex) :
    MeasurableSet {ω | facePoissonWins ω p}

theorem facePoissonWinner_spec :
    ∀ᵐ ω ∂poissonLaw 1, facePoissonWins ω (facePoissonWinner ω)

theorem facePoissonWinner_measurable : Measurable facePoissonWinner

theorem facePoissonArgmax_measurable : Measurable facePoissonArgmax

theorem facePoissonArgmaxLaw_probability (d : ℝ) : IsProbabilityMeasure (facePoissonArgmaxLaw d)

theorem faceWindowWins_measurable (M : ℕ) (p : FaceIndex) :
    MeasurableSet {ω | faceWindowWins ω M p}

theorem faceWindowWinner_eq_of_wins {ω : PoissonSpace} {M : ℕ} {p : FaceIndex}
    (hw : faceWindowWins ω M p) : faceWindowWinner ω M=p

theorem faceWindowWinner_measurable (M : ℕ) : Measurable (fun ω ↦ faceWindowWinner ω M)

theorem faceWindowWinner_eventually_eq :
    ∀ᵐ ω ∂poissonLaw 1, ∀ᶠ M in atTop,faceWindowWinner ω M=facePoissonWinner ω

theorem faceWindowWinner_error :
    Tendsto (fun M ↦ poissonLaw 1 {ω | faceWindowWinner ω M≠facePoissonWinner ω})
      atTop (𝓝 0)

theorem facePoissonAtom_measurable : MeasurableSet {ω | facePoissonAtom ω}
```

### `TriangFaceGrid.lean` (10 theorems)

```lean
theorem faceRoot_tendsto {ι : Type*} (S : Finset ι) (hS : S.Nonempty)
    {y : ℕ → ι → ℝ} {Y : ι → ℝ} {d z : ℕ → ℝ} {D Z : ℝ}
    (hD : 0<D) (hY : ∀ j∈S,Y j<Z)
    (hd : Tendsto d atTop (𝓝 D)) (hz : Tendsto z atTop (𝓝 Z))
    (hy : ∀ j∈S,Tendsto (fun n ↦ y n j) atTop (𝓝 (Y j))) :
    Tendsto (fun n ↦ faceRoot S (y n) (d n) (z n)) atTop
      (𝓝 (faceRoot S Y D Z))

theorem faceProfile_optimized_tendsto {ι : Type*} (S : Finset ι)
    {y : ℕ → ι → ℝ} {Y : ι → ℝ} {d z : ℕ → ℝ} {D Z : ℝ}
    (hD : 0<D) (hY : ∀ j∈S,Y j<Z)
    (hd : Tendsto d atTop (𝓝 D)) (hz : Tendsto z atTop (𝓝 Z))
    (hy : ∀ j∈S,Tendsto (fun n ↦ y n j) atTop (𝓝 (Y j))) :
    Tendsto (fun n ↦ faceProfile S (y n) (d n) (z n)
      (faceRoot S (y n) (d n) (z n))) atTop
      (𝓝 (faceProfile S Y D Z (faceRoot S Y D Z)))

theorem faceProfile_matched_winner {ι : Type*} [Fintype ι]
    (S : ι → Finset ι) {y : ℕ → ι → ℝ} {Y : ι → ℝ}
    {d : ℕ → ℝ} {D : ℝ} (hD : 0<D)
    (hd : Tendsto d atTop (𝓝 D))
    (hy : ∀ j,Tendsto (fun n ↦ y n j) atTop (𝓝 (Y j)))
    (hY : ∀ i j,j∈S i → Y j<Y i)
    (k : ℕ → ι) (k₀ : ι)
    (huniq : ∀ j,j≠k₀ →
      faceProfile (S j) Y D (Y j) (faceRoot (S j) Y D (Y j)) <
      faceProfile (S k₀) Y D (Y k₀) (faceRoot (S k₀) Y D (Y k₀)))
    (hmax : ∀ᶠ n in atTop, ∀ j,
      faceProfile (S j) (y n) (d n) (y n j) (faceRoot (S j) (y n) (d n) (y n j)) ≤
      faceProfile (S (k n)) (y n) (d n) (y n (k n))
        (faceRoot (S (k n)) (y n) (d n) (y n (k n)))) :
    ∀ᶠ n in atTop,k n=k₀

theorem face_box_counts_estimate_rectangle {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m)
    {J : ℕ} (l r : Fin J → ℝ) (hl : ∀ j,0≤l j) (hlr : ∀ j,l j≤r j)
    (hd : ∀ n : ℕ, Pairwise (fun j k ↦ Disjoint
      (Ioc (l j/Edge.scale (2/(b-a)) 1 n) (r j/Edge.scale (2/(b-a)) 1 n))
      (Ioc (l k/Edge.scale (2/(b-a)) 1 n) (r k/Edge.scale (2/(b-a)) 1 n))))
    (k : Fin J → ℕ) (B : Set ℝ) (hB : MeasurableSet B)
    (hnull : gaussianReal 0 ((b-a)^2).toNNReal (frontier B)=0) :
    let E n := {ω | ∀ j, ((Finset.range n).filter
      (fun i ↦ b-s.obs i ω∈Ioc (l j/Edge.scale (2/(b-a)) 1 n)
        (r j/Edge.scale (2/(b-a)) 1 n))).card=k j}
    Tendsto (fun n ↦ P.real (E n ∩ {ω | rate n*((m.estimate n ω).1-a)∈B}))
      atTop (𝓝 ((∏ j, (poissonMeasure (r j-l j).toNNReal).real {k j})*
        (gaussianReal 0 ((b-a)^2).toNNReal).real B))

theorem face_box_counts_estimate_distribution {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m)
    {J : ℕ} (l r : Fin J → ℝ) (hl : ∀ j,0≤l j) (hlr : ∀ j,l j≤r j)
    (hd : ∀ n : ℕ, Pairwise (fun j k ↦ Disjoint
      (Ioc (l j/Edge.scale (2/(b-a)) 1 n) (r j/Edge.scale (2/(b-a)) 1 n))
      (Ioc (l k/Edge.scale (2/(b-a)) 1 n) (r k/Edge.scale (2/(b-a)) 1 n)))) :
    TendstoInDistribution (fun n ω ↦
      ((fun j : Fin J ↦ ((Finset.range n).filter
        (fun i ↦ b-s.obs i ω∈Ioc (l j/Edge.scale (2/(b-a)) 1 n)
          (r j/Edge.scale (2/(b-a)) 1 n))).card),
        rate n*((m.estimate n ω).1-a))) atTop id (fun _ ↦ P)
        ((Measure.pi (fun j : Fin J ↦ poissonMeasure (r j-l j).toNNReal)).prod
          (gaussianReal 0 ((b-a)^2).toNNReal))

theorem face_grid_matching {ι κ J : Type*} [Fintype ι] [Fintype κ] [DecidableEq J]
    (x : ι → J) (y : κ → J) (hy : Function.Injective y)
    (hc : ∀ j, Fintype.card {i : ι // x i=j}=Fintype.card {k : κ // y k=j}) :
    ∃ e : κ ≃ ι, ∀ k,x (e k)=y k

theorem face_grid_matching_distance {ι κ J : Type*} [Fintype ι] [Fintype κ] [DecidableEq J]
    (x : ι → J) (y : κ → J) (X : ι → ℝ) (Y : κ → ℝ)
    (l r : J → ℝ) {ε : ℝ}
    (hy : Function.Injective y)
    (hc : ∀ j,Fintype.card {i : ι // x i=j}=Fintype.card {k : κ // y k=j})
    (hX : ∀ i,X i∈Ioc (l (x i)) (r (x i)))
    (hY : ∀ k,Y k∈Ioc (l (y k)) (r (y k)))
    (hw : ∀ j,r j-l j≤ε) :
    ∃ e : κ ≃ ι, ∀ k, |X (e k)-Y k|≤ε

theorem face_grid_eventually_simple {κ J : Type*} [Fintype κ]
    (Y : κ → ℝ) (hY : Function.Injective Y) (y : ℕ → κ → J)
    (l r : ℕ → J → ℝ) {ε : ℕ → ℝ}
    (he : Tendsto ε atTop (𝓝 0))
    (hc : ∀ n k,Y k∈Ioc (l n (y n k)) (r n (y n k)))
    (hw : ∀ n j,r n j-l n j≤ε n) :
    ∀ᶠ n in atTop, Function.Injective (y n)

theorem face_boxLocation_interval (j : ℕ) {l r : ℝ}
    (hl : (j:ℝ)≤l) (hlr : l≤r) (hr : r≤(j:ℝ)+1) :
    (boxLocationLaw 1 j).real (Ioc l r)=r-l

theorem face_poisson_grid_mass {M : ℕ} {J : Type*} [Fintype J]
    (C : J → Set ℝ) (hC : ∀ j,MeasurableSet (C j))
    (hd : Pairwise (fun j k ↦ Disjoint (C j) (C k))) (hc : ∀ x,∃ j,x∈C j)
    (l r : Fin M × J → ℝ)
    (hl : ∀ j,(j.1.val:ℝ)≤l j) (hlr : ∀ j,l j≤r j) (hr : ∀ j,r j≤(j.1.val:ℝ)+1)
    (he : ∀ j,C j.2 ∩ Ioc (j.1.val:ℝ) ((j.1.val:ℝ)+1)=Ioc (l j) (r j))
    (k : Fin M × J → ℕ) :
    (poissonLaw 1).real {ω | poissonCellCounts 1 C ω=k} =
      ∏ j,(poissonMeasure (r j-l j).toNNReal).real {k j}
```

### `TriangFaceTransfer.lean` (13 theorems)

```lean
theorem face_scaled_log_limit_size {N : ℕ → ℕ} (hN : Tendsto N atTop atTop) {x : ℕ → ℝ} {z : ℝ} (hx : Tendsto x atTop (𝓝 z)) :
    Tendsto (fun n : ℕ ↦ (N n:ℝ)*Real.log (1+x n/(N n:ℝ))) atTop (𝓝 z)

theorem faceLocal_tendsto_size {ι : Type*} (S : Finset ι)
    {N : ℕ → ℕ} (hN : Tendsto N atTop atTop)
    {y : ℕ → ι → ℝ} {Y : ι → ℝ}
    {d u v : ℕ → ℝ} {D U V : ℝ} (hD : 0<D)
    (hd : Tendsto d atTop (𝓝 D)) (hu : Tendsto u atTop (𝓝 U))
    (hv : Tendsto v atTop (𝓝 V)) (hy : ∀ j∈S,Tendsto (fun n ↦ y n j) atTop (𝓝 (Y j)))
    (hfeas : ∀ j∈S,0<U+Y j ∧ 0<U+V) :
    Tendsto (fun n ↦ faceLocal S (y n) (d n) (u n) (v n) (N n))
      atTop (𝓝 (faceProfile S Y D V U))

theorem faceLocal_wall_size {ι : Type*} [DecidableEq ι] (S : Finset ι)
    {N : ℕ → ℕ} (hN : Tendsto N atTop atTop)
    {j₀ : ι} (hj₀ : j₀∈S) {y : ℕ → ι → ℝ} {Y : ι → ℝ}
    {d u v : ℕ → ℝ} {D U V : ℝ} (hD : 0<D)
    (hd : Tendsto d atTop (𝓝 D)) (hu : Tendsto u atTop (𝓝 U))
    (hv : Tendsto v atTop (𝓝 V)) (hy : ∀ j∈S,Tendsto (fun n ↦ y n j) atTop (𝓝 (Y j)))
    (hwall : U+Y j₀=0) (hgap : 0<U+V)
    (hfeas : ∀ᶠ n in atTop, ∀ j∈S,0<u n+y n j ∧ y n j≤v n) :
    Tendsto (fun n ↦ faceLocal S (y n) (d n) (u n) (v n) (N n)) atTop atBot

theorem faceLocal_profile_limit_size {ι : Type*} [DecidableEq ι] (S : Finset ι)
    {N : ℕ → ℕ} (hN : Tendsto N atTop atTop)
    (hS : S.Nonempty) {y : ℕ → ι → ℝ} {Y : ι → ℝ}
    {d u v : ℕ → ℝ} {D U V : ℝ} (hD : 0<D)
    (hd : Tendsto d atTop (𝓝 D)) (hu : Tendsto u atTop (𝓝 U))
    (hv : Tendsto v atTop (𝓝 V)) (hy : ∀ j∈S,Tendsto (fun n ↦ y n j) atTop (𝓝 (Y j)))
    (hY : ∀ j∈S,Y j<V)
    (hfeas : ∀ᶠ n in atTop, ∀ j∈S,0<u n+y n j ∧ y n j≤v n)
    (hcomp : ∀ w : ℝ, (∀ j∈S,-Y j<w) → ∀ᶠ n in atTop,
      faceLocal S (y n) (d n) w (v n) (N n)≤faceLocal S (y n) (d n) (u n) (v n) (N n)) :
    (∀ j∈S,-Y j<U) ∧ faceProfileScore S Y V U=1/D ∧
      Tendsto (fun n ↦ faceLocal S (y n) (d n) (u n) (v n) (N n))
        atTop (𝓝 (faceProfile S Y D V U))

theorem faceLocal_cluster_winner {ι : Type*} [Fintype ι] [DecidableEq ι]
    (S : ι → Finset ι) {y : ℕ → ι → ℝ} {Y : ι → ℝ}
    {d u : ℕ → ℝ} {D U : ℝ} {N : ℕ → ℕ}
    (hN : Tendsto N atTop atTop) (hD : 0<D)
    (hd : Tendsto d atTop (𝓝 D)) (hu : Tendsto u atTop (𝓝 U))
    (hy : ∀ j,Tendsto (fun n ↦ y n j) atTop (𝓝 (Y j)))
    (hY : ∀ i j,j∈S i → Y j<Y i)
    (i i₀ : ι)
    (huniq : ∀ j,j≠i₀ →
      faceProfile (S j) Y D (Y j) (faceRoot (S j) Y D (Y j)) <
      faceProfile (S i₀) Y D (Y i₀) (faceRoot (S i₀) Y D (Y i₀)))
    (hfeas : ∀ᶠ n in atTop, -y n i≤u n ∧
      ∀ j∈S i,0<u n+y n j ∧ y n j≤y n i)
    (hcomp : ∀ j, ∀ᶠ n in atTop,
      faceLocal (S j) (y n) (d n) (faceRoot (S j) (y n) (d n) (y n j))
        (y n j) (N n) ≤ faceLocal (S i) (y n) (d n) (u n) (y n i) (N n)) :
    i=i₀ ∧ U=faceRoot (S i₀) Y D (Y i₀)

theorem faceLocal_competitive_winner {ι : Type*} [Fintype ι] [DecidableEq ι]
    (S : ι → Finset ι) {y : ℕ → ι → ℝ} {Y : ι → ℝ}
    {d u : ℕ → ℝ} {D R : ℝ} {N : ℕ → ℕ}
    (hN : Tendsto N atTop atTop) (hD : 0<D)
    (hd : Tendsto d atTop (𝓝 D))
    (hy : ∀ j,Tendsto (fun n ↦ y n j) atTop (𝓝 (Y j)))
    (hY : ∀ i j,j∈S i → Y j<Y i)
    (k : ℕ → ι) (i₀ : ι)
    (huniq : ∀ j,j≠i₀ →
      faceProfile (S j) Y D (Y j) (faceRoot (S j) Y D (Y j)) <
      faceProfile (S i₀) Y D (Y i₀) (faceRoot (S i₀) Y D (Y i₀)))
    (hb : ∀ᶠ n in atTop,u n∈Icc (-R) R)
    (hfeas : ∀ᶠ n in atTop, -y n (k n)≤u n ∧
      ∀ j∈S (k n),0<u n+y n j ∧ y n j≤y n (k n))
    (hcomp : ∀ j, ∀ᶠ n in atTop,
      faceLocal (S j) (y n) (d n) (faceRoot (S j) (y n) (d n) (y n j))
        (y n j) (N n) ≤ faceLocal (S (k n)) (y n) (d n) (u n) (y n (k n)) (N n)) :
    (∀ᶠ n in atTop,k n=i₀) ∧
      Tendsto u atTop (𝓝 (faceRoot (S i₀) Y D (Y i₀)))

theorem faceLocal_eq_log_ratio {n : ℕ} (hn : 0<n) (x : Fin n → ℝ)
    {a B u v : ℝ}
    (ha : a<B-v/(n:ℝ)) (hb : B-v/(n:ℝ)≤B+u/(n:ℝ)) (hB : a<B)
    (hx : ∀ i,a<x i ∧ x i≤B+u/(n:ℝ) ∧ x i≤B)
    (hright : ∀ i,B-v/(n:ℝ)<x i → x i<B+u/(n:ℝ)) :
    faceLocal (Finset.univ.filter (fun i ↦ B-v/(n:ℝ)<x i))
      (fun i ↦ (n:ℝ)*(B-x i)) (B-a) u v n =
    Real.log (likelihood x (a,B+u/(n:ℝ),B-v/(n:ℝ)) / likelihood x (a,B,B))

theorem faceLocal_map {ι κ : Type*} (S : Finset ι) (e : ι ↪ κ)
    (y : κ → ℝ) (d u v : ℝ) (n : ℕ) :
    faceLocal (S.map e) y d u v n=faceLocal S (y ∘ e) d u v n

theorem faceLocal_max_compare {n : ℕ} (hn : 0<n) (x : Fin n → ℝ)
    {a B u v w z : ℝ}
    (ha : a<B-v/(n:ℝ)) (hb : B-v/(n:ℝ)≤B+u/(n:ℝ))
    (hB : a<B) (hx : ∀ i,a<x i ∧ x i≤B)
    (hfit : ∀ i,x i≤B+u/(n:ℝ))
    (hfit' : ∀ i,B-v/(n:ℝ)<x i → x i<B+u/(n:ℝ))
    (htrial : a<B-z/(n:ℝ) ∧ B-z/(n:ℝ)≤B+w/(n:ℝ))
    (htrial' : ∀ i,x i≤B+w/(n:ℝ))
    (htrial'' : ∀ i,B-z/(n:ℝ)<x i → x i<B+w/(n:ℝ))
    (hm : IsMaxOn (likelihood x) domain (a,B+u/(n:ℝ),B-v/(n:ℝ))) :
    faceLocal (Finset.univ.filter (fun i ↦ B-z/(n:ℝ)<x i))
      (fun i ↦ (n:ℝ)*(B-x i)) (B-a) w z n ≤
    faceLocal (Finset.univ.filter (fun i ↦ B-v/(n:ℝ)<x i))
      (fun i ↦ (n:ℝ)*(B-x i)) (B-a) u v n

theorem faceSample_predecessors {n : ℕ} {ι : Type*} [Fintype ι]
    (x : Fin n → ℝ) (e : ι ↪ Fin n) (Y : ι → ℝ) (j : ι)
    (hord : ∀ i j,Y i<Y j ↔ x (e j)<x (e i))
    (hcover : ∀ i,x (e j)<x i → ∃ k,e k=i) :
    (Finset.univ.filter (fun i ↦ Y i<Y j)).map e =
      Finset.univ.filter (fun i ↦ x (e j)<x i)

theorem faceSample_trial_feasible {n : ℕ} (hn : 0<n)
    {ι : Type*} [Fintype ι] (x : Fin n → ℝ) (e : ι ↪ Fin n)
    (Y : ι → ℝ) (j : ι) {a B : ℝ} (hB : a<B)
    (hx : ∀ i,a<x i)
    (hord : ∀ i j,Y i<Y j ↔ x (e j)<x (e i))
    (hcover : ∀ i,x (e j)<x i → ∃ k,e k=i) :
    let S := Finset.univ.filter (fun i ↦ Y i<Y j)
    let y i := (n:ℝ)*(B-x (e i))
    let w := faceRoot S y (B-a) (y j)
    a<B-y j/(n:ℝ) ∧ B-y j/(n:ℝ)≤B+w/(n:ℝ) ∧
      (∀ i,x i≤B+w/(n:ℝ)) ∧
      (∀ i,B-y j/(n:ℝ)<x i → x i<B+w/(n:ℝ))

theorem faceSample_compare {n : ℕ} (hn : 0<n) {ι : Type*} [Fintype ι]
    (x : Fin n → ℝ) (e : ι ↪ Fin n) (Y : ι → ℝ) (k j : ι)
    {a B U : ℝ} (hB : a<B) (hA : a<x (e k))
    (hord : ∀ i j,Y i<Y j ↔ x (e j)<x (e i))
    (hcover : ∀ j i,x (e j)<x i → ∃ k,e k=i)
    (hx : ∀ i,a<x i ∧ x i≤B ∧ x i≤U)
    (hfit : ∀ i,x (e k)<x i → x i<U)
    (hm : IsMaxOn (likelihood x) domain (a,U,x (e k))) :
    let S j := Finset.univ.filter (fun i ↦ Y i<Y j)
    let y i := (n:ℝ)*(B-x (e i))
    faceLocal (S j) y (B-a) (faceRoot (S j) y (B-a) (y j)) (y j) n ≤
      faceLocal (S k) y (B-a) ((n:ℝ)*(U-B)) (y k) n

theorem faceSample_matched_limit {ι : Type*} [Fintype ι] [DecidableEq ι]
    (Y : ι → ℝ) (hY : Function.Injective Y)
    {N : ℕ → ℕ} (hN : Tendsto N atTop atTop)
    (x : ∀ n,Fin (N n) → ℝ) (e : ∀ n,ι ↪ Fin (N n))
    {a U : ℕ → ℝ} {A B R : ℝ} (hAB : A<B)
    (ha : Tendsto a atTop (𝓝 A))
    (hy : ∀ j,Tendsto (fun n ↦ (N n:ℝ)*(B-x n (e n j))) atTop (𝓝 (Y j)))
    (k : ℕ → ι) (j₀ : ι)
    (huniq : let S j := Finset.univ.filter (fun i ↦ Y i<Y j)
      ∀ j,j≠j₀ → faceProfile (S j) Y (B-A) (Y j) (faceRoot (S j) Y (B-A) (Y j)) <
        faceProfile (S j₀) Y (B-A) (Y j₀) (faceRoot (S j₀) Y (B-A) (Y j₀)))
    (hb : ∀ᶠ n in atTop,(N n:ℝ)*(U n-B)∈Icc (-R) R)
    (hcover : ∀ᶠ n in atTop,∀ j i,x n (e n j)<x n i → ∃ k,e n k=i)
    (hfit : ∀ᶠ n in atTop,
      (∀ i,a n<x n i ∧ x n i≤B ∧ x n i≤U n) ∧
      (∀ i,x n (e n (k n))<x n i → x n i<U n) ∧
      IsMaxOn (likelihood (x n)) domain (a n,U n,x n (e n (k n)))) :
    (∀ᶠ n in atTop,k n=j₀) ∧
      Tendsto (fun n ↦ (N n:ℝ)*(U n-B)) atTop
        (𝓝 (faceRoot (Finset.univ.filter (fun i ↦ Y i<Y j₀)) Y (B-A) (Y j₀)))
```

### `TriangFaceMesh.lean` (23 theorems)

```lean
theorem faceMesh_bounds {M K : ℕ} (j : Fin M × Option (Fin K)) :
    (j.1.val:ℝ)≤faceMeshLeft j ∧ faceMeshLeft j≤faceMeshRight j ∧
    faceMeshRight j≤(j.1.val:ℝ)+1

theorem faceMesh_width {M K : ℕ} (j : Fin M × Option (Fin K)) :
    faceMeshRight j-faceMeshLeft j≤1/(K:ℝ)

theorem faceMesh_disjoint (M K : ℕ) :
    Pairwise (fun j k : Fin M × Option (Fin K) ↦
      Disjoint (Ioc (faceMeshLeft j) (faceMeshRight j))
        (Ioc (faceMeshLeft k) (faceMeshRight k)))

theorem faceMesh_cover {M K : ℕ} (hK : 0<K) {x : ℝ}
    (hx : x∈Ioc 0 (M:ℝ)) :
    ∃ j : Fin M × Option (Fin K),x∈Ioc (faceMeshLeft j) (faceMeshRight j)

theorem faceMeshPartition_measurable (M K : ℕ) (j : Option (Fin K)) :
    MeasurableSet (faceMeshPartition M K j)

theorem faceMesh_subset {M K : ℕ} (j : Fin M × Option (Fin K)) :
    Ioc (faceMeshLeft j) (faceMeshRight j)⊆Ioc 0 (M:ℝ)

theorem faceMeshPartition_disjoint (M K : ℕ) :
    Pairwise (fun j k ↦ Disjoint (faceMeshPartition M K j) (faceMeshPartition M K k))

theorem faceMeshPartition_cover (M : ℕ) {K : ℕ} (hK : 0<K) (x : ℝ) :
    ∃ j,x∈faceMeshPartition M K j

theorem faceMeshPartition_inter {M K : ℕ} (j : Fin M × Option (Fin K)) :
    faceMeshPartition M K j.2 ∩ Ioc (j.1.val:ℝ) ((j.1.val:ℝ)+1)=
      Ioc (faceMeshLeft j) (faceMeshRight j)

theorem faceMesh_poisson_mass {M K : ℕ} (hK : 0<K)
    (k : Fin M × Option (Fin K) → ℕ) :
    (poissonLaw 1).real {ω | poissonCellCounts 1 (faceMeshPartition M K) ω=k} =
      ∏ j,(poissonMeasure (faceMeshRight j-faceMeshLeft j).toNNReal).real {k j}

theorem faceProfile_scale {ι : Type*} (S : Finset ι) (y : ι → ℝ)
    {t : ℝ} (ht : 0<t) (d z u : ℝ) :
    faceProfile S (fun j ↦ t*y j) (t*d) (t*z) (t*u)=faceProfile S y d z u

theorem faceRoot_scale {ι : Type*} (S : Finset ι) (y : ι → ℝ)
    {t d z : ℝ} (ht : 0<t) (hd : 0<d) (hy : ∀ j∈S,y j<z) :
    faceRoot S (fun j ↦ t*y j) (t*d) (t*z)=t*faceRoot S y d z

theorem face_scale_one (c : ℝ) (n : ℕ) : Edge.scale c 1 n = c*(n:ℝ)

theorem faceMeshSampleCounts_aemeasurable {M K : ℕ} {Ω : Type*}
    [MeasurableSpace Ω] {P : Measure Ω} {a b : ℝ}
    (s : IIDSample P (law (a,b,b))) (n : ℕ) :
    AEMeasurable (faceMeshSampleCounts (M:=M) (K:=K) s n) P

theorem faceMeshSample_disjoint {M K : ℕ} {a b : ℝ} (hab : a<b) (n : ℕ) :
    Pairwise (fun j k : Fin M × Option (Fin K) ↦
      Disjoint (Ioc (faceMeshLeft j/Edge.scale (2/(b-a)) 1 n)
        (faceMeshRight j/Edge.scale (2/(b-a)) 1 n))
        (Ioc (faceMeshLeft k/Edge.scale (2/(b-a)) 1 n)
        (faceMeshRight k/Edge.scale (2/(b-a)) 1 n)))

theorem faceMesh_rectangle {M K : ℕ} (hK : 0<K) {Ω : Type*}
    [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {a b : ℝ} (hab : a<b) (s : IIDSample P (law (a,b,b)))
    (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m)
    (E : Set (Fin M × Option (Fin K) → ℕ)) (B : Set ℝ) (hB : MeasurableSet B)
    (hnull : gaussianReal 0 ((b-a)^2).toNNReal (frontier B)=0) :
    Tendsto (fun n ↦ P.real ({ω | faceMeshSampleCounts s n ω∈E} ∩
      {ω | rate n*((m.estimate n ω).1-a)∈B})) atTop
      (𝓝 ((poissonLaw 1).real {ω | poissonCellCounts 1 (faceMeshPartition M K) ω∈E} *
        (gaussianReal 0 ((b-a)^2).toNNReal).real B))

theorem faceMeshLabel_mem {M K : ℕ} (hK : 0<K) (x : Ioc (0:ℝ) (M:ℝ)) :
    x.val∈Ioc (faceMeshLeft (faceMeshLabel hK x)) (faceMeshRight (faceMeshLabel hK x))

theorem faceMeshLabel_eq_iff {M K : ℕ} (hK : 0<K) (x : Ioc (0:ℝ) (M:ℝ))
    (j : Fin M × Option (Fin K)) :
    faceMeshLabel hK x=j ↔ x.val∈Ioc (faceMeshLeft j) (faceMeshRight j)

theorem facePrefix_location_mem (ω : PoissonSpace) (M : ℕ)
    (hloc : ∀ p : FaceIndex,(p.1:ℝ)<faceLocation ω p ∧ faceLocation ω p<(p.1:ℝ)+1)
    (p : {p // p∈facePrefix ω M}) :
    faceLocation ω p.val∈Ioc (0:ℝ) (M:ℝ)

theorem faceMeshPoisson_fiber {M K : ℕ} (hK : 0<K)
    (ω : PoissonSpace)
    (hloc : ∀ p : FaceIndex,(p.1:ℝ)<faceLocation ω p ∧ faceLocation ω p<(p.1:ℝ)+1)
    (j : Fin M × Option (Fin K)) :
    Fintype.card {p : {p // p∈facePrefix ω M} //
      faceMeshLabel hK ⟨faceLocation ω p.val,facePrefix_location_mem ω M hloc p⟩=j} =
      poissonCellCounts 1 (faceMeshPartition M K) ω j

theorem faceMeshSample_fiber {M K : ℕ} (hK : 0<K) {Ω : Type*}
    [MeasurableSpace Ω] {P : Measure Ω} {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (n : ℕ) (hn : 0<n) (ω : Ω)
    (j : Fin M × Option (Fin K)) :
    let z i := Edge.scale (2/(b-a)) 1 n*(b-s.obs i ω)
    Fintype.card {i : {i : Fin n // z i∈Ioc (0:ℝ) (M:ℝ)} //
      faceMeshLabel hK ⟨z i.val,i.property⟩=j} = faceMeshSampleCounts s n ω j

theorem faceMeshPoisson_simple_eventually (ω : PoissonSpace) (M : ℕ)
    (hloc : ∀ p : FaceIndex,(p.1:ℝ)<faceLocation ω p ∧ faceLocation ω p<(p.1:ℝ)+1)
    (hdist : Function.Injective (faceLocation ω)) :
    ∀ᶠ K : ℕ in atTop, Function.Injective (fun p : {p // p∈facePrefix ω M} ↦
      faceMeshLabel (Nat.succ_pos K) ⟨faceLocation ω p.val,facePrefix_location_mem ω M hloc p⟩)

theorem faceMesh_matching {M K : ℕ} (hK : 0<K) {Ω : Type*}
    [MeasurableSpace Ω] {P : Measure Ω} {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (n : ℕ) (hn : 0<n) (ω : Ω)
    (η : PoissonSpace)
    (hloc : ∀ p : FaceIndex,(p.1:ℝ)<faceLocation η p ∧ faceLocation η p<(p.1:ℝ)+1)
    (hsimple : Function.Injective (fun p : {p // p∈facePrefix η M} ↦
      faceMeshLabel hK ⟨faceLocation η p.val,facePrefix_location_mem η M hloc p⟩))
    (hcount : faceMeshSampleCounts (M:=M) s n ω=poissonCellCounts 1 (faceMeshPartition M K) η) :
    let z i := Edge.scale (2/(b-a)) 1 n*(b-s.obs i ω)
    ∃ e : {p // p∈facePrefix η M} ↪ Fin n,
      (∀ p,z (e p)∈Ioc 0 (M:ℝ) ∧ |z (e p)-faceLocation η p.val|≤1/(K:ℝ)) ∧
      (∀ i : Fin n,z i∈Ioc 0 (M:ℝ) → ∃ p,e p=i)
```

### `TriangFaceGlobal.lean` (16 theorems)

```lean
theorem faceRoot_map {ι κ : Type*} (S : Finset ι) (e : ι ↪ κ)
    (y : κ → ℝ) {d z : ℝ} (hd : 0<d) (hy : ∀ j∈S,y (e j)<z) :
    faceRoot (S.map e) y d z=faceRoot S (y ∘ e) d z

theorem faceProfile_map {ι κ : Type*} (S : Finset ι) (e : ι ↪ κ)
    (y : κ → ℝ) (d z u : ℝ) :
    faceProfile (S.map e) y d z u=faceProfile S (y ∘ e) d z u

theorem facePrefix_predecessors (ω : PoissonSpace) (M : ℕ)
    (hloc : ∀ p : FaceIndex,(p.1:ℝ)<faceLocation ω p ∧ faceLocation ω p<(p.1:ℝ)+1)
    (p : {p // p∈facePrefix ω M}) :
    (Finset.univ.filter (fun q : {p // p∈facePrefix ω M} ↦
      faceLocation ω q.val<faceLocation ω p.val)).map (Function.Embedding.subtype _) =
      faceBefore ω p.val

theorem faceFitOutput_measurable (b : ℝ) (n : ℕ) : Measurable (faceFitOutput b n)

theorem facePoissonOutput_measurable (d : ℝ) : Measurable (facePoissonOutput d)

theorem faceMatched_output_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (M : ℕ) (R : ℝ) (η : PoissonSpace)
    (hloc : ∀ p : FaceIndex,(p.1:ℝ)<faceLocation η p ∧ faceLocation η p<(p.1:ℝ)+1)
    (hdist : Function.Injective (faceLocation η))
    (hw : facePoissonWins η (facePoissonWinner η))
    (hwin : (facePoissonWinner η).1<M)
    {K N : ℕ → ℕ} (hK : Tendsto K atTop atTop)
    (ω : ℕ → Ω)
    (hgood : ∀ n,faceFitGood s m M R (K n) (N n) (ω n))
    (hcount : ∀ n,faceMeshSampleCounts (M:=M) (K:=K n+1) s (N n) (ω n)=
      poissonCellCounts 1 (faceMeshPartition M (K n+1)) η) :
    Tendsto (fun n ↦ faceFitOutput b (N n) (m.estimate (N n) (ω n))) atTop
      (𝓝 (facePoissonOutput (b-a) η))

theorem faceFitGood_probability [IsProbabilityMeasure P] {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (hm : FaceGlobalFits s m) {ε : ℝ≥0∞} (hε : 0<ε) :
    ∃ R : ℝ, 0≤R ∧ ∀ M : ℕ, (2/(b-a))*R≤M → ∀ K : ℕ,
      ∀ᶠ n in atTop,P {ω | ¬faceFitGood s m M R K n ω}<ε

theorem faceMeshAccept_robust {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (M : ℕ) (R : ℝ) (η : PoissonSpace)
    (hloc : ∀ p : FaceIndex,(p.1:ℝ)<faceLocation η p ∧ faceLocation η p<(p.1:ℝ)+1)
    (hdist : Function.Injective (faceLocation η))
    (hw : facePoissonWins η (facePoissonWinner η))
    (hwin : (facePoissonWinner η).1<M)
    (D : Set ((ℝ × ℝ) × ℝ))
    (hD : facePoissonOutput (b-a) η∉closure D) :
    ∀ᶠ K in atTop,poissonCellCounts 1 (faceMeshPartition M (K+1)) η∉
      faceMeshAccept s m M R K D

theorem faceOutput_rectangle_upper [IsProbabilityMeasure P] {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m)
    (B : Set ℝ) (hB : MeasurableSet B)
    (hBn : gaussianReal 0 ((b-a)^2).toNNReal (frontier B)=0)
    (D : Set ((ℝ × ℝ) × ℝ))
    (hDn : (poissonLaw 1) ((facePoissonOutput (b-a)) ⁻¹' frontier D)=0)
    {ε : ℝ} (hε : 0<ε) :
    ∀ᶠ n in atTop,
      P.real ({ω | faceFitOutput b n (m.estimate n ω)∈D} ∩
        {ω | rate n*((m.estimate n ω).1-a)∈B}) ≤
      (poissonLaw 1).real ((facePoissonOutput (b-a)) ⁻¹' D) *
        (gaussianReal 0 ((b-a)^2).toNNReal).real B+4*ε

theorem faceOutput_rectangle [IsProbabilityMeasure P] {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m)
    (B : Set ℝ) (hB : MeasurableSet B)
    (hBn : gaussianReal 0 ((b-a)^2).toNNReal (frontier B)=0)
    (D : Set ((ℝ × ℝ) × ℝ)) (hD : MeasurableSet D)
    (hDn : (poissonLaw 1) ((facePoissonOutput (b-a)) ⁻¹' frontier D)=0) :
    Tendsto (fun n ↦ P.real ({ω | faceFitOutput b n (m.estimate n ω)∈D} ∩
        {ω | rate n*((m.estimate n ω).1-a)∈B})) atTop
      (𝓝 ((poissonLaw 1).real ((facePoissonOutput (b-a)) ⁻¹' D) *
        (gaussianReal 0 ((b-a)^2).toNNReal).real B))

theorem face_global_augmented_limit [IsProbabilityMeasure P] {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m) :
    letI := poissonLaw_probability 1
    let F := (poissonLaw 1).map (facePoissonOutput (b-a))
    letI := (Measure.isProbabilityMeasure_map_iff (facePoissonOutput_measurable (b-a)).aemeasurable).mpr
      (poissonLaw_probability 1)
    TendstoInDistribution (fun n ω ↦ (rate n*((m.estimate n ω).1-a),
      faceFitOutput b n (m.estimate n ω))) atTop id (fun _ ↦ P)
      ((gaussianReal 0 ((b-a)^2).toNNReal).prod F)

theorem face_global_joint_limit [IsProbabilityMeasure P] {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m) :
    letI := facePoissonArgmaxLaw_probability (b-a)
    TendstoInDistribution (fun n ω ↦ (rate n*((m.estimate n ω).1-a),
      (n:ℝ)*((m.estimate n ω).2.1-b),(n:ℝ)*((m.estimate n ω).2.2-b)))
      atTop id (fun _ ↦ P)
      ((gaussianReal 0 ((b-a)^2).toNNReal).prod (facePoissonArgmaxLaw (b-a)))

theorem face_global_atom_limit [IsProbabilityMeasure P] {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m) :
    Tendsto (fun n ↦ P.real {ω | (m.estimate n ω).2.2=(m.estimate n ω).2.1})
      atTop (𝓝 facePoissonAtomProbability)

theorem facePoissonReflectLaw_probability (d : ℝ) :
    IsProbabilityMeasure (facePoissonReflectLaw d)

theorem left_face_global_joint_limit [IsProbabilityMeasure P] {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,a))) (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m) :
    letI := facePoissonReflectLaw_probability (b-a)
    TendstoInDistribution (fun n ω ↦ (rate n*((m.estimate n ω).2.1-b),
      (n:ℝ)*((m.estimate n ω).1-a),(n:ℝ)*((m.estimate n ω).2.2-a)))
      atTop id (fun _ ↦ P)
      ((gaussianReal 0 ((b-a)^2).toNNReal).prod (facePoissonReflectLaw (b-a)))

theorem left_face_global_atom_limit [IsProbabilityMeasure P] {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,a))) (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m) :
    Tendsto (fun n ↦ P.real {ω | (m.estimate n ω).2.2=(m.estimate n ω).1})
      atTop (𝓝 facePoissonAtomProbability)
```

## Final validation (all nine modules, 2026-12-04)

All nine standalone module checks passed using the prescribed command
from `dev/lean/`, under `timeout 1200`, with
`/usr/bin/time -f '%e s %M KB'`, the CPU wrapper, `nice -n 10`,
and `LEAN_NUM_THREADS=1`. The checks were sequential, one Lean
process at a time. No Mathlib rebuild or package update was requested.

| Module | Lines | Theorems | Wall seconds | Peak KB |
|---|---:|---:|---:|---:|
| TriangFace | 1021 | 41 | 4.85 | 2098856 |
| TriangFaceRates | 1064 | 21 | 10.59 | 2228768 |
| TriangFaceArgmax | 689 | 19 | 3.63 | 1808216 |
| TriangFaceMixed | 765 | 19 | 4.70 | 2067344 |
| TriangFacePoisson | 1074 | 42 | 4.06 | 1823988 |
| TriangFaceGrid | 441 | 10 | 3.13 | 2003948 |
| TriangFaceTransfer | 642 | 13 | 3.25 | 1770456 |
| TriangFaceMesh | 549 | 23 | 3.33 | 1747916 |
| TriangFaceGlobal | 814 | 16 | 4.00 | 1793640 |

The slowest standalone module was `TriangFaceRates` (10.59 s);
it also had the largest standalone peak memory (2,228,768 KB).
All modules are below 1,500 lines, and there were no proof holes
or failed standalone declarations. The only messages were warnings
(e.g. style/deprecation lints).

Final aggregate check, with all nine new modules temporarily
imported in `Asymptotics.lean`:

```text
Build completed successfully (8794 jobs).
9.05 s 1621328 KB
```

The added aggregate imports were removed afterwards.
`git diff --exit-code dev/lean/Asymptotics.lean` returned 0.
No existing Lean file remains edited, no commits were made, and
no board edits were made. The only working-tree changes are
the nine new endpoint modules and this report.

**Required targets:** all closed. **Optional held parameters:**
exact held-mode collapse is proved; additional held-coordinate
asymptotic distributions were not required and are left as written
consequences, not claimed as checked Lean theorems.
