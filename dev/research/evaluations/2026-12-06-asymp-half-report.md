# TASK-687 — two-piece half-family boundary asymptotics

2026-12-06 · codex/asymp-half · working copy (no commit)

## Outcome

**No complete coverage row is claimed.** Eight new checked modules establish
same-sample edge/bulk transform factorization, full compact-window
marked crossing-path convergence, its joint product limit with the actual
width/scale scores for half-GED and half-normal, an extension to integrable
Gaussian selection defects, held-chart geometry, the half-Laplace
uncrossed finite-sample comparison, conditional width uniqueness, and
the exact SNORM profiled mode linearization. Global estimator localization,
the full likelihood process and its unique global maximizer are not proved.
This is partial progress, not an estimator-limit proof.

The actual CSV contains 38 targeted open keys: 16 SGED, 2 SNORM, 14 SSTD,
2 SN and 4 ST. The total agrees with the assignment, but the groups
SNORM/SSTD and SN/ST contain 16 and 6 rows respectively, rather than 14 and 8.
The ledger follows the CSV exactly and excludes ST at SN and other faces.

## Shared coupling

HalfFaceMixed.lean uses the existing rare-window theory in
Threshold/JumpJoint, Endpoint/RareWindowMixed, Edge/General, the
Twopiece2HalfJoint crossing and selection transforms, and the half-density
edge law from Twopiece2PoissonWindows.

For the normalized score characteristic factor B_n(x) =
exp(i <S(x),u>/sqrt(n)), the centered characteristic discrepancy integrated
on x <= D/n, multiplied by n, tends to zero. The proof combines the
index-one edge law (scaled mass tends to cD), dominated convergence of
the restricted score second moment, and restricted Cauchy–Schwarz. No
independence assumption about edge and bulk statistics is introduced.

For any complex mark A of modulus at most one, the exact covariance
identity is E(AB)-EA EB = E[(A-1)(B-EB)]. The finite-n bound multiplies
the integral of |A-1||B-EB| by n, using the unit-disk power inequality.
On a compact rare window it tends to zero. Iid factorization lifts
this to the actual sample; the Laplace/characteristic test does not
require the edge-sum distribution to be atom-free. The mixed_window
theorem additionally handles threshold tests of signed rare-window
sums. These initial results concern finite-grid projections. The continuation
below upgrades them to compact functional weak convergence for the
crossing path (not yet the entire local likelihood).

Copied statements (namespace Asymptotics.HalfFaceMixed; probability
measure and finite-dimensional inner product space instances are
section variables):

```lean
theorem rare_score {c D : ℝ} (edge : Edge.EdgeLaw ν c 1) (hD : 0<D)
    {S : ℝ → E} (hs : Measurable S) (hS : MemLp S 2 ν) (u : E) :
    Tendsto (fun n : ℕ ↦ (n:ℝ) * ∫ x in Iic (D/n),
      ‖scoreChar u S n x - ∫ y, scoreChar u S n y ∂ν‖ ∂ν)
      atTop (𝓝 0)
```

```lean
theorem product_covariance (A B : ℝ→ℂ) (hA : Measurable A) (hB : Measurable B)
    (ha1 : ∀ x,‖A x‖≤1) (hb1 : ∀ x,‖B x‖≤1) (n : ℕ) :
    ‖(∫ x,A x*B x ∂ν)^n-(∫ x,A x ∂ν)^n*(∫ x,B x ∂ν)^n‖ ≤
      (n:ℝ)*(∫ x,‖A x-1‖*‖B x-∫ y,B y ∂ν‖ ∂ν)
```

```lean
theorem mixed_product {c D : ℝ} (edge : Edge.EdgeLaw ν c 1) (hD : 0<D)
    {S : ℝ → E} (hs : Measurable S) (hS : MemLp S 2 ν)
    (u : E) (A : ℕ → ℝ → ℂ) (hA : ∀ n,Measurable (A n))
    (hbound : ∀ n x, ‖A n x‖≤1)
    (hz : ∀ (n : ℕ) (x : ℝ), D/(n:ℝ)<x → A n x=1) :
    Tendsto (fun n : ℕ ↦
      ‖(∫ x,A n x * scoreChar u S n x ∂ν)^n -
        (∫ x,A n x ∂ν)^n * (∫ x,scoreChar u S n x ∂ν)^n‖)
      atTop (𝓝 0)
```

```lean
theorem mixed_laplace {c D : ℝ} (edge : Edge.EdgeLaw ν c 1) (hD : 0<D)
    (s : IIDSample P ν) {S : ℝ→E} (hs : Measurable S) (hS : MemLp S 2 ν)
    (u : E) (F : ℝ→ℝ) (hF : Measurable F) (hn : ∀ x,0≤F x)
    (hz : ∀ x, D≤x → F x=0) :
    Tendsto (fun n : ℕ ↦
      ‖(∫ w, (↑(exp (-∑ i : Fin n,F ((n:ℝ)*s.obs i w))):ℂ) *
        Complex.exp ((↑⟪normalizedScore s S n w,u⟫:ℂ)*Complex.I) ∂P) -
        (↑(∫ w,exp (-∑ i : Fin n,F ((n:ℝ)*s.obs i w)) ∂P):ℂ) *
        (∫ w,Complex.exp ((↑⟪normalizedScore s S n w,u⟫:ℂ)*Complex.I) ∂P)‖)
     atTop (𝓝 0)
```

```lean
theorem mixed_window {c D : ℝ} (edge : Edge.EdgeLaw ν c 1) (hD : 0<D)
    (s : IIDSample P ν) {S : ℝ → E} (hs : Measurable S) (hS : MemLp S 2 ν)
    (u : E) (w : ℕ → ℝ → ℝ) (hw : ∀ n,Measurable (w n))
    (hz : ∀ (n : ℕ) (x : ℝ), D/(n:ℝ)<x → w n x=0) (t : ℝ) :
    Tendsto (fun n : ℕ ↦
      ‖(∫ ω in {ω | t < ∑ i ∈ Finset.range n,w n (s.obs i ω)},
          ∏ i ∈ Finset.range n,scoreChar u S n (s.obs i ω) ∂P) -
        (P.real {ω | t < ∑ i ∈ Finset.range n,w n (s.obs i ω)} : ℂ) *
          (∫ x,scoreChar u S n x ∂ν)^n‖) atTop (𝓝 0)
```

The family transforms below still take the score marginal limit hscore
as an explicit hypothesis; the continuation discharges this hypothesis for fixed-shape GED width and
half-normal ordinary scale. Free shape and other hold chart obligations
remain.

## SGED — mean, nu and sd held first

HalfFaceHeldGeometry reuses SgedHalfHeldChart and SgedKernelLaw. In the
held chart let h = E Z, V = E Z^2 and g = V-h^2 under the standardized
surviving half. The physical inward join displacement has first-order
ratio k = h V/(2g) to the narrow width. The exact log likelihood split
uses a clipped surviving residual, not a signed real power.

```lean
theorem join_width_derivative {μ v σ : ℝ} (hv : 0<v) :
    HasDerivAt (fun w ↦ join μ v σ w-join μ v σ 0-slope v*leftWidth v σ w) 0 0
```

```lean
theorem logDensity_split {v b a d r x : ℝ} (_hb : 0<b) :
    SgedKernel.logDensity x (v,d,a,r) -
      (-log b-log (Gamma (1+1/v))-(x/b)^v) =
    survivorContrast v b a d r x-(max (d-x) 0/a)^v
```

```lean
theorem slope_laplace : slope 1=1
```

```lean
theorem laplace_nonunique {k : ℕ} (c : ℝ) (u : Fin k→ℝ)
    {m : ℝ} (hm : 0<m) (hu : ∀ i,m≤u i) :
    ∃ a b : ℝ, a∈Ioi (0:ℝ) ∧ b∈Ioi (0:ℝ) ∧ a<b ∧
      IsMaxOn (heldProfile 1 c u) (Ioi 0) a ∧
      IsMaxOn (heldProfile 1 c u) (Ioi 0) b
```

The proposed leading contrast for a finite window of marks u_i is
c(k-1)a - sum_i ((ka-u_i)_+/a)^v. At v=1, k=1, so every positive width
below the first positive mark maximizes this leading profile. This
is a concrete obstruction to applying a unique-argmax theorem at
first order on the half-Laplace stratum. A higher-order survivor
comparison is needed, and the theorem does not say the actual
finite-sample likelihood has a tie. Both orientations have this issue.
The continuation below proves a strict finite-sample comparison on
the uncrossed range; it does not yet control all crossed competitors.
For v>1 the actual constrained process convergence, tightness and
uniqueness are still missing. The fully held mask eliminates other
bulk nuisance error but not the width-fraction localization problem.

## SGED — other masks and all free

The half-GED peak is 1/[b Gamma(1+1/v)] and bounds the crossing-band
integrand. The actual half-GED law supplies the index-one edge condition.
For free or held shape and width the following mixed transform is
proved at the fixed truth, conditional on the bulk score limit:

```lean
theorem ged_mixed {v b D : ℝ} (hv : 0<v) (hb : 0<b) (hD : 0<D)
    (s : IIDSample P (halfLaw v b)) {S : ℝ→E} (hs : Measurable S) (hS : MemLp S 2 (halfLaw v b))
    (u : E) {k : ℕ} {a d l : Fin k→ℝ} (ha : ∀ j,0<a j)
    (hd : ∀ j,d j≤D) (hl : ∀ j,0≤l j) {z : ℂ}
    (hscore : Tendsto (fun n ↦ ∫ w,Complex.exp ((↑⟪normalizedScore s S n w,u⟫:ℂ)*Complex.I) ∂P)
      atTop (𝓝 z)) :
    Tendsto (fun n : ℕ ↦ ∫ w, (↑(exp (-∑ i : Fin n,cost v a d l ((n:ℝ)*s.obs i w))):ℂ) *
        Complex.exp ((↑⟪normalizedScore s S n w,u⟫:ℂ)*Complex.I) ∂P)
      atTop (𝓝 ((↑(exp (-(peak v b*(∫ x in Ioo (0:ℝ) D,1-exp (-cost v a d l x))))):ℂ)*z))
```

HalfFaceProfile proves strict convexity of the finite-window crossing
penalty in reciprocal leakage t=1/a when the surplus q=d-a is fixed,
v>1, and a mark lies strictly below q. This proves *width* uniqueness
at a fixed such surplus; it does not prove existence or uniqueness of
the maximizer over surplus, nor includes the hard-width-zero seam.

```lean
theorem width_unique {k : ℕ} {v q : ℝ} (hv : 1<v) (u : Fin k→ℝ)
    (i : Fin k) (hi : u i<q) {s t : ℝ}
    (hs : IsMinOn (penalty v q u) (Ioi 0) s) (hs' : s∈Ioi (0:ℝ))
    (ht : IsMinOn (penalty v q u) (Ioi 0) t) (ht' : t∈Ioi (0:ℝ)) :
    s=t
```

A possible continuation uses the existing countable-ties lemma
in Twopiece3PoissonProfileUnique after conditioning on a random spatial
rescaling of finite Poisson marks; the hard component and tails must
still be included. This was not established.

Escapes: narrow width to zero in either orientation, shape-infinite
uniform face, free-scale collapse, escaping join/width/shape as
allowed by the mask. The audited peak bound is a truth envelope
for the crossing calculation, not a competitive likelihood
envelope. Global exclusion of the non-truth escapes is unfinished.
A held mean or SD couples the join and widths; the remaining masks
require their respective constrained bulk expansion and localization.
The skew coordinate transfer would be n^(-1/2) in reciprocal skew
on the right and skew on the left if the vanishing fraction is
O_P(1/n); that estimator rate is not proved. No finite joint Fisher
information applies to the singular coordinates, and the surviving
width/shape covariance in reported coordinates has not been supplied.

## SNORM

HalfFaceNormalProfile reuses UnivariateML.TwoPieceNormal.modeProfile
and its allFree_graph and allFree_halfFace characterization. For
centered nonnegative data, define L_n(d)=sum(d/n-X_i)_+^2,
R_n(d)=sum(X_i-d/n)_+^2, Q_n=sum X_i^2, A_n(d)=sum(d-nX_i)_+^2.
The exact scaled cube-root profile is
n[(L_n/n)^(1/3)+(R_n/n)^(1/3)-(Q_n/n)^(1/3)].
Its left term is exactly A_n^(1/3), even when that side is zero.
Using the difference of cubes and L_n <= (d_+)^2/n yields the
following deterministic linearization for any moving convergent d_n:

```lean
theorem moving_linearization (x : (n:ℕ)→Fin n→ℝ) (hx : ∀ n i,0≤x n i)
    {m₁ m₂ : ℝ} (h₂ : 0<m₂)
    (hm₁ : Tendsto (fun n : ℕ ↦ (∑ i,x n i)/(n:ℝ)) atTop (𝓝 m₁))
    (hm₂ : Tendsto (fun n : ℕ ↦ (∑ i,(x n i)^2)/(n:ℝ)) atTop (𝓝 m₂))
    (d : ℕ→ℝ) {d₀ : ℝ} (hd : Tendsto d atTop (𝓝 d₀)) :
    Tendsto (fun n : ℕ ↦ localProfile (x n) (d n)-root (markSum (x n) (d n)))
      atTop (𝓝 (-2*d₀*m₁/(3*(root m₂)^2)))
```

This reduces the exact local mode criterion to a cube-root Poisson
crossing penalty minus a linear trend. At half-normal truth physical
scale b the proposed values are E X=b sqrt(2/pi), E X^2=b^2 and peak
sqrt(2/pi)/b. The surviving ordinary-scale information is 2/b^2, now verified by
HalfFaceGedBulk.normalScore_information and normalScore_clt. The empirical
first-moment substitution in the profiled criterion is not yet transferred.
The actual profile allows the zero-width endpoint, so an argument
restricted to positive narrow widths would lose possible limiting
mass. The competing opposite half trace and scale collapse require
global exclusion in probability. The local route now has the compact squared-crossing path jointly with the
actual ordinary scale score. It still needs uniform transfer of the profiled
mode criterion, dyadic mode-rate localization, uniqueness, and transfer of profiled
scale and skew to reported mean/SD/skew. Both rows remain open.

## SSTD

The finite-grid mixed transform is proved at the actual half-Student
law, including the inverse-df-zero half-normal. The Student penalty
log(1+t z^2)(1+t)/(2t) is not replaced by a quadratic except at t=0.
The previous halfStudentDensity_peak is the truth envelope.

```lean
theorem student_mixed {t b D : ℝ} (ht : t∈Icc (0:ℝ) 1) (hb : 0<b) (hD : 0<D)
    (s : IIDSample P (halfStudentLaw t b)) {S : ℝ→E} (hs : Measurable S) (hS : MemLp S 2 (halfStudentLaw t b))
    (u : E) {k : ℕ} {a d l : Fin k→ℝ} (hd : ∀ j,d j≤D) (hl : ∀ j,0≤l j) {z : ℂ}
    (hscore : Tendsto (fun n ↦ ∫ w,Complex.exp ((↑⟪normalizedScore s S n w,u⟫:ℂ)*Complex.I) ∂P)
      atTop (𝓝 z)) :
    Tendsto (fun n : ℕ ↦ ∫ w, (↑(exp (-∑ i : Fin n,studentCost t a d l ((n:ℝ)*s.obs i w))):ℂ) *
        Complex.exp ((↑⟪normalizedScore s S n w,u⟫:ℂ)*Complex.I) ∂P)
      atTop (𝓝 ((↑(exp (-(halfStudentDensity t b 0*(∫ x in Ioo (0:ℝ) D,1-exp (-studentCost t a d l x))))):ℂ)*z))
```

Competing escapes include the opposite half law, normal and df-two
faces, and joint skew/shape/width paths, including scale collapse.
The normal seam adds a one-sided inverse-df bulk coordinate. The
reported mean/SD restrictions use the ordinary-width moment chart.
The actual bulk information, constraint tangent, local likelihood
remainder, uniform global exclusion and argmax remain unfinished
for every mask and corner. The peak envelope does not supply
competitive likelihood control over these escapes.

## SN and ST

The normal selection defect is integrable over the whole positive
half-line by the previous Mills bound (gaussian_selection_defect).
The new integrable_defect_product proof uses this actual spatial
envelope. After substitution x=u/n the scaled covariance bound is
dominated by 2c(1-A(u)) with 0<=A<=1, and the centered characteristic
factor tends to zero pointwise when the score is continuous at
zero. Dominated convergence proves factorization without replacing
the selection kernel by a narrow compact-band two-piece penalty.

```lean
theorem integrable_defect_product {p : ℝ→ℝ} {c : ℝ}
    (hp : Measurable p) (hn : ∀ x,0≤p x) (hc : 0≤c)
    (hbound : ∀ x>0,p x≤c)
    (hν : ν=(volume.restrict (Ioi (0:ℝ))).withDensity (fun x ↦ ENNReal.ofReal (p x)))
    {S : ℝ→E} (hs : Measurable S) (hcont : ContinuousAt S 0)
    (u : E) (A : ℝ→ℝ) (hA : Measurable A) (hA0 : ∀ x,0≤A x)
    (hA1 : ∀ x,A x≤1) (hI : IntegrableOn (fun x ↦ 1-A x) (Ioi 0)) :
    Tendsto (fun n : ℕ ↦
      ‖(∫ x,(A ((n:ℝ)*x):ℂ)*scoreChar u S n x ∂ν)^n -
        (∫ x,(A ((n:ℝ)*x):ℂ) ∂ν)^n * (∫ x,scoreChar u S n x ∂ν)^n‖)
      atTop (𝓝 0)
```

```lean
theorem normal_selection_mixed {b a : ℝ} (hb : 0<b) (ha : 0<a) (d : ℝ)
    (s : IIDSample P (halfStudentLaw 0 b))
    {S : ℝ→E} (hs : Measurable S) (hcont : ContinuousAt S 0) (u : E) {z : ℂ}
    (hscore : Tendsto (fun n ↦ ∫ w,Complex.exp ((↑⟪normalizedScore s S n w,u⟫:ℂ)*Complex.I) ∂P)
      atTop (𝓝 z)) :
    Tendsto (fun n : ℕ ↦ ∫ w,
        (↑(∏ i : Fin n, Φ (((n:ℝ)*s.obs i w-d)/a)):ℂ) *
        Complex.exp ((↑⟪normalizedScore s S n w,u⟫:ℂ)*Complex.I) ∂P)
      atTop (𝓝 ((↑(exp (-(halfStudentDensity 0 b 0*(∫ x in Ioi (0:ℝ),1-Φ ((x-d)/a))))):ℂ)*z))
```

This is the actual Gaussian selection factor in the SN half-normal
experiment, for positive transition width. The ST half-normal
corner still needs transfer of the actual moving-df selection factor;
the finite-df ST selection argument depends on x through
sqrt((nu+1)/(nu+z^2)) and uses a Student CDF. The two-piece Student
transform is **not** an ST selection theorem. No finite-df ST
selection-tail envelope or transform was proved in this turn.

SN escapes include opposite slant infinity and scale/location
escapes. ST also has finite Student, normal and half-law corners
and scale-collapse paths with df-dependent multiplicity. The
integrable selection envelope is not an escape envelope.
Global competitive exclusion, reciprocal-slant-zero topology,
bulk information and local expansion, and global argmax are still
needed. Ordinary joint information is not meaningful for the
singular support/slant coordinates; the surviving-coordinate
information has not been proved in the reported chart. The normal ordinary
scale score variance and CLT are now available, but not the ST df score or
its joint transfer.

## Continuation: joint compact path laws

The main remaining coupling gap from TASK-682 is now narrowed substantially.
HalfFaceJointLaw.joint_limit proves product convergence from the two
marginal limits when the signed scalar crossing marks vanish outside
the rare band, with no atom-free hypothesis. It packs the scalar mark
and finite-dimensional score into the L2 product inner space, uses
the exact iid characteristic product, and applies Lévy convergence.
For a continuous path on a compact parameter set, finite scalar
projections are sums of the same sample marks. The following makes
the product law functional for a scalar ordinary bulk score:

```lean
theorem joint_limit {c D : ℝ} (edge : Edge.EdgeLaw ν c 1) (hD : 0<D)
    (s : IIDSample P ν) (F : ℕ→ℝ→ℝ) (hF : ∀ n,Measurable (F n))
    (hz : ∀ (n : ℕ) (x : ℝ), D/(n:ℝ)<x → F n x=0)
    {S : ℝ→E} (hs : Measurable S) (hS : MemLp S 2 ν)
    {Q : Measure ℝ} [IsProbabilityMeasure Q] {N : Measure E} [IsProbabilityMeasure N]
    (hX : TendstoInDistribution (markedSum s F) atTop id (fun _ ↦ P) Q)
    (hY : TendstoInDistribution (normalizedScore s S) atTop id (fun _ ↦ P) N) :
    TendstoInDistribution (fun n w ↦ (markedSum s F n w,normalizedScore s S n w)) atTop
      id (fun _ ↦ P) (Q.prod N)
```

```lean
theorem functional_coupling {c D : ℝ} (edge : Edge.EdgeLaw ν c 1) (hD : 0<D)
    (s : IIDSample P ν) (f : ℕ→ℝ→C(T,ℝ)) (hf : ∀ n t,Measurable (fun x ↦ f n x t))
    (hz : ∀ (n : ℕ) (x : ℝ), D/(n:ℝ)<x → f n x=0)
    {S : ℝ→ℝ} (hs : Measurable S) (hS : MemLp S 2 ν)
    (Q : ProbabilityMeasure C(T,ℝ)) (N : ProbabilityMeasure ℝ)
    (hG : TendstoInDistribution (samplePath s f) atTop id (fun _ ↦ P) (Q : Measure C(T,ℝ)))
    (hY : TendstoInDistribution (normalizedScore s S) atTop id (fun _ ↦ P) (N : Measure ℝ)) :
    TendstoInDistribution (fun n w ↦ (samplePath s f n w,normalizedScore s S n w)) atTop
      id (fun _ ↦ P) ((Q : Measure C(T,ℝ)).prod (N : Measure ℝ))
```

HalfFacePathLaw proves the *marginal* compact path convergence instead
of assuming it: the signed one-point characteristic exponent is derived
by dominated convergence of the rescaled density on (0,D], followed
by the complex binomial-to-exponential limit. The existing
Twopiece2PoissonWindows.edge_mark_path_tight supplies tightness (compact
Minkowski sums with a tight number of marks). The characteristic functions
of each finite evaluation projection identify every Prokhorov cluster
point. Lévy uniqueness in a Euclidean space of finite evaluations and
RateupFunctionalLimit.measure_ext_evaluations identify the entire
continuous-path law. Its characteristic functional is the marked Poisson
exponent; the construction does not assume a path limit or a Gaussian
increment bound. The law is identified by its characteristic functional
rather than on a separate explicitly constructed canonical Poisson
sample space.

```lean
theorem signed_transform {p : ℝ→ℝ} {c D : ℝ}
    (hp : Measurable p) (hn : ∀ x,0≤p x) (hc : 0≤c)
    (hb : ∀ x>0,p x≤c) (hcont : ContinuousAt p 0) (hpc : p 0=c)
    (hν : ν=(volume.restrict (Ioi (0:ℝ))).withDensity (fun x ↦ ENNReal.ofReal (p x)))
    (s : IIDSample P ν) (F : ℝ→ℝ) (hF : Measurable F) (hz : ∀ x, D<x → F x=0) :
    Tendsto (fun n : ℕ ↦ ∫ w,Complex.exp ((↑(∑ i : Fin n,F ((n:ℝ)*s.obs i w)):ℂ)*Complex.I) ∂P)
      atTop (𝓝 (Complex.exp ((c:ℂ)*(∫ x in Ioc (0:ℝ) D,
        Complex.exp ((F x:ℂ)*Complex.I)-1))))
```

```lean
theorem marked_path_limit {p : ℝ→ℝ} {c D : ℝ}
    (hp : Continuous p) (hn : ∀ x,0≤p x) (hc : 0<c) (hpc : p 0=c)
    (hb : ∀ x>0,p x≤c) (hD : 0<D)
    (hν : ν=(volume.restrict (Ioi (0:ℝ))).withDensity (fun x ↦ ENNReal.ofReal (p x)))
    (s : IIDSample P ν) (mark : ℝ→C(T,ℝ)) (hm : Measurable mark)
    (hcont : ContinuousOn mark (Icc 0 D)) (hz : ∀ x,D<x → mark x=0) :
    ∃ Q : ProbabilityMeasure C(T,ℝ),
      TendstoInDistribution (markPath s mark) atTop id (fun _ ↦ P) (Q : Measure C(T,ℝ)) ∧
      ∀ I a, charFun ((Q : Measure C(T,ℝ)).map (projection I a)) 1 =
        Complex.exp ((c:ℂ)*(∫ x in Ioc (0:ℝ) D,
          Complex.exp ((projection I a (mark x):ℂ)*Complex.I)-1))
```

```lean
theorem marked_path_score_limit {p : ℝ→ℝ} {c D : ℝ}
    (hp : Continuous p) (hn : ∀ x,0≤p x) (hc : 0<c) (hpc : p 0=c)
    (hb : ∀ x>0,p x≤c) (hD : 0<D)
    (hν : ν=(volume.restrict (Ioi (0:ℝ))).withDensity (fun x ↦ ENNReal.ofReal (p x)))
    (s : IIDSample P ν) (mark : ℝ→C(T,ℝ)) (hm : Measurable mark)
    (hcont : ContinuousOn mark (Icc 0 D)) (hz : ∀ x,D<x → mark x=0)
    {S : ℝ→ℝ} (hs : Measurable S) (hS : MemLp S 2 ν)
    (N : ProbabilityMeasure ℝ)
    (hCLT : TendstoInDistribution (normalizedScore s S) atTop id (fun _ ↦ P) (N : Measure ℝ)) :
    ∃ Q : ProbabilityMeasure C(T,ℝ),
      TendstoInDistribution (fun n w ↦ (markPath s mark n w,normalizedScore s S n w))
        atTop id (fun _ ↦ P) ((Q : Measure C(T,ℝ)).prod (N : Measure ℝ)) ∧
      ∀ I a, charFun ((Q : Measure C(T,ℝ)).map (projection I a)) 1 =
        Complex.exp ((c:ℂ)*(∫ x in Ioc (0:ℝ) D,
          Complex.exp ((projection I a (mark x):ℂ)*Complex.I)-1))
```

```lean
theorem ged_path_limit {v b D lo hi : ℝ} (hv : 0<v) (hb : 0<b) (hD : 0<D) (hlo : 0<lo)
    (s : IIDSample P (halfLaw v b)) :
    ∃ Q : ProbabilityMeasure C(Window D lo hi,ℝ),
      TendstoInDistribution (markPath s (gedMark hlo v hv)) atTop id (fun _ ↦ P) (Q : Measure C(Window D lo hi,ℝ)) ∧
      ∀ I a, charFun ((Q : Measure C(Window D lo hi,ℝ)).map (projection I a)) 1 =
        Complex.exp ((peak v b:ℂ)*(∫ x in Ioc (0:ℝ) D,
          Complex.exp ((projection I a (gedMark hlo v hv x):ℂ)*Complex.I)-1))
```

```lean
theorem student_path_limit {t b D lo hi : ℝ} (ht : t∈Icc (0:ℝ) 1) (hb : 0<b)
    (hD : 0<D) (hlo : 0<lo) (s : IIDSample P (halfStudentLaw t b)) :
    ∃ Q : ProbabilityMeasure C(Window D lo hi,ℝ),
      TendstoInDistribution (markPath s (studentMark hlo t ht.1)) atTop id (fun _ ↦ P)
        (Q : Measure C(Window D lo hi,ℝ)) ∧
      ∀ I a, charFun ((Q : Measure C(Window D lo hi,ℝ)).map (projection I a)) 1 =
        Complex.exp ((halfStudentDensity t b 0:ℂ)*(∫ x in Ioc (0:ℝ) D,
          Complex.exp ((projection I a (studentMark hlo t ht.1 x):ℂ)*Complex.I)-1))
```

```lean
theorem normal_profile_path_limit {b D : ℝ} (hb : 0<b) (hD : 0<D)
    (s : IIDSample P (halfStudentLaw 0 b)) :
    ∃ Q : ProbabilityMeasure C(Icc (-D) D,ℝ),
      TendstoInDistribution (markPath s (squareMark D)) atTop id (fun _ ↦ P)
        (Q : Measure C(Icc (-D) D,ℝ)) ∧
      ∀ I a, charFun ((Q : Measure C(Icc (-D) D,ℝ)).map (projection I a)) 1 =
        Complex.exp ((halfStudentDensity 0 b 0:ℂ)*(∫ x in Ioc (0:ℝ) D,
          Complex.exp ((projection I a (squareMark D x):ℂ)*Complex.I)-1))
```

The GED and Student paths are for compact windows bounded away from
zero narrow width and with shape fixed at truth. Student includes t=0.
The SNORM square-mark path is on the compact mode interval alone, so
its profiled crossing statistic includes the zero-width seam. For
SGED and SSTD the unprofiled zero-width seam, varying shape and
held moment constraints are still not supplied.

## Continuation: actual GED and normal scale scores

HalfFaceGedBulk obtains the half-GED power moments directly from the
existing right standardized gamma integral. Under truth the ordinary
width score is S(x)=(v (x/b)^v-1)/b; it is square integrable, centered
and has variance v/b^2. The scalar iid CLT gives its Gaussian law.
For the half-normal, the exact law equality to half-GED at v=2 and
GED width sqrt(2)*b transfers this score and its CLT. The ordinary
normal-width score is ((x/b)^2-1)/b, of variance 2/b^2.

```lean
theorem score_information {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    (∫ x,score v b x^2 ∂halfLaw v b)=v/b^2
```

```lean
theorem score_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {v b : ℝ} (hv : 0<v) (hb : 0<b) (s : IIDSample P (halfLaw v b)) :
    TendstoInDistribution (normalizedScore s (score v b)) atTop id (fun _ ↦ P)
      (gaussianReal 0 (v/b^2).toNNReal)
```

```lean
theorem normal_law_eq {b : ℝ} (hb : 0<b) :
    halfStudentLaw 0 b=halfLaw 2 (sqrt 2*b)
```

```lean
theorem normalScore_information {b : ℝ} (hb : 0<b) :
    (∫ x,normalScore b x^2 ∂halfStudentLaw 0 b)=2/b^2
```

```lean
theorem normalScore_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {b : ℝ} (hb : 0<b) (s : IIDSample P (halfStudentLaw 0 b)) :
    TendstoInDistribution (normalizedScore s (normalScore b)) atTop id (fun _ ↦ P)
      (gaussianReal 0 (2/b^2).toNNReal)
```

The two resulting compact joint path/score limits discharge the actual
bulk marginal hypothesis, for the fixed-shape ordinary width and the
half-normal ordinary scale respectively:

```lean
theorem ged_width_joint {v b D lo hi : ℝ} (hv : 0<v) (hb : 0<b) (hD : 0<D) (hlo : 0<lo)
    (s : IIDSample P (halfLaw v b)) :
    ∃ Q : ProbabilityMeasure C(Window D lo hi,ℝ),
      TendstoInDistribution (fun n w ↦
        (markPath s (gedMark hlo v hv) n w,normalizedScore s (score v b) n w))
        atTop id (fun _ ↦ P) ((Q : Measure C(Window D lo hi,ℝ)).prod (gaussianReal 0 (v/b^2).toNNReal)) ∧
      ∀ I a, charFun ((Q : Measure C(Window D lo hi,ℝ)).map (projection I a)) 1 =
        Complex.exp ((peak v b:ℂ)*(∫ x in Ioc (0:ℝ) D,
          Complex.exp ((projection I a (gedMark hlo v hv x):ℂ)*Complex.I)-1))
```

```lean
theorem normal_profile_joint {b D : ℝ} (hb : 0<b) (hD : 0<D)
    (s : IIDSample P (halfStudentLaw 0 b)) :
    ∃ Q : ProbabilityMeasure C(Icc (-D) D,ℝ),
      TendstoInDistribution (fun n w ↦
        (markPath s (squareMark D) n w,normalizedScore s (normalScore b) n w))
        atTop id (fun _ ↦ P) ((Q : Measure C(Icc (-D) D,ℝ)).prod (gaussianReal 0 (2/b^2).toNNReal)) ∧
      ∀ I a, charFun ((Q : Measure C(Icc (-D) D,ℝ)).map (projection I a)) 1 =
        Complex.exp ((halfStudentDensity 0 b 0:ℂ)*(∫ x in Ioc (0:ℝ) D,
          Complex.exp ((projection I a (squareMark D x):ℂ)*Complex.I)-1))
```

These are actual local *crossing statistics* and actual surviving width
scores, not yet the entire log-likelihood. In particular the surviving
penalty's local likelihood expansion and coordinate restrictions and
global localization must still be proved. The latter is the main
remaining obstacle to a whole-row result.

## Continuation: exact all-held Laplace comparison

HalfFaceLaplaceHeld standardizes the right half-Laplace truth to join 0,
mean 1 and SD 1, with z=left/right width. Write h=sqrt(1+z^2).
The exact held chart has widths z/h and 1/h and join 1-(1-z)/h.
For an uncrossed sample with mean M, the per-observation log contrast is

    U(M,z) = log h - log(1+z) + z + (1-h)(M-1).

Its derivative is z/(1+z)+z/(1+z^2)-z(M-1)/h.
For M<=3/2 this is positive on 0<z<1: the first term is at least z/2,
the subtracted term is at most z/2, and the middle term is positive.
Thus the exact higher-order gain favors the furthest feasible uncrossed
join, even though the first-order Poisson profile is flat there.

```lean
theorem chart_z {z : ℝ} (hz : 0≤z) :
    let w := z/(1+z)
    leftWidth 1 1 w = left z ∧ rightWidth 1 1 w=right z ∧
      SgedHalfHeldChart.join 1 1 1 w=joinZ z
```

```lean
theorem uncrossed_strictMono {M : ℝ} (hM : M≤3/2) :
    StrictMonoOn (uncrossed M) (Icc (0:ℝ) 1)
```

```lean
theorem uncrossed_sample_increase {n : ℕ} (hn : 0<n) (x : Fin n→ℝ)
    (hM : (∑ i,x i)/(n:ℝ)≤3/2) {s t : ℝ} (hs : 0<s)
    (hst : s<t) (ht : t≤1)
    (hxs : ∀ i,joinZ s≤x i) (hxt : ∀ i,joinZ t≤x i) :
    (∑ i : Fin n,SgedKernel.logDensity (x i) (1,joinZ s,left s,right s)) <
      ∑ i : Fin n,SgedKernel.logDensity (x i) (1,joinZ t,left t,right t)
```

This is stronger than diagnosing the first-order tie. It is not a
proof of the global estimator limit on the Laplace stratum: the
competitive crossed region, global width localization, and the
probabilistic comparison to the minimum observation remain open.
For the whole held row, non-Laplace shapes likewise need global
localization and argmax uniqueness.

## Validation

Eight new modules checked individually with the requested timeout,
CPU wrapper, nice and LEAN_NUM_THREADS=1:

| Module | wall seconds | peak RSS KiB |
|---|---:|---:|
| HalfFaceMixed | 3.82 | 2,239,536 |
| HalfFaceHeldGeometry | 2.25 | 1,864,656 |
| HalfFaceProfile | 2.76 | 1,805,496 |
| HalfFaceNormalProfile | 3.11 | 1,838,640 |
| HalfFaceLaplaceHeld | 2.67 | 1,900,664 |
| HalfFaceJointLaw | 3.26 | 2,188,912 |
| HalfFaceGedBulk | 3.94 | 1,915,524 |
| HalfFacePathLaw | 4.20 | 2,004,700 |

All main printed axiom audits give only propext, Classical.choice,
Quot.sound. No added axioms, admitted proofs or vendor changes.
The hscore assumption in the family transformations and the
deterministic moment convergence assumptions in the SNORM theorem
are explicit, not hidden in a structure. The final aggregate build included all eight modules (including the
last GED/normal joint instantiations), succeeded with 11,728 jobs, exit
0, wall time 12.90 s and peak RSS 1,688,328 KiB. The initial dependency
build succeeded in 14 min 50.21 s, peak RSS 1,983,568 KiB. An intermediate
build caught a transport rewrite in the path coupling; corrected and
rechecked. Temporary imports were restored; git diff --exit-code
dev/lean/Asymptotics.lean returned zero. No commits, board, coverage,
existing source, or vendor edits.

## Updated coverage ledger

| Family | Regime | Point | Status | Theorem or remaining obligation |
|---|---|---|---|---|
| sged | all free | right translated half-GED [atlas limit 26] | open | HalfFacePathLaw.ged_width_joint (fixed shape); held constraint/full local expansion, escape localization, unique argmax open |
| sged | all free | left translated half-GED [atlas limit 27] | open | HalfFacePathLaw.ged_width_joint (fixed shape); held constraint/full local expansion, escape localization, unique argmax open |
| sged | mean | right translated half-family [atlas limit 2] | open | HalfFacePathLaw.ged_width_joint (fixed shape); held constraint/full local expansion, escape localization, unique argmax open |
| sged | mean | left translated half-family [atlas limit 3] | open | HalfFacePathLaw.ged_width_joint (fixed shape); held constraint/full local expansion, escape localization, unique argmax open |
| sged | mean+nu | right translated half-family [atlas limit 14] | open | HalfFacePathLaw.ged_width_joint (fixed shape); held constraint/full local expansion, escape localization, unique argmax open |
| sged | mean+nu | left translated half-family [atlas limit 15] | open | HalfFacePathLaw.ged_width_joint (fixed shape); held constraint/full local expansion, escape localization, unique argmax open |
| sged | mean+nu+sd | right translated half-family [atlas limit 22] | open | HalfFaceLaplaceHeld.uncrossed_sample_increase; first-order Laplace stratum tie partly resolved; crossed/global localization and estimator limit open |
| sged | mean+nu+sd | left translated half-family [atlas limit 23] | open | HalfFaceLaplaceHeld.uncrossed_sample_increase; first-order Laplace stratum tie partly resolved; crossed/global localization and estimator limit open |
| sged | mean+sd | right translated half-family [atlas limit 12] | open | HalfFacePathLaw.ged_width_joint (fixed shape); held constraint/full local expansion, escape localization, unique argmax open |
| sged | mean+sd | left translated half-family [atlas limit 13] | open | HalfFacePathLaw.ged_width_joint (fixed shape); held constraint/full local expansion, escape localization, unique argmax open |
| sged | nu | right translated half-family [atlas limit 7] | open | HalfFacePathLaw.ged_width_joint (fixed shape); held constraint/full local expansion, escape localization, unique argmax open |
| sged | nu | left translated half-family [atlas limit 8] | open | HalfFacePathLaw.ged_width_joint (fixed shape); held constraint/full local expansion, escape localization, unique argmax open |
| sged | nu+sd | right translated half-family [atlas limit 19] | open | HalfFacePathLaw.ged_width_joint (fixed shape); held constraint/full local expansion, escape localization, unique argmax open |
| sged | nu+sd | left translated half-family [atlas limit 20] | open | HalfFacePathLaw.ged_width_joint (fixed shape); held constraint/full local expansion, escape localization, unique argmax open |
| sged | sd | right translated half-family [atlas limit 5] | open | HalfFacePathLaw.ged_width_joint (fixed shape); held constraint/full local expansion, escape localization, unique argmax open |
| sged | sd | left translated half-family [atlas limit 6] | open | HalfFacePathLaw.ged_width_joint (fixed shape); held constraint/full local expansion, escape localization, unique argmax open |
| sn | all free | hnorm [atlas limit 1] | open | HalfFaceMixed.normal_selection_mixed; actual score, hard seam and global argmax open |
| sn | all free | reflected translated half-normal [atlas limit 2] | open | HalfFaceMixed.normal_selection_mixed; actual score, hard seam and global argmax open |
| snorm | all free | hnorm [atlas limit 2] | open | HalfFacePathLaw.normal_profile_joint with HalfFaceNormalProfile.moving_linearization; global mode/width rate and Poisson argmax open |
| snorm | all free | reflected translated half-normal [atlas limit 3] | open | HalfFacePathLaw.normal_profile_joint with HalfFaceNormalProfile.moving_linearization; global mode/width rate and Poisson argmax open |
| sstd | all free | hnorm [atlas limit 56] | open | HalfFacePathLaw.student_path_limit; actual finite-df bulk score and constraint, escape localization, argmax open |
| sstd | all free | reflected translated half-normal [atlas limit 57] | open | HalfFacePathLaw.student_path_limit; actual finite-df bulk score and constraint, escape localization, argmax open |
| sstd | all free | translated half-t [atlas limit 58] | open | HalfFacePathLaw.student_path_limit; actual finite-df bulk score and constraint, escape localization, argmax open |
| sstd | all free | reflected translated half-t [atlas limit 59] | open | HalfFacePathLaw.student_path_limit; actual finite-df bulk score and constraint, escape localization, argmax open |
| sstd | mean | hnorm [atlas limit 1] | open | HalfFacePathLaw.student_path_limit; actual finite-df bulk score and constraint, escape localization, argmax open |
| sstd | mean | ht [atlas limit 11] | open | HalfFacePathLaw.student_path_limit; actual finite-df bulk score and constraint, escape localization, argmax open |
| sstd | mean+nu | ht [atlas limit 33] | open | HalfFacePathLaw.student_path_limit; actual finite-df bulk score and constraint, escape localization, argmax open |
| sstd | mean+nu+sd | ht [atlas limit 46] | open | HalfFacePathLaw.student_path_limit; actual finite-df bulk score and constraint, escape localization, argmax open |
| sstd | mean+sd | hnorm [atlas limit 5] | open | HalfFacePathLaw.student_path_limit; actual finite-df bulk score and constraint, escape localization, argmax open |
| sstd | mean+sd | ht [atlas limit 29] | open | HalfFacePathLaw.student_path_limit; actual finite-df bulk score and constraint, escape localization, argmax open |
| sstd | nu | ht [atlas limit 20] | open | HalfFacePathLaw.student_path_limit; actual finite-df bulk score and constraint, escape localization, argmax open |
| sstd | nu+sd | ht [atlas limit 39] | open | HalfFacePathLaw.student_path_limit; actual finite-df bulk score and constraint, escape localization, argmax open |
| sstd | sd | hnorm [atlas limit 3] | open | HalfFacePathLaw.student_path_limit; actual finite-df bulk score and constraint, escape localization, argmax open |
| sstd | sd | ht [atlas limit 16] | open | HalfFacePathLaw.student_path_limit; actual finite-df bulk score and constraint, escape localization, argmax open |
| st | all free | ht [atlas limit 2] | open | Finite-df ST selection-tail bound and mixed global argmax open; no two-piece transfer |
| st | all free | reflected half-t [atlas limit 3] | open | Finite-df ST selection-tail bound and mixed global argmax open; no two-piece transfer |
| st | all free | hnorm [atlas limit 4] | open | HalfFaceMixed.normal_selection_mixed at normal seam; moving-df selection transfer and global argmax open |
| st | all free | reflected half-normal [atlas limit 5] | open | HalfFaceMixed.normal_selection_mixed at normal seam; moving-df selection transfer and global argmax open |

**Total: 38 open; 0 lean, 0 rate, 0 incompatible, 0 nonexistence.**


## Continuation (TASK-687, 2026-12-06)

The previous eight modules are inherited from master (cbd6544d). This
continuation adds nine modules (4,563 lines); no previous family or
vendored probability file is modified. The principal advance is a
whole-face global MLE limit for **both all-free SNORM half-normal
rows**, and a full-shape global rate in both fully-held SGED rows.
The SGED results do not rely on a localization hypothesis.

### SGED, mean+nu+sd held (atlas 22/23)

Work in the inward orientation, true endpoint zero, surviving GED
width b > 0 and held shape v > 0. The held mean and SD are the
actual half-law moments; parameterize by inward leakage fraction w
in [0,1]. The closed chart contains the opposite half-face as well
as all interior parameters. Its finite coordinates are verified by
`physical_chart_held` and the interior density by
`translatedRatio_interior`. The reported ξ has inward fraction
1/(1+ξ²) on the right and ξ²/(1+ξ²) on the left. Thus the tightness
is on n times that fraction (equivalently the squared reciprocal
skew on the right or squared skew on the left, locally). This is an
upper stochastic rate rather than a claim of a nondegenerate law
for every shape.

**Escape control.** `HalfHeldGlobalConfine.likelihood_consistent`
uses the compact chart, strict root-density-ratio expectation gap
away from truth, and finite envelope covers. It controls the
opposite-face limit at w=1 including the support mismatch. Fixed
mean, shape and SD exclude independent width/shape collapse or
divergence: total width is continuous and strictly positive on the
closed chart. All local surviving-side log likelihood increments
divided by w are bounded above by an integrable envelope of the
form C(1+(x/b)^v+(x/b)^(v−1)), sharpened by
`survivor_upper` to any mean above the true mean derivative.

The actual survivor mean derivative with respect to w is
jPrime * peak − 1, with jPrime = b*slope(v) and
peak = 1/(b Γ(1+1/v)). In the physical vanishing width
coordinate the drift is (jPrime*peak−1)/b. This corrects the
general-shape linear coefficient used in the earlier ideal
held-profile discussion; its v=1 cancellation still holds.
For positive a,d, the normalized crossing loss mean is
peak*d^(v+1)/(a^v*(v+1)); `strict_crossing_margin` proves
the exact strict gap with the survivor derivative at a=b, d=jPrime.
The local uniform lower bound `edge_uniform_lower` uses a
second-moment bound O(w), Chebyshev and fine geometric peeling:
the probability of any deficient crossing loss at B/n ≤ w < δ
is at most C/B. Together with global consistency this gives the
all-shape rate.

Checked theorem (both orientations):
```lean
theorem translated_likelihood_rate (right : Bool) (e : ℝ) {v b : ℝ}
    (hv : 0<v) (hb : 0<b)
    (s : IIDSample P (translatedLaw right e v b)) (m : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬(m.estimate n ω∈Icc (0:ℝ) 1 ∧
      1≤∏ i ∈ Finset.range n, translatedRatio right e v b (s.obs i ω) (m.estimate n ω))}) atTop (𝓝 0)) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*m.estimate n ω)
```

In the strict negative drift stratum, the true face itself wins
with probability tending to one:
```lean
theorem negative_drift_exact {v b : ℝ} (hv : 0<v) (hb : 0<b)
    (hneg : jPrime v b*peak v b<1)
    (s : IIDSample P (halfLaw v b)) (m : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬(m.estimate n ω∈Icc (0:ℝ) 1 ∧
      1≤∏ i ∈ Finset.range n, ratio v b (s.obs i ω) (m.estimate n ω))}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | m.estimate n ω≠0}) atTop (𝓝 0)
```

In the standardized Laplace stratum the limiting first-order
criterion is flat until the first contact. The new finite-sample
`contact_argmax` proves that the uncrossed contrast increases
strictly, while the crossed loss wins against the survivor gain
whenever n times the squared trial width is sufficiently small.
The global rate gives precisely that event; the sample mean bound
holds by the LLN. The estimator is then exactly the first-contact
width, and the exponential sample-minimum limit gives:
```lean
theorem laplace_mle_limit (s : IIDSample P (halfLaw 1 1)) (m : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬closedFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
    TendstoInDistribution (fun (n:ℕ) ω ↦ (n:ℝ)*m.estimate n ω) atTop id (fun _ ↦ P) (expMeasure 1)
```

**Remaining single-row obstruction:** the general nonnegative
drift argmax selection, especially zero drift/contact regimes,
has not been proved uniformly across held v. The full-shape rate
is marked rate (not lean); the standardized Laplace law and
strict-negative-drift exact face selection are stratum results,
not evidence for the missing shape-general limit.

For the other six SGED hold masks and all-free SGED, the all-held
compact chart and one-dimensional peeling cannot be substituted:
the free width, shape or join adds nuisance directions that can
offset the survivor variation. The concrete missing lemma is a
joint global confinement bound in the corresponding held chart
(see each ledger entry). No new row-general theorem is claimed
for those masks.

### SNORM, all free (atlas 2/3)

Let d be the inward join displacement, w the inward leakage
fraction, and T the sum of the two physical normal widths.
Truth is (0,0,b/√2) with b the GED2 width. The existing
`UnivariateML.TwoPieceNormal.modeProfile` exactly eliminates
w and T. For a proposed mode d, let L and R be the sums of
positive squared residuals on either side. The globally minimized
criterion is (L^(1/3)+R^(1/3))³, the fitted inward fraction is
the inward-side cube root divided by the sum, and the total width
is the square root of the minimized criterion divided by n.
`translated_profile_graph` proves these identities for the
original data and both reflection/translation choices.

**Escapes and envelopes.** `HalfNormalProfileRate.mode_bound`
bounds every competitive join between zero and twice the sample
mean on a positive half-sample. The exact profiling eliminates
scale collapse/divergence and either width escape as independent
parameters; the boundary width fractions are included. The
population profile is strictly worse away from zero, by the
density root-ratio gap of the surviving half versus the fitted
two-piece model (positive mass on the wrong side). Uniform
integrable bounds for squared residuals on the bounded join
interval give compact exclusion (`profile_excludes`,
`mode_consistent`). Local crossing peeling and a strict
bulk-coefficient gap then give `mode_rate` and
`profiled_joint_rate`: n*d, n*w and
n*(T−sqrt(empirical x²)) are tight. No assumption of a
bounded rescaled join is made.

**Local route.** Write q=b²/2, m=b/√π and
D=2*m/(3*q^(2/3)). On a deterministic inward interval [−R,R],
the limiting criterion to maximize is

    D*t − (Σ_{u∈Π∩(0,R)} (t−u)_+²)^(1/3),

where Π has constant intensity peak=2/(b√π). The finite mark
law is defined as Poisson(peak*R) count and iid uniform marks
on (0,R), with a checked characteristic functional.
`HalfNormalProfileLimit.sample_uniform_error` proves uniform
actual likelihood-profile linearization on the window;
`mark_joint_limit` couples that mark path with the surviving
width-score CLT (variance 2/b²) using the inherited path limit.
Uniqueness is proved for cofinally many deterministic radii
by scaling radius and mark vector simultaneously, countability
of exceptional linear slopes, and Fubini; no uniqueness
hypothesis on the MLE or limiting criterion is introduced.
`HalfWindowPayload.approx_payload_limit` retains the entire
mark path alongside the selected maximizer and independent
Gaussian score; `vector_limit_of_windows` gives the global
law from exact equality with the global estimator on the
in-window event and the rate. These are the vector/payload
versions of the existing approx/window argmax machinery.
`HalfNormalMLE.global_score_limit` identifies the joint law
as the weak limit of explicit cofinal compound-Poisson window
laws. The last coordinate is converted to the actual total
width by the exact score/second-moment identity and the
profile-width rate; no bulk moment convergence hypothesis is
left in the statement.

Checked whole-row theorem:
```lean
theorem translated_global_physical_limit (right : Bool) (e : ℝ) {b : ℝ} (hb : 0<b)
    (s : IIDSample P (translatedLaw right e 2 b)) (est : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬IsMinOn (modeProfile (fun i : Fin n ↦ s.obs i ω)) univ (est.estimate n ω)}) atTop (𝓝 0)) :
    ∃ Q : ProbabilityMeasure V,
      TendstoInDistribution (physicalVector (inwardSample right e b s) (inwardEstimator right e est))
        atTop (scoreToWidth b) (fun _ ↦ P) (Q : Measure V) ∧
      Tendsto (fun A : ℝ ↦ windowLaw b (goodRadius b hb A) (goodRadius_spec hb A).2) atTop (𝓝 Q)
```

Here `physicalVector` is the three-coordinate vector
(n*d,n*w,√n*(T−b/√2)), with d,w expressed inward. Q is
characterized by deterministic cofinal good windows, not an
unspecified subsequential law. On each such window the first
two limiting coordinates are the argmax t and
(Σ(t−u)_+²)^(1/3)/q^(1/3). The third score coordinate is
scaled by b³/(4√q); the resulting width variance is b²/4.
The window mark and Gaussian are independent by construction;
the limiting law is specified by the convergence of these
window laws.

In reported parameters, with orientation sign s=+1 for
right, −1 for left, endpoint e, m0=√(2/π), and σ0=b/√2,
the regular/singular coordinate change is
μ=e+s*(d+m0*T*(1−2w)),
SD=T*sqrt(w³+(1−w)³−m0²*(1−2w)²),
and ξ²=(1−w)/w (right), w/(1−w) (left).
These identities describe the reported-coordinate information:
the n-rate edge appears in the mode and inward skew odds;
the √n fluctuations of μ and SD share the same width Gaussian
with coefficients s*m0 and sqrt(1−m0²). The theorem uses the
natural invertible chart on the extended half-face, not an
unscaled assertion about a diverging ξ. The separate
reported-coordinate delta corollaries are not Lean declarations;
the natural-coordinate result and its original-data profile
graph are checked. No finite-data existence assertion is added:
the limit applies to any measurable global profiled MLE sequence
with probability of global-profile failure tending to zero,
including the closed half-face outcome.

### Remaining families

SSTD (14 rows), SN (2 rows) and ST (4 rows) have not acquired
new estimator-limit declarations in this continuation. Their
prior crossing/selection machinery is retained. The common
specific missing step is global localization for the actual
profile under the indicated holds, in particular against
moving-df/normal escape for Student and jointly moving
location/scale/selection seam for SN/ST. A two-piece-normal
profile identity cannot eliminate those parameters. No result
on those rows is inferred from the SNORM theorem.

### Verification and measurements

The nine new modules were checked individually using the
prescribed single-Lean-process wrapper and LEAN_NUM_THREADS=1.
The recorded individual timings (wall seconds, peak RSS KiB):

| Module | Wall s | peak RSS KiB |
|---|---:|---:|
| HalfHeldGlobalConfine | 4.56 | 1,994,136 |
| HalfHeldCrossingRate | 6.08 | 1,974,512 |
| HalfHeldLaplaceArgmax | 6.08 | 1,978,444 |
| HalfNormalProfileRate | 17.65 | 2,048,280 |
| HalfPoissonFiniteLaw | 4.00 | 2,207,336 |
| HalfNormalPoissonUnique | checked; not timed separately | — |
| HalfWindowPayload | checked; not timed separately | — |
| HalfNormalProfileLimit | checked; not timed separately | — |
| HalfNormalMLE | 4.01 | 2,026,368 |

All main printed axiom audits give only propext,
Classical.choice and Quot.sound. No admitted proofs or
new axioms. Aggregate verification: the final temporary-import `lake build Asymptotics` succeeded (11,800 jobs, exit 0, wall 10.89 s, peak RSS 1,694,084 KiB). Temporary imports were restored; `git diff --exit-code dev/lean/Asymptotics.lean` returned zero. No commits, board or coverage edits.

### Continuation coverage ledger

| Family | Regime | Point | Status | Theorem or remaining obligation |
|---|---|---|---|---|
| sged | all free | right translated half-GED [atlas limit 26] | open | Uniform global confinement against varying-shape/width escapes, unproved |
| sged | all free | left translated half-GED [atlas limit 27] | open | Uniform global confinement against varying-shape/width escapes, unproved |
| sged | mean | right translated half-family [atlas limit 2] | open | Joint global localization in the free shape and width, fixed-mean chart, unproved |
| sged | mean | left translated half-family [atlas limit 3] | open | Joint global localization in the free shape and width, fixed-mean chart, unproved |
| sged | mean+nu | right translated half-family [atlas limit 14] | open | Joint global localization with free width, on the fixed-mean/shape chart, unproved |
| sged | mean+nu | left translated half-family [atlas limit 15] | open | Joint global localization with free width, on the fixed-mean/shape chart, unproved |
| sged | mean+nu+sd | right translated half-family [atlas limit 22] | rate | HalfHeldCrossingRate.translated_likelihood_rate (all positive shapes); HalfHeldLaplaceArgmax.laplace_mle_limit (standardized Laplace); HalfHeldGlobalConfine.negative_drift_exact (strict negative drift); other argmax strata open |
| sged | mean+nu+sd | left translated half-family [atlas limit 23] | rate | HalfHeldCrossingRate.translated_likelihood_rate (all positive shapes); HalfHeldLaplaceArgmax.laplace_mle_limit (standardized Laplace); HalfHeldGlobalConfine.negative_drift_exact (strict negative drift); other argmax strata open |
| sged | mean+sd | right translated half-family [atlas limit 12] | open | Joint global localization with free shape, on the fixed-moment chart, unproved |
| sged | mean+sd | left translated half-family [atlas limit 13] | open | Joint global localization with free shape, on the fixed-moment chart, unproved |
| sged | nu | right translated half-family [atlas limit 7] | open | Joint global localization in free join and width, fixed-shape chart, unproved |
| sged | nu | left translated half-family [atlas limit 8] | open | Joint global localization in free join and width, fixed-shape chart, unproved |
| sged | nu+sd | right translated half-family [atlas limit 19] | open | Joint global localization with free join/mean on the fixed-shape/SD chart, unproved |
| sged | nu+sd | left translated half-family [atlas limit 20] | open | Joint global localization with free join/mean on the fixed-shape/SD chart, unproved |
| sged | sd | right translated half-family [atlas limit 5] | open | Joint global localization in free shape and join, fixed-SD chart, unproved |
| sged | sd | left translated half-family [atlas limit 6] | open | Joint global localization in free shape and join, fixed-SD chart, unproved |
| sn | all free | hnorm [atlas limit 1] | open | Uniform global confinement of the moving selection seam jointly with location and scale, unproved |
| sn | all free | reflected translated half-normal [atlas limit 2] | open | Uniform global confinement of the moving selection seam jointly with location and scale, unproved |
| snorm | all free | hnorm [atlas limit 2] | lean | HalfNormalMLE.translated_global_physical_limit; translated_profile_graph (all positive widths, both orientations) |
| snorm | all free | reflected translated half-normal [atlas limit 3] | lean | HalfNormalMLE.translated_global_physical_limit; translated_profile_graph (all positive widths, both orientations) |
| sstd | all free | hnorm [atlas limit 56] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | all free | reflected translated half-normal [atlas limit 57] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | all free | translated half-t [atlas limit 58] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | all free | reflected translated half-t [atlas limit 59] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | mean | hnorm [atlas limit 1] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | mean | ht [atlas limit 11] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | mean+nu | ht [atlas limit 33] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | mean+nu+sd | ht [atlas limit 46] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | mean+sd | hnorm [atlas limit 5] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | mean+sd | ht [atlas limit 29] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | nu | ht [atlas limit 20] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | nu+sd | ht [atlas limit 39] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | sd | hnorm [atlas limit 3] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | sd | ht [atlas limit 16] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| st | all free | ht [atlas limit 2] | open | Uniform global confinement of moving selection seam with df/location/scale, unproved |
| st | all free | reflected half-t [atlas limit 3] | open | Uniform global confinement of moving selection seam with df/location/scale, unproved |
| st | all free | hnorm [atlas limit 4] | open | Uniform global confinement of moving selection seam with df/location/scale, unproved |
| st | all free | reflected half-normal [atlas limit 5] | open | Uniform global confinement of moving selection seam with df/location/scale, unproved |

**Total: 2 lean, 2 rate, 34 open; 0 incompatible, 0 nonexistence.**


## Continuation 2 (TASK-687)

### SSTD: normal boundary, global two-rate localization

The closed physical chart is (join d, discarded ordinary half-width a,
surviving ordinary half-width r, inverse df t), with a,r ≥ 0,
a+r > 0 and 0 ≤ t ≤ 1/2. The inward truth is (0,0,b,0), where
b is the ordinary Gaussian width, not the GED width sqrt(2)b.
Translation and reflection are exact density identities.
The following is a full global **rate** result, not an asserted
joint limiting distribution.


```lean
theorem likelihood_consistent {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b))
    (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬fit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate (truth b)
```

The compactification preserves the finite-df alternatives, the df-two
endpoint, the ordinary normal seam and both zero-width faces. The
envelope is 2C/(a+r)/(1+((x-d)/(a+r))²/2), where C is a uniform
kernel peak bound. Student nuisance exclusion first confines location
and log total width using the log envelope. The square-root likelihood
gap then excludes every compact alternative outside a neighborhood of
the true corner. At a disappearing side the value at the join is
retained as an upper envelope, rather than assuming pointwise
continuity; this handles candidate joins at observed data. The
identifiability argument compares the right-tail derivatives by a
polynomial identity, which forces t=0, r=b and d=0; normalization
forces a=0. Thus the finite Student and df-two closure escapes are
excluded even when the estimator is not assumed to be locally confined.

The all-free likelihood comparison uses a competitor on the half face
with identical surviving width and inverse df. The finite-Student loss
bounds, a uniform marked-crossing lower estimate, and five ratio bins
give n-tight edge coordinates. The bulk uses u=b²/r²−1 and the actual
kernel, with a uniform polynomial remainder bounded by
ε(u²+t²)(1+y⁴+3y⁶+8y⁸) at y=x/b. The normal half-law moments
E[y²], E[y⁴], E[y⁶], E[y⁸] are 1,3,15,105. The score pair
((1−y²)/2,(y⁴−2y²−1)/4) has covariance matrix
[[1/2,−1],[−1,7/2]], in (u,t) coordinates. The quadratic is
−u²/4+ut−7t²/4. Coercivity and score tightness yield the bulk rates.

```lean
theorem translated_joint_rate (right : Bool) (e : ℝ) {b : ℝ} (hb : 0<b)
    (s : IIDSample P (translatedLaw right e 2 (sqrt 2*b))) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬translatedFit right e s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    BoundedInProbability P (fun (n:ℕ) ω ↦
      let q := inwardParam right e (m.estimate n ω)
      (((n:ℝ)*q 0,(n:ℝ)*q 1),(sqrt n*uCoord b q,sqrt n*q 3)))
```

For held masks, a same-bulk competitor is generally not feasible.
The stronger theorem below uses only competition with the truth and
a signed edge upper bound, including an outward band lower bound and
the inward negative margin outside the peeling threshold. It applies
to the held-mean, held-SD and both-held normal truths without a
localization or same-bulk-competitor assumption.

```lean
theorem translated_competitive_joint_rate (right : Bool) (e : ℝ) {b : ℝ} (hb : 0<b)
    (s : IIDSample P (translatedLaw right e 2 (sqrt 2*b))) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬translatedCompetition right e s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    BoundedInProbability P (fun (n:ℕ) ω ↦
      let q := inwardParam right e (m.estimate n ω)
      (((n:ℝ)*q 0,(n:ℝ)*q 1),(sqrt n*uCoord b q,sqrt n*q 3)))
```

The rate is n for the inward join and discarded width and √n for the
surviving width and inverse df. In reported coordinates the width
chart has derivative du/dr=−2/b; the small width fraction is a/(a+r).
The reported mean continues as d+h(t)(r−a), with h(0)=sqrt(2/π)
and h'(0)=3h(0)/4. The variance continues as
(r²−ar+a²)/(1−2t)−h(t)²(r−a)². These formulas describe the
constraint geometry; the theorem itself does not identify the
constraint-specific tangent-cone limits, nor claim √n sharpness in
both-held coordinates (the moment constraints can force faster rates).

The actual finite-Student edge contrast has a checked deterministic
error inequality relative to the normal edge criterion; this controls
the moving join, width normalizer, and actual crossing ratios, rather
than replacing the Student crossing penalty by a normal one without
a bound. Bounded crossing loss forces bounded sums of squared and
fourth-power crossing ratios.

```lean
theorem edge_error {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω)
    {q : V} (hq : q∈D) (hd : 0≤q 0) (hr : 0<q 2)
    (hx : ∀ i,0≤s.obs i ω) :
    |edgeContrast s n ω q -
      (-(n:ℝ)*(q 1/q 2)+q 0/(q 2)^2*(∑ i∈Finset.range n,s.obs i ω)
        -crossSquare s n ω q/2)| ≤
      (n:ℝ)*((q 1/q 2)^2+(q 0)^2/(2*(q 2)^2))+
      q 3*q 0*(∑ i∈Finset.range n,(s.obs i ω/(q 2)^2+(s.obs i ω)^3/(q 2)^4))+
      q 3*(crossSquare s n ω q+crossFourth s n ω q)/2
```

```lean
theorem cone_argmax (X Y U T : ℝ) (hT : 0≤T) :
    let T₀ := (2/3)*max 0 (Y+2*X)
    let U₀ := 2*(X+T₀)
    (U₀*X+T₀*Y-U₀^2/4+U₀*T₀-7*T₀^2/4) -
      (U*X+T*Y-U^2/4+U*T-7*T^2/4) ≥
        ((U-U₀)^2+(T-T₀)^2)/16
```

```lean
theorem profile_width_gap {b A A₀ S : ℝ} (hb : 0<b) (hA : 0<A)
    (hA₀ : 0≤A₀) (hS : A₀^3=b*S) :
    A/b+S/(2*A^2)-3*A₀/(2*b) ≥ (A-A₀)^2/(b*A)
```

For the all-free limiting bulk criterion with scores X,Y the optimizer
is T₀=(2/3) max(0,Y+2X), U₀=2(X+T₀). For a fixed inward mode
D with mark S=Σ(D−point)₊² the profile-width optimizer is
A₀=(bS)^(1/3). The deterministic gap lemmas establish quantitative
separation, but are not an estimator limit. The remaining precise
obligation is the stochastic same-sample argmax comparison with these
trial coordinates, uniformly on localized windows including A=0,
and joint path/vector-score convergence and window removal to obtain
the estimator law. Held masks further require identification of the
feasible local cone (and the sharper both-held rate). The five normal
rows are recorded as rate, not lean. The finite half-t truths are
not covered: this continuation proves exclusion of those alternatives
under the normal truth, not global localization when a finite half-t
is itself the truth.

### SN and ST: normal selection experiment

SN uses a closed slant coordinate s∈[-1,1], with
α=s/(1−|s|) on the interior and hard half faces at the endpoints.
The density envelope is the normal-kernel instance of the common
Student tail envelope. The same nuisance/root-gap method proves
global consistency for the inward half-normal. The upper value at
the join is reached by an inward approach of the slant endpoint;
the proof does not assume ordinary continuity there.

```lean
theorem likelihood_consistent {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b))
    (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬fit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate (truth b)
```

The actual SN scale score and the ST normal-seam inverse-df score
have checked mixed transforms with the selection factors. Every real
linear projection αU+βT is centered with variance α²/2−2αβ+7β²/2.
β=0 gives the normal scale projection; β free includes the Student
shape projection at t=0.

```lean
theorem selection_score_mixed {b a : ℝ} (hb : 0<b) (ha : 0<a) (d α β : ℝ)
    (s : IIDSample P (halfStudentLaw 0 b)) :
    Tendsto (fun n : ℕ ↦ ∫ w,
        (↑(∏ i : Fin n, Φ (((n:ℝ)*s.obs i w-d)/a)):ℂ) *
        Complex.exp ((↑(normalizedScore s (scoreProjection b α β) n w):ℂ)*Complex.I) ∂P)
      atTop (𝓝 ((↑(exp (-(halfStudentDensity 0 b 0*(∫ x in Ioi (0:ℝ),1-Φ ((x-d)/a))))):ℂ)*
        charFun (gaussianReal 0 (variance α β).toNNReal) 1))
```

This is only the selection-kernel finite-grid/score coupling at the
normal seam, not the moving-df ST path convergence or an argmax
theorem. For SN the missing step is a globally coercive signed
location/selection-width likelihood estimate at n scale, followed
by the joint local argmax (including the zero-width endpoint).
For ST the varying-df selection escape and joint localization are
also unproved. No half-t estimator law was proved. No new SGED
general-shape estimator law was proved; the earlier rate,
negative-drift and Laplace results remain unchanged.

### Verification

Eight new Lean modules were checked independently in the requested
single-thread wrapper. Recorded individual timings (wall seconds,
peak RSS KiB; where separately timed):

| Module | Wall s | Peak RSS KiB |
|---|---:|---:|
| HalfStudentNormalConfine | 7.10 | 2,107,488 |
| HalfStudentNormalRate | checked; not timed separately | — |
| HalfStudentNormalBulk | 9.96 | 2,159,740 |
| HalfStudentNormalReported | 10.02 | 1,983,460 |
| HalfStudentNormalHeldRate | 20.30 | 2,147,980 |
| HalfNormalSelectionCoupling | checked; not timed separately | — |
| HalfNormalSelectionConfine | 7.77 | 2,060,596 |
| HalfStudentNormalEdgeExpansion | checked; not timed separately | — |

The printed axiom audits contain only propext, Classical.choice and
Quot.sound. No admitted proofs or new axioms. The final temporary-import `lake build Asymptotics` succeeded (11,934 jobs, exit 0, wall 21.03 s, peak RSS 1,735,424 KiB). Temporary imports were restored and `git diff --exit-code dev/lean/Asymptotics.lean` returned zero. No commits, board edits or coverage edits.

### Continuation 2 coverage ledger

| Family | Regime | Point | Status | Theorem or remaining obligation |
|---|---|---|---|---|
| sged | all free | right translated half-GED [atlas limit 26] | open | Uniform global confinement against varying-shape/width escapes, unproved |
| sged | all free | left translated half-GED [atlas limit 27] | open | Uniform global confinement against varying-shape/width escapes, unproved |
| sged | mean | right translated half-family [atlas limit 2] | open | Joint global localization in the free shape and width, fixed-mean chart, unproved |
| sged | mean | left translated half-family [atlas limit 3] | open | Joint global localization in the free shape and width, fixed-mean chart, unproved |
| sged | mean+nu | right translated half-family [atlas limit 14] | open | Joint global localization with free width, on the fixed-mean/shape chart, unproved |
| sged | mean+nu | left translated half-family [atlas limit 15] | open | Joint global localization with free width, on the fixed-mean/shape chart, unproved |
| sged | mean+nu+sd | right translated half-family [atlas limit 22] | rate | HalfHeldCrossingRate.translated_likelihood_rate (all positive shapes); HalfHeldLaplaceArgmax.laplace_mle_limit (standardized Laplace); HalfHeldGlobalConfine.negative_drift_exact (strict negative drift); other argmax strata open |
| sged | mean+nu+sd | left translated half-family [atlas limit 23] | rate | HalfHeldCrossingRate.translated_likelihood_rate (all positive shapes); HalfHeldLaplaceArgmax.laplace_mle_limit (standardized Laplace); HalfHeldGlobalConfine.negative_drift_exact (strict negative drift); other argmax strata open |
| sged | mean+sd | right translated half-family [atlas limit 12] | open | Joint global localization with free shape, on the fixed-moment chart, unproved |
| sged | mean+sd | left translated half-family [atlas limit 13] | open | Joint global localization with free shape, on the fixed-moment chart, unproved |
| sged | nu | right translated half-family [atlas limit 7] | open | Joint global localization in free join and width, fixed-shape chart, unproved |
| sged | nu | left translated half-family [atlas limit 8] | open | Joint global localization in free join and width, fixed-shape chart, unproved |
| sged | nu+sd | right translated half-family [atlas limit 19] | open | Joint global localization with free join/mean on the fixed-shape/SD chart, unproved |
| sged | nu+sd | left translated half-family [atlas limit 20] | open | Joint global localization with free join/mean on the fixed-shape/SD chart, unproved |
| sged | sd | right translated half-family [atlas limit 5] | open | Joint global localization in free shape and join, fixed-SD chart, unproved |
| sged | sd | left translated half-family [atlas limit 6] | open | Joint global localization in free shape and join, fixed-SD chart, unproved |
| sn | all free | hnorm [atlas limit 1] | open | HalfNormalSelectionConfine.likelihood_consistent (inward); HalfNormalSelectionCoupling.selection_score_mixed; n-scale selection localization and argmax open |
| sn | all free | reflected translated half-normal [atlas limit 2] | open | HalfNormalSelectionConfine.likelihood_consistent (inward); HalfNormalSelectionCoupling.selection_score_mixed; n-scale selection localization and argmax open |
| snorm | all free | hnorm [atlas limit 2] | lean | HalfNormalMLE.translated_global_physical_limit; translated_profile_graph (all positive widths, both orientations) |
| snorm | all free | reflected translated half-normal [atlas limit 3] | lean | HalfNormalMLE.translated_global_physical_limit; translated_profile_graph (all positive widths, both orientations) |
| sstd | all free | hnorm [atlas limit 56] | rate | HalfStudentNormalReported.translated_joint_rate; joint edge/bulk argmax law open |
| sstd | all free | reflected translated half-normal [atlas limit 57] | rate | HalfStudentNormalReported.translated_joint_rate; joint edge/bulk argmax law open |
| sstd | all free | translated half-t [atlas limit 58] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | all free | reflected translated half-t [atlas limit 59] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | mean | hnorm [atlas limit 1] | rate | HalfStudentNormalHeldRate.translated_competitive_joint_rate; joint constrained argmax law open |
| sstd | mean | ht [atlas limit 11] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | mean+nu | ht [atlas limit 33] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | mean+nu+sd | ht [atlas limit 46] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | mean+sd | hnorm [atlas limit 5] | rate | HalfStudentNormalHeldRate.translated_competitive_joint_rate; joint constrained argmax law open |
| sstd | mean+sd | ht [atlas limit 29] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | nu | ht [atlas limit 20] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | nu+sd | ht [atlas limit 39] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | sd | hnorm [atlas limit 3] | rate | HalfStudentNormalHeldRate.translated_competitive_joint_rate; joint constrained argmax law open |
| sstd | sd | ht [atlas limit 16] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| st | all free | ht [atlas limit 2] | open | Uniform global confinement of moving selection seam with df/location/scale, unproved |
| st | all free | reflected half-t [atlas limit 3] | open | Uniform global confinement of moving selection seam with df/location/scale, unproved |
| st | all free | hnorm [atlas limit 4] | open | HalfNormalSelectionCoupling.selection_score_mixed (normal seam); joint moving-df global localization and argmax open |
| st | all free | reflected half-normal [atlas limit 5] | open | HalfNormalSelectionCoupling.selection_score_mixed (normal seam); joint moving-df global localization and argmax open |

**Total: 2 lean, 7 rate, 29 open; 0 incompatible, 0 nonexistence.**


## Continuation 3

This pass starts from eed2a0f1. Four additional whole rows have estimator
limits: SSTD all-free half-normal (both orientations), and SGED
mean+nu+sd held (both orientations, every positive shape and width).
SN obtains global joint rates and an actual Gaussian scale marginal, but
not the joint edge argmax law. No coverage or existing library files
are changed.

### SSTD: all-free normal corner

The actual likelihood is compared on the closed physical chart, with
finite Student shapes and the df-two closure excluded by the preceding
global consistency/rate results. The normal truth has ordinary surviving
width b>0. Write d for inward join, a for disappearing width, r for
surviving width and t for inverse df. The reported local vector is
((nd,na),(sqrt(n)(b²/r²−1),sqrt(n)t)); reflection acts by changing the
sign in the inward join coordinate. The ordinary width coordinate follows
by the derivative −b/2 in the inverse-square width chart.

The bulk scores have covariance/information matrix
[[1/2,−1],[−1,7/2]]. For Gaussian scores (X,Y) with this matrix, the
constrained quadratic optimizer has T=(2/3)max(0,Y+2X),
U=2(X+T). The edge uses independent Poisson square marks
S(D)=sum (D−point)_+² with intensity equal to the half-normal peak;
profile the edge over A≥0 by A=(b S(D))^(1/3). This gives the
criterion peak·D−3 A/(2b). Its compact-window optimizer is a.s. unique
at the selected cofinal radii; both the bulk law and edge are combined
before argmax. The proof uses the actual uniform bulk LAN and edge error,
including the zero-width boundary, and an actual feasible trial for the
joint regret. No rate, consistency, or local argmax premise is added to
the global fit hypothesis. The deterministic cofinal window laws converge
to the joint limit.

New modules: HalfVectorFunctional, HalfVectorCoupling,
HalfStudentNormalVector, HalfStudentNormalApprox,
HalfStudentNormalComparison, HalfStudentNormalEdgeWindow,
HalfStudentNormalMLE. The escape control is inherited from
HalfStudentNormalReported and the previous normal-corner global
confinement, not re-assumed as a hypothesis. The crossing error is
controlled by the bounded crossing ratios on good windows and the
survivor remainder by integrable Taylor envelopes.

Actual theorem (both orientations):
```lean
theorem translated_global_physical_limit (right : Bool) (e : ℝ) {b : ℝ} (hb : 0<b)
    (s : IIDSample P (HalfHeldCrossingRate.translatedLaw right e 2 (sqrt 2*b)))
    (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬HalfStudentNormalReported.translatedFit right e s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    let hB : 0<sqrt 2*b := by positivity
    ∃ L : ProbabilityMeasure W,
      TendstoInDistribution (fitVector b (HalfStudentNormalReported.inwardEstimator right e m))
        atTop id (fun _ ↦ P) (L : Measure W) ∧
      Tendsto (fun A : ℝ ↦ windowLaw b (goodRadius (sqrt 2*b) hB A)
        (goodRadius_spec hB A).2) atTop (𝓝 L)
```

### SSTD: held moments

HalfStudentNormalHeldGeometry proves exact positive width solutions on
the mean-held and variance-held charts. In inverse-square width
coordinates their normal-axis slopes are 3/2 and
(2−(3/2)H²)/(1−H²), where H is the half-normal standardized mean.
Both moments held implies an exact identity whose derivative in inverse
df is −b²/2. In particular inverse df is O_P(1/n), not merely
O_P(1/sqrt(n)), with both moments held. This result needs only
truth-competitive fitting.
```lean
theorem bothHeld_shape_rate {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬bothHeldFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*(m.estimate n ω) 3)
```

The mean-only and SD-only rows remain rate: the missing step is the
signed edge regret comparison with feasible trials on the respective
exact held chart (the all-free width variation is not permissible).
The both-held row remains rate: the n-scale constrained edge argmax,
with its additional inverse-df feasibility constraint, has not been
identified. The finite-half-t rows still lack their global localization
against the normal and other Student escapes.

### SN and ST normal selection

HalfNormalSelectionMargin gives an explicit bounded lower log-loss mark
(1−Phi)+(1−Phi)^2/4 and a uniform compact population margin with
strictly positive linear excess. HalfEdgeCountLower gives the
uniform cumulative count allowance (tail O(1/B)); HalfSelectionLayer
integrates that bound against the decreasing mark.
HalfNormalSelectionRate turns the previous actual SN global consistency
into global n-tight join and transition width, using the same-width hard
half comparison rather than a local argmax assumption.
HalfNormalSelectionWidth profiles the width exactly at a fixed physical
transition, r² = empirical squared residual, and proves its n-scale
correction from the empirical second moment is tight. Thus the ordinary
square-width marginal has asymptotic variance 2b⁴.
HalfNormalSelectionReported transfers the joint rates to both orientations.

```lean
theorem translated_joint_rate (right : Bool) (e : ℝ) {b : ℝ} (hb : 0<b)
    (s : IIDSample P (translatedLaw right e 2 (sqrt 2*b))) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬translatedFit right e s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    BoundedInProbability P (fun (n:ℕ) ω ↦
      let q := inwardParam right e (m.estimate n ω)
      (((n:ℝ)*q 0,(n:ℝ)*transition q),sqrt n*((q 1)^2-b^2)))
```

```lean
theorem squared_width_limit {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    TendstoInDistribution (fun (n:ℕ) ω ↦ sqrt n*((m.estimate n ω 1)^2-b^2)) atTop
      (fun z : ℝ ↦ (sqrt 2*b)^3/2*z) (fun _ ↦ P)
      (gaussianReal 0 (2/(sqrt 2*b)^2).toNNReal)
```

The remaining SN obstruction is the hard endpoint a=0: moving contacts
with observed points make the selection criterion discontinuous in the
uniform path topology, and the hard endpoint may be optimal with
positive probability. The continuous-path argmax machinery cannot be
applied without a graph/hypograph convergence argument. Hence neither SN
row is called lean. ST normal selection still lacks varying-df global
localization (the previous selection-score transform is at the normal
seam only); finite Student selection escapes cannot be excluded by the
SN width profile.

### SGED: mean+nu+sd held, all shapes

The physical chart has one free leakage fraction w in [0,1]. The
previous global confinement and n-rate apply to the actual global closed
likelihood, including the opposite face w=1. HalfHeldSurvivorUniform
proves the two-sided uniform survivor drift via integrable envelopes;
HalfHeldPositiveApprox proves the actual compact log-criterion uniform
error, including crossing losses. Let j=jPrime(v,b), p=peak(v,b) and
c=jp−1. The Poisson experiment of intensity p has criterion at z≥0
c z minus the sum of clipped crossing losses
((j z−x)_+/(b z))^v over points x>0 (zero at z=0).
On finite windows the loss is regularized near zero without changing it
for positive points. HalfHeldPositiveUnique proves almost-every-radius
uniqueness via dilation of the marks, countability of exceptional
linear tilts, and Fubini. HalfCompoundLimit and HalfHeldPositivePath
establish the actual compound-Poisson functional convergence.
HalfHeldPositiveMLE assembles the global compact-window argmax via
actual regret and global rate.

Crucially HalfHeldDriftSign resolves *every* noncritical shape:
c>0 for 0<v<1 and c<0 for v>1. The proof rewrites the sign in terms of
1/(2 alpha)+Beta(2 alpha,alpha)−Beta(alpha,alpha), with alpha=1/v,
and compares the beta-integral weight (1−x)^(alpha−1) against 1.
Thus there is no unknown zero-drift stratum. At v>1 the actual estimator
selects exactly w=0 with probability tending to one. At v=1 the
previous standardized exponential argmax law is transferred to every
b>0 by the exact ratio identity and scaled half-law. HalfHeldScaleTransfer
also transfers the full estimator results to both physical orientations.
The moment-fixed physical chart determines all remaining coordinates
from w; the local join derivative is jPrime, with the widths given by
the chart. There is no free bulk score in this held mask.

```lean
theorem drift_sign {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    (v<1→0<drift v b) ∧ (1<v→drift v b<0)
```

```lean
theorem translated_subunit_limit (right : Bool) (e : ℝ) {v b : ℝ}
    (hv : 0<v) (hb : 0<b) (hv1 : v<1)
    (s : IIDSample P (translatedLaw right e v b)) (m : EstimatorSequence Ω ℝ)
    (hf : Tendsto (fun n ↦ P {ω | ¬translatedFit right e s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    ∃ L : ProbabilityMeasure ℝ,
      TendstoInDistribution (fun (n:ℕ) ω ↦ (n:ℝ)*m.estimate n ω) atTop id (fun _ ↦ P) (L : Measure ℝ) ∧
      Tendsto (fun A : ℝ ↦ HalfHeldPositiveMLE.windowLaw hv hb
        (HalfHeldPositiveMLE.goodRadius_spec hv hb ((HalfHeldDriftSign.drift_sign hv hb).1 hv1) A).2)
        atTop (𝓝 L)
```

```lean
theorem translated_laplace_limit (right : Bool) (e : ℝ) {b : ℝ}
    (hb : 0<b) (s : IIDSample P (translatedLaw right e 1 b)) (m : EstimatorSequence Ω ℝ)
    (hf : Tendsto (fun n ↦ P {ω | ¬translatedFit right e s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
    TendstoInDistribution (fun (n:ℕ) ω ↦ (n:ℝ)*m.estimate n ω) atTop id (fun _ ↦ P) (expMeasure 1)
```

```lean
theorem translated_superunit_exact (right : Bool) (e : ℝ) {v b : ℝ}
    (hv : 0<v) (hb : 0<b) (hv1 : 1<v)
    (s : IIDSample P (translatedLaw right e v b)) (m : EstimatorSequence Ω ℝ)
    (hf : Tendsto (fun n ↦ P {ω | ¬translatedFit right e s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | m.estimate n ω≠0}) atTop (𝓝 0)
```

Other SGED masks remain open: the preceding one-dimensional chart
argument is not a global localization theorem when the shape, width,
or mean becomes free. The specific missing localization for each mask
is retained in the ledger below.

### Checks

All 22 new modules were individually elaborated with one Lean thread.
The SSTD MLE module final individual check took 17.06 s and peak RSS
2,142,556 KiB; the other modules were not separately timed.
Printed theorem axiom audits have only propext, Classical.choice and
Quot.sound. No admitted declarations or new axioms.

The final temporary-import `lake build Asymptotics` succeeded (exit 0):
Build completed successfully (12038 jobs).. Wall time 1:40.65, peak RSS 1,774,268 KiB. The temporary
aggregate imports were restored and `git diff --exit-code dev/lean/Asymptotics.lean`
returned zero. No commits, board edits or coverage edits.

### Continuation 3 coverage ledger

| Family | Regime | Point | Status | Theorem or remaining obligation |
|---|---|---|---|---|
| sged | all free | right translated half-GED [atlas limit 26] | open | Uniform global confinement against varying-shape/width escapes, unproved |
| sged | all free | left translated half-GED [atlas limit 27] | open | Uniform global confinement against varying-shape/width escapes, unproved |
| sged | mean | right translated half-family [atlas limit 2] | open | Joint global localization in the free shape and width, fixed-mean chart, unproved |
| sged | mean | left translated half-family [atlas limit 3] | open | Joint global localization in the free shape and width, fixed-mean chart, unproved |
| sged | mean+nu | right translated half-family [atlas limit 14] | open | Joint global localization with free width, on the fixed-mean/shape chart, unproved |
| sged | mean+nu | left translated half-family [atlas limit 15] | open | Joint global localization with free width, on the fixed-mean/shape chart, unproved |
| sged | mean+nu+sd | right translated half-family [atlas limit 22] | lean | HalfHeldScaleTransfer.translated_subunit_limit / translated_laplace_limit / translated_superunit_exact (all shapes and widths) |
| sged | mean+nu+sd | left translated half-family [atlas limit 23] | lean | HalfHeldScaleTransfer.translated_subunit_limit / translated_laplace_limit / translated_superunit_exact (all shapes and widths) |
| sged | mean+sd | right translated half-family [atlas limit 12] | open | Joint global localization with free shape, on the fixed-moment chart, unproved |
| sged | mean+sd | left translated half-family [atlas limit 13] | open | Joint global localization with free shape, on the fixed-moment chart, unproved |
| sged | nu | right translated half-family [atlas limit 7] | open | Joint global localization in free join and width, fixed-shape chart, unproved |
| sged | nu | left translated half-family [atlas limit 8] | open | Joint global localization in free join and width, fixed-shape chart, unproved |
| sged | nu+sd | right translated half-family [atlas limit 19] | open | Joint global localization with free join/mean on the fixed-shape/SD chart, unproved |
| sged | nu+sd | left translated half-family [atlas limit 20] | open | Joint global localization with free join/mean on the fixed-shape/SD chart, unproved |
| sged | sd | right translated half-family [atlas limit 5] | open | Joint global localization in free shape and join, fixed-SD chart, unproved |
| sged | sd | left translated half-family [atlas limit 6] | open | Joint global localization in free shape and join, fixed-SD chart, unproved |
| sn | all free | hnorm [atlas limit 1] | rate | HalfNormalSelectionReported.translated_joint_rate; HalfNormalSelectionWidth.squared_width_limit; hard endpoint graph argmax open |
| sn | all free | reflected translated half-normal [atlas limit 2] | rate | HalfNormalSelectionReported.translated_joint_rate; HalfNormalSelectionWidth.squared_width_limit; hard endpoint graph argmax open |
| snorm | all free | hnorm [atlas limit 2] | lean | HalfNormalMLE.translated_global_physical_limit; translated_profile_graph (all positive widths, both orientations) |
| snorm | all free | reflected translated half-normal [atlas limit 3] | lean | HalfNormalMLE.translated_global_physical_limit; translated_profile_graph (all positive widths, both orientations) |
| sstd | all free | hnorm [atlas limit 56] | lean | HalfStudentNormalMLE.translated_global_physical_limit |
| sstd | all free | reflected translated half-normal [atlas limit 57] | lean | HalfStudentNormalMLE.translated_global_physical_limit |
| sstd | all free | translated half-t [atlas limit 58] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | all free | reflected translated half-t [atlas limit 59] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | mean | hnorm [atlas limit 1] | rate | HalfStudentNormalHeldRate.translated_competitive_joint_rate; HalfStudentNormalHeldGeometry exact held chart; feasible signed edge regret comparison open |
| sstd | mean | ht [atlas limit 11] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | mean+nu | ht [atlas limit 33] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | mean+nu+sd | ht [atlas limit 46] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | mean+sd | hnorm [atlas limit 5] | rate | HalfStudentNormalHeldRate.translated_competitive_joint_rate; HalfStudentNormalHeldGeometry.bothHeld_shape_rate (n inverse df); constrained edge argmax open |
| sstd | mean+sd | ht [atlas limit 29] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | nu | ht [atlas limit 20] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | nu+sd | ht [atlas limit 39] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | sd | hnorm [atlas limit 3] | rate | HalfStudentNormalHeldRate.translated_competitive_joint_rate; HalfStudentNormalHeldGeometry exact held chart; feasible signed edge regret comparison open |
| sstd | sd | ht [atlas limit 16] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| st | all free | ht [atlas limit 2] | open | Uniform global confinement of moving selection seam with df/location/scale, unproved |
| st | all free | reflected half-t [atlas limit 3] | open | Uniform global confinement of moving selection seam with df/location/scale, unproved |
| st | all free | hnorm [atlas limit 4] | open | HalfNormalSelectionCoupling.selection_score_mixed (normal seam); joint moving-df global localization and argmax open |
| st | all free | reflected half-normal [atlas limit 5] | open | HalfNormalSelectionCoupling.selection_score_mixed (normal seam); joint moving-df global localization and argmax open |

**Total: 6 lean, 5 rate, 27 open; 0 incompatible, 0 nonexistence.**


## Continuation 4

Three complete SSTD half-normal rows are closed in this continuation: the
mean, SD, and simultaneous mean+SD holds. The results are for actual global
maximizers (on the closed feasible domain), not for a postulated locally
competitive sequence. The only estimator assumption is that failure of
global maximization has probability tending to zero. All results allow
arbitrary positive surviving scale and arbitrary endpoint, in either
orientation.

### SSTD — held normal corners

The global confinement and competitive joint rates of
`HalfStudentNormalConfine`, `HalfStudentNormalHeldRate`, and
`HalfStudentNormalHeldGeometry` are reused, including exclusion of the
finite-df and df-two closure escapes. In inward coordinates write
`q=(d,a,r,t)`, where d is displacement of the join, a is the vanishing
half width, r is the surviving width and t is inverse df. Write
u=b²/r²−1, H₀=√(2/π), C₀=1−H₀². The truth has d=a=t=0, r=b.

The signed edge expansion is now established uniformly on bounded
n-windows: `HalfStudentSignedEdge.signed_edge_error` controls both outward
and inward displacements, including crossing terms, and
`HalfStudentSignedWindow.edge_window` transfers it to the actual sample
criterion. The cubic remainder and crossing square/fourth-power bounds
give the required uniformly vanishing error. The bulk LAN experiment
has score covariance (information) [[1/2,−1],[−1,7/2]] in the
(u,t) coordinates.

For a single held moment, `HalfStudentOneHeldChart.trial_feasible`
constructs actual feasible competitors, and `tangent_window` shows
U=κT+o_P(1), where (U,T)=(√n u,√n t), κ=3/2 for held mean and
κ=(2−(3/2)H₀²)/C₀ for held SD. For Gaussian score (X,Y), the
unique constrained optimizer is T*=max(0,κX+Y)/(2k), U*=κT*,
k=κ²/4−κ+7/4≥3/4. This bulk optimizer is independent of the
Poisson edge. The edge profile is A=(b Σ(D−p_i)_+²)^(1/3)
and D maximizes peak·D−3A/(2b), with p_i the Poisson arrival marks.
The actual signed edge/bulk regret comparison
(`HalfStudentOneHeldRegret.joint_regret` and
`HalfStudentOneHeldWindow.good_regret`) transfers through approximate
argmax on finite windows and the cofinal window limit. The result
reports ((nd,na),(√n u,√n t)). Here is the theorem (h=true is mean,
h=false is SD):


```lean
theorem translated_global_physical_limit (h right : Bool) (e : ℝ) {b : ℝ} (hb : 0<b)
    (s : IIDSample P (translatedLaw right e 2 (sqrt 2*b))) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬translatedFit h right e s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    let hB : 0<sqrt 2*b := by positivity
    ∃ L : ProbabilityMeasure W,
      TendstoInDistribution (fitVector b (inwardEstimator right e m)) atTop id (fun _ ↦ P) (L : Measure W) ∧
      Tendsto (fun A : ℝ ↦ windowLaw h b (goodRadius (sqrt 2*b) hB A)
        (goodRadius_spec hB A).2) atTop (𝓝 L)
```


For both moments held, the root-n bulk term vanishes uniformly on
bounded n-windows (`HalfStudentHeldBulkSmall.bulk_vanish_window`).
The exact nonlinear two-moment chart is not replaced by just a
tangent cone: `HalfStudentHeldFeasible.exact_pair_trial` constructs
feasible pairs (d,a) with 0≤a≤H₀d, by the intermediate value theorem.
The positive unconstrained edge maximizer is strictly inside this
cap (`HalfStudentHeldTrials.positive_profile_inside_cap`); thus no
extra constrained edge uniqueness assumption is required. The
positive profile competitor and actual held regret
(`HalfStudentBothHeldRegret.held_regret`), together with local rate
events (`HalfStudentBothHeldWindow`), give
`HalfStudentBothHeldMLE.global_edge_limit` via the approximate
argmax and cofinal-window transfer. Both bulk coordinates are now
n-rate and determined by the edge: T=4C₀D/(bH₀)−2A/b,
U=2D/(bH₀)−2A/b+(3/2)T. The result is the continuous image of
the Poisson edge law, with no additional independent Gaussian
coordinate. The reported vector is ((nd,na),(nu,nt)).


```lean
theorem translated_global_physical_limit (right : Bool) (e : ℝ) {b : ℝ} (hb : 0<b)
    (s : IIDSample P (translatedLaw right e 2 (sqrt 2*b))) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬translatedFit right e s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    ∃ L : ProbabilityMeasure (ℝ×ℝ),
      TendstoInDistribution (fitVector b (inwardEstimator right e m)) atTop (reportMap b) (fun _ ↦ P) (L : Measure (ℝ×ℝ)) ∧
      let hB : 0<sqrt 2*b := by positivity
      Tendsto (fun A : ℝ ↦ HalfStudentBothHeldMLE.windowLaw b (HalfNormalProfileLimit.goodRadius (sqrt 2*b) hB A)
        (HalfNormalProfileLimit.goodRadius_spec hB A).2) atTop (𝓝 L)
```


### SN — half-normal selection

The previous global joint rates and bulk/selection coupling still apply.
The deterministic hard endpoint discontinuity is now addressed:
`HalfSelectionGraph.graph_upper`, `graph_recovery` and `graph_argmax`
treat the actual multiplicative selection likelihood, not its log
at a zero factor. The hard width-zero graph uses inclusive support;
recovery moves the join inward arbitrarily slightly. This is a genuine
finite-mark graph argmax theorem. `HalfSelectionTail.truncate_error`
and `tail_expectation` bound the omitted factor defect uniformly by
the sum of normal survival envelopes, with expectation at most peak
times an integrable tail. `HalfSelectionFarMark.ae_envelope_score`
proves a.e. equality of the active optimizer derivatives when varying a
far mark; `score_identifies` identifies the positive-width pair from
equal scores along unbounded marks (and separates it from the hard
width). The outstanding obstruction is the infinite marked graph
argmax transfer: a measurable full Poisson configuration with joint
bulk convergence, conditional almost-everywhere envelope derivative
argument on that configuration, and resulting unique maximizer/gap
control. Finite-window graph convergence and uniform tail error alone
do not imply the needed unique infinite-window optimizer. Both rows
remain rate, rather than treating finite-window uniqueness as closure.

### SGED — additional holds

`HalfSgedAffine.scaled_fit` and `inward_fit` give exact affine and
reflection transfer for all eight masks, including zero-width support.
For all fixed positive shapes, `HalfSgedFixedExtent.total_loss_bound`
bounds the log likelihood in terms of total width and join; the
two positive-side sample bands give `finite_extent`, excluding
width zero/infinity and unbounded join. The actual global
competitive sample result is:

```lean
theorem competitive_confines {v b : ℝ} (hv : 0<v) (hb : 0<b) (hm hs : Bool)
    (s : IIDSample P (halfLaw v b)) :
    ∃ l>0,∃ U>0,∃ M>0,
      Tendsto (fun n : ℕ ↦ P {ω | ∃ q : Parameter,
        globalFit hm true hs (truth v b) s n ω q ∧
        ¬(l≤width q ∧ width q≤U ∧ |q.2.1|≤M)}) atTop (𝓝 0)
```

This covers the fixed-shape masks mean+nu, nu+sd, nu (and the
already closed all-held case) at the level of extent confinement.
Remaining precise first obstruction is compact Wald separation at
the zero-width seams, before the required local constrained argument.
For free-shape masks the outstanding obstruction is uniform
varying-shape/width global exclusion; the fixed-shape bound is not
uniform in shape. No new SGED row is claimed closed.

### ST and finite Student half truths

`HalfStudentSelectionTail.loss_lower`, `density_tail`, `cdf_tail`
and `selection_defect` supply a uniform Student selection tail
envelope, even at inverse df zero. For a bounded edge chart the
defect at a positive far mark is bounded by a constant times
A²/(nx−D)² + A²t/(n²r²). Thus varying df does not by itself
invalidate tail truncation. The first unresolved obstacle for ST
is actual global confinement of the moving selection seam when
df, location and scale all vary. At finite Student half truths
(SSTD), the competing normal and df-two closures still require
uniform global exclusion with the indicated holds. No limit is
claimed for these rows.

### Checks

All 19 new modules passed individual Lean checks. Selected final individual
check timings (wall seconds and peak RSS KiB): one-held MLE 8.84 / 2,065,624;
both-held report 4.27 / 2,034,040; fixed-shape extent 3.93 / 2,028,072.
Printed theorem axiom dependencies are only propext, Classical.choice
and Quot.sound. The final temporary-import build of Asymptotics succeeded:
12114 jobs, wall 2:00.06, peak RSS 1,840,884 KiB, exit 0. The build
used LEAN_NUM_THREADS=1 through the CPU wrapper under nice; aggregate
imports were restored and git diff --exit-code on Asymptotics.lean
returned zero. No commits, board or coverage edits.

### Continuation 4 coverage ledger

| Family | Regime | Point | Status | Theorem or remaining obligation |
|---|---|---|---|---|
| sged | all free | right translated half-GED [atlas limit 26] | open | Uniform global confinement against varying-shape/width escapes, unproved; HalfSgedAffine exact transfer |
| sged | all free | left translated half-GED [atlas limit 27] | open | Uniform global confinement against varying-shape/width escapes, unproved; HalfSgedAffine exact transfer |
| sged | mean | right translated half-family [atlas limit 2] | open | Joint global localization in the free shape and width, fixed-mean chart, unproved; HalfSgedAffine exact transfer |
| sged | mean | left translated half-family [atlas limit 3] | open | Joint global localization in the free shape and width, fixed-mean chart, unproved; HalfSgedAffine exact transfer |
| sged | mean+nu | right translated half-family [atlas limit 14] | open | HalfSgedFixedExtent.competitive_confines; compact Wald separation at zero-width seams unproved |
| sged | mean+nu | left translated half-family [atlas limit 15] | open | HalfSgedFixedExtent.competitive_confines; compact Wald separation at zero-width seams unproved |
| sged | mean+nu+sd | right translated half-family [atlas limit 22] | lean | HalfHeldScaleTransfer.translated_subunit_limit / translated_laplace_limit / translated_superunit_exact (all shapes and widths) |
| sged | mean+nu+sd | left translated half-family [atlas limit 23] | lean | HalfHeldScaleTransfer.translated_subunit_limit / translated_laplace_limit / translated_superunit_exact (all shapes and widths) |
| sged | mean+sd | right translated half-family [atlas limit 12] | open | Joint global localization with free shape, on the fixed-moment chart, unproved; HalfSgedAffine exact transfer |
| sged | mean+sd | left translated half-family [atlas limit 13] | open | Joint global localization with free shape, on the fixed-moment chart, unproved; HalfSgedAffine exact transfer |
| sged | nu | right translated half-family [atlas limit 7] | open | HalfSgedFixedExtent.competitive_confines; compact Wald separation at zero-width seams unproved |
| sged | nu | left translated half-family [atlas limit 8] | open | HalfSgedFixedExtent.competitive_confines; compact Wald separation at zero-width seams unproved |
| sged | nu+sd | right translated half-family [atlas limit 19] | open | HalfSgedFixedExtent.competitive_confines; compact Wald separation at zero-width seams unproved |
| sged | nu+sd | left translated half-family [atlas limit 20] | open | HalfSgedFixedExtent.competitive_confines; compact Wald separation at zero-width seams unproved |
| sged | sd | right translated half-family [atlas limit 5] | open | Joint global localization in free shape and join, fixed-SD chart, unproved; HalfSgedAffine exact transfer |
| sged | sd | left translated half-family [atlas limit 6] | open | Joint global localization in free shape and join, fixed-SD chart, unproved; HalfSgedAffine exact transfer |
| sn | all free | hnorm [atlas limit 1] | rate | HalfNormalSelectionReported.translated_joint_rate; HalfNormalSelectionWidth.squared_width_limit; HalfSelectionGraph.graph_argmax, HalfSelectionTail.tail_expectation, HalfSelectionFarMark.ae_envelope_score / score_identifies; infinite marked graph argmax assembly open |
| sn | all free | reflected translated half-normal [atlas limit 2] | rate | HalfNormalSelectionReported.translated_joint_rate; HalfNormalSelectionWidth.squared_width_limit; HalfSelectionGraph.graph_argmax, HalfSelectionTail.tail_expectation, HalfSelectionFarMark.ae_envelope_score / score_identifies; infinite marked graph argmax assembly open |
| snorm | all free | hnorm [atlas limit 2] | lean | HalfNormalMLE.translated_global_physical_limit; translated_profile_graph (all positive widths, both orientations) |
| snorm | all free | reflected translated half-normal [atlas limit 3] | lean | HalfNormalMLE.translated_global_physical_limit; translated_profile_graph (all positive widths, both orientations) |
| sstd | all free | hnorm [atlas limit 56] | lean | HalfStudentNormalMLE.translated_global_physical_limit |
| sstd | all free | reflected translated half-normal [atlas limit 57] | lean | HalfStudentNormalMLE.translated_global_physical_limit |
| sstd | all free | translated half-t [atlas limit 58] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | all free | reflected translated half-t [atlas limit 59] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | mean | hnorm [atlas limit 1] | lean | HalfStudentOneHeldMLE.translated_global_physical_limit (h=true, both orientations) |
| sstd | mean | ht [atlas limit 11] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | mean+nu | ht [atlas limit 33] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | mean+nu+sd | ht [atlas limit 46] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | mean+sd | hnorm [atlas limit 5] | lean | HalfStudentBothHeldReport.translated_global_physical_limit (both orientations) |
| sstd | mean+sd | ht [atlas limit 29] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | nu | ht [atlas limit 20] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | nu+sd | ht [atlas limit 39] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| sstd | sd | hnorm [atlas limit 3] | lean | HalfStudentOneHeldMLE.translated_global_physical_limit (h=false, both orientations) |
| sstd | sd | ht [atlas limit 16] | open | Global confinement of the moving-join Student profile with the indicated holds (including the normal-shape escape), unproved |
| st | all free | ht [atlas limit 2] | open | Uniform global confinement of moving selection seam with df/location/scale, unproved; HalfStudentSelectionTail.selection_defect |
| st | all free | reflected half-t [atlas limit 3] | open | Uniform global confinement of moving selection seam with df/location/scale, unproved; HalfStudentSelectionTail.selection_defect |
| st | all free | hnorm [atlas limit 4] | open | HalfNormalSelectionCoupling.selection_score_mixed (normal seam); joint moving-df global localization and argmax open; HalfStudentSelectionTail.selection_defect |
| st | all free | reflected half-normal [atlas limit 5] | open | HalfNormalSelectionCoupling.selection_score_mixed (normal seam); joint moving-df global localization and argmax open; HalfStudentSelectionTail.selection_defect |

**Total: 9 lean, 2 rate, 27 open; 0 incompatible, 0 nonexistence.**


## Continuation 5

One additional complete row is closed: SSTD mean+nu+sd held, ht
[atlas limit 46]. This is an exact-atom result for every allowed
finite degrees of freedom, rather than a Poisson argmax conditional
on an estimator localization premise. The remaining finite-SSTD
half-t rows, the full ST half-law charts, and the fixed-shape SGED
masks now have actual global consistency (in the closed physical
charts). The SN hard endpoint deterministic infinite-graph argument
is advanced but its probabilistic uniqueness premise remains open.

### Finite SSTD half truths: global consistency

`HalfStudentFiniteTruth` defines the positive-half law by restriction
of Lebesgue measure to (0,∞) and density H(b,t,x)=2 k_t(x/b)/b,
where k_t is the already formalized centered Student kernel,
t is inverse df and b>0 is surviving ordinary width.
`probability`, `integral_Q`, `truth_density` and `support`
prove the normalized half trace. The entropy lemma
`log_integrable` uses a 3/4-power integrable envelope, not a
fourth-moment assumption: H(x)≤C/(1+x²) and
H|log H|≤(|log C|+1)H+4 C^(3/4)(1+x²)^(-3/4).
`interval_bound` gives the uniform small-interval mass bound
needed by the existing Student nuisance confinement. The
actual auxiliary real-valued log upper envelope is the existing
`HalfStudentNormalConfine.ell`. The density envelope on its
location/total-width chart is 2C/[W(1+((x−d)/W)²/2)].

After nuisance confinement, `identifiable` proves identification
including the closed zero-width seams: equality on the surviving
open interval, followed by differentiation of the two side log
kernels, produces a cubic polynomial identity. Its cubic and
quadratic coefficients identify inverse df and join (with the
normal case handled separately); the width and normalization
then identify both ordinary widths. `ratio_strict` gives strict
Hellinger separation. The compact envelope
`bounded_density_upper` is K/(1+x²), so 1+K/((1+x²)H(x)) is
integrable under the half law. This avoids requiring an integrable
square root of a tail envelope with a uniform constant peak.
The inflation argument extends the compact Wald separation to
actual zero-width densities, including the join observation.
Global consistency therefore includes competitors at inverse
df zero, at inverse df 1/2, and both one-sided closures. It
applies to every hold mask because it only requires competition
with the true likelihood product.

```lean
theorem likelihood_consistent {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) (1/2)) (s : IIDSample P (Q b t))
    (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬fit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate (truth b t)
```


### SSTD, mean+nu+sd held: complete exact boundary law

`HalfStudentFiniteHeldDrift` proves a strict negative mean local
drift for all finite admissible shapes. Write t=1/nu in (0,1/2),
h=E|T|=halfOrdExt t, m2=1/(1−2t), C=m2−h², k=k_t(0).
For the fraction w=a/(a+r), the exact fixed-moment chart
has total width T(w)=b sqrt(C/F(w)), where
F(w)=C(1−2w)²+m2 w(1−w), right width R(w)=(1−w)T(w),
join J(w)=h(b−(1−2w)T(w)). The theorem `chart_exact` proves
every feasible held point has this representation; `chart_zero`
is the true boundary. This is the analogue of
HalfHeldScaleTransfer's all-held GED chart but with the exact
Student variance and mean.

The Gamma midpoint inequality (log convexity and the recurrence)
gives k²≤1/(2π), and the Gamma recurrence gives h=2k/(1−t).
The key strict inequality is

    (1−2t)h² + k h < 1,

because its left side equals 2k²(3−5t)/(1−t)² and
(3−5t)/(1−t)²≤25/8<π. This proves C>0 and
2k h m2/(2C)<1 (`drift_negative`). In particular this sign
holds for every admissible finite shape, rather than only near
the Gaussian closure. The chart slopes are T'=b(4C−m2)/(2C),
R'=T'−b, J'=hb m2/(2C).

The smooth surviving kernel contrast (evaluated on all observations)
is an upper bound on the actual log ratio for w<1/2, since crossing
to the narrower half can only increase the Student loss
(`survivor_upper`). Its derivative at zero is
−T'/b + J' ℓ + (R'/b) s, where
ℓ(x)=(1+t)x/(b²+t x²) and s(x)=(1+t)x²/(b²+t x²).
`score_means` proves Eℓ=2k/b and Es=1 by integrating the
derivatives of H and xH; the boundary terms vanish by the tail
envelope. Therefore the mean tangent is exactly
−1+2k h m2/(2C)<0.

The crucial uniform local upper bound is not assumed:
`slope_bound` establishes an integrable constant upper envelope
for survivor(w,x)/w on a neighborhood of zero, using the rational
kernel ratio and the elementary bound |log y|≤2|y−1| near one.
`slope_envelope` constructs a measurable integrable upper with
strictly negative expectation by the neighborhood envelope
theorem. The uniform LLN excludes every sufficiently small
positive w simultaneously. Combining with global consistency
excludes *all* nontruth held competitive parameters in probability.
There is no Gaussian or Poisson coordinate left when all three
moments/shape are held: the estimator is exactly the boundary
atom with probability tending to one, so any deterministic
normalization of its physical displacement/leakage converges to
zero. This also entails the degenerate law in the reported
compactified skew / inverse-skew coordinate. The physical
translation/reflection transfer reuses the ordinary two-piece
Student density invariance, and accepts the actual global
product-maximization condition on the full held closed chart.

```lean
theorem translated_global_exact (right : Bool) (e : ℝ) {b t : ℝ}
    (hb : 0<b) (ht : 0<t) (ht2 : t<1/2)
    (s : IIDSample P (translatedLaw right e b t)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬translatedFit right e s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | m.estimate n ω≠outwardParam right e (truth b t)}) atTop (𝓝 0)
```


This closes atlas limit 46 (both inward orientations), not a
sub-stratum of that row. For the other finite SSTD masks the
negative-drift proof does not transfer: a free bulk coordinate
or free join permits different edge competitors. The next
unproved step is a joint local competitive rate on the given
hold chart. Their global escape control is now proved, but they
remain open rather than counting consistency as a limit.

### SN

`HalfSelectionInfiniteGraph` uses the infimum of finite
prefix products as the actual infinite multiplicative objective.
It proves joint measurability, the full upper graph bound for
coordinatewise moving marks, and lower recovery under uniform
prefix-tail approximation. `graph_argmax_infinite` is a
deterministic argmax theorem on a nonnegative join/transition box.
`unique_of_far_scores` proves that any two maximizers giving
the same far-mark scores along a sequence tending to infinity
must coincide, including the hard-width case (positive
maximizers on that case have value exp(cD), strictly increasing
in D). The probabilistic first obstruction remains establishing
the far-mark score identities simultaneously almost surely on
the actual infinite Poisson configuration by conditional
differentiability/Fubini. The uniform stochastic prefix-tail
and joint bulk graph transfer must then be completed; the
deterministic theorem's tail premise and far score premise are
not claimed to be verified stochastic facts. Both SN rows
remain rate, not lean.

### SGED

`HalfSgedClosedDensity` proves exact normalization of the
actual closed density when a width is zero, without using
log density at forbidden observations. Equality in the
Hellinger inequality forces total positive-half mass one:
a positive opposite width would put mass on a negative
interval, a nonzero join would leave a missing or extra
interval, and evaluation of the limit at zero identifies
the surviving width. This identifies every fixed positive
shape, including Laplace. `side_tendsto`, `dens_cont`,
`inflate_limit` give the seam limits and the actual
density's approximation at the join. The integrable
envelope is sqrt(C/H), from HalfHeldGlobalConfine; the
global width/join escapes are excluded by
HalfSgedFixedExtent.competitive_confines.
Combining the compact Wald exclusion and product competition
gives the actual uniform global result for all fixed-shape
masks:

```lean
theorem global_consistent {v b : ℝ} (hv : 0<v) (hb : 0<b) (hm hs : Bool)
    (s : IIDSample P (halfLaw v b)) {ε : ℝ} (hε : 0<ε) :
    Tendsto (fun n : ℕ ↦ P {ω | ∃ q : Parameter,
        globalFit hm true hs (truth v b) s n ω q ∧ ε≤dist q (truth v b)}) atTop (𝓝 0)
```


For mean+nu, nu+sd and nu, the first remaining obstruction
is now a joint local competitive rate over the indicated
held chart, including all positive shape strata (rather
than compact separation). The varying-shape masks still
need uniform shape/width escape exclusion: the present
envelope depends on the fixed positive shape and is not
uniform as shape approaches zero or infinity. The affine
and reflection transfers from continuation 4 apply as before.

### ST

`HalfSkewStudentConfine` proves global consistency at both
normal and finite Student half traces for the **full** free-df
chart, t in [0,1] (the fitter restricts free df to nu>=1).
The chart retains both hard selection endpoints; conditional
inverse df t/(1+t) lies in [0,1/2]. The density has mass one,
including both hard endpoints; interior normalization
reuses SkewStudentCDF.chartDensity_integral. Positive-semiaxis
identification uses total mass: every soft slant puts positive
mass on the negative line, the wrong hard slant likewise,
and the right hard slant with the wrong join either adds or
loses a positive-density interval. Differentiation of the
surviving log kernel identifies the width and inverse df,
including zero and one. `cdf_atTop_moving` and
`cdf_atBot_moving` use the uniform conditional Student tail
bound from Continuation 4. They prove the hard selection
seam limits with moving df, and `density_approach` recovers
even the inclusive hard join by moving it slightly inward
as the slant approaches its endpoint.

The same entropy, interval-mass, nuisance and reciprocal
quadratic compact envelopes as for SSTD apply. The complete
global competitive consistency theorem is:

```lean
theorem likelihood_consistent {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) 1) (s : IIDSample P (Q b t))
    (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬fit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate (truth b t)
```


This removes global exclusion of the moving selection seam,
including the df-one lower closure, from the list of
unproved steps. The first remaining obstruction for the
four ST rows is a joint local competitive rate with free
slant, join, surviving width and inverse df. In particular
the finite normal selection law does not directly imply
the moving-df near-seam rates.

### Checks

All five new modules passed individual Lean elaboration. Selected final
individual wall times and peak RSS (KiB):
HalfSgedClosedDensity 5.09 s / 2,059,396;
HalfStudentFiniteHeldDrift (including translated global exact theorem)
17.34 s / 2,225,436; HalfSkewStudentConfine (full df>=1 chart)
5.91 s / 2,358,060.
The other modules were checked separately without separate timed RSS.
Printed axiom dependencies of the main new theorems are only propext,
Classical.choice and Quot.sound. The final temporary-import
`lake build Asymptotics` succeeded: 12272 jobs, wall 38.26 s,
peak RSS 1,952,708 KiB, exit zero. It used LEAN_NUM_THREADS=1
through the CPU wrapper under nice. Temporary aggregate imports
were restored and git diff --exit-code on Asymptotics.lean returned
zero. No commits, board or coverage edits.

### Continuation 5 coverage ledger

| Family | Regime | Point | Status | Theorem or remaining obligation |
|---|---|---|---|---|
| sged | all free | right translated half-GED [atlas limit 26] | open | Uniform global confinement against varying-shape/width escapes, unproved; HalfSgedAffine exact transfer |
| sged | all free | left translated half-GED [atlas limit 27] | open | Uniform global confinement against varying-shape/width escapes, unproved; HalfSgedAffine exact transfer |
| sged | mean | right translated half-family [atlas limit 2] | open | Joint global localization in the free shape and width, fixed-mean chart, unproved; HalfSgedAffine exact transfer |
| sged | mean | left translated half-family [atlas limit 3] | open | Joint global localization in the free shape and width, fixed-mean chart, unproved; HalfSgedAffine exact transfer |
| sged | mean+nu | right translated half-family [atlas limit 14] | open | HalfSgedClosedDensity.global_consistent (full fixed-shape closed chart); joint local competitive rate on the indicated hold chart unproved |
| sged | mean+nu | left translated half-family [atlas limit 15] | open | HalfSgedClosedDensity.global_consistent (full fixed-shape closed chart); joint local competitive rate on the indicated hold chart unproved |
| sged | mean+nu+sd | right translated half-family [atlas limit 22] | lean | HalfHeldScaleTransfer.translated_subunit_limit / translated_laplace_limit / translated_superunit_exact (all shapes and widths) |
| sged | mean+nu+sd | left translated half-family [atlas limit 23] | lean | HalfHeldScaleTransfer.translated_subunit_limit / translated_laplace_limit / translated_superunit_exact (all shapes and widths) |
| sged | mean+sd | right translated half-family [atlas limit 12] | open | Joint global localization with free shape, on the fixed-moment chart, unproved; HalfSgedAffine exact transfer |
| sged | mean+sd | left translated half-family [atlas limit 13] | open | Joint global localization with free shape, on the fixed-moment chart, unproved; HalfSgedAffine exact transfer |
| sged | nu | right translated half-family [atlas limit 7] | open | HalfSgedClosedDensity.global_consistent (full fixed-shape closed chart); joint local competitive rate on the indicated hold chart unproved |
| sged | nu | left translated half-family [atlas limit 8] | open | HalfSgedClosedDensity.global_consistent (full fixed-shape closed chart); joint local competitive rate on the indicated hold chart unproved |
| sged | nu+sd | right translated half-family [atlas limit 19] | open | HalfSgedClosedDensity.global_consistent (full fixed-shape closed chart); joint local competitive rate on the indicated hold chart unproved |
| sged | nu+sd | left translated half-family [atlas limit 20] | open | HalfSgedClosedDensity.global_consistent (full fixed-shape closed chart); joint local competitive rate on the indicated hold chart unproved |
| sged | sd | right translated half-family [atlas limit 5] | open | Joint global localization in free shape and join, fixed-SD chart, unproved; HalfSgedAffine exact transfer |
| sged | sd | left translated half-family [atlas limit 6] | open | Joint global localization in free shape and join, fixed-SD chart, unproved; HalfSgedAffine exact transfer |
| sn | all free | hnorm [atlas limit 1] | rate | HalfNormalSelectionReported.translated_joint_rate; HalfNormalSelectionWidth.squared_width_limit; HalfSelectionInfiniteGraph.graph_argmax_infinite / unique_of_far_scores; conditional far-mark score identities on the infinite Poisson configuration unproved |
| sn | all free | reflected translated half-normal [atlas limit 2] | rate | HalfNormalSelectionReported.translated_joint_rate; HalfNormalSelectionWidth.squared_width_limit; HalfSelectionInfiniteGraph.graph_argmax_infinite / unique_of_far_scores; conditional far-mark score identities on the infinite Poisson configuration unproved |
| snorm | all free | hnorm [atlas limit 2] | lean | HalfNormalMLE.translated_global_physical_limit; translated_profile_graph (all positive widths, both orientations) |
| snorm | all free | reflected translated half-normal [atlas limit 3] | lean | HalfNormalMLE.translated_global_physical_limit; translated_profile_graph (all positive widths, both orientations) |
| sstd | all free | hnorm [atlas limit 56] | lean | HalfStudentNormalMLE.translated_global_physical_limit |
| sstd | all free | reflected translated half-normal [atlas limit 57] | lean | HalfStudentNormalMLE.translated_global_physical_limit |
| sstd | all free | translated half-t [atlas limit 58] | open | HalfStudentFiniteTruth.likelihood_consistent (including normal and df-two escape); joint local competitive rate on the indicated hold chart unproved |
| sstd | all free | reflected translated half-t [atlas limit 59] | open | HalfStudentFiniteTruth.likelihood_consistent (including normal and df-two escape); joint local competitive rate on the indicated hold chart unproved |
| sstd | mean | hnorm [atlas limit 1] | lean | HalfStudentOneHeldMLE.translated_global_physical_limit (h=true, both orientations) |
| sstd | mean | ht [atlas limit 11] | open | HalfStudentFiniteTruth.likelihood_consistent (including normal and df-two escape); joint local competitive rate on the indicated hold chart unproved |
| sstd | mean+nu | ht [atlas limit 33] | open | HalfStudentFiniteTruth.likelihood_consistent (including normal and df-two escape); joint local competitive rate on the indicated hold chart unproved |
| sstd | mean+nu+sd | ht [atlas limit 46] | lean | HalfStudentFiniteHeldDrift.translated_global_exact (all finite df>2, both orientations, exact atom) |
| sstd | mean+sd | hnorm [atlas limit 5] | lean | HalfStudentBothHeldReport.translated_global_physical_limit (both orientations) |
| sstd | mean+sd | ht [atlas limit 29] | open | HalfStudentFiniteTruth.likelihood_consistent (including normal and df-two escape); joint local competitive rate on the indicated hold chart unproved |
| sstd | nu | ht [atlas limit 20] | open | HalfStudentFiniteTruth.likelihood_consistent (including normal and df-two escape); joint local competitive rate on the indicated hold chart unproved |
| sstd | nu+sd | ht [atlas limit 39] | open | HalfStudentFiniteTruth.likelihood_consistent (including normal and df-two escape); joint local competitive rate on the indicated hold chart unproved |
| sstd | sd | hnorm [atlas limit 3] | lean | HalfStudentOneHeldMLE.translated_global_physical_limit (h=false, both orientations) |
| sstd | sd | ht [atlas limit 16] | open | HalfStudentFiniteTruth.likelihood_consistent (including normal and df-two escape); joint local competitive rate on the indicated hold chart unproved |
| st | all free | ht [atlas limit 2] | open | HalfSkewStudentConfine.likelihood_consistent (full df>=1 closed chart); joint moving-slant/width/df local competitive rate unproved |
| st | all free | reflected half-t [atlas limit 3] | open | HalfSkewStudentConfine.likelihood_consistent (full df>=1 closed chart); joint moving-slant/width/df local competitive rate unproved |
| st | all free | hnorm [atlas limit 4] | open | HalfSkewStudentConfine.likelihood_consistent (full df>=1 closed chart); joint moving-slant/width/df local competitive rate unproved |
| st | all free | reflected half-normal [atlas limit 5] | open | HalfSkewStudentConfine.likelihood_consistent (full df>=1 closed chart); joint moving-slant/width/df local competitive rate unproved |

**Total: 10 lean, 2 rate, 26 open; 0 incompatible, 0 nonexistence.**
