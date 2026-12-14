# Local maxima at one or two moving beta endpoints

Written proof, 13 December 2026. The results here have not been formalized
in Lean. They continue the [Pareto calculation](2026-12-13-pareto-unit.md)
and the [beta unit-edge work](2026-12-05-asymp-lroot-report.md#remaining-genbeta-and-nsbeta-unit-rows).

**Main result.** Fit both endpoints and both shapes of a nonstandard beta
to iid uniform data. In any sufficiently small fixed neighborhood of
truth the limiting probability of a strict local maximum is
$$
 \frac14+\frac{\arcsin(\pi^2/6-1)}{2\pi}=0.36155759\ldots .
$$
When present it is unique there with high probability. It comes with
either one or three saddles. The unrestricted likelihood is unbounded
for every sample.

The two endpoint decisions use the *same* shape fit. The correlation
above comes from the inverse Fisher information of the two log scores.
The two sample extremes themselves are asymptotically independent.

## Scope and conventions

Normalize the true interval to $[0,1]$ once, using its true width.
For the [nonstandard beta](../../../univariateML-cpp/include/cppunivariate/distributions/nsbeta/README.md)
write $Y_{i1}=X_i,\ Y_{i2}=1-X_i$, $m_j=\min_iY_{ij}$ and use
outward displacements $h_1,h_2$ so the fitted interval is
$[-h_1,1+h_2]$. With shapes $p=(p_1,p_2)$, $D=p_1+p_2-1$ and
$W=1+h_1+h_2$, the [exact log likelihood](../../lean/Asymptotics/Families/NSBetaMixedContrast.lean)
is
$$
 L=-n\log B(p_1,p_2)-nD\log W+
 \sum_j(p_j-1)\sum_i\log(Y_{ij}+h_j). \tag{1}
$$
All holds are at truth. Use $k_j$ for the true shapes and
$C=1/B(k_1,k_2)$. A moving edge is a free endpoint. Only moving edges
determine which case applies. An opposite **fixed endpoint** may have
any positive shape, held or free. Multiply all normalized endpoint
errors and gaps by the original width to return to data units.

* A moving edge with $k_j<1$ precludes a nearby finite local maximum.
  The score points toward contact. Indeed for $p_j<1$,
  $(p_j-1)\sum_i(Y_{ij}+h_j)^{-1}-nD/W\le -n p_{3-j}/W<0$.
  The [earlier deleted fits](2026-12-05-asymp-lroot-report.md#nsbeta-both-endpoints-moving-one-subunit)
  are separate estimators. In overlaps assign this case first.
* If $k_j=1$ and $p_j$ is held, maximize at exact contact $h_j=-m_j$
  by (1), omitting its identically zero log term. All results on other
  coordinates are relative to that face. There is no interior stationary
  point in the held-unit direction. When both endpoints move
  and both shapes are held at one, the fitted interval is exactly the
  sample range. A fixed endpoint stays at its supplied value.
* Call the remaining moving edges with $k_j=1$ **free unit edges**.
  Write $U$ for their index set. At these edges consider only positive
  clearance $t_j=m_j+h_j$, with $u_j=\log t_j$ and $\delta_j=p_j-1$.
  A free shape allows a spike by approaching contact with $p_j<1$.
  A finite contact value at $p_j=1$ cannot be a local maximum, since
  such spikes occur in every neighborhood of it.
* Every other moving edge has $k_j>1$ and must be strictly clear of
  contact at a positive fit. Throughout, stationary points refer to the
  finite smooth likelihood on feasible data, after any forced contacts.

The results apply in any sufficiently small fixed open ball about the
true parameters. Counts are local. Degenerate samples can be ignored
under the continuous laws here.

## Joint limit and stationary point rule

Group all free shapes and all free displacements with $k_j>2$ into
$\theta$, the regular coordinates. At fixed other coordinates let
$S_n$ be their score at truth divided by $\sqrt n$ and $I$ the
one-observation score covariance. The shape scores are centered
$\log Y_j$ and a regular displacement score is $(k_j-1)/Y_j-D_0$,
where $D_0=k_1+k_2-1$. Put
$$
 V_n=I^{-1}S_n,\quad V\sim N(0,I^{-1}),\quad
 Z_n=P V_n,\quad Z=PV,\quad A=P I^{-1}P^T ,
$$
where $P$ picks out the free unit shapes. Empty blocks are omitted.
The information identity follows by differentiating the beta integrals
(the density and its first spatial derivative vanish at a moving
regular edge). The logarithms and reciprocal poles are linearly
independent modulo constants by examining each endpoint, so $I>0$.

For each subset $S\subset U$, write $R=U\setminus S$. Solve
$$
 x_S=A_{SS}^{-1}Z_S,\qquad
 w_R=(Z_R-A_{RS}x_S)/C. \tag{2}
$$
Keep the solution exactly when all displayed components are positive.
The empty test passes. Set $x_R=w_S=0$.

**Theorem.** Assume every moving edge has true shape at least one.
Use $Z_n$ in (2) to label the sample branches. With
probability tending to one there is exactly one nearby stationary point
per retained subset and no others. The Hessian has $|S|$ positive
directions and all other directions negative, on the face if applicable.
Thus $S=\varnothing$ is the only possible maximum. If $U$ is empty
there is a unique nearby strict maximum with probability tending to one.
The limit is joint over the retained branches, using the same random
variables in all of them. In particular each branch law is conditional
on its inequalities in (2).

* $\sqrt n(\hat\theta-\theta_0)$ has limit $V-I^{-1}P^T x$.
  For $j\in R$, $n^{3/2}t_j$ has limit $w_j$. For $j\in S$,
  $-u_j/\sqrt n$ has limit $x_j$.
* At every moving unit edge, held or free, $-n\hat h_j$ has limit
  $\operatorname{Exp}(C)$ in rate convention, shared across branches.
* For a moving edge with $k_j=2$,
  $\sqrt{n\log n}\,\hat h_j$ has limit $N(0,2/C)$.
* For $1<k_j<2$, $n^{1/k_j}\hat h_j$ tends to the unique zero in
  $(-\min N_j,\infty)$ of
  $$
  T_j(z)=
   \int_0^\infty y^{-1}(N_j-\lambda_j)(dy)
   +\sum_{y\in N_j}\left(\frac1{y+z}-\frac1y\right),
   \quad \lambda_j(dy)=C y^{k_j-1}dy, \tag{3}
  $$
  where $N_j$ is a Poisson point process of intensity $\lambda_j$.
  Compensate at infinity in mean square, and at zero in $L^1$.

The exponential variables, critical Gaussians, Poisson processes and
$V$ are mutually independent. Dependence of regular endpoint and shape
fits is already included in $I^{-1}$. If **both shapes are held** at
least one, the displayed local maximum is global. Indeed use
$z_i=d X_i+e$ with $d>0$ the inverse fitted width. The objective
$n\log d+\sum_i[(p_1-1)\log z_i+(p_2-1)\log(1-z_i)]$ is concave on
the convex feasible set and strictly concave if either shape exceeds
one. For two units maximize $d$ directly.

### Uniform truth, all parameters free

Here $C=1$, and the trigamma formula for the beta information gives
$$
 I=\begin{pmatrix}1&-\rho\\-\rho&1\end{pmatrix},
 \quad \rho=\pi^2/6-1,\quad A=I^{-1}.
$$
The correlation of $Z$ is $\rho$. The peak needs both $Z_j>0$.
The left exponential branch needs $Z_1>0$ and $Z_2>\rho Z_1$,
with the reflected test for the right. Both exponential clearances
occur together exactly when $IZ>0$ componentwise. Thus a single
positive coordinate never suffices. Inside the positive quadrant
there are either two or four points, with four exactly when $IZ>0$.
That vector has correlation $-\rho$. Using the angular measure of a
centered bivariate Gaussian quadrant gives the following table, with
$d=\arcsin(\rho)/\pi$.

| Nearby stationary points | Limit probability | Approximation |
|---|---:|---:|
| None | $3/4-d/2$ | 0.63844 |
| One peak and one saddle | $d$ | 0.22312 |
| One peak and three saddles | $1/4-d/2$ | 0.13844 |

For **one** free unit edge, including a second moving edge with held
unit shape or with true shape above one, the sign test reduces to
$Z_1>0$ after relabeling. The probability tends to one half. The same
event gives a saddle with exponentially small clearance.

## Proof for nonstandard beta

### 1. Edge score limits

For a moving edge with $k=k_j>1$ write $Y=Y_j$ and first vary
only its displacement. The score at $h=z/r_n$, divided by $r_n$, is
$$
 B_n(z)=\frac1{r_n}\left((k-1)\sum_i(Y_i+z/r_n)^{-1}
                     -\frac{nD_0}{1+z/r_n}\right). \tag{4}
$$
At zero it is centered since $(k-1)E(1/Y)=D_0$.
The marginal density at zero is $C y^{k-1}(1+O(y))$.

For $1<k<2$ take $r_n=n^{1/k}$. The points $r_nY_i$ converge as
a point process to $N_j$ by the rare-cell multinomial limit. Centered
sums at zero converge to the compensated integral in (3). Below
$\epsilon$ the expected absolute truncation error is
$O(\epsilon^{k-1})$, above $M$ the variance is $O(M^{k-2})$.
These follow by integrating $1/y$ and $1/y^2$ against the scaled
intensity, splitting off $Y>1/2$ for the tail. The score increments
and their first derivatives have tail bounded in expected supremum
by $O(M^{k-2})$ on bounded $z$ intervals for $M>2\sup|z|$. The
width increment and its derivative are $O(n/r_n^2)=o(1)$.
Consequently $B_n$ and its derivative converge jointly to
$(k-1)T_j$ and its derivative on compact subintervals strictly above
the random pole. More explicitly one may couple the point lists on
bounded windows and work a fixed positive distance above their first
pole, then remove the truncations. The sum in (3) is absolutely
convergent at infinity. Its derivative is strictly negative. The
first point gives divergence to $+\infty$ at the pole. As $z$ increases
to infinity the subtracted sum diverges since $\sum_{y>1}1/y=\infty$
almost surely by compensation with finite tail variance. Thus (3) has
one finite simple zero.

For $k=2$ take $r_n=\sqrt{n\log n}$. With $Q=1/Y$ one has
$P(Q>x)\sim C/(2x^2)$ and $E[Q^2;Q\le x]\sim C\log x$.
Truncation at $r_n$ changes no observations with probability tending
to one and changes the scaled mean by $O(n/r_n^2)$. The truncated
triangular array satisfies Lindeberg since each interval
$[\epsilon r_n,r_n]$ contributes only $O_\epsilon(1)$ to the
second moment. Moreover $\sum Q_i^2/r_n^2\to_p C/2$ by the truncated
fourth moment bound $O(r_n^2)$, and $\max Q_i/r_n=o_p(1)$.
Thus (4) converges with first derivative on compact sets to
$G_j-(C/2)z$, with $G_j\sim N(0,C/2)$. For $k>2$, $\max Q_i/\sqrt n$
tends to zero and the ordinary information calculation applies.

For clarity, all the limits here are joint. Counts in bounded scaled
windows at opposite ends converge to independent Poisson counts,
including the unit windows $nY_i\le x$ of mean tending to $Cx$.
The regular CLT and truncated critical CLTs are joint by Lindeberg.
Cross covariances involving a critical coordinate vanish after scaling,
since products with regular scores or the opposite critical score
have finite absolute expectations. To factor out rare counts, expand
the single-observation joint characteristic function and take its
$n$th power. On each rare cell the exponential of the scaled Gaussian
summand can be replaced by one at cost $o(1/n)$ in expectation.
Indeed the cell has probability $O(1/n)$ and $n$ times the second
moment of the scaled summand on it tends to zero by Lindeberg
(split at an arbitrary small fixed cutoff). Apply the tail estimates
above to remove the fractional truncations. This proves the independence
claims without splitting the sample.

### 2. Uniform curvature with unit clearances fixed

Let $\eta$ consist of $\theta$ and the moving displacements with
$1<k_j\le2$ (called fast displacements below). Fix all unit clearances.
On a sufficiently small fixed convex neighborhood of truth intersected
with the positive-gap domain, with high probability
$$
 -L_{\eta\eta}\succeq c_0 n\,\mathrm{Id} \qquad (c_0>0). \tag{5}
$$
This holds even arbitrarily near a superunit sample contact. To see
it, the quadratic form divided by $n$ in shape variations $b_j$ and
superunit displacement variations $l_j$ is
$$
 b^T\nabla^2\log B(p)b+
 \frac{2(\sum b_j)(\sum l_j)}{W}
 -\frac{D(\sum l_j)^2}{W^2}
 +\frac1n\sum_{j:k_j>1,\ h_j\ {\rm free}}\sum_i
 \left[(p_j-1)\frac{l_j^2}{(Y_{ij}+h_j)^2}
       -\frac{2b_j l_j}{Y_{ij}+h_j}\right].
$$
Missing variations are zero. For $Y_{ij}<\epsilon$ complete the square
to bound each bracket below by $-b_j^2/(p_j-1)$. The cost tends to
zero with the tail fraction. For the retained observations the LLN
at truth applies and the change is uniformly small on a sufficiently
small neighborhood chosen after $\epsilon$. As $\epsilon\downarrow0$
the regular principal block tends to $I$, the fast diagonal entries
diverge positively, and all other entries have finite limits because
$E(1/Y_j)<\infty$ at each superunit edge. This proves (5) by a Schur
complement, including the cases with either block empty.

### 3. Localization without a prescribed rate

At each fast edge take a reference displacement from a zero of (4)
near its limiting crossing, other parameters fixed at truth for that
scalar equation. Such a zero exists with high probability by step 1,
is $O_p(1/r_n)$ and has mean inverse gap $O_p(1)$ by (4). For example
take the unique scalar optimum, since with the opposite endpoint fixed
$W\,n^{-1}\sum(Y_i+h)^{-1}$ decreases strictly from infinity to one.
Use all these displacements simultaneously in a reference vector
$\eta_*$ with regular coordinates unchanged. The change in the sum
of the log gaps at such an edge is $O_p(n/r_n)$ by the mean value
bound using the inverse sums at both ends of the shift. The width
coupling in each reference endpoint score costs at most a constant
times $n$ times the other displacements in absolute value.

For any unit edge let $d_{ij}=Y_{ij}-m_j$, omitting the unique zero
in primed sums. For $b=3/4$, $n^{-1}\sum' d_{ij}^{-b}$ converges in
probability to $E Y_j^{-b}$ by conditional sampling above the minimum
and truncation at zero. The translated density is uniformly bounded
near zero for small minima, and outside that region the integrand
is bounded. Thus $\sum' d_{ij}^{-1}=O_p(n^{4/3})$ and the change in
the retained log sum is at most
$C_1(m_j^b+t_j^b)\sum' d_{ij}^{-b}$ by $\log(1+x)\le C_1 x^b$.
Here $m_j=O_p(1/n)$ and $|\log m_j|=O_p(\log n)$.

Let $T=\max_{j\in U}t_j$ (zero for the empty set). The preceding
bounds give
$$
 L_\eta(\eta_*,u)=P_\eta^T u+O_p(\sqrt n)+O(nT^b), \tag{6}
$$
uniformly for $T$ small, where $P_\eta$ extracts the unit shape
increments from variations in $\eta$. The last constant is deterministic
on events of probability tending to one. At a stationary point the
inner product of the first term with $\eta-\eta_*$ is nonpositive.
Indeed for each free unit edge
$$
 \delta_j\left(1/t_j+\sum_i'(d_{ij}+t_j)^{-1}\right)=nD/W \tag{7}
$$
forces $\delta_j>0$ since $D_0>0$. By (5) along the feasible segment,
$\|\eta-\eta_*\|\le O_p(n^{-1/2})+O(T^b)$ simultaneously at all roots.

If $T\ge 1/n$, the left side of (7) for its attaining index divided by
$n$ is at most $(O_p(n^{-1/2})+O(T^b))(1+O(T^{b-1}))$, using
$(d+T)^{-1}\le d^{-b}T^{b-1}$. This contradicts a fixed positive
lower bound on $D/W$ in a small enough neighborhood because $2b>1$.
Hence uniformly $T<1/n$ with high probability and $\eta-\eta_0=
O_p(n^{-1/2})$. Now $\delta_j\sum' d_{ij}^{-1}=o_p(n)$, giving
$T=O_p(n^{-3/2})$ by (7). Each unit shape score contains its own
$u_j$ plus a retained sum, the smooth beta terms and the width term.
The same estimates and the root-$n$ bound give $|u_j|=O_p(\sqrt n)$.
This argument covers thresholds on either side of truth.

### 4. Uniform profiling and the joint law

Take fixed large $H,K$ and work on the rectangle
$-H\sqrt n\le u_j\le\log(K n^{-3/2})$. Step 3 bounds the probability
of missing any root by an arbitrarily small amount for large constants.
For each $u$ the nuisance fit exists inside the neighborhood and is
unique with high probability, uniformly. Here are the details to ensure
that profiling preserves the fast limits.

Scale the regular shifts by $\sqrt n$ and the fast displacements by
their individual $r_n$, dividing each score by its own scale. On
bounded scaled boxes away from the fractional poles the scaled
nuisance score, uniformly in $u$, is
$$
 \left(S_n+P^T u/\sqrt n-Iv,\quad (B_{jn}(z_j))_{j\ {\rm fast}}\right)
 +o_p(1), \tag{8}
$$
with $v=\sqrt n(\theta-\theta_0)$ and $z_j=r_n h_j$.
The approximation also holds for its Jacobian in $(v,z)$.
For the regular block at zero fast shifts, this follows from the
unit log bounds, ordinary Hessian LLNs and the negligible maximum
inverse distance divided by $\sqrt n$ at regular moving edges.
A fast shift changes a shape score by $O_p(n/r_n)$ before scaling,
since on these boxes the inverse-gap average is bounded in probability
by (4). The shape versus fast Hessian entries are $O_p(n)$, as are
all cross-endpoint entries. Their scaled versions vanish.
Each fast diagonal uses $\sum_i(Y_{ij}+h_j)^{-2}/r_n^2=O_p(1)$
by step 1, so replacing the coefficient by its true value costs
$o_p(1)$. These bounds prove (8) by integration or direct substitution.

For each fast coordinate choose a bounded bracket with strict opposite
score signs away from the pole, with arbitrarily high probability.
This is possible jointly by step 1, using compact truncation of the
limiting zeros, distances from the poles and slopes. Equivalently one
may choose from a finite list of rational brackets with positive sign
margins and pole distances by a countable exhaustion. For the regular
block use a large ball, on whose boundary the score points strictly
inward uniformly since $I>0$ and $S_n$ is tight. The maximum on the
product lies inside by (8). Strict concavity (5) excludes any other
stationary point in the neighborhood, including outside these brackets.
The probability of failure can be made arbitrarily small. The
implicit function theorem gives a single smooth profile $\eta(u)$.
Shrinking the brackets around the simple scalar zeros, or using the
Jacobian bounds, gives the limits of step 1 simultaneously on every
branch. Uniformly,
$$
 \sqrt n(\theta(u)-\theta_0)= V_n+I^{-1}P^T u/\sqrt n+o_p(1),\qquad
 -n P_\eta L_{\eta\eta}^{-1}P_\eta^T=A+o_p(1). \tag{9}
$$
The second assertion follows by inverting the scaled Hessian in (8),
whose fast diagonal limits at the zeros are strictly negative. When
$U$ is empty this already proves the theorem.

### 5. Count all remaining roots

Let $G=L_u$ evaluated at the nuisance fit. Write
$J_j=\sum_i' t_j/(d_{ij}+t_j)=O_p(t_j n^{4/3})=o_p(1)$ uniformly.
Then $G_j=\delta_j(1+J_j)-nt_jD/W$. Since $D_0=C$ at a unit edge,
with $x_j=-u_j/\sqrt n,\ w_j=n^{3/2}t_j$,
$$
 \sqrt n G=Z_n-Ax-Cw+o_p(1). \tag{10}
$$
For the profile Jacobian, $L_{u\eta}=P_\eta+o_p(1)$ by (1)
and the bound on $J$. Holding $\eta$ fixed the diagonal correction
from $\delta_j J_j$ is $O_p(n^{-1/2}t_j n^{4/3})=o_p(nt_j)$,
and all width cross terms beyond the diagonal are $O(nt_j t_k)$.
By Schur complementation, (5) and (9),
$$
 G'=\frac{A+o_p(1)}{n}
 -\operatorname{diag}((C+o_p(1))nt_j). \tag{11}
$$
All remainders are uniform on the rectangle. At a zero, $x,w$ are
bounded and nonnegative and $x_jw_j\to0$ uniformly. Thus any limiting
solution satisfies $Z=Ax+Cw$ with complementary nonnegative vectors.
These are exactly (2) off the finite union of hyperplanes on which a
component of a candidate vanishes. This exceptional set has Gaussian
probability zero.

To check both existence and uniqueness, restrict $Z_n$ to a compact
set bounded away from those hyperplanes, losing arbitrarily little
probability. Choose the rectangle large enough to contain the positive
candidate coordinates strictly inside its upper bounds. All sample
zeros must lie close to one of the retained patterns by compactness
and (10). Near a given candidate use coordinates $(x_S,w_R)$, with
$u_S=-\sqrt n x_S$ and $u_R=\log(w_R/n^{3/2})$. On fixed small
balls bounded away from zero, (10) and (11) give uniform $C^1$
approximation of $\sqrt n G$ by the affine map with constant term
$Z_n$ and columns $-A_{:S},-C\,\mathrm{Id}_{:R}$. Its derivative is
invertible since $A_{SS}>0$. Multiplying the score by the inverse
derivative and subtracting from the identity yields a contraction into
the ball with high probability. There is exactly one zero there.
By (11) the $R$ block is negative of order $n^{-1/2}$ and its Schur
complement on $S$ is $A_{SS}/n+o_p(1/n)$, positive definite.
Combined with (5) this proves the inertia statement.

Finally $nt_j=o_p(1)$ on every branch, so $-n h_j$ has the limit
of $n m_j$ at unit edges. Equation (9) gives the other regular limits.
Taking the truncation probabilities to zero proves the joint result.
Roots can be selected measurably, for instance by isolating simple
zeros in rational boxes strictly inside the feasible set, testing for
a zero by the infimum of the continuous score norm on a countable
dense subset of each closed box. Use shrinking boxes, labeling by the
nearest retained pattern in $(x,w)$ with deterministic tie breaking
and an arbitrary fallback off the classification event.

## Generalized beta with a free upper endpoint

For [generalized beta](../../../univariateML-cpp/include/cppunivariate/distributions/genbeta/README.md)
write $p,q,a,b$ for shape1, shape2, shape3 and scale. Take $q_0=1$,
$q,b$ free and **at least one of** $p,a$ held. This covers exactly
the three open unit masks. Put $Y_i=\log(b_0/X_i)$,
$h=\log(b/b_0)$, $m=\min Y_i$, $t=m+h$ and $\delta=q-1$.
The true $Y_i$ are exponential of rate $c=p_0a_0$.
Up to a parameter-independent term,
$$
 L=n\log(a/B(p,q))-pa\sum_i(Y_i+h)
        +\delta\sum_i\log(1-\exp(-a(Y_i+h))). \tag{12}
$$
The same **one-unit** theorem holds with $C$ replaced by $c$, using
the fixed-endpoint information of the free shapes and $P$ selecting
$q$. In particular the nearby peak and saddle occur together with
limiting probability $1/2$. The limits for $-n h$ and the peak gap
$n^{3/2}t$ in physical units acquire the factor $b_0$ for
$n(b_0-\hat b)$ and $n^{3/2}(\hat b-X_{(n)})$ respectively.

To verify the transfer, put $f_a(y)=\log(1-e^{-ay})$. Then
$f_a(y)-\log y$ is smooth at zero, and
$y f_a'(y)=ay/(e^{ay}-1)$ lies in $(0,1]$. The latter and its
$a$ and log-distance derivatives are bounded uniformly on compact
positive $a$ intervals, with its log-distance derivative $O(y)$
at zero. These facts follow from the removable singularity and
exponential decay. The first three $a$ derivatives of $f_a$ are
bounded with bounded log-distance derivatives. The score for $q$
has a logarithmic singularity and the other possible free shape
score is a nonconstant affine function of $Y$ at truth. Hence the
information is positive definite, with the ordinary identity by
exponential tails and integrable power-log bounds at zero.
The excluded all-free slice aliases $p$ and $a$ through $pa$.

The fixed-$u$ shape Hessian satisfies (5) by the compact LLN and the
same spacing estimate as in step 3. Its singular contact term is
linear in $\delta$, and the smooth shift $-npa h$ changes scores and
Hessians by $O(n|h|)$. The endpoint equation is
$\delta\sum_i f_a'(Y_i+h)=npa$.
The bound $f_a'(y)\le1/y$ gives exactly the localization of step 3,
including the sign of $\delta$. Equation (9) follows as before with no
fast block. In $G$ the contact factor is $t f_a'(t)=1+O(t)$.
Off contact the sum of $t f_a'$ and its absolute log-clearance and
$a$ derivatives are bounded by a constant times $J$ using the bounds
above. The negative term is $-npa t$. Thus (10)–(11) apply verbatim
with $c$ and the one-dimensional count follows. A subunit $q$ gives
unbounded likelihood at contact.

## Coverage and limits of the claims

* The unit rows are the three generalized beta masks holding `shape1`,
  `shape3` or both, four nonstandard beta masks with one endpoint
  moving and its shape free, and four masks with both endpoints moving
  (any subset of shapes held).
* The same proof covers the eight nonstandard beta rows with both
  endpoints moving and a critical or fractional edge. Apply the rules
  coordinate by coordinate, with subunit cases handled first and
  unit cases next. The proof includes two fractional edges, two
  critical edges and mixed pairs. It gives the global fit for the
  three two-endpoint rows with both shapes held at least one.
* No statement upgrades a free-shape spike to global attainment or
  certifies a floating-point fit. At a forced contact the theorem
  concerns the likelihood convention allowing equality for a held
  unit shape. Under a strict support convention use its closure.

## A reusable profile result and the heights of the saddles

Steps 4–5 isolate a sufficient condition for other models. Suppose
all nearby stationary points are tight in rectangles of the above form
and all nearby nuisance stationary points lie on a single smooth
interior profile with negative definite nuisance Hessian. Assume this
profile exists throughout each such rectangle and stays in the local
neighborhood with high probability. Suppose its gradient satisfies (10)–(11) uniformly,
allowing a fixed positive coefficient $C_j$ in each coordinate, any
positive definite $A$, and a limiting $Z$ giving zero mass to the
candidate hyperplanes. Then the count, locations in $(x,w)$ and inertia
in (2) hold in any fixed finite dimension. Indeed the proof in step 5
uses just these conditions, with $C_j$ replacing $C$ in each column.
These are assumptions to check for a new family. They do not follow
from the edge exponent alone.

The same proof allows a sum of powers in the gradient loss.
Specifically replace $C_jw_j$ in (10) by
$$
 Q_{nj}(u_j)=\sum_l a_{jl} n^{b_{jl}} e^{d_{jl}u_j},
 \qquad a_{jl},b_{jl},d_{jl}>0
$$
with finitely many fixed terms, and the corresponding negative diagonal
in (11) by $-(1+o_p(1))Q'_{nj}/\sqrt n$. Assume localization and the
profile bounds on rectangles up to $\log(K n^{-r_j})$, with
$r_j=\max_l b_{jl}/d_{jl}$. Use $w_j=n^{r_j}t_j$. The loss on the
polynomial branch tends in $C^1$ on compact positive $w_j$ intervals to
$F_j(w_j)=\sum_{b_{jl}/d_{jl}=r_j} a_{jl}w_j^{d_{jl}}$. On the
exponential branch it and its derivatives are exponentially small
away from $x_j=0$. Solve (2) by applying $F_j^{-1}$ to the residual
instead of dividing by $C_j$. The same strict inequalities determine
the count. For the contraction use the derivative at the limiting
candidate, shrinking the ball so its variation is small. Each
$F'_j$ is strictly positive there. This includes the two leading
losses $cn^{3/2}t$ and $K_0 n^{1/2}t^g$ in the Pareto calculation.
For Pareto the varying power stays bounded away from zero with high
probability. In the exponential range the explicit mixed derivatives
and Schur complement in [equation (10) of the Pareto proof](2026-12-13-pareto-unit.md#3-a-single-smooth-nuisance-profile)
control the Hessian as well. For a general varying power, verify the
gradient and Hessian bounds separately. A lower bound on the power
alone does not control its derivatives.

For a nonempty $S$, suppose joint retention of the peak and $S$
has positive limiting probability. Conditional on their joint retention,
twice the log likelihood difference between the peak and the saddle
converges jointly with the other variables to
$$
 Z_S^T A_{SS}^{-1} Z_S .
$$
To see this put $x=-u/\sqrt n$. The gradient of the profile in $x$
is $-Z_n+Ax+(C_j w_j)_j+o_p(1)$ by (10). Integrate on the segment
from peak to saddle. For each coordinate the integral of $w_j$ against
$dx_j$ is the difference of the endpoint $w_j$ values divided by
$-\sqrt n$, hence negligible. In the power extension integrate each
term of $Q_{nj}$ separately, dividing its endpoint difference by
$-d_{jl}\sqrt n$. The other terms integrate to the difference
of $-Z_n^Tx+x^TAx/2$ evaluated at $0$ and at the candidate in (2),
up to $o_p(1)$. This gives the formula with the stated sign.

For both exponential clearances in the uniform example the limit is
$\chi^2_2$ conditional on that four-point event. The inequalities only
restrict the direction of the whitened Gaussian, independently of its
radius. For a single exponential clearance in the two-edge model the
limit is $\chi^2_1$ conditional on **that branch existing**, since
$Z_i$ is independent of $Z_j-\rho Z_i$ and its sign is independent
of its square. Conditioning further on a specific total count can change
the latter law.

## Numerical diagnostics

Run the [seeded checks](2026-12-13-beta-edges-check.py) from the repository root.

```sh
OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 nice -n 10 python3 dev/research/evaluations/2026-12-13-beta-edges-check.py
```

* Among 500,000 simulated limiting Gaussian draws the frequencies of
  zero, two and four candidates were 0.638634, 0.222322 and 0.139044.
  These frequencies check the cone probabilities only.
* In uniform samples of size 65,536 use the two endpoint scores to
  eliminate the two shapes exactly. For
  $b_j=1+\sum_i't_j/(d_{ij}+t_j)$ and $k'_j=nt_j/(Wb_j)$, (7)
  gives $\delta_j=k'_j/(1-\sum k'_i)$. The two remaining shape
  equations can be solved in log gaps even when $1+\delta_j$
  rounds to one. Samples 7 and 10 were selected with the stated seed
  and a margin from the decision boundaries. At the six numerical
  candidates below the scaled residual norms were below $10^{-8}$
  and the Schur complement had the predicted inertia.
* With shapes $(1.5,2)$ held, solve the two coupled endpoint equations
  and compare each endpoint with its fit holding the opposite endpoint
  at truth. In 96 replicates per size the median absolute differences
  after scaling by $n^{2/3}$ and $\sqrt{n\log n}$ were respectively
  0.00858 and 0.02679 at $n=1024$, then 0.00558 and 0.00986 at
  $n=16384$.
* With generalized beta $p=1,a=2$ held and $n=8192$, the exact
  conditional shape is $-n/\sum f_a(Y_i+h)$. The first seeded sample
  gave log clearances $-160.312$ and $-13.540$ with opposite profile
  score crossings.

| Uniform sample | Exponential edges | Left log gap | Right log gap | Positive Hessian directions |
|---:|---|---:|---:|---:|
| 7 | Neither | −16.73 | −15.59 | 0 |
| 7 | Left | −148.59 | −15.86 | 1 |
| 10 | Neither | −15.39 | −15.57 | 0 |
| 10 | Left | −416.68 | −16.73 | 1 |
| 10 | Right | −16.54 | −405.28 | 1 |
| 10 | Both | −272.54 | −239.68 | 2 |

The numerical searches start near predicted roots. They cannot exclude
additional roots or verify the asymptotic theorems. To reproduce the
Gaussian region plot with Matplotlib, run

```sh
python3 -c 'import runpy; runpy.run_path("dev/research/evaluations/2026-12-13-beta-edges-check.py")["plot_regions"]("beta-edges.png")'
```
