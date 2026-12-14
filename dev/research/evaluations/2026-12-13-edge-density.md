# From moving support densities to likelihood branches

13 December 2026 · Written theorem. The aim is to check a density,
then deduce the localization, profile and branch count. No consistency
or rate assumption on an estimator is required. This gives a sufficient
condition for the [complementary branch theorem](2026-12-13-beta-edges.md#a-reusable-profile-result-and-the-heights-of-the-saddles)
and [counting results](2026-12-13-edge-counts.md).
It covers sharp moving edges. A model that leaks probability past a
limiting edge requires a different comparison.

## Density conditions

Work in fixed units with $d\ge1$ moving faces. One observation $X$ has
known gap functions $Y_j(X)$ at the reference parameter. The admissible
support, apart from fixed constraints, is $Y_j+h_j>0$ for every $j$.
Thus positive $h_j$ expands the support. Assume these displacements
are free in an open neighborhood of zero. On that support take the
following log density with respect to a common measure,
$$
 \ell_{\theta,h}(X)=b_{\theta,h}(X)
 +\sum_{j=1}^d\{\delta_j\log(Y_j+h_j)-H_{j,\theta}(Y_j+h_j)\}.
 \tag{1}
$$
Here $\theta=(\delta,\eta)$ ranges over a finite-dimensional open set,
$P\theta=\delta$, and the reference point is $(\theta_0,0)$ with
$\delta_0=0$. A fixed smooth chart is allowed. Shapes, normalizers,
dependence and other smooth terms can enter $b$. Write $E_0$ for
reference expectation. Assume the following on a small compact parameter
box, shrinking it when necessary.

1. **Edge mass.** Under the reference law, each $Y_j$ is continuous
   with a density tending to $c_j\in(0,\infty)$ at zero. For $j\ne k$,
   $P_0(Y_j\le t,Y_k\le t)=o(t)$. This excludes coincident edges.
2. **Smooth part.** On reference data, $b$ is twice continuously
   differentiable on feasible points. Its derivatives of orders one
   and two have a common $P_0$-integrable envelope over feasible points
   of the box, including arbitrarily small gaps. Uniform continuity up
   to a boundary is unnecessary.
3. **Single-gap terms.** Each $H=H_{j,\theta}$ is twice continuously
   differentiable at positive gaps, with $H(0)=0$ by continuous extension.
   For some $0<a<1$, uniformly for $y>0$,
   $$
   |H'(y)|+y|H''(y)|+\|\nabla_\theta H'(y)\|\le L(1+y^{a-1}).
   \tag{2}
   $$
   Primes here mean spatial derivatives. The first two parameter
   derivatives of $H(Y_j+h_j)$ have an integrable common envelope
   over feasible shifts and are uniformly bounded at small gaps. Take
   $H=B=0$ if the smooth part suffices.
   Otherwise put $B_\theta(t)=tH'_\theta(t)$ and require, uniformly
   as $t\downarrow0$,
   $$
   B_\theta(t)=(k(\theta)+o(1))t^{g(\theta)},\quad
   tB'_\theta(t)=(g(\theta)k(\theta)+o(1))t^{g(\theta)}. \tag{3}
   $$
   Here $k$ is continuous and positive and $g$ positive and locally
   Lipschitz. Use $k_j,g_j$ for the reference values. A spatially
   smooth term of either sign can always be assigned to $b$ if it
   satisfies condition 2. A singular term with reversed sign is
   discussed [separately](2026-12-13-rising-cusp.md).
4. **Fixed-support information.** At $h=0$ assume the score $s$ in
   $\theta$ is centered with finite positive definite covariance $I$
   and $E_0\ell_{\theta\theta}=-I$ at truth. These follow, for example,
   from fixed-support differentiation twice under the integral and
   linear independence of the centered scores.
5. **Inward loss.** Check the finite one-observation quantities
   $$
   \lambda_j=E_0[H'_{j,\theta_0}(Y_j)-b_{h_j}(\theta_0,0;X)]>0. \tag{4}
   $$
   Frequently $\lambda_j=c_j$. For example differentiate normalization
   under a single outward displacement. If the newly added layer has
   mass $c_j h_j+o(h_j)$ and the integral on the original support
   differentiates under the sign of integration, its derivative is
   $-c_j$. Checking (4) directly avoids any moving-domain interchange.

These conditions are sufficient, with no assumption about numerical
optimization or a compact global parameter space. In a scalar interval
there are at most two distinct endpoint faces. Higher $d$ is useful
for vector data. For instance a rectangular law tilted by a bounded
smooth interaction can use (1) with the interaction in $b$.

## Conclusion

For an iid sample of size $n$ put $m_j=\min_iY_{ij}$,
$t_j=m_j+h_j$, $u_j=\log t_j$, and
$$
 V_n=I^{-1}n^{-1/2}\sum_i s(X_i),\qquad Z_n=PV_n,\qquad
 A=PI^{-1}P^T.
$$
For an edge with $H=0$ put $r_j=3/2$ and $F_j(w)=\lambda_j w$.
Otherwise put
$$
 r_j=\max(3/2,1/(2g_j)),\quad
 F_j(w)=
 1_{\{g_j\ge1/3\}}\lambda_j w+
 1_{\{g_j\le1/3\}} k_j w^{g_j}.
$$
Thus at equality both terms remain.

With probability tending to one, in any sufficiently small fixed
open ball about truth the finite smooth stationary points are in
one-to-one correspondence with the following strictly complementary
solutions at $z=Z_n$,
$$
 z=Ax+y,\qquad x,y\ge0,\qquad x_j y_j=0,\qquad x_j+y_j>0 .
 \tag{5}
$$
On each retained branch, jointly,
$$
 \sqrt n(\hat\theta-\theta_0)=V_n-I^{-1}P^Tx+o_p(1),\quad
 -u_j/\sqrt n=x_j+o_p(1),\quad n^{r_j}t_j=F_j^{-1}(y_j)+o_p(1).
 \tag{6}
$$
The number of positive Hessian directions is $|\{j:x_j>0\}|$.
Only $x=0$ gives a maximum. It exists nearby asymptotically on
$Z_n>0$ componentwise. At unit truth the limiting law uses
$V\sim N(0,I^{-1})$ and $Z=PV$, conditioning on the retained pattern
when reporting a particular branch. The limits of $-n\hat h_j$ are
independent exponentials of rates $c_j$, common across the branches
and independent of $V$. These are local assertions. In particular
a free shape can create infinite likelihood at contact in the usual
continuous-density convention.


## Proof

### Sample controls

Write $L$ for the sum of (1) in $(\theta,u)$ coordinates. The joint
CLT for $V_n$ and the extreme limits follow by inserting
$1_{\{Y_j>b_j/n\ \forall j\}}$ into the one-observation characteristic
function of the scaled score and taking its $n$th power. The removed
probability is $\sum c_j b_j/n+o(1/n)$ for $b_j\ge0$ by condition 1.
Replacing the exponential by one on the removed set costs $o(1/n)$
by Cauchy–Schwarz and absolute continuity of the second moment integral.
This proves independence without independence of the coordinates.

Suppress $j$ temporarily. Let $d_{ij}=Y_{ij}-m_j$, written $d_i$ on this edge. Use a prime to omit
the unique zero. For $0<b<1$,
$$
 n^{-1}\sum_i' d_i^{-b}\to_p E_0Y^{-b}. \tag{7}
$$
Given $m$, the other unordered $Y$ values follow the iid law conditional
on exceeding $m$. For small $m$ this gives a uniformly bounded density
of $d$ near zero. Truncation below $\epsilon$ therefore costs
$O(\epsilon^{1-b})$ in conditional mean. Apply the conditional LLN
to the bounded truncation and use $m\to_p0$. In particular with
$b=3/4$ we have $\sum'1/d_i=O_p(n^{4/3})$ and
$$
 \sum_i'\left|\log(d_i+t)-\log Y_i\right|
 \le C(m^b+t^b)\sum_i' d_i^{-b}. \tag{8}
$$
Use $\log(1+v)\le C v^b$ for both shifts from $d_i$.

Here and below the convergence of empirical means to reference
quantities uniformly near truth means that for any fixed tolerance
one can choose a sufficiently small fixed box, then meet the tolerance
with probability tending to one. On shrinking boxes the errors are
$o_p(1)$. For envelope-dominated terms this follows by bounding the
oscillation around truth by the empirical mean of its pointwise supremum
over feasible parameters, then using the LLN and dominated convergence.
For each fixed reference observation all its gaps are strictly positive
almost surely. The same argument applies to retained $H'$ terms by
first truncating at $Y>\epsilon$. For the small gaps use (2), (7)
and the same conditional truncation proof with $b=1-a$, since
$d_i+t\ge d_i$. These bounds also give
$$
 \frac1n\sum_i' t |H''_\theta(d_i+t)|=o_p(1),\qquad
 \frac1n\sum_i'\|\nabla_\theta H'_\theta(d_i+t)\|=O_p(1)
 \tag{9}
$$
on shrinking boxes. For the first bound use $t/(d_i+t)\le1$ near
zero and convergence to zero away from it. The finitely many marginal
arguments hold simultaneously by a union bound.

### No stationary points at unexamined rates

By conditions 2–4, the nuisance Hessian on a small fixed box satisfies
$-C n\,\mathrm{Id}\preceq L_{\theta\theta}\preceq -c n\,\mathrm{Id}$
with high probability, for deterministic $C,c>0$. The singular term
is linear in $\theta$ even when several clearances are tiny.
Put
$$
 D_j(\theta,h)=n^{-1}\left(\sum_i' H'_{j,\theta}(Y_{ij}+h_j)
                       -\sum_i b_{h_j}(\theta,h;X_i)\right).
$$
By (4) and the sample controls $D_j$ is bounded below by
$\lambda_j/2$ throughout a small box with high probability. The
stationary equation at face $j$ is exactly
$$
 \delta_j\left(t_j^{-1}+\sum_i'(d_{ij}+t_j)^{-1}\right)
 = nD_j+H'_{j,\theta}(t_j). \tag{10}
$$
The last term is nonnegative by (3) or identically zero. Hence
$\delta_j>0$ at every such root.

With $T=\max t_j$, the score at $\theta_0$ for these same shifts is
$$
 L_\theta(\theta_0,u)=P^Tu+\sqrt n S_n
       +O_p(\log n+n\max_j m_j^b)+O(nT^b),\qquad
 S_n=n^{-1/2}\sum_i s(X_i). \tag{11}
$$
For the log terms apply (8) and $|\log m_j|=O_p(\log n)$.
The change in the $b_{\theta,h}$ score costs $O_p(n\|h\|)$ by its
mixed derivative envelope. For each retained $H$ score the mean
value bound costs $O_p(n(m_j+t_j))$ by (2) and (7), including the
whole segment of the shift. The smooth contact score is bounded.
Constants on the $T^b$ terms can be chosen deterministic with high
probability.

Take the inner product with $\theta-\theta_0$ at a root. The term
$\delta^Tu$ is nonpositive since $T<1$. Strong concavity gives
$\|\theta-\theta_0\|\le O_p(n^{-1/2})+O(T^b)$ uniformly. If $T\ge1/n$,
the parentheses in (10) at a largest clearance divided by $n$ are
bounded by $1+C T^{b-1}$, since
$(d+T)^{-1}\le d^{-b}T^{b-1}$. The normalized left side is then at
most $O_p(n^{1/2-b})+C' T^{2b-1}$, contradicting the lower bound
on a sufficiently small box. Thus uniformly at all roots
$T<1/n$ with high probability and $\theta-\theta_0=O_p(n^{-1/2})$.

Multiplying (10) by $t_j$ and absorbing
$\delta_j\sum'1/d_{ij}=O_p(n^{4/3-1/2})=o_p(n)$ into $nD_j$ yields
$$
 nt_j+B_{j,\theta}(t_j)=O_p(n^{-1/2}).
$$
In particular $t_j=O_p(n^{-3/2})$. If (3) applies we also have
$t_j=O_p(n^{-1/(2g_j)})$ by the positive coefficient bound and
$|g(\theta)-g_j|\log n=o_p(1)$, taking the power of the upper bound
rather than assuming $|\log t_j|=O_p(\log n)$. By (11), the Hessian
bound and the nuisance equation, $\|u\|=O_p(\sqrt n)$.
These bounds hold simultaneously for all nearby stationary points.
They also cover outward moves $h_j>0$.

### The profile and its derivatives

Fix large $D,K$. Work on
$-D\sqrt n\le u_j\le\log(K n^{-r_j})$. The probability of missing
a nearby root can be made arbitrarily small by increasing these
constants. By (11) the score is uniformly $O_p(\sqrt n)$ there.
The quadratic loss from the Hessian bound gives an interior maximum
on the fixed nuisance ball, unique and uniformly $O_p(n^{-1/2})$ from
truth. Write it as $\theta(u)$. By the implicit function theorem the
profile is smooth to the required order. Uniform Hessian convergence
on shrinking boxes and (11) give
$$
 \sqrt n(\theta(u)-\theta_0)
 =V_n+I^{-1}P^Tu/\sqrt n+o_p(1).
$$

For $G=L_u(\theta(u),u)$ write
$J_j=\sum_i't_j/(d_{ij}+t_j)=O_p(t_j n^{4/3})$. We have exactly
$$
 G_j=\delta_j(1+J_j)-nt_jD_j-B_{j,\theta}(t_j).
$$
Here $\delta_j J_j=o_p(nt_j)$, also for the partial derivative of
$J_j$ in $u_j$ multiplied by $\delta_j$. Moreover $L_{u\theta}=P+o_p(1)$
by (2), (9), $nt_j=o(1)$ and the envelope for $b$. The direct
$u$ Hessian has off-diagonals $O_p(nt_jt_k)=o_p(1/n)$ from the mixed
derivatives of $b$. Its diagonal is
$-(\lambda_j+o_p(1))nt_j-t_j B'_{j,\theta}(t_j)$ by (9).
All estimates are uniform on the rectangle.

Set $x=-u/\sqrt n$ and
$Q_{nj}=\sqrt n(\lambda_j nt_j+k_j t_j^{g_j})$, omitting the power
term when $H=0$. Uniformly,
$$
 \sqrt n G=Z_n-Ax-Q_n+o_p(1),\qquad
 G'=\frac{A+o_p(1)}{n}
 -\operatorname{diag}\left((1+o_p(1))\frac{\partial_{u_j}Q_{nj}}{\sqrt n}\right).
 \tag{12}
$$
For the second identity use the Schur complement
$L_{uu}-L_{u\theta}L_{\theta\theta}^{-1}L_{\theta u}$.
For a varying power split at $t_j=n^{-M}$ with fixed $M$ so large
that $M\inf g(\theta)>1$ and $M>r_j$. Below the split (3) gives
$o(1/n)$ for both contact terms. Above it the exponent perturbation
times $|\log t_j|$ is $o_p(1)$, proving the relative approximation.

Equation (12) is the [power version of the profile criterion](2026-12-13-beta-edges.md#a-reusable-profile-result-and-the-heights-of-the-saddles).
In particular $x_j n^{r_j}t_j\to0$ uniformly. On positive polynomial
coordinates the loss tends in $C^1$ to $F_j$ and on positive $x_j$
it vanishes with its derivatives. The support tests are nonsingular
off finitely many Gaussian null hyperplanes. The contraction and
Schur arguments of [step 5](2026-12-13-beta-edges.md#5-count-all-remaining-roots)
give one root per passing test, its inertia and exclusion of other
roots. Together with $nt_j=o_p(1)$ this proves (5)–(6). $\square$

## Applications

**Pareto.** All 18 masks of the [Pareto theorem](2026-12-13-pareto-unit.md)
use $h=\mu_0-\mu$, $b=A(\theta)$ and
$H=(p+q)\log(1+(y/s)^\gamma)$. Then
$B=(p+q)\gamma y^\gamma/(s^\gamma+y^\gamma)$ gives (3) with
$g=\gamma$ and $k=(p+q)\gamma s^{-\gamma}$. Choose $a$ in (2)
strictly below both one and the minimum $\gamma$ on the box to
absorb the log from differentiation. At infinity the spatial
derivatives in (2) are bounded and parameter derivatives grow at
most quadratically in $\log y$, integrable by the power tail.
Integration of $-f_0'$ gives $\lambda=c=f_0(0+)$. The fixed-support
rank check is in the Pareto proof. Thus the varying power in (3)
matters even for an ordinary univariate fit.

**Beta.** In the [normalized interval](2026-12-13-beta-edges.md)
use $H=0$, $\delta_j=p_j-1$ on the moving sides, and
$b=-\log B(p_1,p_2)-(p_1+p_2-1)\log W$ plus any fixed-end log
term. This applies directly when all moving sides have free unit
exponents. Fixed endpoints can have arbitrary positive shapes.
Their log terms have all moments. The two log scores are linearly
independent modulo constants by their different singularities.
At each moving side $\lambda_j=p_{10}+p_{20}-1=c_j$.
The separate beta proof also handles forced contacts and mixed
moving edges with exponents above one. Those extra moving edges do
not automatically satisfy the smooth envelope in condition 2.

For the three [generalized beta masks](2026-12-13-beta-edges.md#generalized-beta-with-a-free-upper-endpoint)
with $q_0=1$, free $q,b$ and at least one of $p,a$ held, set
$Y=\log(b_0/X)$, $h=\log(b/b_0)$ and $\delta=q-1$. Use $H=0$.
Writing $y=Y+h$, the smooth term up to data constants is
$$
 \log(a/B(p,q))-pa y+\delta\log((1-e^{-ay})/y).
$$
The quotient extends smoothly and positively through zero. At infinity
the derivatives are bounded by $C(1+Y)$ under the exponential reference
law. The log singularity of the $q$ score separates it from the
possible affine score in $Y$, and $\lambda=c=p_0a_0$.

**Dependent edges.** On $\prod_j[-h_j,1]$ take the density proportional
to $\exp(\kappa\prod_j X_j)\prod_j(X_j+h_j)^{\delta_j}$ with fixed
real $\kappa$. At $\delta=0$ the density is bounded above and below
and the mass of two simultaneous strips is $O(t^2)$. The substitution
$X_j=(1+h_j)v_j-h_j$ bounds the first two derivatives of the normalizing
integral by integrals of powers of $v_j$ with exponents above $-1$
times polynomials in the logs. Thus $H=0$ works. Log scores have full
rank on the open cube, and differentiating the normalization at
$\delta=0$ gives $\lambda_j=c_j$ by a single face integral.
This supplies examples in every dimension with no independence
assumption on the observed gaps.

## A numerical check away from the original families

For $y=X-\mu>0$ fit $\delta,\mu$ with fixed $0<g\le1$ and density
$$
 f_\delta(y)=\frac{g}{\Gamma((1+\delta)/g)}y^\delta e^{-y^g}.
$$
Here $H=y^g$, $k=g$, $\lambda=c=g/\Gamma(1/g)$ and
$I=\psi_1(1/g)/g^2$, by the gamma law of $Y^g$ at truth.
The envelopes follow from (2) with $a<g$, and the normalizer
is smooth for $\delta>-1$. The two signs of the contact term can
be compared with the [rising cusp](2026-12-13-rising-cusp.md),
where $k<0$ for the singular contribution and (3) fails.

Run `python3 dev/research/evaluations/2026-12-13-edge-density-check.py`
with NumPy and SciPy. The [script](2026-12-13-edge-density-check.py)
profiles the exact sample shape score in log clearance. It searches
for two sign changes without consulting the Gaussian score. A missed
bracket is inconclusive. The last three columns are median absolute
errors on witnessed pairs for $F(n^r\hat t)-Z_n$,
$-\log\tilde t/\sqrt n-S_n$ and $\sqrt n\hat\delta-Z_n$, respectively.
Here $S_n=IZ_n$ and a tilde denotes the saddle.

| $g$ | $n$ | draws | $Z_n>0$ | pairs | sign mismatches | peak gap | saddle | shape |
|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| 1/4 | 1024 | 512 | 261 | 179 | 82 | .09931 | .09785 | .08515 |
| 1/4 | 16384 | 256 | 123 | 108 | 15 | .03239 | .03493 | .02835 |
| 1/4 | 131072 | 64 | 32 | 31 | 1 | .01273 | .01722 | .01115 |
| 1/3 | 1024 | 512 | 243 | 187 | 56 | .07216 | .11613 | .07837 |
| 1/3 | 16384 | 256 | 128 | 112 | 16 | .02892 | .04000 | .02751 |
| 1/3 | 131072 | 64 | 29 | 28 | 1 | .01275 | .01839 | .01066 |
| 1 | 1024 | 512 | 249 | 173 | 76 | .15722 | .15989 | .14251 |
| 1 | 16384 | 256 | 144 | 130 | 14 | .05591 | .05060 | .05851 |
| 1 | 131072 | 64 | 30 | 30 | 0 | .02352 | .02067 | .02511 |

Seed 20261213. All witnessed pairs passed the score residual and
opposite curvature checks. Extremely small positive saddle exponents
can round to zero in the shape chart. These diagnostics illustrate
the rate transitions and the finite-sample difficulty near zero score.
