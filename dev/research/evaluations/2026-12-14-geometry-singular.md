# Hellinger geometry of skew-normal and skew-t near normality

Written proof, 14 December 2026. This pilot treats the full
[Azzalini skew-t](../../../univariateML-cpp/include/cppunivariate/distributions/st/README.md)
with all coefficients free near normality, including the
[skew-normal](../../../univariateML-cpp/include/cppunivariate/distributions/sn/README.md)
face. The [pointwise MLE proof](2026-12-14-st-normal.md) supplies
smoothness bounds and score calculations. The procedure below
inverts moment tests. It requires no maximizer and gives no guarantee
about a numerical fitting routine. No Lean formalization is claimed.

**Finding.** The model is locally Euclidean in Hellinger distance
up to a boundary. The reported slant has a nonlinear resolution
that changes along sequences of truths. A coordinate sufficient
for the MLE limit at one normal law can fail to measure distances
between nearby skew-t laws. A mixed slant and tail term repairs it.

## A two-point chart

Use $H^2(P,Q)=1-\int\sqrt{p q}=\|\sqrt p-\sqrt q\|_2^2/2$.
Choose units in which the fixed normal reference is $N(0,1)$.
Write $\xi,\omega,\alpha,\nu$ for location, scale, slant and degrees
of freedom. Put
$$
 b=\sqrt{2/\pi},\quad k=b(2b^2-1)>0,\quad
 d=\alpha/\sqrt{1+\alpha^2},\quad t=1/\nu\ge0,\quad
 m=\xi+b\omega d,\quad v=\log(\omega\sqrt{1-b^2d^2})+t .
$$
At $t=0$ take the skew-normal. Introduce
$$
 a=3b/4,\qquad c=3b/k,\qquad
 M=m+a e^v td,\qquad U=d^3+c td,\qquad q=(M,v,U,t).             \tag{1}
$$
For each $t\ge0$ the function $d\mapsto U$ is strictly increasing.
Its inverse is continuous jointly with $t$, since $|d|^3\le |U|$
and every convergent subsequence solves the unique limiting equation.
Thus a sufficiently small box intersected with $t\ge0$ is feasible.

**Theorem.** Uniformly for two distinct points $q,q'$ tending to zero,
with $\Delta q=q'-q$,
$$
 8H^2(P_q,P_{q'})=
 (\Delta M)^2+2(\Delta v)^2+\frac{k^2}{6}(\Delta U)^2+
 \frac32(\Delta t)^2+o(\|\Delta q\|^2).                         \tag{2}
$$
This holds even when the two points are much closer to one another
than to the reference law.

**Proof.** Write $S(m,v,d,t)$ for the square root density in
$L^2(dx)$. In these direct coordinates it is $C^4$ up to $t=0$,
also in $L^2((1+|x|^{12})\,dx)$. Indeed every derivative through
order four is bounded by the root density times a polynomial by
the [direct derivative estimates](2026-12-14-st-normal.md#smoothness-in-direct-coordinates).
After squaring, the Student envelope absorbs any required fixed powers
by decreasing the upper bound on $t$. Dominated convergence and
integration along coordinate segments give the claim.

Write $S_0=S(m,v,0,0)$, $z=e^{-v}(x-m)$ and use the probabilists'
Hermite polynomials $H_j$. For every nearby $m,v$ evaluate derivatives
at $d=t=0$. The [slant expansion](2026-12-14-st-normal.md#expansion-and-localization)
and [mixed coefficient](2026-12-14-st-normal.md#first-correction-to-the-face-score)
give
$$
 \begin{aligned}
 S_d=S_{dd}&=0,\quad B(m,v):=S_{ddd}/6=S_0 k H_3(z)/12,\\
 S_{0,m}&=S_0 e^{-v} H_1(z)/2,\quad S_{0,v}=S_0 H_2(z)/2,\quad
 S_t=S_0 H_4(z)/8,\\
 S_{dt}&=\tfrac12 S_0 b\{H_3(z)/2+3H_1(z)/4\}
        = cB(m,v)+a e^v S_{0,m}.
 \end{aligned}                                                  \tag{3}
$$
The identities transfer by the affine change $x=m+e^v z$ at fixed
$m,v$. The log coefficients convert to root coefficients with
factor $1/2$ since the first slant derivative vanishes there.

Set $R(M,v,d,t)=S(M-ae^vtd,v,d,t)$. The last term in (3)
cancels the change of location, leaving $R_{dt}=cB(M,v)$ at
$d=t=0$. Taylor expansion of $R_d$ first in $t$, then in $d$, gives
in the weighted norm
$$
 R_d=(3d^2+ct) B(M,v)+O(|d|^3+t|d|+t^2).                      \tag{4}
$$
At $(d,t)\ne(0,0)$ the map $F(q)=\sqrt{p_q}$ therefore satisfies
$$
 F_U=\frac{R_d}{3d^2+ct}=B(M,v)+O(|d|+t),\qquad
 F_t=R_t-cd F_U .
$$
Both extend continuously to the corner. At the corner the derivative
in $U$ follows from the cubic Taylor expansion on $t=0$. The right
derivative in $t$ follows by keeping $U=0$, hence $d=0$. The other
two derivatives are simply $R_M,R_v$. Thus $F$ is $C^1$ on the
half-box, with one-sided derivatives at its boundary. This argument
uses positivity of both coefficients in $3d^2+ct$.

At the origin the four columns of $DF$ are $\sqrt\phi/2$ times
$(H_1,H_2,kH_3/6,H_4/4)$. Integrating $DF$ along the segment between
the two points bounds the linearization error by $\|\Delta q\|$
times the supremum of $\|DF-DF(0)\|$ on that segment. Hermite
orthogonality gives (2). $\square$

## What the metric detects

* On the skew-normal face the centered signed cubic works. If the
  direct $\xi,\omega$ are held, the same slant perturbation at zero
  changes $m$ to first order. The slower slant rate requires nuisance
  compensation.
* At the corner $td=o(t)$ as $d\to0$ for positive $t$. For distances
  from the corner alone one can drop both mixed corrections. For two
  points with equal $m,v,t$ and slants $0,d$ with $0<d^2\ll t\to0$,
  the distance is of order $t|d|$. A signed cubic alone would predict
  $|d|^3$.
* The chart is bi-Lipschitz on a sufficiently small half-box by (2).
  The number of Hellinger balls of radius $\epsilon$ to cover a
  radius-$r$ ball in this box is comparable to $(r/\epsilon)^4$ for
  $0<\epsilon\le r$ sufficiently small, including at the corner.
  Use the Euclidean grid upper bound and a volume lower bound, since
  intersection with the box retains a fixed fraction of a small
  Euclidean ball. Restriction to the skew-normal face gives exponent
  three.
* For two local points, $|\Delta U|+|\Delta t|$ is comparable to
  $|\Delta t|+(d^2+t)|\Delta d|+|\Delta d|^3$. Indeed
  $d'^3-d^3=(d'-d)(d'^2+d'd+d^2)$, the quadratic factor is
  comparable to $d^2+(\Delta d)^2$, and $c d'\Delta t$ is absorbed
  by $|\Delta t|$. In particular root-$n$ resolution in this chart
  corresponds to slant resolution
  $$
    w_n(d,t)=\min\{n^{-1/6},\ n^{-1/2}/(d^2+t)\},               \tag{5}
  $$
  with second term infinite when $d=t=0$. The same order applies to
  $\alpha$ by bounded positive conversion derivatives near zero.

## A consequence for uniform inference

We give an explicit confidence construction with a fixed shape region
and unrestricted location and scale. It illustrates how a two-point
metric result controls the diameter of a set of distributions even
where the original parametrization loses rank.

Let $\mu,\sigma$ be the **actual** mean and SD of each candidate.
Write $Y=(X-\mu)/\sigma$ and $L(Y)=(H_1,H_2,H_3,H_4)^T(Y)$. Define
$$
 g(U,t)=E L(Y)=(0,0,\gamma,\kappa)^T,\qquad
 V(U,t)=\operatorname{Cov}(L(Y)),
$$
where $\gamma,\kappa$ are standardized skewness and excess kurtosis.
They depend only on shape by location-scale equivariance. On a
sufficiently small fixed rectangle $D=[-\eta,\eta]\times[0,\eta]$
in $(U,t)$, the last two entries of $g$ form a bi-Lipschitz map,
$V$ has eigenvalues bounded above and away from zero, and the
third absolute moment of $L$ is uniformly bounded.

To prove these assertions evaluate at $M=v=0$. The weighted $C^1$
result makes raw moments through order twelve continuously
differentiable by the product rule and Cauchy–Schwarz. Near the
reference, SD stays positive. At normality the derivatives of
standardized skewness and excess kurtosis are the derivatives of
the expectations of $H_3,H_4$ in fixed reference units, respectively.
Indeed the extra centering and scaling terms vanish since
$E_\phi H'_j=E_\phi[X H'_j]=0$ for $j=3,4$. By (3) in the new chart
the resulting Jacobian in $(U,t)$ is $\operatorname{diag}(k,6)$.
Use segment integration as for (2), covariance continuity from
$\operatorname{diag}(1,2,6,24)$, and the twelfth moment bound.

For $n$ iid data let $\overline L_P$ denote the sample mean of $L$
using candidate $P$ to center and scale the observations. Retain
all laws with shape in $D$ satisfying
$$
  n(\overline L_P-g)^T V^{-1}(\overline L_P-g)\le C.            \tag{6}
$$
Use exact candidate moments. At nominal error $0<\beta<1$, the
choice $C=\chi^2_{4,1-\beta}$ gives
$$
 \sup_{\mu\in\mathbb R,\ \sigma>0,\ (U,t)\in D}
 \left|P^n\{P\text{ retained}\}-(1-\beta)\right|\to0.
$$
Indeed under every sequence of true laws the centered, whitened
summands have identity covariance and uniformly bounded third
absolute moment. Apply the triangular array CLT and continuity of the
chi-square CDF. Failure of uniform convergence would give a sequence
contradicting this statement. Alternatively $C=4/\beta$ gives coverage
at least $1-\beta$ at every $n$ by Markov's inequality. Intersecting
the candidate domain with $t=0$ preserves these coverage claims for
skew-normal truths. Projections of the joint set inherit the lower
coverage guarantee.

**Size of the set.** Each retained candidate has all four moment
residuals $O(n^{-1/2})$ with a common deterministic constant. Thus
in its standardized units the empirical mean and SD are
$O(n^{-1/2})$ and $1+O(n^{-1/2})$, and empirical third and fourth
moments are bounded. Recentering and rescaling to the empirical mean
and SD changes the averages of $H_3,H_4$ by $O(n^{-1/2})$, by the
polynomial formulas. These new averages are the same for every
candidate. Hence the shape diameter in $(U,t)$ is $O(n^{-1/2})$
by the bi-Lipschitz bound. To recover the other coordinates, use
sample mean and SD as common units. Each candidate then has mean
$O(n^{-1/2})$ and SD $1+O(n^{-1/2})$. By (1) its mean and SD are
$M+e^v f(U,t)$ and $e^v s(U,t)$ for the $C^1$ reference functions
at $M=v=0$, with $f(0,0)=0$ and $s(0,0)=1$. Thus for sufficiently
small $D$ all candidates lie in the chart and the diameters in $M,v$
are also $O(n^{-1/2})$. By (2) so is the Hellinger diameter.
This argument applies for large $n$
whenever the set is nonempty. By (5) its slant diameter is at most a
constant times $w_n(d,t)$ at any retained point. At the true law, its
empirical moment residuals are uniformly $O_P(n^{-1/2})$ by the same
covariance bound. Repeating the comparison including truth shows
that the slant diameter divided by $w_n(d_{\rm true},t_{\rm true})$
is uniformly tight, taking zero diameter for an empty set.

**Lower bound.** For any sequence of truths in a smaller shape
rectangle and any uniformly honest slant set with limiting coverage
at least $1-\beta$ for $\beta<1/2$, a diameter of order (5) is
unavoidable with probability bounded away from zero. Normalize the
truth to $M=v=0$ by a common affine change of observation units
for each pair. Perturb $U$ by $h/\sqrt n$ for fixed small $h>0$,
holding the other three coordinates fixed. The slant separation is
comparable to (5) by the cubic identity, with constants depending
on $h$. By (2) the product total variation distance is bounded by
$\sqrt{2n}H(P,Q)\le C' h$. Here we used Cauchy–Schwarz for total
variation and multiplication of affinities for iid laws. The
probability under truth that the set covers both slants is at least
$1-2\beta-C'h-o(1)$, positive for sufficiently small $h$. This also
works within the skew-normal face.

## Limits of the pilot

The result guarantees order of diameter and joint coverage on a
sufficiently small shape region. The proof gives no numerical choice
of $\eta$. Inverting (6) requires candidate moments and can yield an
empty set. Sharp risk constants, likelihood-based inference along
drifting shapes, and extension to smaller degrees of freedom where
the needed moments fail are separate questions. The mixed-term
calculation suggests a general test for a proposed new coordinate.
Check the normalized derivative of the square root density for every
path of approach and bound its smallest singular value. A one-point
distance expansion alone cannot do this.
