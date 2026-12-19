# The gamma limit of generalized beta with a fixed upper endpoint

Written proof, 13 December 2026. Use the
[generalized beta of the first kind](../../../univariateML-cpp/include/cppunivariate/distributions/genbeta/README.md)
with known endpoint $b>0$, lower shape $p$ and power $a$ both free.
Write $Y=\log(b/X)$ and $\lambda=pa$. Take iid observations with
$Y\sim\operatorname{Gamma}(q_0,\lambda_0)$ in **rate** convention.

For $q_0\ne1$, whether the upper shape $q$ is held at $q_0$ or
estimated, the global fit selects the gamma face with limiting
probability **one half**. On the other half the fitted power is of
order $n^{-1/4}$, and $p$ grows at the reciprocal rate. A comparison
of two sample statistics identifies the winning case with probability
tending to one. For $q$ held at one every positive power can attain
the same maximum, as detailed below. Estimating $q$ at truth one
is a different problem and is outside this result.

The [joint Lean law](../asymptotics-coverage/written.md#generalized-beta-at-gamma-truth)
covers both masks for $q_0\ne1$ on iid log distances. It includes global
maximization with probability tending to one, the exact decision via the
efficient score, twice the gain over gamma and the conditional lower shape.
The fitted sample comparison and uniqueness arguments below remain written.
Earlier Lean results give the [kernel identity](../../lean/Asymptotics/Families/GenBetaGammaFaceChart.lean)
and the [held-unit product limit](../../lean/Asymptotics/Families/GenBetaUnitShapeLimit.lean).

## Decision and joint law for $q_0\ne1$

Use exact global maximization in the closure. A gamma fit at $a=0$
represents $p\to\infty$, $pa\to\lambda$. The normalizing Jacobian
$1/X$ is common to every candidate. Write $(\widetilde q,\widetilde r)$
for the gamma maximum on the $Y_i$ under the same holds. Thus
$\widetilde r=\widetilde q/\bar Y$. When free, $\widetilde q$ solves
$$
 \log\widetilde q-\psi(\widetilde q)
       =\log\bar Y-\overline{\log Y},
$$
where $\psi$ and $\psi_1$ denote digamma and trigamma. Define the
squared empirical coefficient of variation with divisor $n$ by
$C_n^2=\overline{Y^2}/\bar Y^2-1$.

**Decision.** With probability tending to one the maximizing law
is unique and satisfies
$$
 \text{ordinary finite fit}\quad\Longleftrightarrow\quad
 (\widetilde q-1)(C_n^2-1/\widetilde q)>0.                     \tag{1}
$$
Otherwise on that event the gamma fit wins strictly against every
ordinary fit, and the ordinary likelihood supremum is unattained.
In particular when $q_0<1$ the sign of the dispersion comparison
is reversed. This asymptotic statement leaves open the certification of an
individual finite-sample fit.

**Law.** Use coordinates
$$
 r=\lambda+(q-1)a/2,\qquad u=a^2,\qquad
 \theta=(\nu,u),\qquad \nu=(r,q).
$$
Delete the $q$ entry from $\nu$ if held. At truth $r_0=\lambda_0$,
$u_0=0$. Put $d=\dim\nu$, $\kappa=(q_0-1)/24$ and use the scores
$$
 S_r=q_0/r_0-Y,\quad S_q=\log(r_0Y)-\psi(q_0),\quad
 S_u=\kappa\{Y^2-q_0(q_0+1)/r_0^2\}.                         \tag{2}
$$
Let $I=E_0 SS^T$, with the indicated deletion, and set
$$
 H=I_{\nu\nu},\quad b_*=H^{-1} I_{\nu u},\qquad
 S_*=S_u-b_*^TS_\nu,\qquad J=E_0 S_*^2>0 .
$$
For independent $G\sim N(0,H^{-1})$ and $Z\sim N(0,1)$ define
$U=Z_+/\sqrt J$, where $Z_+=\max(Z,0)$.

Let $L_{\max},L_\Gamma,L_0$ denote total log likelihoods at the
global maximum, the best gamma and truth. For any measurable
maximizing choice, with arbitrary fallback on exceptions of
vanishing probability, we have jointly
$$
 \begin{aligned}
 \sqrt n(\widetilde\nu-\nu_0)&\Rightarrow G,\\
 \sqrt n(\widehat\nu-\nu_0)&\Rightarrow G-b_*U,\qquad
 \sqrt n\,\hat u\Rightarrow U,\\
 \mathbf1_{\{\hat a>0\}}&\Rightarrow\mathbf1_{\{Z>0\}},\qquad
 2(L_{\max}-L_\Gamma)\Rightarrow Z_+^2,\\
 2(L_{\max}-L_0)&\Rightarrow G^T H G+Z_+^2 .
 \end{aligned}                                                \tag{3}
$$
Thus twice the gain over gamma has equal weights on zero and
$\chi^2_1$, and twice the gain over truth has equal weights on
$\chi^2_d$ and $\chi^2_{d+1}$.

In the physical coefficients, with $\hat\lambda=\widehat{pa}$
interpreted by the gamma rate at the face,
$$
 n^{1/4}(\hat a,\hat\lambda-\lambda_0)
 \ \Rightarrow\ (\sqrt U,-(q_0-1)\sqrt U/2).                  \tag{4}
$$
On finite selection the conditional limit of $\hat p/n^{1/4}$
is $\lambda_0/\sqrt U$ given $Z>0$. On gamma selection the original
$p$ has no finite maximizing value. The faster rate for $r$ in (3)
also gives
$$
 \sqrt n\{\hat\lambda-\lambda_0+(q_0-1)\hat a/2\}
 \ \Rightarrow\ (G-b_*U)_r ,
$$
since the error from replacing $\hat q$ by $q_0$ here is
$O_p(n^{-3/4})$ before scaling.

## Proof

### 1. An exact density in the squared power

For $a>0$ the density of $Y>0$ is
$$
 \frac{a}{\mathrm B(p,q)}e^{-\lambda y}(1-e^{-ay})^{q-1}.
$$
Define
$$
 K(v)=\log\left(\frac{\sinh(\sqrt v/2)}{\sqrt v/2}\right)
 \quad(v>0),\qquad K(0)=0 .
$$
Factoring $1-e^{-ay}=ay\exp(-ay/2+K(a^2 y^2))$ gives the exact
normalized density
$$
 f_\theta(y)=\exp\{(q-1)\log y-r y+(q-1)K(uy^2)-A(\theta)\},
                                                               \tag{5}
$$
where $A$ is the log integral of the unnormalized kernel. At $u=0$
this is the gamma density. Every point of a small enough box about
truth with $u\ge0$ is allowed. Indeed the inverse at $u>0$ uses
$a=\sqrt u$ and $p=r/\sqrt u-(q-1)/2>0$. In particular the face
values are approachable. Holding $q$ requires no other constraint.

The function $K$ is analytic near zero with $K'(0)=1/24$, by the
even power series of $\sinh z/z$. For $v\ge1$ use
$$
 K(v)=\sqrt v/2+\log(1-e^{-\sqrt v})-\tfrac12\log v .
$$
Thus the first three derivatives are bounded on the positive
half-line, and $0\le K(v)\le\sqrt v/2$ by
$1-e^{-z}\le z$ and $\sinh z\ge z$. For small enough boxes the
kernel in (5) before normalization is bounded by
$$
 (y^{q_--1}+y^{q_+-1})\exp(-r_0 y/2),\qquad
 0<q_-\le q\le q_+ .
$$
Every derivative through order three is bounded by this integrable
envelope times a fixed polynomial in $y,|\log y|$ times a constant.
Differentiation under the integral is therefore valid through the
boundary from the right. The log normalizer is smooth to this order
and the corresponding log density derivatives have a common
integrable polynomial envelope under truth. In particular the
scores are the centered derivatives of the raw exponent, giving
(2), and $E_0\nabla^2\log f_{\theta_0}=-I$.
The functions $y,\log y,y^2$ are linearly independent modulo
constants on $(0,\infty)$, so $I$ is positive definite when
$q_0\ne1$.

### 2. Explicit efficient score

Write $q=q_0$, $X=r_0 Y$, and
$$
 P=X^2-2(q+1)X+q(q+1),\qquad
 Q=\log X-\psi(q)-(X-q)/q,\qquad D=\psi_1(q)-1/q.
$$
We can project out the rate first. Specifically $P$
is the residual of centered $X^2$ after projection on $X-q$, and
$Q$ is the analogous residual of centered $\log X$. The moments are
$$
 E P^2=2q(q+1),\qquad E Q^2=D>0,\qquad E PQ=-1.
$$
Indeed $E X^j=\Gamma(q+j)/\Gamma(q)$ and
$E(X^j\log X)=E X^j\,\psi(q+j)$ by differentiation, while
$\operatorname{Var}(\log X)=\psi_1(q)$. Projection gives
$$
 \begin{array}{c|cc}
 & S_* & J\\ \hline
 q\text{ held} & (\kappa/r_0^2)P
      & (\kappa/r_0^2)^2\,2q(q+1)\\
 q\text{ free} & (\kappa/r_0^2)(P+Q/D)
      & (\kappa/r_0^2)^2\{2q(q+1)-1/D\}.
 \end{array}                                                   \tag{6}
$$
The strict positivity in the free case also follows from the strict
Cauchy–Schwarz inequality for $P,Q$. In the same notation
$$
 H=\begin{pmatrix}q/r_0^2&-1/r_0\\-1/r_0&\psi_1(q)\end{pmatrix},
 \qquad
 I_{\nu u}=\kappa\binom{-2q(q+1)/r_0^3}{(2q+1)/r_0^2},
$$
again dropping the shape row and column if held.

### 3. Localization and the exact decision

The [global consistency proof](2026-12-13-genbeta-global.md)
places all competitive maximizers near $(\lambda_0,q_0,a=0)$
with probability tending to one, excluding remote powers and
other limiting fits. It gives the same localization in (5) by
continuity. On a sufficiently small fixed convex box about truth
intersected with $u\ge0$, the sample Hessian divided by $n$ is
uniformly negative definite with probability tending to one.
Indeed at truth it tends to $-I$ by the LLN. On a box of radius
$\epsilon$ its variation is bounded by $\epsilon$ times a sample
average of the third derivative envelope. First choose $\epsilon$
small, then apply the LLN. In particular every global maximizer
is the same and comparison against truth gives
$$
 0\le L(\hat\theta)-L_0\le
 \sqrt n\,\|\hat\theta-\theta_0\|\,\|\Delta_n\|
 -c n\|\hat\theta-\theta_0\|^2,
 \qquad \Delta_n=n^{-1/2}\sum_i S(Y_i)
$$
for a fixed $c>0$ on events of probability tending to one. Hence
all maximizers are root-$n$ tight in this chart.

The restricted gamma maximum lies in the same box with high
probability. For held $q$ this follows from the LLN. For free $q$
the displayed gamma equation has a unique solution for every
nonconstant sample. Its left side decreases strictly from infinity
to zero since $\psi_1(q)>1/q$ and by the digamma asymptotics at zero
and infinity. The right side is positive by strict Jensen and tends to
$\log q_0-\psi(q_0)$. Profiling the rate gives the stated maximizer.
The restricted score equation or the same quadratic bound gives
root-$n$ tightness.

At that maximum the unrestricted derivative in the $u$ direction
divided by $n$ is exactly
$$
 \frac{\widetilde q-1}{24}
 \left(\overline{Y^2}
 -\frac{\widetilde q(\widetilde q+1)}{\widetilde r^2}\right)
 =\frac{\widetilde q-1}{24}\bar Y^2(C_n^2-1/\widetilde q).
$$
The nuisance gradient vanishes there. By strict concavity on the
common box, a nonpositive derivative makes this restricted point
the unique winner, including at exact zero. A positive derivative
admits a strict improvement for small positive $u$. This proves
(1) once the local chart is known to contain all global maximizers.

### 4. Joint limit

Let $\Delta_* = n^{-1/2}\sum_i S_*(Y_i)$ and put
$G_n=H^{-1}\Delta_{n,\nu}$. Then
$(G_n,\Delta_*/\sqrt J)\Rightarrow(G,Z)$ by the multivariate
CLT and orthogonality. For local variables
$(v,t)=\sqrt n(\nu-\nu_0,u)$ the log likelihood gain over truth is
$$
 (v+b_*t)^T\Delta_{n,\nu}-\tfrac12(v+b_*t)^TH(v+b_*t)
      +t\Delta_*-\tfrac12 Jt^2+o_p(1)
$$
uniformly with its gradient on bounded sets, by step 1 and the LLN.
The feasible set there has only $t\ge0$ for large $n$. The maximizing
quadratic coordinates are $t=(\Delta_*)_+/J$ and $v=G_n-b_*t$.
The quadratic loss from this point bounds a positive constant times
squared distance on the half-space. Tightness and uniform comparison
therefore transfer these coordinates with $o_p(1)$ error, together
with the optimized values. For the gamma fit set $t=0$. At that
restricted fit the derivative in the scaled $t$ coordinate is
$\Delta_*+o_p(1)$, since $v=G_n+o_p(1)$. Its limiting law has no
atom at zero. This transfers the exact sign in (1) jointly, proving
(3). Finally (4) follows by $a=\sqrt u$ and
$\lambda=r-(q-1)a/2$.

## When the held upper shape is one

For $q=1$ **held**, the density of $Y$ is exactly
$\lambda e^{-\lambda y}$ for every $a>0$ with $pa=\lambda$.
It has no remaining power dependence, even away from the gamma
face. Consequently for every nonempty sample with $0<X_i<b$
the whole ordinary maximizing set is
$$
 \{(p,a):a>0,\ p=1/(a\bar Y)\}.
$$
The fitted law is also represented at the gamma face. Selection of
one representation versus another is not a statistical event.
The identifiable coefficient has
$$
 \widehat{pa}=1/\bar Y,\qquad
 \sqrt n(\widehat{pa}-\lambda_0)\Rightarrow N(0,\lambda_0^2).
$$
This follows by the CLT and the delta method and agrees with
the [earlier quotient theorem](../../lean/Asymptotics/Families/GenBetaUnitShapeLimit.lean).
For the convention $a=1$ the reported $p$ is this estimate.
