# Normal truth in two convolution families

Written proof, 13 December 2026. For iid data
from $N(m_0,s_0^2)$, $s_0>0$, we cover the following three rows.

| Model | Held | Normal fit selected with probability tending to one on the indicated sign event |
|---|---|---|
| [EMG](../../../univariateML-cpp/include/cppunivariate/distributions/emg/README.md) | none | negative sample skewness |
| [Bhattacharjee](../../../univariateML-cpp/include/cppunivariate/distributions/bhatt/README.md) | none | positive sample excess kurtosis |
| Bhattacharjee | $\mu=m_0$ | positive excess kurtosis about the held centre |

In each row the limiting normal selection probability is **one half**.
On the other sign the extra component has positive size with probability
tending to one. For EMG the normal is a limit at $\lambda=\infty$.
On a strict normal win there is no maximizing finite EMG. For
Bhattacharjee the normal is an attained member at $a=0$. The shape
rates differ even though the likelihood gains have the same law.

**Lean update, 17 December.** The [joint laws](../asymptotics-coverage/written.md#normal-convolution-decisions)
now cover all three rows for any normal truth. They include physical
coefficients, exact decisions, gain over the fitted normal and the
second-order SD correction. For Bhattacharjee the proof expands in
$a/\sigma$ instead of $a/s$ and transforms back to the actual fitted
width. Uniqueness on the positive-width branch and the additional gain
over fully specified truth remain written. On a common standard normal
sample, the [four combinations of decisions](../../lean/Asymptotics/Families/NormalFacePair.lean)
for the separate fits each have limiting probability one quarter.

## Coordinates and theorem

Use the global maximum in the closure. The
[compactness and consistency result](2026-12-13-smoothing.md#compactness-and-consistency-for-two-convolutions)
gives existence for nonconstant samples and convergence of all
maximizers to the stated normal truth. In particular the competing
translated exponential or uniform boundary is excluded with
probability tending to one. This global step is needed below.

Write $h$ for the added component's size, $m$ for the total mean
and $s$ for the total standard deviation. With $G$ standard normal
and independent of the centered random variable $U$, a draw is
$$
 m+s\{\sqrt{1-vt^2}\,G+t U\},\qquad
 v=E U^2,\quad t=h/s,\quad s^2=\sigma^2+v h^2 .
$$
Here $\sigma$ is the normal component's SD. Set $t=0$ on the normal
face. The constants $q,c,I$ are derived below.

| Model | $h$ | $m$ | $U$ | $v$ | $q$ | $c$ | $I=c^2q!$ |
|---|---|---|---|---:|---:|---:|---:|
| EMG | $1/\lambda$ | $\mu+h$ | $\operatorname{Exp}(1)-1$ | $1$ | 3 | $1/3$ | $2/3$ |
| Bhattacharjee | $a$ | $\mu$ | $\operatorname{Unif}[-1,1]$ | $1/3$ | 4 | $-1/180$ | $1/1350$ |

Let $Z_1,Z_2,Z$ be independent standard normals, replacing $Z_1$ by
zero if the mean is held. Write $Z_+=\max(Z,0)$ and
$$
 T=(Z_+/\sqrt I)^{1/q}.
$$
Let $\ell_*$ and $\ell_N$ denote respectively the maximum log
likelihood in the closure and on the normal face under the same holds.

**Theorem.** With probability tending to one the global maximizer
is unique. For any measurable maximizing choice, jointly,
$$
 \left(\sqrt n\,\frac{\hat m-m_0}{s_0},\quad
 \sqrt n\,\frac{\hat s-s_0}{s_0},\quad
 n^{1/(2q)}\frac{\hat h}{s_0},\quad
 \mathbf1_{\{\hat h=0\}},\quad 2(\ell_*-\ell_N)\right)
 \ \Longrightarrow\
 (Z_1,Z_2/\sqrt2,T,\mathbf1_{\{Z<0\}},Z_+^2).                 \tag{1}
$$
Thus twice the gain has equal weights on zero and $\chi^2_1$.
Twice the gain over the true normal instead has limit
$Z_1^2+Z_2^2+Z_+^2$. The exact selection rule in the table means
the probability of a mismatch tends to zero, using the empirical
second moment about the fitted or held normal centre for standardization.

In the reported coefficients the following limits hold jointly with (1).

* For EMG,
  $$
  \left(\frac{n^{1/6}}{s_0\hat\lambda},
  \ n^{1/6}\frac{\hat\mu-m_0}{s_0},
  \ n^{1/3}\frac{\hat\sigma-s_0}{s_0}\right)
  \ \Longrightarrow\ (T,-T,-T^2/2).
  $$
  Equivalently $s_0\hat\lambda/n^{1/6}\Rightarrow1/T$ in the
  extended half-line, with $1/0=\infty$.
* For Bhattacharjee,
  $$
  \left(\sqrt n\frac{\hat\mu-m_0}{s_0},
  \ n^{1/8}\frac{\hat a}{s_0},
  \ n^{1/4}\frac{\hat\sigma-s_0}{s_0}\right)
  \ \Longrightarrow\ (Z_1,T,-T^2/6).
  $$

One can recover the faster scale fluctuation after removing the
leading width contribution. In both families
$$
 \sqrt n\left(\frac{\hat\sigma-s_0}{s_0}
              +\frac{v\hat h^2}{2s_0^2}\right)
 \ \Longrightarrow\
 \frac{Z_2}{\sqrt 2}-\mathbf1_{\{q=4\}}\frac{T^4}{72}.          \tag{2}
$$

## Proof

### 1. Uniform derivative bounds

Let $f_t$ be the density of $\sqrt{1-vt^2}\,G+tU$ and
$R(y,t)=\log(f_t(y)/\phi(y))$, with $\phi$ standard normal.
We need Taylor bounds for **log** density and its derivatives
also at very small positive $t$. On $0\le t\le t_0$ with $t_0$
small put $\omega=1-vt^2\ge1/2$. Then
$$
 f_t(y)=E\left[(2\pi\omega)^{-1/2}
                \exp(-(y-tU)^2/(2\omega))\right].
$$
The expectation can be differentiated to any fixed order locally
in $(y,t)$, including at zero. Each kernel derivative is the kernel
times a polynomial in $y,U$ with bounded coefficients on this range.
For bounded $y$ the needed domination follows from moments of $U$.
Ratios of derivatives of $f_t$ to $f_t$ are therefore controlled by
polynomial moments under the conditional law of $U$ given $y$.
This is immediate for bounded $U$.

For EMG the conditional density of $e=1+U\ge0$ is proportional to
$$
 \exp(-A e^2-B e),\qquad A=t^2/(2\omega),\qquad
 B=1-t(y+t)/\omega .
$$
If $B\ge1/2$, its ratio to the rate-$1/2$ exponential density
is decreasing, so its moments are bounded by those of that law.
Otherwise $t>0$ and $1/t\le C(1+|y|)$. Complete the square to get
a normal of mean $M=-B/(2A)$ and SD $\sqrt\omega/t$, restricted to
the positive half-line. Both $|M|$ and the SD are polynomially bounded
in $1+|y|$. For $M\ge0$ the conditioning event has probability at
least one half. For $M<0$ comparison by a decreasing density ratio
with the zero-mean half-normal of the same scale bounds every moment.
This proves a uniform polynomial bound for each derivative ratio,
hence for every fixed positive-order mixed derivative of $R$.
Integrating in $t$ bounds $R$ itself. We require no Gaussian
square-integrability of the full density ratio at positive $t$.

### 2. The Hermite coefficients

Use probabilists' Hermite polynomials $H_j$ defined by the generating
function $e^{xy-y^2/2}=\sum_{j\ge0}H_j(x)y^j/j!$. For the matched
density the coefficient of $t^j$ in $f_t(x)/\phi(x)$ at zero is
$b_jH_j(x)$, where
$$
 \sum_{j\ge0} b_j z^j=e^{-vz^2/2} E e^{zU}.
$$
Indeed each derivative at zero divided by $\phi$ is a polynomial.
Integrating against $e^{zx-z^2/2}\phi(x)$ maps $H_j$ to $z^j$,
and the matched normal convolution gives
$e^{-vt^2 z^2/2}E e^{tzU}$. To justify interchanging the derivatives
and integration, first integrate the absolute kernel derivatives in
$x$ with this weight. The result is bounded by a polynomial in
$1+|U|$ times $C e^{t_0|z||U|}$ by the Gaussian shift. This is
integrable for small $|z|$ and controls the integrated Taylor
remainders. The coefficient identity uses only derivatives at zero.

For EMG the generating function is $e^{-z^2/2-z}/(1-z)$.
For Bhattacharjee it is $e^{-z^2/6}\sinh(z)/z$. In each case
$b_0=1$ and $b_j=0$ for $1\le j<q$. The lists from $q$ through
$2q$ are respectively
$$
 (1/3,1/4,1/5,2/9),\qquad
 (-1/180,0,1/2835,0,-1/90720).
$$
Taking log coefficients gives
$$
 R(y,t)=\sum_{j=q}^{2q} t^j P_j(y)+E(y,t),\qquad
 P_j=b_jH_j\ (j<2q),\qquad
 P_{2q}=b_{2q}H_{2q}-\tfrac12 c^2 H_q^2,\quad c=b_q .          \tag{3}
$$
Here and below $E(y,t)$ designates a remainder, distinct from
the expectation symbol. By Taylor's theorem and step 1, for
$0\le i,k\le2$,
$$
 |\partial_y^i\partial_t^k E(y,t)|
 \le C(1+|y|)^C t^{2q+1-k}.                                  \tag{4}
$$
In particular $E_0 P_{2q}=-I/2$ under the standard normal law by
Hermite orthogonality. Compare the earlier Lean proofs of the
[EMG expansion](../../lean/Asymptotics/Families/LeftEMGGlobalExpansion.lean)
and [Bhattacharjee quartic score](../../lean/Asymptotics/Families/Supp3BhattVarianceChart.lean).
The latter uses the ratio to the component scale, which agrees
to first order with the ratio to total SD used here.

### 3. Joint expansion and rate for all global maximizers

Standardize the observations once at truth, $X_i=(X_i^{\rm orig}-m_0)/s_0$.
Use local coordinates
$$
 \eta=(l,d)=((m-m_0)/s_0,\log(s/s_0)),\qquad u=t^q\ge0,\qquad
 y_i=(X_i-l)e^{-d}.
$$
Omit $l$ and its score when the mean is held. The sample log
likelihood minus truth is exactly its Gaussian part in $\eta$ plus
$\sum_i R(y_i,t)$. Write $\mathbb P_n$ for the sample average and
$C_{jn}(\eta)=\mathbb P_n P_j(y_i)$. For $q\le j<2q$,
$$
 C_{jn}(0)=O_p(n^{-1/2}),\quad
 \nabla C_{jn}(0)=O_p(n^{-1/2}),\quad
 \sup_{\|\eta\|\le\epsilon}\|\nabla^2 C_{jn}(\eta)\|=O_p(1).
                                                               \tag{5}
$$
In fact the two derivatives at zero average $-P'_j(X)$ and
$-XP'_j(X)$. Both expectations vanish since $H_j'=jH_{j-1}$ and
$j\ge3$. The CLT and a polynomial envelope on the fixed box give
(5). For $j=2q$ the average at zero is $-I/2+O_p(n^{-1/2})$,
with bounded-in-probability first and second derivatives on the box.

Set $\theta=(\eta,u)$ and let $F_n$ be the log likelihood minus
truth divided by $n$. Define
$$
 \Delta_n=\frac1{\sqrt n}\sum_{i=1}^n
     (X_i,H_2(X_i),cH_q(X_i)),\qquad
 J=\operatorname{diag}(1,2,I)
$$
with the same deletion convention. On any deterministic shrinking
neighborhood of zero with $u\ge0$,
$$
 \nabla F_n(\theta)=\Delta_n/\sqrt n-J\theta
                +o_p(n^{-1/2}+\|\theta\|)                     \tag{6}
$$
uniformly, taking the right derivative at $u=0$. To see this,
the Gaussian part has the asserted first two entries by direct
differentiation and convergence of the first two empirical moments.
The shape derivative of $u C_{qn}$ is
$C_{qn}(0)+O_p(n^{-1/2}\|\eta\|+\|\eta\|^2)$. For $q<j<2q$ the
derivatives in $u$ contribute at most
$O_p(t(n^{-1/2}+\|\eta\|^2))$ by (5). The last term contributes
$-Iu+o_p(u)$. Nuisance derivatives of the sum in (3) are
$O_p(u(n^{-1/2}+\|\eta\|)+u^2)$. Finally, (4) bounds the averaged
remainder's $u$ derivative by $O_p(ut)$ and its nuisance derivatives
by $O_p(u^2t)$, since $\partial_u=(qt^{q-1})^{-1}\partial_t$
for $t>0$. These estimates extend continuously to zero. In
particular the higher centered coefficients have been controlled
as signed sample averages even when $u$ is extremely small.

By global consistency we can choose shrinking balls containing all
maximizers with probability tending to one. Integrating (6) on
the segment from truth gives uniformly there
$$
 F_n(\theta)=n^{-1/2}\Delta_n^T\theta-\tfrac12\theta^TJ\theta
       +o_p(n^{-1/2}\|\theta\|+\|\theta\|^2).
$$
Every maximizer has $F_n\ge0$. Since $J$ is positive definite and
$\Delta_n=O_p(1)$, all have $\|\hat\theta\|=O_p(n^{-1/2})$.

### 4. Maximization, sign test and uniqueness

The CLT gives $\Delta_n\Rightarrow (Z_1,\sqrt2 Z_2,\sqrt I Z)$
on the free coordinates by Hermite orthogonality. On bounded sets
of $x=\sqrt n\theta$ in the half-space $x_u\ge0$, the total log
likelihood contrast is
$$
 \Delta_n^T x-\tfrac12 x^TJ x+o_p(1)
$$
uniformly. The quadratic has unique maximizer
$$
 x_n^*=\left(\Delta_{n,l},\ \Delta_{n,d}/2,\ (\Delta_{n,u})_+/I\right).
$$
Its loss anywhere in the half-space is at least
$\lambda_{\min}(J)\|x-x_n^*\|^2/2$. Since both the quadratic
maximizer and all actual maximizers are tight in these coordinates,
comparison on increasing fixed boxes gives
$\sqrt n\hat\theta=x_n^*+o_p(1)$ simultaneously for all choices.
The best normal fit has the same quadratic approximation with
$x_u=0$, by its explicit Gaussian estimators. This proves the
two likelihood gain claims.

The quadratic value comparison alone would not determine exact
selection when the limiting width is zero. On any fixed box
$\|\sqrt n\theta\|\le K$, (6) gives
$$
 \sqrt n\,\partial_u F_n=\Delta_{n,u}-I\sqrt n\,u+o_p(1)
$$
uniformly **including zero**. For $\Delta_{n,u}<-\delta$ this
is strictly negative throughout the box except on an event of
probability tending to zero. Reducing any positive $u$ to zero
at fixed $\eta$ then improves the fit. For $\Delta_{n,u}>\delta$
the right derivative at zero is strictly positive, so the normal
cannot maximize. Let $K\uparrow\infty$ and $\delta\downarrow0$,
using tightness and the continuous Gaussian limit. This gives the
indicator in (1) simultaneously for all maximizers.

In observable terms let $r_i$ be the residuals standardized by the
fitted normal mean and SD under the holds. Thus
$\mathbb P_n r_i^2=1$, and for a free mean $\mathbb P_n r_i=0$.
The normalized right score at that normal fit is exactly
$$
 c\sqrt n\,\mathbb P_n H_q(r_i)=
 \begin{cases}
 \sqrt n\,\mathbb P_n r_i^3/3,&\text{EMG},\\
 -\sqrt n\,(\mathbb P_n r_i^4-3)/180,&\text{Bhattacharjee}.
 \end{cases}
$$
It differs from $\Delta_{n,u}$ by $o_p(1)$ by (6), proving the
asymptotic sign classification. The sign alone need not decide
a particular finite sample.

The Gaussian optimum on the face is unique. For $\Delta_{n,u}>\delta$
all maximizers lie with arbitrarily high probability on
$\|\sqrt n\theta\|\le K$, $\sqrt n u\ge\delta/(2I)$ for large
$K$, by comparison to $x_n^*$. On this convex set
$\nabla^2 F_n=-J+o_p(1)$ uniformly. Indeed the twice differentiated
remainder in $u$ is $O_p(t)$ by (4). Each $q<j<2q$ contributes
$O_p(u^{j/q-2} n^{-1/2})=o_p(1)$ by (5) on this set, the $j=q$
term is linear in $u$, and $2C_{2q,n}\to_p-I$ uniformly.
The mixed derivatives tend uniformly to zero by (4)–(5) and
the nuisance Hessian tends to its Gaussian value. Thus strict
concavity rules out multiple global fits there. Removing the
truncations as before proves uniqueness with probability tending
to one without asserting a bounded $u$ Hessian at zero.

### 5. Return to physical units

We have $n^{1/(2q)}\hat t=(\sqrt n\hat u)^{1/q}$ and $\hat h=\hat s\hat t$.
The location conversion is exact from the table. For the scale use
$$
 \hat\sigma=\hat s-\frac{v\hat h^2}{2\hat s}
                  -\frac{v^2\hat h^4}{8\hat s^3}+O_p(\hat h^6).
$$
The denominators of both corrections can be replaced by $s_0$
and $s_0^3$, respectively, with error $o_p(n^{-1/2})$ because
$\hat s-s_0=O_p(n^{-1/2})$ and $\hat h=o_p(1)$. The quartic
term vanishes after root-$n$ scaling for EMG and contributes
$-T^4/72$ in units of $s_0$ for Bhattacharjee. This proves the
reported-coordinate limits and (2).
