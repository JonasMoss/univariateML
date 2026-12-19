# Huber at normal truth

Written proof, 14 December 2026 · [Global argument](2026-12-14-huber-global.md) ·
[Huber dossier](../../../univariateML-cpp/include/cppunivariate/distributions/huber/README.md)

Consider the exact likelihood with location, scale and cutoff all
free. The true observations are $X_i=\mu_0+\sigma_0 Z_i$ for iid
standard normals $Z_i$. Write $\phi,\bar\Phi$ for the standard
normal density and survival function. This proof uses global
confinement and consistency from the linked argument.

**Lean status.** For standard normal truth with location and scale
fixed, [HuberTail.likelihood_limit](../../lean/Asymptotics/Families/HuberTailLikelihood.lean)
proves convergence of the log likelihood curve in the uniform topology
on $t\in[A,\infty]$ for every fixed real $A$. Put $u=e^{-t/3}$ to make
this the closed interval $[0,e^{-A/3}]$, with the normal density at
$u=0$. The assumptions are $b_n\to\infty$ and $n\phi(b_n)/b_n^5\to1$.
[HuberTail.reference_exists](../../lean/Asymptotics/Families/HuberTailBase.lean)
verifies that the exact positive roots below satisfy these assumptions.
For all sufficiently large $n$, the curve uses the ordinary cutoff
$b_n+t/b_n$ at every finite shift in the interval.

[HuberTailFit](../../lean/Asymptotics/Families/HuberTailFit.lean)
proves joint convergence of the maximizing shift and gain to the
maximizer and maximum of (1) **restricted to this interval**.
Any measurable choice maximizing with probability tending to one is
allowed. The limiting maximizer is unique and finite and the maximum
is positive almost surely. The shift report assigns zero on the
exceptional exact normal decision. The probability that no finite
trial beats the specified truth tends to zero.

[HuberTail.profiled_limit](../../lean/Asymptotics/Families/HuberProfileFit.lean)
allows a fresh location and scale fit at every cutoff over the same
compact search within a bounded root-$n$ box about standardized truth.
The shift and gain over the best normal in this search retain their
limit, independent of the limiting scores with joint law
$N(0,\operatorname{diag}(1,2))$. The companion `plugin_limit` allows
any root-$n$ tight plug-in.

[HuberTail.beat_fitted_face](../../lean/Asymptotics/Families/HuberBeatFace.lean)
proves that a finite trial in the window strictly beats the best
normal fit over **all** locations and positive scales with probability
tending to one.

[HuberTail.window_fit](../../lean/Asymptotics/Families/HuberWindowFit.lean)
gives the first-order joint limit (2) on $[A,\infty]$ with all
locations and positive scales allowed. It uses $\sqrt n(\hat\sigma-1)$
at standardized truth. The nuisance limit is $(A_0,B_0/2)$ for independent
$A_0\sim N(0,1)$ and $B_0\sim N(0,2)$, independent of the limiting
cutoff process. The theorem `near_face_gap` excludes uniformly near-optimal
trials as $t\to+\infty$, including the exact normal.

[HuberTail.global_rates](../../lean/Asymptotics/Families/HuberTailGlobalRates.lean)
excludes large negative shifts uniformly over all competitive triples.
[HuberTail.result](../../lean/Asymptotics/Families/HuberTailResult.lean)
gives the unrestricted first-order joint law at standardized truth.
With probability tending to one every global winner is interior and
the chart statistics agree with the reported cutoff shift and scale
(`physical_eq`). Finite-sample uniqueness and the finer corrections
in (3) remain separate written arguments. See the
[verification commands](../asymptotics-coverage/written.md#huber-likelihood-windows).

## Result

Write $b=b_n$ for the unique positive solution of
$$
 n\phi(b)/b^5=1,\qquad
 b^2+10\log b=2\log n-\log(2\pi).
$$
In particular $b\sim\sqrt{2\log n}$. The logarithmic correction
matters on the scale of the fitted cutoff. Let $G$ be a continuous
centered Gaussian process on $\mathbb R$ with covariance
$$
 K(s,t)=e^{-\max(s,t)}(12+6|s-t|+|s-t|^2).
$$
Dividing $G(t)$ by its standard deviation $\sqrt{12}e^{-t/2}$ yields
stationary noise with correlation
$$
 e^{-|h|/2}(1+|h|/2+h^2/12)
$$
at lag $h$. This is the Matérn $5/2$ form with length scale $2\sqrt5$.
[HuberTail.matern_correlation](../../lean/Asymptotics/Families/HuberTailBase.lean)
checks the identity. [Issue #88](https://github.com/JonasMoss/univariateML/issues/88)
tracks the state space interpretation and the comparison with Laplace truth.

Define
$$
 H(t)=G(t)-6e^{-t},\qquad
 T=\operatorname*{arg\,max}_{t\in\mathbb R} H(t),\qquad
 M=H(T).                                                       \tag{1}
$$
Almost surely the maximizer is finite and unique and $M>0$.

**Theorem.** With probability tending to one the exact global fit
is a unique finite Huber law and strictly beats both the normal
and Laplace faces. In particular the probability of selecting the
exact normal face tends to zero. Let $\ell_N$ be the maximized
normal log likelihood and $\widehat\ell$ the extended maximum. Then
$$
 \left(
   \sqrt n\,\frac{\widehat\mu-\mu_0}{\sigma_0},
   \sqrt n\log(\widehat\sigma/\sigma_0),
   b(\widehat\epsilon-b),\ \widehat\ell-\ell_N
 \right)
 \ \Rightarrow\ (A,B/2,T,M),                                   \tag{2}
$$
where $A\sim N(0,1)$, $B\sim N(0,2)$ and $G$ are independent.
The log gain over the specified normal truth converges jointly
to $A^2/2+B^2/4+M$. Give finite-valued statistics arbitrary values
on exceptional failure or face events. The estimates and values in
(2) concern the mathematical maximizer. A fixed numerical margin
on the **average** likelihood need not resolve these gains.

There is a finer comparison to the fitted normal. Let $\mu_N$ be
the sample mean and $\sigma_N$ the root mean square about it.
Jointly with (2),
$$
 \left(
  \frac{n(\widehat\mu-\mu_N)}{\sigma_0 b},
  \frac{n}{b^4}\log(\widehat\sigma/\sigma_N)
 \right)\ \Rightarrow
 \left(2e^{-T/2}V,-e^{-T}\right),                              \tag{3}
$$
where $V$ is standard normal independent of $(A,B,G)$.

## 1. Exact normal comparison and deterministic drift

Use $m=(\mu-\mu_0)/\sigma_0$, $s=\log(\sigma/\sigma_0)$,
$\theta=(m,s)$ and write $a=\epsilon$. At standardized argument
$z$ set
$$
 f_a(z)=\tfrac12(|z|-a)_+^2,\qquad
 c(a)=\log E\exp f_a(Z)
     =\log\{1+2(\phi(a)/a-\bar\Phi(a))\}.
$$
The last equality follows by integrating the modified normal tail,
which beyond $a$ has density proportional to $\phi(a)e^{-a(z-a)}$.
If $L_n(\theta)$ denotes the normal log likelihood, the exact
Huber log likelihood at finite $a$ is
$$
 \ell_n(\theta,a)=L_n(\theta)
       +\sum_i f_a((Z_i-m)e^{-s})-n c(a).                    \tag{4}
$$
At $a=\infty$ both added terms are zero. Define
$$
 D(a)=\phi(a)/a^5,\qquad
 k(a)=c(a)-E f_a(Z),\qquad
 F_n(a)=\sum_i\{f_a(Z_i)-E f_a(Z)\}.
$$
The needed centering is
$$
 k(a)=(6+O(a^{-2}))D(a)\qquad(a\to\infty).                    \tag{5}
$$
For details put $R_a=(|Z|-a)_+$. For every positive integer $j$,
$$
 E R_a^j=\frac{2\phi(a)}{a^{j+1}}\int_0^\infty
          v^j e^{-v-v^2/(2a^2)}\,dv
        =\frac{2\phi(a)}{a^{j+1}}\{j!+O_j(a^{-2})\}.
$$
Multiplication by $e^{f_a}$ inside the expectation removes the
quadratic factor in the integral exactly. Thus
$E(e^{f_a}-1)=O(\phi(a)/a^3)$, by $e^x-1\le xe^x$ for $x\ge0$.
The remainder after subtracting $1+f_a+f_a^2/2$ from $e^{f_a}$
has mean at most $E[f_a^3e^{f_a}]/6=O(\phi(a)/a^7)$.
Taking the logarithm costs an additional $O(\phi(a)^2/a^6)$
compared with $E(e^{f_a}-1)$. Now
$E f_a^2/2=E R_a^4/8=(6+O(a^{-2}))D(a)$, proving (5).

## 2. Uniform bounds as the cutoff diverges

By global consistency we can take a deterministic $a_0=a_{0,n}$
tending to infinity sufficiently slowly, with $a_0\le b/2$, such
that with probability tending to one all maximizers have $a\ge a_0$
and $\theta$ arbitrarily close to zero. Include the normal at
infinity. The Laplace face is excluded here by consistency.

A convenient exact coordinate for bounds is
$$
 q=-\log(nD(a))=(a^2-b^2)/2+5\log(a/b),\qquad
 \frac{da}{dq}=(a+5/a)^{-1}.
$$
On every bounded $t$ interval, $a=b+t/b$ gives $q=t+o(1)$
uniformly, and conversely $b(a-b)=q+o(1)$ on bounded $q$ intervals.
For $a\ge a_0$,
$$
 E|F_n(a)|+E|\partial_q F_n(a)|\le C e^{-q/2}.                \tag{6}
$$
Indeed the variance bounds follow from the fourth and second
excess moments above, since $\partial_a f_a=-R_a$ and $da/dq\le1/a$.
We use $F_n$ also as a function of $q$ below. For each fixed $J>0$,
integration of (6) gives
$$
 E\sup_{q\ge J}|F_n|\le C'e^{-J/2},\qquad
 E\sup_{q_0\le q\le-J} e^q|F_n|\le C'e^{-J/2},                \tag{7}
$$
where $q_0=-\log(nD(a_0))$. For the second inequality start at
$-J$ and integrate the absolute derivative of $e^qF_n$ towards
$q_0$. On any fixed bounded $q$ interval the supremum is $O_p(1)$.

It remains to control simultaneous changes in the nuisance parameters.
For $a\ge a_0$ and all sufficiently small $\|\theta\|$,
$$
 \left|\sum_i\{f_a((Z_i-m)e^{-s})-f_a(Z_i)\}\right|
 \le \|\theta\| C\sum_i(1+Z_i^2)\mathbf 1_{\{|Z_i|>a\}}
        +\|\theta\|^2 o_p(n),                                  \tag{8}
$$
uniformly. The first term bounds the gradient at zero. The gradient
is continuous at the joins and its Lipschitz constant in a small
fixed ball is bounded observation by observation by
$C(1+Z_i^2)\mathbf 1_{\{|Z_i|>a_0/2\}}$, by the piecewise second
derivatives or the Lipschitz derivative of the squared excess.
Its sum is $o_p(n)$ by integrability. Moreover
$$
 E\sup_{a\ge a_0}
 \frac{\sum_i(1+Z_i^2)\mathbf 1_{\{|Z_i|>a\}}}{n\sqrt{D(a)}}
 \ \le\
 E\frac{(1+Z^2)\mathbf 1_{\{|Z|>a_0\}}}{\sqrt{D(|Z|)}}=o(1).
$$
This uses decrease of $D$ and Gaussian integrability after dividing
by its square root. The normal contribution to (8) is interpreted
as zero. With $u=\sqrt n\,\theta$ the right side of (8) is thus
bounded by
$$
 \eta_n\{\|u\| e^{-q/2}+\|u\|^2\},\qquad \eta_n=o_p(1).          \tag{9}
$$

## 3. Local likelihood process

Set $a(t)=b+t/b$ and
$$
 A_n=n^{-1/2}\sum_i Z_i,\qquad
 B_n=n^{-1/2}\sum_i (Z_i^2-1),\qquad
 U_n(t)=-b^{-1}\sum_i\operatorname{sign}(Z_i)(|Z_i|-a(t))_+.
$$
The last process will be used for (3). On every compact interval,
in the continuous-function topology jointly with the first two
coordinates,
$$
 (A_n,B_n,F_n(a(\cdot)),U_n)\ \Rightarrow\ (A,B,G,U),           \tag{10}
$$
where all four objects are independent and $U$ is centered Gaussian
with covariance $2e^{-\max(s,t)}(2+|s-t|)$.

To check (10), change variables $x=b(|Z|-b)$. The intensity of the
$n$ observations in this coordinate is
$$
 2 b^4 e^{-x-x^2/(2b^2)}\,dx,\qquad x>-b^2.
$$
The two uncentered tail summands are
$(x-t)_+^2/(2b^2)$ and $-\operatorname{sign}(Z)(x-t)_+/b^2$.
Thus the first covariance limit follows by dominated convergence
from
$$
 \tfrac12\int_{\max(s,t)}^\infty (x-s)^2(x-t)^2 e^{-x}\,dx
   =K(s,t).
$$
The product-of-means correction is $O(b^4/n)$ by the excess
moment formula. The analogous integral for $U$ has coefficient two
and first powers. The two tail processes are uncorrelated by symmetry.
The cross covariances with $A_n,B_n$ vanish by Cauchy–Schwarz,
using their centered one-observation scores restricted to
$|Z|\ge b-O(1/b)$ and the bounded sums of second moments of the
uncentered tail summands. The sums of fourth moments of the
individual tail terms are $O(b^{-4})$ on compacts by the same
substitution, and centering preserves this bound. The usual
independent-array central limit theorem gives joint finite-dimensional
convergence. For tightness, both tail processes are absolutely
continuous in $t$ and their derivatives have uniformly bounded
second moments on compacts. In the same integral the differentiated
kernels have one lower power of the excess, with power zero meaning
the strict tail indicator. Integrating the derivatives gives an
expected squared increment at most $C|t-s|^2$, proving tightness.

The normal log likelihood has the elementary expansion
$$
 L_n(u/\sqrt n)-L_n(0)
   =u_1 A_n+u_2 B_n-\tfrac12 u_1^2-u_2^2+o_p(1)               \tag{11}
$$
uniformly on bounded $u$. Indeed up to a constant it equals
$-ns-\tfrac12 e^{-2s}\sum_i(Z_i-m)^2$. Its Hessian divided by
$n$ converges uniformly near zero to a continuous matrix with
value $-\operatorname{diag}(1,2)$ there. Combining (4), (5),
(9) and (11), on bounded $(u,t)$ the full gain over truth equals
$$
 u_1 A_n+u_2 B_n-\tfrac12 u_1^2-u_2^2
          +F_n(a(t))-6e^{-t}+o_p(1)                           \tag{12}
$$
uniformly. In particular taking the fitted normal nuisance
parameters in (4), the gain over $\ell_N$ on compact $t$ intervals
converges to $H$ since the fitted normal has $u=O_p(1)$.

## 4. The maximum of the Gaussian limit

For a concrete version take a white noise $W$ on $\mathbb R$
with Lebesgue control and put
$$
 G(t)=\frac1{\sqrt 2}\int_t^\infty (x-t)^2 e^{-x/2}\,dW(x).
$$
It has covariance $K$ and a continuously differentiable version.
Indeed the first two kernel derivatives are continuous in $L^2$
on compact intervals and the first derivative process is obtained
by integrating the second in mean square and using stochastic
Fubini. Integrate once more to obtain $G$. The standard deviations
of $G(t)$ and $G'(t)$ are constant multiples of $e^{-t/2}$.
The proof of (7) therefore also applies to $G$ on the full line.
It gives, almost surely, $G(t)\to0$ as $t\to+\infty$ and
$e^tG(t)\to0$ as $t\to-\infty$, by taking decreasing tail suprema.
Thus $H(t)$ tends to zero on the right and to $-\infty$ on the left.

The stationary Gaussian process $e^{t/2}G(t)$ has covariance at
lag $d$ equal to $(12+6|d|+d^2)e^{-|d|/2}$, tending to zero.
At integer times its indicators of exceeding one have positive
mean and covariance tending to zero by bivariate Gaussian convergence.
The variance of their first $N$ term average tends to zero by
Cesàro averaging. Hence the average converges in probability to
a positive constant, which rules out finitely many exceedances
almost surely. At sufficiently late such times $H(t)>0$.
Consequently a positive maximum is attained at a finite point.

For uniqueness regress $G(t)$ on $G(0)$, with coefficient
$K(t,0)/12$ strictly decreasing on the whole real line by the
explicit formula. Conditional on the independent residual process,
the maximum of $H$ on a fixed compact interval as a function
of the regressor is a finite convex function. At every point of
differentiability all maximizing affine functions have the same
slope. Strict decrease of the coefficient then forces a single
maximizing time. The regressor has a density, so this holds almost
surely. Use the countable intervals $[-j,j]$ to obtain uniqueness
on the line.

## 5. Localization and selection

Restrict first to a small fixed neighborhood of $\theta=0$ and
$a\ge a_0$, which contains all maximizers with probability tending
to one. In that neighborhood, with probability tending to one,
$$
 L_n(\theta)-L_n(0)
       \le \|(A_n,B_n)\|\|u\|-c_1\|u\|^2
$$
for a fixed $c_1>0$ by the Hessian bound in section 3. Combine
(5) and (9) with this inequality and absorb the mixed term using
$2\|u\|e^{-q/2}\le\|u\|^2+e^{-q}$. Completing the square gives
the simultaneous upper bound
$$
 \ell_n(\theta,a)-L_n(0)
       \le C_n-c_2\|u\|^2+F_n(a)-4e^{-q},                     \tag{13}
$$
with $C_n=O_p(1)$ and fixed $c_2>0$. For the normal take
$q=\infty$. On the left $q\le-J$, except with probability
$O(e^{-J/2})$ by (7), the last two terms together are at most
$-3e^J$. The truth is feasible in the closure, so first taking
$n$ large, then $J$ large, excludes that range with arbitrarily
high probability. For $q\ge-J$ the supremum of $|F_n|$ is
$O_p(1)$ for fixed $J$ by (6) and (7). Hence (13) yields
$\|u\|=O_p(1)$ simultaneously for all maximizers.

On the right $q\ge J$, now restrict $u$ to a fixed large ball.
Use $L_n(\theta)\le\ell_N$, $k(a)\ge0$ and (9). The supremum
of the gain over $\ell_N$ there is at most
$\sup_{q\ge J}|F_n|+o_p(1)$, arbitrarily small in probability
by (7) as $J\to\infty$. In contrast, for any prescribed small
failure probability one can choose a constant $\delta>0$ and
a bounded interval of $t$ on which $\sup H>2\delta$ with at least
the complementary probability, by section 4. The compact process
convergence at the fitted normal nuisance parameters in section 3
therefore gives an available gain exceeding $\delta$ with at least
that limiting lower probability. This excludes escape to the right,
**including the exact normal**, and proves tightness of $q$ and
thus of $b(a-b)$ for the maximizing choices. The comparison also
excludes a tie with the normal with probability tending to one.

On compact sets (10) and (12) give convergence to a process with
unique global maximizer $(A,B/2,T)$ and value $A^2/2+B^2/4+M$.
The compact argmax theorem and the tightness just proved transfer
both optimizer and value. Equivalently, one may take a converging
subsequence jointly with the locally uniform process and observe
that every limiting choice must dominate its values at all rational
points, hence everywhere. The fitted normal has
$\sqrt n\,\theta_N=(A_n,B_n/2)+o_p(1)$ by (11) or its explicit
formula, so $\ell_N-L_n(0)=A_n^2/2+B_n^2/4+o_p(1)$.
This proves (2). The same argument works for choices within
$o_p(1)$ in total log likelihood, using global consistency for
such choices.

### Uniqueness of the exact fit

In fact the extended optimum is unique eventually almost surely.
For each $n$ maximize over compact boxes
$|\mu|\le j$, $1/j\le\sigma\le j$, $1\le a\le\infty$,
$j=1,2,\ldots$. Each optimized log likelihood is locally Lipschitz
in the data, by the uniformly bounded spatial derivatives on compact
data sets. By Rademacher's theorem and the joint data density the
box maxima are simultaneously differentiable almost surely for
every $n,j$. All optimal functions touching such a maximum from
below have the same data gradient, since the fixed-parameter log
densities are differentiable even at the joins.

By strong consistency all global winners eventually have $a\ge1$
and share two distinct observations strictly in their quadratic
cores, for instance the first two observations. Any two winners
belong to a common box. Their common data derivatives at the two
points are $-(X_i-\mu)/\sigma^2$, identifying both $\mu$ and
$\sigma$. A finite winning $a$ requires a strict tail observation.
Otherwise the derivative in $a$ in (4) would be $-n c'(a)>0$,
even allowing joins, since
$$
 c'(a)=-2\phi(a)e^{-c(a)}/a^2 .
$$
At that observation the magnitude of the spatial derivative is
$a/\sigma$, strictly smaller than its quadratic value. The common
gradient therefore forces the other winner to use the same finite
cutoff. This proves eventual uniqueness, while the probability
statement in (2) concerns finiteness.

## 6. Corrections relative to the fitted normal

Work on the finite branch and put $\widehat t=b(\widehat\epsilon-b)$.
At the optimum $u$ and $\widehat t$ are tight. On any such fixed
compact set the nuisance gradient of the added sum in (4) differs
from its value at $\theta=0$ by $o_p(1)$ **in total**. Indeed
a nonzero derivative along the segment from zero to $\theta$
requires $|Z_i|>b-1$ for all large $n$, since $a=b+O(1/b)$
and $b/\sqrt n=o(1)$. As in (8) the total gradient difference
is bounded by a constant times
$$
 n^{-1/2}\sum_i(1+Z_i^2)\mathbf 1_{\{|Z_i|>b-1\}}.
$$
Its expectation is $O(\sqrt n\,b\phi(b-1))=o(1)$ by the defining
equation for $b$.

The $m$ derivative of the sum at zero is $b U_n(t)$. The $s$
derivative is $-\sum_i |Z_i|(|Z_i|-a)_+$. Before the minus sign
the latter sum divided by $b^4$ is $2e^{-t}+o_p(1)$ uniformly
on compacts. Indeed each summand has mean $2\bar\Phi(a)$ by
integration by parts, and second moment $O(\phi(a)/a)$ by the
excess moment bounds. Thus the variance after scaling is
$O(b^{-4})$ and the scaled mean tends to $2e^{-t}$, since
$\bar\Phi(a)\sim\phi(a)/a$. Monotonicity of the sum in $t$ and
continuity of the limit give uniform convergence by finite grids.

Write $m_N=(\mu_N-\mu_0)/\sigma_0$ and
$s_N=\log(\sigma_N/\sigma_0)$. The normal scores at the Huber
optimum are exactly
$$
 n e^{-2\widehat s}(m_N-\widehat m),\qquad
 n\{e^{-2\widehat s}(e^{2s_N}+(\widehat m-m_N)^2)-1\}.
$$
The second equals $-2n(\widehat s-s_N)+O_p(1)$ by root-$n$
tightness. Setting the full scores to zero gives
$$
 \frac{n(\widehat m-m_N)}{b}=U_n(\widehat t)+o_p(1),\qquad
 \frac{n(\widehat s-s_N)}{b^4}=-e^{-\widehat t}+o_p(1).
$$
By (10) and joint argmax convergence, the first limit is $U(T)$.
Conditional on $(A,B,G)$ it is centered normal of variance
$4e^{-T}$, proving (3).
