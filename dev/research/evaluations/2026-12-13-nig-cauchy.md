# Normal inverse Gaussian fits at Cauchy truth

Written proof, 13 December 2026. This treats all three Cauchy rows of
the [NIG asymptotics report](2026-12-05-asymp-nig-report.md#cauchy-top-edge).
The [Lean global theorem](../../lean/Asymptotics/Families/NIGCauchyGlobal.lean)
proves the joint limit (2) for each mask. The
[finite-model theorem](../../lean/Asymptotics/Families/NIGCauchyFinite.lean)
identifies the winning branch, and the
[arcsine law](../../lean/Asymptotics/Families/NIGCauchyStable.lean)
uses the signed sum on the same probability space as the shape fit.
The proofs allow ties. Uniqueness, the comparison (3), simultaneous
convergence across masks and the local-alternative extensions below
remain written arguments.

**Result.** At Cauchy truth the global fit is finite and unique with
probability tending to one. Both tail parameters are on the $1/n$
scale when free. A scalar equation on a signed Poisson process gives
the fitted shape. The fitted tilt uses the **same points**. With free
tilt the horizontal coordinate of the fitted shape triangle has the
arcsine limit on $(-1,1)$. The location and scale have the usual
independent Cauchy-fit Gaussian fluctuations to first order.

## Coordinates and scope

Let the observations be iid Cauchy with location $\mu_0$ and scale
$\delta_0>0$. Use the [NIG parameters](../../../univariateML-cpp/include/cppunivariate/distributions/nig/README.md)
$\mu,\delta,\alpha,\beta$, with $\delta>0$ and $\alpha>|\beta|$ in
the ordinary family. The compatible masks are

| Held | Regular coordinates fitted | Tilt |
|---|---|---|
| None | location and scale | free |
| $\mu=\mu_0$ | scale | free |
| $\mu=\mu_0,\ \beta=0$ | scale | zero |

A nonzero held tilt is incompatible with $\alpha\to0$. Use exact
global maxima in the closure. The [global consistency proof](2026-12-13-nig-global.md)
supplies convergence of every maximizer to the Cauchy parameters,
including $\alpha,\beta\to0$, and excludes distant competing traces.
This is the global input to the local proof below.

Write
$$
 X_i=\frac{X_i^{\rm orig}-\mu_0}{\delta_0},\qquad
 m=\frac{\mu-\mu_0}{\delta_0},\quad s=\frac{\delta}{\delta_0},
 \quad t=n\delta_0\alpha,\quad b=n\delta_0\beta .
$$
The regular vector is $\eta=(m,s-1)$, with the first coordinate
deleted when held. Let $\ell_C(\eta)$ be the total Cauchy log
likelihood, $\ell_{\rm true}=\ell_C(0)$, $\ell_C^*=\max\ell_C$
under the same holds, and $\ell_*$ the global NIG supremum.
At $t=0$ the local closed chart includes exactly the Cauchy fit.
Use $K_j$ for the modified Bessel function of the second kind. Set
$$
 L(z)=-\log(zK_1(z)),\qquad g(z)=K_0(z)/K_1(z)\quad(z>0),
 \qquad L(0)=g(0)=0 .
$$

## Joint estimator law

Let $N$ be a Poisson process on $\mathbb R\setminus\{0\}$ with
intensity $\Lambda(dx)=dx/(\pi x^2)$. Write its points $x_i$ in
decreasing absolute value. Equivalently take
$x_i=2\epsilon_i/(\pi\Gamma_i)$ with $\Gamma_i$ the successive
arrivals of a unit-rate Poisson process and $\epsilon_i$ independent
fair signs, independent of those arrivals. Define
$$
 S=\lim_{\varepsilon\downarrow0}\sum_{|x_i|>\varepsilon}x_i,
 \qquad C(t)=\sum_i L(t|x_i|),\qquad
 H=\begin{cases}\sqrt{1+S^2}&\text{free tilt},\\1&\text{held tilt}.\end{cases}
$$
The symmetric ordering matters for $S$, which has the standard
Cauchy law. The cost $C$ is a sum of nonnegative terms. Let $T>0$
be the unique solution of
$$
 \sum_i |x_i| g(T|x_i|)=H,\qquad
 B=\begin{cases} TS/H&\text{free tilt},\\0&\text{held tilt}.\end{cases} \tag{1}
$$
Write $M=TH-C(T)$. Independently of $N$ take $Z\sim N(0,I)$ with
$I=\tfrac12\mathrm{Id}$ on the free regular coordinates.

**Theorem.** With probability tending to one the global maximum is
unique and attained at $\widehat\alpha>|\widehat\beta|$ and
$0<\widehat\delta<\infty$. For any measurable maximizing choice,
jointly,
$$
 \begin{aligned}
 &\left(\bar X,\sqrt n\,\widehat\eta,\ n\delta_0\widehat\alpha,
       \ n\delta_0\widehat\beta,\ \ell_*-\ell_C^*,
       \ 2(\ell_*-\ell_{\rm true})\right)\\
 &\qquad \Longrightarrow
 \left(S,I^{-1}Z,T,B,M,2M+Z^TI^{-1}Z\right).
 \end{aligned}                                                \tag{2}
$$
Use arbitrary fallback coefficients if an ordinary fit is unavailable.
The improvement $M$ over the best Cauchy is strictly positive almost
surely. The last quadratic term is independent chi-square with one or
two degrees of freedom. If $\widetilde\eta$ denotes the maximizing
Cauchy fit, the next-order comparison is
$$
 n(\widehat\eta-\widetilde\eta)
 \ \Longrightarrow\ 2(-B,T/H)                                 \tag{3}
$$
with the same deletion convention. The results apply jointly to
different holds on the same data, using the same process and the
appropriate subset of the same Gaussian coordinates.

In the [shape triangle](../../roadmap/2026-11-30-gh-family.md#geometry-shape-triangle)
write $\gamma=\sqrt{\alpha^2-\beta^2}$,
$\xi=(1+\delta\gamma)^{-1/2}$ and $\chi=\xi\beta/\alpha$.
Then jointly
$$
 (n\widehat\delta\widehat\alpha,\ n\widehat\delta\widehat\gamma,
  \ n(1-\widehat\xi),\ \widehat\chi)
 \ \Longrightarrow\ (T,T/H,T/(2H),B/T).
$$
For free tilt, $S$ has the law of the tangent of a uniform angle
on $(-\pi/2,\pi/2)$, so $B/T$ has density
$1/(\pi\sqrt{1-x^2})$ on $(-1,1)$. With held tilt it is zero.

## Proof

### 1. Exact profiling and radial curvature

For $R_i=\sqrt{s^2+(X_i-m)^2}$ the log likelihood minus the
Cauchy log likelihood at the same $(m,s)$ is exactly
$$
 s\sqrt{t^2-b^2}+b(\bar X-m)-C_n(t,\eta),\qquad
 C_n(t,\eta)=\sum_i L(tR_i/n).                                \tag{4}
$$
This follows by taking the density ratio, including limits at the
closed-cone sides. In particular, with free tilt, maximizing over
$|b|\le t$ gives $b=t(\bar X-m)/H_n(\eta)$, where
$$
 H_n(\eta)=\begin{cases}
 \sqrt{s^2+(\bar X-m)^2}&\text{free tilt},\\
 s&\text{held tilt}.
 \end{cases}
$$
The profiled improvement is $tH_n-C_n$. The optimizer is strictly
inside the tilt bounds whenever $t>0$ and tilt is free.

The integral formula $K_j(z)=\int_0^\infty e^{-z\cosh u}\cosh(ju)\,du$
gives $(zK_1(z))'=-zK_0(z)$ by parts, so $L'=g$. Also $K_1/K_0$
is the mean of $\cosh u$ under weights proportional to
$e^{-z\cosh u}$ and has derivative minus its strictly positive
variance. Hence $g$ is strictly increasing with
$$
 0<g<1,\qquad g'=g^2-1+g/z,\qquad 0<zg'(z)\le g(z).           \tag{5}
$$
As $z\downarrow0$, $zK_1(z)\to1$ by substituting $v=z\sinh u$
and applying dominated convergence to $e^{-\sqrt{z^2+v^2}}$.
Also $K_0(z)=O(1+|\log z|)$, by $\cosh u\ge e^u/2$ and change
of variable. For any fixed $0<r<1$ there is consequently a bound
$$
 g(z)\le C_r z^r,\qquad L(z)\le C_r z^{1+r},\quad z\ge0 .       \tag{6}
$$
Enlarge constants as needed. Thus for any finite sample the profiled
right derivative at $t=0$ equals $H_n>0$. Even when the sample
tilt score vanishes there is a strict improvement into the ordinary
family. The profiled function is strictly concave in $t$.

### 2. Poisson sums and the regular score

The normalized observations $X_i$ are standard Cauchy. The empirical
point process of $X_i/n$ away from zero converges to $N$ by the
multinomial rare-cell limit, since $n$ times the density of $X_i/n$
is $n^2/(\pi(1+n^2x^2))$. The regular Cauchy score at truth has
entries
$$
 U(x)=\left(\frac{2x}{1+x^2},\frac{x^2-1}{1+x^2}\right)
$$
before any deletion. Substituting $x=\tan u$ gives zero mean and
covariance $I$. Its normalized sum $Z_n=n^{-1/2}\sum_i U(X_i)$
converges to $Z$ jointly independently of the limiting process.
Indeed on any fixed union of cells bounded away from zero the
single-observation characteristic factor of this score differs
from one by $O(n^{-1/2})$ and the total probability is $O(1/n)$.
Thus the cross term is $o(1/n)$ before taking the $n$th power.

For the signed sum $\bar X$, the omitted part with
$|X_i|\le n\varepsilon$ is centered by symmetry and has variance
at most $2\varepsilon/\pi$ after summing and dividing by $n$.
For the process the corresponding compensated sum has the same
bound. The compensating integral vanishes on each symmetric annulus.
The limit $S$ exists almost surely also by conditioning on the
absolute points, whose squares are summable, and using independent
signs. The probability of any point beyond absolute value $R$ is
at most $2/(\pi R)$ for both processes. Removing these truncations
gives joint convergence to $S$ and identifies its law since every
$\bar X$ is standard Cauchy.

On any compact $0\le t\le K$, first replace $R_i$ by $|X_i|$ in
the radial cost. By (6) the expected cost from points of absolute
scaled size below $\varepsilon$ is $O_K(\varepsilon^r)$ uniformly
in $n$ and in the limit, integrating against the intensity bound.
The same estimate holds for the first $t$ derivative by (6).
The upper truncation uses the preceding probability bound. On
fixed annuli the sums and derivatives are continuous functionals
into the uniform norm at finite point configurations avoiding the
endpoints. Consequently the cost with $|X_i|$ converges jointly on
compacts to $C$. Its limiting derivative is
$C'(t)=\sum_i |x_i|g(t|x_i|)$, by summable domination near zero.
It is continuous, zero at zero and strictly increasing. It tends
to infinity since $\sum_i|x_i|=\infty$ almost surely by
$\Gamma_i/i\to1$, and $g(z)\ge g(1)>0$ for $z\ge1$.
Thus (1) has exactly one solution, and $tH-C(t)$ has unique
strictly positive maximum $M$ there. Along a fixed ray $b=\rho t$
the limiting slope is $\sqrt{1-\rho^2}+\rho S$. If this
vanishes the cost still gives strict loss at every positive $t$ on
that ray. Profiling over the permitted tilts always gives $H\ge1$.

Uniformly for $\eta$ near zero, $\big|R_i-|X_i|\big|$ is bounded
and $\|\nabla_\eta R_i\|\le1$. By (6) the cost replacement error
and the norm of $\nabla_\eta C_n$ are bounded on the compact by
$$
 C_K n^{-1-r}\sum_i (1+|X_i|)^r=O_p(n^{-r}),                  \tag{7}
$$
using the finite $r$th absolute moment. For the $t$ derivative
replacement differentiate $R g(tR/n)$ in $R$ and use (5) to
obtain the same bound after division by $n$ and summation.
These estimates retain the full Bessel penalty on the large
observations.

### 3. Localization and maximization

Global consistency gives $\widehat\eta=o_p(1)$ simultaneously for
all maximizers. At fixed $K>0$ the derivative of the profiled
improvement there tends in law to $H-C'(K)$. This is strictly
negative with probability arbitrarily close to one for $K$ large,
since $H$ is almost surely finite. More explicitly the convergence
at $\eta=0$ is joint with the other quantities in step 2, and (7)
and the Lipschitz bound for $H_n$ make the replacement by any
consistent $\eta$ cost $o_p(1)$. By concavity this excludes
$\widehat t>K$ with arbitrarily high probability. The optimal
$t$ at the selected $\eta$ must beat every fixed trial there.
Compact convergence and uniqueness now give
$(\widehat t,\widehat b)\Rightarrow(T,B)$ jointly with the score
and process. Equivalently, on any subsequential representation
with compact-uniform convergence and bounded maximizing coordinates,
each limit point maximizes $tH-C(t)$. The same argument for
pairs of selections shows that all maximizers have this common
limit. Since $T>0$ and $|B|<T$, and the profiled right derivative
and tilt comparison are strict, the global fit is ordinary with
probability tending to one.

At fixed $t$ the profiled addition has $\eta$ gradient
$t\nabla H_n-\nabla_\eta C_n=O_p(1)$ on the stated boxes.
The Cauchy log density has bounded derivatives through order three
on a small regular box uniformly in $X$, by the rational formulas,
and its expected Hessian at truth is $-I$. Thus the empirical
average Hessian is uniformly $-I+o_p(1)$ on shrinking boxes.
The regular score equation gives
$$
 \sqrt n\,\widehat\eta=I^{-1}Z_n+o_p(1).
$$
The same calculation applies at $\widetilde\eta$, consistent by
the same global comparison restricted to the Cauchy subfamily.
Subtracting the score equations and integrating the Cauchy Hessian
on the intervening segment gives
$$
 n(\widehat\eta-\widetilde\eta)
   =I^{-1}\widehat t\nabla H_n(\widehat\eta)+o_p(1)
   \ \Longrightarrow\ 2(-B,T/H)
$$
on the free coordinates, using (7). In particular the two Cauchy
log likelihoods differ by $o_p(1)$. Taylor expansion gives
$2(\ell_C^*-\ell_{\rm true})=Z_n^T I^{-1}Z_n+o_p(1)$.
This proves the gains, (2) and (3). The triangle conversion follows
by substitution and expansion at $\delta\gamma=0$.

To verify sample uniqueness, restrict to a small fixed convex
regular box about truth with Cauchy Hessian bounded above by
$-c_0 n\,\mathrm{Id}$ with probability tending to one, for some
$c_0>0$. Such a box exists by the derivative bounds. With arbitrarily
high probability all maximizing $t$ lie in a fixed $[a,K]$ with
$0<a<K$. The $\eta$ Hessian of $tH_n$ is bounded uniformly there
since $s$ stays positive. The cost $C_n$ is convex in $\eta$ by
composition with the Euclidean norm. The mixed derivative in
$t,\eta$ of the full profile is bounded by a constant by (5), since
each cost term contributes at most $2/n$. With arbitrarily high
probability there is at least one observation with
$\varepsilon<|X_i|/n<R$ for fixed small $\varepsilon>0$ and
large $R$. That term alone supplies a strictly positive uniform
lower bound for $\partial_t^2 C_n$ on the box, since
$(R_i/n)^2 g'(tR_i/n)$ is then bounded away from zero. The
profile Hessian is therefore negative definite for large $n$
on these events by the Schur complement. Strict concavity gives
uniqueness there. Let the probability loss tend to zero.

## The local likelihood experiment

The process has a direct statistical interpretation. Fix $t\ge0$,
$|b|\le t$, with $b=0$ under the tilt hold, and use
$\eta=h/\sqrt n$ for a fixed regular vector $h$. Under Cauchy
truth the log likelihood ratio converges jointly with (2) to
$$
 h^T Z-\tfrac12 h^TIh+\sqrt{t^2-b^2}+b S-C(t).               \tag{8}
$$
This holds uniformly on compact sets of the local coordinates
in the sense of process convergence, by (4), (7) and the Cauchy
Taylor expansion.

Define
$$
 f_{t,b}(x)=e^{bx}\,t|x|K_1(t|x|),\qquad f_{0,0}(x)=1.
$$
We verify the compensator identity
$$
 \int \left(f_{t,b}(x)-1-bx\mathbf1_{\{|x|\le1\}}\right)
                \Lambda(dx)=-\sqrt{t^2-b^2}.                 \tag{9}
$$
At zero the remainder is $O(|x|^{1+r})$ by (6). At infinity
even at $|b|=t>0$ the factor $f_{t,b}$ is $O(1+\sqrt{|x|})$,
by $K_1(z)=O(e^{-z}/\sqrt z)$ for $z\ge1$. The latter follows
from the integral formula using $\cosh u\ge1+u^2/2$ in the
exponent and $\cosh u\le e^u$ in the prefactor.

For $t>|b|$ we have
$$
 \int_{\mathbb R} e^{bx}K_0(t|x|)\,dx
 =\int_0^\infty\frac{2t\cosh u}{t^2\cosh^2u-b^2}\,du
 =\frac{\pi}{\sqrt{t^2-b^2}}
$$
by substituting $\sinh u$. Differentiation of the left side of
(9) in $t$ thus gives $-t/\sqrt{t^2-b^2}$ by the Bessel derivative
in step 1. At $b=0$ the integral is proportional to $t$ by
rescaling and hence equals $-t$. Its $b$ derivative at fixed $t$
is
$$
 \frac{2t}{\pi}\int_0^\infty \sinh(bx)K_1(tx)\,dx
 =\frac{b}{\sqrt{t^2-b^2}},
$$
integrating by parts using $K_0'=-K_1$. These differentiations
are justified by local exponential decay at infinity and the
small-argument bounds after pairing the two signs. This proves
(9) in the interior and then on the sides by dominated convergence.

On $|x|>\varepsilon$ the Poisson change from intensity $\Lambda$
to $f_{t,b}\Lambda$ has log likelihood
$\sum\log f_{t,b}(x_i)-\int(f_{t,b}-1)\,d\Lambda$ on that region.
Its limit as $\varepsilon\downarrow0$ is the last three terms in
(8), by (9) and symmetric truncation. The likelihood ratios on
$\varepsilon<|x|\le1$ are bounded in second moment since
$\int_{|x|\le1}(f_{t,b}-1)^2\,d\Lambda<\infty$, by the Poisson
exponential formula. The independent factor beyond one is fixed
and integrable with mean one. Hence the limiting likelihood ratio
has mean one, is strictly positive and effects exactly the indicated
Poisson intensity change. The Gaussian factor similarly shifts $Z$
to mean $Ih$ without changing its covariance.

Thus these fixed local alternatives and Cauchy truth are mutually
contiguous by the likelihood ratio criterion. Under them the same
joint limits, still centered at the reference Cauchy coordinates,
hold with the shifted Gaussian and the changed Poisson intensity,
independently, by Le Cam's third lemma. Use symmetric truncation
for $S$ as before. This statement includes the closed-cone side
laws when allowed. The finite-fit and uniqueness probabilities
still tend to one.
